// SPDX-License-Identifier: AGPL-3.0-or-later

use std::fmt;
use std::future::Future;
use std::io::{self, IoSliceMut};
use std::net::SocketAddr;
use std::pin::Pin;
use std::sync::atomic::{AtomicBool, AtomicU8, Ordering};
use std::sync::{Arc, Mutex, PoisonError};
use std::task::{Context, Poll, Waker};
use std::time::{Duration, Instant};

use ::quinn::udp::{RecvMeta, Transmit, UdpSocketState};
use ::quinn::{AsyncUdpSocket, UdpPoller};
use fluxer_voice_protocol::media_contract::{
    AUDIO_PAYLOAD_TYPE, RTP_AUDIO_RED_PAYLOAD_TYPE, RTP_PROBE_PAYLOAD_TYPE, RTP_VIDEO_PAYLOAD_TYPE,
};
use fluxer_voice_protocol::quic::protocol::MediaDatagramKind;
use tokio::io::Interest;

pub const DSCP_EF: u8 = 46;

pub const DSCP_AF41: u8 = 34;

pub const VOICE_HOLD: Duration = Duration::from_secs(30);

pub const VIDEO_HOLD: Duration = Duration::from_secs(5);

pub const VIDEO_EF_BPS_MAX: u64 = 300_000;

const VIDEO_RATE_WINDOW: Duration = Duration::from_secs(1);

const RTP_PAYLOAD_TYPE_OFFSET: usize = 2;
const RTP_PAYLOAD_TYPE_MASK: u8 = 0x7f;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PacketClass {
    Voice,
    Video,
}

impl PacketClass {
    #[must_use]
    pub const fn dscp(self) -> u8 {
        match self {
            Self::Voice => DSCP_EF,
            Self::Video => DSCP_AF41,
        }
    }

    #[must_use]
    pub const fn from_dscp(dscp: u8) -> Option<Self> {
        match dscp {
            DSCP_EF => Some(Self::Voice),
            DSCP_AF41 => Some(Self::Video),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DatagramMedia {
    Voice,
    Video,
    Neither,
}

#[must_use]
pub fn datagram_media(datagram: &[u8]) -> DatagramMedia {
    let Some(&kind) = datagram.first() else {
        return DatagramMedia::Neither;
    };
    match MediaDatagramKind::from_value(kind) {
        Some(MediaDatagramKind::Rtx | MediaDatagramKind::Fec) => DatagramMedia::Video,
        Some(MediaDatagramKind::Rtp) => match datagram.get(RTP_PAYLOAD_TYPE_OFFSET) {
            Some(&byte) => match byte & RTP_PAYLOAD_TYPE_MASK {
                AUDIO_PAYLOAD_TYPE | RTP_AUDIO_RED_PAYLOAD_TYPE => DatagramMedia::Voice,
                RTP_VIDEO_PAYLOAD_TYPE | RTP_PROBE_PAYLOAD_TYPE => DatagramMedia::Video,
                _ => DatagramMedia::Neither,
            },
            None => DatagramMedia::Neither,
        },
        Some(MediaDatagramKind::Rtcp) | None => DatagramMedia::Neither,
    }
}

#[derive(Debug, Clone)]
pub struct ClassTracker {
    class: PacketClass,
    last_voice: Option<Instant>,
    last_video: Option<Instant>,
    video_window_start: Option<Instant>,
    video_window_bytes: u64,
    heavy_video_until: Option<Instant>,
}

impl Default for ClassTracker {
    fn default() -> Self {
        Self::new()
    }
}

impl ClassTracker {
    #[must_use]
    pub const fn new() -> Self {
        Self {
            class: PacketClass::Voice,
            last_voice: None,
            last_video: None,
            video_window_start: None,
            video_window_bytes: 0,
            heavy_video_until: None,
        }
    }

    #[must_use]
    pub const fn class(&self) -> PacketClass {
        self.class
    }

    pub fn on_media(
        &mut self,
        media: DatagramMedia,
        len: usize,
        now: Instant,
    ) -> Option<PacketClass> {
        match media {
            DatagramMedia::Voice => self.last_voice = Some(now),
            DatagramMedia::Video => self.on_video(len, now),
            DatagramMedia::Neither => {}
        }
        let voice = within(self.last_voice, now, VOICE_HOLD);
        let video = within(self.last_video, now, VIDEO_HOLD);
        let heavy = self.heavy_video_until.is_some_and(|until| now < until);
        let class = if heavy || (video && !voice) {
            PacketClass::Video
        } else {
            PacketClass::Voice
        };
        if class == self.class {
            return None;
        }
        self.class = class;
        Some(class)
    }
}

impl ClassTracker {
    fn on_video(&mut self, len: usize, now: Instant) {
        self.last_video = Some(now);
        let fresh = self
            .video_window_start
            .is_none_or(|start| now.saturating_duration_since(start) >= VIDEO_RATE_WINDOW);
        if fresh {
            self.video_window_start = Some(now);
            self.video_window_bytes = 0;
        }
        self.video_window_bytes = self
            .video_window_bytes
            .saturating_add(u64::try_from(len).unwrap_or(u64::MAX));
        let window_bits = u128::from(VIDEO_EF_BPS_MAX) * VIDEO_RATE_WINDOW.as_micros() / 1_000_000;
        if u128::from(self.video_window_bytes) * 8 > window_bits {
            self.heavy_video_until = Some(now + VIDEO_HOLD);
        }
    }
}

fn within(last: Option<Instant>, now: Instant, hold: Duration) -> bool {
    last.is_some_and(|last| now.saturating_duration_since(last) < hold)
}

pub struct ConnectionSocket {
    #[cfg(windows)]
    flow: Option<qwave::Flow>,
    io: tokio::net::UdpSocket,
    state: UdpSocketState,
    dscp: AtomicU8,
    refused: AtomicBool,
    receiver: Mutex<Option<Waker>>,
}

impl fmt::Debug for ConnectionSocket {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("ConnectionSocket")
            .field("dscp", &self.dscp.load(Ordering::Relaxed))
            .field("refused", &self.refused.load(Ordering::Relaxed))
            .finish_non_exhaustive()
    }
}

impl ConnectionSocket {
    pub fn bind(
        local: SocketAddr,
        remote: SocketAddr,
        class: Option<PacketClass>,
    ) -> io::Result<Self> {
        let socket = std::net::UdpSocket::bind(local)?;
        let state = UdpSocketState::new((&socket).into())?;
        #[cfg(unix)]
        state.connect((&socket).into(), remote)?;
        #[cfg(windows)]
        let flow = {
            use std::os::windows::io::AsRawSocket;
            class.and_then(|class| qwave::Flow::add(socket.as_raw_socket(), remote, class))
        };
        #[cfg(not(any(unix, windows)))]
        let _ = remote;
        let bound = Self {
            #[cfg(windows)]
            flow,
            io: tokio::net::UdpSocket::from_std(socket)?,
            state,
            dscp: AtomicU8::new(0),
            refused: AtomicBool::new(false),
            receiver: Mutex::new(None),
        };
        if let Some(class) = class {
            bound.mark(class);
        }
        Ok(bound)
    }

    fn refuse(&self) {
        self.refused.store(true, Ordering::Release);
        let receiver = self
            .receiver
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .take();
        if let Some(receiver) = receiver {
            receiver.wake();
        }
    }

    fn park_receiver(&self, cx: &Context<'_>) {
        let mut receiver = self.receiver.lock().unwrap_or_else(PoisonError::into_inner);
        if receiver
            .as_ref()
            .is_none_or(|parked| !parked.will_wake(cx.waker()))
        {
            *receiver = Some(cx.waker().clone());
        }
    }

    #[must_use]
    pub fn dscp(&self) -> u8 {
        self.dscp.load(Ordering::Relaxed)
    }

    pub fn mark(&self, class: PacketClass) {
        #[cfg(unix)]
        let marked = self.state.set_dscp((&self.io).into(), class.dscp()).is_ok();
        #[cfg(windows)]
        let marked = self.flow.as_ref().is_some_and(|flow| flow.set(class));
        #[cfg(not(any(unix, windows)))]
        let marked = false;
        let dscp = if marked { class.dscp() } else { 0 };
        self.dscp.store(dscp, Ordering::Relaxed);
    }
}

type Writable = Pin<Box<dyn Future<Output = io::Result<()>> + Send + Sync>>;

fn refusal(error: &io::Error) -> bool {
    matches!(
        error.kind(),
        io::ErrorKind::ConnectionRefused | io::ErrorKind::ConnectionReset
    )
}

struct WritablePoller {
    socket: Arc<ConnectionSocket>,
    writable: Option<Writable>,
}

impl fmt::Debug for WritablePoller {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.debug_struct("WritablePoller").finish_non_exhaustive()
    }
}

impl UdpPoller for WritablePoller {
    fn poll_writable(mut self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
        let this = &mut *self;
        let writable = this.writable.get_or_insert_with(|| {
            let socket = Arc::clone(&this.socket);
            Box::pin(async move { socket.io.writable().await })
        });
        let result = writable.as_mut().poll(cx);
        if result.is_ready() {
            this.writable = None;
        }
        result
    }
}

impl AsyncUdpSocket for ConnectionSocket {
    fn create_io_poller(self: Arc<Self>) -> Pin<Box<dyn UdpPoller>> {
        Box::pin(WritablePoller {
            socket: self,
            writable: None,
        })
    }

    fn try_send(&self, transmit: &Transmit<'_>) -> io::Result<()> {
        match self.io.try_io(Interest::WRITABLE, || {
            self.state.try_send((&self.io).into(), transmit)
        }) {
            Err(error) if error.kind() == io::ErrorKind::WouldBlock => Err(error),
            Err(error) if refusal(&error) => {
                self.refuse();
                Ok(())
            }
            Ok(()) | Err(_) => Ok(()),
        }
    }

    fn poll_recv(
        &self,
        cx: &mut Context<'_>,
        bufs: &mut [IoSliceMut<'_>],
        meta: &mut [RecvMeta],
    ) -> Poll<io::Result<usize>> {
        loop {
            if self.refused.load(Ordering::Acquire) {
                return Poll::Ready(Err(io::Error::from(io::ErrorKind::ConnectionRefused)));
            }
            if self.io.poll_recv_ready(cx)?.is_pending() {
                self.park_receiver(cx);
                if self.refused.load(Ordering::Acquire) {
                    continue;
                }
                return Poll::Pending;
            }
            match self.io.try_io(Interest::READABLE, || {
                self.state.recv((&self.io).into(), bufs, meta)
            }) {
                Ok(received) => return Poll::Ready(Ok(received)),
                Err(error) if refusal(&error) => self.refuse(),
                Err(_) => {}
            }
        }
    }

    fn local_addr(&self) -> io::Result<SocketAddr> {
        self.io.local_addr()
    }

    fn may_fragment(&self) -> bool {
        self.state.may_fragment()
    }

    fn max_transmit_segments(&self) -> usize {
        self.state.max_gso_segments()
    }

    fn max_receive_segments(&self) -> usize {
        self.state.gro_segments()
    }
}

#[cfg(windows)]
pub(crate) mod qwave {
    use std::ffi::c_void;
    use std::net::SocketAddr;
    use std::os::windows::io::RawSocket;
    use std::sync::OnceLock;

    use windows_sys::Win32::Foundation::{HANDLE, HMODULE};
    use windows_sys::Win32::NetworkManagement::QoS::{
        QOS_NON_ADAPTIVE_FLOW, QOS_SET_FLOW, QOS_TRAFFIC_TYPE, QOS_VERSION,
        QOSSetOutgoingDSCPValue, QOSSetTrafficType, QOSTrafficTypeAudioVideo, QOSTrafficTypeVoice,
    };
    use windows_sys::Win32::Networking::WinSock::{SOCKADDR, SOCKET};
    use windows_sys::Win32::System::IO::OVERLAPPED;
    use windows_sys::Win32::System::LibraryLoader::{
        GetProcAddress, LOAD_LIBRARY_SEARCH_SYSTEM32, LoadLibraryExW,
    };
    use windows_sys::core::BOOL;

    use super::PacketClass;

    const QOS_VERSION_1_0: QOS_VERSION = QOS_VERSION {
        MajorVersion: 1,
        MinorVersion: 0,
    };

    type CreateHandle = unsafe extern "system" fn(*const QOS_VERSION, *mut HANDLE) -> BOOL;
    type CloseHandle = unsafe extern "system" fn(HANDLE) -> BOOL;
    type AddSocketToFlow = unsafe extern "system" fn(
        HANDLE,
        SOCKET,
        *const SOCKADDR,
        QOS_TRAFFIC_TYPE,
        u32,
        *mut u32,
    ) -> BOOL;
    type RemoveSocketFromFlow = unsafe extern "system" fn(HANDLE, SOCKET, u32, u32) -> BOOL;
    type SetFlow = unsafe extern "system" fn(
        HANDLE,
        u32,
        QOS_SET_FLOW,
        u32,
        *const c_void,
        u32,
        *mut OVERLAPPED,
    ) -> BOOL;

    struct Api {
        create_handle: CreateHandle,
        close_handle: CloseHandle,
        add_socket_to_flow: AddSocketToFlow,
        remove_socket_from_flow: RemoveSocketFromFlow,
        set_flow: SetFlow,
    }

    fn api() -> Option<&'static Api> {
        static API: OnceLock<Option<Api>> = OnceLock::new();
        API.get_or_init(load).as_ref()
    }

    fn load() -> Option<Api> {
        let name: Vec<u16> = "qwave.dll".encode_utf16().chain([0]).collect();
        let module = unsafe {
            LoadLibraryExW(
                name.as_ptr(),
                std::ptr::null_mut(),
                LOAD_LIBRARY_SEARCH_SYSTEM32,
            )
        };
        if module.is_null() {
            return None;
        }
        unsafe {
            Some(Api {
                create_handle: core::mem::transmute::<
                    unsafe extern "system" fn() -> isize,
                    CreateHandle,
                >(symbol(module, b"QOSCreateHandle\0")?),
                close_handle: core::mem::transmute::<
                    unsafe extern "system" fn() -> isize,
                    CloseHandle,
                >(symbol(module, b"QOSCloseHandle\0")?),
                add_socket_to_flow: core::mem::transmute::<
                    unsafe extern "system" fn() -> isize,
                    AddSocketToFlow,
                >(symbol(module, b"QOSAddSocketToFlow\0")?),
                remove_socket_from_flow: core::mem::transmute::<
                    unsafe extern "system" fn() -> isize,
                    RemoveSocketFromFlow,
                >(symbol(
                    module,
                    b"QOSRemoveSocketFromFlow\0",
                )?),
                set_flow: core::mem::transmute::<unsafe extern "system" fn() -> isize, SetFlow>(
                    symbol(module, b"QOSSetFlow\0")?,
                ),
            })
        }
    }

    fn symbol(module: HMODULE, name: &[u8]) -> Option<unsafe extern "system" fn() -> isize> {
        unsafe { GetProcAddress(module, name.as_ptr()) }
    }

    pub(crate) struct Flow {
        api: &'static Api,
        handle: HANDLE,
        socket: SOCKET,
        id: u32,
    }

    unsafe impl Send for Flow {}
    unsafe impl Sync for Flow {}

    const fn traffic_type(class: PacketClass) -> QOS_TRAFFIC_TYPE {
        match class {
            PacketClass::Voice => QOSTrafficTypeVoice,
            PacketClass::Video => QOSTrafficTypeAudioVideo,
        }
    }

    impl Flow {
        pub(crate) fn add(
            socket: RawSocket,
            remote: SocketAddr,
            class: PacketClass,
        ) -> Option<Self> {
            let api = api()?;
            let socket = SOCKET::try_from(socket).ok()?;
            let mut handle: HANDLE = std::ptr::null_mut();
            if unsafe { (api.create_handle)(&QOS_VERSION_1_0, &mut handle) } == 0 {
                return None;
            }
            let remote = socket2::SockAddr::from(remote);
            let mut id = 0u32;
            let added = unsafe {
                (api.add_socket_to_flow)(
                    handle,
                    socket,
                    remote.as_ptr().cast(),
                    traffic_type(class),
                    QOS_NON_ADAPTIVE_FLOW,
                    &mut id,
                )
            };
            if added == 0 {
                unsafe { (api.close_handle)(handle) };
                return None;
            }
            let flow = Self {
                api,
                handle,
                socket,
                id,
            };
            flow.set_dscp(class);
            Some(flow)
        }

        pub(crate) fn set(&self, class: PacketClass) -> bool {
            let traffic = traffic_type(class);
            let set = unsafe {
                (self.api.set_flow)(
                    self.handle,
                    self.id,
                    QOSSetTrafficType,
                    size_of::<QOS_TRAFFIC_TYPE>() as u32,
                    (&raw const traffic).cast(),
                    0,
                    std::ptr::null_mut(),
                )
            };
            self.set_dscp(class);
            set != 0
        }

        fn set_dscp(&self, class: PacketClass) {
            let dscp = u32::from(class.dscp());
            unsafe {
                (self.api.set_flow)(
                    self.handle,
                    self.id,
                    QOSSetOutgoingDSCPValue,
                    size_of::<u32>() as u32,
                    (&raw const dscp).cast(),
                    0,
                    std::ptr::null_mut(),
                )
            };
        }
    }

    impl Drop for Flow {
        fn drop(&mut self) {
            unsafe {
                (self.api.remove_socket_from_flow)(self.handle, self.socket, self.id, 0);
                (self.api.close_handle)(self.handle);
            }
        }
    }
}
