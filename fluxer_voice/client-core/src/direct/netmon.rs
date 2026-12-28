// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::{Arc, Mutex, PoisonError, Weak};

use tokio::sync::watch;

struct Inner {
    changes: watch::Sender<u64>,
    _platform: Option<platform::Registration>,
}

static MONITOR: Mutex<Weak<Inner>> = Mutex::new(Weak::new());

pub struct NetworkSubscription {
    inner: Arc<Inner>,
    changes: watch::Receiver<u64>,
}

impl std::fmt::Debug for NetworkSubscription {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("NetworkSubscription")
            .field("active", &self.inner._platform.is_some())
            .finish()
    }
}

impl NetworkSubscription {
    #[must_use]
    pub fn subscribe() -> Self {
        let mut slot = MONITOR.lock().unwrap_or_else(PoisonError::into_inner);
        let inner = slot.upgrade().unwrap_or_else(|| {
            let (changes, _) = watch::channel(0u64);
            let notify = changes.clone();
            let registration = platform::Registration::start(Box::new(move || {
                notify.send_modify(|count| *count = count.wrapping_add(1));
            }));
            let inner = Arc::new(Inner {
                changes,
                _platform: registration,
            });
            *slot = Arc::downgrade(&inner);
            inner
        });
        let mut changes = inner.changes.subscribe();
        changes.mark_unchanged();
        Self { inner, changes }
    }

    #[must_use]
    pub fn active(&self) -> bool {
        self.inner._platform.is_some()
    }

    pub async fn changed(&mut self) -> bool {
        self.changes.changed().await.is_ok()
    }
}

type Notify = Box<dyn Fn() + Send + Sync>;

#[cfg(target_os = "linux")]
mod platform {
    use std::mem::size_of;
    use std::thread::JoinHandle;

    use super::Notify;

    const RTMGRP_IPV4_IFADDR: u32 = 0x10;
    const RTMGRP_IPV4_ROUTE: u32 = 0x40;
    const RTMGRP_IPV6_IFADDR: u32 = 0x100;
    const RTMGRP_IPV6_ROUTE: u32 = 0x400;
    const RECV_BYTES: usize = 16 * 1024;

    pub(super) struct Registration {
        stop: libc::c_int,
        thread: Option<JoinHandle<()>>,
    }

    impl Registration {
        pub(super) fn start(notify: Notify) -> Option<Self> {
            let socket = unsafe {
                libc::socket(
                    libc::AF_NETLINK,
                    libc::SOCK_RAW | libc::SOCK_CLOEXEC,
                    libc::NETLINK_ROUTE,
                )
            };
            if socket < 0 {
                return None;
            }
            let mut address: libc::sockaddr_nl = unsafe { std::mem::zeroed() };
            address.nl_family = libc::AF_NETLINK as libc::sa_family_t;
            address.nl_groups =
                RTMGRP_IPV4_IFADDR | RTMGRP_IPV6_IFADDR | RTMGRP_IPV4_ROUTE | RTMGRP_IPV6_ROUTE;
            let bound = unsafe {
                libc::bind(
                    socket,
                    (&raw const address).cast(),
                    size_of::<libc::sockaddr_nl>() as libc::socklen_t,
                )
            };
            let stop = unsafe { libc::eventfd(0, libc::EFD_CLOEXEC) };
            if bound != 0 || stop < 0 {
                unsafe {
                    libc::close(socket);
                    if stop >= 0 {
                        libc::close(stop);
                    }
                }
                return None;
            }
            let thread = std::thread::Builder::new()
                .name("fluxer-voice-netmon".into())
                .spawn(move || run(socket, stop, notify));
            match thread {
                Ok(thread) => Some(Self {
                    stop,
                    thread: Some(thread),
                }),
                Err(_) => {
                    unsafe {
                        libc::close(socket);
                        libc::close(stop);
                    }
                    None
                }
            }
        }
    }

    fn run(socket: libc::c_int, stop: libc::c_int, notify: Notify) {
        let mut buffer = vec![0u8; RECV_BYTES];
        loop {
            let mut fds = [
                libc::pollfd {
                    fd: socket,
                    events: libc::POLLIN,
                    revents: 0,
                },
                libc::pollfd {
                    fd: stop,
                    events: libc::POLLIN,
                    revents: 0,
                },
            ];
            let ready = unsafe { libc::poll(fds.as_mut_ptr(), 2, -1) };
            if ready < 0 {
                if std::io::Error::last_os_error().kind() == std::io::ErrorKind::Interrupted {
                    continue;
                }
                break;
            }
            if fds[1].revents != 0 {
                break;
            }
            if fds[0].revents & libc::POLLIN != 0 {
                let received = unsafe {
                    libc::recv(
                        socket,
                        buffer.as_mut_ptr().cast(),
                        buffer.len(),
                        libc::MSG_DONTWAIT,
                    )
                };
                if received > 0 {
                    notify();
                } else if received < 0 {
                    let error = std::io::Error::last_os_error();
                    if error.raw_os_error() == Some(libc::ENOBUFS) {
                        notify();
                    } else if error.kind() != std::io::ErrorKind::WouldBlock
                        && error.kind() != std::io::ErrorKind::Interrupted
                    {
                        break;
                    }
                }
            } else if fds[0].revents != 0 {
                break;
            }
        }
        unsafe { libc::close(socket) };
    }

    impl Drop for Registration {
        fn drop(&mut self) {
            let one: u64 = 1;
            unsafe {
                libc::write(self.stop, (&raw const one).cast(), size_of::<u64>());
            }
            if let Some(thread) = self.thread.take() {
                let _ = thread.join();
            }
            unsafe { libc::close(self.stop) };
        }
    }
}

#[cfg(target_vendor = "apple")]
mod platform {
    use std::ffi::c_void;

    use block2::RcBlock;
    use dispatch2::{DispatchQoS, DispatchQueue, DispatchQueueAttr, DispatchRetained};

    use super::Notify;

    #[link(name = "Network", kind = "framework")]
    unsafe extern "C" {
        fn nw_path_monitor_create() -> *mut c_void;
        fn nw_path_monitor_set_queue(monitor: *mut c_void, queue: &DispatchQueue);
        fn nw_path_monitor_set_update_handler(
            monitor: *mut c_void,
            handler: &block2::Block<dyn Fn(*mut c_void)>,
        );
        fn nw_path_monitor_start(monitor: *mut c_void);
        fn nw_path_monitor_cancel(monitor: *mut c_void);
        fn nw_release(object: *mut c_void);
    }

    pub(super) struct Registration {
        monitor: *mut c_void,
        _queue: DispatchRetained<DispatchQueue>,
        _handler: RcBlock<dyn Fn(*mut c_void)>,
    }

    unsafe impl Send for Registration {}
    unsafe impl Sync for Registration {}

    impl Registration {
        pub(super) fn start(notify: Notify) -> Option<Self> {
            let monitor = unsafe { nw_path_monitor_create() };
            if monitor.is_null() {
                return None;
            }
            let attr = DispatchQueueAttr::with_qos_class(
                DispatchQueueAttr::SERIAL,
                DispatchQoS::Utility,
                0,
            );
            let queue = DispatchQueue::new("com.fluxer.voice.netmon", Some(&attr));
            let first = std::sync::atomic::AtomicBool::new(true);
            let handler = RcBlock::new(move |_path: *mut c_void| {
                if !first.swap(false, std::sync::atomic::Ordering::AcqRel) {
                    notify();
                }
            });
            unsafe {
                nw_path_monitor_set_queue(monitor, &queue);
                nw_path_monitor_set_update_handler(monitor, &handler);
                nw_path_monitor_start(monitor);
            }
            Some(Self {
                monitor,
                _queue: queue,
                _handler: handler,
            })
        }
    }

    impl Drop for Registration {
        fn drop(&mut self) {
            unsafe {
                nw_path_monitor_cancel(self.monitor);
                nw_release(self.monitor);
            }
        }
    }
}

#[cfg(windows)]
mod platform {
    use std::ffi::c_void;

    use windows_sys::Win32::Foundation::{HANDLE, NO_ERROR};
    use windows_sys::Win32::NetworkManagement::IpHelper::{
        CancelMibChangeNotify2, MIB_IPFORWARD_ROW2, MIB_NOTIFICATION_TYPE,
        MIB_UNICASTIPADDRESS_ROW, NotifyRouteChange2, NotifyUnicastIpAddressChange,
    };
    use windows_sys::Win32::Networking::WinSock::AF_UNSPEC;

    use super::Notify;

    pub(super) struct Registration {
        address: HANDLE,
        route: HANDLE,
        context: *mut Notify,
    }

    unsafe impl Send for Registration {}
    unsafe impl Sync for Registration {}

    unsafe extern "system" fn on_address(
        context: *const c_void,
        _row: *const MIB_UNICASTIPADDRESS_ROW,
        _kind: MIB_NOTIFICATION_TYPE,
    ) {
        let notify = unsafe { &*context.cast::<Notify>() };
        notify();
    }

    unsafe extern "system" fn on_route(
        context: *const c_void,
        _row: *const MIB_IPFORWARD_ROW2,
        _kind: MIB_NOTIFICATION_TYPE,
    ) {
        let notify = unsafe { &*context.cast::<Notify>() };
        notify();
    }

    impl Registration {
        pub(super) fn start(notify: Notify) -> Option<Self> {
            let context = Box::into_raw(Box::new(notify));
            let mut address: HANDLE = std::ptr::null_mut();
            let mut route: HANDLE = std::ptr::null_mut();
            let added = unsafe {
                NotifyUnicastIpAddressChange(
                    AF_UNSPEC,
                    Some(on_address),
                    context.cast_const().cast(),
                    Default::default(),
                    &raw mut address,
                )
            };
            if added != NO_ERROR {
                drop(unsafe { Box::from_raw(context) });
                return None;
            }
            let routed = unsafe {
                NotifyRouteChange2(
                    AF_UNSPEC,
                    Some(on_route),
                    context.cast_const().cast(),
                    Default::default(),
                    &raw mut route,
                )
            };
            if routed != NO_ERROR {
                unsafe { CancelMibChangeNotify2(address) };
                drop(unsafe { Box::from_raw(context) });
                return None;
            }
            Some(Self {
                address,
                route,
                context,
            })
        }
    }

    impl Drop for Registration {
        fn drop(&mut self) {
            unsafe {
                CancelMibChangeNotify2(self.address);
                CancelMibChangeNotify2(self.route);
                drop(Box::from_raw(self.context));
            }
        }
    }
}

#[cfg(not(any(target_os = "linux", target_vendor = "apple", windows)))]
mod platform {
    use super::Notify;

    pub(super) struct Registration;

    impl Registration {
        pub(super) fn start(_notify: Notify) -> Option<Self> {
            None
        }
    }
}
