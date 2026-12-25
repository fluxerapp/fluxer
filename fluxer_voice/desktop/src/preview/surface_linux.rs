// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::io;
use std::os::fd::{AsRawFd, BorrowedFd, FromRawFd, OwnedFd, RawFd};

use super::surface::{
    PREVIEW_PLANES_MAX, PREVIEW_SURFACE_SLOTS_MAX, SurfaceError, WIRE_MESSAGE_LEN, WireMessage,
};

const SOCKET_PREFIX: &str = "fluxer-voice-preview-";
const SOCKET_NAME_MAX: usize = 100;
const PENDING_MAX: usize = PREVIEW_SURFACE_SLOTS_MAX * 2;
const PEERS_MAX: usize = 4;
const LISTEN_BACKLOG: i32 = 4;
const CMSG_SPACE_MAX: usize = 64;

fn last_error(what: &str) -> SurfaceError {
    SurfaceError::Channel(format!("{what}: {}", io::Error::last_os_error()))
}

fn abstract_address(name: &str) -> Result<(libc::sockaddr_un, libc::socklen_t), SurfaceError> {
    if !name.starts_with(SOCKET_PREFIX)
        || name.len() > SOCKET_NAME_MAX
        || !name
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-')
    {
        return Err(SurfaceError::Endpoint(name.to_owned()));
    }
    let mut address: libc::sockaddr_un = unsafe { std::mem::zeroed() };
    address.sun_family = libc::AF_UNIX as libc::sa_family_t;
    for (target, byte) in address.sun_path[1..].iter_mut().zip(name.bytes()) {
        *target = byte as libc::c_char;
    }
    let length = std::mem::offset_of!(libc::sockaddr_un, sun_path) + 1 + name.len();
    Ok((address, length as libc::socklen_t))
}

fn seqpacket_socket() -> Result<OwnedFd, SurfaceError> {
    let fd = unsafe {
        libc::socket(
            libc::AF_UNIX,
            libc::SOCK_SEQPACKET | libc::SOCK_CLOEXEC | libc::SOCK_NONBLOCK,
            0,
        )
    };
    if fd < 0 {
        return Err(last_error("socket"));
    }
    Ok(unsafe { OwnedFd::from_raw_fd(fd) })
}

fn cmsg_space(fds: usize) -> usize {
    unsafe { libc::CMSG_SPACE((fds * size_of::<RawFd>()) as u32) as usize }
}

pub struct SurfaceChannel {
    socket: OwnedFd,
}

impl SurfaceChannel {
    pub fn connect(endpoint: &str) -> Result<Self, SurfaceError> {
        let (address, length) = abstract_address(endpoint)?;
        let socket = seqpacket_socket()?;
        let connected = unsafe {
            libc::connect(
                socket.as_raw_fd(),
                (&raw const address).cast::<libc::sockaddr>(),
                length,
            )
        };
        if connected != 0 {
            return Err(last_error("connect"));
        }
        Ok(Self { socket })
    }

    pub fn send(&mut self, slot: u32, fds: &[BorrowedFd<'_>]) -> Result<(), SurfaceError> {
        if fds.is_empty() || fds.len() > PREVIEW_PLANES_MAX {
            return Err(SurfaceError::Export(format!("{} plane fds", fds.len())));
        }
        let payload = WireMessage {
            slot,
            fd_count: fds.len() as u32,
        }
        .encode();
        let mut iov = libc::iovec {
            iov_base: payload.as_ptr().cast_mut().cast(),
            iov_len: payload.len(),
        };
        let mut control = [0u8; CMSG_SPACE_MAX];
        let space = cmsg_space(fds.len());
        assert!(space <= CMSG_SPACE_MAX);
        let mut header: libc::msghdr = unsafe { std::mem::zeroed() };
        header.msg_iov = &mut iov;
        header.msg_iovlen = 1;
        header.msg_control = control.as_mut_ptr().cast();
        header.msg_controllen = space as _;
        unsafe {
            let cmsg = libc::CMSG_FIRSTHDR(&header);
            assert!(!cmsg.is_null());
            (*cmsg).cmsg_level = libc::SOL_SOCKET;
            (*cmsg).cmsg_type = libc::SCM_RIGHTS;
            (*cmsg).cmsg_len = libc::CMSG_LEN((fds.len() * size_of::<RawFd>()) as u32) as _;
            let data = libc::CMSG_DATA(cmsg).cast::<RawFd>();
            for (index, fd) in fds.iter().enumerate() {
                data.add(index).write_unaligned(fd.as_raw_fd());
            }
        }
        let sent = unsafe {
            libc::sendmsg(
                self.socket.as_raw_fd(),
                &header,
                libc::MSG_DONTWAIT | libc::MSG_NOSIGNAL,
            )
        };
        if sent < 0 {
            let error = io::Error::last_os_error();
            if error.kind() == io::ErrorKind::WouldBlock {
                return Err(SurfaceError::WouldBlock);
            }
            return Err(SurfaceError::Channel(format!("sendmsg: {error}")));
        }
        if sent as usize != payload.len() {
            return Err(SurfaceError::Channel(format!("sendmsg wrote {sent} bytes")));
        }
        Ok(())
    }
}

pub struct SurfaceReceiver {
    listener: OwnedFd,
    endpoint: String,
    peer_pid: i32,
    peers: Vec<OwnedFd>,
    pending: VecDeque<(u32, Vec<OwnedFd>)>,
    taken: Vec<(u32, Vec<OwnedFd>)>,
}

impl SurfaceReceiver {
    pub fn bind(peer_pid: i32) -> Result<Self, SurfaceError> {
        let mut nonce = [0u8; 8];
        getrandom::fill(&mut nonce).map_err(|error| SurfaceError::Channel(error.to_string()))?;
        let endpoint = format!(
            "{SOCKET_PREFIX}{}-{:016x}",
            std::process::id(),
            u64::from_le_bytes(nonce)
        );
        let (address, length) = abstract_address(&endpoint)?;
        let listener = seqpacket_socket()?;
        let bound = unsafe {
            libc::bind(
                listener.as_raw_fd(),
                (&raw const address).cast::<libc::sockaddr>(),
                length,
            )
        };
        if bound != 0 {
            return Err(last_error("bind"));
        }
        if unsafe { libc::listen(listener.as_raw_fd(), LISTEN_BACKLOG) } != 0 {
            return Err(last_error("listen"));
        }
        Ok(Self {
            listener,
            endpoint,
            peer_pid,
            peers: Vec::with_capacity(PEERS_MAX),
            pending: VecDeque::with_capacity(PENDING_MAX),
            taken: Vec::with_capacity(PREVIEW_SURFACE_SLOTS_MAX),
        })
    }

    #[must_use]
    pub fn endpoint(&self) -> &str {
        &self.endpoint
    }

    pub fn set_peer(&mut self, peer_pid: i32) {
        if peer_pid != self.peer_pid {
            self.peer_pid = peer_pid;
            self.peers.clear();
            self.pending.clear();
        }
    }

    fn peer_pid_of(socket: &OwnedFd) -> Option<i32> {
        let mut credentials: libc::ucred = unsafe { std::mem::zeroed() };
        let mut length = size_of::<libc::ucred>() as libc::socklen_t;
        let read = unsafe {
            libc::getsockopt(
                socket.as_raw_fd(),
                libc::SOL_SOCKET,
                libc::SO_PEERCRED,
                (&raw mut credentials).cast(),
                &mut length,
            )
        };
        (read == 0).then_some(credentials.pid)
    }

    fn accept(&mut self) {
        loop {
            let fd = unsafe {
                libc::accept4(
                    self.listener.as_raw_fd(),
                    std::ptr::null_mut(),
                    std::ptr::null_mut(),
                    libc::SOCK_CLOEXEC | libc::SOCK_NONBLOCK,
                )
            };
            if fd < 0 {
                return;
            }
            let peer = unsafe { OwnedFd::from_raw_fd(fd) };
            if Self::peer_pid_of(&peer) == Some(self.peer_pid) {
                if self.peers.len() == PEERS_MAX {
                    self.peers.remove(0);
                }
                self.peers.push(peer);
            }
        }
    }

    fn receive(peer: &OwnedFd) -> Result<Option<(WireMessage, Vec<OwnedFd>)>, ()> {
        let mut payload = [0u8; WIRE_MESSAGE_LEN + 1];
        let mut iov = libc::iovec {
            iov_base: payload.as_mut_ptr().cast(),
            iov_len: payload.len(),
        };
        let mut control = [0u8; CMSG_SPACE_MAX];
        let mut header: libc::msghdr = unsafe { std::mem::zeroed() };
        header.msg_iov = &mut iov;
        header.msg_iovlen = 1;
        header.msg_control = control.as_mut_ptr().cast();
        header.msg_controllen = cmsg_space(PREVIEW_PLANES_MAX) as _;
        let read = unsafe {
            libc::recvmsg(
                peer.as_raw_fd(),
                &mut header,
                libc::MSG_DONTWAIT | libc::MSG_CMSG_CLOEXEC,
            )
        };
        if read < 0 {
            return if io::Error::last_os_error().kind() == io::ErrorKind::WouldBlock {
                Ok(None)
            } else {
                Err(())
            };
        }
        if read == 0 {
            return Err(());
        }
        let mut fds = Vec::with_capacity(PREVIEW_PLANES_MAX);
        unsafe {
            let mut cmsg = libc::CMSG_FIRSTHDR(&header);
            while !cmsg.is_null() {
                if (*cmsg).cmsg_level == libc::SOL_SOCKET && (*cmsg).cmsg_type == libc::SCM_RIGHTS {
                    let bytes = (*cmsg).cmsg_len as usize - libc::CMSG_LEN(0) as usize;
                    let data = libc::CMSG_DATA(cmsg).cast::<RawFd>();
                    for index in 0..bytes / size_of::<RawFd>() {
                        fds.push(OwnedFd::from_raw_fd(data.add(index).read_unaligned()));
                    }
                }
                cmsg = libc::CMSG_NXTHDR(&header, cmsg);
            }
        }
        let truncated = header.msg_flags & (libc::MSG_CTRUNC | libc::MSG_TRUNC) != 0;
        let message = WireMessage::decode(&payload[..read as usize]);
        match message {
            Some(message) if !truncated && message.fd_count as usize == fds.len() => {
                Ok(Some((message, fds)))
            }
            _ => Ok(Some((
                WireMessage {
                    slot: 0,
                    fd_count: 0,
                },
                Vec::new(),
            ))),
        }
    }

    fn drain(&mut self) {
        self.accept();
        let mut index = 0;
        while index < self.peers.len() {
            match Self::receive(&self.peers[index]) {
                Ok(Some((message, fds))) => {
                    if message.slot == 0 {
                        continue;
                    }
                    if self.pending.len() == PENDING_MAX {
                        self.pending.pop_front();
                    }
                    self.pending.push_back((message.slot, fds));
                }
                Ok(None) => index += 1,
                Err(()) => {
                    self.peers.remove(index);
                }
            }
        }
    }

    pub fn take(&mut self, slot: u32) -> Result<Vec<RawFd>, SurfaceError> {
        self.drain();
        let Some(index) = self
            .pending
            .iter()
            .position(|(pending, _)| *pending == slot)
        else {
            return Err(SurfaceError::Channel(format!("no surface for slot {slot}")));
        };
        let (_, fds) = self.pending.remove(index).expect("the index is in range");
        let raw = fds.iter().map(AsRawFd::as_raw_fd).collect();
        self.release(slot);
        if self.taken.len() == PREVIEW_SURFACE_SLOTS_MAX {
            self.taken.remove(0);
        }
        self.taken.push((slot, fds));
        Ok(raw)
    }

    pub fn release(&mut self, slot: u32) {
        self.taken.retain(|(taken, _)| *taken != slot);
    }

    #[must_use]
    pub fn held(&self) -> usize {
        self.taken.len()
    }
}
