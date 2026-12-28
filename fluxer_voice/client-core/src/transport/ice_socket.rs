// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::fmt;
use std::io::{self, IoSliceMut};
use std::net::{IpAddr, Ipv6Addr, SocketAddr};
use std::pin::Pin;
use std::sync::atomic::{AtomicBool, AtomicU8, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, PoisonError};
use std::task::{Context, Poll};
use std::time::Instant;

use ::quinn::udp::{EcnCodepoint, RecvMeta, Transmit, UdpSocketState};
use ::quinn::{AsyncUdpSocket, UdpPoller};
use arc_swap::ArcSwap;
use crossbeam_queue::ArrayQueue;
use fluxer_voice_protocol::direct::{
    VOICE_DIRECT_HOST_SOCKETS_MAX, VOICE_DIRECT_RELAY_SOCKETS_PER_FAMILY_MAX,
    VOICE_DIRECT_TURN_CHANNEL_DATA_HEADER_LEN,
};
use tokio::io::Interest;

use super::priority::PacketClass;
use crate::direct::ice::{Route, SocketId};
use crate::direct::stun::looks_like_stun;
use crate::direct::turn::TurnInput;
use crate::direct::{LinkCore, Outgoing};

pub const VIRTUAL_PEER: SocketAddr =
    SocketAddr::new(IpAddr::V6(Ipv6Addr::new(0x0100, 0, 0, 0, 0, 0, 0, 1)), 9);
pub const SOCKETS_MAX: usize =
    VOICE_DIRECT_HOST_SOCKETS_MAX + 2 * VOICE_DIRECT_RELAY_SOCKETS_PER_FAMILY_MAX;
pub const RECV_SCRATCH_BYTES: usize = 64 * 1024;
pub const RECV_SEGMENTS_MAX: usize = 64;
pub const FAILED_ROUTES_MAX: usize = 32;
pub const PACKET_BYTES_MAX: usize = 1_500;
const QUIC_FIXED_BIT: u8 = 0x40;
const CHANNEL_DATA_HEADER: usize = VOICE_DIRECT_TURN_CHANNEL_DATA_HEADER_LEN;
const SOCKET_RETRIES_MAX: usize = 4;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SocketRole {
    Host,
    Relay,
}

pub struct SocketEntry {
    pub id: SocketId,
    pub local: SocketAddr,
    pub ifindex: u32,
    pub role: SocketRole,
    io: tokio::net::UdpSocket,
    state: UdpSocketState,
    closed: AtomicBool,
}

impl fmt::Debug for SocketEntry {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("SocketEntry")
            .field("id", &self.id)
            .field("role", &self.role)
            .field("ipv4", &self.local.is_ipv4())
            .finish_non_exhaustive()
    }
}

impl SocketEntry {
    pub fn bind(
        id: SocketId,
        local: SocketAddr,
        ifindex: u32,
        role: SocketRole,
    ) -> io::Result<Self> {
        let socket = socket2::Socket::new(
            socket2::Domain::for_address(local),
            socket2::Type::DGRAM,
            Some(socket2::Protocol::UDP),
        )?;
        if local.is_ipv6() {
            socket.set_only_v6(true)?;
        }
        socket.set_nonblocking(true)?;
        pin_interface(&socket, local, ifindex)?;
        socket.bind(&socket2::SockAddr::from(SocketAddr::new(local.ip(), 0)))?;
        #[cfg(windows)]
        disable_udp_resets(&socket)?;
        let socket: std::net::UdpSocket = socket.into();
        let state = UdpSocketState::new((&socket).into())?;
        let local = socket.local_addr()?;
        Ok(Self {
            id,
            local,
            ifindex,
            role,
            io: tokio::net::UdpSocket::from_std(socket)?,
            state,
            closed: AtomicBool::new(false),
        })
    }

    fn send(
        &self,
        destination: SocketAddr,
        ecn: Option<EcnCodepoint>,
        contents: &[u8],
    ) -> io::Result<()> {
        self.io.try_io(Interest::WRITABLE, || {
            self.send_now(destination, ecn, contents)
        })
    }

    fn send_now(
        &self,
        destination: SocketAddr,
        ecn: Option<EcnCodepoint>,
        contents: &[u8],
    ) -> io::Result<()> {
        #[cfg(target_os = "linux")]
        if self.ifindex != 0 {
            return linux::send_pinned(
                &self.io,
                destination,
                self.local.ip(),
                self.ifindex,
                self.state.dscp(),
                ecn,
                contents,
            );
        }
        let transmit = Transmit {
            destination,
            ecn,
            contents,
            segment_size: None,
            src_ip: None,
        };
        self.state.try_send((&self.io).into(), &transmit)
    }

    pub fn close(&self) {
        self.closed.store(true, Ordering::Release);
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RelayRoute {
    pub server: SocketAddr,
    pub channel: u16,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SendRoute {
    pub route: Route,
    pub relay: Option<RelayRoute>,
}

#[derive(Debug, Clone, Default)]
pub struct PathSnapshot {
    pub generation: u64,
    pub send: Option<SendRoute>,
    pub accept: Vec<Route>,
    pub channels: Vec<(SocketId, u16, SocketAddr)>,
    pub servers: Vec<(SocketId, SocketAddr)>,
}

#[derive(Debug, Clone, Copy)]
struct Segment {
    start: usize,
    len: usize,
    ecn: Option<EcnCodepoint>,
}

struct RecvState {
    scratch: Box<[u8]>,
    queue: VecDeque<Segment>,
    cursor: usize,
}

#[derive(Debug, Default)]
pub struct IceSocketCounters {
    pub dropped_unknown: AtomicU64,
    pub dropped_no_route: AtomicU64,
    pub dropped_oversize: AtomicU64,
    pub dropped_channel: AtomicU64,
    pub stun_in: AtomicU64,
    pub quic_in: AtomicU64,
}

pub struct IceSocket {
    sockets: ArcSwap<Vec<Arc<SocketEntry>>>,
    snapshot: ArcSwap<PathSnapshot>,
    core: Arc<Mutex<LinkCore>>,
    recv: Mutex<RecvState>,
    recv_waker: Mutex<Option<std::task::Waker>>,
    port: u16,
    epoch: Instant,
    last_quic_rx: AtomicU64,
    moved_quic_rx: AtomicU64,
    moved_route: Mutex<Option<Route>>,
    dscp: AtomicU8,
    failed_routes: ArrayQueue<Route>,
    wake: tokio::sync::Notify,
    pub counters: IceSocketCounters,
    #[cfg(windows)]
    flow: Mutex<Option<(Route, super::priority::qwave::Flow)>>,
}

impl fmt::Debug for IceSocket {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("IceSocket")
            .field("sockets", &self.sockets.load().len())
            .finish_non_exhaustive()
    }
}

impl IceSocket {
    #[must_use]
    pub fn new(core: Arc<Mutex<LinkCore>>, default_port: u16) -> Self {
        Self {
            sockets: ArcSwap::from_pointee(Vec::new()),
            snapshot: ArcSwap::from_pointee(PathSnapshot::default()),
            core,
            recv: Mutex::new(RecvState {
                scratch: vec![0; RECV_SCRATCH_BYTES].into_boxed_slice(),
                queue: VecDeque::with_capacity(RECV_SEGMENTS_MAX),
                cursor: 0,
            }),
            recv_waker: Mutex::new(None),
            port: default_port,
            epoch: Instant::now(),
            last_quic_rx: AtomicU64::new(0),
            moved_quic_rx: AtomicU64::new(0),
            moved_route: Mutex::new(None),
            dscp: AtomicU8::new(0),
            failed_routes: ArrayQueue::new(FAILED_ROUTES_MAX),
            wake: tokio::sync::Notify::new(),
            counters: IceSocketCounters::default(),
            #[cfg(windows)]
            flow: Mutex::new(None),
        }
    }

    #[must_use]
    pub fn core(&self) -> &Arc<Mutex<LinkCore>> {
        &self.core
    }

    pub fn add_socket(&self, entry: SocketEntry) -> bool {
        let current = self.sockets.load_full();
        if current.len() >= SOCKETS_MAX || current.iter().any(|socket| socket.id == entry.id) {
            return false;
        }
        if let Some(class) = PacketClass::from_dscp(self.dscp.load(Ordering::Relaxed)) {
            mark_entry(&entry, class);
        }
        let mut next = Vec::with_capacity(current.len() + 1);
        next.extend(current.iter().cloned());
        next.push(Arc::new(entry));
        self.sockets.store(Arc::new(next));
        let waker = self
            .recv_waker
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .take();
        if let Some(waker) = waker {
            waker.wake();
        }
        true
    }

    pub fn remove_socket(&self, id: SocketId) -> Option<Arc<SocketEntry>> {
        let current = self.sockets.load_full();
        let removed = current.iter().find(|socket| socket.id == id).cloned()?;
        removed.close();
        let next: Vec<Arc<SocketEntry>> = current
            .iter()
            .filter(|socket| socket.id != id)
            .cloned()
            .collect();
        self.sockets.store(Arc::new(next));
        Some(removed)
    }

    #[must_use]
    pub fn sockets(&self) -> Arc<Vec<Arc<SocketEntry>>> {
        self.sockets.load_full()
    }

    #[must_use]
    pub fn entry(&self, id: SocketId) -> Option<Arc<SocketEntry>> {
        self.sockets
            .load()
            .iter()
            .find(|socket| socket.id == id)
            .cloned()
    }

    #[must_use]
    pub fn snapshot(&self) -> Arc<PathSnapshot> {
        self.snapshot.load_full()
    }

    #[must_use]
    pub fn path_generation(&self) -> u64 {
        self.snapshot.load().generation
    }

    pub fn publish(&self, core: &LinkCore) {
        let previous = self.snapshot.load();
        let mut accept = Vec::with_capacity(8);
        core.agent.accepted_routes(&mut accept);
        let mut channels = Vec::new();
        let mut servers = Vec::new();
        for relay in &core.relays {
            servers.push((relay.socket, relay.client.server()));
            relay
                .client
                .channels(|channel, peer| channels.push((relay.socket, channel, peer)));
        }
        let send = core.agent.current_path().and_then(|path| {
            if !path.route.relay {
                return Some(SendRoute {
                    route: path.route,
                    relay: None,
                });
            }
            let relay = core.relay(path.route.socket)?;
            let channel = relay.client.bound_channel(path.route.remote)?;
            Some(SendRoute {
                route: path.route,
                relay: Some(RelayRoute {
                    server: relay.client.server(),
                    channel,
                }),
            })
        });
        let generation = if previous.send.map(|send| send.route) == send.map(|send| send.route) {
            previous.generation
        } else {
            previous.generation.wrapping_add(1)
        };
        if previous.send == send
            && previous.accept == accept
            && previous.channels == channels
            && previous.servers == servers
        {
            return;
        }
        self.snapshot.store(Arc::new(PathSnapshot {
            generation,
            send,
            accept,
            channels,
            servers,
        }));
        self.wake.notify_one();
    }

    #[must_use]
    pub fn last_quic_rx(&self) -> Option<Instant> {
        let micros = self.last_quic_rx.load(Ordering::Acquire);
        (micros != 0).then(|| self.epoch + std::time::Duration::from_micros(micros))
    }

    #[must_use]
    pub fn moved_route(&self, within: std::time::Duration) -> Option<Route> {
        let micros = self.moved_quic_rx.load(Ordering::Acquire);
        if micros == 0 {
            return None;
        }
        let at = self.epoch + std::time::Duration::from_micros(micros);
        if at.elapsed() >= within {
            return None;
        }
        *self
            .moved_route
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
    }

    fn park_recv(&self, cx: &Context<'_>) {
        let mut slot = self
            .recv_waker
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        if !slot
            .as_ref()
            .is_some_and(|waker| waker.will_wake(cx.waker()))
        {
            *slot = Some(cx.waker().clone());
        }
    }

    fn epoch_micros(&self) -> u64 {
        u64::try_from(self.epoch.elapsed().as_micros())
            .unwrap_or(u64::MAX)
            .max(1)
    }

    fn stamp_quic_rx(&self, snapshot: &PathSnapshot, route: Route) {
        if snapshot.send.is_some_and(|send| send.route == route) {
            self.last_quic_rx
                .store(self.epoch_micros(), Ordering::Release);
            return;
        }
        *self
            .moved_route
            .lock()
            .unwrap_or_else(PoisonError::into_inner) = Some(route);
        self.moved_quic_rx
            .store(self.epoch_micros(), Ordering::Release);
    }

    pub fn take_failed_route(&self) -> Option<Route> {
        self.failed_routes.pop()
    }

    pub async fn woken(&self) {
        self.wake.notified().await;
    }

    pub fn mark(&self, class: PacketClass) {
        self.dscp.store(class.dscp(), Ordering::Relaxed);
        for entry in self.sockets.load().iter() {
            mark_entry(entry, class);
        }
        #[cfg(windows)]
        {
            let flow = self.flow.lock().unwrap_or_else(PoisonError::into_inner);
            if let Some((_, flow)) = flow.as_ref() {
                flow.set(class);
            }
        }
    }

    #[cfg(windows)]
    pub fn refresh_flow(&self) {
        use std::os::windows::io::AsRawSocket;
        let snapshot = self.snapshot.load();
        let mut flow = self.flow.lock().unwrap_or_else(PoisonError::into_inner);
        let wanted = snapshot.send.map(|send| send.route);
        if flow.as_ref().map(|(route, _)| *route) == wanted {
            return;
        }
        *flow = None;
        let Some(send) = snapshot.send else {
            return;
        };
        let Some(class) = PacketClass::from_dscp(self.dscp.load(Ordering::Relaxed)) else {
            return;
        };
        let Some(entry) = self.entry(send.route.socket) else {
            return;
        };
        let destination = send.relay.map_or(send.route.remote, |relay| relay.server);
        if let Some(added) =
            super::priority::qwave::Flow::add(entry.io.as_raw_socket(), destination, class)
        {
            *flow = Some((send.route, added));
        }
    }

    #[cfg(not(windows))]
    pub fn refresh_flow(&self) {}

    #[cfg(windows)]
    pub fn drop_flow(&self) {
        *self.flow.lock().unwrap_or_else(PoisonError::into_inner) = None;
    }

    #[cfg(not(windows))]
    pub fn drop_flow(&self) {}

    pub fn flush(&self, outgoing: &mut Vec<Outgoing>) {
        for transmit in outgoing.drain(..) {
            let Some(entry) = self.entry(transmit.socket) else {
                continue;
            };
            let sent = match entry.send(transmit.destination, None, &transmit.bytes) {
                Err(error) if error.kind() == io::ErrorKind::WouldBlock => {
                    entry.send_now(transmit.destination, None, &transmit.bytes)
                }
                sent => sent,
            };
            match sent {
                Ok(()) => {}
                Err(error) if error.kind() == io::ErrorKind::WouldBlock => {}
                Err(error) => {
                    if let Some(route) = transmit.route.filter(|_| route_error(&error)) {
                        let _ = self.failed_routes.push(route);
                        self.wake.notify_one();
                    }
                }
            }
        }
    }

    fn accepted(snapshot: &PathSnapshot, route: Route) -> bool {
        snapshot.accept.contains(&route)
    }

    fn process(&self, entry: &SocketEntry, state: &mut RecvState, meta: RecvMeta) {
        let snapshot = self.snapshot.load();
        let server = snapshot
            .servers
            .iter()
            .find(|(socket, _)| *socket == entry.id)
            .map(|(_, server)| *server);
        let stride = if meta.stride == 0 {
            meta.len
        } else {
            meta.stride
        };
        let mut offset = 0;
        let mut core: Option<std::sync::MutexGuard<'_, LinkCore>> = None;
        let now = Instant::now();
        while offset < meta.len && state.queue.len() < RECV_SEGMENTS_MAX {
            let len = stride.min(meta.len - offset);
            let start = offset;
            offset += len;
            let segment = &state.scratch[start..start + len];
            if segment.is_empty() {
                continue;
            }
            if Some(meta.addr) == server {
                let first = segment[0];
                if (0x40..=0x4F).contains(&first) {
                    if len < CHANNEL_DATA_HEADER {
                        self.counters
                            .dropped_channel
                            .fetch_add(1, Ordering::Relaxed);
                        continue;
                    }
                    let number = u16::from_be_bytes([segment[0], segment[1]]);
                    let payload_len = usize::from(u16::from_be_bytes([segment[2], segment[3]]));
                    let Some(peer) = snapshot
                        .channels
                        .iter()
                        .find(|(socket, channel, _)| *socket == entry.id && *channel == number)
                        .map(|(_, _, peer)| *peer)
                    else {
                        self.counters
                            .dropped_channel
                            .fetch_add(1, Ordering::Relaxed);
                        continue;
                    };
                    if CHANNEL_DATA_HEADER + payload_len > len {
                        self.counters
                            .dropped_channel
                            .fetch_add(1, Ordering::Relaxed);
                        continue;
                    }
                    let payload_start = start + CHANNEL_DATA_HEADER;
                    self.peer_payload(
                        &snapshot,
                        entry,
                        state,
                        &mut core,
                        now,
                        peer,
                        payload_start,
                        payload_len,
                    );
                    continue;
                }
                if looks_like_stun(segment) {
                    let guard = core.get_or_insert_with(|| {
                        self.core.lock().unwrap_or_else(PoisonError::into_inner)
                    });
                    let input = guard.relay_mut(entry.id).map(|relay| {
                        match relay.client.handle_input(
                            now,
                            meta.addr,
                            &state.scratch[start..start + len],
                        ) {
                            TurnInput::Peer { peer, payload } => {
                                let base = state.scratch.as_ptr() as usize;
                                Some(Some((
                                    peer,
                                    payload.as_ptr() as usize - base,
                                    payload.len(),
                                )))
                            }
                            TurnInput::Handled => Some(None),
                            TurnInput::Ignored => None,
                        }
                    });
                    let Some(Some(peer_slice)) = input else {
                        self.counters.stun_in.fetch_add(1, Ordering::Relaxed);
                        guard.agent.handle_stun(
                            now,
                            entry.id,
                            false,
                            meta.addr,
                            &state.scratch[start..start + len],
                        );
                        continue;
                    };
                    if let Some((peer, payload_start, payload_len)) = peer_slice {
                        self.peer_payload(
                            &snapshot,
                            entry,
                            state,
                            &mut core,
                            now,
                            peer,
                            payload_start,
                            payload_len,
                        );
                    }
                    continue;
                }
                self.counters
                    .dropped_unknown
                    .fetch_add(1, Ordering::Relaxed);
                continue;
            }
            if looks_like_stun(segment) {
                self.counters.stun_in.fetch_add(1, Ordering::Relaxed);
                let guard = core.get_or_insert_with(|| {
                    self.core.lock().unwrap_or_else(PoisonError::into_inner)
                });
                guard.agent.handle_stun(
                    now,
                    entry.id,
                    false,
                    meta.addr,
                    &state.scratch[start..start + len],
                );
                continue;
            }
            if segment[0] & QUIC_FIXED_BIT == 0 {
                self.counters
                    .dropped_unknown
                    .fetch_add(1, Ordering::Relaxed);
                continue;
            }
            let route = Route {
                socket: entry.id,
                relay: false,
                remote: meta.addr,
            };
            if Self::accepted(&snapshot, route) {
                self.queue_quic(state, &snapshot, route, start, len, meta.ecn);
            } else {
                self.counters
                    .dropped_no_route
                    .fetch_add(1, Ordering::Relaxed);
                let guard = core.get_or_insert_with(|| {
                    self.core.lock().unwrap_or_else(PoisonError::into_inner)
                });
                guard.agent.probe_source(now, entry.id, false, meta.addr);
            }
        }
        if let Some(mut guard) = core {
            let mut outgoing = Vec::new();
            guard.drain_outgoing(&mut outgoing);
            self.publish(&guard);
            drop(guard);
            self.flush(&mut outgoing);
            self.wake.notify_one();
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn peer_payload<'a>(
        &'a self,
        snapshot: &PathSnapshot,
        entry: &SocketEntry,
        state: &mut RecvState,
        core: &mut Option<std::sync::MutexGuard<'a, LinkCore>>,
        now: Instant,
        peer: SocketAddr,
        start: usize,
        len: usize,
    ) {
        let payload = &state.scratch[start..start + len];
        if payload.is_empty() {
            return;
        }
        if looks_like_stun(payload) {
            self.counters.stun_in.fetch_add(1, Ordering::Relaxed);
            let guard = core
                .get_or_insert_with(|| self.core.lock().unwrap_or_else(PoisonError::into_inner));
            guard.agent.handle_stun(now, entry.id, true, peer, payload);
            return;
        }
        if payload[0] & QUIC_FIXED_BIT == 0 {
            self.counters
                .dropped_unknown
                .fetch_add(1, Ordering::Relaxed);
            return;
        }
        let route = Route {
            socket: entry.id,
            relay: true,
            remote: peer,
        };
        if Self::accepted(snapshot, route) {
            self.queue_quic(state, snapshot, route, start, len, None);
        } else {
            self.counters
                .dropped_no_route
                .fetch_add(1, Ordering::Relaxed);
            let guard = core
                .get_or_insert_with(|| self.core.lock().unwrap_or_else(PoisonError::into_inner));
            guard.agent.probe_source(now, entry.id, true, peer);
        }
    }

    #[allow(clippy::too_many_arguments)]
    fn queue_quic(
        &self,
        state: &mut RecvState,
        snapshot: &PathSnapshot,
        route: Route,
        start: usize,
        len: usize,
        ecn: Option<EcnCodepoint>,
    ) {
        if len > PACKET_BYTES_MAX {
            self.counters
                .dropped_oversize
                .fetch_add(1, Ordering::Relaxed);
            return;
        }
        self.counters.quic_in.fetch_add(1, Ordering::Relaxed);
        self.stamp_quic_rx(snapshot, route);
        state.queue.push_back(Segment { start, len, ecn });
    }

    fn receive_one(
        &self,
        entry: &SocketEntry,
        state: &mut RecvState,
        cx: &mut Context<'_>,
    ) -> bool {
        for _ in 0..SOCKET_RETRIES_MAX {
            match entry.io.poll_recv_ready(cx) {
                Poll::Pending => return false,
                Poll::Ready(Err(_)) => return false,
                Poll::Ready(Ok(())) => {}
            }
            let mut meta = [RecvMeta::default()];
            let result = {
                let mut bufs = [IoSliceMut::new(&mut state.scratch)];
                entry.io.try_io(Interest::READABLE, || {
                    entry.state.recv((&entry.io).into(), &mut bufs, &mut meta)
                })
            };
            match result {
                Ok(count) if count > 0 => {
                    self.process(entry, state, meta[0]);
                    return true;
                }
                Ok(_) => return false,
                Err(error) if error.kind() == io::ErrorKind::WouldBlock => {}
                Err(_) => {}
            }
        }
        false
    }
}

fn route_error(error: &io::Error) -> bool {
    matches!(
        error.kind(),
        io::ErrorKind::HostUnreachable
            | io::ErrorKind::NetworkUnreachable
            | io::ErrorKind::AddrNotAvailable
            | io::ErrorKind::PermissionDenied
    )
}

fn mark_entry(entry: &SocketEntry, class: PacketClass) {
    #[cfg(unix)]
    let _ = entry.state.set_dscp((&entry.io).into(), class.dscp());
    #[cfg(not(unix))]
    let _ = (entry, class);
}

struct SelectedPoller {
    socket: Arc<IceSocket>,
}

impl fmt::Debug for SelectedPoller {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter
            .debug_struct("SelectedPoller")
            .finish_non_exhaustive()
    }
}

impl UdpPoller for SelectedPoller {
    fn poll_writable(self: Pin<&mut Self>, cx: &mut Context<'_>) -> Poll<io::Result<()>> {
        let snapshot = self.socket.snapshot.load();
        let Some(send) = snapshot.send else {
            return Poll::Ready(Ok(()));
        };
        let Some(entry) = self.socket.entry(send.route.socket) else {
            return Poll::Ready(Ok(()));
        };
        entry.io.poll_send_ready(cx)
    }
}

impl AsyncUdpSocket for IceSocket {
    fn create_io_poller(self: Arc<Self>) -> Pin<Box<dyn UdpPoller>> {
        Box::pin(SelectedPoller { socket: self })
    }

    fn try_send(&self, transmit: &Transmit<'_>) -> io::Result<()> {
        if transmit.destination != VIRTUAL_PEER {
            return Ok(());
        }
        let snapshot = self.snapshot.load();
        let Some(send) = snapshot.send else {
            self.counters
                .dropped_no_route
                .fetch_add(1, Ordering::Relaxed);
            return Ok(());
        };
        let Some(entry) = self.entry(send.route.socket) else {
            return Ok(());
        };
        let result = match send.relay {
            None => entry.send(send.route.remote, transmit.ecn, transmit.contents),
            Some(relay) => {
                let Ok(len) = u16::try_from(transmit.contents.len()) else {
                    return Ok(());
                };
                let mut framed = Vec::with_capacity(CHANNEL_DATA_HEADER + transmit.contents.len());
                framed.extend_from_slice(&relay.channel.to_be_bytes());
                framed.extend_from_slice(&len.to_be_bytes());
                framed.extend_from_slice(transmit.contents);
                entry.send(relay.server, None, &framed)
            }
        };
        match result {
            Ok(()) => Ok(()),
            Err(error) if error.kind() == io::ErrorKind::WouldBlock => Err(error),
            Err(error) => {
                if route_error(&error) {
                    let _ = self.failed_routes.push(send.route);
                    self.wake.notify_one();
                }
                Ok(())
            }
        }
    }

    fn poll_recv(
        &self,
        cx: &mut Context<'_>,
        bufs: &mut [IoSliceMut<'_>],
        meta: &mut [RecvMeta],
    ) -> Poll<io::Result<usize>> {
        let mut state = self.recv.lock().unwrap_or_else(PoisonError::into_inner);
        let capacity = bufs.len().min(meta.len());
        let mut filled = 0;
        loop {
            while filled < capacity {
                let Some(segment) = state.queue.pop_front() else {
                    break;
                };
                let target = &mut bufs[filled];
                if segment.len > target.len() {
                    self.counters
                        .dropped_oversize
                        .fetch_add(1, Ordering::Relaxed);
                    continue;
                }
                target[..segment.len]
                    .copy_from_slice(&state.scratch[segment.start..segment.start + segment.len]);
                meta[filled] = RecvMeta {
                    addr: VIRTUAL_PEER,
                    len: segment.len,
                    stride: segment.len,
                    ecn: segment.ecn,
                    dst_ip: None,
                };
                filled += 1;
            }
            if filled == capacity || !state.queue.is_empty() {
                return Poll::Ready(Ok(filled));
            }
            let sockets = self.sockets.load_full();
            if sockets.is_empty() {
                return if filled > 0 {
                    Poll::Ready(Ok(filled))
                } else {
                    self.park_recv(cx);
                    Poll::Pending
                };
            }
            let count = sockets.len();
            let start = state.cursor % count;
            let mut progressed = false;
            for step in 0..count {
                let entry = &sockets[(start + step) % count];
                if entry.closed.load(Ordering::Acquire) {
                    continue;
                }
                if self.receive_one(entry, &mut state, cx) {
                    state.cursor = (start + step + 1) % count;
                    progressed = true;
                    break;
                }
            }
            if !progressed {
                return if filled > 0 {
                    Poll::Ready(Ok(filled))
                } else {
                    self.park_recv(cx);
                    Poll::Pending
                };
            }
        }
    }

    fn local_addr(&self) -> io::Result<SocketAddr> {
        Ok(SocketAddr::new(
            IpAddr::V6(Ipv6Addr::UNSPECIFIED),
            self.port,
        ))
    }

    fn may_fragment(&self) -> bool {
        false
    }

    fn max_transmit_segments(&self) -> usize {
        1
    }

    fn max_receive_segments(&self) -> usize {
        1
    }
}

#[cfg(target_vendor = "apple")]
fn pin_interface(socket: &socket2::Socket, local: SocketAddr, ifindex: u32) -> io::Result<()> {
    let Some(index) = std::num::NonZeroU32::new(ifindex) else {
        return Ok(());
    };
    if local.is_ipv4() {
        socket.bind_device_by_index_v4(Some(index))
    } else {
        socket.bind_device_by_index_v6(Some(index))
    }
}

#[cfg(windows)]
fn pin_interface(socket: &socket2::Socket, local: SocketAddr, ifindex: u32) -> io::Result<()> {
    use std::os::windows::io::AsRawSocket;
    use windows_sys::Win32::Networking::WinSock::{SOCKET, setsockopt};
    const IPPROTO_IP: i32 = 0;
    const IPPROTO_IPV6: i32 = 41;
    const IP_UNICAST_IF: i32 = 31;
    const IPV6_UNICAST_IF: i32 = 31;
    if ifindex == 0 {
        return Ok(());
    }
    let raw = socket.as_raw_socket() as SOCKET;
    let (level, option, value) = if local.is_ipv4() {
        (IPPROTO_IP, IP_UNICAST_IF, ifindex.to_be())
    } else {
        (IPPROTO_IPV6, IPV6_UNICAST_IF, ifindex)
    };
    let result = unsafe {
        setsockopt(
            raw,
            level,
            option,
            (&raw const value).cast(),
            size_of::<u32>() as i32,
        )
    };
    if result != 0 {
        return Err(io::Error::last_os_error());
    }
    Ok(())
}

#[cfg(not(any(target_vendor = "apple", windows)))]
fn pin_interface(_socket: &socket2::Socket, _local: SocketAddr, _ifindex: u32) -> io::Result<()> {
    Ok(())
}

#[cfg(windows)]
fn disable_udp_resets(socket: &socket2::Socket) -> io::Result<()> {
    use std::os::windows::io::AsRawSocket;
    use windows_sys::Win32::Networking::WinSock::{SOCKET, WSAIoctl};
    const SIO_UDP_CONNRESET: u32 = 0x9800_000C;
    const SIO_UDP_NETRESET: u32 = 0x9800_000F;
    let raw = socket.as_raw_socket() as SOCKET;
    for code in [SIO_UDP_CONNRESET, SIO_UDP_NETRESET] {
        let off: u32 = 0;
        let mut returned: u32 = 0;
        let result = unsafe {
            WSAIoctl(
                raw,
                code,
                (&raw const off).cast(),
                size_of::<u32>() as u32,
                std::ptr::null_mut(),
                0,
                &raw mut returned,
                std::ptr::null_mut(),
                None,
            )
        };
        if result != 0 {
            return Err(io::Error::last_os_error());
        }
    }
    Ok(())
}

#[cfg(target_os = "linux")]
mod linux {
    use std::io;
    use std::mem::size_of;
    use std::net::{IpAddr, SocketAddr};
    use std::os::fd::AsRawFd;

    use ::quinn::udp::EcnCodepoint;

    #[repr(C, align(8))]
    struct Control([u8; 128]);

    pub(super) fn send_pinned(
        socket: &tokio::net::UdpSocket,
        destination: SocketAddr,
        source: IpAddr,
        ifindex: u32,
        dscp: u8,
        ecn: Option<EcnCodepoint>,
        contents: &[u8],
    ) -> io::Result<()> {
        let destination = socket2::SockAddr::from(destination);
        let mut iov = libc::iovec {
            iov_base: contents.as_ptr().cast_mut().cast(),
            iov_len: contents.len(),
        };
        let mut control = Control([0; 128]);
        let mut message: libc::msghdr = unsafe { std::mem::zeroed() };
        message.msg_name = destination.as_ptr().cast_mut().cast();
        message.msg_namelen = destination.len();
        message.msg_iov = &raw mut iov;
        message.msg_iovlen = 1;
        message.msg_control = control.0.as_mut_ptr().cast();
        message.msg_controllen = control.0.len();
        let traffic_class = libc::c_int::from(dscp << 2) | ecn.map_or(0, |ecn| ecn as libc::c_int);
        let mut used = 0usize;
        unsafe {
            let mut header = libc::CMSG_FIRSTHDR(&raw const message);
            match source {
                IpAddr::V4(v4) => {
                    let info = libc::in_pktinfo {
                        ipi_ifindex: ifindex as libc::c_int,
                        ipi_spec_dst: libc::in_addr {
                            s_addr: u32::from_ne_bytes(v4.octets()),
                        },
                        ipi_addr: libc::in_addr { s_addr: 0 },
                    };
                    (*header).cmsg_level = libc::IPPROTO_IP;
                    (*header).cmsg_type = libc::IP_PKTINFO;
                    (*header).cmsg_len = libc::CMSG_LEN(size_of::<libc::in_pktinfo>() as u32) as _;
                    std::ptr::write_unaligned(
                        libc::CMSG_DATA(header).cast::<libc::in_pktinfo>(),
                        info,
                    );
                    used += libc::CMSG_SPACE(size_of::<libc::in_pktinfo>() as u32) as usize;
                    header = libc::CMSG_NXTHDR(&raw const message, header);
                    (*header).cmsg_level = libc::IPPROTO_IP;
                    (*header).cmsg_type = libc::IP_TOS;
                    (*header).cmsg_len = libc::CMSG_LEN(size_of::<libc::c_int>() as u32) as _;
                    std::ptr::write_unaligned(
                        libc::CMSG_DATA(header).cast::<libc::c_int>(),
                        traffic_class,
                    );
                    used += libc::CMSG_SPACE(size_of::<libc::c_int>() as u32) as usize;
                }
                IpAddr::V6(v6) => {
                    let info = libc::in6_pktinfo {
                        ipi6_addr: libc::in6_addr {
                            s6_addr: v6.octets(),
                        },
                        ipi6_ifindex: ifindex,
                    };
                    (*header).cmsg_level = libc::IPPROTO_IPV6;
                    (*header).cmsg_type = libc::IPV6_PKTINFO;
                    (*header).cmsg_len = libc::CMSG_LEN(size_of::<libc::in6_pktinfo>() as u32) as _;
                    std::ptr::write_unaligned(
                        libc::CMSG_DATA(header).cast::<libc::in6_pktinfo>(),
                        info,
                    );
                    used += libc::CMSG_SPACE(size_of::<libc::in6_pktinfo>() as u32) as usize;
                    header = libc::CMSG_NXTHDR(&raw const message, header);
                    (*header).cmsg_level = libc::IPPROTO_IPV6;
                    (*header).cmsg_type = libc::IPV6_TCLASS;
                    (*header).cmsg_len = libc::CMSG_LEN(size_of::<libc::c_int>() as u32) as _;
                    std::ptr::write_unaligned(
                        libc::CMSG_DATA(header).cast::<libc::c_int>(),
                        traffic_class,
                    );
                    used += libc::CMSG_SPACE(size_of::<libc::c_int>() as u32) as usize;
                }
            }
        }
        message.msg_controllen = used as _;
        let sent = unsafe { libc::sendmsg(socket.as_raw_fd(), &raw const message, 0) };
        if sent < 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }
}
