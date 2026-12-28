// SPDX-License-Identifier: AGPL-3.0-or-later

use std::future::{Future, pending};
use std::net::{IpAddr, SocketAddr};
use std::pin::Pin;
use std::sync::{Arc, Mutex, PoisonError};
use std::time::Duration;

use fluxer_voice_protocol::direct::{
    DirectFamily, DirectHello, DirectIceCandidate, DirectIceServer, DirectIceUrlKind, DirectPath,
    DirectRole, DirectRoomMode, DirectStatusReason, VOICE_DIRECT_HELLO_MS, VOICE_DIRECT_ID_BYTES,
    VOICE_DIRECT_RELAY_SOCKETS_PER_FAMILY_MAX, VOICE_DIRECT_RENOMINATE_MS, VOICE_DIRECT_SILENCE_MS,
    VOICE_DIRECT_TURN_CLOSE_MS, voice_direct_ice_url_parse,
};
use fluxer_voice_protocol::quic::endpoint::{
    SelfSignedCert, direct_server_config, generate_direct_cert,
};
use fluxer_voice_protocol::signalling::VOICE_CERTIFICATE_SHA256_BYTES;
use tokio::sync::mpsc;
use tokio::time::Instant;
use zeroize::Zeroizing;

use super::ice::{CheckPacer, IceAgent, IceConfig, IceCredentials, IceEvent, IceFailure, SocketId};
use super::interfaces::{
    DefaultRoutes, LocalAddress, default_routes, host_addresses, local_addresses,
};
use super::netmon::NetworkSubscription;
use super::turn::{TurnClient, TurnCredentials, TurnEvent, TurnUnavailable};
use super::{LinkCore, Relay};
use crate::transport::driver::CLOSE_DRAIN_TIMEOUT;
use crate::transport::ice_socket::{IceSocket, SocketEntry, SocketRole};
use crate::transport::quinn::{ConnectError, QuinnTransport};

pub const LINK_COMMANDS_MAX: usize = 64;
pub const LINK_EVENTS_MAX: usize = 256;
pub const LINK_SOCKET_IDS_MAX: u8 = 240;

const SILENCE: Duration = Duration::from_millis(VOICE_DIRECT_SILENCE_MS as u64);
const RENOMINATE: Duration = Duration::from_millis(VOICE_DIRECT_RENOMINATE_MS as u64);
const HELLO: Duration = Duration::from_millis(VOICE_DIRECT_HELLO_MS as u64);
const TURN_CLOSE: Duration = Duration::from_millis(VOICE_DIRECT_TURN_CLOSE_MS as u64);
const CONSENT_FRESH: Duration = Duration::from_secs(6);
const WATCH_TICK: Duration = Duration::from_millis(100);
const TURN_SKIPPED_MAX: usize = 16;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct LinkKey {
    pub direct_id: [u8; VOICE_DIRECT_ID_BYTES],
    pub generation: u32,
    pub slot: u8,
}

#[derive(Clone)]
pub struct LinkSpec {
    pub key: LinkKey,
    pub mode: DirectRoomMode,
    pub role: DirectRole,
    pub relay_only: bool,
    pub probe: Duration,
    pub servers_rev: u32,
    pub servers: Vec<DirectIceServer>,
    pub capabilities: u64,
}

impl std::fmt::Debug for LinkSpec {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkSpec")
            .field("key", &self.key)
            .field("mode", &self.mode)
            .field("role", &self.role)
            .field("relay_only", &self.relay_only)
            .field("servers_rev", &self.servers_rev)
            .finish_non_exhaustive()
    }
}

pub struct RemoteOffer {
    pub ice_generation: u16,
    pub credentials: IceCredentials,
    pub fingerprint: [u8; VOICE_CERTIFICATE_SHA256_BYTES],
    pub renomination: bool,
}

impl std::fmt::Debug for RemoteOffer {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("RemoteOffer")
            .field("ice_generation", &self.ice_generation)
            .field("renomination", &self.renomination)
            .finish_non_exhaustive()
    }
}

#[derive(Debug)]
pub enum LinkCommand {
    RemoteOffer(RemoteOffer),
    RemoteCandidate {
        ice_generation: u16,
        candidate: Option<DirectIceCandidate>,
    },
    IceServers {
        servers_rev: u32,
        servers: Vec<DirectIceServer>,
    },
    Frozen(bool),
    Close,
}

pub struct LocalOffer {
    pub ice_generation: u16,
    pub ufrag: String,
    pub pwd: Zeroizing<String>,
    pub fingerprint: [u8; VOICE_CERTIFICATE_SHA256_BYTES],
    pub renomination: bool,
}

impl std::fmt::Debug for LocalOffer {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LocalOffer")
            .field("ice_generation", &self.ice_generation)
            .finish_non_exhaustive()
    }
}

pub enum LinkEvent {
    LocalOffer(LocalOffer),
    LocalCandidate {
        ice_generation: u16,
        candidate: Option<DirectIceCandidate>,
    },
    Checking {
        ice_generation: u16,
    },
    Connected {
        ice_generation: u16,
        path: DirectPath,
        family: DirectFamily,
        transport: Box<QuinnTransport>,
    },
    PathChanged {
        ice_generation: u16,
        path: DirectPath,
        family: DirectFamily,
    },
    Silent {
        ice_generation: u16,
    },
    Resumed {
        ice_generation: u16,
    },
    Closed {
        ice_generation: u16,
        reason: DirectStatusReason,
    },
    Released,
}

impl std::fmt::Debug for LinkEvent {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let name = match self {
            Self::LocalOffer(_) => "LocalOffer",
            Self::LocalCandidate { .. } => "LocalCandidate",
            Self::Checking { .. } => "Checking",
            Self::Connected { .. } => "Connected",
            Self::PathChanged { .. } => "PathChanged",
            Self::Silent { .. } => "Silent",
            Self::Resumed { .. } => "Resumed",
            Self::Closed { .. } => "Closed",
            Self::Released => "Released",
        };
        formatter.write_str(name)
    }
}

pub struct LinkHandle {
    pub key: LinkKey,
    commands: mpsc::Sender<LinkCommand>,
}

impl std::fmt::Debug for LinkHandle {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkHandle")
            .field("key", &self.key)
            .finish_non_exhaustive()
    }
}

impl LinkHandle {
    pub fn send(&self, command: LinkCommand) -> bool {
        self.commands.try_send(command).is_ok()
    }

    pub fn close(&self) {
        let _ = self.commands.try_send(LinkCommand::Close);
    }
}

impl Drop for LinkHandle {
    fn drop(&mut self) {
        let _ = self.commands.try_send(LinkCommand::Close);
    }
}

pub type LinkEvents = mpsc::Sender<(LinkKey, LinkEvent)>;

pub fn spawn(spec: LinkSpec, pacer: Arc<Mutex<CheckPacer>>, events: LinkEvents) -> LinkHandle {
    let (commands, inbox) = mpsc::channel(LINK_COMMANDS_MAX);
    let key = spec.key;
    drop(tokio::spawn(async move {
        let mut link = match Link::start(spec, pacer, events.clone()) {
            Ok(link) => link,
            Err(()) => {
                let _ = events
                    .send((
                        key,
                        LinkEvent::Closed {
                            ice_generation: 1,
                            reason: DirectStatusReason::Ice,
                        },
                    ))
                    .await;
                let _ = events.send((key, LinkEvent::Released)).await;
                return;
            }
        };
        link.run(inbox).await;
        link.release().await;
        let _ = events.send((key, LinkEvent::Released)).await;
    }));
    LinkHandle { key, commands }
}

type Dial = Pin<Box<dyn Future<Output = Result<QuinnTransport, ConnectError>> + Send>>;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct HostBinding {
    socket: SocketId,
    address: LocalAddress,
}

struct Link {
    spec: LinkSpec,
    pacer: Arc<Mutex<CheckPacer>>,
    events: LinkEvents,
    core: Arc<Mutex<LinkCore>>,
    socket: Arc<IceSocket>,
    endpoint: quinn::Endpoint,
    cert: Arc<SelfSignedCert>,
    hosts: Vec<HostBinding>,
    defaults: DefaultRoutes,
    next_socket: u8,
    remote_generation: u16,
    remote_fingerprint: Option<[u8; VOICE_CERTIFICATE_SHA256_BYTES]>,
    dial: Option<Dial>,
    dial_started: bool,
    connected: bool,
    path_generation: u64,
    silent: bool,
    renominated_at: Option<Instant>,
    restarted_at: Option<Instant>,
    probe_deadline: Instant,
    closed: Option<DirectStatusReason>,
    netmon: NetworkSubscription,
    mismatch_retried: Vec<IpAddr>,
    turn_skipped: Vec<SocketAddr>,
    frozen: bool,
    held: Held,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
struct Held {
    restart: bool,
    renew: bool,
}

fn server_addresses(
    servers: &[DirectIceServer],
    kind: DirectIceUrlKind,
) -> Vec<(SocketAddr, Option<usize>)> {
    let mut out = Vec::new();
    for (index, server) in servers.iter().enumerate() {
        for url in &server.urls {
            if let Some((url_kind, address)) = voice_direct_ice_url_parse(url)
                && url_kind == kind
            {
                out.push((address, Some(index)));
            }
        }
    }
    out
}

fn turn_credentials(server: &DirectIceServer) -> Option<TurnCredentials> {
    Some(TurnCredentials {
        username: server.username.clone()?,
        password: Zeroizing::new(server.credential.clone()?),
    })
}

impl Link {
    fn start(
        spec: LinkSpec,
        pacer: Arc<Mutex<CheckPacer>>,
        events: LinkEvents,
    ) -> Result<Self, ()> {
        let cert = Arc::new(generate_direct_cert().map_err(|_| ())?);
        let agent = IceAgent::new(IceConfig {
            role: spec.role,
            renomination: true,
            relay_only: spec.relay_only,
        });
        let core = Arc::new(Mutex::new(LinkCore::new(agent)));
        let mut targets: Vec<SocketAddr> = server_addresses(&spec.servers, DirectIceUrlKind::Turn)
            .into_iter()
            .chain(server_addresses(&spec.servers, DirectIceUrlKind::Stun))
            .map(|(address, _)| address)
            .collect();
        targets.dedup();
        let defaults = default_routes(&targets);
        let addresses = local_addresses().unwrap_or_default();
        let mut bindings: Vec<(LocalAddress, bool)> = Vec::new();
        if !spec.relay_only {
            for address in host_addresses(&addresses, defaults) {
                bindings.push((address, true));
            }
        }
        for default in [defaults.v4, defaults.v6].into_iter().flatten() {
            if !bindings.iter().any(|(address, _)| address.ip == default) {
                let known = addresses
                    .iter()
                    .copied()
                    .find(|address| address.ip == default);
                let address = known.unwrap_or(LocalAddress {
                    ip: default,
                    ifindex: 0,
                    kind: super::interfaces::InterfaceKind::Other,
                    temporary: false,
                    deprecated: false,
                });
                bindings.push((address, false));
            }
        }
        let mut entries = Vec::new();
        let mut hosts = Vec::new();
        let mut next_socket = 0u8;
        for (address, candidate) in bindings {
            let id = next_socket;
            let Ok(entry) = SocketEntry::bind(
                id,
                SocketAddr::new(address.ip, 0),
                address.ifindex,
                SocketRole::Host,
            ) else {
                continue;
            };
            next_socket = next_socket.saturating_add(1);
            hosts.push(HostBinding {
                socket: id,
                address,
            });
            entries.push((entry, candidate));
        }
        if entries.is_empty() {
            return Err(());
        }
        let default_port = entries
            .iter()
            .find(|(entry, _)| {
                Some(entry.local.ip()) == defaults.v6 || Some(entry.local.ip()) == defaults.v4
            })
            .or(entries.first())
            .map_or(0, |(entry, _)| entry.local.port());
        let socket = Arc::new(IceSocket::new(Arc::clone(&core), default_port));
        let now = std::time::Instant::now();
        {
            let mut guard = core.lock().unwrap_or_else(PoisonError::into_inner);
            guard.agent.gather_begin(now);
            for (entry, candidate) in entries {
                let local = entry.local;
                let id = entry.id;
                let cost = hosts
                    .iter()
                    .find(|host| host.socket == id)
                    .map_or(super::ice::NetworkCost::Unknown, |host| {
                        host.address.kind.cost()
                    });
                if !socket.add_socket(entry) {
                    continue;
                }
                if candidate {
                    guard.agent.add_host(id, local, cost);
                }
            }
        }
        let endpoint =
            QuinnTransport::direct_endpoint(Arc::clone(&socket), None).map_err(|_| ())?;
        let probe_deadline = Instant::now() + spec.probe;
        let mut link = Self {
            spec,
            pacer,
            events,
            core,
            socket,
            endpoint,
            cert,
            hosts,
            defaults,
            next_socket,
            remote_generation: 0,
            remote_fingerprint: None,
            dial: None,
            dial_started: false,
            connected: false,
            path_generation: 0,
            silent: false,
            renominated_at: None,
            restarted_at: None,
            probe_deadline,
            closed: None,
            netmon: NetworkSubscription::subscribe(),
            mismatch_retried: Vec::new(),
            turn_skipped: Vec::new(),
            frozen: false,
            held: Held::default(),
        };
        link.gather(now);
        Ok(link)
    }

    fn host_for_family(&self, ipv4: bool) -> Option<HostBinding> {
        let default = if ipv4 {
            self.defaults.v4
        } else {
            self.defaults.v6
        };
        self.hosts
            .iter()
            .copied()
            .find(|host| Some(host.address.ip) == default)
    }

    fn gather(&mut self, now: std::time::Instant) {
        let stun = server_addresses(&self.spec.servers, DirectIceUrlKind::Stun);
        let turn = server_addresses(&self.spec.servers, DirectIceUrlKind::Turn);
        let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
        for ipv4 in [true, false] {
            let Some(host) = self.host_for_family(ipv4) else {
                continue;
            };
            let base = self.socket.entry(host.socket).map(|entry| entry.local);
            if !self.spec.relay_only
                && let (Some(base), Some((server, _))) = (
                    base,
                    stun.iter().find(|(address, _)| address.is_ipv4() == ipv4),
                )
            {
                core.agent.start_srflx(now, host.socket, base, *server);
            }
            let live = core.relays.iter().any(|relay| {
                relay.client.server().is_ipv4() == ipv4
                    && !relay.retiring
                    && !relay.client.finished()
            });
            if !live && let Some((server, credentials)) = self.turn_target(&turn, ipv4) {
                let mut client = TurnClient::new(server, credentials);
                client.allocate(now);
                core.relays.push(Relay {
                    socket: host.socket,
                    client,
                    servers_rev: self.spec.servers_rev,
                    retiring: false,
                    held: true,
                });
                core.agent.gather_hold();
            }
        }
    }

    fn turn_target(
        &self,
        turn: &[(SocketAddr, Option<usize>)],
        ipv4: bool,
    ) -> Option<(SocketAddr, TurnCredentials)> {
        turn.iter().find_map(|(address, index)| {
            if address.is_ipv4() != ipv4 || self.turn_skipped.contains(address) {
                return None;
            }
            let credentials = turn_credentials(self.spec.servers.get((*index)?)?)?;
            Some((*address, credentials))
        })
    }

    fn skip_turn(&mut self, address: SocketAddr) -> bool {
        if self.turn_skipped.contains(&address) || self.turn_skipped.len() >= TURN_SKIPPED_MAX {
            return false;
        }
        self.turn_skipped.push(address);
        true
    }

    fn next_turn_server(
        &mut self,
        socket: SocketId,
        ipv4: bool,
        held: bool,
        now: std::time::Instant,
    ) -> bool {
        let turn = server_addresses(&self.spec.servers, DirectIceUrlKind::Turn);
        let Some((server, credentials)) = self.turn_target(&turn, ipv4) else {
            return false;
        };
        let target = if self.hosts.iter().any(|host| host.socket == socket) {
            Some(socket)
        } else {
            self.drop_relay_socket(socket);
            self.open_relay_socket(ipv4)
        };
        let Some(target) = target else {
            return false;
        };
        let mut client = TurnClient::new(server, credentials);
        client.allocate(now);
        let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
        core.relays.push(Relay {
            socket: target,
            client,
            servers_rev: self.spec.servers_rev,
            retiring: false,
            held,
        });
        true
    }

    async fn emit(&mut self, event: LinkEvent) {
        let _ = self.events.send((self.spec.key, event)).await;
    }

    async fn announce_offer(&mut self) {
        let (ice_generation, ufrag, pwd) = {
            let core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
            let credentials = core.agent.local_credentials();
            (
                core.agent.ice_generation(),
                credentials.ufrag.clone(),
                Zeroizing::new(credentials.pwd.to_string()),
            )
        };
        self.emit(LinkEvent::LocalOffer(LocalOffer {
            ice_generation,
            ufrag,
            pwd,
            fingerprint: self.cert.sha256,
            renomination: true,
        }))
        .await;
    }

    fn ice_generation(&self) -> u16 {
        self.core
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .agent
            .ice_generation()
    }

    fn hello(&self) -> DirectHello {
        DirectHello {
            direct_id: self.spec.key.direct_id,
            generation: self.spec.key.generation,
            capabilities: self.spec.capabilities,
        }
    }

    async fn run(&mut self, mut inbox: mpsc::Receiver<LinkCommand>) {
        self.announce_offer().await;
        let generation = self.ice_generation();
        self.emit(LinkEvent::Checking {
            ice_generation: generation,
        })
        .await;
        loop {
            let (events, next) = self.step();
            for event in events {
                self.on_ice_event(event).await;
            }
            self.on_turn_events().await;
            if self.closed.is_some() {
                return;
            }
            self.watch_path().await;
            let stalled = !self.connected
                || self
                    .core
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner)
                    .agent
                    .on_retiring_path();
            if stalled && Instant::now() >= self.probe_deadline {
                self.closed = Some(DirectStatusReason::Ice);
                let ice_generation = self.ice_generation();
                self.emit(LinkEvent::Closed {
                    ice_generation,
                    reason: DirectStatusReason::Ice,
                })
                .await;
                return;
            }
            let timer = next
                .map(Instant::from_std)
                .unwrap_or_else(|| Instant::now() + WATCH_TICK)
                .min(Instant::now() + WATCH_TICK);
            let socket = Arc::clone(&self.socket);
            tokio::select! {
                command = inbox.recv() => match command {
                    Some(LinkCommand::Close) | None => {
                        self.closed = Some(DirectStatusReason::Closed);
                        return;
                    }
                    Some(command) => self.on_command(command).await,
                },
                result = poll_dial(&mut self.dial) => {
                    self.dial = None;
                    self.on_dialled(result).await;
                }
                () = socket.woken() => {}
                changed = self.netmon.changed(), if self.netmon.active() => {
                    if changed {
                        self.on_network_change().await;
                    }
                }
                () = tokio::time::sleep_until(timer) => {}
            }
        }
    }

    fn step(&mut self) -> (Vec<IceEvent>, Option<std::time::Instant>) {
        let now = std::time::Instant::now();
        let mut outgoing = Vec::new();
        let mut events = Vec::new();
        let next = {
            let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
            while let Some(route) = self.socket.take_failed_route() {
                core.agent.note_send_failed(route);
            }
            {
                let mut pacer = self.pacer.lock().unwrap_or_else(PoisonError::into_inner);
                core.handle_timeout(now, &mut pacer);
            }
            while let Some(event) = core.agent.poll_event() {
                events.push(event);
            }
            core.drain_outgoing(&mut outgoing);
            self.socket.publish(&core);
            let pacer = self.pacer.lock().unwrap_or_else(PoisonError::into_inner);
            core.next_timeout(&pacer)
        };
        self.socket.flush(&mut outgoing);
        self.socket.refresh_flow();
        (events, next)
    }

    async fn on_ice_event(&mut self, event: IceEvent) {
        let ice_generation = self.ice_generation();
        match event {
            IceEvent::LocalCandidate(candidate) => {
                self.emit(LinkEvent::LocalCandidate {
                    ice_generation,
                    candidate: Some(candidate),
                })
                .await;
            }
            IceEvent::EndOfCandidates => {
                self.emit(LinkEvent::LocalCandidate {
                    ice_generation,
                    candidate: None,
                })
                .await;
            }
            IceEvent::RelayPeer { socket, peer } => {
                let now = std::time::Instant::now();
                let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
                let ready = match core.relay_mut(socket) {
                    Some(relay) if !relay.retiring => {
                        relay.client.ensure_permission(now, peer.ip());
                        relay.client.bind_channel(now, peer);
                        relay.client.permission_installed(peer.ip())
                    }
                    _ => false,
                };
                if ready {
                    core.agent.relay_peer_ready(socket, peer);
                }
            }
            IceEvent::Selected(path) => {
                if !path.provisional && self.spec.role == DirectRole::Controlling {
                    self.start_dial();
                }
                self.retire_relays_after_selection();
            }
            IceEvent::Deselected => {}
            IceEvent::ConsentExpired => {
                self.closed = Some(DirectStatusReason::ConsentExpired);
                self.emit(LinkEvent::Closed {
                    ice_generation,
                    reason: DirectStatusReason::ConsentExpired,
                })
                .await;
            }
            IceEvent::Failed(
                IceFailure::RoleConflict | IceFailure::Exhausted | IceFailure::RestartBudget,
            ) => {
                self.closed = Some(DirectStatusReason::Ice);
                self.emit(LinkEvent::Closed {
                    ice_generation,
                    reason: DirectStatusReason::Ice,
                })
                .await;
            }
        }
    }

    fn retire_relays_after_selection(&mut self) {
        let now = std::time::Instant::now();
        let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
        core.agent.drop_retiring();
        for relay in &mut core.relays {
            if relay.retiring && !relay.client.finished() {
                relay.client.close(now);
            }
        }
    }

    async fn on_turn_events(&mut self) {
        let events = {
            let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
            std::mem::take(&mut core.turn_events)
        };
        for (source, event) in events {
            let now = std::time::Instant::now();
            match event {
                TurnEvent::AllocationReady { relayed, mapped } => {
                    let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
                    let Some((server, held)) = core
                        .relay_mut(source.socket)
                        .map(|relay| (relay.client.server(), std::mem::take(&mut relay.held)))
                    else {
                        continue;
                    };
                    let cost = self
                        .hosts
                        .iter()
                        .find(|host| host.socket == source.socket)
                        .map_or(super::ice::NetworkCost::Unknown, |host| {
                            host.address.kind.cost()
                        });
                    for address in relayed {
                        core.agent.add_relay(source.socket, address, server, cost);
                    }
                    if let (Some(mapped), false) = (mapped, self.spec.relay_only) {
                        let base = self.socket.entry(source.socket).map(|entry| entry.local);
                        let host_socket =
                            self.hosts.iter().any(|host| host.socket == source.socket);
                        if let (Some(base), true) = (base, host_socket)
                            && !core.agent.has_srflx(mapped.is_ipv4())
                        {
                            core.agent.add_srflx(source.socket, base, mapped, server);
                        }
                    }
                    if held {
                        core.agent.gather_release();
                    }
                }
                TurnEvent::AllocationMismatch => {
                    self.reopen_relay(source.socket, now);
                }
                TurnEvent::Unavailable(unavailable) => {
                    let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
                    let failed = core.relay(source.socket).map(|relay| {
                        (
                            relay.client.server().is_ipv4(),
                            relay.client.origin(),
                            relay.client.server(),
                        )
                    });
                    let held = core.relays.iter().any(|relay| {
                        relay.socket == source.socket && relay.client.finished() && relay.held
                    });
                    core.relays
                        .retain(|relay| relay.socket != source.socket || !relay.client.finished());
                    drop(core);
                    let moved = match (unavailable, failed) {
                        (TurnUnavailable::Capacity, Some((ipv4, origin, server))) => {
                            let skipped = self.skip_turn(origin);
                            let skipped = self.skip_turn(server) || skipped;
                            skipped && self.next_turn_server(source.socket, ipv4, held, now)
                        }
                        _ => false,
                    };
                    if moved {
                        continue;
                    }
                    if held {
                        self.core
                            .lock()
                            .unwrap_or_else(PoisonError::into_inner)
                            .agent
                            .gather_release();
                    }
                    self.drop_relay_socket(source.socket);
                    if let Some((ipv4, _, _)) = failed {
                        self.keep_retiring_relays(ipv4);
                    }
                }
                TurnEvent::AllocationLost => {
                    let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
                    let lost = core
                        .relay(source.socket)
                        .map(|relay| (relay.client.server().is_ipv4(), relay.retiring));
                    core.agent.remove_relay(source.socket);
                    core.remove_relays(|relay| relay.socket == source.socket);
                    drop(core);
                    self.drop_relay_socket(source.socket);
                    if let Some((ipv4, false)) = lost {
                        self.allocate_relay(ipv4, now);
                    }
                }
                TurnEvent::PermissionFailed { ip } => {
                    let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
                    core.agent.relay_peer_failed(source.socket, ip);
                }
                TurnEvent::Released => {
                    let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
                    core.agent.remove_relay(source.socket);
                    core.remove_relays(|relay| relay.socket == source.socket);
                    drop(core);
                    self.drop_relay_socket(source.socket);
                }
            }
        }
        let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
        let ready: Vec<(SocketId, SocketAddr)> = core
            .relays
            .iter()
            .flat_map(|relay| {
                let socket = relay.socket;
                let mut peers = Vec::new();
                relay.client.channels(|_, peer| {
                    if relay.client.permission_installed(peer.ip()) {
                        peers.push((socket, peer));
                    }
                });
                peers
            })
            .collect();
        for (socket, peer) in ready {
            core.agent.relay_peer_ready(socket, peer);
        }
    }

    fn drop_relay_socket(&mut self, socket: SocketId) {
        if self.hosts.iter().any(|host| host.socket == socket) {
            return;
        }
        if let Some(entry) = self.socket.remove_socket(socket) {
            drop(entry);
        }
    }

    fn relay_sockets(&self, ipv4: bool) -> usize {
        self.socket
            .sockets()
            .iter()
            .filter(|entry| entry.role == SocketRole::Relay && entry.local.is_ipv4() == ipv4)
            .count()
    }

    fn open_relay_socket(&mut self, ipv4: bool) -> Option<SocketId> {
        if self.relay_sockets(ipv4) >= VOICE_DIRECT_RELAY_SOCKETS_PER_FAMILY_MAX
            || self.next_socket >= LINK_SOCKET_IDS_MAX
        {
            return None;
        }
        let host = self.host_for_family(ipv4)?;
        let id = self.next_socket;
        let entry = SocketEntry::bind(
            id,
            SocketAddr::new(host.address.ip, 0),
            host.address.ifindex,
            SocketRole::Relay,
        )
        .ok()?;
        self.next_socket = self.next_socket.saturating_add(1);
        self.socket.add_socket(entry).then_some(id)
    }

    fn reopen_relay(&mut self, socket: SocketId, now: std::time::Instant) {
        let (server, ipv4, held) = {
            let core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
            let Some(relay) = core.relay(socket) else {
                return;
            };
            (
                relay.client.server(),
                relay.client.server().is_ipv4(),
                relay.held,
            )
        };
        {
            let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
            core.relays.retain(|relay| relay.socket != socket);
        }
        self.drop_relay_socket(socket);
        let credentials = if self.mismatch_retried.contains(&server.ip()) {
            None
        } else {
            self.mismatch_retried.push(server.ip());
            server_addresses(&self.spec.servers, DirectIceUrlKind::Turn)
                .into_iter()
                .find(|(address, _)| *address == server)
                .and_then(|(_, index)| index)
                .and_then(|index| turn_credentials(&self.spec.servers[index]))
        };
        let fresh = credentials
            .as_ref()
            .and_then(|_| self.open_relay_socket(ipv4));
        match (fresh, credentials) {
            (Some(fresh), Some(credentials)) => {
                let mut client = TurnClient::new(server, credentials);
                client.allocate(now);
                let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
                core.relays.push(Relay {
                    socket: fresh,
                    client,
                    servers_rev: self.spec.servers_rev,
                    retiring: false,
                    held,
                });
            }
            _ => {
                if held {
                    self.core
                        .lock()
                        .unwrap_or_else(PoisonError::into_inner)
                        .agent
                        .gather_release();
                }
                self.keep_retiring_relays(ipv4);
            }
        }
    }

    fn keep_retiring_relays(&mut self, ipv4: bool) {
        let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
        let renewing = core.relays.iter().any(|relay| {
            relay.client.server().is_ipv4() == ipv4 && !relay.retiring && !relay.client.finished()
        });
        if renewing {
            return;
        }
        let kept: Vec<SocketId> = core
            .relays
            .iter_mut()
            .filter(|relay| {
                relay.client.server().is_ipv4() == ipv4
                    && relay.retiring
                    && !relay.client.finished()
            })
            .map(|relay| {
                relay.retiring = false;
                relay.socket
            })
            .collect();
        for socket in kept {
            core.agent.unretire_relay(socket);
        }
    }

    fn allocate_relay(&mut self, ipv4: bool, now: std::time::Instant) -> bool {
        let turn = server_addresses(&self.spec.servers, DirectIceUrlKind::Turn);
        let Some((server, credentials)) = self.turn_target(&turn, ipv4) else {
            return false;
        };
        let Some(fresh) = self.open_relay_socket(ipv4) else {
            return false;
        };
        let mut client = TurnClient::new(server, credentials);
        client.allocate(now);
        let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
        core.relays.push(Relay {
            socket: fresh,
            client,
            servers_rev: self.spec.servers_rev,
            retiring: false,
            held: true,
        });
        core.agent.gather_hold();
        true
    }

    fn renew_relays(&mut self, now: std::time::Instant) {
        for ipv4 in [true, false] {
            let old: Vec<SocketId> = {
                let core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
                core.relays
                    .iter()
                    .filter(|relay| relay.client.server().is_ipv4() == ipv4 && !relay.retiring)
                    .map(|relay| relay.socket)
                    .collect()
            };
            if !self.allocate_relay(ipv4, now) {
                continue;
            }
            let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
            for relay in &mut core.relays {
                if old.contains(&relay.socket) {
                    relay.retiring = true;
                }
            }
            for socket in old {
                core.agent.retire_relay(socket);
            }
        }
    }

    fn start_dial(&mut self) {
        if self.dial_started || self.connected {
            return;
        }
        let Some(fingerprint) = self.remote_fingerprint else {
            return;
        };
        self.dial_started = true;
        let endpoint = self.endpoint.clone();
        let cert = Arc::clone(&self.cert);
        let hello = self.hello();
        self.dial = Some(Box::pin(async move {
            tokio::time::timeout(
                HELLO,
                QuinnTransport::connect_direct(endpoint, fingerprint, &cert, hello),
            )
            .await
            .unwrap_or(Err(ConnectError::DirectHello))
        }));
    }

    fn start_accept(&mut self) {
        if self.dial_started || self.connected {
            return;
        }
        let Some(fingerprint) = self.remote_fingerprint else {
            return;
        };
        let Ok(server) = direct_server_config(fingerprint, &self.cert) else {
            return;
        };
        self.endpoint.set_server_config(Some(server));
        self.dial_started = true;
        let endpoint = self.endpoint.clone();
        let hello = self.hello();
        let remaining = self
            .probe_deadline
            .saturating_duration_since(Instant::now())
            + HELLO;
        self.dial = Some(Box::pin(async move {
            tokio::time::timeout(remaining, QuinnTransport::accept_direct(endpoint, hello))
                .await
                .unwrap_or(Err(ConnectError::DirectIncoming))
        }));
    }

    async fn on_dialled(&mut self, result: Result<QuinnTransport, ConnectError>) {
        let ice_generation = self.ice_generation();
        match result {
            Ok(transport) => {
                let path = {
                    let core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
                    core.agent.current_path()
                };
                let Some(path) = path else {
                    self.closed = Some(DirectStatusReason::Ice);
                    self.emit(LinkEvent::Closed {
                        ice_generation,
                        reason: DirectStatusReason::Ice,
                    })
                    .await;
                    return;
                };
                self.connected = true;
                self.path_generation = self.socket.path_generation();
                self.emit(LinkEvent::Connected {
                    ice_generation,
                    path: path.path,
                    family: path.family,
                    transport: Box::new(transport),
                })
                .await;
            }
            Err(error) => {
                let reason = match error {
                    ConnectError::DirectHello | ConnectError::Alpn => DirectStatusReason::Hello,
                    _ => DirectStatusReason::Quic,
                };
                self.closed = Some(reason);
                self.emit(LinkEvent::Closed {
                    ice_generation,
                    reason,
                })
                .await;
            }
        }
    }

    async fn watch_path(&mut self) {
        if !self.connected {
            return;
        }
        let generation = self.socket.path_generation();
        if generation != self.path_generation {
            self.path_generation = generation;
            let path = self
                .core
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .agent
                .current_path();
            if let Some(path) = path {
                let _ = self
                    .endpoint
                    .rebind_abstract(Arc::clone(&self.socket) as Arc<dyn quinn::AsyncUdpSocket>);
                let ice_generation = self.ice_generation();
                self.emit(LinkEvent::PathChanged {
                    ice_generation,
                    path: path.path,
                    family: path.family,
                })
                .await;
            }
        }
        let now = Instant::now();
        let last = self.socket.last_quic_rx().map(Instant::from_std);
        let quiet = last.map_or(Duration::MAX, |last| now.saturating_duration_since(last));
        let ice_generation = self.ice_generation();
        if quiet >= SILENCE {
            if !self.silent {
                self.silent = true;
                self.emit(LinkEvent::Silent { ice_generation }).await;
            }
        } else if self.silent {
            self.silent = false;
            self.renominated_at = None;
            self.restarted_at = None;
            self.emit(LinkEvent::Resumed { ice_generation }).await;
        }
        if quiet >= RENOMINATE && self.spec.role == DirectRole::Controlling {
            let due = self
                .renominated_at
                .is_none_or(|at| now.saturating_duration_since(at) >= RENOMINATE);
            let moved = self.socket.moved_route(RENOMINATE);
            let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
            let renominated = due
                && match moved {
                    Some(route) => core.agent.renominate_to(now.into_std(), route),
                    None => {
                        core.agent.consent_fresh(now.into_std(), CONSENT_FRESH)
                            && core.agent.renominate(
                                now.into_std(),
                                self.spec.mode == DirectRoomMode::Mesh && quiet >= SILENCE,
                            )
                    }
                };
            if renominated {
                self.renominated_at = Some(now);
            }
            drop(core);
        }
        if self.spec.mode == DirectRoomMode::Mesh
            && quiet >= SILENCE * 2
            && self
                .restarted_at
                .is_none_or(|at| now.saturating_duration_since(at) >= self.spec.probe)
        {
            self.restarted_at = Some(now);
            self.local_restart(false).await;
        }
    }

    fn next_ice_generation(&self) -> u16 {
        self.ice_generation()
            .max(self.remote_generation)
            .saturating_add(1)
    }

    async fn local_restart(&mut self, renew: bool) {
        if self.frozen {
            self.held.restart = true;
            self.held.renew |= renew;
            return;
        }
        if renew {
            self.renew_relays(std::time::Instant::now());
        }
        let next = self.next_ice_generation();
        self.restart(next).await;
    }

    async fn set_frozen(&mut self, frozen: bool) {
        if self.frozen == frozen {
            return;
        }
        self.frozen = frozen;
        if frozen {
            return;
        }
        let held = std::mem::take(&mut self.held);
        if held.restart {
            self.local_restart(held.renew).await;
        }
    }

    async fn restart(&mut self, ice_generation: u16) {
        let now = std::time::Instant::now();
        let result = {
            let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
            core.agent.restart(now, ice_generation)
        };
        if result.is_err() {
            self.closed = Some(DirectStatusReason::Ice);
            self.emit(LinkEvent::Closed {
                ice_generation,
                reason: DirectStatusReason::Ice,
            })
            .await;
            return;
        }
        self.probe_deadline = Instant::now() + self.spec.probe;
        self.announce_offer().await;
        self.emit(LinkEvent::Checking { ice_generation }).await;
    }

    async fn on_network_change(&mut self) {
        let addresses = local_addresses().unwrap_or_default();
        let targets: Vec<SocketAddr> = server_addresses(&self.spec.servers, DirectIceUrlKind::Turn)
            .into_iter()
            .chain(server_addresses(&self.spec.servers, DirectIceUrlKind::Stun))
            .map(|(address, _)| address)
            .collect();
        let defaults = default_routes(&targets);
        let wanted = if self.spec.relay_only {
            Vec::new()
        } else {
            host_addresses(&addresses, defaults)
        };
        let lost: Vec<HostBinding> = self
            .hosts
            .iter()
            .copied()
            .filter(|host| {
                !addresses
                    .iter()
                    .any(|address| address.ip == host.address.ip)
            })
            .collect();
        let mut added: Vec<(LocalAddress, bool)> = wanted
            .iter()
            .copied()
            .filter(|address| !self.hosts.iter().any(|host| host.address.ip == address.ip))
            .map(|address| (address, true))
            .collect();
        let cheaper = added.iter().any(|(address, _)| {
            self.hosts
                .iter()
                .all(|host| address.kind.cost() < host.address.kind.cost())
        });
        for default in [defaults.v4, defaults.v6].into_iter().flatten() {
            let bound = self
                .hosts
                .iter()
                .any(|host| host.address.ip == default && !lost.contains(host));
            if bound || added.iter().any(|(address, _)| address.ip == default) {
                continue;
            }
            let address = addresses
                .iter()
                .copied()
                .find(|address| address.ip == default)
                .unwrap_or(LocalAddress {
                    ip: default,
                    ifindex: 0,
                    kind: super::interfaces::InterfaceKind::Other,
                    temporary: false,
                    deprecated: false,
                });
            added.push((address, false));
        }
        let stranded: Vec<SocketId> = self
            .socket
            .sockets()
            .iter()
            .filter(|entry| {
                entry.role == SocketRole::Relay
                    && !addresses
                        .iter()
                        .any(|address| address.ip == entry.local.ip())
            })
            .map(|entry| entry.id)
            .collect();
        if lost.is_empty()
            && stranded.is_empty()
            && added.is_empty()
            && defaults == self.defaults
            && !cheaper
        {
            return;
        }
        self.defaults = defaults;
        {
            let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
            for host in &lost {
                core.agent.remove_socket(host.socket);
                core.remove_relays(|relay| relay.socket == host.socket);
            }
            for id in &stranded {
                core.agent.remove_relay(*id);
                core.remove_relays(|relay| relay.socket == *id);
            }
        }
        for host in &lost {
            self.socket.remove_socket(host.socket);
            self.hosts.retain(|binding| binding.socket != host.socket);
        }
        for id in stranded {
            self.socket.remove_socket(id);
        }
        self.local_restart(false).await;
        if self.closed.is_some() {
            return;
        }
        let now = std::time::Instant::now();
        let mut fresh = Vec::new();
        for (address, candidate) in added {
            if self.next_socket >= LINK_SOCKET_IDS_MAX {
                break;
            }
            let id = self.next_socket;
            let Ok(entry) = SocketEntry::bind(
                id,
                SocketAddr::new(address.ip, 0),
                address.ifindex,
                SocketRole::Host,
            ) else {
                continue;
            };
            self.next_socket = self.next_socket.saturating_add(1);
            let local = entry.local;
            if self.socket.add_socket(entry) {
                self.hosts.push(HostBinding {
                    socket: id,
                    address,
                });
                if candidate {
                    fresh.push((id, local, address.kind.cost()));
                }
            }
        }
        {
            let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
            for (id, local, cost) in fresh {
                core.agent.add_host(id, local, cost);
            }
        }
        self.gather(now);
    }

    async fn on_command(&mut self, command: LinkCommand) {
        match command {
            LinkCommand::RemoteOffer(offer) => self.on_remote_offer(offer).await,
            LinkCommand::RemoteCandidate {
                ice_generation,
                candidate,
            } => {
                let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
                core.agent
                    .add_remote_candidate(ice_generation, candidate.as_ref());
            }
            LinkCommand::IceServers {
                servers_rev,
                servers,
            } => {
                if servers_rev <= self.spec.servers_rev {
                    return;
                }
                self.spec.servers_rev = servers_rev;
                self.spec.servers = servers;
                self.turn_skipped.clear();
                if self.spec.role == DirectRole::Controlling {
                    self.local_restart(true).await;
                }
            }
            LinkCommand::Frozen(frozen) => self.set_frozen(frozen).await,
            LinkCommand::Close => self.closed = Some(DirectStatusReason::Closed),
        }
    }

    async fn on_remote_offer(&mut self, offer: RemoteOffer) {
        if let Some(fingerprint) = self.remote_fingerprint
            && fingerprint != offer.fingerprint
        {
            self.closed = Some(DirectStatusReason::Hello);
            let ice_generation = self.ice_generation();
            self.emit(LinkEvent::Closed {
                ice_generation,
                reason: DirectStatusReason::Hello,
            })
            .await;
            return;
        }
        if offer.ice_generation < self.remote_generation {
            return;
        }
        self.remote_fingerprint = Some(offer.fingerprint);
        let local = self.ice_generation();
        if offer.ice_generation > local {
            let stale = {
                let core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
                core.relays
                    .iter()
                    .any(|relay| !relay.retiring && relay.servers_rev < self.spec.servers_rev)
            };
            if stale {
                self.renew_relays(std::time::Instant::now());
            }
            self.restart(offer.ice_generation).await;
            if self.closed.is_some() {
                return;
            }
        }
        self.remote_generation = offer.ice_generation;
        {
            let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
            core.agent
                .set_remote(offer.ice_generation, offer.credentials, offer.renomination);
        }
        if self.spec.role == DirectRole::Controlled {
            self.start_accept();
        }
    }

    async fn release(&mut self) {
        self.dial = None;
        self.endpoint.close(quinn::VarInt::from_u32(0), b"");
        let _ = tokio::time::timeout(CLOSE_DRAIN_TIMEOUT, self.endpoint.wait_idle()).await;
        let now = std::time::Instant::now();
        {
            let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
            for relay in &mut core.relays {
                relay.client.close(now);
            }
        }
        let deadline = Instant::now() + TURN_CLOSE;
        loop {
            let (done, next) = {
                let mut outgoing = Vec::new();
                let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
                for relay in &mut core.relays {
                    relay.client.handle_timeout(std::time::Instant::now());
                }
                core.drain_outgoing(&mut outgoing);
                core.turn_events.clear();
                drop(core);
                self.socket.flush(&mut outgoing);
                let core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
                let done = core.relays.iter().all(|relay| relay.client.finished());
                let next = core
                    .relays
                    .iter()
                    .filter_map(|relay| relay.client.poll_timeout())
                    .min();
                (done, next)
            };
            if done || Instant::now() >= deadline {
                break;
            }
            let wake = next.map_or(deadline, Instant::from_std).min(deadline);
            let socket = Arc::clone(&self.socket);
            tokio::select! {
                () = socket.woken() => {}
                () = tokio::time::sleep_until(wake) => {}
            }
        }
        self.socket.drop_flow();
        let ids: Vec<SocketId> = self.socket.sockets().iter().map(|entry| entry.id).collect();
        for id in ids {
            self.socket.remove_socket(id);
        }
        let mut core = self.core.lock().unwrap_or_else(PoisonError::into_inner);
        core.relays.clear();
    }
}

async fn poll_dial(dial: &mut Option<Dial>) -> Result<QuinnTransport, ConnectError> {
    match dial.as_mut() {
        Some(dial) => dial.as_mut().await,
        None => pending().await,
    }
}
