// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::net::SocketAddr;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::direct::{
    DirectCandidateKind, DirectFamily, DirectIceCandidate, DirectPath, DirectRole,
    VOICE_DIRECT_BACKUP_PAIRS_MAX, VOICE_DIRECT_BACKUP_PING_MS, VOICE_DIRECT_CHECK_RTO_MS,
    VOICE_DIRECT_CHECK_TRANSMISSIONS_MAX, VOICE_DIRECT_CONSENT_EXPIRY_MS,
    VOICE_DIRECT_CONSENT_INTERVAL_MS, VOICE_DIRECT_CONSENT_JITTER_PERMILLE,
    VOICE_DIRECT_END_OF_CANDIDATES_MS, VOICE_DIRECT_ICE_RESTART_WINDOW_MS,
    VOICE_DIRECT_ICE_RESTARTS_MAX, VOICE_DIRECT_LOCAL_CANDIDATES_MAX,
    VOICE_DIRECT_LOCAL_HOST_CANDIDATES_MAX, VOICE_DIRECT_LOCAL_RELAY_CANDIDATES_MAX,
    VOICE_DIRECT_LOCAL_SRFLX_CANDIDATES_MAX, VOICE_DIRECT_PACING_MS, VOICE_DIRECT_PAIRS_MAX,
    VOICE_DIRECT_PWD_LEN_LOCAL, VOICE_DIRECT_REMOTE_CANDIDATES_MAX, VOICE_DIRECT_UFRAG_LEN_LOCAL,
    VOICE_DIRECT_UFRAG_LEN_MAX, VOICE_DIRECT_UNKNOWN_SOURCE_PROBE_MS,
    VOICE_DIRECT_UNKNOWN_SOURCES_MAX,
};
use zeroize::Zeroizing;

use super::stun::{
    ATTR_ICE_CONTROLLED, ATTR_ICE_CONTROLLING, ATTR_NOMINATION, ATTR_PRIORITY, ATTR_USE_CANDIDATE,
    ATTR_USERNAME, ATTR_XOR_MAPPED_ADDRESS, Class, ERROR_BAD_REQUEST, ERROR_ROLE_CONFLICT,
    ERROR_UNAUTHORIZED, METHOD_BINDING, Message, MessageBuilder, Retransmit, TransactionId,
    TransactionTimer, Transactions, new_transaction_id, random_bytes,
};

pub type SocketId = u8;

pub const TYPE_PREF_HOST: u32 = 126;
pub const TYPE_PREF_PRFLX: u32 = 110;
pub const TYPE_PREF_SRFLX: u32 = 100;
pub const TYPE_PREF_RELAY: u32 = 0;
pub const COMPONENT: u32 = 1;
pub const FOUNDATION_LEN: usize = 8;
pub const NOMINATE_DELAY: Duration = Duration::from_millis(400);
pub const GATHER_TRANSACTIONS_MAX: usize = 4;
pub const CHECK_TRANSACTIONS_MAX: usize = 64;
pub const TRIGGERED_MAX: usize = VOICE_DIRECT_PAIRS_MAX;
pub const PENDING_REMOTE_MAX: usize = VOICE_DIRECT_REMOTE_CANDIDATES_MAX;
pub const EVENTS_MAX: usize = 128;
pub const TRANSMITS_MAX: usize = 256;
pub const LOCAL_PRFLX_MAX: usize = VOICE_DIRECT_LOCAL_HOST_CANDIDATES_MAX;

const PACING: Duration = Duration::from_millis(VOICE_DIRECT_PACING_MS as u64);
const CHECK_RTO: Duration = Duration::from_millis(VOICE_DIRECT_CHECK_RTO_MS as u64);
const BACKUP_PING: Duration = Duration::from_millis(VOICE_DIRECT_BACKUP_PING_MS as u64);
const CONSENT_INTERVAL_MS: u64 = VOICE_DIRECT_CONSENT_INTERVAL_MS as u64;
const CONSENT_EXPIRY: Duration = Duration::from_millis(VOICE_DIRECT_CONSENT_EXPIRY_MS as u64);
const END_OF_CANDIDATES: Duration = Duration::from_millis(VOICE_DIRECT_END_OF_CANDIDATES_MS as u64);
const UNKNOWN_SOURCE_PROBE: Duration =
    Duration::from_millis(VOICE_DIRECT_UNKNOWN_SOURCE_PROBE_MS as u64);
const RESTART_WINDOW: Duration = Duration::from_millis(VOICE_DIRECT_ICE_RESTART_WINDOW_MS as u64);
const ICE_CHARS: &[u8; 64] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum NetworkCost {
    Ethernet,
    Wifi,
    Unknown,
    Cellular,
    Vpn,
}

impl NetworkCost {
    const fn rank(self) -> u32 {
        match self {
            Self::Ethernet => 0,
            Self::Wifi => 1,
            Self::Unknown => 2,
            Self::Cellular => 3,
            Self::Vpn => 4,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum LocalKind {
    Host,
    Srflx,
    Prflx,
    Relay,
}

struct EarlyRequest {
    at: Instant,
    route: Route,
    priority: u32,
    nominated: Option<Option<u32>>,
    remote_ufrag: Vec<u8>,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct Route {
    pub socket: SocketId,
    pub relay: bool,
    pub remote: SocketAddr,
}

impl std::fmt::Debug for Route {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("Route")
            .field("socket", &self.socket)
            .field("relay", &self.relay)
            .finish_non_exhaustive()
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub struct SelectedPath {
    pub route: Route,
    pub path: DirectPath,
    pub family: DirectFamily,
    pub provisional: bool,
}

impl std::fmt::Debug for SelectedPath {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("SelectedPath")
            .field("route", &self.route)
            .field("path", &self.path)
            .field("family", &self.family)
            .field("provisional", &self.provisional)
            .finish()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IceFailure {
    RoleConflict,
    Exhausted,
    RestartBudget,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum IceEvent {
    LocalCandidate(DirectIceCandidate),
    EndOfCandidates,
    RelayPeer { socket: SocketId, peer: SocketAddr },
    Selected(SelectedPath),
    Deselected,
    ConsentExpired,
    Failed(IceFailure),
}

pub struct IceTransmit {
    pub route: Route,
    pub bytes: Vec<u8>,
}

impl std::fmt::Debug for IceTransmit {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("IceTransmit")
            .field("route", &self.route)
            .field("len", &self.bytes.len())
            .finish()
    }
}

pub struct IceCredentials {
    pub ufrag: String,
    pub pwd: Zeroizing<String>,
}

impl std::fmt::Debug for IceCredentials {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("IceCredentials(..)")
    }
}

impl IceCredentials {
    #[must_use]
    pub fn generate() -> Self {
        Self {
            ufrag: ice_string(VOICE_DIRECT_UFRAG_LEN_LOCAL),
            pwd: Zeroizing::new(ice_string(VOICE_DIRECT_PWD_LEN_LOCAL)),
        }
    }
}

fn ice_string(len: usize) -> String {
    let mut bytes = vec![0u8; len];
    random_bytes(&mut bytes);
    let text = bytes
        .iter()
        .map(|byte| char::from(ICE_CHARS[usize::from(byte & 63)]))
        .collect();
    zeroize::Zeroize::zeroize(&mut bytes);
    text
}

#[must_use]
pub fn random_u64() -> u64 {
    let mut bytes = [0u8; 8];
    random_bytes(&mut bytes);
    u64::from_be_bytes(bytes)
}

fn jitter_permille() -> u64 {
    let span = u64::from(VOICE_DIRECT_CONSENT_JITTER_PERMILLE) * 2 + 1;
    let low = 1_000 - u64::from(VOICE_DIRECT_CONSENT_JITTER_PERMILLE);
    low + random_u64() % span
}

#[must_use]
pub fn foundation(kind: LocalKind, base: SocketAddr, server: Option<SocketAddr>) -> String {
    let mut hash: u64 = 0xcbf2_9ce4_8422_2325;
    let mut mix = |bytes: &[u8]| {
        for byte in bytes {
            hash ^= u64::from(*byte);
            hash = hash.wrapping_mul(0x0100_0000_01b3);
        }
    };
    mix(&[kind as u8]);
    match base.ip() {
        std::net::IpAddr::V4(v4) => mix(&v4.octets()),
        std::net::IpAddr::V6(v6) => mix(&v6.octets()),
    }
    if let Some(server) = server {
        match server.ip() {
            std::net::IpAddr::V4(v4) => mix(&v4.octets()),
            std::net::IpAddr::V6(v6) => mix(&v6.octets()),
        }
        mix(&server.port().to_be_bytes());
    }
    (0..FOUNDATION_LEN)
        .map(|index| char::from(ICE_CHARS[((hash >> (index * 6)) & 63) as usize]))
        .collect()
}

#[must_use]
pub const fn candidate_priority(type_pref: u32, local_pref: u32) -> u32 {
    (type_pref << 24) + ((local_pref & 0xFFFF) << 8) + (256 - COMPONENT)
}

#[must_use]
pub const fn pair_priority(controlling: u32, controlled: u32) -> u64 {
    let g = controlling as u64;
    let d = controlled as u64;
    let (min, max) = if g < d { (g, d) } else { (d, g) };
    (min << 32) + 2 * max + if g > d { 1 } else { 0 }
}

#[derive(Debug, Clone)]
struct Local {
    kind: LocalKind,
    address: SocketAddr,
    socket: SocketId,
    priority: u32,
    foundation: String,
    cost: NetworkCost,
    announced: bool,
    dead: bool,
    retired: bool,
}

impl Local {
    const fn relay(&self) -> bool {
        matches!(self.kind, LocalKind::Relay)
    }

    fn wire_kind(&self) -> Option<DirectCandidateKind> {
        match self.kind {
            LocalKind::Host => Some(DirectCandidateKind::Host),
            LocalKind::Srflx => Some(DirectCandidateKind::Srflx),
            LocalKind::Relay => Some(DirectCandidateKind::Relay),
            LocalKind::Prflx => None,
        }
    }

    fn pairable(&self) -> bool {
        !self.dead && !self.retired && !matches!(self.kind, LocalKind::Srflx)
    }
}

#[derive(Debug, Clone)]
struct Remote {
    kind: Option<DirectCandidateKind>,
    address: SocketAddr,
    priority: u32,
    foundation: String,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum PairState {
    Frozen,
    Waiting,
    InProgress,
    Succeeded,
    Failed,
}

#[derive(Debug, Clone)]
struct Pair {
    local: usize,
    remote: usize,
    priority: u64,
    state: PairState,
    valid: bool,
    blocked: bool,
    last_response: Option<Instant>,
    next_ping: Option<Instant>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CheckKind {
    Ordinary,
    Nominate { nomination: Option<u32> },
    Consent,
    Backup,
    Probe,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct CheckTag {
    pair: usize,
    kind: CheckKind,
    epoch: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct GatherTag {
    socket: SocketId,
    base: SocketAddr,
    server: SocketAddr,
    epoch: u32,
}

#[derive(Debug, Clone, Copy)]
struct ProbedSource {
    route: Route,
    at: Instant,
}

#[derive(Debug, Clone, Copy)]
pub struct CheckPacer {
    next: Option<Instant>,
}

impl Default for CheckPacer {
    fn default() -> Self {
        Self::new()
    }
}

impl CheckPacer {
    #[must_use]
    pub const fn new() -> Self {
        Self { next: None }
    }

    pub fn take(&mut self, now: Instant) -> bool {
        if self.next.is_some_and(|next| now < next) {
            return false;
        }
        self.next = Some(now + PACING);
        true
    }

    #[must_use]
    pub fn next_slot(&self) -> Option<Instant> {
        self.next
    }
}

#[derive(Debug, Clone, Copy)]
pub struct IceConfig {
    pub role: DirectRole,
    pub renomination: bool,
    pub relay_only: bool,
}

pub struct IceAgent {
    config: IceConfig,
    tie_breaker: u64,
    ice_generation: u16,
    epoch: u32,
    local_credentials: IceCredentials,
    remote_credentials: Option<IceCredentials>,
    remote_renomination: bool,
    locals: Vec<Local>,
    remotes: Vec<Remote>,
    pending_remotes: Vec<DirectIceCandidate>,
    early_requests: Vec<EarlyRequest>,
    remote_done: bool,
    pairs: Vec<Pair>,
    triggered: VecDeque<usize>,
    checks: Transactions<CheckTag>,
    gathers: Transactions<GatherTag>,
    gather_started: Option<Instant>,
    gather_pending: u32,
    gather_done: bool,
    selected: Option<usize>,
    provisional: Option<usize>,
    retiring: Option<SelectedPath>,
    retiring_expiry: Option<Instant>,
    nominate_at: Option<Instant>,
    nominating: bool,
    nomination: u32,
    highest_nomination: u32,
    consent_at: Option<Instant>,
    consent_expired: bool,
    probed: Vec<ProbedSource>,
    restarts: VecDeque<Instant>,
    failed: bool,
    transmits: VecDeque<IceTransmit>,
    events: VecDeque<IceEvent>,
    revision: u64,
}

impl std::fmt::Debug for IceAgent {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("IceAgent")
            .field("ice_generation", &self.ice_generation)
            .field("locals", &self.locals.len())
            .field("remotes", &self.remotes.len())
            .field("pairs", &self.pairs.len())
            .field("selected", &self.selected.is_some())
            .finish_non_exhaustive()
    }
}

impl IceAgent {
    #[must_use]
    pub fn new(config: IceConfig) -> Self {
        Self {
            config,
            tie_breaker: random_u64(),
            ice_generation: 1,
            epoch: 0,
            local_credentials: IceCredentials::generate(),
            remote_credentials: None,
            remote_renomination: false,
            locals: Vec::with_capacity(VOICE_DIRECT_LOCAL_CANDIDATES_MAX),
            remotes: Vec::with_capacity(VOICE_DIRECT_REMOTE_CANDIDATES_MAX),
            pending_remotes: Vec::new(),
            early_requests: Vec::new(),
            remote_done: false,
            pairs: Vec::with_capacity(VOICE_DIRECT_PAIRS_MAX),
            triggered: VecDeque::with_capacity(TRIGGERED_MAX),
            checks: Transactions::new(CHECK_TRANSACTIONS_MAX),
            gathers: Transactions::new(GATHER_TRANSACTIONS_MAX),
            gather_started: None,
            gather_pending: 0,
            gather_done: false,
            selected: None,
            provisional: None,
            retiring: None,
            retiring_expiry: None,
            nominate_at: None,
            nominating: false,
            nomination: 0,
            highest_nomination: 0,
            consent_at: None,
            consent_expired: false,
            probed: Vec::with_capacity(VOICE_DIRECT_UNKNOWN_SOURCES_MAX),
            restarts: VecDeque::with_capacity(VOICE_DIRECT_ICE_RESTARTS_MAX as usize),
            failed: false,
            transmits: VecDeque::new(),
            events: VecDeque::new(),
            revision: 0,
        }
    }

    #[must_use]
    pub fn ice_generation(&self) -> u16 {
        self.ice_generation
    }

    #[must_use]
    pub fn local_credentials(&self) -> &IceCredentials {
        &self.local_credentials
    }

    #[must_use]
    pub fn controlling(&self) -> bool {
        self.config.role == DirectRole::Controlling
    }

    #[must_use]
    pub fn renomination(&self) -> bool {
        self.config.renomination && self.remote_renomination
    }

    #[must_use]
    pub fn relay_only(&self) -> bool {
        self.config.relay_only
    }

    #[must_use]
    pub fn failed(&self) -> bool {
        self.failed
    }

    #[must_use]
    pub fn revision(&self) -> u64 {
        self.revision
    }

    fn push_event(&mut self, event: IceEvent) {
        if self.events.len() < EVENTS_MAX {
            self.events.push_back(event);
        }
    }

    fn push_transmit(&mut self, route: Route, bytes: Vec<u8>) {
        if self.transmits.len() < TRANSMITS_MAX {
            self.transmits.push_back(IceTransmit { route, bytes });
        }
    }

    fn touch(&mut self) {
        self.revision = self.revision.wrapping_add(1);
    }

    #[must_use]
    pub fn poll_event(&mut self) -> Option<IceEvent> {
        self.events.pop_front()
    }

    #[must_use]
    pub fn poll_transmit(&mut self) -> Option<IceTransmit> {
        self.transmits.pop_front()
    }

    fn local_pref(&self, cost: NetworkCost, address: SocketAddr) -> u32 {
        let same = self
            .locals
            .iter()
            .filter(|local| {
                local.kind == LocalKind::Host
                    && local.cost == cost
                    && local.address.is_ipv4() == address.is_ipv4()
            })
            .count();
        let same = u32::try_from(same).unwrap_or(u32::MAX).min(1_000);
        let family = u32::from(address.is_ipv4());
        65_535u32
            .saturating_sub(cost.rank() * 8_192)
            .saturating_sub(same * 2)
            .saturating_sub(family)
    }

    fn count(&self, kind: LocalKind) -> usize {
        self.locals
            .iter()
            .filter(|local| local.kind == kind && !local.dead && !local.retired)
            .count()
    }

    pub fn gather_begin(&mut self, now: Instant) {
        if self.gather_started.is_none() {
            self.gather_started = Some(now);
        }
    }

    pub fn gather_hold(&mut self) {
        self.gather_pending = self.gather_pending.saturating_add(1);
    }

    pub fn gather_release(&mut self) {
        self.gather_pending = self.gather_pending.saturating_sub(1);
    }

    pub fn add_host(&mut self, socket: SocketId, address: SocketAddr, cost: NetworkCost) -> bool {
        if self.config.relay_only
            || self.count(LocalKind::Host) >= VOICE_DIRECT_LOCAL_HOST_CANDIDATES_MAX
            || self
                .locals
                .iter()
                .any(|local| !local.dead && local.address == address)
        {
            return false;
        }
        let priority = candidate_priority(TYPE_PREF_HOST, self.local_pref(cost, address));
        self.add_local(Local {
            kind: LocalKind::Host,
            address,
            socket,
            priority,
            foundation: foundation(LocalKind::Host, address, None),
            cost,
            announced: false,
            dead: false,
            retired: false,
        });
        true
    }

    pub fn start_srflx(
        &mut self,
        now: Instant,
        socket: SocketId,
        base: SocketAddr,
        server: SocketAddr,
    ) {
        if self.config.relay_only || base.is_ipv4() != server.is_ipv4() {
            return;
        }
        let id = new_transaction_id();
        let mut builder = MessageBuilder::new(Class::Request, METHOD_BINDING, id);
        builder.fingerprint();
        let bytes = builder.finish();
        let route = Route {
            socket,
            relay: false,
            remote: server,
        };
        let tag = GatherTag {
            socket,
            base,
            server,
            epoch: self.epoch,
        };
        if self
            .gathers
            .start(now, id, server, bytes.clone(), Retransmit::GATHER, tag)
        {
            self.push_transmit(route, bytes);
        }
    }

    pub fn add_srflx(
        &mut self,
        socket: SocketId,
        base: SocketAddr,
        mapped: SocketAddr,
        server: SocketAddr,
    ) -> bool {
        if self.config.relay_only
            || mapped == base
            || mapped.is_ipv4() != base.is_ipv4()
            || self.count(LocalKind::Srflx) >= VOICE_DIRECT_LOCAL_SRFLX_CANDIDATES_MAX
            || self
                .locals
                .iter()
                .any(|local| !local.dead && local.address == mapped)
            || !fluxer_voice_protocol::direct::voice_direct_candidate_ip_usable(mapped.ip())
        {
            return false;
        }
        let cost = self
            .locals
            .iter()
            .find(|local| local.address == base)
            .map_or(NetworkCost::Unknown, |local| local.cost);
        let priority = candidate_priority(TYPE_PREF_SRFLX, self.local_pref(cost, base));
        self.add_local(Local {
            kind: LocalKind::Srflx,
            address: mapped,
            socket,
            priority,
            foundation: foundation(LocalKind::Srflx, base, Some(server)),
            cost,
            announced: false,
            dead: false,
            retired: false,
        });
        true
    }

    #[must_use]
    pub fn has_srflx(&self, ipv4: bool) -> bool {
        self.locals
            .iter()
            .any(|local| local.kind == LocalKind::Srflx && local.address.is_ipv4() == ipv4)
    }

    pub fn add_relay(
        &mut self,
        socket: SocketId,
        relayed: SocketAddr,
        server: SocketAddr,
        cost: NetworkCost,
    ) -> bool {
        if self.count(LocalKind::Relay) >= VOICE_DIRECT_LOCAL_RELAY_CANDIDATES_MAX
            || self
                .locals
                .iter()
                .any(|local| !local.dead && local.address == relayed)
        {
            return false;
        }
        let local_pref = 65_535u32
            .saturating_sub(cost.rank() * 8_192)
            .saturating_sub(u32::from(relayed.is_ipv4()));
        self.add_local(Local {
            kind: LocalKind::Relay,
            address: relayed,
            socket,
            priority: candidate_priority(TYPE_PREF_RELAY, local_pref),
            foundation: foundation(LocalKind::Relay, relayed, Some(server)),
            cost,
            announced: false,
            dead: false,
            retired: false,
        });
        true
    }

    fn add_local(&mut self, local: Local) {
        self.locals.push(local);
        let index = self.locals.len() - 1;
        self.announce(index);
        if self.locals[index].pairable() {
            for remote in 0..self.remotes.len() {
                self.add_pair(index, remote);
            }
        }
        self.touch();
    }

    fn announce(&mut self, index: usize) {
        let local = &mut self.locals[index];
        if local.announced || local.dead || local.retired {
            return;
        }
        let Some(kind) = local.wire_kind() else {
            return;
        };
        local.announced = true;
        let candidate = DirectIceCandidate {
            foundation: local.foundation.clone(),
            priority: local.priority,
            ip: local.address.ip(),
            port: local.address.port(),
            kind,
        };
        self.push_event(IceEvent::LocalCandidate(candidate));
    }

    pub fn remove_socket(&mut self, socket: SocketId) {
        self.remove_locals(socket, false);
    }

    pub fn remove_relay(&mut self, socket: SocketId) {
        self.remove_locals(socket, true);
    }

    pub fn retire_relay(&mut self, socket: SocketId) {
        for local in &mut self.locals {
            if local.socket == socket && local.relay() {
                local.retired = true;
            }
        }
        self.touch();
    }

    pub fn unretire_relay(&mut self, socket: SocketId) {
        let revived: Vec<usize> = self
            .locals
            .iter()
            .enumerate()
            .filter(|(_, local)| {
                local.socket == socket && local.relay() && local.retired && !local.dead
            })
            .map(|(index, _)| index)
            .collect();
        for index in revived {
            self.locals[index].retired = false;
            self.announce(index);
            for remote in 0..self.remotes.len() {
                self.add_pair(index, remote);
            }
        }
        self.touch();
    }

    fn remove_locals(&mut self, socket: SocketId, relay_only: bool) {
        let removed: Vec<usize> = self
            .locals
            .iter()
            .enumerate()
            .filter(|(_, local)| local.socket == socket && (!relay_only || local.relay()))
            .map(|(index, _)| index)
            .collect();
        if removed.is_empty() {
            return;
        }
        for index in &removed {
            self.locals[*index].dead = true;
        }
        if self
            .retiring
            .is_some_and(|path| path.route.socket == socket && (!relay_only || path.route.relay))
        {
            self.retiring = None;
        }
        let failed: Vec<usize> = self
            .pairs
            .iter()
            .enumerate()
            .filter(|(_, pair)| removed.contains(&pair.local))
            .map(|(index, _)| index)
            .collect();
        for index in failed {
            self.fail_pair(index);
        }
        self.touch();
    }

    pub fn set_remote(
        &mut self,
        ice_generation: u16,
        credentials: IceCredentials,
        renomination: bool,
    ) -> bool {
        if ice_generation != self.ice_generation || self.remote_credentials.is_some() {
            return false;
        }
        self.remote_credentials = Some(credentials);
        self.remote_renomination = renomination;
        let pending = std::mem::take(&mut self.pending_remotes);
        for candidate in pending {
            self.add_remote(&candidate, None);
        }
        let early = std::mem::take(&mut self.early_requests);
        for request in early {
            let matches = self
                .remote_credentials
                .as_ref()
                .is_some_and(|remote| remote.ufrag.as_bytes() == request.remote_ufrag.as_slice());
            if matches && !self.failed {
                self.admit_request(
                    request.at,
                    request.route,
                    request.priority,
                    request.nominated,
                );
            }
        }
        true
    }

    pub fn add_remote_candidate(
        &mut self,
        ice_generation: u16,
        candidate: Option<&DirectIceCandidate>,
    ) -> bool {
        if ice_generation != self.ice_generation {
            return false;
        }
        let Some(candidate) = candidate else {
            self.remote_done = true;
            return true;
        };
        if self.remote_credentials.is_none() {
            if self.pending_remotes.len() >= PENDING_REMOTE_MAX
                || self.pending_remotes.contains(candidate)
            {
                return false;
            }
            self.pending_remotes.push(candidate.clone());
            return true;
        }
        self.add_remote(candidate, None)
    }

    fn add_remote(&mut self, candidate: &DirectIceCandidate, prflx_priority: Option<u32>) -> bool {
        let address = SocketAddr::new(candidate.ip, candidate.port);
        if let Some(existing) = self
            .remotes
            .iter_mut()
            .find(|remote| remote.address == address)
        {
            if existing.kind.is_none() && prflx_priority.is_none() {
                existing.kind = Some(candidate.kind);
                existing.priority = candidate.priority;
                existing.foundation.clone_from(&candidate.foundation);
            }
            return false;
        }
        if self.remotes.len() >= VOICE_DIRECT_REMOTE_CANDIDATES_MAX {
            return false;
        }
        self.remotes.push(Remote {
            kind: prflx_priority.is_none().then_some(candidate.kind),
            address,
            priority: prflx_priority.unwrap_or(candidate.priority),
            foundation: candidate.foundation.clone(),
        });
        let remote = self.remotes.len() - 1;
        for local in 0..self.locals.len() {
            if self.locals[local].pairable() {
                self.add_pair(local, remote);
            }
        }
        self.touch();
        true
    }

    fn add_pair(&mut self, local: usize, remote: usize) -> Option<usize> {
        let local_candidate = &self.locals[local];
        let remote_candidate = &self.remotes[remote];
        if local_candidate.address.is_ipv4() != remote_candidate.address.is_ipv4()
            || (self.config.relay_only && !local_candidate.relay())
        {
            return None;
        }
        if let Some(existing) = self.pairs.iter().position(|pair| {
            pair.remote == remote
                && self.locals[pair.local].socket == local_candidate.socket
                && self.locals[pair.local].relay() == local_candidate.relay()
        }) {
            return Some(existing);
        }
        let mut slot = None;
        if self.pairs.len() >= VOICE_DIRECT_PAIRS_MAX {
            let lowest = self
                .pairs
                .iter()
                .enumerate()
                .filter(|(index, pair)| {
                    pair.state == PairState::Frozen
                        && Some(*index) != self.selected
                        && Some(*index) != self.provisional
                })
                .min_by_key(|(_, pair)| pair.priority)
                .map(|(index, _)| index)?;
            let priority = self.priority_for(local, remote);
            if self.pairs[lowest].priority >= priority {
                return None;
            }
            self.pairs[lowest].state = PairState::Failed;
            self.checks.retain(|tag| tag.pair != lowest);
            self.triggered.retain(|pair| *pair != lowest);
            slot = Some(lowest);
        }
        let priority = self.priority_for(local, remote);
        let relay = local_candidate.relay();
        let socket = local_candidate.socket;
        let peer = remote_candidate.address;
        let foundation = self.pair_foundation(local, remote);
        let waiting = !self.pairs.iter().any(|pair| {
            pair.state != PairState::Failed
                && self.pair_foundation(pair.local, pair.remote) == foundation
        });
        let entry = Pair {
            local,
            remote,
            priority,
            state: if waiting {
                PairState::Waiting
            } else {
                PairState::Frozen
            },
            valid: false,
            blocked: relay,
            last_response: None,
            next_ping: None,
        };
        let index = if let Some(slot) = slot {
            self.pairs[slot] = entry;
            slot
        } else {
            self.pairs.push(entry);
            self.pairs.len() - 1
        };
        if relay {
            self.push_event(IceEvent::RelayPeer { socket, peer });
        }
        Some(index)
    }

    pub fn relay_peer_ready(&mut self, socket: SocketId, peer: SocketAddr) {
        for index in 0..self.pairs.len() {
            let pair = &self.pairs[index];
            let local = &self.locals[pair.local];
            if local.relay() && local.socket == socket && self.remotes[pair.remote].address == peer
            {
                self.pairs[index].blocked = false;
            }
        }
    }

    pub fn relay_peer_failed(&mut self, socket: SocketId, ip: std::net::IpAddr) {
        for index in 0..self.pairs.len() {
            let pair = &self.pairs[index];
            let local = &self.locals[pair.local];
            if local.relay()
                && local.socket == socket
                && self.remotes[pair.remote].address.ip() == ip
            {
                self.fail_pair(index);
            }
        }
    }

    fn pair_foundation(&self, local: usize, remote: usize) -> (String, String) {
        (
            self.locals[local].foundation.clone(),
            self.remotes[remote].foundation.clone(),
        )
    }

    fn priority_for(&self, local: usize, remote: usize) -> u64 {
        let local = self.locals[local].priority;
        let remote = self.remotes[remote].priority;
        if self.controlling() {
            pair_priority(local, remote)
        } else {
            pair_priority(remote, local)
        }
    }

    fn route(&self, pair: usize) -> Route {
        let pair = &self.pairs[pair];
        let local = &self.locals[pair.local];
        Route {
            socket: local.socket,
            relay: local.relay(),
            remote: self.remotes[pair.remote].address,
        }
    }

    fn path_of(&self, pair: usize, provisional: bool) -> SelectedPath {
        let entry = &self.pairs[pair];
        let local = &self.locals[entry.local];
        let remote = &self.remotes[entry.remote];
        let path = if local.relay() || remote.kind == Some(DirectCandidateKind::Relay) {
            DirectPath::Relay
        } else if local.kind == LocalKind::Prflx || remote.kind.is_none() {
            DirectPath::Prflx
        } else if remote.kind == Some(DirectCandidateKind::Srflx) || local.kind == LocalKind::Srflx
        {
            DirectPath::Srflx
        } else {
            DirectPath::Host
        };
        SelectedPath {
            route: self.route(pair),
            path,
            family: if remote.address.is_ipv4() {
                DirectFamily::V4
            } else {
                DirectFamily::V6
            },
            provisional,
        }
    }

    #[must_use]
    pub fn current_path(&self) -> Option<SelectedPath> {
        if self.consent_expired {
            return None;
        }
        if let Some(pair) = self.selected {
            return Some(self.path_of(pair, false));
        }
        if let Some(pair) = self.provisional {
            return Some(self.path_of(pair, true));
        }
        self.retiring
    }

    pub fn accepted_routes(&self, out: &mut Vec<Route>) {
        out.clear();
        if let Some(path) = self.retiring {
            out.push(path.route);
        }
        for (index, pair) in self.pairs.iter().enumerate() {
            if pair.valid || Some(index) == self.provisional {
                let route = self.route(index);
                if !out.contains(&route) {
                    out.push(route);
                }
            }
        }
    }

    pub fn note_send_failed(&mut self, route: Route) {
        let failing: Vec<usize> = (0..self.pairs.len())
            .filter(|index| self.route(*index) == route)
            .collect();
        for index in failing {
            self.fail_pair(index);
        }
        if self.retiring.is_some_and(|path| path.route == route) {
            self.retiring = None;
        }
    }

    fn fail_pair(&mut self, index: usize) {
        self.pairs[index].state = PairState::Failed;
        self.pairs[index].valid = false;
        let mut nominating = false;
        self.checks.retain(|tag| {
            let removed = tag.pair == index;
            nominating |= removed && matches!(tag.kind, CheckKind::Nominate { .. });
            !removed
        });
        if nominating {
            self.nominating = false;
        }
        self.triggered.retain(|pair| *pair != index);
        if self.provisional == Some(index) {
            self.provisional = None;
            if self.selected.is_none() {
                self.push_event(IceEvent::Deselected);
            }
        }
        if self.selected == Some(index) {
            self.selected = None;
            self.consent_at = None;
            if self.controlling() {
                self.nominate_at = Some(Instant::now());
            }
            self.push_event(IceEvent::Deselected);
        }
        self.touch();
    }

    pub fn restart(&mut self, now: Instant, ice_generation: u16) -> Result<(), IceFailure> {
        if ice_generation <= self.ice_generation {
            return Ok(());
        }
        while self
            .restarts
            .front()
            .is_some_and(|at| now.saturating_duration_since(*at) >= RESTART_WINDOW)
        {
            self.restarts.pop_front();
        }
        if self.restarts.len() >= VOICE_DIRECT_ICE_RESTARTS_MAX as usize {
            self.fail(IceFailure::RestartBudget);
            return Err(IceFailure::RestartBudget);
        }
        self.restarts.push_back(now);
        let consented = self
            .selected
            .or(self.provisional)
            .and_then(|pair| self.pairs[pair].last_response)
            .map(|at| at + CONSENT_EXPIRY);
        if self.selected.is_some() || self.provisional.is_some() {
            self.retiring_expiry = consented.or(Some(now + CONSENT_EXPIRY));
        }
        self.retiring = self.current_path().map(|mut path| {
            path.provisional = false;
            path
        });
        self.ice_generation = ice_generation;
        self.epoch = self.epoch.wrapping_add(1);
        self.local_credentials = IceCredentials::generate();
        self.remote_credentials = None;
        self.remote_renomination = false;
        self.remotes.clear();
        self.pending_remotes.clear();
        self.early_requests.clear();
        self.remote_done = false;
        self.pairs.clear();
        self.triggered.clear();
        self.checks.clear();
        self.selected = None;
        self.provisional = None;
        self.nominate_at = None;
        self.nominating = false;
        self.nomination = 0;
        self.highest_nomination = 0;
        self.consent_at = None;
        self.consent_expired = false;
        self.probed.clear();
        self.locals
            .retain(|local| local.kind != LocalKind::Prflx && !local.dead);
        for local in &mut self.locals {
            local.announced = false;
        }
        for index in 0..self.locals.len() {
            self.announce(index);
        }
        self.gather_started = Some(now);
        self.gather_done = false;
        self.touch();
        Ok(())
    }

    pub fn drop_retiring(&mut self) {
        if self.retiring.take().is_some() {
            self.touch();
        }
    }

    fn fail(&mut self, failure: IceFailure) {
        if self.failed {
            return;
        }
        self.failed = true;
        self.checks.clear();
        self.gathers.clear();
        self.triggered.clear();
        self.selected = None;
        self.provisional = None;
        self.retiring = None;
        self.touch();
        self.push_event(IceEvent::Failed(failure));
    }

    #[must_use]
    pub fn poll_timeout(&self, pacer: &CheckPacer) -> Option<Instant> {
        if self.failed {
            return None;
        }
        let mut next: Option<Instant> = None;
        let mut consider = |at: Option<Instant>| {
            if let Some(at) = at {
                next = Some(next.map_or(at, |current| current.min(at)));
            }
        };
        consider(self.checks.next_deadline());
        consider(self.gathers.next_deadline());
        consider(self.nominate_at);
        consider(self.consent_at);
        if !self.gather_done {
            consider(self.gather_started.map(|at| at + END_OF_CANDIDATES));
        }
        for pair in &self.pairs {
            consider(pair.next_ping);
        }
        if self.wants_check() {
            consider(Some(pacer.next_slot().unwrap_or_else(Instant::now)));
        }
        if let Some(pair) = self.selected {
            consider(self.pairs[pair].last_response.map(|at| at + CONSENT_EXPIRY));
        } else if self.retiring.is_some() {
            consider(self.retiring_expiry);
        }
        next
    }

    fn wants_check(&self) -> bool {
        self.remote_credentials.is_some()
            && !self.checks.is_full()
            && (!self.triggered.is_empty()
                || self.pairs.iter().any(|pair| {
                    !pair.blocked && matches!(pair.state, PairState::Waiting | PairState::Frozen)
                }))
    }

    pub fn handle_timeout(&mut self, now: Instant, pacer: &mut CheckPacer) {
        if self.failed {
            return;
        }
        while let Some(timer) = self.gathers.poll(now) {
            match timer {
                TransactionTimer::Retransmit {
                    destination,
                    bytes,
                    tag,
                } => {
                    self.push_transmit(
                        Route {
                            socket: tag.socket,
                            relay: false,
                            remote: destination,
                        },
                        bytes,
                    );
                }
                TransactionTimer::Expired { .. } => {}
            }
        }
        while let Some(timer) = self.checks.poll(now) {
            match timer {
                TransactionTimer::Retransmit { bytes, tag, .. } => {
                    if tag.epoch == self.epoch && tag.pair < self.pairs.len() {
                        let route = self.route(tag.pair);
                        self.push_transmit(route, bytes);
                    }
                }
                TransactionTimer::Expired { tag } => self.on_check_expired(now, tag),
            }
        }
        self.check_gathering(now);
        self.check_consent(now);
        if self.failed {
            return;
        }
        if self.nominate_at.is_some_and(|at| now >= at) {
            self.nominate_at = None;
            self.nominate(now);
        }
        self.ping_backups(now);
        if self.wants_check() && pacer.take(now) {
            self.next_check(now);
        }
        self.check_exhausted();
    }

    fn check_gathering(&mut self, now: Instant) {
        if self.gather_done {
            return;
        }
        let Some(started) = self.gather_started else {
            return;
        };
        let deadline = now >= started + END_OF_CANDIDATES;
        if deadline || (self.gathers.is_empty() && self.gather_pending == 0) {
            if deadline {
                self.gathers.clear();
            }
            self.gather_done = true;
            self.push_event(IceEvent::EndOfCandidates);
        }
    }

    fn check_consent(&mut self, now: Instant) {
        let Some(pair) = self.selected else {
            if self.retiring.is_some()
                && self.retiring_expiry.is_some_and(|at| now >= at)
                && !self.consent_expired
            {
                self.retiring = None;
                self.retiring_expiry = None;
                self.consent_expired = true;
                self.touch();
                self.push_event(IceEvent::ConsentExpired);
            }
            return;
        };
        let last = self.pairs[pair].last_response;
        if last.is_some_and(|at| now.saturating_duration_since(at) >= CONSENT_EXPIRY) {
            if !self.consent_expired {
                self.consent_expired = true;
                self.consent_at = None;
                self.touch();
                self.push_event(IceEvent::ConsentExpired);
            }
            return;
        }
        if self.consent_at.is_some_and(|at| now >= at) {
            self.consent_at = Some(now + consent_interval());
            self.send_check(now, pair, CheckKind::Consent);
        }
    }

    fn ping_backups(&mut self, now: Instant) {
        let backups = self.backup_pairs();
        for index in 0..self.pairs.len() {
            if !backups.contains(&index) {
                self.pairs[index].next_ping = None;
                continue;
            }
            match self.pairs[index].next_ping {
                None => self.pairs[index].next_ping = Some(now + BACKUP_PING),
                Some(at) if now >= at => {
                    self.pairs[index].next_ping = Some(now + BACKUP_PING);
                    self.send_check(now, index, CheckKind::Backup);
                }
                Some(_) => {}
            }
        }
    }

    fn backup_pairs(&self) -> Vec<usize> {
        let Some(selected) = self.selected else {
            return Vec::new();
        };
        let mut backups = Vec::with_capacity(VOICE_DIRECT_BACKUP_PAIRS_MAX);
        let candidates = |filter: &dyn Fn(usize) -> bool| {
            self.pairs
                .iter()
                .enumerate()
                .filter(|(index, pair)| {
                    *index != selected
                        && pair.valid
                        && pair.state == PairState::Succeeded
                        && filter(*index)
                })
                .max_by_key(|(_, pair)| pair.priority)
                .map(|(index, _)| index)
        };
        for family in [true, false] {
            if let Some(index) = candidates(&|index| {
                self.remotes[self.pairs[index].remote].address.is_ipv4() == family
                    && !self.locals[self.pairs[index].local].relay()
            }) {
                backups.push(index);
            }
        }
        if let Some(index) = candidates(&|index| self.locals[self.pairs[index].local].relay()) {
            backups.push(index);
        }
        backups.sort_by_key(|index| std::cmp::Reverse(self.pairs[*index].priority));
        backups.truncate(VOICE_DIRECT_BACKUP_PAIRS_MAX);
        backups
    }

    fn next_check(&mut self, now: Instant) {
        while let Some(pair) = self.triggered.pop_front() {
            if pair < self.pairs.len()
                && !self.pairs[pair].blocked
                && self.pairs[pair].state != PairState::Failed
                && self.pairs[pair].state != PairState::InProgress
            {
                self.send_check(now, pair, CheckKind::Ordinary);
                return;
            }
        }
        let waiting = self
            .pairs
            .iter()
            .enumerate()
            .filter(|(_, pair)| !pair.blocked && pair.state == PairState::Waiting)
            .max_by_key(|(_, pair)| pair.priority)
            .map(|(index, _)| index);
        let next = waiting.or_else(|| {
            self.pairs
                .iter()
                .enumerate()
                .filter(|(_, pair)| !pair.blocked && pair.state == PairState::Frozen)
                .max_by_key(|(_, pair)| pair.priority)
                .map(|(index, _)| index)
        });
        if let Some(pair) = next {
            self.send_check(now, pair, CheckKind::Ordinary);
        }
    }

    fn send_check(&mut self, now: Instant, pair: usize, kind: CheckKind) {
        let Some(remote) = self.remote_credentials.as_ref() else {
            return;
        };
        let id = new_transaction_id();
        let local = &self.locals[self.pairs[pair].local];
        let prflx_priority = candidate_priority(TYPE_PREF_PRFLX, (local.priority >> 8) & 0xFFFF);
        let username = format!("{}:{}", remote.ufrag, self.local_credentials.ufrag);
        let mut builder = MessageBuilder::new(Class::Request, METHOD_BINDING, id);
        builder
            .attr(ATTR_USERNAME, username.as_bytes())
            .u32_attr(ATTR_PRIORITY, prflx_priority);
        if self.controlling() {
            builder.u64_attr(ATTR_ICE_CONTROLLING, self.tie_breaker);
            if let CheckKind::Nominate { nomination } = kind {
                builder.flag(ATTR_USE_CANDIDATE);
                if let Some(nomination) = nomination {
                    builder.u32_attr(ATTR_NOMINATION, nomination);
                }
            }
        } else {
            builder.u64_attr(ATTR_ICE_CONTROLLED, self.tie_breaker);
        }
        builder.integrity(remote.pwd.as_bytes()).fingerprint();
        let bytes = builder.finish();
        let in_flight = u32::try_from(self.checks.len()).unwrap_or(u32::MAX).max(1);
        let schedule = Retransmit {
            rto: CHECK_RTO.max(PACING.saturating_mul(in_flight)),
            transmissions: VOICE_DIRECT_CHECK_TRANSMISSIONS_MAX,
            backoff: false,
        };
        let route = self.route(pair);
        let tag = CheckTag {
            pair,
            kind,
            epoch: self.epoch,
        };
        if !self
            .checks
            .start(now, id, route.remote, bytes.clone(), schedule, tag)
        {
            return;
        }
        if matches!(
            kind,
            CheckKind::Ordinary | CheckKind::Probe | CheckKind::Nominate { .. }
        ) && self.pairs[pair].state != PairState::Succeeded
        {
            self.pairs[pair].state = PairState::InProgress;
        }
        self.push_transmit(route, bytes);
    }

    fn on_check_expired(&mut self, now: Instant, tag: CheckTag) {
        if tag.epoch != self.epoch || tag.pair >= self.pairs.len() {
            return;
        }
        match tag.kind {
            CheckKind::Consent | CheckKind::Backup => {}
            CheckKind::Nominate { .. } => {
                self.nominating = false;
                if self.pairs[tag.pair].state != PairState::Succeeded {
                    self.fail_pair(tag.pair);
                }
                if self.selected.is_none() {
                    self.nominate_at = Some(now);
                }
            }
            CheckKind::Ordinary | CheckKind::Probe => {
                if self.pairs[tag.pair].state == PairState::InProgress {
                    self.fail_pair(tag.pair);
                }
            }
        }
    }

    fn check_exhausted(&mut self) {
        if self.failed
            || self.selected.is_some()
            || self.provisional.is_some()
            || !self.remote_done
            || !self.gather_done
            || self.remote_credentials.is_none()
            || !self.checks.is_empty()
            || !self.triggered.is_empty()
        {
            return;
        }
        if self
            .pairs
            .iter()
            .all(|pair| pair.state == PairState::Failed)
            && self.retiring.is_none()
        {
            self.fail(IceFailure::Exhausted);
        }
    }

    fn best_valid(&self) -> Option<usize> {
        self.pairs
            .iter()
            .enumerate()
            .filter(|(_, pair)| pair.valid && pair.state == PairState::Succeeded)
            .max_by_key(|(_, pair)| pair.priority)
            .map(|(index, _)| index)
    }

    fn nominate(&mut self, now: Instant) {
        if !self.controlling() || self.nominating {
            return;
        }
        if self.selected.is_some() && !self.renomination() {
            return;
        }
        let Some(pair) = self.best_valid() else {
            return;
        };
        let nomination = if self.renomination() {
            self.nomination = self.nomination.wrapping_add(1).max(1);
            Some(self.nomination)
        } else {
            None
        };
        self.nominating = true;
        self.send_check(now, pair, CheckKind::Nominate { nomination });
    }

    pub fn renominate(&mut self, now: Instant, failover: bool) -> bool {
        if !self.controlling() || !self.renomination() || self.nominating {
            return false;
        }
        let backup = if failover {
            self.backup_pairs().into_iter().next()
        } else {
            None
        };
        let Some(best) = backup.or_else(|| self.best_valid()) else {
            return false;
        };
        self.renominate_pair(now, best);
        true
    }

    fn upgrades_relay(&self, pair: usize) -> bool {
        self.controlling()
            && self.renomination()
            && !self.nominating
            && self
                .selected
                .is_some_and(|selected| self.path_of(selected, false).path == DirectPath::Relay)
            && self.path_of(pair, false).path != DirectPath::Relay
    }

    pub fn renominate_to(&mut self, now: Instant, route: Route) -> bool {
        if !self.controlling() || !self.renomination() || self.nominating {
            return false;
        }
        let Some(pair) = (0..self.pairs.len()).find(|index| {
            let pair = &self.pairs[*index];
            pair.valid && pair.state == PairState::Succeeded && self.route(*index) == route
        }) else {
            return false;
        };
        self.renominate_pair(now, pair);
        true
    }

    fn renominate_pair(&mut self, now: Instant, best: usize) {
        let nomination = self.nomination.wrapping_add(1).max(1);
        self.nomination = nomination;
        self.nominating = true;
        self.send_check(
            now,
            best,
            CheckKind::Nominate {
                nomination: Some(nomination),
            },
        );
    }

    #[must_use]
    pub fn on_retiring_path(&self) -> bool {
        self.selected.is_none() && self.provisional.is_none() && self.retiring.is_some()
    }

    #[must_use]
    pub fn consent_fresh(&self, now: Instant, within: Duration) -> bool {
        self.selected
            .and_then(|pair| self.pairs[pair].last_response)
            .is_some_and(|at| now.saturating_duration_since(at) < within)
    }

    fn local_for(&self, socket: SocketId, relay: bool, remote: SocketAddr) -> Option<usize> {
        self.locals
            .iter()
            .enumerate()
            .filter(|(_, local)| {
                local.socket == socket
                    && local.relay() == relay
                    && local.pairable()
                    && (!self.config.relay_only || local.relay())
                    && local.address.is_ipv4() == remote.is_ipv4()
            })
            .min_by_key(|(_, local)| local.kind == LocalKind::Prflx)
            .map(|(index, _)| index)
    }

    pub fn probe_source(
        &mut self,
        now: Instant,
        socket: SocketId,
        relay: bool,
        source: SocketAddr,
    ) {
        if self.remote_credentials.is_none() || self.failed {
            return;
        }
        let route = Route {
            socket,
            relay,
            remote: source,
        };
        if let Some(entry) = self.probed.iter_mut().find(|entry| entry.route == route) {
            if now.saturating_duration_since(entry.at) < UNKNOWN_SOURCE_PROBE {
                return;
            }
            entry.at = now;
        } else {
            if self.probed.len() >= VOICE_DIRECT_UNKNOWN_SOURCES_MAX {
                let oldest = self
                    .probed
                    .iter()
                    .enumerate()
                    .min_by_key(|(_, entry)| entry.at)
                    .map(|(index, _)| index)
                    .expect("a full probe table has an oldest entry");
                if now.saturating_duration_since(self.probed[oldest].at) < UNKNOWN_SOURCE_PROBE {
                    return;
                }
                self.probed.swap_remove(oldest);
            }
            self.probed.push(ProbedSource { route, at: now });
        }
        let Some(local) = self.local_for(socket, relay, source) else {
            return;
        };
        let Some(pair) = self.pair_with_prflx_remote(local, source, None) else {
            return;
        };
        if self.pairs[pair].state != PairState::InProgress {
            self.send_check(now, pair, CheckKind::Probe);
        }
    }

    fn pair_with_prflx_remote(
        &mut self,
        local: usize,
        source: SocketAddr,
        priority: Option<u32>,
    ) -> Option<usize> {
        let remote = match self
            .remotes
            .iter()
            .position(|remote| remote.address == source)
        {
            Some(remote) => remote,
            None => {
                let priority = priority.unwrap_or_else(|| {
                    candidate_priority(TYPE_PREF_PRFLX, (self.locals[local].priority >> 8) & 0xFFFF)
                });
                let candidate = DirectIceCandidate {
                    foundation: foundation(LocalKind::Prflx, source, None),
                    priority,
                    ip: source.ip(),
                    port: source.port(),
                    kind: DirectCandidateKind::Host,
                };
                if self.remotes.len() >= VOICE_DIRECT_REMOTE_CANDIDATES_MAX {
                    return None;
                }
                self.remotes.push(Remote {
                    kind: None,
                    address: source,
                    priority: candidate.priority,
                    foundation: candidate.foundation,
                });
                self.touch();
                self.remotes.len() - 1
            }
        };
        let pair = self.add_pair(local, remote)?;
        if self.locals[local].relay() {
            self.pairs[pair].blocked = !self.pairs.iter().any(|other| {
                !other.blocked
                    && other.local == local
                    && self.remotes[other.remote].address.ip() == source.ip()
            });
        }
        Some(pair)
    }

    pub fn handle_stun(
        &mut self,
        now: Instant,
        socket: SocketId,
        relay: bool,
        from: SocketAddr,
        bytes: &[u8],
    ) -> bool {
        let Ok(message) = Message::parse(bytes) else {
            return false;
        };
        if message.method != METHOD_BINDING {
            return false;
        }
        match message.class {
            Class::Request => {
                self.on_request(now, socket, relay, from, &message);
                true
            }
            Class::Success | Class::Error => {
                if !relay && let Some(transaction) = self.gathers.take(&message.transaction_id) {
                    self.on_gather_response(transaction.tag, &message);
                    return true;
                }
                self.on_response(now, socket, relay, from, &message);
                true
            }
            Class::Indication => true,
        }
    }

    fn on_gather_response(&mut self, tag: GatherTag, message: &Message<'_>) {
        if tag.epoch != self.epoch || message.class != Class::Success {
            return;
        }
        if let Some(mapped) = message.xor_address(ATTR_XOR_MAPPED_ADDRESS) {
            self.add_srflx(tag.socket, tag.base, mapped, tag.server);
        }
    }

    fn respond_error(&mut self, route: Route, transaction_id: TransactionId, code: u16) {
        let mut builder = MessageBuilder::new(Class::Error, METHOD_BINDING, transaction_id);
        builder.error_code(code);
        if code == ERROR_ROLE_CONFLICT {
            builder.integrity(self.local_credentials.pwd.as_bytes());
        }
        builder.fingerprint();
        self.push_transmit(route, builder.finish());
    }

    fn on_request(
        &mut self,
        now: Instant,
        socket: SocketId,
        relay: bool,
        from: SocketAddr,
        message: &Message<'_>,
    ) {
        let route = Route {
            socket,
            relay,
            remote: from,
        };
        if !message.has_fingerprint() || (self.config.relay_only && !relay) {
            return;
        }
        let Some(username) = message.get(ATTR_USERNAME) else {
            self.respond_error(route, message.transaction_id, ERROR_BAD_REQUEST);
            return;
        };
        let local_ufrag = self.local_credentials.ufrag.as_bytes();
        let username_ok = username.len() > local_ufrag.len()
            && username.starts_with(local_ufrag)
            && username[local_ufrag.len()] == b':';
        if !username_ok || !message.verify_integrity(self.local_credentials.pwd.as_bytes()) {
            self.respond_error(route, message.transaction_id, ERROR_UNAUTHORIZED);
            return;
        }
        let remote_ufrag = &username[local_ufrag.len() + 1..];
        if let Some(remote) = self.remote_credentials.as_ref()
            && remote_ufrag != remote.ufrag.as_bytes()
        {
            self.respond_error(route, message.transaction_id, ERROR_UNAUTHORIZED);
            return;
        }
        let Some(priority) = message
            .u32_attr(ATTR_PRIORITY)
            .filter(|priority| *priority > 0)
        else {
            self.respond_error(route, message.transaction_id, ERROR_BAD_REQUEST);
            return;
        };
        let conflict = if self.controlling() {
            message.has(ATTR_ICE_CONTROLLING)
        } else {
            message.has(ATTR_ICE_CONTROLLED)
        };
        if conflict {
            self.respond_error(route, message.transaction_id, ERROR_ROLE_CONFLICT);
            self.fail(IceFailure::RoleConflict);
            return;
        }
        let mut builder =
            MessageBuilder::new(Class::Success, METHOD_BINDING, message.transaction_id);
        builder
            .xor_address(ATTR_XOR_MAPPED_ADDRESS, from)
            .integrity(self.local_credentials.pwd.as_bytes())
            .fingerprint();
        self.push_transmit(route, builder.finish());
        if self.failed {
            return;
        }
        let nominated = (!self.controlling() && message.has(ATTR_USE_CANDIDATE))
            .then(|| message.u32_attr(ATTR_NOMINATION));
        if self.remote_credentials.is_none() {
            self.remember_early(now, route, priority, nominated, remote_ufrag);
            return;
        }
        self.admit_request(now, route, priority, nominated);
    }

    fn remember_early(
        &mut self,
        now: Instant,
        route: Route,
        priority: u32,
        nominated: Option<Option<u32>>,
        remote_ufrag: &[u8],
    ) {
        if remote_ufrag.len() > VOICE_DIRECT_UFRAG_LEN_MAX {
            return;
        }
        if let Some(early) = self
            .early_requests
            .iter_mut()
            .find(|early| early.route == route)
        {
            early.at = now;
            early.priority = priority;
            early.nominated = nominated.or(early.nominated);
            remote_ufrag.clone_into(&mut early.remote_ufrag);
            return;
        }
        if self.early_requests.len() >= PENDING_REMOTE_MAX {
            return;
        }
        self.early_requests.push(EarlyRequest {
            at: now,
            route,
            priority,
            nominated,
            remote_ufrag: remote_ufrag.to_vec(),
        });
    }

    fn admit_request(
        &mut self,
        now: Instant,
        route: Route,
        priority: u32,
        nominated: Option<Option<u32>>,
    ) {
        let Some(local) = self.local_for(route.socket, route.relay, route.remote) else {
            return;
        };
        let Some(pair) = self.pair_with_prflx_remote(local, route.remote, Some(priority)) else {
            return;
        };
        match self.pairs[pair].state {
            PairState::Succeeded | PairState::InProgress => {}
            PairState::Frozen | PairState::Waiting | PairState::Failed => {
                self.pairs[pair].state = PairState::Waiting;
                if self.triggered.len() < TRIGGERED_MAX && !self.triggered.contains(&pair) {
                    self.triggered.push_back(pair);
                }
            }
        }
        if let Some(nomination) = nominated {
            self.on_nominated(now, pair, nomination);
        }
    }

    fn on_nominated(&mut self, now: Instant, pair: usize, nomination: Option<u32>) {
        if self.renomination() {
            let Some(nomination) = nomination else {
                return;
            };
            if nomination <= self.highest_nomination && self.selected.is_some() {
                return;
            }
            self.highest_nomination = nomination;
        } else if let Some(selected) = self.selected {
            let same_base = self.pairs[selected].local == self.pairs[pair].local;
            let new_source = self.remotes[self.pairs[pair].remote].kind.is_none();
            if selected == pair || !(same_base && new_source) {
                return;
            }
        }
        if self.pairs[pair].valid && self.pairs[pair].state == PairState::Succeeded {
            self.select(now, pair);
        } else {
            self.provisional = Some(pair);
            self.touch();
            let path = self.path_of(pair, true);
            self.push_event(IceEvent::Selected(path));
        }
    }

    fn select(&mut self, now: Instant, pair: usize) {
        let changed = self.selected != Some(pair);
        self.selected = Some(pair);
        if self.provisional == Some(pair) {
            self.provisional = None;
        }
        self.retiring = None;
        self.consent_expired = false;
        self.pairs[pair].last_response = Some(now);
        self.consent_at = Some(now + consent_interval());
        self.pairs[pair].next_ping = None;
        self.touch();
        if changed {
            let path = self.path_of(pair, false);
            self.push_event(IceEvent::Selected(path));
        }
    }

    fn on_response(
        &mut self,
        now: Instant,
        socket: SocketId,
        relay: bool,
        from: SocketAddr,
        message: &Message<'_>,
    ) {
        let Some(tag) = self
            .checks
            .get(&message.transaction_id)
            .map(|entry| entry.tag)
        else {
            return;
        };
        if tag.epoch != self.epoch || tag.pair >= self.pairs.len() {
            self.checks.take(&message.transaction_id);
            return;
        }
        let Some(remote) = self.remote_credentials.as_ref() else {
            return;
        };
        if !message.verify_integrity(remote.pwd.as_bytes()) {
            return;
        }
        self.checks.take(&message.transaction_id);
        let route = self.route(tag.pair);
        if route.socket != socket || route.relay != relay || route.remote != from {
            if matches!(
                tag.kind,
                CheckKind::Ordinary | CheckKind::Probe | CheckKind::Nominate { .. }
            ) {
                self.fail_pair(tag.pair);
            }
            return;
        }
        if message.class == Class::Error {
            if message.error_code() == Some(ERROR_ROLE_CONFLICT) {
                self.fail(IceFailure::RoleConflict);
            } else if matches!(
                tag.kind,
                CheckKind::Ordinary | CheckKind::Probe | CheckKind::Nominate { .. }
            ) {
                if let CheckKind::Nominate { .. } = tag.kind {
                    self.nominating = false;
                }
                self.fail_pair(tag.pair);
            }
            return;
        }
        let pair = tag.pair;
        let foundation = self.pair_foundation(self.pairs[pair].local, self.pairs[pair].remote);
        if matches!(
            tag.kind,
            CheckKind::Ordinary | CheckKind::Probe | CheckKind::Nominate { .. }
        ) && let Some(mapped) = message.xor_address(ATTR_XOR_MAPPED_ADDRESS)
        {
            self.learn_local_prflx(pair, mapped);
        }
        let valid_pair = pair;
        self.pairs[pair].state = PairState::Succeeded;
        self.pairs[pair].last_response = Some(now);
        self.pairs[valid_pair].state = PairState::Succeeded;
        self.pairs[valid_pair].last_response = Some(now);
        if !self.pairs[valid_pair].valid {
            self.pairs[valid_pair].valid = true;
            self.touch();
        }
        for index in 0..self.pairs.len() {
            if self.pairs[index].state == PairState::Frozen
                && self.pair_foundation(self.pairs[index].local, self.pairs[index].remote)
                    == foundation
            {
                self.pairs[index].state = PairState::Waiting;
            }
        }
        match tag.kind {
            CheckKind::Nominate { .. } => {
                self.nominating = false;
                self.select(now, valid_pair);
            }
            CheckKind::Consent | CheckKind::Backup => {}
            CheckKind::Ordinary | CheckKind::Probe => {
                if self.provisional == Some(pair) || self.provisional == Some(valid_pair) {
                    self.select(now, valid_pair);
                } else if self.controlling() && self.selected.is_none() {
                    let at = if self.path_of(valid_pair, false).path == DirectPath::Host {
                        now
                    } else {
                        now + NOMINATE_DELAY
                    };
                    self.nominate_at = Some(self.nominate_at.map_or(at, |current| current.min(at)));
                } else if self.upgrades_relay(valid_pair) {
                    self.renominate_pair(now, valid_pair);
                }
            }
        }
        if self.controlling()
            && self.selected.is_none()
            && self.nominate_at.is_none()
            && !self.nominating
            && self
                .pairs
                .iter()
                .all(|pair| matches!(pair.state, PairState::Succeeded | PairState::Failed))
        {
            self.nominate_at = Some(now);
        }
    }

    fn learn_local_prflx(&mut self, pair: usize, mapped: SocketAddr) {
        let base = self.pairs[pair].local;
        let local = &self.locals[base];
        if self.config.relay_only
            || local.relay()
            || !matches!(local.kind, LocalKind::Host | LocalKind::Prflx)
            || mapped.is_ipv4() != local.address.is_ipv4()
            || !fluxer_voice_protocol::direct::voice_direct_candidate_ip_usable(mapped.ip())
        {
            return;
        }
        let socket = local.socket;
        let cost = local.cost;
        let local_pref = (local.priority >> 8) & 0xFFFF;
        let fallback = local.address;
        if let Some(known) = self
            .locals
            .iter()
            .position(|other| !other.dead && !other.retired && other.address == mapped)
        {
            if self.locals[known].socket == socket && !self.locals[known].relay() {
                self.adopt_prflx(pair, known);
            }
            return;
        }
        if self.count(LocalKind::Prflx) >= LOCAL_PRFLX_MAX {
            return;
        }
        let priority = candidate_priority(TYPE_PREF_PRFLX, local_pref);
        let base_address = self
            .locals
            .iter()
            .find(|other| other.socket == socket && other.kind == LocalKind::Host)
            .map_or(fallback, |host| host.address);
        self.locals.push(Local {
            kind: LocalKind::Prflx,
            address: mapped,
            socket,
            priority,
            foundation: foundation(LocalKind::Prflx, base_address, None),
            cost,
            announced: false,
            dead: false,
            retired: false,
        });
        let index = self.locals.len() - 1;
        self.adopt_prflx(pair, index);
    }

    fn adopt_prflx(&mut self, pair: usize, local: usize) {
        if self.pairs[pair].local == local {
            return;
        }
        let remote = self.pairs[pair].remote;
        self.pairs[pair].local = local;
        self.pairs[pair].priority = self.priority_for(local, remote);
        self.touch();
    }
}

fn consent_interval() -> Duration {
    Duration::from_millis(CONSENT_INTERVAL_MS * jitter_permille() / 1_000)
}
