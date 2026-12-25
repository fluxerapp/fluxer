// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, HashMap, VecDeque};
use std::io;
use std::net::{IpAddr, Ipv6Addr, SocketAddr};
use std::sync::atomic::{AtomicU64, AtomicUsize, Ordering};
use std::sync::{Arc, Mutex};
use std::time::Duration;

use axum::extract::connect_info::Connected;
use axum::http::HeaderMap;
use axum::serve::{IncomingStream, Listener};
use ipnet::IpNet;
use tokio::io::AsyncReadExt as _;
use tokio::net::{TcpListener, TcpStream};
use tokio::sync::{OwnedSemaphorePermit, Semaphore, mpsc};
use tokio::time::Instant;
use tokio_util::sync::{CancellationToken, DropGuard};

use crate::config::ClientIpSource;
use crate::http::NodeState;
use crate::limits::session_slots;
use crate::metrics::Exposition;
use crate::sfu::qos::{Contention, QosClass};

pub const UPGRADE_RATE_PER_SECOND: u64 = 20;
pub const UPGRADE_BURST: u64 = 40;
pub const PENDING_PER_SOURCE_MAX: usize = 32;
pub const PENDING_IDLE_EVICT_FLOOR: Duration = Duration::from_millis(500);
const PENDING_SHARED_GROUP_MAX: usize = 4;
const TOKEN_UNITS: u64 = 1_000;
const BUCKET_IDLE: Duration = Duration::from_secs(60);
const CLEANUP_BATCH_MAX: usize = 1_024;
const PROXY_HEADER_TIMEOUT: Duration = Duration::from_secs(5);
const PROXY_ADDRESS_BYTES_MAX: usize = 1_024;
const PROXY_ACCEPT_QUEUE: usize = 64;
pub const PROXY_HANDSHAKES_PER_SOURCE_MAX: usize = 32;
const PROXY_PRELUDE_POLL_FIRST: Duration = Duration::from_millis(5);
const PROXY_PRELUDE_POLL_MAX: Duration = Duration::from_millis(1_000);
pub const FORWARDED_HOPS_MAX: usize = 32;
const PROXY_V2_SIGNATURE: [u8; 12] = *b"\r\n\r\n\0\r\nQUIT\n";
const PROXY_V2_PREFIX_BYTES: usize = 16;
const CLIENT_IP_HEADER: &str = "x-forwarded-for";

pub fn ip_family(ip: IpAddr) -> &'static str {
    match ip {
        IpAddr::V4(_) => "ipv4",
        IpAddr::V6(_) => "ipv6",
    }
}

pub fn canonical_ip(ip: IpAddr) -> IpAddr {
    match ip {
        IpAddr::V6(v6) => v6.to_ipv4_mapped().map_or(IpAddr::V6(v6), IpAddr::V4),
        IpAddr::V4(_) => ip,
    }
}

pub fn rate_limit_key(ip: IpAddr) -> IpAddr {
    match canonical_ip(ip) {
        IpAddr::V6(v6) => {
            let segments = v6.segments();
            IpAddr::V6(Ipv6Addr::new(
                segments[0],
                segments[1],
                segments[2],
                segments[3],
                0,
                0,
                0,
                0,
            ))
        }
        v4 => v4,
    }
}

#[derive(Clone, Copy, Debug)]
struct Bucket {
    tokens: u64,
    last_ms: u64,
}

#[derive(Debug)]
struct Buckets {
    entries: HashMap<IpAddr, Bucket>,
    ages: BTreeSet<(u64, IpAddr)>,
}

#[derive(Debug)]
pub struct UpgradeBuckets {
    origin: Instant,
    rate: u64,
    burst: u64,
    limit: usize,
    state: Mutex<Buckets>,
}

impl UpgradeBuckets {
    pub fn new(rate: u64, burst: u64, limit: usize) -> Self {
        assert!(rate > 0 && burst > 0 && limit > 0);
        Self {
            origin: Instant::now(),
            rate,
            burst,
            limit,
            state: Mutex::new(Buckets {
                entries: HashMap::new(),
                ages: BTreeSet::new(),
            }),
        }
    }

    pub fn admit(&self, ip: IpAddr) -> bool {
        let key = rate_limit_key(ip);
        let now_ms = u64::try_from(self.origin.elapsed().as_millis()).unwrap_or(u64::MAX);
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(|poison| poison.into_inner());
        Self::evict_idle(&mut state, now_ms);
        let capacity = self.burst * TOKEN_UNITS;
        let (refilled, previous) = match state.entries.get(&key) {
            Some(bucket) => {
                let elapsed = now_ms.saturating_sub(bucket.last_ms);
                let refilled = capacity.min(
                    bucket
                        .tokens
                        .saturating_add(elapsed.saturating_mul(self.rate)),
                );
                (refilled, Some(bucket.last_ms))
            }
            None => {
                if state.entries.len() >= self.limit {
                    Self::evict_oldest(&mut state);
                }
                (capacity, None)
            }
        };
        let allowed = refilled >= TOKEN_UNITS;
        let tokens = if allowed {
            refilled - TOKEN_UNITS
        } else {
            refilled
        };
        if let Some(last_ms) = previous {
            state.ages.remove(&(last_ms, key));
        }
        state.entries.insert(
            key,
            Bucket {
                tokens,
                last_ms: now_ms,
            },
        );
        state.ages.insert((now_ms, key));
        allowed
    }

    pub fn len(&self) -> usize {
        self.state
            .lock()
            .unwrap_or_else(|poison| poison.into_inner())
            .entries
            .len()
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    fn evict_idle(state: &mut Buckets, now_ms: u64) {
        let idle_ms = u64::try_from(BUCKET_IDLE.as_millis()).unwrap_or(u64::MAX);
        let cutoff = now_ms.saturating_sub(idle_ms);
        for _ in 0..CLEANUP_BATCH_MAX {
            match state.ages.first().copied() {
                Some((last_ms, key)) if last_ms < cutoff => {
                    state.ages.remove(&(last_ms, key));
                    state.entries.remove(&key);
                }
                _ => return,
            }
        }
    }

    fn evict_oldest(state: &mut Buckets) {
        if let Some((_, key)) = state.ages.pop_first() {
            state.entries.remove(&key);
        }
    }
}

pub fn eviction_group(ip: IpAddr) -> IpAddr {
    match canonical_ip(ip) {
        IpAddr::V6(v6) => {
            let segments = v6.segments();
            IpAddr::V6(Ipv6Addr::new(
                segments[0],
                segments[1],
                segments[2],
                0,
                0,
                0,
                0,
                0,
            ))
        }
        v4 => v4,
    }
}

pub const PENDING_SOCKETS_MAX_SERIES: &str = "fluxer_voice_pending_sockets_max";
pub const PENDING_REFUSALS_TOTAL: &str = "fluxer_voice_pending_refusals_total";
pub const PENDING_EVICTIONS_TOTAL: &str = "fluxer_voice_pending_evictions_total";

#[derive(Debug)]
struct PendingEntry {
    source: IpAddr,
    group: IpAddr,
    inserted_at: Instant,
    evict: CancellationToken,
}

#[derive(Debug, Default)]
struct PendingGroup {
    held: usize,
    idle: BTreeSet<(Instant, u64)>,
}

#[derive(Debug, Default)]
struct PendingPool {
    next: u64,
    entries: HashMap<u64, PendingEntry>,
    sources: HashMap<IpAddr, usize>,
    groups: HashMap<IpAddr, PendingGroup>,
    weights: BTreeSet<(usize, IpAddr)>,
    oldest: BTreeMap<usize, BTreeSet<(Instant, u64)>>,
}

impl PendingPool {
    fn held(&self, group: IpAddr) -> usize {
        self.groups.get(&group).map_or(0, |group| group.held)
    }

    fn oldest_key(&self, group: IpAddr) -> Option<(usize, (Instant, u64))> {
        let group = self.groups.get(&group)?;
        Some((group.held, *group.idle.first()?))
    }

    fn reindex(&mut self, group: IpAddr, before: Option<(usize, (Instant, u64))>) {
        let after = self.oldest_key(group);
        if before == after {
            return;
        }
        if let Some((held, key)) = before
            && let Some(level) = self.oldest.get_mut(&held)
        {
            level.remove(&key);
            if level.is_empty() {
                self.oldest.remove(&held);
            }
        }
        if let Some((held, key)) = after {
            self.oldest.entry(held).or_default().insert(key);
        }
    }

    fn reweigh(&mut self, group: IpAddr, from: usize, to: usize) {
        if from > 0 {
            self.weights.remove(&(from, group));
        }
        if to > 0 {
            self.weights.insert((to, group));
        }
    }

    fn insert(&mut self, source: IpAddr, group: IpAddr, now: Instant) -> (u64, CancellationToken) {
        let id = self.next;
        self.next += 1;
        let evict = CancellationToken::new();
        self.entries.insert(
            id,
            PendingEntry {
                source,
                group,
                inserted_at: now,
                evict: evict.clone(),
            },
        );
        *self.sources.entry(source).or_default() += 1;
        let before = self.oldest_key(group);
        let entry = self.groups.entry(group).or_default();
        entry.held += 1;
        entry.idle.insert((now, id));
        let held = entry.held;
        self.reweigh(group, held - 1, held);
        self.reindex(group, before);
        (id, evict)
    }

    fn remove(&mut self, id: u64) -> Option<PendingEntry> {
        let entry = self.entries.remove(&id)?;
        if let Some(held) = self.sources.get_mut(&entry.source) {
            *held -= 1;
            if *held == 0 {
                self.sources.remove(&entry.source);
            }
        }
        let before = self.oldest_key(entry.group);
        let group = self
            .groups
            .get_mut(&entry.group)
            .expect("a pending entry counts toward its group");
        group.held -= 1;
        group.idle.remove(&(entry.inserted_at, id));
        let held = group.held;
        if held == 0 {
            self.groups.remove(&entry.group);
        }
        self.reweigh(entry.group, held + 1, held);
        self.reindex(entry.group, before);
        Some(entry)
    }

    fn identifying(&mut self, id: u64) -> bool {
        let Some((group, inserted_at)) = self
            .entries
            .get(&id)
            .map(|entry| (entry.group, entry.inserted_at))
        else {
            return false;
        };
        let before = self.oldest_key(group);
        if let Some(entry) = self.groups.get_mut(&group) {
            entry.idle.remove(&(inserted_at, id));
        }
        self.reindex(group, before);
        true
    }

    fn is_idle(&self, id: u64) -> bool {
        self.entries.get(&id).is_some_and(|entry| {
            self.groups
                .get(&entry.group)
                .is_some_and(|group| group.idle.contains(&(entry.inserted_at, id)))
        })
    }

    fn victim(&self, newcomer: IpAddr, now: Instant) -> Option<u64> {
        let after = self.held(newcomer) + 1;
        self.heaviest_idle(after, now)
            .or_else(|| self.oldest_idle(after, now))
    }

    fn heaviest_idle(&self, after: usize, now: Instant) -> Option<u64> {
        let lightest = after.max(1) + 1;
        for &(held, group) in self.weights.iter().rev() {
            if held < lightest || held <= PENDING_SHARED_GROUP_MAX {
                break;
            }
            if let Some(&(_, id)) = self.groups.get(&group).and_then(|group| group.idle.first()) {
                return Some(id);
            }
        }
        if lightest > PENDING_SHARED_GROUP_MAX {
            return None;
        }
        let cutoff = now.checked_sub(PENDING_IDLE_EVICT_FLOOR)?;
        self.oldest
            .range(lightest..=PENDING_SHARED_GROUP_MAX)
            .rev()
            .find_map(|(_, level)| {
                level
                    .first()
                    .filter(|&&(inserted_at, _)| inserted_at <= cutoff)
            })
            .map(|&(_, id)| id)
    }

    fn oldest_idle(&self, after: usize, now: Instant) -> Option<u64> {
        let cutoff = now.checked_sub(PENDING_IDLE_EVICT_FLOOR)?;
        self.oldest
            .range(after..)
            .filter_map(|(_, level)| level.first())
            .min()
            .filter(|&&(inserted_at, _)| inserted_at <= cutoff)
            .map(|&(_, id)| id)
    }
}

#[derive(Debug)]
pub struct Admission {
    buckets: UpgradeBuckets,
    pending: AtomicUsize,
    pending_max: usize,
    pool: Mutex<PendingPool>,
    refusals: [AtomicU64; PendingRefusal::ALL.len()],
    evictions: AtomicU64,
    sessions: AtomicUsize,
    sessions_max: usize,
    node: Arc<NodeState>,
}

#[derive(Debug)]
pub struct PendingPermit {
    admission: Arc<Admission>,
    id: u64,
    evict: CancellationToken,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PendingRefusal {
    Source,
    Node,
}

impl PendingRefusal {
    pub const ALL: [Self; 2] = [Self::Source, Self::Node];

    pub const fn label(self) -> &'static str {
        match self {
            Self::Source => "source",
            Self::Node => "node",
        }
    }
}

#[derive(Debug)]
pub struct SessionPermit {
    admission: Arc<Admission>,
}

impl Admission {
    pub fn new(
        buckets: UpgradeBuckets,
        pending_max: usize,
        sessions_max: usize,
        node: Arc<NodeState>,
    ) -> Arc<Self> {
        node.set_pending_sockets(0, pending_max);
        Arc::new(Self {
            buckets,
            pending: AtomicUsize::new(0),
            pending_max,
            pool: Mutex::new(PendingPool::default()),
            refusals: Default::default(),
            evictions: AtomicU64::new(0),
            sessions: AtomicUsize::new(0),
            sessions_max,
            node,
        })
    }

    fn publish_pending(&self, pending: usize) {
        self.pending.store(pending, Ordering::Release);
        self.node.set_pending_sockets(pending, self.pending_max);
    }

    pub fn admit_source(&self, ip: IpAddr) -> bool {
        self.buckets.admit(ip)
    }

    pub fn try_pending(self: &Arc<Self>, ip: IpAddr) -> Result<PendingPermit, PendingRefusal> {
        let source = rate_limit_key(ip);
        let group = eviction_group(ip);
        let now = Instant::now();
        let mut pool = self.lock_pool();
        if pool.sources.get(&source).copied().unwrap_or(0) >= PENDING_PER_SOURCE_MAX {
            return Err(self.refuse(PendingRefusal::Source));
        }
        if pool.entries.len() >= self.pending_max {
            let victim = pool
                .victim(group, now)
                .ok_or_else(|| self.refuse(PendingRefusal::Node))?;
            let evicted = pool.remove(victim).expect("the victim is pending");
            evicted.evict.cancel();
            self.evictions.fetch_add(1, Ordering::Relaxed);
        }
        let (id, evict) = pool.insert(source, group, now);
        self.publish_pending(pool.entries.len());
        Ok(PendingPermit {
            admission: self.clone(),
            id,
            evict,
        })
    }

    fn refuse(&self, refusal: PendingRefusal) -> PendingRefusal {
        self.refusals[refusal as usize].fetch_add(1, Ordering::Relaxed);
        refusal
    }

    fn lock_pool(&self) -> std::sync::MutexGuard<'_, PendingPool> {
        self.pool
            .lock()
            .unwrap_or_else(|poison| poison.into_inner())
    }

    fn release_pending(&self, id: u64) {
        let mut pool = self.lock_pool();
        if pool.remove(id).is_some() {
            self.publish_pending(pool.entries.len());
        }
    }

    pub fn pending(&self) -> usize {
        self.pending.load(Ordering::Acquire)
    }

    pub fn pending_max(&self) -> usize {
        self.pending_max
    }

    pub fn refusals(&self, refusal: PendingRefusal) -> u64 {
        self.refusals[refusal as usize].load(Ordering::Relaxed)
    }

    pub fn evictions(&self) -> u64 {
        self.evictions.load(Ordering::Relaxed)
    }

    pub fn sessions(&self) -> usize {
        self.sessions.load(Ordering::Acquire)
    }

    fn publish_sessions(&self) {
        self.node.set_sessions(self.sessions());
    }

    pub fn render(&self, out: &mut Exposition) {
        out.gauge(PENDING_SOCKETS_MAX_SERIES, self.pending_max as u64);
        out.labelled(
            PENDING_REFUSALS_TOTAL,
            "counter",
            PendingRefusal::ALL
                .iter()
                .map(|refusal| (vec![("reason", refusal.label())], self.refusals(*refusal))),
        );
        out.counter(PENDING_EVICTIONS_TOTAL, self.evictions());
    }
}

impl PendingPermit {
    pub fn identifying(&self) -> bool {
        self.admission.lock_pool().identifying(self.id)
    }

    pub fn identifying_started(&self) -> bool {
        !self.admission.lock_pool().is_idle(self.id)
    }

    pub fn evicted(&self) -> &CancellationToken {
        &self.evict
    }

    pub fn into_session(
        self,
        class: QosClass,
        contention: &Contention,
    ) -> Result<SessionPermit, Self> {
        let slots = session_slots(self.admission.sessions_max, class, contention);
        let reserved =
            self.admission
                .sessions
                .try_update(Ordering::AcqRel, Ordering::Acquire, |current| {
                    (current < slots.limit).then_some(current + 1)
                });
        slots.record(reserved.unwrap_or_else(|current| current), contention);
        if reserved.is_err() {
            return Err(self);
        }
        self.admission.publish_sessions();
        Ok(SessionPermit {
            admission: self.admission.clone(),
        })
    }
}

impl Drop for PendingPermit {
    fn drop(&mut self) {
        self.admission.release_pending(self.id);
    }
}

impl Drop for SessionPermit {
    fn drop(&mut self) {
        self.admission.sessions.fetch_sub(1, Ordering::AcqRel);
        self.admission.publish_sessions();
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct PeerAddr {
    pub peer: SocketAddr,
    pub proxied: Option<SocketAddr>,
}

impl Connected<IncomingStream<'_, VoiceListener>> for PeerAddr {
    fn connect_info(stream: IncomingStream<'_, VoiceListener>) -> Self {
        *stream.remote_addr()
    }
}

#[derive(Clone, Debug)]
pub struct ClientIpResolver {
    source: ClientIpSource,
    trusted: Arc<[IpNet]>,
}

impl ClientIpResolver {
    pub fn new(source: ClientIpSource, trusted: &[IpNet]) -> Self {
        Self {
            source,
            trusted: trusted.into(),
        }
    }

    pub fn source(&self) -> ClientIpSource {
        self.source
    }

    fn trusts(&self, ip: IpAddr) -> bool {
        let ip = canonical_ip(ip);
        self.trusted.iter().any(|network| network.contains(&ip))
    }

    pub fn resolve(&self, addr: PeerAddr, headers: &HeaderMap) -> Option<IpAddr> {
        let peer = canonical_ip(addr.peer.ip());
        match self.source {
            ClientIpSource::Peer => Some(peer),
            ClientIpSource::ProxyProtocol => match addr.proxied {
                Some(client) => Some(canonical_ip(client.ip())),
                None if self.trusts(peer) => None,
                None => Some(peer),
            },
            ClientIpSource::Xff if self.trusts(peer) => Some(self.forwarded(peer, headers)),
            ClientIpSource::Xff => Some(peer),
        }
    }

    fn forwarded(&self, peer: IpAddr, headers: &HeaderMap) -> IpAddr {
        let mut values = headers.get_all(CLIENT_IP_HEADER).iter().peekable();
        if values.peek().is_none() {
            return peer;
        }
        let mut hops = VecDeque::with_capacity(FORWARDED_HOPS_MAX);
        for value in values {
            let Ok(text) = value.to_str() else {
                return rejected_forwarded_header(peer);
            };
            for entry in text.split(',') {
                let Ok(ip) = entry.trim().parse::<IpAddr>() else {
                    return rejected_forwarded_header(peer);
                };
                if hops.len() == FORWARDED_HOPS_MAX {
                    hops.pop_front();
                }
                hops.push_back(canonical_ip(ip));
            }
        }
        assert!(hops.len() <= FORWARDED_HOPS_MAX);
        hops.iter()
            .rev()
            .copied()
            .find(|hop| !self.trusts(*hop))
            .or_else(|| hops.front().copied())
            .unwrap_or(peer)
    }
}

fn rejected_forwarded_header(peer: IpAddr) -> IpAddr {
    tracing::warn!(
        event = "trusted_voice_client_ip_header_rejected",
        header = CLIENT_IP_HEADER,
        "trusted voice client IP header rejected"
    );
    peer
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum ProxyHeaderError {
    Version,
    Command,
    Family,
    Length,
}

pub fn parse_proxy_v2(
    prefix: &[u8; PROXY_V2_PREFIX_BYTES],
    addresses: &[u8],
) -> Result<Option<SocketAddr>, ProxyHeaderError> {
    if prefix[..12] != PROXY_V2_SIGNATURE || prefix[12] >> 4 != 2 {
        return Err(ProxyHeaderError::Version);
    }
    let local = match prefix[12] & 0x0f {
        0 => true,
        1 => false,
        _ => return Err(ProxyHeaderError::Command),
    };
    if usize::from(u16::from_be_bytes([prefix[14], prefix[15]])) != addresses.len() {
        return Err(ProxyHeaderError::Length);
    }
    if local {
        return Ok(None);
    }
    match prefix[13] {
        0x11 | 0x12 => {
            let bytes: [u8; 12] = addresses
                .get(..12)
                .and_then(|slice| slice.try_into().ok())
                .ok_or(ProxyHeaderError::Length)?;
            let ip = IpAddr::from([bytes[0], bytes[1], bytes[2], bytes[3]]);
            let port = u16::from_be_bytes([bytes[8], bytes[9]]);
            Ok(Some(SocketAddr::new(ip, port)))
        }
        0x21 | 0x22 => {
            let bytes: [u8; 36] = addresses
                .get(..36)
                .and_then(|slice| slice.try_into().ok())
                .ok_or(ProxyHeaderError::Length)?;
            let mut octets = [0u8; 16];
            octets.copy_from_slice(&bytes[..16]);
            let port = u16::from_be_bytes([bytes[32], bytes[33]]);
            Ok(Some(SocketAddr::new(IpAddr::from(octets), port)))
        }
        0x00 => Ok(None),
        _ => Err(ProxyHeaderError::Family),
    }
}

enum Prelude {
    Plain,
    Proxy,
}

async fn sniff_prelude(stream: &TcpStream) -> io::Result<Prelude> {
    let mut buffer = [0u8; PROXY_V2_PREFIX_BYTES];
    let mut poll = PROXY_PRELUDE_POLL_FIRST;
    loop {
        let read = stream.peek(&mut buffer).await?;
        if read == 0 {
            return Err(io::ErrorKind::UnexpectedEof.into());
        }
        let compared = read.min(PROXY_V2_SIGNATURE.len());
        if buffer[..compared] != PROXY_V2_SIGNATURE[..compared] {
            return Ok(Prelude::Plain);
        }
        if read >= PROXY_V2_PREFIX_BYTES {
            return Ok(Prelude::Proxy);
        }
        tokio::time::sleep(poll).await;
        poll = (poll * 2).min(PROXY_PRELUDE_POLL_MAX);
    }
}

async fn read_proxy_header(stream: &mut TcpStream) -> io::Result<Option<SocketAddr>> {
    let mut prefix = [0u8; PROXY_V2_PREFIX_BYTES];
    stream.read_exact(&mut prefix).await?;
    let length = usize::from(u16::from_be_bytes([prefix[14], prefix[15]]));
    if length > PROXY_ADDRESS_BYTES_MAX {
        return Err(io::ErrorKind::InvalidData.into());
    }
    let mut addresses = vec![0u8; length];
    stream.read_exact(&mut addresses).await?;
    parse_proxy_v2(&prefix, &addresses).map_err(|_| io::ErrorKind::InvalidData.into())
}

async fn accept_proxied(
    mut stream: TcpStream,
    peer: SocketAddr,
    resolver: &ClientIpResolver,
) -> Option<(TcpStream, PeerAddr)> {
    let family = ip_family(peer.ip());
    let outcome = tokio::time::timeout(PROXY_HEADER_TIMEOUT, async {
        match sniff_prelude(&stream).await? {
            Prelude::Plain => Ok(None),
            Prelude::Proxy if resolver.trusts(peer.ip()) => {
                read_proxy_header(&mut stream).await.map(Some)
            }
            Prelude::Proxy => Err(io::Error::from(io::ErrorKind::PermissionDenied)),
        }
    })
    .await;
    match outcome {
        Ok(Ok(None)) => Some((
            stream,
            PeerAddr {
                peer,
                proxied: None,
            },
        )),
        Ok(Ok(Some(proxied))) => Some((stream, PeerAddr { peer, proxied })),
        Ok(Err(error)) => {
            tracing::warn!(
                event = "voice_proxy_header_rejected",
                source_ip_family = family,
                reason = %error.kind(),
                "PROXY header rejected, closing the socket"
            );
            None
        }
        Err(_) => {
            tracing::warn!(
                event = "voice_proxy_header_timeout",
                source_ip_family = family,
                "PROXY header did not arrive in time, closing the socket"
            );
            None
        }
    }
}

pub struct VoiceListener {
    local: SocketAddr,
    inner: ListenerKind,
}

enum ListenerKind {
    Plain(TcpListener),
    Proxy {
        accepted: mpsc::Receiver<(TcpStream, PeerAddr)>,
        _stop: DropGuard,
    },
}

impl VoiceListener {
    pub fn new(
        listener: TcpListener,
        resolver: ClientIpResolver,
        handshakes_max: usize,
    ) -> io::Result<Self> {
        assert!(handshakes_max > 0);
        let local = listener.local_addr()?;
        if resolver.source() != ClientIpSource::ProxyProtocol {
            return Ok(Self {
                local,
                inner: ListenerKind::Plain(listener),
            });
        }
        let (sender, accepted) = mpsc::channel(PROXY_ACCEPT_QUEUE);
        let stop = CancellationToken::new();
        let token = stop.clone();
        let handshakes = Arc::new(HandshakePools::new(handshakes_max));
        let mut refused = 0u64;
        tokio::spawn(async move {
            loop {
                let accepted = tokio::select! {
                    () = token.cancelled() => return,
                    accepted = listener.accept() => accepted,
                };
                let (stream, peer) = match accepted {
                    Ok(pair) => pair,
                    Err(error) => {
                        tracing::warn!(event = "voice_accept_failed", error = %error, "accept failed");
                        tokio::time::sleep(Duration::from_millis(50)).await;
                        continue;
                    }
                };
                let Some(handshake) = handshakes.try_acquire(peer.ip(), resolver.trusts(peer.ip()))
                else {
                    refused += 1;
                    refuse_handshake(refused, peer, handshakes.handshakes_max);
                    continue;
                };
                let sender = sender.clone();
                let resolver = resolver.clone();
                tokio::spawn(async move {
                    if let Some(connection) = accept_proxied(stream, peer, &resolver).await {
                        let _ = sender.send(connection).await;
                    }
                    drop(handshake);
                });
            }
        });
        Ok(Self {
            local,
            inner: ListenerKind::Proxy {
                accepted,
                _stop: stop.drop_guard(),
            },
        })
    }
}

type HandshakeSources = Arc<Mutex<HashMap<IpAddr, usize>>>;

struct HandshakePools {
    handshakes_max: usize,
    trusted: Arc<Semaphore>,
    untrusted: Arc<Semaphore>,
    sources: HandshakeSources,
}

struct HandshakePermit {
    _pool: OwnedSemaphorePermit,
    source: Option<(HandshakeSources, IpAddr)>,
}

impl HandshakePools {
    fn new(handshakes_max: usize) -> Self {
        Self {
            handshakes_max,
            trusted: Arc::new(Semaphore::new(handshakes_max)),
            untrusted: Arc::new(Semaphore::new(handshakes_max)),
            sources: Arc::default(),
        }
    }

    fn try_acquire(&self, peer: IpAddr, trusted: bool) -> Option<HandshakePermit> {
        if trusted {
            let pool = self.trusted.clone().try_acquire_owned().ok()?;
            return Some(HandshakePermit {
                _pool: pool,
                source: None,
            });
        }
        let source = rate_limit_key(peer);
        let mut sources = lock_sources(&self.sources);
        if sources.get(&source).copied().unwrap_or(0) >= PROXY_HANDSHAKES_PER_SOURCE_MAX {
            return None;
        }
        let pool = self.untrusted.clone().try_acquire_owned().ok()?;
        *sources.entry(source).or_default() += 1;
        Some(HandshakePermit {
            _pool: pool,
            source: Some((self.sources.clone(), source)),
        })
    }
}

impl Drop for HandshakePermit {
    fn drop(&mut self) {
        let Some((sources, source)) = self.source.take() else {
            return;
        };
        let mut sources = lock_sources(&sources);
        let held = sources
            .get_mut(&source)
            .expect("a held handshake permit counts toward its source");
        *held -= 1;
        if *held == 0 {
            sources.remove(&source);
        }
    }
}

fn lock_sources(
    sources: &Mutex<HashMap<IpAddr, usize>>,
) -> std::sync::MutexGuard<'_, HashMap<IpAddr, usize>> {
    sources.lock().unwrap_or_else(|poison| poison.into_inner())
}

fn refuse_handshake(total: u64, peer: SocketAddr, handshakes_max: usize) {
    if total.is_power_of_two() {
        tracing::warn!(
            event = "voice_proxy_handshakes_full",
            source_ip_family = ip_family(peer.ip()),
            handshakes_max,
            refused = total,
            "too many sockets await a PROXY header, closing the socket"
        );
    }
}

impl Listener for VoiceListener {
    type Io = TcpStream;
    type Addr = PeerAddr;

    async fn accept(&mut self) -> (Self::Io, Self::Addr) {
        let (stream, peer) = match &mut self.inner {
            ListenerKind::Plain(listener) => loop {
                match TcpListener::accept(listener).await {
                    Ok((stream, peer)) => {
                        break (
                            stream,
                            PeerAddr {
                                peer,
                                proxied: None,
                            },
                        );
                    }
                    Err(error) => {
                        tracing::warn!(event = "voice_accept_failed", error = %error, "accept failed");
                        tokio::time::sleep(Duration::from_millis(50)).await;
                    }
                }
            },
            ListenerKind::Proxy { accepted, .. } => match accepted.recv().await {
                Some(connection) => connection,
                None => std::future::pending().await,
            },
        };
        if let Err(error) = stream.set_nodelay(true) {
            tracing::warn!(event = "voice_nodelay_failed", error = %error, "TCP_NODELAY failed");
        }
        (stream, peer)
    }

    fn local_addr(&self) -> io::Result<Self::Addr> {
        Ok(PeerAddr {
            peer: self.local,
            proxied: None,
        })
    }
}
