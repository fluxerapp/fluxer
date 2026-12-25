// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap};
use std::net::IpAddr;
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, MutexGuard};
use std::time::Duration;

use fluxer_voice_protocol::quic::framing::EarlyMediaBinding;
use fluxer_voice_protocol::signalling::{VOICE_CONNECT_TOKEN_BYTES, VOICE_EARLY_MEDIA_VERSION};
use serde_json::{Value, json};
use subtle::ConstantTimeEq as _;
use tokio::sync::oneshot;
use tokio::time::Instant;
use zeroize::Zeroizing;

use crate::auth::{AuthError, NodeCredentials, ReplayCache};
use crate::control::pending::ControlTables;
use crate::metrics::Exposition;

pub const EARLY_MEDIA_HOLD: Duration = Duration::from_secs(4);
pub const EARLY_MEDIA_HELD_PER_IP_MAX: usize = 4;

pub const EARLY_MEDIA_ADMISSIONS_TOTAL: &str = "fluxer_voice_early_media_admissions_total";
pub const EARLY_MEDIA_HELD: &str = "fluxer_voice_early_media_held";

pub type ConnectTokenSecret = Zeroizing<[u8; VOICE_CONNECT_TOKEN_BYTES]>;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EarlyRefusal {
    Token(AuthError),
    Removed,
    Replayed,
    BindingMismatch,
    IpLimit,
    Full,
}

impl EarlyRefusal {
    pub fn label(self) -> &'static str {
        match self {
            Self::Token(_) => "refused_token",
            Self::Removed => "refused_removed",
            Self::Replayed => "refused_replayed",
            Self::BindingMismatch => "refused_binding",
            Self::IpLimit => "refused_ip_limit",
            Self::Full => "refused_full",
        }
    }

    pub fn close_reason(self) -> &'static [u8] {
        match self {
            Self::Token(_) | Self::Removed => b"early media token refused",
            Self::Replayed => b"early media token already used",
            Self::BindingMismatch => b"early media binding mismatch",
            Self::IpLimit | Self::Full => b"early media capacity exhausted",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Outcome {
    HeldThenBound,
    BoundOnArrival,
    Expired,
    Refused(EarlyRefusal),
}

impl Outcome {
    const LABELS: [&'static str; 9] = [
        "held_then_bound",
        "bound_on_arrival",
        "expired",
        "refused_token",
        "refused_removed",
        "refused_replayed",
        "refused_binding",
        "refused_ip_limit",
        "refused_full",
    ];

    fn label(self) -> &'static str {
        match self {
            Self::HeldThenBound => "held_then_bound",
            Self::BoundOnArrival => "bound_on_arrival",
            Self::Expired => "expired",
            Self::Refused(refusal) => refusal.label(),
        }
    }

    fn index(self) -> usize {
        let label = self.label();
        Self::LABELS
            .iter()
            .position(|known| *known == label)
            .expect("every early media outcome has a label")
    }
}

#[derive(Default)]
pub struct EarlyMediaMetrics {
    outcomes: [AtomicU64; Outcome::LABELS.len()],
    held: AtomicU64,
}

impl EarlyMediaMetrics {
    fn count(&self, outcome: Outcome) {
        self.outcomes[outcome.index()].fetch_add(1, Ordering::Relaxed);
    }

    #[must_use]
    pub fn outcome(&self, label: &str) -> u64 {
        Outcome::LABELS
            .iter()
            .position(|known| *known == label)
            .map_or(0, |index| self.outcomes[index].load(Ordering::Relaxed))
    }

    #[must_use]
    pub fn held(&self) -> u64 {
        self.held.load(Ordering::Relaxed)
    }

    pub fn render(&self, out: &mut Exposition) {
        out.labelled(
            EARLY_MEDIA_ADMISSIONS_TOTAL,
            "counter",
            Outcome::LABELS
                .iter()
                .map(|label| (vec![("outcome", *label)], self.outcome(label))),
        );
        out.gauge(EARLY_MEDIA_HELD, self.held());
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EarlyMediaTransport {
    pub hostname: String,
    pub quic_port: u16,
}

impl EarlyMediaTransport {
    pub fn descriptor(&self, quic_tls_authentication: Value) -> Value {
        json!({
            "v": VOICE_EARLY_MEDIA_VERSION,
            "hostname": self.hostname,
            "quic_port": self.quic_port,
            "quic_tls_authentication": quic_tls_authentication,
        })
    }
}

struct Held {
    sub: String,
    ip: IpAddr,
    ticket: u64,
    binding: Zeroizing<EarlyMediaBinding>,
    deliver: oneshot::Sender<ConnectTokenSecret>,
}

struct Bound {
    sub: String,
    binding: Zeroizing<EarlyMediaBinding>,
    connect_token: ConnectTokenSecret,
    expires_at: Instant,
    order: u64,
}

#[derive(Default)]
struct DeskState {
    held: HashMap<String, Held>,
    held_per_ip: HashMap<IpAddr, usize>,
    bound: HashMap<String, Bound>,
    bound_order: BTreeMap<(Instant, u64), String>,
    spent: ReplayCache,
    next_ticket: u64,
}

impl DeskState {
    fn next(&mut self) -> u64 {
        self.next_ticket = self
            .next_ticket
            .checked_add(1)
            .expect("early media ticket counter does not wrap");
        self.next_ticket
    }

    fn take_held(&mut self, jti: &str) -> Option<Held> {
        let held = self.held.remove(jti)?;
        let count = self
            .held_per_ip
            .get_mut(&held.ip)
            .expect("a held early connection counts against its address");
        *count -= 1;
        if *count == 0 {
            self.held_per_ip.remove(&held.ip);
        }
        Some(held)
    }

    fn take_bound(&mut self, jti: &str) -> Option<Bound> {
        let bound = self.bound.remove(jti)?;
        assert!(
            self.bound_order
                .remove(&(bound.expires_at, bound.order))
                .is_some()
        );
        Some(bound)
    }

    fn purge_bound(&mut self, now: Instant) -> usize {
        let mut purged = 0;
        while let Some((&(expires_at, _), _)) = self.bound_order.first_key_value() {
            if expires_at > now {
                break;
            }
            let (_, jti) = self
                .bound_order
                .pop_first()
                .expect("the first bound entry is present");
            assert!(self.bound.remove(&jti).is_some());
            purged += 1;
        }
        purged
    }

    fn evict_oldest_bound(&mut self) {
        if let Some((_, jti)) = self.bound_order.pop_first() {
            assert!(self.bound.remove(&jti).is_some());
        }
    }
}

pub enum EarlyAdmission {
    Bound(ConnectTokenSecret),
    Waiting(EarlyTicket),
}

pub struct EarlyTicket {
    desk: Arc<EarlyMediaDesk>,
    jti: String,
    ticket: u64,
    receiver: Option<oneshot::Receiver<ConnectTokenSecret>>,
}

impl EarlyTicket {
    pub async fn bound(mut self) -> Option<ConnectTokenSecret> {
        let receiver = self
            .receiver
            .take()
            .expect("an early ticket is awaited once");
        match tokio::time::timeout(EARLY_MEDIA_HOLD, receiver).await {
            Ok(Ok(token)) => Some(token),
            Ok(Err(_)) => None,
            Err(_) => {
                if self.desk.release(&self.jti, self.ticket) {
                    self.desk.metrics.count(Outcome::Expired);
                }
                None
            }
        }
    }
}

impl Drop for EarlyTicket {
    fn drop(&mut self) {
        self.desk.release(&self.jti, self.ticket);
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct EarlyMediaLimits {
    pub held_max: usize,
    pub bound_max: usize,
}

impl EarlyMediaLimits {
    pub fn from_budget(budget: &crate::budget::NodeBudget) -> Self {
        Self {
            held_max: budget.early_media_held,
            bound_max: budget.early_media_bound,
        }
    }
}

pub struct EarlyMediaDesk {
    credentials: NodeCredentials,
    limits: EarlyMediaLimits,
    control: Arc<ControlTables>,
    clock: fn() -> u64,
    state: Mutex<DeskState>,
    metrics: Arc<EarlyMediaMetrics>,
}

impl EarlyMediaDesk {
    pub fn new(
        credentials: NodeCredentials,
        control: Arc<ControlTables>,
        clock: fn() -> u64,
        metrics: Arc<EarlyMediaMetrics>,
        limits: EarlyMediaLimits,
    ) -> Self {
        assert!(limits.held_max > 0);
        assert!(limits.bound_max > 0);
        Self {
            credentials,
            limits,
            control,
            clock,
            state: Mutex::default(),
            metrics,
        }
    }

    pub fn metrics(&self) -> Arc<EarlyMediaMetrics> {
        Arc::clone(&self.metrics)
    }

    pub fn admit(
        self: &Arc<Self>,
        token: &[u8],
        binding: &EarlyMediaBinding,
        ip: IpAddr,
        now: Instant,
    ) -> Result<EarlyAdmission, EarlyRefusal> {
        let admitted = self.admit_checked(token, binding, ip, now);
        match &admitted {
            Ok(EarlyAdmission::Bound(_)) => self.metrics.count(Outcome::BoundOnArrival),
            Ok(EarlyAdmission::Waiting(_)) => {}
            Err(refusal) => self.metrics.count(Outcome::Refused(*refusal)),
        }
        admitted
    }

    fn admit_checked(
        self: &Arc<Self>,
        token: &[u8],
        binding: &EarlyMediaBinding,
        ip: IpAddr,
        now: Instant,
    ) -> Result<EarlyAdmission, EarlyRefusal> {
        let unix_now = (self.clock)();
        let token =
            std::str::from_utf8(token).map_err(|_| EarlyRefusal::Token(AuthError::Malformed))?;
        let claims = self
            .credentials
            .verify_connect(token, unix_now)
            .map_err(EarlyRefusal::Token)?;
        if self.control.refuses(
            &claims.room,
            &claims.sub,
            &claims.jti,
            claims.authorized_us(),
            unix_now,
        ) {
            return Err(EarlyRefusal::Removed);
        }
        let key = claims.early_media_key();
        let mut state = self.lock();
        state.purge_bound(now);
        if state.held.contains_key(&key) {
            return Err(EarlyRefusal::Replayed);
        }
        let waiting = state
            .bound
            .get(&key)
            .map(|bound| bool::from(bound.binding.ct_eq(binding)) && bound.sub == claims.sub);
        if waiting.is_none() {
            if state.held.len() >= self.limits.held_max {
                return Err(EarlyRefusal::Full);
            }
            if state.held_per_ip.get(&ip).copied().unwrap_or(0) >= EARLY_MEDIA_HELD_PER_IP_MAX {
                return Err(EarlyRefusal::IpLimit);
            }
        }
        state
            .spent
            .check_and_insert(&key, claims.exp, unix_now)
            .map_err(|error| match error {
                AuthError::ReplayCacheFull => EarlyRefusal::Full,
                _ => EarlyRefusal::Replayed,
            })?;
        match waiting {
            Some(true) => {
                let bound = state
                    .take_bound(&key)
                    .expect("the matched bound entry is present");
                return Ok(EarlyAdmission::Bound(bound.connect_token));
            }
            Some(false) => {
                state.take_bound(&key);
                return Err(EarlyRefusal::BindingMismatch);
            }
            None => {}
        }
        let ticket = state.next();
        let (deliver, receiver) = oneshot::channel();
        *state.held_per_ip.entry(ip).or_insert(0) += 1;
        state.held.insert(
            key.clone(),
            Held {
                sub: claims.sub,
                ip,
                ticket,
                binding: Zeroizing::new(*binding),
                deliver,
            },
        );
        self.metrics
            .held
            .store(state.held.len() as u64, Ordering::Relaxed);
        drop(state);
        Ok(EarlyAdmission::Waiting(EarlyTicket {
            desk: Arc::clone(self),
            jti: key,
            ticket,
            receiver: Some(receiver),
        }))
    }

    pub fn bind(
        &self,
        sub: &str,
        jti: &str,
        binding: &EarlyMediaBinding,
        connect_token: &[u8; VOICE_CONNECT_TOKEN_BYTES],
        now: Instant,
    ) {
        let mut state = self.lock();
        state.purge_bound(now);
        if let Some(held) = state.take_held(jti) {
            self.metrics
                .held
                .store(state.held.len() as u64, Ordering::Relaxed);
            drop(state);
            if held.sub == sub && bool::from(held.binding.ct_eq(binding)) {
                if held.deliver.send(Zeroizing::new(*connect_token)).is_ok() {
                    self.metrics.count(Outcome::HeldThenBound);
                }
            } else {
                self.metrics
                    .count(Outcome::Refused(EarlyRefusal::BindingMismatch));
            }
            return;
        }
        if state.bound.contains_key(jti) {
            return;
        }
        if state.bound.len() >= self.limits.bound_max {
            state.evict_oldest_bound();
        }
        let order = state.next();
        let expires_at = now + EARLY_MEDIA_HOLD;
        state
            .bound_order
            .insert((expires_at, order), jti.to_owned());
        state.bound.insert(
            jti.to_owned(),
            Bound {
                sub: sub.to_owned(),
                binding: Zeroizing::new(*binding),
                connect_token: Zeroizing::new(*connect_token),
                expires_at,
                order,
            },
        );
        assert_eq!(state.bound.len(), state.bound_order.len());
    }

    pub fn forget(&self, jti: &str) {
        self.lock().take_bound(jti);
    }

    fn release(&self, jti: &str, ticket: u64) -> bool {
        let mut state = self.lock();
        let current = state
            .held
            .get(jti)
            .is_some_and(|held| held.ticket == ticket);
        if current {
            state.take_held(jti);
            self.metrics
                .held
                .store(state.held.len() as u64, Ordering::Relaxed);
        }
        current
    }

    fn lock(&self) -> MutexGuard<'_, DeskState> {
        self.state
            .lock()
            .unwrap_or_else(|poison| poison.into_inner())
    }
}
