// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap};
use std::net::IpAddr;
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};
use std::time::{Duration, Instant};

use fluxer_voice_protocol::quic::protocol::MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE;
use quinn::Endpoint;
use tokio::sync::{OwnedSemaphorePermit, watch};

use crate::migrate::link::IncomingLink;
use crate::sfu::metrics::add_atomic_counter;
use crate::sfu::task_ownership::TaskOwner;

use super::admission_limit::ControlAdmission;
use super::established_session_capacity::EstablishedSessionCapacitySnapshot;
use super::media_connection::{MediaAdmissionOutcome, admit_connection};
use super::plane::{ControlPlane, SocketBufferSizes};

const QUIC_PENDING_CONNECTION_MAX: usize = 1024;
const QUIC_ADMISSION_IP_TRACKING_MAX: usize = 8192;
const QUIC_ADMISSION_IP_EXPIRY_PURGE_MAX: usize = 256;
const QUIC_ADMISSION_IP_STALE: Duration = Duration::from_secs(60);
const QUIC_HANDSHAKE_RATE_WINDOW: Duration = Duration::from_secs(1);
const QUIC_HANDSHAKES_PER_IP_WINDOW_MAX: u32 = 32;
const QUIC_HANDSHAKES_GLOBAL_RETRY_THRESHOLD: u32 = 256;
const QUIC_HANDSHAKE_TIMEOUT: Duration = Duration::from_secs(5);
const QUIC_AUTH_TIMEOUT: Duration = Duration::from_secs(5);

struct HandshakeWindow {
    started_at: Instant,
    attempts: u32,
}

impl HandshakeWindow {
    fn new(now: Instant) -> Self {
        Self {
            started_at: now,
            attempts: 0,
        }
    }

    fn observe(&mut self, now: Instant) -> u32 {
        let elapsed = now
            .checked_duration_since(self.started_at)
            .expect("QUIC handshake observation time is monotonic");
        if elapsed >= QUIC_HANDSHAKE_RATE_WINDOW {
            self.started_at = now;
            self.attempts = 0;
        }
        self.attempts = self
            .attempts
            .checked_add(1)
            .expect("QUIC handshake attempts fit within one bounded rate window");
        self.attempts
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum QuicAdmissionRefusal {
    Retry,
    Ignore,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum QuicAdmissionDecision {
    Accept,
    Refuse(QuicAdmissionRefusal),
}

struct QuicAdmissionGate {
    global: HandshakeWindow,
    per_ip: HashMap<IpAddr, IpHandshakeWindow>,
    ip_expiries: BTreeMap<(Instant, u64), IpAddr>,
    next_ip_expiry_id: u64,
}

struct IpHandshakeWindow {
    window: HandshakeWindow,
    expires_at: Instant,
    expiry_id: u64,
}

#[derive(Default)]
pub(super) struct QuicAdmissionMetrics {
    pub(super) handshake_attempts: AtomicU64,
    pub(super) retry_responses: AtomicU64,
    pub(super) admission_refused: AtomicU64,
    pub(super) handshake_failures: AtomicU64,
    pub(super) handshake_timeouts: AtomicU64,
    pub(super) webtransport_rejects: AtomicU64,
    pub(super) auth_failures: AtomicU64,
    pub(super) auth_timeouts: AtomicU64,
    pub(super) admission_successes: AtomicU64,
    pub(super) worker_handoff_failures: AtomicU64,
    pub(super) worker_handoff_overloads: AtomicU64,
}

impl QuicAdmissionMetrics {
    pub(super) fn snapshot(
        &self,
        socket_buffers: SocketBufferSizes,
        established_sessions: EstablishedSessionCapacitySnapshot,
    ) -> crate::sfu::metrics::NodeMetrics {
        crate::sfu::metrics::NodeMetrics {
            quic_socket_receive_buffer_bytes: socket_buffers.receive_bytes as u64,
            quic_socket_send_buffer_bytes: socket_buffers.send_bytes as u64,
            quic_handshake_attempts: self.handshake_attempts.load(Ordering::Relaxed),
            quic_retry_responses: self.retry_responses.load(Ordering::Relaxed),
            quic_admission_refused: self.admission_refused.load(Ordering::Relaxed),
            quic_handshake_failures: self.handshake_failures.load(Ordering::Relaxed),
            quic_handshake_timeouts: self.handshake_timeouts.load(Ordering::Relaxed),
            quic_webtransport_rejects: self.webtransport_rejects.load(Ordering::Relaxed),
            quic_auth_failures: self.auth_failures.load(Ordering::Relaxed),
            quic_auth_timeouts: self.auth_timeouts.load(Ordering::Relaxed),
            quic_admission_successes: self.admission_successes.load(Ordering::Relaxed),
            quic_established_session_capacity: established_sessions.capacity,
            quic_established_sessions: established_sessions.in_flight,
            quic_established_session_overloads: established_sessions.overloads,
            quic_established_session_handoff_failures: self
                .worker_handoff_failures
                .load(Ordering::Relaxed),
            quic_established_session_handoff_overloads: self
                .worker_handoff_overloads
                .load(Ordering::Relaxed),
            channel_assignments: 0,
            channel_assignments_provisioning: 0,
            channel_assignments_materialized: 0,
            channel_assignments_outcome_unknown: 0,
        }
    }
}

impl QuicAdmissionGate {
    fn new(now: Instant) -> Self {
        Self {
            global: HandshakeWindow::new(now),
            per_ip: HashMap::new(),
            ip_expiries: BTreeMap::new(),
            next_ip_expiry_id: 0,
        }
    }

    fn decide(
        &mut self,
        ip: IpAddr,
        address_validated: bool,
        may_retry: bool,
        now: Instant,
    ) -> QuicAdmissionDecision {
        let global_attempts = self.global.observe(now);
        let ip_attempts = self.observe_ip(ip, now);
        let global_overload = global_attempts > QUIC_HANDSHAKES_GLOBAL_RETRY_THRESHOLD;
        let ip_overload = ip_attempts > QUIC_HANDSHAKES_PER_IP_WINDOW_MAX;
        if global_overload {
            let refusal = refusal_for_incoming(address_validated, may_retry);
            return QuicAdmissionDecision::Refuse(refusal);
        }
        if ip_overload {
            let refusal = refusal_for_incoming(address_validated, may_retry);
            return QuicAdmissionDecision::Refuse(refusal);
        }
        QuicAdmissionDecision::Accept
    }

    fn observe_ip(&mut self, ip: IpAddr, now: Instant) -> u32 {
        if let Some(previous) = self.per_ip.remove(&ip) {
            assert!(
                self.ip_expiries
                    .remove(&(previous.expires_at, previous.expiry_id))
                    .is_some()
            );
            let mut window = previous.window;
            let attempts = window.observe(now);
            self.insert_ip_window(ip, window, now);
            return attempts;
        }
        self.purge_expired_ip_windows(now);
        if self.per_ip.len() >= QUIC_ADMISSION_IP_TRACKING_MAX {
            self.evict_oldest_ip_window();
        }
        let mut window = HandshakeWindow::new(now);
        let attempts = window.observe(now);
        self.insert_ip_window(ip, window, now);
        attempts
    }

    fn evict_oldest_ip_window(&mut self) {
        let Some(((_, expiry_id), ip)) = self.ip_expiries.pop_first() else {
            assert!(self.per_ip.is_empty());
            return;
        };
        let state = self
            .per_ip
            .remove(&ip)
            .expect("oldest QUIC admission IP window remains present");
        assert_eq!(state.expiry_id, expiry_id);
    }

    fn insert_ip_window(&mut self, ip: IpAddr, window: HandshakeWindow, now: Instant) {
        self.next_ip_expiry_id = self
            .next_ip_expiry_id
            .checked_add(1)
            .expect("QUIC admission IP expiry identifier exhausted");
        let expiry_id = self.next_ip_expiry_id;
        let expires_at = now + QUIC_ADMISSION_IP_STALE;
        assert!(
            self.ip_expiries
                .insert((expires_at, expiry_id), ip)
                .is_none()
        );
        assert!(
            self.per_ip
                .insert(
                    ip,
                    IpHandshakeWindow {
                        window,
                        expires_at,
                        expiry_id,
                    },
                )
                .is_none()
        );
    }

    fn purge_expired_ip_windows(&mut self, now: Instant) {
        let mut expiries_remaining = QUIC_ADMISSION_IP_EXPIRY_PURGE_MAX;
        while expiries_remaining > 0 {
            expiries_remaining -= 1;
            let Some((&(expires_at, expiry_id), _)) = self.ip_expiries.first_key_value() else {
                break;
            };
            if now < expires_at {
                break;
            }
            let (_, ip) = self
                .ip_expiries
                .pop_first()
                .expect("observed QUIC admission IP expiry remains present");
            let is_current = match self.per_ip.get(&ip) {
                Some(state) => state.expiry_id == expiry_id,
                None => false,
            };
            if is_current {
                self.per_ip.remove(&ip);
            }
        }
    }
}

fn refusal_for_incoming(address_validated: bool, may_retry: bool) -> QuicAdmissionRefusal {
    if address_validated {
        return QuicAdmissionRefusal::Ignore;
    }
    if may_retry {
        return QuicAdmissionRefusal::Retry;
    }
    QuicAdmissionRefusal::Ignore
}

fn refuse_incoming(
    incoming: quinn::Incoming,
    refusal: QuicAdmissionRefusal,
    metrics: &QuicAdmissionMetrics,
) {
    match refusal {
        QuicAdmissionRefusal::Retry => {
            if retry_incoming(incoming) {
                add_atomic_counter(&metrics.retry_responses, 1);
            }
        }
        QuicAdmissionRefusal::Ignore => incoming.ignore(),
    }
}

pub(crate) async fn run_accept_loop(
    endpoint: Endpoint,
    plane: Arc<ControlPlane>,
    mut shutdown: watch::Receiver<bool>,
) {
    let admission = ControlAdmission::new(QUIC_PENDING_CONNECTION_MAX);
    let mut rate_gate = QuicAdmissionGate::new(crate::clock::now());
    let mut tasks = TaskOwner::bounded(QUIC_PENDING_CONNECTION_MAX);
    loop {
        let incoming = tokio::select! {
            incoming = endpoint.accept() => incoming,
            changed = shutdown.changed() => {
                if changed.is_err() {
                    assert!(*shutdown.borrow());
                }
                None
            }
        };
        let Some(incoming) = incoming else {
            break;
        };
        let Some(pending) = prepare_incoming(&plane, &admission, &mut rate_gate, incoming) else {
            continue;
        };
        let task_plane = Arc::clone(&plane);
        let task = run_pending_connection(task_plane, pending);
        if tasks.try_spawn(task).is_err() {
            add_atomic_counter(&plane.admission_metrics().admission_refused, 1);
        }
    }
    tasks.shutdown().await;
}

struct PendingQuicConnection {
    connecting: quinn::Connecting,
    permit: OwnedSemaphorePermit,
}

fn prepare_incoming(
    plane: &ControlPlane,
    admission: &ControlAdmission,
    rate_gate: &mut QuicAdmissionGate,
    incoming: quinn::Incoming,
) -> Option<PendingQuicConnection> {
    let metrics = plane.admission_metrics();
    add_atomic_counter(&metrics.handshake_attempts, 1);
    let address_validated = incoming.remote_address_validated();
    let may_retry = incoming.may_retry();
    if may_retry
        && [plane.link_desk(), plane.stage_link_desk()]
            .into_iter()
            .flatten()
            .any(|desk| {
                desk.incoming(incoming.remote_address().ip(), address_validated)
                    == IncomingLink::Retry
            })
    {
        refuse_incoming(incoming, QuicAdmissionRefusal::Retry, metrics);
        return None;
    }
    let decision = rate_gate.decide(
        incoming.remote_address().ip(),
        address_validated,
        may_retry,
        crate::clock::now(),
    );
    if let QuicAdmissionDecision::Refuse(refusal) = decision {
        if refusal == QuicAdmissionRefusal::Ignore {
            add_atomic_counter(&metrics.admission_refused, 1);
        }
        refuse_incoming(incoming, refusal, metrics);
        return None;
    }
    let Some(permit) = admission.try_acquire() else {
        add_atomic_counter(&metrics.admission_refused, 1);
        let refusal = refusal_for_incoming(address_validated, may_retry);
        refuse_incoming(incoming, refusal, metrics);
        return None;
    };
    let link = [plane.link_desk(), plane.stage_link_desk()]
        .into_iter()
        .flatten()
        .any(|desk| desk.announced(incoming.remote_address().ip()));
    let accepted = if link {
        incoming.accept_with(plane.link_server_config())
    } else {
        incoming.accept()
    };
    match accepted {
        Ok(connecting) => Some(PendingQuicConnection { connecting, permit }),
        Err(err) => {
            add_atomic_counter(&metrics.handshake_failures, 1);
            tracing::debug!(?err, "quic connection refused before handshake");
            None
        }
    }
}

async fn run_pending_connection(plane: Arc<ControlPlane>, pending: PendingQuicConnection) {
    let PendingQuicConnection { connecting, permit } = pending;
    let permit_guard = permit;
    let metrics = plane.admission_metrics();
    let connection = match tokio::time::timeout(QUIC_HANDSHAKE_TIMEOUT, connecting).await {
        Ok(Ok(connection)) => connection,
        Ok(Err(err)) => {
            add_atomic_counter(&metrics.handshake_failures, 1);
            tracing::debug!(?err, "quic handshake failed");
            return;
        }
        Err(_) => {
            add_atomic_counter(&metrics.handshake_timeouts, 1);
            return;
        }
    };
    let close = connection.clone();
    let admitted =
        tokio::time::timeout(QUIC_AUTH_TIMEOUT, admit_connection(&plane, connection)).await;
    match admitted {
        Ok(MediaAdmissionOutcome::Admitted) => {
            add_atomic_counter(&metrics.admission_successes, 1);
        }
        Ok(MediaAdmissionOutcome::Rejected) => {
            add_atomic_counter(&metrics.auth_failures, 1);
        }
        Ok(MediaAdmissionOutcome::Overloaded) => {}
        Ok(MediaAdmissionOutcome::Unavailable) => {}
        Err(_) => {
            add_atomic_counter(&metrics.auth_timeouts, 1);
            close.close(
                MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE.into(),
                b"authentication timeout",
            );
        }
    };
    drop(permit_guard);
}

fn retry_incoming(incoming: quinn::Incoming) -> bool {
    match incoming.retry() {
        Ok(()) => true,
        Err(err) => {
            err.into_incoming().ignore();
            false
        }
    }
}
