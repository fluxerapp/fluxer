// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::io::{self, ErrorKind};
use std::net::{IpAddr, SocketAddr};
use std::path::PathBuf;
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, AtomicUsize, Ordering};
use std::time::Instant;

use quinn::Endpoint;
use socket2::{Domain, Protocol, SockAddr, Socket, Type};
use tokio::sync::Mutex;
use tokio::sync::mpsc::{Receiver, UnboundedReceiver};

use crate::early_media::EarlyMediaDesk;
use crate::migrate::link::LinkDesk;
use crate::sfu::caps::{SfuResourcePolicy, VoiceCaps};
use crate::sfu::egress_budget::EgressBudget;
use crate::sfu::events::{CONTROL_EVENT_DEPTH_MAX, WorkerEvents};
use crate::sfu::forward::channel_owners::LifecycleFenceError;
use crate::sfu::forward::{ConnectRoutes, ConnectToken, ConnectTokenDigest};
use crate::sfu::metrics::{QuicMetrics, add_atomic_counter};
use crate::sfu::session_table::ProvisionedSessionCapacity;
use crate::sfu::transport_quic::{PendingIncomingSession, ReliableKeyframeCapacity};
use crate::sfu::worker::{
    WorkerHandle, WorkerHandoffCommitError, WorkerHandoffReservationError, WorkerPlacement,
    WorkerSpec, spawn_worker_placed,
};
use crate::tls_readiness::TlsReadiness;
use fluxer_voice_protocol::media_contract::KEYFRAME_STREAM_LEN_MAX;
use fluxer_voice_protocol::quic::protocol::{
    MEDIA_OVERLOAD_CLOSE_CODE, MEDIA_OVERLOAD_REASON, MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE,
    MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE,
};

use super::admission::QuicAdmissionMetrics;
use super::established_session_capacity::EstablishedSessionCapacity;
use super::lifecycle::{
    ControlChannelLifecycleObservation, ControlLifecycleFences, ControlSessionRetirementKey,
};
use super::proto::{AssignedStream, Outbound, QuicTlsAuthentication, Request};
use super::request_routing::{lifecycle_fence_error, request_channel_id, route};
use super::tls::{
    LinkServerConfig, QuicTlsLifecycle, ResolvedQuicTls, read_leaf_certificate_hashes,
    resolve_quic_tls,
};

const QUIC_SOCKET_BUFFER_BYTES_REQUESTED: usize = 8 * 1024 * 1024;

pub struct SfuConfig {
    pub quic_bind_ip: IpAddr,
    pub quic_bind_port: u16,
    pub quic_public_port: u16,
    pub quic_tls_authentication: QuicTlsServerAuthentication,
    pub voice_caps: VoiceCaps,
    pub egress: Arc<EgressBudget>,
    pub qos: Arc<crate::sfu::qos_bridge::SfuQos>,
    pub qlog: WorkerQlogConfig,
    pub shards: u16,
    pub keyframe_buffer_bytes: usize,
    pub resources: SfuResourcePolicy,
}

pub struct WorkerQlogConfig {
    pub path: Option<PathBuf>,
    pub max_bytes: usize,
}

pub enum QuicTlsServerAuthentication {
    CertificateHash {
        host: String,
    },
    WebPki {
        server_name: String,
        certificate_file: PathBuf,
        private_key_file: PathBuf,
    },
}

pub enum WorkerResponse {
    Outbound(Outbound),
    ChannelProvisioned(Outbound),
    ChannelRejected(Outbound),
    CommandRejected(Outbound),
    CommandOutcomeUnknown(Outbound),
    SessionRejected {
        outbound: Outbound,
        channel_materialized: bool,
    },
    SessionAllocated {
        ssrc: u32,
        connect_token: ConnectToken,
        streams: Vec<AssignedStream>,
    },
}

impl From<Outbound> for WorkerResponse {
    fn from(outbound: Outbound) -> Self {
        Self::Outbound(outbound)
    }
}

pub(crate) enum QuicTlsAuthenticationState {
    CertificateHash(Arc<std::sync::RwLock<Vec<[u8; 32]>>>),
    WebPki(Arc<std::sync::RwLock<Vec<[u8; 32]>>>),
}

impl QuicTlsAuthenticationState {
    pub(crate) fn advertised(&self) -> QuicTlsAuthentication {
        match self {
            Self::CertificateHash(hashes) => QuicTlsAuthentication::CertificateHash {
                leaf_certificate_sha256s: read_leaf_certificate_hashes(hashes)
                    .into_iter()
                    .map(|hash| hash.to_vec())
                    .collect(),
            },
            Self::WebPki(_) => QuicTlsAuthentication::WebPki,
        }
    }

    pub(crate) fn link_certificate_hashes(&self) -> Vec<[u8; 32]> {
        match self {
            Self::CertificateHash(hashes) | Self::WebPki(hashes) => {
                read_leaf_certificate_hashes(hashes)
            }
        }
    }
}

pub struct ControlPlane {
    workers: Vec<WorkerHandle>,
    endpoint: Endpoint,
    connect_routes: ConnectRoutes,
    quic_port: u16,
    quic_tls_authentication: QuicTlsAuthenticationState,
    link_server_config: Arc<LinkServerConfig>,
    served_not_after: Arc<AtomicU64>,
    rotation_failures: Arc<AtomicU64>,
    assignment: Mutex<WorkerAssignments>,
    lifecycle_fences: std::sync::Mutex<ControlLifecycleFences>,
    lifecycle_started_at: Instant,
    round_robin: AtomicUsize,
    request_sequence: AtomicU64,
    events: WorkerEvents,
    socket_buffers: SocketBufferSizes,
    admission_metrics: QuicAdmissionMetrics,
    established_session_capacity: EstablishedSessionCapacity,
    certificate_lifecycle: std::sync::Mutex<Option<QuicTlsLifecycle>>,
    early_media: std::sync::OnceLock<Arc<EarlyMediaDesk>>,
    link_desk: std::sync::OnceLock<Arc<LinkDesk>>,
    provisioned_channels_max: usize,
    stage_link_desk: std::sync::OnceLock<Arc<LinkDesk>>,
    egress: Arc<EgressBudget>,
}

impl Drop for ControlPlane {
    fn drop(&mut self) {
        for worker in &self.workers {
            worker.request_shutdown();
        }
    }
}

struct WorkerAssignments {
    by_channel: HashMap<u64, WorkerAssignment>,
    channels_per_worker: Box<[usize]>,
    next_incarnation: u64,
}

struct WorkerAssignment {
    worker_index: usize,
    incarnation: u64,
    provisioning_in_flight: usize,
    materialized_sequence: Option<u64>,
    outcome_unknown_sequence: Option<u64>,
    retired_through_sequence: u64,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
struct ChannelAssignmentMetrics {
    total: u64,
    provisioning: u64,
    materialized: u64,
    outcome_unknown: u64,
}

pub(super) struct AssignedChannelWorker {
    pub(super) worker: WorkerHandle,
    pub(super) incarnation: u64,
    pub(super) provisioning: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ChannelAssignmentError {
    CapacityExhausted,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ChannelProvisioningOutcome {
    Materialized,
    Rejected,
    Unknown,
}

struct ControlPlaneInit {
    workers: Vec<WorkerHandle>,
    endpoint: Endpoint,
    connect_routes: ConnectRoutes,
    quic_port: u16,
    quic_tls_authentication: QuicTlsAuthenticationState,
    link_server_config: Arc<LinkServerConfig>,
    served_not_after: Arc<AtomicU64>,
    rotation_failures: Arc<AtomicU64>,
    events: WorkerEvents,
    socket_buffers: SocketBufferSizes,
    certificate_lifecycle: QuicTlsLifecycle,
    resources: SfuResourcePolicy,
    egress: Arc<EgressBudget>,
}

struct WorkerSpawnSettings<'a> {
    placement: WorkerPlacement,
    worker_count: u16,
    quic_port: u16,
    config: &'a SfuConfig,
    connect_routes: &'a ConnectRoutes,
    events: &'a WorkerEvents,
}

pub(crate) struct BuiltControlPlane {
    pub(crate) plane: Arc<ControlPlane>,
    pub(crate) advisory_events: Receiver<Outbound>,
    pub(crate) lifecycle_events: UnboundedReceiver<Outbound>,
}

struct MediaEndpoint {
    endpoint: Endpoint,
    socket_buffers: SocketBufferSizes,
}

impl WorkerAssignments {
    fn new(worker_count: usize) -> Self {
        assert!(worker_count > 0);
        assert!(worker_count <= usize::from(u16::MAX));
        Self {
            by_channel: HashMap::new(),
            channels_per_worker: vec![0; worker_count].into_boxed_slice(),
            next_incarnation: 0,
        }
    }

    fn worker(&self, channel_id: u64) -> Option<&WorkerAssignment> {
        self.by_channel.get(&channel_id)
    }

    fn insert_provisioning(&mut self, channel_id: u64, worker_index: usize) -> u64 {
        assert!(worker_index < self.channels_per_worker.len());
        self.next_incarnation = self
            .next_incarnation
            .checked_add(1)
            .expect("channel assignment incarnation exhausted");
        let incarnation = self.next_incarnation;
        assert!(
            self.by_channel
                .insert(
                    channel_id,
                    WorkerAssignment {
                        worker_index,
                        incarnation,
                        provisioning_in_flight: 1,
                        materialized_sequence: None,
                        outcome_unknown_sequence: None,
                        retired_through_sequence: 0,
                    },
                )
                .is_none()
        );
        self.channels_per_worker[worker_index] = self.channels_per_worker[worker_index]
            .checked_add(1)
            .expect("assigned channel count exhausted");
        incarnation
    }

    fn remove(&mut self, channel_id: u64) -> Option<WorkerAssignment> {
        let assignment = self.by_channel.remove(&channel_id)?;
        let worker_index = assignment.worker_index;
        assert!(worker_index < self.channels_per_worker.len());
        self.channels_per_worker[worker_index] = self.channels_per_worker[worker_index]
            .checked_sub(1)
            .expect("assigned channel count remains positive");
        Some(assignment)
    }

    fn metrics(&self) -> ChannelAssignmentMetrics {
        let mut metrics = ChannelAssignmentMetrics {
            total: u64::try_from(self.by_channel.len()).expect("channel assignment count fits u64"),
            ..ChannelAssignmentMetrics::default()
        };
        for assignment in self.by_channel.values() {
            metrics.provisioning += u64::from(assignment.provisioning_in_flight > 0);
            metrics.materialized += u64::from(assignment.materialized_sequence.is_some());
            metrics.outcome_unknown += u64::from(assignment.outcome_unknown_sequence.is_some());
        }
        assert!(metrics.provisioning <= metrics.total);
        assert!(metrics.materialized <= metrics.total);
        assert!(metrics.outcome_unknown <= metrics.total);
        metrics
    }

    fn finish_provisioning(
        &mut self,
        channel_id: u64,
        incarnation: u64,
        sequence: u64,
        outcome: ChannelProvisioningOutcome,
    ) {
        let remove = match self.by_channel.get_mut(&channel_id) {
            Some(current) if current.incarnation == incarnation => {
                current.provisioning_in_flight = current
                    .provisioning_in_flight
                    .checked_sub(1)
                    .expect("channel provisioning remains in flight");
                settle_channel_provisioning(current, sequence, outcome)
            }
            _ => return,
        };
        if remove {
            self.remove(channel_id);
        }
    }

    fn retire(&mut self, channel_id: u64, incarnation: u64, sequence: u64) -> bool {
        let remove = match self.by_channel.get_mut(&channel_id) {
            Some(current) if current.incarnation == incarnation => {
                current.retired_through_sequence = current.retired_through_sequence.max(sequence);
                if current
                    .materialized_sequence
                    .is_some_and(|materialized| materialized <= sequence)
                {
                    current.materialized_sequence = None;
                }
                if current
                    .outcome_unknown_sequence
                    .is_some_and(|unknown| unknown <= sequence)
                {
                    current.outcome_unknown_sequence = None;
                }
                current.provisioning_in_flight == 0
            }
            _ => return false,
        };
        if remove {
            self.remove(channel_id);
        }
        true
    }
}

fn settle_channel_provisioning(
    assignment: &mut WorkerAssignment,
    sequence: u64,
    outcome: ChannelProvisioningOutcome,
) -> bool {
    if sequence > assignment.retired_through_sequence {
        match outcome {
            ChannelProvisioningOutcome::Materialized => {
                assignment.materialized_sequence = Some(match assignment.materialized_sequence {
                    Some(materialized) => materialized.max(sequence),
                    None => sequence,
                });
                if assignment
                    .outcome_unknown_sequence
                    .is_some_and(|unknown| unknown <= sequence)
                {
                    assignment.outcome_unknown_sequence = None;
                }
            }
            ChannelProvisioningOutcome::Rejected => {}
            ChannelProvisioningOutcome::Unknown => {
                assignment.outcome_unknown_sequence =
                    Some(match assignment.outcome_unknown_sequence {
                        Some(unknown) => unknown.max(sequence),
                        None => sequence,
                    });
            }
        }
    }
    if assignment.provisioning_in_flight != 0 {
        return false;
    }
    if assignment.materialized_sequence.is_some() {
        return false;
    }
    assignment.outcome_unknown_sequence.is_none()
}

#[derive(Debug, Clone, Copy)]
pub(super) struct SocketBufferSizes {
    pub(super) receive_bytes: usize,
    pub(super) send_bytes: usize,
}

#[derive(Debug, Clone, Copy)]
pub(super) struct ControlRequestSequences {
    activation: u64,
    request: u64,
}

pub(super) struct ControlMetrics {
    pub(super) node: crate::sfu::metrics::NodeMetrics,
    pub(super) workers: Vec<crate::sfu::metrics::WorkerMetrics>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum IncomingRouteOutcome {
    Routed,
    UnknownToken,
    Overloaded,
    WorkerUnavailable,
}

impl ControlPlane {
    fn new(init: ControlPlaneInit) -> Arc<Self> {
        let worker_count = init.workers.len();
        assert!(worker_count > 0);
        assert!(worker_count <= usize::from(u16::MAX));
        assert!(init.resources.provisioned_channels_process_max > 0);
        Arc::new(Self {
            workers: init.workers,
            endpoint: init.endpoint,
            connect_routes: init.connect_routes,
            quic_port: init.quic_port,
            quic_tls_authentication: init.quic_tls_authentication,
            link_server_config: init.link_server_config,
            served_not_after: init.served_not_after,
            rotation_failures: init.rotation_failures,
            assignment: Mutex::new(WorkerAssignments::new(worker_count)),
            lifecycle_fences: std::sync::Mutex::new(ControlLifecycleFences::new(
                init.resources.lifecycle_channel_fences_process_max,
                init.resources.lifecycle_session_fences_process_max,
            )),
            lifecycle_started_at: crate::clock::now(),
            round_robin: AtomicUsize::new(0),
            request_sequence: AtomicU64::new(1),
            events: init.events,
            socket_buffers: init.socket_buffers,
            admission_metrics: QuicAdmissionMetrics::default(),
            established_session_capacity: EstablishedSessionCapacity::new(
                init.resources.established_session_tasks_process_max,
            ),
            certificate_lifecycle: std::sync::Mutex::new(Some(init.certificate_lifecycle)),
            early_media: std::sync::OnceLock::new(),
            link_desk: std::sync::OnceLock::new(),
            provisioned_channels_max: init.resources.provisioned_channels_process_max,
            stage_link_desk: std::sync::OnceLock::new(),
            egress: init.egress,
        })
    }

    pub fn quic_port(&self) -> u16 {
        self.quic_port
    }

    pub(crate) fn attach_early_media(&self, desk: Arc<EarlyMediaDesk>) {
        assert!(
            self.early_media.set(desk).is_ok(),
            "the early media desk is attached once"
        );
    }

    pub(super) fn early_media(&self) -> Option<&Arc<EarlyMediaDesk>> {
        self.early_media.get()
    }

    pub fn attach_link_desk(&self, desk: Arc<LinkDesk>) {
        desk.media().attach_egress(Arc::clone(&self.egress));
        assert!(
            self.link_desk.set(desk).is_ok(),
            "the link desk is attached once"
        );
    }

    pub(super) fn link_desk(&self) -> Option<&Arc<LinkDesk>> {
        self.link_desk.get()
    }

    pub(super) fn link_server_config(&self) -> Arc<quinn::ServerConfig> {
        self.link_server_config.current()
    }

    pub fn attach_stage_link_desk(&self, desk: Arc<LinkDesk>) {
        desk.media().attach_egress(Arc::clone(&self.egress));
        assert!(
            self.stage_link_desk.set(desk).is_ok(),
            "the stage link desk is attached once"
        );
    }

    pub(super) fn stage_link_desk(&self) -> Option<&Arc<LinkDesk>> {
        self.stage_link_desk.get()
    }

    pub fn channel_graph(
        &self,
        channel_id: u64,
    ) -> Option<crate::sfu::forward::SharedChannelGraph> {
        let channel = channel_id.to_string();
        self.workers
            .iter()
            .find_map(|worker| worker.graph_for_channel(&channel))
    }

    pub(crate) fn advertised_quic_tls_authentication(&self) -> QuicTlsAuthentication {
        self.quic_tls_authentication.advertised()
    }

    pub(crate) fn link_certificate_hashes(&self) -> Vec<[u8; 32]> {
        self.quic_tls_authentication.link_certificate_hashes()
    }

    pub(crate) fn tls_readiness(&self) -> TlsReadiness {
        TlsReadiness::new(
            matches!(
                self.quic_tls_authentication,
                QuicTlsAuthenticationState::CertificateHash(_)
            ),
            Arc::clone(&self.served_not_after),
            Arc::clone(&self.rotation_failures),
        )
    }

    pub fn endpoint(&self) -> &Endpoint {
        &self.endpoint
    }

    pub(super) fn admission_metrics(&self) -> &QuicAdmissionMetrics {
        &self.admission_metrics
    }

    pub(crate) fn take_certificate_lifecycle(&self) -> Option<QuicTlsLifecycle> {
        self.certificate_lifecycle
            .lock()
            .expect("certificate lifecycle lock is not poisoned")
            .take()
    }

    pub(crate) fn self_signed_certificate_hashes(
        &self,
    ) -> Option<Arc<std::sync::RwLock<Vec<[u8; 32]>>>> {
        match &self.quic_tls_authentication {
            QuicTlsAuthenticationState::CertificateHash(hashes) => Some(Arc::clone(hashes)),
            QuicTlsAuthenticationState::WebPki(_) => None,
        }
    }

    pub async fn handle_request(&self, request: Request) -> Outbound {
        self.handle_request_with_sequences(self.next_request_sequences(), request)
            .await
    }

    pub(super) async fn handle_request_with_sequences(
        &self,
        sequences: ControlRequestSequences,
        request: Request,
    ) -> Outbound {
        let activation = {
            let now = self.lifecycle_started_at.elapsed();
            let mut fences = self.lock_lifecycle_fences();
            fences.purge(now);
            fences.session_add_activation_request(&request)
        };
        match activation {
            Err(error) => return lifecycle_fence_error(error),
            Ok(Some(create_channel)) => {
                match route(self, sequences.activation, create_channel).await {
                    Outbound::Ok => {}
                    error => return error,
                }
            }
            Ok(None) => {}
        }
        route(self, sequences.request, request).await
    }

    pub(super) fn next_request_sequences(&self) -> ControlRequestSequences {
        let activation = self
            .request_sequence
            .try_update(Ordering::Relaxed, Ordering::Relaxed, |current| {
                current.checked_add(2)
            })
            .expect("voice control request sequence exhausted");
        let request = activation
            .checked_add(1)
            .expect("voice control request sequence exhausted");
        ControlRequestSequences {
            activation,
            request,
        }
    }

    pub(super) fn observe_request_lifecycle(
        &self,
        sequence: u64,
        request: &Request,
    ) -> Result<(), LifecycleFenceError> {
        assert!(sequence > 0);
        let now = self.lifecycle_started_at.elapsed();
        let mut fences = self.lock_lifecycle_fences();
        fences.purge(now);
        match request {
            Request::CreateChannel { channel_id } => {
                fences.observe_channel(ControlChannelLifecycleObservation {
                    channel_id: *channel_id,
                    sequence,
                    retired: false,
                    now,
                })
            }
            Request::DestroyChannel { channel_id } => {
                fences.observe_channel(ControlChannelLifecycleObservation {
                    channel_id: *channel_id,
                    sequence,
                    retired: true,
                    now,
                })
            }
            Request::AddSession {
                channel_id,
                user_id,
                session_id,
                generation,
                ..
            } => fences.session_add_permitted(
                sequence,
                &ControlSessionRetirementKey::new(*channel_id, *user_id, session_id.clone()),
                *generation,
                now,
            ),
            Request::RemoveSession {
                channel_id,
                user_id,
                session_id,
                generation,
            } => fences.observe_session_retirement(
                ControlSessionRetirementKey::new(*channel_id, *user_id, session_id.clone()),
                *generation,
                now,
            ),
            Request::Stats => Ok(()),
            _ => {
                let channel_id = request_channel_id(request)
                    .expect("scoped voice control request has a channel id");
                fences.channel_command_permitted(channel_id, sequence)
            }
        }
    }

    pub(super) fn commit_session_add(
        &self,
        key: &ControlSessionRetirementKey,
        generation: u64,
        sequence: u64,
    ) -> bool {
        self.lock_lifecycle_fences()
            .commit_session_add(key, generation, sequence)
    }

    pub(super) fn commit_channel_active(&self, channel_id: u64, sequence: u64) -> bool {
        self.lock_lifecycle_fences()
            .commit_channel_active(channel_id, sequence)
    }

    pub(super) fn commit_channel_destroy(&self, channel_id: u64, sequence: u64) -> bool {
        self.lock_lifecycle_fences()
            .commit_channel_destroy(channel_id, sequence)
    }

    pub(super) fn rollback_session_add(&self, key: &ControlSessionRetirementKey, sequence: u64) {
        self.lock_lifecycle_fences()
            .rollback_session_add(key, sequence);
    }

    pub(super) fn rollback_channel_activation(&self, channel_id: u64, sequence: u64) {
        self.lock_lifecycle_fences()
            .rollback_channel_activation(channel_id, sequence);
    }

    fn lock_lifecycle_fences(&self) -> std::sync::MutexGuard<'_, ControlLifecycleFences> {
        self.lifecycle_fences
            .lock()
            .expect("control lifecycle fence lock poisoned")
    }

    pub(super) async fn worker_for_channel(
        &self,
        channel_id: u64,
        sequence: u64,
    ) -> Result<AssignedChannelWorker, ChannelAssignmentError> {
        assert!(!self.workers.is_empty());
        assert!(sequence > 0);
        let mut assignment = self.assignment.lock().await;
        let (index, incarnation) = match assignment.by_channel.get_mut(&channel_id) {
            Some(existing) => {
                existing.provisioning_in_flight = existing
                    .provisioning_in_flight
                    .checked_add(1)
                    .expect("channel provisioning count exhausted");
                (existing.worker_index, existing.incarnation)
            }
            None => {
                if assignment.by_channel.len() >= self.provisioned_channels_max {
                    return Err(ChannelAssignmentError::CapacityExhausted);
                }
                let index = self.least_loaded_index(&assignment);
                let incarnation = assignment.insert_provisioning(channel_id, index);
                (index, incarnation)
            }
        };
        assert!(index < self.workers.len());
        Ok(AssignedChannelWorker {
            worker: self.workers[index].clone(),
            incarnation,
            provisioning: true,
        })
    }

    pub(super) async fn assigned_worker_for_channel(
        &self,
        channel_id: u64,
    ) -> Option<AssignedChannelWorker> {
        let assignment = self.assignment.lock().await;
        let current = assignment.worker(channel_id)?;
        let index = current.worker_index;
        assert!(index < self.workers.len());
        Some(AssignedChannelWorker {
            worker: self.workers[index].clone(),
            incarnation: current.incarnation,
            provisioning: false,
        })
    }

    fn least_loaded_index(&self, assignment: &WorkerAssignments) -> usize {
        let worker_count = self.workers.len();
        assert!(worker_count > 0);
        assert_eq!(assignment.channels_per_worker.len(), worker_count);
        let rotate = self
            .round_robin
            .try_update(Ordering::Relaxed, Ordering::Relaxed, |index| {
                let next = index
                    .checked_add(1)
                    .expect("round-robin worker index fits usize");
                Some(if next == worker_count { 0 } else { next })
            })
            .expect("round-robin worker index update is infallible");
        let loads: Vec<WorkerLoad> = self
            .workers
            .iter()
            .zip(assignment.channels_per_worker.iter())
            .map(|(worker, channels)| WorkerLoad {
                sessions: worker.provisioned_sessions(),
                channels: *channels,
            })
            .collect();
        least_loaded(&loads, rotate)
    }

    pub(super) async fn finish_channel_provisioning(
        &self,
        channel_id: u64,
        incarnation: u64,
        sequence: u64,
        outcome: ChannelProvisioningOutcome,
    ) {
        let mut assignments = self.assignment.lock().await;
        assignments.finish_provisioning(channel_id, incarnation, sequence, outcome);
    }

    pub(super) async fn retire_channel_assignment(
        &self,
        channel_id: u64,
        incarnation: u64,
        sequence: u64,
    ) -> bool {
        let mut assignments = self.assignment.lock().await;
        assignments.retire(channel_id, incarnation, sequence)
    }

    pub(crate) fn quic_metrics(&self) -> Vec<Arc<QuicMetrics>> {
        self.workers
            .iter()
            .map(WorkerHandle::quic_metrics)
            .collect()
    }

    pub(super) async fn metrics(&self) -> ControlMetrics {
        let mut workers = Vec::with_capacity(self.workers.len());
        for worker in &self.workers {
            workers.push(worker.metrics().await);
        }
        assert_eq!(workers.len(), self.workers.len());
        let assignment_metrics = self.assignment.lock().await.metrics();
        let mut node = self.admission_metrics.snapshot(
            self.socket_buffers,
            self.established_session_capacity.snapshot(),
        );
        node.channel_assignments = assignment_metrics.total;
        node.channel_assignments_provisioning = assignment_metrics.provisioning;
        node.channel_assignments_materialized = assignment_metrics.materialized;
        node.channel_assignments_outcome_unknown = assignment_metrics.outcome_unknown;
        ControlMetrics { node, workers }
    }

    pub(super) async fn route_incoming(
        &self,
        mut incoming: PendingIncomingSession,
    ) -> IncomingRouteOutcome {
        let Some(connect_token) = ConnectTokenDigest::from_bytes(&incoming.connect_token) else {
            incoming.clear_connect_token();
            incoming.connection.close(
                MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE,
                b"unknown connect token",
            );
            return IncomingRouteOutcome::UnknownToken;
        };
        let Some(worker_index) = self.connect_route_worker(connect_token) else {
            incoming.clear_connect_token();
            incoming.connection.close(
                MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE,
                b"unknown connect token",
            );
            return IncomingRouteOutcome::UnknownToken;
        };
        incoming.connection.admit_established_flow_control();
        let worker = self
            .workers
            .get(usize::from(worker_index))
            .expect("connect route worker index remains valid");
        let Some(capacity_permit) = self.established_session_capacity.try_acquire() else {
            add_atomic_counter(&self.admission_metrics.admission_refused, 1);
            incoming.clear_connect_token();
            incoming
                .connection
                .close(MEDIA_OVERLOAD_CLOSE_CODE, MEDIA_OVERLOAD_REASON);
            return IncomingRouteOutcome::Overloaded;
        };
        let handoff = match worker.reserve_hand_off() {
            Ok(handoff) => handoff,
            Err(WorkerHandoffReservationError::Overloaded) => {
                add_atomic_counter(&self.admission_metrics.admission_refused, 1);
                add_atomic_counter(&self.admission_metrics.worker_handoff_overloads, 1);
                incoming.clear_connect_token();
                incoming
                    .connection
                    .close(MEDIA_OVERLOAD_CLOSE_CODE, MEDIA_OVERLOAD_REASON);
                return IncomingRouteOutcome::Overloaded;
            }
            Err(WorkerHandoffReservationError::Unavailable) => {
                add_atomic_counter(&self.admission_metrics.admission_refused, 1);
                add_atomic_counter(&self.admission_metrics.worker_handoff_failures, 1);
                incoming.clear_connect_token();
                incoming.connection.close(
                    MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE,
                    b"voice worker unavailable",
                );
                return IncomingRouteOutcome::WorkerUnavailable;
            }
        };
        let Some(connect_claim) = worker.claim_connect_token(connect_token).await else {
            incoming.clear_connect_token();
            incoming.connection.close(
                MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE,
                b"unknown connect token",
            );
            return IncomingRouteOutcome::UnknownToken;
        };
        let media_connected = connect_claim.media_connected();
        let incoming = incoming.admit(capacity_permit, connect_claim);
        settle_hand_off(
            &self.events,
            &self.admission_metrics,
            handoff.send(incoming),
            media_connected,
        )
    }

    fn connect_route_worker(&self, token: ConnectTokenDigest) -> Option<u16> {
        self.connect_routes
            .lock()
            .expect("connect route lock poisoned")
            .get(&token)
            .copied()
    }
}

pub(super) fn settle_hand_off(
    events: &WorkerEvents,
    metrics: &QuicAdmissionMetrics,
    handoff: Result<(), WorkerHandoffCommitError>,
    media_connected: Option<Outbound>,
) -> IncomingRouteOutcome {
    match handoff {
        Ok(()) => {
            if let Some(event) = media_connected {
                events.emit_lifecycle(event);
            }
            IncomingRouteOutcome::Routed
        }
        Err(WorkerHandoffCommitError::Unavailable) => {
            add_atomic_counter(&metrics.admission_refused, 1);
            add_atomic_counter(&metrics.worker_handoff_failures, 1);
            IncomingRouteOutcome::WorkerUnavailable
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
struct WorkerLoad {
    sessions: usize,
    channels: usize,
}

fn least_loaded(loads: &[WorkerLoad], rotate: usize) -> usize {
    let worker_count = loads.len();
    assert!(worker_count > 0);
    assert!(rotate < worker_count);
    let fewest = loads
        .iter()
        .copied()
        .min()
        .expect("worker_count is asserted nonzero");
    (0..worker_count)
        .map(|offset| {
            rotate
                .checked_add(offset)
                .expect("bounded round-robin worker index fits usize")
                % worker_count
        })
        .find(|index| loads[*index] == fewest)
        .expect("a least-loaded worker index always exists")
}

pub(crate) enum MediaSocket {
    Bind,
}

pub(crate) fn build_control_plane(config: &SfuConfig) -> io::Result<BuiltControlPlane> {
    build_control_plane_on(config, MediaSocket::Bind)
}

pub(crate) fn build_control_plane_on(
    config: &SfuConfig,
    socket: MediaSocket,
) -> io::Result<BuiltControlPlane> {
    let worker_count = config.shards;
    let workers_max = config
        .resources
        .publisher_sink_maintenance_tasks_process_max
        .min(usize::from(u16::MAX));
    if worker_count == 0 || usize::from(worker_count) > workers_max {
        return Err(io::Error::new(
            ErrorKind::InvalidInput,
            format!("worker_count must be in 1..={workers_max}, got {worker_count}"),
        ));
    }
    if config.keyframe_buffer_bytes < KEYFRAME_STREAM_LEN_MAX
        || config.keyframe_buffer_bytes > u32::MAX as usize
    {
        return Err(io::Error::new(
            ErrorKind::InvalidInput,
            format!(
                "keyframe_buffer_bytes must be in {KEYFRAME_STREAM_LEN_MAX}..={}, got {}",
                u32::MAX,
                config.keyframe_buffer_bytes
            ),
        ));
    }
    let ResolvedQuicTls {
        server_config,
        link_server_config,
        authentication,
        served_not_after,
        rotation_failures,
        lifecycle,
    } = resolve_quic_tls(&config.quic_tls_authentication, &config.qlog)?;
    let bind_addr = SocketAddr::new(config.quic_bind_ip, config.quic_bind_port);
    let (
        placement,
        MediaEndpoint {
            endpoint,
            socket_buffers,
        },
    ) = match socket {
        MediaSocket::Bind => (
            WorkerPlacement::Thread,
            build_media_endpoint(bind_addr, server_config)?,
        ),
    };
    let quic_bind_port = endpoint.local_addr()?.port();
    assert!(config.quic_bind_port == 0 || quic_bind_port == config.quic_bind_port);

    let connect_routes: ConnectRoutes = Arc::new(std::sync::Mutex::new(HashMap::new()));
    let (advisory_tx, advisory_events) =
        tokio::sync::mpsc::channel::<Outbound>(CONTROL_EVENT_DEPTH_MAX);
    let (lifecycle_tx, lifecycle_events) = tokio::sync::mpsc::unbounded_channel::<Outbound>();
    let events = WorkerEvents::default();
    events.set_sender(advisory_tx);
    events.set_lifecycle_sender(lifecycle_tx);
    let workers = spawn_workers(WorkerSpawnSettings {
        placement,
        worker_count,
        quic_port: quic_bind_port,
        config,
        connect_routes: &connect_routes,
        events: &events,
    })?;
    tracing::info!(
        worker_count,
        quic_bind_port,
        quic_public_port = config.quic_public_port,
        "voice sfu listening on one endpoint; connect tokens route to shards"
    );

    let plane = ControlPlane::new(ControlPlaneInit {
        workers,
        endpoint,
        connect_routes,
        quic_port: config.quic_public_port,
        quic_tls_authentication: authentication,
        link_server_config,
        served_not_after,
        rotation_failures,
        events,
        socket_buffers,
        certificate_lifecycle: lifecycle,
        resources: config.resources,
        egress: Arc::clone(&config.egress),
    });
    Ok(BuiltControlPlane {
        plane,
        advisory_events,
        lifecycle_events,
    })
}

fn spawn_workers(settings: WorkerSpawnSettings<'_>) -> io::Result<Vec<WorkerHandle>> {
    let mut workers = Vec::with_capacity(usize::from(settings.worker_count));
    let resources = settings.config.resources;
    let provisioned_session_capacity =
        ProvisionedSessionCapacity::new(resources.provisioned_sessions_process_max);
    let reliable_keyframe_capacity = Arc::new(ReliableKeyframeCapacity::new(
        resources,
        settings.config.keyframe_buffer_bytes,
        settings.config.keyframe_buffer_bytes,
    ));
    for worker_index in 0..settings.worker_count {
        let spec = WorkerSpec {
            worker_index,
            quic_port: settings.quic_port,
            events: settings.events.clone(),
            voice_caps: settings.config.voice_caps,
            egress: Arc::clone(&settings.config.egress),
            qos: Arc::clone(&settings.config.qos),
            connect_routes: Arc::clone(settings.connect_routes),
            publisher_sink_maintenance_task_capacity:
                crate::sfu::worker::publisher_sink_maintenance_task_capacity(
                    resources.publisher_sink_maintenance_tasks_process_max,
                    settings.worker_count,
                    worker_index,
                ),
            established_session_task_capacity: resources.established_session_tasks_process_max,
            provisioned_session_capacity: provisioned_session_capacity.for_worker(),
            reliable_keyframe_capacity: Arc::clone(&reliable_keyframe_capacity),
            resources,
        };
        workers.push(spawn_worker_placed(spec, settings.placement)?);
    }
    assert_eq!(workers.len(), usize::from(settings.worker_count));
    Ok(workers)
}

fn build_media_endpoint(
    bind_addr: SocketAddr,
    server_config: quinn::ServerConfig,
) -> io::Result<MediaEndpoint> {
    let domain = if bind_addr.is_ipv4() {
        Domain::IPV4
    } else {
        Domain::IPV6
    };
    let socket = Socket::new(domain, Type::DGRAM, Some(Protocol::UDP))?;
    if bind_addr.is_ipv6() {
        socket.set_only_v6(false)?;
    }
    socket.set_reuse_address(true)?;
    socket.set_recv_buffer_size(QUIC_SOCKET_BUFFER_BYTES_REQUESTED)?;
    socket.set_send_buffer_size(QUIC_SOCKET_BUFFER_BYTES_REQUESTED)?;
    let socket_buffers = SocketBufferSizes {
        receive_bytes: socket.recv_buffer_size()?,
        send_bytes: socket.send_buffer_size()?,
    };
    trace_socket_buffer_sizes(socket_buffers);
    socket.set_nonblocking(true)?;
    socket.bind(&SockAddr::from(bind_addr))?;
    let std_socket = std::net::UdpSocket::from(socket);
    let runtime = quinn::default_runtime()
        .ok_or_else(|| io::Error::other("quinn tokio runtime unavailable"))?;
    let endpoint = Endpoint::new(
        quinn::EndpointConfig::default(),
        Some(server_config),
        std_socket,
        runtime,
    )?;
    Ok(MediaEndpoint {
        endpoint,
        socket_buffers,
    })
}

fn trace_socket_buffer_sizes(actual: SocketBufferSizes) {
    let receive_clamped = actual.receive_bytes < QUIC_SOCKET_BUFFER_BYTES_REQUESTED;
    let send_clamped = actual.send_bytes < QUIC_SOCKET_BUFFER_BYTES_REQUESTED;
    if receive_clamped {
        trace_clamped_socket_buffer_sizes(actual);
        return;
    }
    if send_clamped {
        trace_clamped_socket_buffer_sizes(actual);
        return;
    }
    tracing::info!(
        requested_bytes = QUIC_SOCKET_BUFFER_BYTES_REQUESTED,
        receive_bytes = actual.receive_bytes,
        send_bytes = actual.send_bytes,
        "configured QUIC socket buffers"
    );
}

fn trace_clamped_socket_buffer_sizes(actual: SocketBufferSizes) {
    tracing::warn!(
        requested_bytes = QUIC_SOCKET_BUFFER_BYTES_REQUESTED,
        receive_bytes = actual.receive_bytes,
        send_bytes = actual.send_bytes,
        "QUIC socket buffers were kernel-clamped; raise net.core.rmem_max and net.core.wmem_max"
    );
}

impl crate::migrate::link_media::ChannelGraphs for ControlPlane {
    fn channel_graph(&self, channel_id: u64) -> Option<crate::sfu::forward::SharedChannelGraph> {
        ControlPlane::channel_graph(self, channel_id)
    }
}

impl crate::migrate::link::LocalPins for ControlPlane {
    fn link_pins(&self) -> Vec<[u8; 32]> {
        self.link_certificate_hashes()
    }
}
