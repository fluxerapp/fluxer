// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap, HashSet, VecDeque};
use std::sync::Arc;
use std::time::{Duration, Instant};

use tokio::sync::Mutex;

use crate::sfu::caps::VoiceCaps;
use crate::sfu::control::proto::Outbound;
use crate::sfu::egress_budget::EgressBudget;
use crate::sfu::events::WorkerEvents;
use crate::sfu::metrics::{IngressDropReason, QuicMetrics, WorkerMetrics};
use crate::sfu::qos_bridge::SfuQos;
use crate::sfu::rtcp::RtcpRelayRef;
use crate::sfu::session::{Session, SessionError, SessionKey};
use crate::sfu::session_table::{ProvisionedSessionCapacity, ProvisionedSessionPermit};
use crate::sfu::transport_quic::QuicHandle;
use crate::sfu::worker::WorkerSpec;

use super::{
    ChannelGraph, ClaimedConnectToken, ConnectRoutes, ConnectTokenDigest, QUIC_CONNECT_TOKEN_TTL,
    SharedChannelGraph, SharedChannelGraphState, SsrcRoute, SsrcRoutes, TOKEN_EXPIRY_PURGE_MAX,
    WorkerChannelResources,
};

#[path = "channel_owner_lifecycle.rs"]
mod lifecycle;
#[path = "channel_owner_tokens.rs"]
mod tokens;

use self::lifecycle::WorkerLifecycleFences;
use self::tokens::TokenChannels;

const WORKER_LIFECYCLE_FENCE_TTL: Duration = Duration::from_secs(60 * 60);
const WORKER_LIFECYCLE_EXPIRY_PURGE_MAX: usize = 256;
const CHANNEL_TEARDOWN_BATCH_MAX: usize = 256;

pub(super) type RetiredWorkerMetrics = Arc<std::sync::Mutex<WorkerMetrics>>;

pub(super) fn lock_connect_routes(
    routes: &ConnectRoutes,
) -> std::sync::MutexGuard<'_, HashMap<ConnectTokenDigest, u16>> {
    routes.lock().expect("connect route lock poisoned")
}

pub(super) fn read_ssrc_routes(
    routes: &SsrcRoutes,
) -> std::sync::RwLockReadGuard<'_, HashMap<u32, SsrcRoute>> {
    routes.read().expect("SSRC route lock poisoned")
}

pub(super) fn write_ssrc_routes(
    routes: &SsrcRoutes,
) -> std::sync::RwLockWriteGuard<'_, HashMap<u32, SsrcRoute>> {
    routes.write().expect("SSRC route lock poisoned")
}

struct ChannelDirectory {
    by_key: HashMap<Arc<str>, SharedChannelGraph>,
    snapshot: Arc<[SharedChannelGraph]>,
    active_keys: HashSet<Arc<str>>,
    periodic_channels: WorkerChannelRoundRobinOwner,
    transport_feedback_channels: WorkerChannelRoundRobinOwner,
}

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
struct WorkerChannelRoundRobinRegistration {
    channel: Arc<str>,
    registration_id: u64,
}

struct WorkerChannelRoundRobinOwner {
    active_max: usize,
    registrations: HashMap<Arc<str>, u64>,
    ready: VecDeque<WorkerChannelRoundRobinRegistration>,
    next_registration_id: u64,
}

pub(crate) struct WorkerPeriodicGraphWork {
    pub(crate) graph: SharedChannelGraph,
    pub(crate) work_limit: usize,
}

pub(crate) struct WorkerTransportFeedbackWork {
    pub(crate) channel: Arc<str>,
    pub(crate) graph: SharedChannelGraph,
    pub(crate) work_limit: usize,
}

enum WorkerChannelRoundRobinStep {
    Current(WorkerChannelRoundRobinRegistration),
    Empty,
}

impl WorkerChannelRoundRobinOwner {
    fn new(active_max: usize) -> Self {
        assert!(active_max > 0);
        Self {
            active_max,
            registrations: HashMap::new(),
            ready: VecDeque::new(),
            next_registration_id: 0,
        }
    }

    fn register(&mut self, channel: Arc<str>) {
        assert!(self.registrations.len() < self.active_max);
        self.next_registration_id = self
            .next_registration_id
            .checked_add(1)
            .expect("worker channel round-robin registration identifier exhausted");
        let registration = WorkerChannelRoundRobinRegistration {
            channel: Arc::clone(&channel),
            registration_id: self.next_registration_id,
        };
        assert!(
            self.registrations
                .insert(channel, registration.registration_id)
                .is_none()
        );
        self.ready.push_back(registration);
        assert_eq!(self.ready.len(), self.registrations.len());
    }

    fn unregister(&mut self, channel: &str) {
        assert!(self.registrations.remove(channel).is_some());
        let previous_len = self.ready.len();
        self.ready
            .retain(|registration| registration.channel.as_ref() != channel);
        assert_eq!(previous_len.checked_sub(self.ready.len()), Some(1));
        assert_eq!(self.ready.len(), self.registrations.len());
    }

    fn requeue(&mut self, registration: WorkerChannelRoundRobinRegistration) {
        assert!(self.registration_is_current(&registration));
        self.ready.push_back(registration);
    }

    fn next(&mut self) -> WorkerChannelRoundRobinStep {
        let Some(registration) = self.ready.pop_front() else {
            return WorkerChannelRoundRobinStep::Empty;
        };
        assert!(self.registration_is_current(&registration));
        self.requeue(registration.clone());
        WorkerChannelRoundRobinStep::Current(registration)
    }

    fn registration_is_current(&self, registration: &WorkerChannelRoundRobinRegistration) -> bool {
        self.registrations
            .get(&registration.channel)
            .is_some_and(|registration_id| *registration_id == registration.registration_id)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LifecycleFenceError {
    CapacityExhausted,
    Retired,
    Stale,
}

pub struct ChannelOwners {
    worker_index: u16,
    quic_port: u16,
    voice_caps: VoiceCaps,
    egress: Arc<EgressBudget>,
    qos: Arc<SfuQos>,
    connect_routes: ConnectRoutes,
    ssrc_routes: SsrcRoutes,
    quic_metrics: Arc<QuicMetrics>,
    events: WorkerEvents,
    metrics_snapshot: Mutex<()>,
    retired_metrics: RetiredWorkerMetrics,
    directory: std::sync::RwLock<ChannelDirectory>,
    token_channels: std::sync::Mutex<TokenChannels>,
    lifecycle_fences: std::sync::Mutex<WorkerLifecycleFences>,
    lifecycle_started_at: Instant,
    publisher_sink_maintenance_task_capacity: usize,
    provisioned_session_capacity: ProvisionedSessionCapacity,
}

impl ChannelOwners {
    pub fn new(spec: WorkerSpec) -> Self {
        let WorkerSpec {
            worker_index,
            quic_port,
            events,
            voice_caps,
            egress,
            qos,
            connect_routes,
            publisher_sink_maintenance_task_capacity,
            established_session_task_capacity: _,
            provisioned_session_capacity,
            reliable_keyframe_capacity: _,
            resources,
        } = spec;
        assert!(publisher_sink_maintenance_task_capacity > 0);
        let ssrc_routes = Arc::new(std::sync::RwLock::new(HashMap::new()));
        let quic_metrics = Arc::new(QuicMetrics::default());
        let retired_metrics = Arc::new(std::sync::Mutex::new(WorkerMetrics::new(
            worker_index,
            quic_port,
        )));
        let snapshot = Arc::from(Vec::<SharedChannelGraph>::new());
        Self {
            worker_index,
            quic_port,
            voice_caps,
            egress,
            qos,
            connect_routes,
            ssrc_routes,
            quic_metrics,
            events,
            metrics_snapshot: Mutex::new(()),
            retired_metrics,
            directory: std::sync::RwLock::new(ChannelDirectory {
                by_key: HashMap::new(),
                snapshot,
                active_keys: HashSet::new(),
                periodic_channels: WorkerChannelRoundRobinOwner::new(
                    resources.provisioned_channels_process_max,
                ),
                transport_feedback_channels: WorkerChannelRoundRobinOwner::new(
                    resources.provisioned_channels_process_max,
                ),
            }),
            token_channels: std::sync::Mutex::new(TokenChannels::new(
                resources.lifecycle_session_fences_process_max,
            )),
            lifecycle_fences: std::sync::Mutex::new(WorkerLifecycleFences::new(
                resources.lifecycle_channel_fences_process_max,
                resources.lifecycle_session_fences_process_max,
            )),
            lifecycle_started_at: crate::clock::now(),
            publisher_sink_maintenance_task_capacity,
            provisioned_session_capacity,
        }
    }

    pub(crate) fn publisher_sink_maintenance_task_capacity(&self) -> usize {
        self.publisher_sink_maintenance_task_capacity
    }

    pub(crate) fn provisioned_sessions(&self) -> usize {
        self.provisioned_session_capacity.held()
    }

    fn build_graph(&self) -> ChannelGraph {
        ChannelGraph::with_shared_worker_resources(WorkerChannelResources {
            worker_index: self.worker_index,
            quic_port: self.quic_port,
            voice_caps: self.voice_caps,
            egress: Arc::clone(&self.egress),
            qos: Arc::clone(&self.qos),
            ssrc_channel: Arc::clone(&self.ssrc_routes),
            events: self.events.clone(),
            retired_metrics: Arc::clone(&self.retired_metrics),
            provisioned_session_capacity: self.provisioned_session_capacity.clone(),
        })
    }

    pub fn graph_for_channel(&self, channel: &str) -> Option<SharedChannelGraph> {
        read_channel_directory(&self.directory)
            .by_key
            .get(channel)
            .cloned()
    }

    pub fn graph_for_channel_or_create(&self, channel: &str) -> SharedChannelGraph {
        if let Some(graph) = self.graph_for_channel(channel) {
            return graph;
        }
        let graph = Arc::new(SharedChannelGraphState::new(self.build_graph()));
        let mut directory = write_channel_directory(&self.directory);
        if let Some(existing) = directory.by_key.get(channel) {
            return Arc::clone(existing);
        }
        let key: Arc<str> = Arc::from(channel);
        directory
            .by_key
            .insert(Arc::clone(&key), Arc::clone(&graph));
        rebuild_channel_snapshot(&mut directory);
        self.qos.register(&key, &graph);
        graph
    }

    pub(crate) fn graph_for_session_add(
        &self,
        channel: &str,
    ) -> Result<(SharedChannelGraph, Option<ProvisionedSessionPermit>, bool), SessionError> {
        if let Some(graph) = self.graph_for_channel(channel) {
            return Ok((graph, None, true));
        }
        let capacity_permit = self.provisioned_session_capacity.try_acquire()?;
        let graph = Arc::new(SharedChannelGraphState::new(self.build_graph()));
        let directory = write_channel_directory(&self.directory);
        if let Some(existing) = directory.by_key.get(channel) {
            return Ok((Arc::clone(existing), Some(capacity_permit), true));
        }
        drop(directory);
        Ok((graph, Some(capacity_permit), false))
    }

    pub(crate) fn register_session_graph(&self, channel: &str, graph: &SharedChannelGraph) {
        let mut directory = write_channel_directory(&self.directory);
        if let Some(existing) = directory.by_key.get(channel) {
            assert!(Arc::ptr_eq(existing, graph));
            return;
        }
        let key: Arc<str> = Arc::from(channel);
        assert!(
            directory
                .by_key
                .insert(Arc::clone(&key), Arc::clone(graph))
                .is_none()
        );
        rebuild_channel_snapshot(&mut directory);
        self.qos.register(&key, graph);
    }

    pub fn channel_snapshot(&self) -> Arc<[SharedChannelGraph]> {
        Arc::clone(&read_channel_directory(&self.directory).snapshot)
    }

    pub(crate) fn fill_periodic_channel_batch(
        &self,
        limit: usize,
        work: &mut Vec<WorkerPeriodicGraphWork>,
        graph_indices: &mut HashMap<usize, usize>,
    ) {
        assert!(limit > 0);
        assert!(work.is_empty());
        assert!(work.capacity() >= limit);
        graph_indices.clear();
        assert!(graph_indices.capacity() >= limit);
        let mut directory = write_channel_directory(&self.directory);
        for _ in 0..limit {
            let registration = match directory.periodic_channels.next() {
                WorkerChannelRoundRobinStep::Current(registration) => registration,
                WorkerChannelRoundRobinStep::Empty => break,
            };
            let graph = directory
                .by_key
                .get(&registration.channel)
                .cloned()
                .expect("registered worker periodic channel must remain owned");
            let graph_identity = Arc::as_ptr(&graph) as usize;
            if let Some(index) = graph_indices.get(&graph_identity).copied() {
                work[index].work_limit = work[index]
                    .work_limit
                    .checked_add(1)
                    .expect("worker periodic graph work limit exhausted");
                continue;
            }
            graph_indices.insert(graph_identity, work.len());
            work.push(WorkerPeriodicGraphWork {
                graph,
                work_limit: 1,
            });
        }
        assert!(work.len() <= limit);
    }

    pub(crate) fn fill_transport_feedback_batch(
        &self,
        limit: usize,
        work: &mut Vec<WorkerTransportFeedbackWork>,
        registration_indices: &mut HashMap<u64, usize>,
    ) {
        assert!(limit > 0);
        assert!(work.is_empty());
        assert!(work.capacity() >= limit);
        registration_indices.clear();
        assert!(registration_indices.capacity() >= limit);
        let mut directory = write_channel_directory(&self.directory);
        for _ in 0..limit {
            let registration = match directory.transport_feedback_channels.next() {
                WorkerChannelRoundRobinStep::Current(registration) => registration,
                WorkerChannelRoundRobinStep::Empty => break,
            };
            if let Some(index) = registration_indices
                .get(&registration.registration_id)
                .copied()
            {
                work[index].work_limit = work[index]
                    .work_limit
                    .checked_add(1)
                    .expect("worker transport feedback work limit exhausted");
                continue;
            }
            let graph = directory
                .by_key
                .get(&registration.channel)
                .cloned()
                .expect("registered worker transport feedback channel must remain owned");
            registration_indices.insert(registration.registration_id, work.len());
            work.push(WorkerTransportFeedbackWork {
                channel: registration.channel,
                graph,
                work_limit: 1,
            });
        }
        assert!(work.len() <= limit);
    }

    pub fn mark_channel_active(&self, channel: &str) {
        let mut directory = write_channel_directory(&self.directory);
        let Some((key, _)) = directory.by_key.get_key_value(channel) else {
            return;
        };
        let key = Arc::clone(key);
        if directory.active_keys.insert(Arc::clone(&key)) {
            directory.periodic_channels.register(Arc::clone(&key));
            directory.transport_feedback_channels.register(key);
        }
    }

    pub fn mark_channel_empty(&self, channel: &str) {
        let mut directory = write_channel_directory(&self.directory);
        if directory.active_keys.remove(channel) {
            directory.periodic_channels.unregister(channel);
            directory.transport_feedback_channels.unregister(channel);
        }
    }

    pub async fn metrics_snapshot(&self, worker_index: u16, quic_port: u16) -> WorkerMetrics {
        let _snapshot = self.metrics_snapshot.lock().await;
        let mut metrics = *lock_worker_metrics(self.retired_metrics.as_ref());
        metrics.assert_identity(worker_index, quic_port);
        for graph in self.channel_snapshot().iter() {
            metrics.accumulate_channel(graph.lock().local_metrics_snapshot());
        }
        metrics.record_worker_events_dropped(self.worker_events_dropped());
        let quic = self
            .quic_metrics
            .snapshot(metrics.quic_media_egress_queue_depth);
        metrics.set_quic(quic);
        metrics
    }

    pub async fn destroy_channel(&self, channel: &str) -> bool {
        let _snapshot = self.metrics_snapshot.lock().await;
        let (graph, graph_remains_active) = {
            let mut directory = write_channel_directory(&self.directory);
            let graph = directory.by_key.remove(channel);
            let was_active = directory.active_keys.remove(channel);
            rebuild_channel_snapshot(&mut directory);
            if was_active {
                directory.periodic_channels.unregister(channel);
                directory.transport_feedback_channels.unregister(channel);
            }
            let graph_remains_active = graph.as_ref().is_some_and(|graph| {
                directory
                    .snapshot
                    .iter()
                    .any(|active| Arc::ptr_eq(active, graph))
            });
            if let Some(graph) = graph.as_ref().filter(|_| !graph_remains_active) {
                graph.retire();
            }
            (graph, graph_remains_active)
        };
        self.purge_token_channel(channel);
        let Some(graph) = graph else {
            return false;
        };
        self.qos.unregister(channel, &graph);
        let (ssrc_routes, ssrc_route_graph_owner, mut detached) = {
            let mut graph_guard = graph.lock();
            let ssrc_routes = Arc::clone(&graph_guard.ssrc_channel);
            let ssrc_route_graph_owner = graph_guard.ssrc_route_graph_owner;
            let detached = graph_guard
                .detach_channel(channel)
                .expect("owned channel must remain present until destruction");
            if !graph_remains_active {
                graph_guard.retire_metrics();
            }
            (ssrc_routes, ssrc_route_graph_owner, detached)
        };
        let mut barriers = detached.channel.take_teardown_barriers();
        for (_, epoch) in detached.channel.sinks.publisher_epochs.drain() {
            if let Some(barrier) = epoch.advance() {
                barriers.push(barrier);
            }
        }
        for handle in detached.channel.sinks.connected_media.connected_handles() {
            let Some(session) = detached.channel.sessions.get_handle(handle) else {
                continue;
            };
            if let Some(barrier) = session.quic.as_ref().and_then(QuicHandle::shutdown) {
                barriers.push(barrier);
            }
        }
        let mut ssrcs = detached
            .channel
            .sessions
            .iter_sessions()
            .flat_map(Session::routing_ssrcs);
        loop {
            let batch: Vec<u32> = ssrcs.by_ref().take(CHANNEL_TEARDOWN_BATCH_MAX).collect();
            if batch.is_empty() {
                break;
            }
            {
                let mut routes = write_ssrc_routes(&ssrc_routes);
                for ssrc in &batch {
                    if routes.get(ssrc).is_some_and(|route| {
                        route.graph_owner == ssrc_route_graph_owner
                            && route.channel.as_ref() == channel
                    }) {
                        routes.remove(ssrc);
                    }
                }
            }
            tokio::task::yield_now().await;
        }
        loop {
            let batch: Vec<ConnectTokenDigest> = detached
                .tokens
                .by_ref()
                .take(CHANNEL_TEARDOWN_BATCH_MAX)
                .collect();
            if batch.is_empty() {
                break;
            }
            {
                let mut graph_guard = graph.lock();
                for token in &batch {
                    graph_guard.remove_quic_token_binding(*token);
                }
            }
            tokio::task::yield_now().await;
        }
        for barrier in barriers {
            barrier.wait().await;
        }
        true
    }

    pub fn quic_metrics(&self) -> Arc<QuicMetrics> {
        Arc::clone(&self.quic_metrics)
    }

    pub fn emit_control_event(&self, event: Outbound) {
        self.events.emit(event);
    }

    pub fn worker_events_dropped(&self) -> u64 {
        self.events.dropped()
    }
}

fn read_channel_directory(
    directory: &std::sync::RwLock<ChannelDirectory>,
) -> std::sync::RwLockReadGuard<'_, ChannelDirectory> {
    directory.read().expect("channel directory lock poisoned")
}

fn write_channel_directory(
    directory: &std::sync::RwLock<ChannelDirectory>,
) -> std::sync::RwLockWriteGuard<'_, ChannelDirectory> {
    directory.write().expect("channel directory lock poisoned")
}

fn lock_worker_metrics(
    metrics: &std::sync::Mutex<WorkerMetrics>,
) -> std::sync::MutexGuard<'_, WorkerMetrics> {
    metrics.lock().expect("worker metrics lock poisoned")
}

fn rebuild_channel_snapshot(directory: &mut ChannelDirectory) {
    let mut graphs = Vec::with_capacity(directory.by_key.len());
    let seen_capacity = directory
        .by_key
        .len()
        .checked_add(1)
        .expect("channel owner directory capacity overflow");
    let mut seen = HashSet::with_capacity(seen_capacity);
    for graph in directory.by_key.values() {
        if seen.insert(Arc::as_ptr(graph)) {
            graphs.push(Arc::clone(graph));
        }
    }
    directory.snapshot = Arc::from(graphs);
}

pub(super) enum ChannelMetrics {
    Active {
        current: Box<WorkerMetrics>,
        retired: RetiredWorkerMetrics,
    },
    Retired {
        retired: RetiredWorkerMetrics,
    },
}

impl ChannelMetrics {
    pub(super) fn new(worker_index: u16, quic_port: u16, retired: RetiredWorkerMetrics) -> Self {
        Self::Active {
            current: Box::new(WorkerMetrics::new(worker_index, quic_port)),
            retired,
        }
    }

    pub(super) fn update(&mut self, update: impl FnOnce(&mut WorkerMetrics)) {
        match self {
            Self::Active { current, .. } => update(current),
            Self::Retired { retired } => update(&mut lock_worker_metrics(retired.as_ref())),
        }
    }

    pub(super) fn ingress_dropped_packets(&self) -> u64 {
        match self {
            Self::Active { current, .. } => current.ingress_dropped_packets(),
            Self::Retired { .. } => panic!("retired channel graph cannot forward ingress"),
        }
    }

    pub(super) fn local_snapshot(
        &mut self,
        channels: u32,
        sessions: u32,
        queue_depth: u64,
    ) -> WorkerMetrics {
        let Self::Active { current, .. } = self else {
            panic!("retired channel graph cannot produce an active metrics snapshot");
        };
        current.set_occupancy(channels, sessions);
        current.set_quic_egress_queue_depth(queue_depth);
        **current
    }

    pub(super) fn retire(&mut self) {
        let retired = match self {
            Self::Active { retired, .. } => Arc::clone(retired),
            Self::Retired { .. } => panic!("channel metrics retired twice"),
        };
        let previous = std::mem::replace(
            self,
            Self::Retired {
                retired: Arc::clone(&retired),
            },
        );
        let Self::Active { current, .. } = previous else {
            unreachable!("active channel metrics replaced after active match");
        };
        lock_worker_metrics(retired.as_ref()).accumulate_retired_channel(*current);
    }

    pub(super) fn record_ingress_drop(&mut self, reason: IngressDropReason, bytes: u64) {
        self.update(|metrics| metrics.record_ingress_drop(reason, bytes));
    }

    pub(super) fn record_rtx_packet(&mut self) {
        self.update(WorkerMetrics::record_rtx_packet);
    }

    pub(super) fn record_rtx_ambiguous(&mut self) {
        self.update(WorkerMetrics::record_rtx_ambiguous);
    }

    pub(super) fn record_rtx_drop(&mut self) {
        self.update(WorkerMetrics::record_rtx_drop);
    }

    pub(super) fn record_rtcp_feedback(&mut self, relay: &RtcpRelayRef<'_>) {
        self.update(|metrics| match relay {
            RtcpRelayRef::PublisherSenderReport { .. } => {
                unreachable!("publisher sender reports are not subscriber feedback")
            }
            RtcpRelayRef::KeyframeNeeded { .. } => metrics.record_rtcp_keyframe_feedback(),
            RtcpRelayRef::Nack { .. } => metrics.record_rtcp_nack_feedback(),
            RtcpRelayRef::BandwidthEstimate { .. } => metrics.record_rtcp_remb_feedback(),
            RtcpRelayRef::ReceiverLoss { .. } => metrics.record_rtcp_loss_feedback(),
            RtcpRelayRef::TransportCc { .. } => metrics.record_rtcp_twcc_feedback(),
            RtcpRelayRef::LtrAck { .. } => metrics.record_rtcp_ltr_ack_feedback(),
        });
    }

    pub(super) fn record_rtcp_feedback_drop(&mut self) {
        self.update(WorkerMetrics::record_rtcp_feedback_drop);
    }

    pub(super) fn record_publisher_nack(&mut self, lost_packets: usize) {
        self.update(|metrics| metrics.record_publisher_nack(lost_packets));
    }

    pub(super) fn record_publisher_recovery_keyframe_request(&mut self) {
        self.update(WorkerMetrics::record_publisher_recovery_keyframe_request);
    }

    pub(super) fn record_codec_mapping_drop(&mut self) {
        self.update(WorkerMetrics::record_codec_mapping_drop);
    }

    pub(super) fn record_unrequested_backup_drop(&mut self) {
        self.update(WorkerMetrics::record_unrequested_backup_drop);
    }

    pub(super) fn record_previous_codec_drop(&mut self) {
        self.update(WorkerMetrics::record_previous_codec_drop);
    }

    pub(super) fn record_audio_forward_capped(&mut self) {
        self.update(WorkerMetrics::record_audio_forward_capped);
    }
}
