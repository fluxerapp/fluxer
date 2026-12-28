// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet, HashMap, HashSet, VecDeque};
use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering as AtomicOrdering};
use std::time::{Duration, Instant};

use bytes::Bytes;
use sha2::{Digest, Sha256};
use zeroize::Zeroizing;

use fluxer_voice_protocol::media_contract::{RTCP_NACK_SEQUENCES_MAX, RTP_AUDIO_RED_PAYLOAD_TYPE};
use fluxer_voice_protocol::rtp::congestion::BITRATE_BPS_FLOOR;
use fluxer_voice_protocol::rtp::packet::{RtpCsrcs, RtpOneByteHeaderExtension};
use fluxer_voice_protocol::rtp::rtcp::ntp_now;
use fluxer_voice_protocol::rtp::rtcp_transport_cc::TransportCcPacketStatus;
use fluxer_voice_protocol::signalling::VOICE_CONNECT_TOKEN_BYTES;
use fluxer_voice_protocol::video_rtp::codec::VideoRtpCodec;

use parking_lot::{Mutex, MutexGuard};

use crate::limits::{CHANNEL_BITRATE_CEILING_BPS_MAX, CHANNEL_BITRATE_CEILING_BPS_MIN};
use crate::qos::SourceSample;
use crate::sfu::caps::VoiceCaps;
use crate::sfu::control::proto::{IngressAbuseCause, Outbound};
use crate::sfu::egress_budget::EgressBudget;
use crate::sfu::events::WorkerEvents;
use crate::sfu::ingress_limit::IngressDecision;
use crate::sfu::ingress_qos::{NODE_KEYFRAME_TAG, qos_codec_label, qos_conformance_label};
use crate::sfu::media_write_epoch::{
    MediaWriteBarrier, PublisherSinkEpoch, PublisherSinkEpochSource, SinkMediaEpoch,
};
use crate::sfu::metrics::{IngressDropReason, WorkerMetrics};
use crate::sfu::nack_rtx::{
    PUBLISHER_NACK_BATCH_MAX, PUBLISHER_NACK_TICK_OUTCOMES_MAX, PublisherNackAction,
    PublisherNackEscalation, PublisherNackState, PublisherPacket, SubscriberRecoveryBatch,
};
use crate::sfu::qos_bridge::SfuQos;
use crate::sfu::rtcp::{RtcpRelayRef, keyframe_relay_pli, ltr_ack_feedback, publisher_nack};
use crate::sfu::session::{
    DeclaredSsrcs, EgressStreamStats, KeyframeStreamVerdict, LayerView, MediaCodec, Session,
    SessionAdmission, SessionError, SessionKey, SessionPermissionUpdate, SessionQosUpdate,
    TrackSource, VideoCodecSelection, VideoIngressPacket, VideoIngressReason, VideoIngressVerdict,
    VideoLayer, VideoLayerAssignment,
};
use crate::sfu::session_table::{
    ProvisionedSessionCapacity, ProvisionedSessionPermit, RemovedSession, SessionHandle,
    SessionTable,
};
use crate::sfu::task_ownership::TaskOwner;
use crate::sfu::transport_quic::QuicHandle;
use fluxer_voice_protocol::codec::contract::VoiceCodecMappings;

pub const SPEAKING_SILENCE_GRACE: Duration = Duration::from_millis(200);

pub const REMB_EMIT_INTERVAL: Duration = Duration::from_secs(1);

pub const SENDER_REPORT_INTERVAL: Duration = Duration::from_secs(1);
pub const TRANSPORT_CC_FEEDBACK_INTERVAL: Duration = Duration::from_millis(50);
pub const TRANSPORT_CC_FEEDBACK_WORK_MAX: usize = 256;
pub const VIDEO_ALLOCATION_RECOMPUTE_INTERVAL: Duration = Duration::from_millis(50);

pub const EGRESS_STREAM_IDLE_GRACE: Duration = Duration::from_secs(5);

pub const BWE_ESTIMATE_STALE: Duration = Duration::from_secs(10);
pub const DOWNLINK_LOSS_STALE: Duration = Duration::from_secs(3);
const DOWNLINK_TRANSPORT_CC_HISTORY: usize = 512;
pub const KEYFRAME_PLI_COALESCE_INTERVAL: Duration = Duration::from_millis(500);
pub const QUIC_CONNECT_TOKEN_TTL: Duration = Duration::from_secs(60);
const CHANNEL_GRAPH_PERIODIC_WORK_MAX: usize = 256;
const TOKEN_EXPIRY_PURGE_MAX: usize = 4_096;
const PUBLISHER_SINK_MAINTENANCE_QUEUE_MAX: usize = 1;

pub const VIDEO_REMB_CEILING_BPS: u32 = 100_000_000;

const _: () = assert!(CHANNEL_GRAPH_PERIODIC_WORK_MAX > 0);
const _: () = assert!(TRANSPORT_CC_FEEDBACK_WORK_MAX > 0);

mod active_rid_index;
mod bwe;
mod bwe_estimator;
pub(crate) mod bwe_probe;
mod bwe_publisher_allocation;
mod bwe_subscriber_state;
mod channel_active_rid;
mod channel_audio_forward;
mod channel_audio_reserve;
mod channel_bandwidth;
mod channel_dave_seal;
mod channel_egress;
mod channel_feedback;
mod channel_feedback_reports;
mod channel_housekeeping;
mod channel_layer_selection;
pub(crate) mod channel_owners;
mod channel_periodic_maintenance;
mod channel_recovery_feedback;
mod channel_sender_reports;
mod channel_sink_connection;
mod channel_sink_maintenance;
mod channel_sink_plan;
mod channel_sink_selection;
mod channel_state;
mod channel_teardown;
mod channel_video_admission_sweep;
mod channel_video_allocation;
pub(crate) mod egress;
mod egress_audio_red;
pub mod egress_continuity;
mod egress_media;
mod egress_sequence_map;
mod fanout_egress;
mod fanout_planning;
mod fanout_range;
mod fanout_traversal;
mod graph_channel;
mod graph_fanout;
mod graph_ingress_charge;
mod graph_metrics;
mod graph_periodic_maintenance;
mod graph_quic_token;
pub(crate) mod graph_rtcp_relay;
mod graph_session;
mod graph_sink_stream;
pub mod graph_span;
mod keyframe_pli;
mod layer_switch;
mod media_connections;
mod mic_sequence;
pub mod move_handoff;
mod packet_history;
mod previous_codec;
mod publisher_layer_wants;
mod publisher_recovery;
mod publisher_sink_maintenance;
mod qos_balance;
mod receive_budget;
pub mod remote_publisher;
pub(crate) mod rtp_header;
mod rtx;
mod sink_policy;
pub(crate) mod sink_stream;
mod tracking;
mod video_admission;
mod video_budget;
mod video_over_budget;

use bwe::{
    PublisherBweTarget, SubscriberFeedback, bwe_dispatch, dispatch_bwe,
    publisher_bwe_target_for_source, video_remb_advice,
};
pub(crate) use bwe_estimator::DOWNLINK_DATAGRAM_OVERHEAD_BYTES;
pub(crate) use bwe_estimator::DownlinkTransportCcSender;
use bwe_estimator::{AllocationDemand, AllocationProbeDemand, DownlinkEstimate, VideoProtection};
use bwe_publisher_allocation::{PublisherBwe, PublisherMediaKey};
use bwe_subscriber_state::{LtrAckAggregator, LtrAckOutcome, PublisherDownlinkLoss};
use channel_audio_forward::AudioForwardSlots;
use channel_audio_reserve::{AudioReserve, PublisherAudioReserve, egress_packet_overhead_bytes};
use channel_owners::{ChannelMetrics, RetiredWorkerMetrics, read_ssrc_routes, write_ssrc_routes};
use channel_state::{
    BroadcastMicrophoneBudget, ChannelFanoutCursors, ChannelFeedbackCongestion,
    ChannelMaintenanceSchedule, ChannelMediaTracking, ChannelSinkRouting, ChannelVideoAllocation,
};
use channel_video_admission_sweep::SubscriberVideoAdmissionSnapshot;
use egress::{EgressPacket, EgressPayload, EgressPayloadView, RoutedEgressPacket};
use egress_audio_red::{
    AudioRedSettlement, SettledAudio, audio_red_egress_media, audio_red_primary_len,
};
use egress_continuity::{EgressContinuities, EgressContinuity, EgressSequenceMap};
use egress_media::*;
use fanout_range::*;
use graph_periodic_maintenance::ChannelPeriodicMaintenanceOwner;
use keyframe_pli::KeyframePliTracker;
use layer_switch::{
    AutoLayerDecision, LAYER_RATE_HEADROOM_DEN, LAYER_RATE_HEADROOM_NUM, LAYER_RATE_STALE,
    LayerLiveness, LayerSwitch, LayerSwitchKeyframeSweep, ObservedLayerRate, SessionMediaKey,
    layer_allocation_bps,
};
use packet_history::{HistoryPacket, ResendLedger};
use previous_codec::{PreviousCodecIngress, PreviousVideoCodecs, layer_codecs};
use publisher_layer_wants::*;
use publisher_recovery::*;
use publisher_sink_maintenance::{
    CompletedPublisherSinkMaintenance, MediaTrackingExpiryPhase, PermissionChangeMaintenance,
    PermissionChangeMaintenancePhase, PublisherSinkMaintenance, PublisherSinkMaintenanceOutcome,
    PublisherSinkMaintenancePhase, SessionSinkCleanup, SessionSinkCleanupPhase,
};
use qos_balance::ChannelQos;
use receive_budget::ChannelReceive;
use rtx::*;
use sink_policy::*;
use sink_stream::{
    ActivePublisherSinkConnection, AppliedChannelSinkRevision, AppliedPublisherSinkCompletion,
    SinkWants, StagedPublisherSinkChange, StagedPublisherSinkConnection, StagedPublisherSinkStream,
    StagedSinkWants,
};
use sink_stream::{
    ChannelSinkApplyResult, LayerSelection, PublisherSinkStreamAbort, PublisherSinkStreamAppend,
    PublisherSinkStreamCommit, PublisherSinkStreamMode, PublisherSinkStreamStart,
    StreamPublisherSinkChange, StreamPublisherSinkConnection,
};
use tracking::*;
use video_admission::*;
use video_budget::{
    Incumbency, RetainedBudgetBasis, RetainedVideoBudget, VideoAllocationPlan, VideoDemand,
    video_allocation_priority,
};

fn video_source_for_ssrc(session: &Session, ssrc: u32) -> Option<TrackSource> {
    [TrackSource::Camera, TrackSource::ScreenVideo]
        .into_iter()
        .find(|&source| session.egress_ssrc_for(source) == Some(ssrc))
}

struct ForwardingRidQuery<'a> {
    layer_switch: &'a HashMap<SessionMediaKey, LayerSwitch>,
    publisher: &'a Session,
    media_key: SessionMediaKey,
    layers_pending: bool,
    source: TrackSource,
    view: LayerView,
}

struct VideoAdmissionPacket<'a> {
    subscriber: &'a SessionKey,
    publisher: &'a SessionKey,
    source: TrackSource,
    ingress_rid: Option<&'a str>,
    meta: &'a IngestMeta,
    frame_start: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct PreparedVideoAdmission {
    pub(crate) attempt_id: u64,
    pub(crate) timestamp: u32,
    pub(crate) activates: bool,
}

enum VideoAdmissionDecision {
    Rejected,
    Admitted,
    Pending(PreparedVideoAdmission),
}

struct PreparedVideoAdmissionCancel<'a> {
    admitted_video: &'a mut HashMap<SessionKey, SubscriberVideoAdmissions>,
    sessions: &'a SessionTable,
    subscriber: &'a SessionKey,
    publisher: &'a SessionKey,
    source: TrackSource,
    attempt_id: u64,
}

struct PendingAdmissionKeyframeQuery<'a> {
    sessions: &'a SessionTable,
    layer_switch: &'a HashMap<SessionMediaKey, LayerSwitch>,
    publisher_sink_layers_pending: &'a HashSet<SessionKey>,
    subscriber: &'a SessionKey,
    admission: &'a AdmittedVideo,
    now: Instant,
}

struct PendingAdmissionKeyframeSweep<'a> {
    admitted_video: &'a mut HashMap<SessionKey, SubscriberVideoAdmissions>,
    keyframe_pli_last: &'a mut KeyframePliTracker,
    layer_switch: &'a HashMap<SessionMediaKey, LayerSwitch>,
    publisher_sink_layers_pending: &'a HashSet<SessionKey>,
    sessions: &'a SessionTable,
    remote: Option<&'a remote_publisher::ChannelRemote>,
    subscriber: &'a SessionKey,
    now: Instant,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LayerKeyframeRequest {
    pub source: TrackSource,
    pub layer_ssrc: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SinkRelease {
    pub subscriber: SessionKey,
    pub publisher: SessionKey,
    pub source: TrackSource,
}

pub struct IngressCharge<'a> {
    pub channel: &'a str,
    pub publisher: &'a SessionKey,
    pub source: TrackSource,
    pub bytes: u64,
    pub now: Instant,
}

pub(crate) struct MediaIngressCharge<'a> {
    pub channel: &'a str,
    pub publisher: &'a SessionKey,
    pub source: TrackSource,
    pub meta: &'a IngestMeta,
    pub payload: &'a [u8],
    pub now: Instant,
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct KeyframeStreamFrame {
    pub ssrc: u32,
    pub payload_type: u8,
    pub timestamp: u32,
    pub frame_bytes: u64,
}

pub(crate) struct MediaIngressVerdict {
    pub decision: IngressDecision,
    pub video_frame_start: bool,
}

pub struct VideoLayerAssignmentRequest<'a> {
    pub channel: &'a str,
    pub key: &'a SessionKey,
    pub source: TrackSource,
    pub assignments: Vec<VideoLayerAssignment>,
    pub now: Instant,
}

struct IngressReceptionObservation {
    media_ssrc: u32,
    source: TrackSource,
    sequence: u16,
    timestamp: u32,
    now: Instant,
}

struct AllocatedPublisherEstimate<'a> {
    subscriber: &'a SessionKey,
    demand: &'a VideoDemand,
    allocation_bps: u32,
    verified: bool,
}

struct MediaRateObservation {
    ssrc: u32,
    source: TrackSource,
    bytes: usize,
    overhead: usize,
    now: Instant,
}

struct AllocatedEstimateObservation<'a> {
    subscriber: &'a SessionKey,
    bitrate_bps: u32,
    verified: bool,
    publisher: &'a SessionKey,
    target: PublisherBweTarget,
    now: Instant,
}

struct PublisherSequenceObservation<'a> {
    publisher: &'a SessionKey,
    media_ssrc: u32,
    packet: PublisherPacket,
    now: Instant,
    lost_sequences: &'a mut [u16; PUBLISHER_NACK_BATCH_MAX],
}

struct LayerSelectionRequest<'a> {
    publisher: &'a SessionKey,
    subscriber: &'a SessionKey,
    source: TrackSource,
    desired: &'a str,
    quality: u32,
}

struct AutoLayerSelectionRequest<'a> {
    publisher: &'a SessionKey,
    subscriber: &'a SessionKey,
    source: TrackSource,
    desired: &'a Arc<str>,
    desired_quality: u32,
    now: Instant,
}

struct EgressIdentityRewrite<'a> {
    continuity: &'a mut EgressContinuities,
    media_key: SessionMediaKey,
    egress_ssrc: u32,
    meta: &'a IngestMeta,
}

struct DownlinkTransportCcReport<'a> {
    subscriber_handle: SessionHandle,
    base_sequence: u16,
    reference_time_64ms: u32,
    feedback_count: u8,
    statuses: &'a [TransportCcPacketStatus],
    now: Instant,
}

pub struct Channel {
    pub sessions: SessionTable,
    sinks: ChannelSinkRouting,
    feedback: ChannelFeedbackCongestion,
    video: ChannelVideoAllocation,
    tracking: ChannelMediaTracking,
    fanout: ChannelFanoutCursors,
    maintenance: ChannelMaintenanceSchedule,
    broadcast_microphone: BroadcastMicrophoneBudget,
    audio_forward: AudioForwardSlots,
    request_keyframes_scratch: BTreeSet<SessionKey>,
    previous_codecs: HashMap<SessionKey, PreviousVideoCodecs>,
    qos: ChannelQos,
    receive: ChannelReceive,
    span: Option<Box<crate::migrate::ingest::SpanIngest>>,
    remote: Option<Box<remote_publisher::ChannelRemote>>,
    mesh: Arc<std::sync::atomic::AtomicBool>,
}

fn channel_ceiling_bps(ceiling_bps: u32) -> u32 {
    assert!(
        (CHANNEL_BITRATE_CEILING_BPS_MIN..=CHANNEL_BITRATE_CEILING_BPS_MAX).contains(&ceiling_bps)
    );
    ceiling_bps
}

impl Channel {
    fn new(
        bitrate_ceiling_bps: u32,
        provisioned_session_capacity: ProvisionedSessionCapacity,
        audio_forward_max: Option<u32>,
    ) -> Self {
        let bitrate_ceiling_bps = channel_ceiling_bps(bitrate_ceiling_bps);
        let next_tracking_expiry_scan = crate::clock::now()
            .checked_add(LAYER_RATE_STALE)
            .expect("tracking expiry deadline must fit monotonic time");
        Self {
            sessions: SessionTable::new(provisioned_session_capacity),
            sinks: ChannelSinkRouting::new(),
            feedback: ChannelFeedbackCongestion::new(bitrate_ceiling_bps),
            video: ChannelVideoAllocation::new(),
            tracking: ChannelMediaTracking::new(next_tracking_expiry_scan),
            fanout: ChannelFanoutCursors::new(),
            maintenance: ChannelMaintenanceSchedule::new(),
            broadcast_microphone: BroadcastMicrophoneBudget::new(),
            audio_forward: AudioForwardSlots::new(audio_forward_max),
            request_keyframes_scratch: BTreeSet::new(),
            previous_codecs: HashMap::new(),
            qos: ChannelQos::new(bitrate_ceiling_bps),
            receive: ChannelReceive::default(),
            span: None,
            remote: None,
            mesh: Arc::new(std::sync::atomic::AtomicBool::new(false)),
        }
    }
}

pub(crate) const FORWARD_FANOUT_PAGE_MAX: usize = 256;

pub(crate) struct DeferredEgress {
    packet: Option<EgressPacket>,
    subscriber_quic: QuicHandle,
    admission_required_rid: Option<Arc<str>>,
}

impl DeferredEgress {
    pub(crate) fn new(
        packet: EgressPacket,
        subscriber_quic: QuicHandle,
        admission_required_rid: Option<Arc<str>>,
    ) -> Self {
        Self {
            packet: Some(packet),
            subscriber_quic,
            admission_required_rid,
        }
    }

    pub(crate) fn packet(&self) -> &EgressPacket {
        self.packet
            .as_ref()
            .expect("deferred egress packet remains owned until admission")
    }

    pub(crate) fn take_packet(&mut self) -> EgressPacket {
        self.packet
            .take()
            .expect("deferred egress packet is admitted at most once")
    }

    pub(crate) fn subscriber_quic(&self) -> &QuicHandle {
        &self.subscriber_quic
    }

    pub(crate) fn take_admission_completion(
        &mut self,
        channel: &Arc<str>,
    ) -> Option<DeferredEgressCompletion> {
        let packet = self.packet();
        let admission = packet.admission?;
        assert!(packet.keyframe);
        assert!(!admission.activates || packet.marker);
        Some(DeferredEgressCompletion {
            channel: Arc::clone(channel),
            subscriber: packet.subscriber.clone(),
            subscriber_generation: packet.subscriber_generation,
            subscriber_quic_id: self.subscriber_quic.id(),
            publisher: packet.publisher.clone(),
            publisher_epoch: packet.publisher_epoch.clone(),
            sink_media_epoch: packet.sink_media_epoch.clone(),
            source: packet.source,
            admission_timestamp: admission.timestamp,
            admission_attempt_id: admission.attempt_id,
            activates_admission: admission.activates,
            admission_required_rid: self.admission_required_rid.take(),
            delivered: false,
        })
    }
}

impl Drop for DeferredEgress {
    fn drop(&mut self) {
        if let Some(packet) = self.packet.as_ref() {
            self.subscriber_quic.reject_deferred_egress(packet);
        }
    }
}

#[derive(Clone)]
pub(crate) struct ForwardFanoutContinuation {
    channel: Arc<str>,
    publisher: SessionKey,
    publisher_handle: SessionHandle,
    publisher_generation: u64,
    publisher_epoch: PublisherSinkEpoch,
    source: TrackSource,
    meta: IngestMeta,
    payload: EgressPayload,
    ingress_at: Instant,
    ingress_rid: Option<Arc<str>>,
    video_frame_start: Option<bool>,
    layer_switch_generation: u64,
    params: PublisherEgressParams,
    red_primary_offset: Option<usize>,
    recovery_only: bool,
    range: ForwardFanoutRange,
    egress_recorded: bool,
    seal_generation: u64,
}

pub(crate) struct ForwardFanoutStart {
    continuation: Option<ForwardFanoutContinuation>,
    publisher_rtcp: Option<RtcpDatagram>,
    ingress_admitted: bool,
    payload_len: usize,
}

impl ForwardFanoutStart {
    fn stopped(
        publisher_rtcp: Option<RtcpDatagram>,
        ingress_admitted: bool,
        payload_len: usize,
    ) -> Self {
        Self {
            continuation: None,
            publisher_rtcp,
            ingress_admitted,
            payload_len,
        }
    }

    pub(crate) fn ingress_admitted(&self) -> bool {
        self.ingress_admitted
    }

    pub(crate) fn take_publisher_rtcp(&mut self) -> Option<RtcpDatagram> {
        self.publisher_rtcp.take()
    }
}

pub(crate) struct ForwardFanoutPage {
    pub egress: Vec<DeferredEgress>,
    pub publisher_rtcp: Option<RtcpDatagram>,
    pub continuation: Option<ForwardFanoutContinuation>,
}

pub(crate) struct ForwardFanoutScratch<'a> {
    pub egress: Vec<DeferredEgress>,
    pub subscribers: &'a mut Vec<SessionHandle>,
}

pub(crate) struct DeferredEgressCompletion {
    pub channel: Arc<str>,
    pub subscriber: SessionKey,
    pub subscriber_generation: u64,
    pub subscriber_quic_id: u64,
    pub publisher: SessionKey,
    pub publisher_epoch: PublisherSinkEpoch,
    pub sink_media_epoch: SinkMediaEpoch,
    pub source: TrackSource,
    pub admission_timestamp: u32,
    pub admission_attempt_id: u64,
    pub activates_admission: bool,
    pub admission_required_rid: Option<Arc<str>>,
    pub delivered: bool,
}

impl ForwardFanoutPage {
    fn stopped(mut egress: Vec<DeferredEgress>, publisher_rtcp: Option<RtcpDatagram>) -> Self {
        egress.clear();
        Self {
            egress,
            publisher_rtcp,
            continuation: None,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct IngestMeta {
    pub payload_type: u8,
    pub sequence: u16,
    pub timestamp: u32,
    pub ssrc: u32,
    pub marker: bool,
    pub csrcs: RtpCsrcs,
    pub header_extension: Option<RtpOneByteHeaderExtension>,
    pub keyframe: bool,
    pub keyframe_start: bool,
}

pub struct ForwardPayloadRequest<'a> {
    pub channel: &'a Arc<str>,
    pub publisher: &'a SessionKey,
    pub source: TrackSource,
    pub meta: &'a IngestMeta,
    pub payload: EgressPayload,
    pub now: Instant,
}

pub struct ConnectToken {
    bytes: Zeroizing<Vec<u8>>,
}

impl ConnectToken {
    pub fn new(bytes: Vec<u8>) -> Self {
        assert_eq!(bytes.len(), VOICE_CONNECT_TOKEN_BYTES);
        assert!(!bytes.iter().all(|byte| *byte == 0));
        Self {
            bytes: Zeroizing::new(bytes),
        }
    }

    pub fn as_bytes(&self) -> &[u8] {
        self.bytes.as_slice()
    }

    pub fn digest(&self) -> ConnectTokenDigest {
        ConnectTokenDigest::from_validated_bytes(self.as_bytes())
    }

    pub fn into_wire_bytes(self) -> Vec<u8> {
        self.bytes.to_vec()
    }
}

impl std::fmt::Debug for ConnectToken {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("ConnectToken([REDACTED])")
    }
}

impl PartialEq for ConnectToken {
    fn eq(&self, other: &Self) -> bool {
        self.bytes == other.bytes
    }
}

impl Eq for ConnectToken {}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct ConnectTokenDigest([u8; 32]);

impl ConnectTokenDigest {
    pub fn from_bytes(bytes: &[u8]) -> Option<Self> {
        if bytes.len() != VOICE_CONNECT_TOKEN_BYTES {
            return None;
        }
        Some(Self::from_validated_bytes(bytes))
    }

    fn from_validated_bytes(bytes: &[u8]) -> Self {
        assert_eq!(bytes.len(), VOICE_CONNECT_TOKEN_BYTES);
        let hash = Sha256::digest(bytes);
        let mut digest = [0u8; 32];
        digest.copy_from_slice(&hash);
        Self(digest)
    }
}

pub type ConnectRoutes = Arc<std::sync::Mutex<HashMap<ConnectTokenDigest, u16>>>;

struct QuicTokenBinding {
    channel: Arc<str>,
    key: SessionKey,
    generation: u64,
    expires_at: Instant,
    expiry_id: u64,
}

pub(crate) struct ClaimedConnectToken {
    graph: SharedChannelGraph,
    binding: QuicTokenBinding,
}

pub struct SsrcRoute {
    channel: Arc<str>,
    graph_owner: u64,
}

pub type SsrcRoutes = Arc<std::sync::RwLock<HashMap<u32, SsrcRoute>>>;
pub type SharedChannelGraph = Arc<SharedChannelGraphState>;
pub type ChannelGraphGuard<'a> = MutexGuard<'a, ChannelGraph>;

static NEXT_SSRC_ROUTE_GRAPH_OWNER: AtomicU64 = AtomicU64::new(1);

fn next_ssrc_route_graph_owner() -> u64 {
    let owner = NEXT_SSRC_ROUTE_GRAPH_OWNER
        .try_update(AtomicOrdering::Relaxed, AtomicOrdering::Relaxed, |value| {
            value.checked_add(1)
        })
        .expect("SSRC route graph owner identifier exhausted");
    assert!(owner > 0);
    owner
}

pub struct SharedChannelGraphState {
    graph: Mutex<ChannelGraph>,
    spanned_channels: Arc<std::sync::atomic::AtomicUsize>,
    retired: std::sync::atomic::AtomicBool,
}

impl SharedChannelGraphState {
    fn new(graph: ChannelGraph) -> Self {
        Self {
            spanned_channels: Arc::clone(&graph.spanned_channels),
            graph: Mutex::new(graph),
            retired: std::sync::atomic::AtomicBool::new(false),
        }
    }

    fn retire(&self) {
        self.retired.store(true, AtomicOrdering::Release);
    }

    pub fn retired(&self) -> bool {
        self.retired.load(AtomicOrdering::Acquire)
    }

    pub fn lock(&self) -> ChannelGraphGuard<'_> {
        self.graph.lock()
    }

    pub fn lock_now(&self) -> (ChannelGraphGuard<'_>, Instant) {
        let guard = self.graph.lock();
        let now = crate::clock::now();
        (guard, now)
    }
}

pub(crate) fn ensure_publisher_sink_maintenance_pump(
    tasks: &mut TaskOwner,
    graph: SharedChannelGraph,
) {
    let mut guard = graph.lock();
    if !guard.begin_publisher_sink_maintenance_pump() {
        return;
    }
    if tasks
        .try_spawn(run_publisher_sink_maintenance_pump(Arc::clone(&graph)))
        .is_err()
    {
        guard.reject_publisher_sink_maintenance_pump_start();
    }
}

async fn run_publisher_sink_maintenance_pump(graph: SharedChannelGraph) {
    loop {
        tokio::task::yield_now().await;
        if !graph.lock().pump_publisher_sink_maintenance() {
            return;
        }
    }
}

pub struct ChannelGraph {
    channels: HashMap<Arc<str>, Channel>,
    periodic_maintenance: ChannelPeriodicMaintenanceOwner,
    publisher_sink_maintenance_channels: VecDeque<Arc<str>>,
    publisher_sink_maintenance_channels_pending: HashSet<Arc<str>>,
    publisher_sink_maintenance_pump_running: bool,
    ssrc_channel: SsrcRoutes,
    ssrc_route_graph_owner: u64,
    quic_tokens: HashMap<ConnectTokenDigest, QuicTokenBinding>,
    quic_token_expiries: BTreeMap<(Instant, u64), ConnectTokenDigest>,
    quic_tokens_by_channel: HashMap<Arc<str>, HashSet<ConnectTokenDigest>>,
    quic_tokens_by_session: HashMap<SessionKey, HashSet<ConnectTokenDigest>>,
    next_quic_token_expiry_id: u64,
    metrics: ChannelMetrics,
    events: WorkerEvents,
    voice_caps: VoiceCaps,
    egress: Arc<EgressBudget>,
    qos: Arc<SfuQos>,
    provisioned_session_capacity: ProvisionedSessionCapacity,
    spanned_channels: Arc<std::sync::atomic::AtomicUsize>,
}

struct DetachedChannel {
    channel: Channel,
    tokens: std::collections::hash_set::IntoIter<ConnectTokenDigest>,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct NackAnswer {
    pub accepted: bool,
}

impl NackAnswer {
    pub fn handled(&self) -> bool {
        self.accepted
    }
}

struct NackContext {
    publisher: SessionKey,
    subscriber_handle: SessionHandle,
    continuity_key: SessionMediaKey,
    subscriber_round_trip: Option<Duration>,
    ingress_media_ssrc: u32,
    ingress_sequences: EgressSequenceMap,
    publisher_base_ssrc: u32,
    publisher_quic: QuicHandle,
}

struct WorkerChannelResources {
    worker_index: u16,
    quic_port: u16,
    voice_caps: VoiceCaps,
    egress: Arc<EgressBudget>,
    qos: Arc<SfuQos>,
    ssrc_channel: SsrcRoutes,
    events: WorkerEvents,
    retired_metrics: RetiredWorkerMetrics,
    provisioned_session_capacity: ProvisionedSessionCapacity,
}

struct PublisherLayerWantsRefresh<'a> {
    events: &'a WorkerEvents,
    channel: &'a mut Channel,
    channel_key: &'a str,
    publisher: &'a SessionKey,
    source: TrackSource,
}

struct KnownPublisherLayerWants<'a> {
    events: &'a WorkerEvents,
    channel: &'a mut Channel,
    channel_key: &'a str,
    publisher: &'a SessionKey,
    source: TrackSource,
    active: Vec<Arc<str>>,
}

#[derive(Debug, Clone)]
pub struct RtcpDatagram {
    pub handle: QuicHandle,
    pub datagram: Bytes,
    pub lost_packets: usize,
}

pub(crate) enum KeyframeRelayDecision {
    Denied,
    Coalesced,
    Deliver(RtcpDatagram),
}

pub(crate) struct AuthorizedKeyframeRelay {
    handle: QuicHandle,
    sender_ssrc: u32,
    media_ssrc: u32,
}

impl RtcpDatagram {
    fn new(handle: QuicHandle, datagram: Bytes) -> Self {
        Self {
            handle,
            datagram,
            lost_packets: 0,
        }
    }

    fn nack(handle: QuicHandle, datagram: Bytes, lost_packets: usize) -> Self {
        assert!(lost_packets > 0);
        Self {
            handle,
            datagram,
            lost_packets,
        }
    }

    pub fn deliver(self) {
        self.handle.deliver_rtcp(self.datagram);
    }
}

struct KeyframeTarget {
    media_ssrc: u32,
    rtcp: RtcpDatagram,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct PublisherEgressParams {
    egress_ssrc: u32,
    codec: MediaCodec,
    opus_payload_type: Option<u8>,
    previous_codec: bool,
}

impl PublisherEgressParams {
    fn with_previous_codec(self, previous: Option<VideoRtpCodec>) -> Self {
        match previous {
            Some(codec) => Self {
                codec: MediaCodec::Video(codec),
                previous_codec: true,
                ..self
            },
            None => self,
        }
    }
}

struct SubscriberEgressMedia<'a> {
    payload_type: u8,
    payload: EgressPayloadView<'a>,
}

struct SubscriberEgressRequest<'a, 'b> {
    subscriber: &'b Session,
    source: TrackSource,
    publisher_codec: MediaCodec,
    payload: EgressPayloadView<'a>,
    red_primary_offset: Option<usize>,
    strip_red: bool,
}

struct EgressPacketRequest<'a, 'b> {
    downlink: &'b mut BTreeMap<SessionHandle, DownlinkEstimate>,
    continuity: &'b mut EgressContinuities,
    ceiling: u32,
    publisher: &'a Session,
    publisher_epoch: &'b PublisherSinkEpoch,
    sink_media_epoch: &'b SinkMediaEpoch,
    subscriber: &'a Session,
    subscriber_handle: SessionHandle,
    media_key: SessionMediaKey,
    source: TrackSource,
    admission: Option<PreparedVideoAdmission>,
    meta: &'b IngestMeta,
    recovery_only: bool,
    keyframe_start: bool,
    payload: EgressPayloadView<'a>,
    params: PublisherEgressParams,
    subscriber_payload_type: u8,
    now: Instant,
}
