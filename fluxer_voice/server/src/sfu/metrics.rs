// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::{AtomicU64, Ordering};

use crate::metrics::{Series, SeriesKind, slot};

pub const WORKER_SERIES: usize = 47;
pub const NODE_SERIES: usize = 20;
pub const INGRESS_DROPPED_PACKETS_TOTAL: &str = "fluxer_voice_sfu_ingress_dropped_packets_total";
pub const INGRESS_DROPPED_BYTES_TOTAL: &str = "fluxer_voice_sfu_ingress_dropped_bytes_total";
pub const KEYFRAME_STREAM_DROP_EVENTS_TOTAL: &str =
    "fluxer_voice_sfu_quic_keyframe_stream_drop_events_total";
pub const KEYFRAME_REQUEST_DROP_EVENTS_TOTAL: &str =
    "fluxer_voice_sfu_quic_keyframe_request_drop_events_total";
pub const KEYFRAME_OVERLOAD_EVENTS_TOTAL: &str =
    "fluxer_voice_sfu_quic_keyframe_overload_events_total";
pub const QUIC_MEDIA_DROPPED_PACKETS_TOTAL: &str =
    "fluxer_voice_sfu_quic_media_dropped_packets_total";
pub const QUIC_MEDIA_DROPPED_BYTES_TOTAL: &str = "fluxer_voice_sfu_quic_media_dropped_bytes_total";

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum IngressDropReason {
    Budget,
    RtxBudget,
    PaddingBudget,
    UnpermittedSource,
    Untrusted,
    UnrequestedBackup,
    PreviousCodec,
    FanoutOverload,
    KeyframeStreamRejected,
    MicBeforeAdmission,
    MicSpeakerCap,
}

impl IngressDropReason {
    pub const ALL: [Self; 11] = [
        Self::Budget,
        Self::RtxBudget,
        Self::PaddingBudget,
        Self::UnpermittedSource,
        Self::Untrusted,
        Self::UnrequestedBackup,
        Self::PreviousCodec,
        Self::FanoutOverload,
        Self::KeyframeStreamRejected,
        Self::MicBeforeAdmission,
        Self::MicSpeakerCap,
    ];

    pub const fn label(self) -> &'static str {
        match self {
            Self::Budget => "budget",
            Self::RtxBudget => "rtx_budget",
            Self::PaddingBudget => "padding_budget",
            Self::UnpermittedSource => "unpermitted_source",
            Self::Untrusted => "untrusted",
            Self::UnrequestedBackup => "unrequested_backup",
            Self::PreviousCodec => "previous_codec",
            Self::FanoutOverload => "fanout_overload",
            Self::KeyframeStreamRejected => "keyframe_stream_rejected",
            Self::MicBeforeAdmission => "mic_before_admission",
            Self::MicSpeakerCap => "mic_speaker_cap",
        }
    }

    fn slot(self) -> usize {
        slot(&Self::ALL, self)
    }
}

pub const INGRESS_DROP_REASONS: usize = IngressDropReason::ALL.len();

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum KeyframeStreamDropReason {
    ReadTimedOut,
    ReadFailed,
    Malformed,
    Unbound,
    StaleSession,
    Untrusted,
    Unpermitted,
    NotAdmitted,
    FanoutOverload,
    EgressExpired,
    EgressMissingStart,
    EgressOutOfOrder,
}

impl KeyframeStreamDropReason {
    pub const ALL: [Self; 12] = [
        Self::ReadTimedOut,
        Self::ReadFailed,
        Self::Malformed,
        Self::Unbound,
        Self::StaleSession,
        Self::Untrusted,
        Self::Unpermitted,
        Self::NotAdmitted,
        Self::FanoutOverload,
        Self::EgressExpired,
        Self::EgressMissingStart,
        Self::EgressOutOfOrder,
    ];

    pub const fn label(self) -> &'static str {
        match self {
            Self::ReadTimedOut => "read_timed_out",
            Self::ReadFailed => "read_failed",
            Self::Malformed => "malformed",
            Self::Unbound => "unbound",
            Self::StaleSession => "stale_session",
            Self::Untrusted => "untrusted",
            Self::Unpermitted => "unpermitted",
            Self::NotAdmitted => "not_admitted",
            Self::FanoutOverload => "fanout_overload",
            Self::EgressExpired => "egress_expired",
            Self::EgressMissingStart => "egress_missing_start",
            Self::EgressOutOfOrder => "egress_out_of_order",
        }
    }

    pub fn slot(self) -> usize {
        slot(&Self::ALL, self)
    }
}

pub const KEYFRAME_STREAM_DROP_REASONS: usize = KeyframeStreamDropReason::ALL.len();

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum KeyframeRequestDropReason {
    Budget,
    Unauthorised,
}

impl KeyframeRequestDropReason {
    pub const ALL: [Self; 2] = [Self::Budget, Self::Unauthorised];

    pub const fn label(self) -> &'static str {
        match self {
            Self::Budget => "budget",
            Self::Unauthorised => "unauthorised",
        }
    }

    pub fn slot(self) -> usize {
        slot(&Self::ALL, self)
    }
}

pub const KEYFRAME_REQUEST_DROP_REASONS: usize = KeyframeRequestDropReason::ALL.len();

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum KeyframeOverloadReason {
    ReadSessionSlots,
    ReadProcessSlots,
    ReadBuffer,
    ReadCopy,
    FanoutAllocation,
    AdmissionQueue,
    EgressRejected,
    AssemblyStreams,
    AssemblyBuffer,
    AssemblyBytes,
    StreamTooLong,
    WriteSessionSlots,
    WriteProcessSlots,
}

impl KeyframeOverloadReason {
    pub const ALL: [Self; 13] = [
        Self::ReadSessionSlots,
        Self::ReadProcessSlots,
        Self::ReadBuffer,
        Self::ReadCopy,
        Self::FanoutAllocation,
        Self::AdmissionQueue,
        Self::EgressRejected,
        Self::AssemblyStreams,
        Self::AssemblyBuffer,
        Self::AssemblyBytes,
        Self::StreamTooLong,
        Self::WriteSessionSlots,
        Self::WriteProcessSlots,
    ];

    pub const fn label(self) -> &'static str {
        match self {
            Self::ReadSessionSlots => "read_session_slots",
            Self::ReadProcessSlots => "read_process_slots",
            Self::ReadBuffer => "read_buffer",
            Self::ReadCopy => "read_copy",
            Self::FanoutAllocation => "fanout_allocation",
            Self::AdmissionQueue => "admission_queue",
            Self::EgressRejected => "egress_rejected",
            Self::AssemblyStreams => "assembly_streams",
            Self::AssemblyBuffer => "assembly_buffer",
            Self::AssemblyBytes => "assembly_bytes",
            Self::StreamTooLong => "stream_too_long",
            Self::WriteSessionSlots => "write_session_slots",
            Self::WriteProcessSlots => "write_process_slots",
        }
    }

    pub fn slot(self) -> usize {
        slot(&Self::ALL, self)
    }
}

pub const KEYFRAME_OVERLOAD_REASONS: usize = KeyframeOverloadReason::ALL.len();

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum QuicMediaDropReason {
    Untrusted,
    UnpermittedSource,
    PaddingBudget,
    IngressPoliced,
    FanoutOverload,
    Unbound,
    RtcpBudget,
    StaleSession,
    KeyframeReadTimedOut,
    KeyframeReadFailed,
    KeyframeNotAdmitted,
    RtcpOversize,
    SinkClosed,
    EgressContended,
    EgressStale,
    EgressQueueFull,
    EgressEvicted,
    DeferredRejected,
    EgressExpired,
    PacingExpired,
    PacingBacklog,
    WriteRevoked,
    NoKeyframeStream,
    DatagramPoolExhausted,
    EncodeFailed,
    DatagramTooLarge,
    DatagramSendFailed,
    SinkReleased,
    SessionRevoked,
    RtcpRevoked,
    KeyframeGroupRejected,
    KeyframeSuperseded,
    KeyframeMissingStart,
    KeyframeOutOfOrder,
    KeyframeExpired,
    KeyframeOverload,
    KeyframeWriteTimedOut,
    KeyframeWriteFailed,
    KeyframeWriteAbandoned,
    DatagramEvicted,
    CircuitBreaker,
    MeshRoom,
}

impl QuicMediaDropReason {
    pub const ALL: [Self; 42] = [
        Self::Untrusted,
        Self::UnpermittedSource,
        Self::PaddingBudget,
        Self::IngressPoliced,
        Self::FanoutOverload,
        Self::Unbound,
        Self::RtcpBudget,
        Self::StaleSession,
        Self::KeyframeReadTimedOut,
        Self::KeyframeReadFailed,
        Self::KeyframeNotAdmitted,
        Self::RtcpOversize,
        Self::SinkClosed,
        Self::EgressContended,
        Self::EgressStale,
        Self::EgressQueueFull,
        Self::EgressEvicted,
        Self::DeferredRejected,
        Self::EgressExpired,
        Self::PacingExpired,
        Self::PacingBacklog,
        Self::WriteRevoked,
        Self::NoKeyframeStream,
        Self::DatagramPoolExhausted,
        Self::EncodeFailed,
        Self::DatagramTooLarge,
        Self::DatagramSendFailed,
        Self::SinkReleased,
        Self::SessionRevoked,
        Self::RtcpRevoked,
        Self::KeyframeGroupRejected,
        Self::KeyframeSuperseded,
        Self::KeyframeMissingStart,
        Self::KeyframeOutOfOrder,
        Self::KeyframeExpired,
        Self::KeyframeOverload,
        Self::KeyframeWriteTimedOut,
        Self::KeyframeWriteFailed,
        Self::KeyframeWriteAbandoned,
        Self::DatagramEvicted,
        Self::CircuitBreaker,
        Self::MeshRoom,
    ];

    pub const fn label(self) -> &'static str {
        match self {
            Self::Untrusted => "untrusted",
            Self::UnpermittedSource => "unpermitted_source",
            Self::PaddingBudget => "padding_budget",
            Self::IngressPoliced => "ingress_policed",
            Self::FanoutOverload => "fanout_overload",
            Self::Unbound => "unbound",
            Self::RtcpBudget => "rtcp_budget",
            Self::StaleSession => "stale_session",
            Self::KeyframeReadTimedOut => "keyframe_read_timed_out",
            Self::KeyframeReadFailed => "keyframe_read_failed",
            Self::KeyframeNotAdmitted => "keyframe_not_admitted",
            Self::RtcpOversize => "rtcp_oversize",
            Self::SinkClosed => "sink_closed",
            Self::EgressContended => "egress_contended",
            Self::EgressStale => "egress_stale",
            Self::EgressQueueFull => "egress_queue_full",
            Self::EgressEvicted => "egress_evicted",
            Self::DeferredRejected => "deferred_rejected",
            Self::EgressExpired => "egress_expired",
            Self::PacingExpired => "pacing_expired",
            Self::PacingBacklog => "pacing_backlog",
            Self::WriteRevoked => "write_revoked",
            Self::NoKeyframeStream => "no_keyframe_stream",
            Self::DatagramPoolExhausted => "datagram_pool_exhausted",
            Self::EncodeFailed => "encode_failed",
            Self::DatagramTooLarge => "datagram_too_large",
            Self::DatagramSendFailed => "datagram_send_failed",
            Self::SinkReleased => "sink_released",
            Self::SessionRevoked => "session_revoked",
            Self::RtcpRevoked => "rtcp_revoked",
            Self::KeyframeGroupRejected => "keyframe_group_rejected",
            Self::KeyframeSuperseded => "keyframe_superseded",
            Self::KeyframeMissingStart => "keyframe_missing_start",
            Self::KeyframeOutOfOrder => "keyframe_out_of_order",
            Self::KeyframeExpired => "keyframe_expired",
            Self::KeyframeOverload => "keyframe_overload",
            Self::KeyframeWriteTimedOut => "keyframe_write_timed_out",
            Self::KeyframeWriteFailed => "keyframe_write_failed",
            Self::KeyframeWriteAbandoned => "keyframe_write_abandoned",
            Self::DatagramEvicted => "datagram_evicted",
            Self::CircuitBreaker => "circuit_breaker",
            Self::MeshRoom => "mesh_room",
        }
    }

    pub fn slot(self) -> usize {
        slot(&Self::ALL, self)
    }
}

pub const QUIC_MEDIA_DROP_REASONS: usize = QuicMediaDropReason::ALL.len();

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct QuicMediaDrops {
    packets: [u64; QUIC_MEDIA_DROP_REASONS],
    bytes: [u64; QUIC_MEDIA_DROP_REASONS],
}

impl Default for QuicMediaDrops {
    fn default() -> Self {
        Self {
            packets: [0; QUIC_MEDIA_DROP_REASONS],
            bytes: [0; QUIC_MEDIA_DROP_REASONS],
        }
    }
}

impl QuicMediaDrops {
    pub fn get(&self, reason: QuicMediaDropReason) -> (u64, u64) {
        let slot = reason.slot();
        (self.packets[slot], self.bytes[slot])
    }

    pub fn packets_total(&self) -> u64 {
        self.packets.iter().fold(0u64, |total, packets| {
            total
                .checked_add(*packets)
                .expect("voice worker media drop total fits u64")
        })
    }
}

#[derive(Debug)]
struct QuicMediaDropCounters {
    packets: [AtomicU64; QUIC_MEDIA_DROP_REASONS],
    bytes: [AtomicU64; QUIC_MEDIA_DROP_REASONS],
}

impl Default for QuicMediaDropCounters {
    fn default() -> Self {
        Self {
            packets: std::array::from_fn(|_| AtomicU64::new(0)),
            bytes: std::array::from_fn(|_| AtomicU64::new(0)),
        }
    }
}

impl QuicMediaDropCounters {
    fn record(&self, reason: QuicMediaDropReason, packets: u64, bytes: u64) {
        let slot = reason.slot();
        add_atomic_counter(&self.packets[slot], packets);
        add_atomic_counter(&self.bytes[slot], bytes);
    }

    fn snapshot(&self) -> QuicMediaDrops {
        QuicMediaDrops {
            packets: std::array::from_fn(|slot| self.packets[slot].load(Ordering::Relaxed)),
            bytes: std::array::from_fn(|slot| self.bytes[slot].load(Ordering::Relaxed)),
        }
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct WorkerMetrics {
    pub worker_index: u16,
    endpoint_port: u16,
    pub channels: u32,
    pub sessions: u32,
    ingress_dropped_bytes: [u64; INGRESS_DROP_REASONS],
    ingress_dropped_packets: [u64; INGRESS_DROP_REASONS],
    pub quic_media_ingress_packets: u64,
    pub quic_media_ingress_bytes: u64,
    pub quic_media_egress_packets: u64,
    pub quic_media_egress_bytes: u64,
    quic_media_drops: QuicMediaDrops,
    pub quic_media_egress_queue_depth: u64,
    pub quic_malformed_datagrams: u64,
    pub quic_unknown_datagrams: u64,
    pub quic_unknown_ssrc_packets: u64,
    pub quic_rtp_kind_mismatch_packets: u64,
    pub quic_rtcp_oversize_packets: u64,
    pub quic_stale_egress_packets: u64,
    pub quic_transport_cc_unsent_packets: u64,
    pub quic_downlink_probe_packets: u64,
    pub quic_downlink_probe_bytes: u64,
    quic_keyframe_request_drop_events: [u64; KEYFRAME_REQUEST_DROP_REASONS],
    quic_keyframe_stream_drop_events: [u64; KEYFRAME_STREAM_DROP_REASONS],
    quic_keyframe_overload_events: [u64; KEYFRAME_OVERLOAD_REASONS],
    pub quic_fanout_overload_events: u64,
    pub quic_active_connections: u64,
    pub quic_transport_stats_samples: u64,
    pub quic_path_rtt_micros: u64,
    pub quic_path_cwnd_bytes: u64,
    pub quic_path_current_mtu_bytes: u64,
    pub quic_path_lost_packets: u64,
    pub quic_path_lost_bytes: u64,
    pub quic_path_congestion_events: u64,
    pub quic_path_black_holes: u64,
    pub quic_path_plpmtud_probes: u64,
    pub quic_path_lost_plpmtud_probes: u64,
    pub video_keyframe_demand_events: u64,
    pub rtx_packets: u64,
    pub rtx_ambiguous_packets: u64,
    pub rtx_dropped_packets: u64,
    pub rtcp_feedback_keyframe_packets: u64,
    pub rtcp_feedback_nack_packets: u64,
    pub rtcp_feedback_remb_packets: u64,
    pub rtcp_feedback_loss_packets: u64,
    pub rtcp_feedback_twcc_packets: u64,
    pub rtcp_feedback_ltr_ack_packets: u64,
    pub rtcp_feedback_drop_events: u64,
    pub publisher_nack_packets: u64,
    pub publisher_nack_lost_packets: u64,
    pub publisher_recovery_keyframe_requests: u64,
    pub egress_codec_mapping_drop_events: u64,
    pub unrequested_backup_drop_events: u64,
    pub previous_codec_drop_events: u64,
    pub audio_forward_capped_events: u64,
    pub worker_events_dropped: u64,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct NodeMetrics {
    pub quic_socket_receive_buffer_bytes: u64,
    pub quic_socket_send_buffer_bytes: u64,
    pub quic_handshake_attempts: u64,
    pub quic_retry_responses: u64,
    pub quic_admission_refused: u64,
    pub quic_handshake_failures: u64,
    pub quic_handshake_timeouts: u64,
    pub quic_webtransport_rejects: u64,
    pub quic_auth_failures: u64,
    pub quic_auth_timeouts: u64,
    pub quic_admission_successes: u64,
    pub quic_established_session_capacity: u64,
    pub quic_established_sessions: u64,
    pub quic_established_session_overloads: u64,
    pub quic_established_session_handoff_failures: u64,
    pub quic_established_session_handoff_overloads: u64,
    pub channel_assignments: u64,
    pub channel_assignments_provisioning: u64,
    pub channel_assignments_materialized: u64,
    pub channel_assignments_outcome_unknown: u64,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct QuicMetricsSnapshot {
    pub media_ingress_packets: u64,
    pub media_ingress_bytes: u64,
    pub media_egress_packets: u64,
    pub media_egress_bytes: u64,
    pub media_drops: QuicMediaDrops,
    pub media_egress_queue_depth: u64,
    pub malformed_datagrams: u64,
    pub unknown_datagrams: u64,
    pub unknown_ssrc_packets: u64,
    pub rtp_kind_mismatch_packets: u64,
    pub rtcp_oversize_packets: u64,
    pub stale_egress_packets: u64,
    pub transport_cc_unsent_packets: u64,
    pub downlink_probe_packets: u64,
    pub downlink_probe_bytes: u64,
    pub keyframe_request_drop_events: [u64; KEYFRAME_REQUEST_DROP_REASONS],
    pub keyframe_stream_drop_events: [u64; KEYFRAME_STREAM_DROP_REASONS],
    pub keyframe_overload_events: [u64; KEYFRAME_OVERLOAD_REASONS],
    pub fanout_overload_events: u64,
    pub active_connections: u64,
    pub transport_stats_samples: u64,
    pub path_rtt_micros: u64,
    pub path_cwnd_bytes: u64,
    pub path_current_mtu_bytes: u64,
    pub path_lost_packets: u64,
    pub path_lost_bytes: u64,
    pub path_congestion_events: u64,
    pub path_black_holes: u64,
    pub path_plpmtud_probes: u64,
    pub path_lost_plpmtud_probes: u64,
}

#[derive(Debug, Clone, Copy, Default)]
pub struct QuicConnectionStatsTracker {
    sampled: bool,
    rtt_micros: u64,
    cwnd_bytes: u64,
    current_mtu: u64,
    lost_packets: u64,
    lost_bytes: u64,
    congestion_events: u64,
    black_holes: u64,
    plpmtud_probes: u64,
    lost_plpmtud_probes: u64,
}

#[derive(Debug, Default)]
struct QuicPathGauges {
    active_connections: u64,
    rtt_micros_total: u64,
    cwnd_bytes_total: u64,
    current_mtu_total: u64,
}

#[derive(Debug, Default)]
pub struct QuicMetrics {
    media_ingress_packets: AtomicU64,
    media_ingress_bytes: AtomicU64,
    media_egress_packets: AtomicU64,
    media_egress_bytes: AtomicU64,
    media_drops: QuicMediaDropCounters,
    malformed_datagrams: AtomicU64,
    unknown_datagrams: AtomicU64,
    unknown_ssrc_packets: AtomicU64,
    rtp_kind_mismatch_packets: AtomicU64,
    rtcp_oversize_packets: AtomicU64,
    stale_egress_packets: AtomicU64,
    transport_cc_unsent_packets: AtomicU64,
    downlink_probe_packets: AtomicU64,
    downlink_probe_bytes: AtomicU64,
    keyframe_request_drop_events: [AtomicU64; KEYFRAME_REQUEST_DROP_REASONS],
    keyframe_stream_drop_events: [AtomicU64; KEYFRAME_STREAM_DROP_REASONS],
    keyframe_overload_events: [AtomicU64; KEYFRAME_OVERLOAD_REASONS],
    fanout_overload_events: AtomicU64,
    path_gauges: std::sync::Mutex<QuicPathGauges>,
    transport_stats_samples: AtomicU64,
    path_lost_packets: AtomicU64,
    path_lost_bytes: AtomicU64,
    path_congestion_events: AtomicU64,
    path_black_holes: AtomicU64,
    path_plpmtud_probes: AtomicU64,
    path_lost_plpmtud_probes: AtomicU64,
}

fn add_metric(metric: &mut u64, delta: u64) {
    *metric = metric
        .checked_add(delta)
        .expect("voice worker metric counter fits u64");
}

pub(crate) fn add_atomic_counter(metric: &AtomicU64, delta: u64) {
    metric
        .try_update(Ordering::Relaxed, Ordering::Relaxed, |value| {
            value.checked_add(delta)
        })
        .expect("voice worker atomic metric counter fits u64");
}

impl WorkerMetrics {
    pub fn series(&self) -> [Series; WORKER_SERIES] {
        let Self {
            worker_index: _,
            endpoint_port: _,
            channels,
            sessions,
            ingress_dropped_bytes: _,
            ingress_dropped_packets: _,
            quic_media_ingress_packets,
            quic_media_ingress_bytes,
            quic_media_egress_packets,
            quic_media_egress_bytes,
            quic_media_drops: _,
            quic_media_egress_queue_depth,
            quic_malformed_datagrams,
            quic_unknown_datagrams,
            quic_unknown_ssrc_packets,
            quic_rtp_kind_mismatch_packets,
            quic_rtcp_oversize_packets,
            quic_stale_egress_packets,
            quic_transport_cc_unsent_packets,
            quic_downlink_probe_packets,
            quic_downlink_probe_bytes,
            quic_keyframe_request_drop_events: _,
            quic_keyframe_stream_drop_events: _,
            quic_keyframe_overload_events: _,
            quic_fanout_overload_events,
            quic_active_connections,
            quic_transport_stats_samples,
            quic_path_rtt_micros,
            quic_path_cwnd_bytes,
            quic_path_current_mtu_bytes,
            quic_path_lost_packets,
            quic_path_lost_bytes,
            quic_path_congestion_events,
            quic_path_black_holes,
            quic_path_plpmtud_probes,
            quic_path_lost_plpmtud_probes,
            video_keyframe_demand_events,
            rtx_packets,
            rtx_ambiguous_packets,
            rtx_dropped_packets,
            rtcp_feedback_keyframe_packets,
            rtcp_feedback_nack_packets,
            rtcp_feedback_remb_packets,
            rtcp_feedback_loss_packets,
            rtcp_feedback_twcc_packets,
            rtcp_feedback_ltr_ack_packets,
            rtcp_feedback_drop_events,
            publisher_nack_packets,
            publisher_nack_lost_packets,
            publisher_recovery_keyframe_requests,
            egress_codec_mapping_drop_events,
            unrequested_backup_drop_events,
            previous_codec_drop_events,
            audio_forward_capped_events,
            worker_events_dropped,
        } = *self;
        [
            Series {
                name: "fluxer_voice_sfu_channels",
                kind: SeriesKind::Gauge,
                value: u64::from(channels),
            },
            Series {
                name: "fluxer_voice_sfu_sessions",
                kind: SeriesKind::Gauge,
                value: u64::from(sessions),
            },
            Series {
                name: "fluxer_voice_sfu_quic_media_ingress_packets_total",
                kind: SeriesKind::Counter,
                value: quic_media_ingress_packets,
            },
            Series {
                name: "fluxer_voice_sfu_quic_media_ingress_bytes_total",
                kind: SeriesKind::Counter,
                value: quic_media_ingress_bytes,
            },
            Series {
                name: "fluxer_voice_sfu_quic_media_egress_packets_total",
                kind: SeriesKind::Counter,
                value: quic_media_egress_packets,
            },
            Series {
                name: "fluxer_voice_sfu_quic_media_egress_bytes_total",
                kind: SeriesKind::Counter,
                value: quic_media_egress_bytes,
            },
            Series {
                name: "fluxer_voice_sfu_quic_media_egress_queue_depth",
                kind: SeriesKind::Gauge,
                value: quic_media_egress_queue_depth,
            },
            Series {
                name: "fluxer_voice_sfu_quic_malformed_datagrams_total",
                kind: SeriesKind::Counter,
                value: quic_malformed_datagrams,
            },
            Series {
                name: "fluxer_voice_sfu_quic_unknown_datagrams_total",
                kind: SeriesKind::Counter,
                value: quic_unknown_datagrams,
            },
            Series {
                name: "fluxer_voice_sfu_quic_unknown_ssrc_packets_total",
                kind: SeriesKind::Counter,
                value: quic_unknown_ssrc_packets,
            },
            Series {
                name: "fluxer_voice_sfu_quic_rtp_kind_mismatch_packets_total",
                kind: SeriesKind::Counter,
                value: quic_rtp_kind_mismatch_packets,
            },
            Series {
                name: "fluxer_voice_sfu_quic_rtcp_oversize_packets_total",
                kind: SeriesKind::Counter,
                value: quic_rtcp_oversize_packets,
            },
            Series {
                name: "fluxer_voice_sfu_quic_stale_egress_packets_total",
                kind: SeriesKind::Counter,
                value: quic_stale_egress_packets,
            },
            Series {
                name: "fluxer_voice_sfu_quic_transport_cc_unsent_packets_total",
                kind: SeriesKind::Counter,
                value: quic_transport_cc_unsent_packets,
            },
            Series {
                name: "fluxer_voice_sfu_quic_downlink_probe_packets_total",
                kind: SeriesKind::Counter,
                value: quic_downlink_probe_packets,
            },
            Series {
                name: "fluxer_voice_sfu_quic_downlink_probe_bytes_total",
                kind: SeriesKind::Counter,
                value: quic_downlink_probe_bytes,
            },
            Series {
                name: "fluxer_voice_sfu_quic_fanout_overload_events_total",
                kind: SeriesKind::Counter,
                value: quic_fanout_overload_events,
            },
            Series {
                name: "fluxer_voice_sfu_quic_active_connections",
                kind: SeriesKind::Gauge,
                value: quic_active_connections,
            },
            Series {
                name: "fluxer_voice_sfu_quic_transport_stats_samples_total",
                kind: SeriesKind::Counter,
                value: quic_transport_stats_samples,
            },
            Series {
                name: "fluxer_voice_sfu_quic_path_rtt_micros",
                kind: SeriesKind::ConnectionMean,
                value: quic_path_rtt_micros,
            },
            Series {
                name: "fluxer_voice_sfu_quic_path_cwnd_bytes",
                kind: SeriesKind::ConnectionMean,
                value: quic_path_cwnd_bytes,
            },
            Series {
                name: "fluxer_voice_sfu_quic_path_current_mtu_bytes",
                kind: SeriesKind::ConnectionMean,
                value: quic_path_current_mtu_bytes,
            },
            Series {
                name: "fluxer_voice_sfu_quic_path_lost_packets_total",
                kind: SeriesKind::Counter,
                value: quic_path_lost_packets,
            },
            Series {
                name: "fluxer_voice_sfu_quic_path_lost_bytes_total",
                kind: SeriesKind::Counter,
                value: quic_path_lost_bytes,
            },
            Series {
                name: "fluxer_voice_sfu_quic_path_congestion_events_total",
                kind: SeriesKind::Counter,
                value: quic_path_congestion_events,
            },
            Series {
                name: "fluxer_voice_sfu_quic_path_black_holes_total",
                kind: SeriesKind::Counter,
                value: quic_path_black_holes,
            },
            Series {
                name: "fluxer_voice_sfu_quic_path_plpmtud_probes_total",
                kind: SeriesKind::Counter,
                value: quic_path_plpmtud_probes,
            },
            Series {
                name: "fluxer_voice_sfu_quic_path_lost_plpmtud_probes_total",
                kind: SeriesKind::Counter,
                value: quic_path_lost_plpmtud_probes,
            },
            Series {
                name: "fluxer_voice_sfu_video_keyframe_demand_events_total",
                kind: SeriesKind::Counter,
                value: video_keyframe_demand_events,
            },
            Series {
                name: "fluxer_voice_sfu_rtx_packets_total",
                kind: SeriesKind::Counter,
                value: rtx_packets,
            },
            Series {
                name: "fluxer_voice_sfu_rtx_ambiguous_packets_total",
                kind: SeriesKind::Counter,
                value: rtx_ambiguous_packets,
            },
            Series {
                name: "fluxer_voice_sfu_rtx_dropped_packets_total",
                kind: SeriesKind::Counter,
                value: rtx_dropped_packets,
            },
            Series {
                name: "fluxer_voice_sfu_rtcp_feedback_keyframe_packets_total",
                kind: SeriesKind::Counter,
                value: rtcp_feedback_keyframe_packets,
            },
            Series {
                name: "fluxer_voice_sfu_rtcp_feedback_nack_packets_total",
                kind: SeriesKind::Counter,
                value: rtcp_feedback_nack_packets,
            },
            Series {
                name: "fluxer_voice_sfu_rtcp_feedback_remb_packets_total",
                kind: SeriesKind::Counter,
                value: rtcp_feedback_remb_packets,
            },
            Series {
                name: "fluxer_voice_sfu_rtcp_feedback_loss_packets_total",
                kind: SeriesKind::Counter,
                value: rtcp_feedback_loss_packets,
            },
            Series {
                name: "fluxer_voice_sfu_rtcp_feedback_twcc_packets_total",
                kind: SeriesKind::Counter,
                value: rtcp_feedback_twcc_packets,
            },
            Series {
                name: "fluxer_voice_sfu_rtcp_feedback_ltr_ack_packets_total",
                kind: SeriesKind::Counter,
                value: rtcp_feedback_ltr_ack_packets,
            },
            Series {
                name: "fluxer_voice_sfu_rtcp_feedback_drop_events_total",
                kind: SeriesKind::Counter,
                value: rtcp_feedback_drop_events,
            },
            Series {
                name: "fluxer_voice_sfu_publisher_nack_packets_total",
                kind: SeriesKind::Counter,
                value: publisher_nack_packets,
            },
            Series {
                name: "fluxer_voice_sfu_publisher_nack_lost_packets_total",
                kind: SeriesKind::Counter,
                value: publisher_nack_lost_packets,
            },
            Series {
                name: "fluxer_voice_sfu_publisher_recovery_keyframe_requests_total",
                kind: SeriesKind::Counter,
                value: publisher_recovery_keyframe_requests,
            },
            Series {
                name: "fluxer_voice_sfu_egress_codec_mapping_drop_events_total",
                kind: SeriesKind::Counter,
                value: egress_codec_mapping_drop_events,
            },
            Series {
                name: "fluxer_voice_sfu_unrequested_backup_drop_events_total",
                kind: SeriesKind::Counter,
                value: unrequested_backup_drop_events,
            },
            Series {
                name: "fluxer_voice_sfu_previous_codec_drop_events_total",
                kind: SeriesKind::Counter,
                value: previous_codec_drop_events,
            },
            Series {
                name: "fluxer_voice_audio_forward_capped_total",
                kind: SeriesKind::Counter,
                value: audio_forward_capped_events,
            },
            Series {
                name: "fluxer_voice_sfu_worker_events_dropped_total",
                kind: SeriesKind::Counter,
                value: worker_events_dropped,
            },
        ]
    }

    pub fn new(worker_index: u16, quic_port: u16) -> Self {
        Self {
            worker_index,
            endpoint_port: quic_port,
            ..Default::default()
        }
    }

    pub fn accumulate_channel(&mut self, channel: Self) {
        assert_eq!(self.worker_index, channel.worker_index);
        assert_eq!(self.endpoint_port, channel.endpoint_port);
        self.channels = self
            .channels
            .checked_add(channel.channels)
            .expect("voice worker channel gauge aggregation fits u32");
        self.sessions = self
            .sessions
            .checked_add(channel.sessions)
            .expect("voice worker session gauge aggregation fits u32");
        self.quic_media_egress_queue_depth = self
            .quic_media_egress_queue_depth
            .checked_add(channel.quic_media_egress_queue_depth)
            .expect("voice worker QUIC queue gauge aggregation fits u64");
        self.accumulate_channel_counters(channel);
    }

    pub fn accumulate_retired_channel(&mut self, channel: Self) {
        assert_eq!(channel.channels, 0);
        assert_eq!(channel.sessions, 0);
        assert_eq!(channel.quic_media_egress_queue_depth, 0);
        assert_eq!(self.worker_index, channel.worker_index);
        assert_eq!(self.endpoint_port, channel.endpoint_port);
        self.accumulate_channel_counters(channel);
    }

    pub fn assert_identity(&self, worker_index: u16, endpoint_port: u16) {
        assert_eq!(self.worker_index, worker_index);
        assert_eq!(self.endpoint_port, endpoint_port);
    }

    fn accumulate_channel_counters(&mut self, channel: Self) {
        let Self {
            worker_index: _,
            endpoint_port: _,
            channels: _,
            sessions: _,
            ingress_dropped_bytes,
            ingress_dropped_packets,
            quic_media_ingress_packets: _,
            quic_media_ingress_bytes: _,
            quic_media_egress_packets: _,
            quic_media_egress_bytes: _,
            quic_media_drops: _,
            quic_media_egress_queue_depth: _,
            quic_malformed_datagrams: _,
            quic_unknown_datagrams: _,
            quic_unknown_ssrc_packets: _,
            quic_rtp_kind_mismatch_packets: _,
            quic_rtcp_oversize_packets: _,
            quic_stale_egress_packets: _,
            quic_transport_cc_unsent_packets: _,
            quic_downlink_probe_packets: _,
            quic_downlink_probe_bytes: _,
            quic_keyframe_request_drop_events: _,
            quic_keyframe_stream_drop_events: _,
            quic_keyframe_overload_events: _,
            quic_fanout_overload_events: _,
            quic_active_connections: _,
            quic_transport_stats_samples: _,
            quic_path_rtt_micros: _,
            quic_path_cwnd_bytes: _,
            quic_path_current_mtu_bytes: _,
            quic_path_lost_packets: _,
            quic_path_lost_bytes: _,
            quic_path_congestion_events: _,
            quic_path_black_holes: _,
            quic_path_plpmtud_probes: _,
            quic_path_lost_plpmtud_probes: _,
            video_keyframe_demand_events,
            rtx_packets,
            rtx_ambiguous_packets,
            rtx_dropped_packets,
            rtcp_feedback_keyframe_packets,
            rtcp_feedback_nack_packets,
            rtcp_feedback_remb_packets,
            rtcp_feedback_loss_packets,
            rtcp_feedback_twcc_packets,
            rtcp_feedback_ltr_ack_packets,
            rtcp_feedback_drop_events,
            publisher_nack_packets,
            publisher_nack_lost_packets,
            publisher_recovery_keyframe_requests,
            egress_codec_mapping_drop_events,
            unrequested_backup_drop_events,
            previous_codec_drop_events,
            audio_forward_capped_events,
            worker_events_dropped: _,
        } = channel;
        macro_rules! sum {
            ($($field:ident),+ $(,)?) => {
                $(self.$field = self.$field.checked_add($field).expect(concat!(
                    "voice worker metric aggregation fits u64: ",
                    stringify!($field),
                ));)+
            };
        }
        for (total, added) in self
            .ingress_dropped_bytes
            .iter_mut()
            .chain(self.ingress_dropped_packets.iter_mut())
            .zip(ingress_dropped_bytes.iter().chain(&ingress_dropped_packets))
        {
            *total = total
                .checked_add(*added)
                .expect("voice worker ingress drop aggregation fits u64");
        }
        sum!(
            video_keyframe_demand_events,
            rtx_packets,
            rtx_ambiguous_packets,
            rtx_dropped_packets,
            rtcp_feedback_keyframe_packets,
            rtcp_feedback_nack_packets,
            rtcp_feedback_remb_packets,
            rtcp_feedback_loss_packets,
            rtcp_feedback_twcc_packets,
            rtcp_feedback_ltr_ack_packets,
            rtcp_feedback_drop_events,
            publisher_nack_packets,
            publisher_nack_lost_packets,
            publisher_recovery_keyframe_requests,
            egress_codec_mapping_drop_events,
            unrequested_backup_drop_events,
            previous_codec_drop_events,
            audio_forward_capped_events,
        );
    }

    pub fn record_ingress_drop(&mut self, reason: IngressDropReason, bytes: u64) {
        let slot = reason.slot();
        add_metric(&mut self.ingress_dropped_packets[slot], 1);
        add_metric(&mut self.ingress_dropped_bytes[slot], bytes);
        assert!(self.ingress_dropped_packets[slot] >= 1);
        assert!(self.ingress_dropped_bytes[slot] >= bytes);
    }

    pub fn ingress_dropped_packets(&self) -> u64 {
        self.ingress_dropped_packets
            .iter()
            .fold(0u64, |total, packets| {
                total
                    .checked_add(*packets)
                    .expect("voice worker ingress drop total fits u64")
            })
    }

    pub fn ingress_drops(&self, reason: IngressDropReason) -> (u64, u64) {
        let slot = reason.slot();
        (
            self.ingress_dropped_packets[slot],
            self.ingress_dropped_bytes[slot],
        )
    }

    pub fn keyframe_stream_drops(&self, reason: KeyframeStreamDropReason) -> u64 {
        self.quic_keyframe_stream_drop_events[reason.slot()]
    }

    pub fn keyframe_request_drops(&self, reason: KeyframeRequestDropReason) -> u64 {
        self.quic_keyframe_request_drop_events[reason.slot()]
    }

    pub fn keyframe_overloads(&self, reason: KeyframeOverloadReason) -> u64 {
        self.quic_keyframe_overload_events[reason.slot()]
    }

    pub fn quic_media_drops(&self, reason: QuicMediaDropReason) -> (u64, u64) {
        self.quic_media_drops.get(reason)
    }

    pub fn record_rtx_packet(&mut self) {
        add_metric(&mut self.rtx_packets, 1);
    }

    pub fn record_rtx_ambiguous(&mut self) {
        add_metric(&mut self.rtx_ambiguous_packets, 1);
        self.record_rtx_drop();
    }

    pub fn record_rtx_drop(&mut self) {
        add_metric(&mut self.rtx_dropped_packets, 1);
    }

    pub fn record_rtcp_keyframe_feedback(&mut self) {
        add_metric(&mut self.rtcp_feedback_keyframe_packets, 1);
    }

    pub fn record_rtcp_nack_feedback(&mut self) {
        add_metric(&mut self.rtcp_feedback_nack_packets, 1);
    }

    pub fn record_rtcp_remb_feedback(&mut self) {
        add_metric(&mut self.rtcp_feedback_remb_packets, 1);
    }

    pub fn record_rtcp_loss_feedback(&mut self) {
        add_metric(&mut self.rtcp_feedback_loss_packets, 1);
    }

    pub fn record_rtcp_twcc_feedback(&mut self) {
        add_metric(&mut self.rtcp_feedback_twcc_packets, 1);
    }

    pub fn record_rtcp_ltr_ack_feedback(&mut self) {
        add_metric(&mut self.rtcp_feedback_ltr_ack_packets, 1);
    }

    pub fn record_rtcp_feedback_drop(&mut self) {
        add_metric(&mut self.rtcp_feedback_drop_events, 1);
    }

    pub fn record_publisher_nack(&mut self, lost_packets: usize) {
        assert!(lost_packets > 0);
        add_metric(&mut self.publisher_nack_packets, 1);
        let lost_packets =
            u64::try_from(lost_packets).expect("bounded publisher NACK packet count fits u64");
        add_metric(&mut self.publisher_nack_lost_packets, lost_packets);
    }

    pub fn record_publisher_recovery_keyframe_request(&mut self) {
        add_metric(&mut self.publisher_recovery_keyframe_requests, 1);
    }

    pub fn record_codec_mapping_drop(&mut self) {
        add_metric(&mut self.egress_codec_mapping_drop_events, 1);
    }

    pub fn record_unrequested_backup_drop(&mut self) {
        add_metric(&mut self.unrequested_backup_drop_events, 1);
    }

    pub fn record_previous_codec_drop(&mut self) {
        add_metric(&mut self.previous_codec_drop_events, 1);
    }

    pub fn record_audio_forward_capped(&mut self) {
        add_metric(&mut self.audio_forward_capped_events, 1);
    }

    pub fn record_worker_events_dropped(&mut self, dropped: u64) {
        assert!(dropped >= self.worker_events_dropped);
        self.worker_events_dropped = dropped;
    }

    pub fn set_occupancy(&mut self, channels: u32, sessions: u32) {
        self.channels = channels;
        self.sessions = sessions;
    }

    pub fn set_quic_egress_queue_depth(&mut self, depth: u64) {
        self.quic_media_egress_queue_depth = depth;
    }

    pub fn set_quic(&mut self, snapshot: QuicMetricsSnapshot) {
        let QuicMetricsSnapshot {
            media_ingress_packets,
            media_ingress_bytes,
            media_egress_packets,
            media_egress_bytes,
            media_drops,
            media_egress_queue_depth,
            malformed_datagrams,
            unknown_datagrams,
            unknown_ssrc_packets,
            rtp_kind_mismatch_packets,
            rtcp_oversize_packets,
            stale_egress_packets,
            transport_cc_unsent_packets,
            downlink_probe_packets,
            downlink_probe_bytes,
            keyframe_request_drop_events,
            keyframe_stream_drop_events,
            keyframe_overload_events,
            fanout_overload_events,
            active_connections,
            transport_stats_samples,
            path_rtt_micros,
            path_cwnd_bytes,
            path_current_mtu_bytes,
            path_lost_packets,
            path_lost_bytes,
            path_congestion_events,
            path_black_holes,
            path_plpmtud_probes,
            path_lost_plpmtud_probes,
        } = snapshot;
        self.quic_media_ingress_packets = media_ingress_packets;
        self.quic_media_ingress_bytes = media_ingress_bytes;
        self.quic_media_egress_packets = media_egress_packets;
        self.quic_media_egress_bytes = media_egress_bytes;
        self.quic_media_drops = media_drops;
        self.quic_media_egress_queue_depth = media_egress_queue_depth;
        self.quic_malformed_datagrams = malformed_datagrams;
        self.quic_unknown_datagrams = unknown_datagrams;
        self.quic_unknown_ssrc_packets = unknown_ssrc_packets;
        self.quic_rtp_kind_mismatch_packets = rtp_kind_mismatch_packets;
        self.quic_rtcp_oversize_packets = rtcp_oversize_packets;
        self.quic_stale_egress_packets = stale_egress_packets;
        self.quic_transport_cc_unsent_packets = transport_cc_unsent_packets;
        self.quic_downlink_probe_packets = downlink_probe_packets;
        self.quic_downlink_probe_bytes = downlink_probe_bytes;
        self.quic_keyframe_request_drop_events = keyframe_request_drop_events;
        self.quic_keyframe_stream_drop_events = keyframe_stream_drop_events;
        self.quic_keyframe_overload_events = keyframe_overload_events;
        self.quic_fanout_overload_events = fanout_overload_events;
        self.quic_active_connections = active_connections;
        self.quic_transport_stats_samples = transport_stats_samples;
        self.quic_path_rtt_micros = path_rtt_micros;
        self.quic_path_cwnd_bytes = path_cwnd_bytes;
        self.quic_path_current_mtu_bytes = path_current_mtu_bytes;
        self.quic_path_lost_packets = path_lost_packets;
        self.quic_path_lost_bytes = path_lost_bytes;
        self.quic_path_congestion_events = path_congestion_events;
        self.quic_path_black_holes = path_black_holes;
        self.quic_path_plpmtud_probes = path_plpmtud_probes;
        self.quic_path_lost_plpmtud_probes = path_lost_plpmtud_probes;
    }
}

impl NodeMetrics {
    pub fn series(&self) -> [Series; NODE_SERIES] {
        let Self {
            quic_socket_receive_buffer_bytes,
            quic_socket_send_buffer_bytes,
            quic_handshake_attempts,
            quic_retry_responses,
            quic_admission_refused,
            quic_handshake_failures,
            quic_handshake_timeouts,
            quic_webtransport_rejects,
            quic_auth_failures,
            quic_auth_timeouts,
            quic_admission_successes,
            quic_established_session_capacity,
            quic_established_sessions,
            quic_established_session_overloads,
            quic_established_session_handoff_failures,
            quic_established_session_handoff_overloads,
            channel_assignments,
            channel_assignments_provisioning,
            channel_assignments_materialized,
            channel_assignments_outcome_unknown,
        } = *self;
        [
            Series {
                name: "fluxer_voice_sfu_quic_socket_receive_buffer_bytes",
                kind: SeriesKind::Gauge,
                value: quic_socket_receive_buffer_bytes,
            },
            Series {
                name: "fluxer_voice_sfu_quic_socket_send_buffer_bytes",
                kind: SeriesKind::Gauge,
                value: quic_socket_send_buffer_bytes,
            },
            Series {
                name: "fluxer_voice_sfu_quic_handshake_attempts_total",
                kind: SeriesKind::Counter,
                value: quic_handshake_attempts,
            },
            Series {
                name: "fluxer_voice_sfu_quic_retry_responses_total",
                kind: SeriesKind::Counter,
                value: quic_retry_responses,
            },
            Series {
                name: "fluxer_voice_sfu_quic_admission_refused_total",
                kind: SeriesKind::Counter,
                value: quic_admission_refused,
            },
            Series {
                name: "fluxer_voice_sfu_quic_handshake_failures_total",
                kind: SeriesKind::Counter,
                value: quic_handshake_failures,
            },
            Series {
                name: "fluxer_voice_sfu_quic_handshake_timeouts_total",
                kind: SeriesKind::Counter,
                value: quic_handshake_timeouts,
            },
            Series {
                name: "fluxer_voice_sfu_quic_webtransport_rejects_total",
                kind: SeriesKind::Counter,
                value: quic_webtransport_rejects,
            },
            Series {
                name: "fluxer_voice_sfu_quic_auth_failures_total",
                kind: SeriesKind::Counter,
                value: quic_auth_failures,
            },
            Series {
                name: "fluxer_voice_sfu_quic_auth_timeouts_total",
                kind: SeriesKind::Counter,
                value: quic_auth_timeouts,
            },
            Series {
                name: "fluxer_voice_sfu_quic_admission_successes_total",
                kind: SeriesKind::Counter,
                value: quic_admission_successes,
            },
            Series {
                name: "fluxer_voice_sfu_quic_established_session_capacity",
                kind: SeriesKind::Gauge,
                value: quic_established_session_capacity,
            },
            Series {
                name: "fluxer_voice_sfu_quic_established_sessions",
                kind: SeriesKind::Gauge,
                value: quic_established_sessions,
            },
            Series {
                name: "fluxer_voice_sfu_quic_established_session_overloads_total",
                kind: SeriesKind::Counter,
                value: quic_established_session_overloads,
            },
            Series {
                name: "fluxer_voice_sfu_quic_established_session_handoff_failures_total",
                kind: SeriesKind::Counter,
                value: quic_established_session_handoff_failures,
            },
            Series {
                name: "fluxer_voice_sfu_quic_established_session_handoff_overloads_total",
                kind: SeriesKind::Counter,
                value: quic_established_session_handoff_overloads,
            },
            Series {
                name: "fluxer_voice_sfu_channel_assignments",
                kind: SeriesKind::Gauge,
                value: channel_assignments,
            },
            Series {
                name: "fluxer_voice_sfu_channel_assignments_provisioning",
                kind: SeriesKind::Gauge,
                value: channel_assignments_provisioning,
            },
            Series {
                name: "fluxer_voice_sfu_channel_assignments_materialized",
                kind: SeriesKind::Gauge,
                value: channel_assignments_materialized,
            },
            Series {
                name: "fluxer_voice_sfu_channel_assignments_outcome_unknown",
                kind: SeriesKind::Gauge,
                value: channel_assignments_outcome_unknown,
            },
        ]
    }
}

impl QuicMetrics {
    pub fn record_media_ingress(&self, bytes: usize) {
        self.record_media_ingress_batch(1, bytes);
    }

    pub fn record_media_ingress_batch(&self, packets: usize, bytes: usize) {
        assert!(packets > 0);
        add_atomic_counter(
            &self.media_ingress_packets,
            u64::try_from(packets).expect("voice worker ingress packet count fits u64"),
        );
        add_atomic_counter(
            &self.media_ingress_bytes,
            u64::try_from(bytes).expect("voice worker ingress byte count fits u64"),
        );
    }

    pub fn record_media_egress(&self, bytes: usize) {
        self.record_media_egress_batch(1, bytes);
    }

    pub fn record_media_egress_batch(&self, packets: usize, bytes: usize) {
        assert!(packets > 0);
        add_atomic_counter(
            &self.media_egress_packets,
            u64::try_from(packets).expect("voice worker egress packet count fits u64"),
        );
        add_atomic_counter(
            &self.media_egress_bytes,
            u64::try_from(bytes).expect("voice worker egress byte count fits u64"),
        );
    }

    pub fn record_media_drop(&self, reason: QuicMediaDropReason, bytes: usize) {
        self.record_media_drop_batch(reason, 1, bytes);
    }

    pub fn record_media_drop_batch(
        &self,
        reason: QuicMediaDropReason,
        packets: usize,
        bytes: usize,
    ) {
        assert!(packets > 0);
        self.media_drops.record(
            reason,
            u64::try_from(packets).expect("voice worker dropped packet count fits u64"),
            u64::try_from(bytes).expect("voice worker dropped byte count fits u64"),
        );
    }

    pub fn record_malformed_datagram(&self) {
        add_atomic_counter(&self.malformed_datagrams, 1);
    }

    pub fn record_unknown_datagram(&self) {
        add_atomic_counter(&self.unknown_datagrams, 1);
    }

    pub fn record_unknown_ssrc(&self) {
        add_atomic_counter(&self.unknown_ssrc_packets, 1);
    }

    pub fn record_rtp_kind_mismatch(&self) {
        add_atomic_counter(&self.rtp_kind_mismatch_packets, 1);
    }

    pub fn record_rtcp_oversize(&self) {
        add_atomic_counter(&self.rtcp_oversize_packets, 1);
    }

    pub fn record_stale_egress(&self) {
        add_atomic_counter(&self.stale_egress_packets, 1);
    }

    pub fn record_downlink_probe(&self, bytes: usize) {
        assert!(bytes > 0);
        add_atomic_counter(&self.downlink_probe_packets, 1);
        add_atomic_counter(
            &self.downlink_probe_bytes,
            u64::try_from(bytes).expect("downlink probe byte count fits u64"),
        );
    }

    pub fn record_transport_cc_unsent(&self, count: usize) {
        if count == 0 {
            return;
        }
        add_atomic_counter(
            &self.transport_cc_unsent_packets,
            u64::try_from(count).expect("transport-cc unsent packet count fits u64"),
        );
    }

    pub fn record_keyframe_request_drop(&self, reason: KeyframeRequestDropReason) {
        add_atomic_counter(&self.keyframe_request_drop_events[reason.slot()], 1);
    }

    pub fn record_keyframe_stream_drop(&self, reason: KeyframeStreamDropReason) {
        self.record_keyframe_stream_drops(reason, 1);
    }

    pub fn record_keyframe_stream_drops(&self, reason: KeyframeStreamDropReason, events: usize) {
        assert!(events > 0);
        add_atomic_counter(
            &self.keyframe_stream_drop_events[reason.slot()],
            u64::try_from(events).expect("bounded keyframe stream drop count fits u64"),
        );
    }

    pub fn record_keyframe_overload(&self, reason: KeyframeOverloadReason) {
        self.record_keyframe_overloads(reason, 1);
    }

    pub fn record_keyframe_overloads(&self, reason: KeyframeOverloadReason, events: usize) {
        assert!(events > 0);
        add_atomic_counter(
            &self.keyframe_overload_events[reason.slot()],
            u64::try_from(events).expect("bounded keyframe overload count fits u64"),
        );
    }

    pub fn record_fanout_overload(&self) {
        self.record_fanout_overloads(1);
    }

    pub fn record_fanout_overloads(&self, events: usize) {
        assert!(events > 0);
        add_atomic_counter(
            &self.fanout_overload_events,
            u64::try_from(events).expect("bounded fanout overload count fits u64"),
        );
    }

    pub fn record_connection_stats(
        &self,
        tracker: &mut QuicConnectionStatsTracker,
        stats: quinn::ConnectionStats,
    ) {
        let next = QuicConnectionStatsTracker::from_stats(stats);
        lock_quic_path_gauges(&self.path_gauges).replace_connection(tracker, &next);
        add_path_counter_deltas(self, tracker, &next);
        add_atomic_counter(&self.transport_stats_samples, 1);
        *tracker = next;
    }

    pub fn release_connection_stats(&self, tracker: &mut QuicConnectionStatsTracker) {
        if !tracker.sampled {
            return;
        }
        lock_quic_path_gauges(&self.path_gauges).remove_connection(tracker);
        *tracker = QuicConnectionStatsTracker::default();
    }

    pub fn snapshot(&self, media_egress_queue_depth: u64) -> QuicMetricsSnapshot {
        let path_gauges = lock_quic_path_gauges(&self.path_gauges);
        QuicMetricsSnapshot {
            media_ingress_packets: self.media_ingress_packets.load(Ordering::Relaxed),
            media_ingress_bytes: self.media_ingress_bytes.load(Ordering::Relaxed),
            media_egress_packets: self.media_egress_packets.load(Ordering::Relaxed),
            media_egress_bytes: self.media_egress_bytes.load(Ordering::Relaxed),
            media_drops: self.media_drops.snapshot(),
            media_egress_queue_depth,
            malformed_datagrams: self.malformed_datagrams.load(Ordering::Relaxed),
            unknown_datagrams: self.unknown_datagrams.load(Ordering::Relaxed),
            unknown_ssrc_packets: self.unknown_ssrc_packets.load(Ordering::Relaxed),
            rtp_kind_mismatch_packets: self.rtp_kind_mismatch_packets.load(Ordering::Relaxed),
            rtcp_oversize_packets: self.rtcp_oversize_packets.load(Ordering::Relaxed),
            stale_egress_packets: self.stale_egress_packets.load(Ordering::Relaxed),
            transport_cc_unsent_packets: self.transport_cc_unsent_packets.load(Ordering::Relaxed),
            downlink_probe_packets: self.downlink_probe_packets.load(Ordering::Relaxed),
            downlink_probe_bytes: self.downlink_probe_bytes.load(Ordering::Relaxed),
            keyframe_request_drop_events: std::array::from_fn(|slot| {
                self.keyframe_request_drop_events[slot].load(Ordering::Relaxed)
            }),
            keyframe_stream_drop_events: std::array::from_fn(|slot| {
                self.keyframe_stream_drop_events[slot].load(Ordering::Relaxed)
            }),
            keyframe_overload_events: std::array::from_fn(|slot| {
                self.keyframe_overload_events[slot].load(Ordering::Relaxed)
            }),
            fanout_overload_events: self.fanout_overload_events.load(Ordering::Relaxed),
            active_connections: path_gauges.active_connections,
            transport_stats_samples: self.transport_stats_samples.load(Ordering::Relaxed),
            path_rtt_micros: average_gauge(
                path_gauges.rtt_micros_total,
                path_gauges.active_connections,
            ),
            path_cwnd_bytes: average_gauge(
                path_gauges.cwnd_bytes_total,
                path_gauges.active_connections,
            ),
            path_current_mtu_bytes: average_gauge(
                path_gauges.current_mtu_total,
                path_gauges.active_connections,
            ),
            path_lost_packets: self.path_lost_packets.load(Ordering::Relaxed),
            path_lost_bytes: self.path_lost_bytes.load(Ordering::Relaxed),
            path_congestion_events: self.path_congestion_events.load(Ordering::Relaxed),
            path_black_holes: self.path_black_holes.load(Ordering::Relaxed),
            path_plpmtud_probes: self.path_plpmtud_probes.load(Ordering::Relaxed),
            path_lost_plpmtud_probes: self.path_lost_plpmtud_probes.load(Ordering::Relaxed),
        }
    }
}

impl QuicPathGauges {
    fn replace_connection(
        &mut self,
        previous: &QuicConnectionStatsTracker,
        next: &QuicConnectionStatsTracker,
    ) {
        if previous.sampled {
            self.rtt_micros_total =
                replace_total(self.rtt_micros_total, previous.rtt_micros, next.rtt_micros);
            self.cwnd_bytes_total =
                replace_total(self.cwnd_bytes_total, previous.cwnd_bytes, next.cwnd_bytes);
            self.current_mtu_total = replace_total(
                self.current_mtu_total,
                previous.current_mtu,
                next.current_mtu,
            );
            return;
        }
        self.active_connections = self
            .active_connections
            .checked_add(1)
            .expect("bounded QUIC connection count fits u64");
        self.rtt_micros_total = add_total(self.rtt_micros_total, next.rtt_micros);
        self.cwnd_bytes_total = add_total(self.cwnd_bytes_total, next.cwnd_bytes);
        self.current_mtu_total = add_total(self.current_mtu_total, next.current_mtu);
    }

    fn remove_connection(&mut self, tracker: &QuicConnectionStatsTracker) {
        assert!(tracker.sampled);
        self.active_connections = self
            .active_connections
            .checked_sub(1)
            .expect("sampled QUIC connection is present in path gauges");
        self.rtt_micros_total = self
            .rtt_micros_total
            .checked_sub(tracker.rtt_micros)
            .expect("QUIC RTT total contains released connection");
        self.cwnd_bytes_total = self
            .cwnd_bytes_total
            .checked_sub(tracker.cwnd_bytes)
            .expect("QUIC congestion window total contains released connection");
        self.current_mtu_total = self
            .current_mtu_total
            .checked_sub(tracker.current_mtu)
            .expect("QUIC MTU total contains released connection");
    }
}

impl QuicConnectionStatsTracker {
    fn from_stats(stats: quinn::ConnectionStats) -> Self {
        let path = stats.path;
        Self {
            sampled: true,
            rtt_micros: u64::try_from(path.rtt.as_micros()).expect("QUIC RTT microseconds fit u64"),
            cwnd_bytes: path.cwnd,
            current_mtu: u64::from(path.current_mtu),
            lost_packets: path.lost_packets,
            lost_bytes: path.lost_bytes,
            congestion_events: path.congestion_events,
            black_holes: path.black_holes_detected,
            plpmtud_probes: path.sent_plpmtud_probes,
            lost_plpmtud_probes: path.lost_plpmtud_probes,
        }
    }
}

fn lock_quic_path_gauges(
    gauges: &std::sync::Mutex<QuicPathGauges>,
) -> std::sync::MutexGuard<'_, QuicPathGauges> {
    gauges.lock().expect("QUIC path gauge lock poisoned")
}

fn add_total(total: u64, value: u64) -> u64 {
    total
        .checked_add(value)
        .expect("bounded QUIC path gauge total fits u64")
}

fn replace_total(total: u64, previous: u64, next: u64) -> u64 {
    total
        .checked_sub(previous)
        .and_then(|remaining| remaining.checked_add(next))
        .expect("QUIC path gauge total contains previous connection sample")
}

fn add_path_counter_deltas(
    metrics: &QuicMetrics,
    previous: &QuicConnectionStatsTracker,
    next: &QuicConnectionStatsTracker,
) {
    add_atomic_counter(
        &metrics.path_lost_packets,
        monotonic_delta(previous.lost_packets, next.lost_packets),
    );
    add_atomic_counter(
        &metrics.path_lost_bytes,
        monotonic_delta(previous.lost_bytes, next.lost_bytes),
    );
    add_atomic_counter(
        &metrics.path_congestion_events,
        monotonic_delta(previous.congestion_events, next.congestion_events),
    );
    add_atomic_counter(
        &metrics.path_black_holes,
        monotonic_delta(previous.black_holes, next.black_holes),
    );
    add_atomic_counter(
        &metrics.path_plpmtud_probes,
        monotonic_delta(previous.plpmtud_probes, next.plpmtud_probes),
    );
    add_atomic_counter(
        &metrics.path_lost_plpmtud_probes,
        monotonic_delta(previous.lost_plpmtud_probes, next.lost_plpmtud_probes),
    );
}

fn monotonic_delta(previous: u64, next: u64) -> u64 {
    if next >= previous {
        next - previous
    } else {
        next
    }
}

fn average_gauge(total: u64, count: u64) -> u64 {
    if count == 0 {
        return 0;
    }
    total / count
}

pub const QOS_INGRESS_BPS: &str = "fluxer_voice_qos_ingress_bps";
pub const QOS_EGRESS_BPS: &str = "fluxer_voice_qos_egress_bps";
pub const QOS_FRAMES_TOTAL: &str = "fluxer_voice_qos_frames_total";
pub const QOS_KEYFRAME_VIOLATIONS_TOTAL: &str = "fluxer_voice_qos_keyframe_violations_total";
pub const QOS_RESOLUTION_CHECKS_TOTAL: &str = "fluxer_voice_qos_resolution_checks_total";
pub const QOS_DAVE_CONFORMANCE_TOTAL: &str = "fluxer_voice_qos_dave_conformance_total";
pub const QOS_RED_BLOCKS_STRIPPED_TOTAL: &str = "fluxer_voice_qos_red_blocks_stripped_total";
pub const QOS_CONTENTION_TOTAL: &str = "fluxer_voice_qos_contention_total";

pub const QOS_TIERS: [&str; 4] = ["standard", "premium", "guild_perk", "staff"];
pub const QOS_SOURCES: [&str; 4] = ["screen", "camera", "mic", "screen_audio"];
pub const QOS_CLASSES: [&str; 5] = ["0", "1", "2", "3", "4"];
pub const QOS_FRAME_COUNTERS: [&str; 3] = ["nonce", "timestamp", "marker"];
pub const QOS_KEYFRAME_VIOLATIONS: [&str; 2] = ["keyframe_off_stream", "keyframe_not_key"];
pub const QOS_CODECS: [&str; 6] = ["vp8", "vp9", "h264", "h265", "av1", "unknown"];
pub const QOS_GRADES: [&str; 4] = ["certain", "verified", "attested", "declared"];
pub const QOS_RESOLUTION_OUTCOMES: [&str; 4] = ["within", "over", "hidden", "unknown"];
pub const QOS_CONTENTION_ACTIONS: [&str; 17] = [
    "allocation_order",
    "viewer_allowance",
    "downlink_implausible",
    "remb_pace",
    "publisher_layer_wants",
    "layer_shed",
    "thinning",
    "pli_coalesce",
    "guard_step",
    "guard_recovery",
    "guard_start",
    "ingress_reserve",
    "make_room",
    "session_reserve",
    "speaker_ageing",
    "room_ceiling",
    "room_budget",
];
pub const QOS_CONTENTION_APPLIED: [&str; 2] = ["true", "false"];
pub const QOS_CONFORMANCE_OUTCOMES: [&str; 4] = [
    "conformant",
    "passthrough",
    "opaque_fallback",
    "nonconformant",
];

#[derive(Debug, Default)]
pub struct SfuQosMetrics {
    ingress_bps: [[AtomicU64; QOS_SOURCES.len()]; QOS_TIERS.len()],
    egress_bps: [[AtomicU64; QOS_CLASSES.len()]; QOS_TIERS.len()],
    frames: [AtomicU64; QOS_FRAME_COUNTERS.len()],
    keyframe_violations: [[AtomicU64; QOS_CODECS.len()]; QOS_KEYFRAME_VIOLATIONS.len()],
    resolution_checks:
        [[[AtomicU64; QOS_RESOLUTION_OUTCOMES.len()]; QOS_GRADES.len()]; QOS_CODECS.len()],
    dave_conformance: [[AtomicU64; QOS_CONFORMANCE_OUTCOMES.len()]; QOS_CODECS.len()],
    red_blocks_stripped: AtomicU64,
    contention: [[AtomicU64; QOS_CONTENTION_APPLIED.len()]; QOS_CONTENTION_ACTIONS.len()],
}

impl SfuQosMetrics {
    pub fn set_ingress_bps(&self, tier: &'static str, source: &'static str, bps: u64) {
        self.ingress_bps[slot(&QOS_TIERS, tier)][slot(&QOS_SOURCES, source)]
            .store(bps, Ordering::Relaxed);
    }

    pub fn set_egress_bps(&self, tier: &'static str, class: &'static str, bps: u64) {
        self.egress_bps[slot(&QOS_TIERS, tier)][slot(&QOS_CLASSES, class)]
            .store(bps, Ordering::Relaxed);
    }

    pub fn frames(&self, counter: &'static str, frames: u64) {
        self.frames[slot(&QOS_FRAME_COUNTERS, counter)].fetch_add(frames, Ordering::Relaxed);
    }

    pub fn keyframe_violation(&self, kind: &'static str, codec: &'static str) {
        self.keyframe_violations[slot(&QOS_KEYFRAME_VIOLATIONS, kind)][slot(&QOS_CODECS, codec)]
            .fetch_add(1, Ordering::Relaxed);
    }

    pub fn resolution_check(
        &self,
        codec: &'static str,
        grade: &'static str,
        outcome: &'static str,
    ) {
        self.resolution_checks[slot(&QOS_CODECS, codec)][slot(&QOS_GRADES, grade)]
            [slot(&QOS_RESOLUTION_OUTCOMES, outcome)]
        .fetch_add(1, Ordering::Relaxed);
    }

    pub fn dave_conformance(&self, codec: &'static str, outcome: &'static str) {
        self.dave_conformance[slot(&QOS_CODECS, codec)][slot(&QOS_CONFORMANCE_OUTCOMES, outcome)]
            .fetch_add(1, Ordering::Relaxed);
    }

    pub fn contention(&self, action: &'static str, applied: bool) {
        self.contention[slot(&QOS_CONTENTION_ACTIONS, action)][usize::from(!applied)]
            .fetch_add(1, Ordering::Relaxed);
    }

    pub fn contentions(&self, action: &'static str, applied: bool) -> u64 {
        self.contention[slot(&QOS_CONTENTION_ACTIONS, action)][usize::from(!applied)]
            .load(Ordering::Relaxed)
    }

    pub fn red_blocks_stripped(&self, blocks: u64) {
        self.red_blocks_stripped
            .fetch_add(blocks, Ordering::Relaxed);
    }

    pub fn render(&self, out: &mut crate::metrics::Exposition) {
        let load = |counter: &AtomicU64| counter.load(Ordering::Relaxed);
        out.labelled(
            QOS_INGRESS_BPS,
            "gauge",
            QOS_TIERS.iter().enumerate().flat_map(|(tier_index, tier)| {
                QOS_SOURCES
                    .iter()
                    .enumerate()
                    .map(move |(source_index, source)| {
                        (
                            vec![("tier", *tier), ("source", *source)],
                            load(&self.ingress_bps[tier_index][source_index]),
                        )
                    })
            }),
        );
        out.labelled(
            QOS_EGRESS_BPS,
            "gauge",
            QOS_TIERS.iter().enumerate().flat_map(|(tier_index, tier)| {
                QOS_CLASSES
                    .iter()
                    .enumerate()
                    .map(move |(class_index, class)| {
                        (
                            vec![("tier", *tier), ("class", *class)],
                            load(&self.egress_bps[tier_index][class_index]),
                        )
                    })
            }),
        );
        out.labelled(
            QOS_FRAMES_TOTAL,
            "counter",
            QOS_FRAME_COUNTERS
                .iter()
                .enumerate()
                .map(|(index, counter)| (vec![("counter", *counter)], load(&self.frames[index]))),
        );
        out.labelled(
            QOS_KEYFRAME_VIOLATIONS_TOTAL,
            "counter",
            QOS_KEYFRAME_VIOLATIONS
                .iter()
                .enumerate()
                .flat_map(|(kind_index, kind)| {
                    QOS_CODECS
                        .iter()
                        .enumerate()
                        .map(move |(codec_index, codec)| {
                            (
                                vec![("kind", *kind), ("codec", *codec)],
                                load(&self.keyframe_violations[kind_index][codec_index]),
                            )
                        })
                }),
        );
        out.labelled(
            QOS_RESOLUTION_CHECKS_TOTAL,
            "counter",
            QOS_CODECS
                .iter()
                .enumerate()
                .flat_map(|(codec_index, codec)| {
                    QOS_GRADES
                        .iter()
                        .enumerate()
                        .flat_map(move |(grade_index, grade)| {
                            QOS_RESOLUTION_OUTCOMES.iter().enumerate().map(
                                move |(outcome_index, outcome)| {
                                    (
                                        vec![
                                            ("codec", *codec),
                                            ("grade", *grade),
                                            ("outcome", *outcome),
                                        ],
                                        load(
                                            &self.resolution_checks[codec_index][grade_index]
                                                [outcome_index],
                                        ),
                                    )
                                },
                            )
                        })
                }),
        );
        out.labelled(
            QOS_DAVE_CONFORMANCE_TOTAL,
            "counter",
            QOS_CODECS
                .iter()
                .enumerate()
                .flat_map(|(codec_index, codec)| {
                    QOS_CONFORMANCE_OUTCOMES.iter().enumerate().map(
                        move |(outcome_index, outcome)| {
                            (
                                vec![("codec", *codec), ("outcome", *outcome)],
                                load(&self.dave_conformance[codec_index][outcome_index]),
                            )
                        },
                    )
                }),
        );
        out.counter(
            QOS_RED_BLOCKS_STRIPPED_TOTAL,
            load(&self.red_blocks_stripped),
        );
        out.labelled(
            QOS_CONTENTION_TOTAL,
            "counter",
            QOS_CONTENTION_ACTIONS
                .iter()
                .enumerate()
                .flat_map(|(action_index, action)| {
                    QOS_CONTENTION_APPLIED.iter().enumerate().map(
                        move |(applied_index, applied)| {
                            (
                                vec![("action", *action), ("applied", *applied)],
                                load(&self.contention[action_index][applied_index]),
                            )
                        },
                    )
                }),
        );
    }
}
