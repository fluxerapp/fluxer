// SPDX-License-Identifier: AGPL-3.0-or-later

#![deny(clippy::too_many_lines)]

#[path = "rtp/allocation-probe.rs"]
mod allocation_probe;
pub mod av1_dd;
pub mod congestion;
pub mod fec;
pub mod feedback_guard;
pub mod jitter;
pub mod loss_based_bwe;
pub mod pacer;
pub mod packet;
pub mod probe_controller;
mod rate_control;
pub mod reception;
#[path = "rtp/reception-sequence.rs"]
mod reception_sequence;
pub mod red;
pub mod rtcp;
#[path = "rtp/rtcp-feedback.rs"]
pub mod rtcp_feedback;
#[path = "rtp/rtcp-transport-cc.rs"]
pub mod rtcp_transport_cc;
#[path = "rtp/rtp-header-encode.rs"]
pub mod rtp_header_encode;
#[path = "rtp/rtp-header-extension.rs"]
pub mod rtp_header_extension;
#[path = "rtp/rtp-header-parse.rs"]
pub mod rtp_header_parse;
pub mod rtx;
pub use congestion::{
    BITRATE_BPS_FLOOR, CongestionCadence, CongestionEstimator, DEFAULT_CEILING_BPS, FeedbackRates,
    TRANSPORT_CC_SEND_HISTORY_MAX, TRANSPORT_CC_SEND_HISTORY_WINDOW, TransportCcDelayObservation,
    TransportCcSendHistory,
};
pub use feedback_guard::{
    CIRCUIT_BREAKER_LOSS_PERMILLE, CIRCUIT_BREAKER_LOSS_SPAN, CIRCUIT_BREAKER_SILENCE,
    CircuitBreak, FEEDBACK_TIMEOUT, FeedbackGuard, FeedbackVerdict,
};
pub use jitter::{JITTER_CAP_PACKETS_MAX, JitterBuffer, JitterPacket};
pub use pacer::{LeakyBucketPacer, PACE_BURST_BUDGET, PACE_MAX_DEBT, PACE_QUEUE_LIMIT};
pub use packet::{
    RTP_CSRC_COUNT_MAX, RTP_MEDIA_PAYLOAD_LEN_MAX, RTP_ONE_BYTE_EXTENSION_ID_MAX,
    RTP_ONE_BYTE_EXTENSION_ID_MIN, RTX_ORIGINAL_SEQUENCE_LEN, RtpCsrcs, RtpFrame, RtpHeaderView,
    RtpOneByteHeaderExtension, restore_rtx_frame,
};
pub use reception::{
    RTP_AUDIO_CLOCK_RATE_HZ, RTP_VIDEO_CLOCK_RATE_HZ, RtpReceptionStart, RtpReceptionStats,
};
pub use red::{
    AudioRedPayload, audio_red_primary_offset, build_audio_red, parse_audio_red, split_audio_red,
};
pub use rtcp::{
    FullIntraRequestEntry, LtrAckWriter, MediaClock, NackWriter, PliWriter, RTCP_LTR_ACK_ID,
    RTCP_PACKET_LEN_MIN, ReceiverReportEntry, ReceiverReportWriter, RtcpPacketKind,
    SenderReportInput, SenderReportWriter, build_ltr_ack, build_nack, build_pli,
    build_receiver_report, build_remb, build_sender_report, ntp_from_micros, ntp_now,
    ntp_to_compact, ntp_to_micros, rtp_time_at, rtt_ms_from_report,
};
pub use rtp_header_encode::{
    build_rtp_header_bytes_with_csrcs_and_extensions, build_rtp_header_bytes_with_extensions,
};
pub use rtp_header_extension::{
    audio_level_dbov, audio_level_dbov_f32, audio_level_extension, audio_level_from_extension,
    audio_voice_activity, repaired_rid_extension, repaired_rid_from_rid, rid_extension,
    transport_cc_extension, transport_cc_sequence,
};
pub use rtp_header_parse::parse_header_view;
pub use rtx::{
    CachedRtpHeader, RTP_RETRANSMIT_CACHE_MAX_AGE, RTP_RETRANSMIT_HISTORY_PACKETS_MAX,
    RTP_RETRANSMIT_HISTORY_RTT_MULTIPLE, RtpRetransmitCache, RtxConfig, retransmit_history,
    retransmit_history_packets, validate_rtx_ssrc,
};

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum VoiceRtpError {
    #[error("packet marshal failed")]
    Marshal,
    #[error("packet unmarshal failed")]
    Unmarshal,
    #[error("payload must be non-empty")]
    EmptyPayload,
    #[error("payload length {len} exceeds limit {limit}")]
    PayloadTooLarge { len: usize, limit: usize },
    #[error("packet length {len} shorter than required {need}")]
    PacketTooShort { len: usize, need: usize },
    #[error("jitter buffer capacity {capacity} out of range")]
    JitterCapacity { capacity: usize },
    #[error("reception report count {len} exceeds limit {limit}")]
    TooManyReports { len: usize, limit: usize },
    #[error("FIR entry count {len} exceeds limit {limit}")]
    TooManyFirEntries { len: usize, limit: usize },
    #[error("nack sequence count {len} exceeds limit {limit}")]
    TooManyNacks { len: usize, limit: usize },
    #[error("keyframe packet count {len} exceeds limit {limit}")]
    TooManyKeyframePackets { len: usize, limit: usize },
    #[error("transport-cc status count {len} exceeds limit {limit}")]
    TooManyTransportCcStatuses { len: usize, limit: usize },
    #[error("REMB bitrate exponent {exponent} and mantissa {mantissa} exceed u32 range")]
    RembBitrateOutOfRange { exponent: u8, mantissa: u32 },
    #[error("bitrate bounds invalid: floor={floor_bps} ceiling={ceiling_bps}")]
    BitrateBounds { floor_bps: u32, ceiling_bps: u32 },
    #[error("payload type must be non-zero")]
    PayloadTypeZero,
    #[error("payload type {payload_type} exceeds 7-bit RTP range")]
    PayloadTypeOutOfRange { payload_type: u8 },
    #[error("RTCP cumulative loss {total_lost} exceeds signed 24-bit range")]
    CumulativeLostOutOfRange { total_lost: i32 },
    #[error("ssrc must be non-zero")]
    SsrcZero,
    #[error("rtx ssrc must differ from media ssrc {ssrc}")]
    RtxSsrcCollision { ssrc: u32 },
    #[error("RTP one-byte header extension id {id} out of range")]
    RtpHeaderExtensionId { id: u8 },
    #[error("RTP one-byte header extension length {len} out of range")]
    RtpHeaderExtensionLen { len: usize },
    #[error("RTP CSRC count {len} exceeds limit {limit}")]
    TooManyRtpCsrcs { len: usize, limit: usize },
    #[error("RTP header extension count {len} exceeds limit {limit}")]
    TooManyRtpHeaderExtensions { len: usize, limit: usize },
    #[error("RTP header extension id {id} is duplicated")]
    DuplicateRtpHeaderExtensionId { id: u8 },
    #[error("RFC6464 audio level {level} exceeds 127")]
    AudioLevelOutOfRange { level: u8 },
    #[error("RFC6464 voice activity bit must be zero")]
    AudioLevelVoiceActivityBit,
    #[error("RFC2198 block payload type {payload_type} is not Opus")]
    RedBlockPayloadType { payload_type: u8 },
    #[error("RFC2198 timestamp offset {offset} is not 960")]
    RedTimestampOffset { offset: u16 },
    #[error("RFC2198 block length {len} exceeds 1023")]
    RedBlockLength { len: usize },
    #[error("RFC2198 audio payload contains more than one redundant block")]
    RedBlockCount,
    #[error("quic remote address resolution failed")]
    QuicResolve,
    #[error("quic media endpoint unreachable")]
    QuicMediaUnreachable,
    #[error("quic transport configuration failed")]
    QuicConfiguration,
    #[error("quic certificate or TLS verification failed")]
    QuicSecurity,
    #[error("quic transport connection failed")]
    QuicConnect,
    #[error("quic media authentication failed")]
    QuicAuthentication,
    #[error("quic voice control protocol handshake failed")]
    QuicControlProtocol,
    #[error("quic transport send failed")]
    QuicSend,
    #[error("quic transport close timed out")]
    QuicClose,
    #[error("media link count {links} exceeds limit {limit}")]
    MediaLinkCapacity { links: usize, limit: usize },
    #[error("media link is not part of this session")]
    MediaLinkUnknown,
    #[error("peer media link is unreachable")]
    PeerUnreachable,
    #[error("peer media link was refused")]
    PeerRefused,
    #[error("peer media endpoint configuration failed")]
    PeerConfiguration,
    #[error("peer media link transport failed")]
    PeerLinkFailed,
    #[error("peer media endpoint is shut down")]
    PeerShutdown,
    #[error("peer media handshake count exceeds limit {limit}")]
    PeerHandshakeCapacity { limit: usize },
}
