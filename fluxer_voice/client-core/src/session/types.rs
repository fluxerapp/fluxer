// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use fluxer_voice_dave::identity::{
    SESSION_ID_BYTES_MAX, derive_user_id, encode_composite_identity, validate_session_id,
};
use fluxer_voice_protocol::video_rtp::codec::VideoRtpCodec;
use fluxer_voice_protocol::video_rtp::temporal::TemporalLayer;

use crate::clock::Micros;
use crate::dave::{DaveJob, DaveOutbound, GroupFailure};
use crate::recv::budget::MediaReceiveBudget;
use crate::recv::{RecvStats, RecvStreamStats};
use crate::transport::TransportEnd;
use crate::voice::{OpusSettings, VoiceGate};

pub const VIDEO_LAYERS_MAX: u8 = 4;

pub const CONNECTION_SSRCS_MAX: usize = 2 + 2 * 2 * VIDEO_LAYERS_MAX as usize;

pub const ROSTER_CONNECTIONS_MAX: usize = 16_384;

pub const SINK_WANTS_SSRCS_MAX: usize = 256;

pub const SINK_WANT_QUALITY_MAX: u8 = 100;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum AudioSource {
    Microphone,
    ScreenAudio,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum VideoTrack {
    Camera,
    Screen,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum PlayoutStream {
    Audio(AudioSource),
    Video(VideoTrack),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum MediaTrack {
    Audio(AudioSource),
    Video { track: VideoTrack, layer: u8 },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum SsrcKind {
    Audio(AudioSource),
    Video { track: VideoTrack, layer: u8 },
    Rtx { track: VideoTrack, layer: u8 },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SsrcAssignment {
    pub ssrc: u32,
    pub kind: SsrcKind,
}

#[must_use]
pub fn is_valid_ssrc_set(ssrcs: &[SsrcAssignment]) -> bool {
    if ssrcs.len() > CONNECTION_SSRCS_MAX {
        return false;
    }
    ssrcs.iter().enumerate().all(|(index, assignment)| {
        let layer_ok = match assignment.kind {
            SsrcKind::Audio(_) => true,
            SsrcKind::Video { layer, .. } | SsrcKind::Rtx { layer, .. } => layer < VIDEO_LAYERS_MAX,
        };
        assignment.ssrc != 0
            && layer_ok
            && ssrcs[..index]
                .iter()
                .all(|earlier| earlier.ssrc != assignment.ssrc && earlier.kind != assignment.kind)
    })
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct LayerGrant {
    pub track: VideoTrack,
    pub layer: u8,
    pub max_bitrate_bps: u32,
    pub max_framerate: u32,
}

#[must_use]
pub fn is_valid_grant_set(ssrcs: &[SsrcAssignment], grants: &[LayerGrant]) -> bool {
    let video_layers = ssrcs
        .iter()
        .filter(|assignment| matches!(assignment.kind, SsrcKind::Video { .. }))
        .count();
    grants.len() == video_layers
        && grants.iter().enumerate().all(|(index, grant)| {
            let kind = SsrcKind::Video {
                track: grant.track,
                layer: grant.layer,
            };
            grant.max_bitrate_bps != 0
                && grant.max_framerate != 0
                && ssrcs.iter().any(|assignment| assignment.kind == kind)
                && grants[..index]
                    .iter()
                    .all(|earlier| (earlier.track, earlier.layer) != (grant.track, grant.layer))
        })
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SessionDescription {
    pub media_session_id: u64,
    pub dave_protocol_version: u16,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SinkWant {
    pub ssrc: u32,
    pub quality: u8,
    pub pixel_count: Option<u64>,
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ConnectionId {
    len: u8,
    bytes: [u8; SESSION_ID_BYTES_MAX],
}

impl ConnectionId {
    #[must_use]
    pub fn new(value: &str) -> Option<Self> {
        validate_session_id(value).ok()?;
        let len = u8::try_from(value.len()).ok()?;
        let mut bytes = [0; SESSION_ID_BYTES_MAX];
        bytes[..value.len()].copy_from_slice(value.as_bytes());
        Some(Self { len, bytes })
    }

    #[must_use]
    pub fn as_str(&self) -> &str {
        std::str::from_utf8(&self.bytes[..usize::from(self.len)]).expect("a connection id is ASCII")
    }
}

impl std::fmt::Debug for ConnectionId {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_tuple("ConnectionId")
            .field(&self.as_str())
            .finish()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PeerConnection {
    pub user_id: u64,
    pub session_id: ConnectionId,
}

impl PeerConnection {
    #[must_use]
    pub fn dave_user_id(&self) -> Option<u64> {
        let identity =
            encode_composite_identity(&self.user_id.to_string(), self.session_id.as_str()).ok()?;
        Some(derive_user_id(identity.as_bytes()))
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VideoFrame<'a> {
    pub track: VideoTrack,
    pub layer: u8,
    pub codec: VideoRtpCodec,
    pub access_unit: &'a [u8],
    pub keyframe: bool,
    pub rtp_timestamp: u32,
    pub temporal: TemporalLayer,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct DaveStats {
    pub epoch: u64,
    pub protocol_version: u16,
    pub transitions: u64,
    pub group_resets: u64,
    pub group_failures: u64,
    pub messages_rejected: u64,
    pub encrypt_failures: u64,
    pub decrypt_failures_unkeyed: u64,
    pub decrypt_failures_unmapped: u64,
    pub decrypt_failures_undecryptable: u64,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct UplinkStats {
    pub reports_received: u64,
    pub audio_packets_expected: u64,
    pub audio_packets_lost: u64,
    pub video_packets_expected: u64,
    pub video_packets_lost: u64,
    pub audio_jitter_micros: u64,
    pub video_jitter_micros: u64,
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
#[non_exhaustive]
pub struct SessionStats {
    pub datagrams_received: u64,
    pub datagrams_dropped_malformed: u64,
    pub datagrams_dropped_early: u64,
    pub datagrams_dropped_send_full: u64,
    pub keyframe_streams_received: u64,
    pub keyframe_streams_dropped: u64,
    pub keyframe_requests_received: u64,
    pub events_dropped: u64,
    pub dave: DaveStats,
    pub path_rtt_micros: u64,
    pub uplink: UplinkStats,
    pub recv: RecvStats,
    pub streams: Vec<RecvStreamStats>,
    pub audio_packets_sent: u64,
    pub video_packets_sent: u64,
    pub keyframe_streams_queued: u64,
    pub video_frames_dropped: u64,
    pub datagrams_dropped_paced: u64,
    pub retransmits_sent: u64,
    pub retransmits_refused_budget: u64,
    pub move_audio_copies_dropped_oversize: u64,
    pub move_probes_sent: u64,
    pub uplink_probes_sent: u64,
    pub fec_packets_sent: u64,
    pub direct_datagrams_received: u64,
    pub direct_lane_dropped: u64,
    pub direct_ingress_dropped: u64,
    pub direct_grant_dropped: u64,
    pub direct_foreign_dropped: u64,
    pub direct_wants_dropped: u64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VoiceFrame<'a> {
    pub opus: &'a [u8],
    pub level_dbov: u8,
    pub gate: VoiceGate,
}

#[derive(Debug, Clone, PartialEq, Eq)]
#[non_exhaustive]
pub enum SessionEvent {
    Connected {
        capabilities: u64,
    },
    Ended(TransportEnd),
    AudioFrame {
        peer: PeerConnection,
        source: AudioSource,
        timestamp: u32,
        marker: bool,
        voice_activity: Option<bool>,
        arrival: Micros,
        opus: Vec<u8>,
    },
    JitterFloor(Duration),
    VideoAccessUnit {
        peer: PeerConnection,
        track: VideoTrack,
        codec: VideoRtpCodec,
        data: Vec<u8>,
        keyframe: bool,
        rtp_timestamp: u32,
    },
    AudioEncoder(OpusSettings),
    TargetBitrate {
        track: MediaTrack,
        bps: u32,
    },
    KeyframeRequest {
        track: VideoTrack,
        layer: u8,
    },
    DaveOutbound {
        message: DaveOutbound,
    },
    DaveJob {
        job: DaveJob,
    },
    EpochAuthenticator {
        bytes: Vec<u8>,
    },
    StreamPreviewSecret(crate::dave::StreamPreviewSecret),
    PeerIdentity {
        peer: PeerConnection,
        public_key: Vec<u8>,
    },
    GroupKeyed,
    GroupFailed {
        reason: GroupFailure,
    },
    Stats(Box<SessionStats>),
    PlayoutDelay {
        peer: PeerConnection,
        track: VideoTrack,
        audio: Duration,
        video: Duration,
    },
    LimitsAck(LimitsAck),
    EncodeLimits {
        track: VideoTrack,
        limits: EncodeLimits,
    },
    RemoteVideoRefused {
        peer: PeerConnection,
        track: VideoTrack,
        max_pixel_count: u64,
    },
    RemoteVideoRestored {
        peer: PeerConnection,
        track: VideoTrack,
    },
    ReceiveReports(Vec<ReceiveReport>),
    ReceiveBudget(MediaReceiveBudget),
    RemoteVideoSinks {
        revision: u64,
        sinks: Vec<RemoteVideoSink>,
    },
    Move(crate::migrate::MoveEvent),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
#[non_exhaustive]
pub enum MediaError {
    #[error("media session is not connected")]
    NotConnected,
    #[error("dave group is not keyed")]
    NotKeyed,
    #[error("no ssrc is assigned to this source")]
    UnassignedSource,
    #[error("dave frame protection failed")]
    ProtectionFailed,
    #[error("invalid media frame")]
    InvalidFrame,
    #[error("invalid audio level")]
    InvalidAudioLevel,
    #[error("layer needs a keyframe")]
    KeyframeRequired,
    #[error("keyframe streams are full")]
    QueueFull,
    #[error("media session has ended")]
    SessionEnded,
    #[error("media session is receive-only")]
    ReceiveOnly,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
#[non_exhaustive]
pub enum PublishError {
    #[error("stale publish generation {generation}, the session is at {held}")]
    StaleGeneration { generation: u64, held: u64 },
    #[error("media session has ended")]
    SessionEnded,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
#[non_exhaustive]
pub enum RosterError {
    #[error("invalid peer connection")]
    InvalidMember,
    #[error("peer connection is not in the roster")]
    UnknownMember,
    #[error("invalid peer ssrcs")]
    InvalidSsrcs,
    #[error("roster limit reached")]
    RosterFull,
    #[error("media session has ended")]
    SessionEnded,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
#[non_exhaustive]
pub enum SessionDescriptionError {
    #[error("invalid media session id")]
    InvalidMediaSessionId,
    #[error("unsupported dave protocol version {version}")]
    UnsupportedDaveVersion { version: u16 },
    #[error("session description changed")]
    Changed,
    #[error("media session has ended")]
    SessionEnded,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
#[non_exhaustive]
pub enum SinkWantsError {
    #[error("too many sink wants")]
    TooMany,
    #[error("invalid sink want")]
    InvalidWant,
    #[error("sink want refers to an unknown ssrc")]
    UnknownSsrc,
    #[error("media session has ended")]
    SessionEnded,
}

pub const AUDIO_CEILING_MAX_BPS: u32 = 512_000;

pub const AUDIO_CEILING_MIN_BPS: u32 = 32_000;

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub enum DegradationPreference {
    MaintainResolution,
    MaintainFramerate,
    #[default]
    Balanced,
}

impl DegradationPreference {
    #[must_use]
    pub const fn for_track(track: VideoTrack) -> Self {
        match track {
            VideoTrack::Screen => Self::MaintainResolution,
            VideoTrack::Camera => Self::MaintainFramerate,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct LayerLimit {
    pub grant: LayerGrant,
    pub max_pixels: Option<u64>,
    pub max_long_edge: Option<u32>,
    pub active: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SourceLimit {
    pub track: VideoTrack,
    pub degradation: DegradationPreference,
    pub active: bool,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Hash)]
pub struct AudioLimits {
    pub microphone_max_bps: Option<u32>,
    pub screen_audio_max_bps: Option<u32>,
}

impl AudioLimits {
    #[must_use]
    pub const fn get(&self, source: AudioSource) -> Option<u32> {
        match source {
            AudioSource::Microphone => self.microphone_max_bps,
            AudioSource::ScreenAudio => self.screen_audio_max_bps,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MediaLimits<'a> {
    pub layers: &'a [LayerLimit],
    pub sources: &'a [SourceLimit],
    pub audio: AudioLimits,
}

#[must_use]
pub fn is_valid_limit_set(ssrcs: &[SsrcAssignment], limits: &MediaLimits<'_>) -> bool {
    if limits.layers.len() > CONNECTION_SSRCS_MAX || limits.sources.len() > 2 {
        return false;
    }
    let grants: Vec<LayerGrant> = limits.layers.iter().map(|limit| limit.grant).collect();
    let sizes_valid = limits
        .layers
        .iter()
        .all(|limit| limit.max_pixels != Some(0) && limit.max_long_edge != Some(0));
    let sources_valid = limits.sources.iter().enumerate().all(|(index, source)| {
        limits.sources[..index]
            .iter()
            .all(|earlier| earlier.track != source.track)
    });
    let audio_valid = [AudioSource::Microphone, AudioSource::ScreenAudio]
        .into_iter()
        .filter_map(|source| limits.audio.get(source))
        .all(|bps| (AUDIO_CEILING_MIN_BPS..=AUDIO_CEILING_MAX_BPS).contains(&bps));
    is_valid_grant_set(ssrcs, &grants) && sizes_valid && sources_valid && audio_valid
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct EncodeLimits {
    pub max_pixels: u64,
    pub max_long_edge: u32,
    pub max_framerate: u32,
    pub degradation: DegradationPreference,
    pub active: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct EncoderSettings {
    pub width: u32,
    pub height: u32,
    pub framerate: u32,
    pub bitrate_bps: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum ResizeKeyframe {
    Request,
    Forced,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct AckLayer {
    pub track: VideoTrack,
    pub layer: u8,
    pub ssrc: u32,
    pub settings: EncoderSettings,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LimitsAck {
    pub revision: u64,
    pub applied: bool,
    pub layers: Vec<AckLayer>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct RemoteVideoGrant {
    pub max_width: u32,
    pub max_height: u32,
    pub max_framerate: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ReceiveReport {
    pub ssrc: u32,
    pub decoded_width: u32,
    pub decoded_height: u32,
    pub decoded_fps: u32,
    pub frames_dropped: u64,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct RemoteVideoSink {
    pub peer: PeerConnection,
    pub track: VideoTrack,
    pub ssrc: u32,
    pub state: RemoteVideoSinkState,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum RemoteVideoSinkState {
    Forwarded { rid: Option<String> },
    Paused,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
#[non_exhaustive]
pub enum SinkStateError {
    #[error("malformed media sink state")]
    Malformed,
    #[error("media sink state was not negotiated")]
    NotNegotiated,
    #[error("stale media sink state revision")]
    StaleRevision,
    #[error("media session has ended")]
    SessionEnded,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
#[non_exhaustive]
pub enum LimitsError {
    #[error("invalid media limits")]
    InvalidLimits,
    #[error("stale media limits revision")]
    StaleRevision,
    #[error("media session has ended")]
    SessionEnded,
}
