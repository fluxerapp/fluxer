// SPDX-License-Identifier: AGPL-3.0-or-later

mod sink_canonical;
mod validate;

use fluxer_voice_protocol::qos::MediaReceiveBudget;

use crate::qos::mode::QosMode;
use crate::sfu::forward::ConnectToken;
use crate::sfu::metrics::{NodeMetrics, WorkerMetrics};
use crate::sfu::pixel_count::PixelCount;
use crate::sfu::session::{
    QosAudioGrant, QosLayerGrant, QosSourceLevel, SessionPermissions, TrackSource, VIDEO_LAYERS_MAX,
};

pub const CONTROL_STRING_BYTES_MAX: usize = 65_535;
pub const CONTROL_CODECS_MAX: usize =
    fluxer_voice_protocol::media_contract::VOICE_CODEC_ADVERTISEMENTS_MAX;
pub const SINK_SOURCES_PER_PROFILE_MAX: usize = 16;
const CONTROL_OFFERED_STREAMS_MAX: usize = VIDEO_LAYERS_MAX * 2;
const CONTROL_ACTIVE_RIDS_MAX: usize = VIDEO_LAYERS_MAX * 2;
pub const CONTROL_QOS_LAYERS_MAX: usize = (VIDEO_LAYERS_MAX + 1) * 2;
pub const CONTROL_QOS_LEVELS_MAX: usize = 4;
pub const CONTROL_QOS_LEVEL_MAX: u8 = 7;
pub const CONTROL_QOS_CLASS_MAX: u8 = 4;
pub const CONTROL_QOS_AUDIO_BPS_MAX: u32 = 512_000;
pub const CONTROL_CODEC_STATES_MAX: usize = 1024;
pub const SINK_CHUNK_BYTES_MAX: usize = 1024 * 1024;
pub const SINK_CONNECTIONS_PER_APPEND_MAX: usize = 256;
pub const SINK_PUBLISHERS_PER_CHUNK_MAX: usize = SINK_CHUNK_BYTES_MAX / 8;
pub const SINK_SESSIONS_PER_CHUNK_MAX: usize = SINK_CHUNK_BYTES_MAX / 19;
pub const SINK_PROFILES_PER_CHUNK_MAX: usize = SINK_CHUNK_BYTES_MAX;
const SINK_CONNECTION_BYTES: usize = 9;
pub const SINK_CONNECTIONS_PER_CHUNK_MAX: usize = SINK_CHUNK_BYTES_MAX / SINK_CONNECTION_BYTES;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum IngressAbuseCause {
    Flood,
    GrossOverrun,
    ListenOnly(TrackSource),
}

impl IngressAbuseCause {
    pub const fn label(self) -> &'static str {
        match self {
            Self::Flood => "flood",
            Self::GrossOverrun => "gross_overrun",
            Self::ListenOnly(_) => "listen_only",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct SessionRef {
    pub user_id: u64,
    pub session_id: String,
    pub generation: u64,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct SinkWantSource {
    pub source: String,
    pub any: i32,
    pub quality: u32,
    pub rid: String,
    pub pixel_count: PixelCount,
    pub max_fps: Option<u16>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StreamType {
    Video,
    Screen,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PinnedSsrcs {
    pub audio: u32,
    pub layers: Vec<PinnedLayer>,
    pub downlink_bps: Option<u32>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PinnedLayer {
    pub stream_type: StreamType,
    pub rid: String,
    pub ssrc: u32,
    pub rtx_ssrc: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct OfferedStream {
    pub stream_type: StreamType,
    pub rid: String,
    pub quality: u32,
    pub active: bool,
    pub max_bitrate_bps: u32,
    pub max_framerate: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AssignedStream {
    pub stream_type: StreamType,
    pub rid: String,
    pub quality: u32,
    pub active: bool,
    pub ssrc: u32,
    pub rtx_ssrc: u32,
    pub max_bitrate_bps: u32,
    pub max_framerate: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum QuicTlsAuthentication {
    CertificateHash {
        leaf_certificate_sha256s: Vec<Vec<u8>>,
    },
    WebPki,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CodecType {
    Audio,
    Video,
}

impl CodecType {
    pub const fn media_type(&self) -> &'static str {
        match self {
            Self::Audio => "audio",
            Self::Video => "video",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Codec {
    pub name: String,
    pub codec_type: CodecType,
    pub payload_type: u32,
    pub priority: u32,
    pub rtx_payload_type: u32,
    pub encode: bool,
    pub decode: bool,
}

#[derive(Debug, Clone, PartialEq)]
pub struct SessionCodecState {
    pub session: SessionRef,
    pub codecs: Vec<Codec>,
    pub negotiated_video_codec: String,
    pub negotiated_screen_codec: Option<String>,
    pub backup_video_codec: Option<String>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PublisherSinkConnectionOperation {
    Replace,
    Add,
    Update,
    Remove,
}

impl PublisherSinkConnectionOperation {
    pub(super) fn canonical_code(self) -> u8 {
        match self {
            Self::Replace => 1,
            Self::Add => 2,
            Self::Update => 3,
            Self::Remove => 4,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CompactChannelSinkConnection {
    pub subscriber_index: u32,
    pub profile_index: u32,
    pub operation: PublisherSinkConnectionOperation,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CompactChannelSinkPublisher {
    pub publisher_index: u32,
    pub connections: Vec<CompactChannelSinkConnection>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CompactChannelSinkPayload {
    pub sessions: Vec<SessionRef>,
    pub profiles: Vec<Vec<SinkWantSource>>,
    pub publishers: Vec<CompactChannelSinkPublisher>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PublisherSinkStreamPhase {
    Start,
    Append,
    Commit,
    Abort,
}

#[derive(Debug, Clone, PartialEq)]
pub enum Request {
    CreateChannel {
        channel_id: u64,
    },
    DestroyChannel {
        channel_id: u64,
    },
    AddSession {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        generation: u64,
        permissions_generation: u64,
        permissions: SessionPermissions,
        streams: Vec<OfferedStream>,
        pinned: Option<Box<PinnedSsrcs>>,
    },
    RemoveSession {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        generation: u64,
    },
    DeclareSsrcs {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        audio: u32,
        video: u32,
        rtx: u32,
        screen_audio: u32,
        screen_video: u32,
        generation: u64,
        active_rids: Vec<String>,
    },
    SetSpeaking {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        ssrc: u32,
        active: bool,
        priority: bool,
        generation: u64,
    },
    SetCodecs {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        codecs: Vec<Codec>,
        generation: u64,
    },
    SetCodecStates {
        channel_id: u64,
        states: Vec<SessionCodecState>,
    },
    SetSessionPermissions {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        session_generation: u64,
        permissions_generation: u64,
        permissions: SessionPermissions,
        dave_executed_at: Option<std::time::Instant>,
    },
    SetSessionQos {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        generation: u64,
        layers: Vec<QosLayerGrant>,
        audio: Option<QosAudioGrant>,
        levels: Vec<QosSourceLevel>,
        grace_until: Option<std::time::Instant>,
        deny: Option<u8>,
    },
    SetSessionContention {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        generation: u64,
        class: u8,
        mode: QosMode,
        egress_max_bps: Option<u32>,
    },
    SetSessionAudience {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        generation: u64,
        audience: bool,
    },
    SetSessionReceiveBudget {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        generation: u64,
        budget: Option<MediaReceiveBudget>,
        sink_state: bool,
    },
    SetCameraPaused {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        generation: u64,
        paused: bool,
    },
    SetChannelMesh {
        channel_id: u64,
        mesh: bool,
    },
    SetRoomQos {
        channel_id: u64,
        mode: QosMode,
        video_ceiling_bps: Option<u32>,
        egress_budget_bps: Option<u64>,
        ingress_budget_bps: Option<u64>,
    },
    SetIngressHeadroom {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        generation: u64,
        source: TrackSource,
        ssrc: Option<u32>,
        headroom_percent: u32,
    },
    StreamPublisherSinkWants {
        channel_id: u64,
        incarnation: u64,
        revision: u64,
        phase: PublisherSinkStreamPhase,
        publisher: SessionRef,
        sequence: u32,
        connection_count: u64,
        payload_hash: [u8; 32],
        compact: Option<CompactChannelSinkPayload>,
        publisher_bytes: Vec<u8>,
        differential: bool,
    },
    Stats,
}

#[derive(Debug, PartialEq)]
pub enum Outbound {
    Ok,
    Error {
        code: String,
    },
    SessionAdded {
        ssrc: u32,
        connect_token: ConnectToken,
        streams: Vec<AssignedStream>,
        quic_port: u16,
        quic_tls_authentication: QuicTlsAuthentication,
        media_capabilities: u64,
    },
    Stats {
        node: Box<NodeMetrics>,
        workers: Vec<WorkerMetrics>,
    },
    IngressAbuse {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        generation: u64,
        cause: IngressAbuseCause,
    },
    MediaDisconnected {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        generation: u64,
    },
    MediaConnected {
        channel_id: u64,
        user_id: u64,
        session_id: String,
        generation: u64,
    },
    ChannelEmpty {
        channel_id: u64,
    },
    PublisherLayerWants {
        channel_id: u64,
        publisher: SessionRef,
        source: String,
        active_rids: Vec<String>,
    },
    MediaSinkState {
        channel_id: u64,
        subscriber: SessionRef,
        sinks: Vec<SinkStateWire>,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SinkStateWire {
    pub publisher: SessionRef,
    pub source: TrackSource,
    pub forwarded: bool,
    pub rid: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum SinkCanonicalError {
    InvalidChunk,
    StringTooLong {
        field: &'static str,
        len: usize,
        max: usize,
    },
    TooManyItems {
        tag: &'static str,
        count: usize,
        max: usize,
    },
}

#[derive(Debug, PartialEq, Eq)]
pub enum ControlDecodeError {
    InvalidField(&'static str),
    InvalidPayload(String),
    TooManyItems {
        field: &'static str,
        count: usize,
        max: usize,
    },
}

pub use sink_canonical::canonical_compact_channel_sink_payload;
