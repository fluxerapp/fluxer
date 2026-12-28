// SPDX-License-Identifier: AGPL-3.0-or-later

pub const VOICE_DAVE_PROTOCOL_VERSION: u16 = 2;
pub const VOICE_GATEWAY_VERSION: u32 = 9;
pub const VOICE_GATEWAY_VERSIONS: [u32; 2] = [8, 9];
pub const VOICE_GATEWAY_ENCODING: &str = "json";
pub const VOICE_DEFAULT_OPUS_PAYLOAD_TYPE: u32 = 120;
pub const VOICE_MEDIA_CAP_RELIABLE_KEYFRAME_STREAM: u64 = 1 << 1;
pub const VOICE_MEDIA_CAP_RFC6464_AUDIO_LEVEL: u64 = 1 << 2;
pub const VOICE_MEDIA_CAP_RFC2198_AUDIO_RED: u64 = 1 << 3;
pub const VOICE_MEDIA_CAP_DOWNLINK_PROBES: u64 = 1 << 4;
pub const VOICE_MEDIA_CAP_VIDEO_FEC: u64 = 1 << 5;
pub const VOICE_MEDIA_CAPABILITIES_REQUIRED: u64 = VOICE_MEDIA_CAP_RELIABLE_KEYFRAME_STREAM
    | VOICE_MEDIA_CAP_RFC6464_AUDIO_LEVEL
    | VOICE_MEDIA_CAP_RFC2198_AUDIO_RED;
pub const VOICE_MEDIA_CAPABILITIES_SUPPORTED: u64 =
    VOICE_MEDIA_CAPABILITIES_REQUIRED | VOICE_MEDIA_CAP_DOWNLINK_PROBES | VOICE_MEDIA_CAP_VIDEO_FEC;
pub const VOICE_CONNECT_TOKEN_BYTES: usize = 32;
pub const VOICE_EARLY_MEDIA_VERSION: u32 = 1;
pub const VOICE_EARLY_MEDIA_TOKEN_LEN_MAX: usize = 3072;
pub const VOICE_EARLY_MEDIA_BINDING_BYTES: usize = 32;
pub const VOICE_CERTIFICATE_SHA256_BYTES: usize = 32;
pub const VOICE_CERTIFICATE_SHA256S_MAX: usize = 2;
pub const VOICE_RTP_RID_BYTES_MAX: usize = 8;
pub const VOICE_VIDEO_LAYERS_PER_SOURCE_MAX: usize = 4;
pub const VOICE_VIDEO_FIELDS: [&str; 4] = ["audio_ssrc", "video_ssrc", "rtx_ssrc", "streams"];
pub const VOICE_VIDEO_SOURCE_FIELD: &str = "source";
pub const VOICE_VIDEO_REFUSED_FIELD: &str = "refused";
pub const VOICE_VIDEO_STREAM_FIELDS: [&str; 6] =
    ["ssrc", "type", "rid", "quality", "rtx_ssrc", "active"];
pub const VOICE_VIDEO_STREAM_LIMIT_FIELDS: [&str; 3] =
    ["max_bitrate", "max_framerate", "max_resolution"];
pub const VOICE_VIDEO_STREAM_DECLARED_FIELDS: [&str; 2] = ["max_framerate", "max_resolution"];
pub const VOICE_SPEAKING_DELAY_FIELD: &str = "delay";
pub const VOICE_CLIENT_FLAGS_NONE: u64 = 0;
pub const VOICE_CLIENT_PLATFORM_DESKTOP: u64 = 0;
pub const VOICE_CLIENT_PLATFORM_MOBILE: u64 = 1;
pub const VOICE_CLIENT_PLATFORM_PLAYSTATION: u64 = 3;
pub const VOICE_VIDEO_STREAM_TYPE: &str = "video";
pub const VOICE_CAMERA_VIDEO_CODECS: [&str; 3] = ["AV1", "H264", "VP8"];
pub const VOICE_BACKUP_VIDEO_CODECS: [&str; 2] = ["H264", "VP8"];
pub const VOICE_CAMERA_BACKUP_RID: &str = "b";
pub const VOICE_BACKUP_VIDEO_CODEC_STOP_MS: u32 = 10_000;
pub const VOICE_SESSION_UPDATE_AUDIO_CODEC_FIELD: &str = "audio_codec";
pub const VOICE_SESSION_UPDATE_VIDEO_CODEC_FIELD: &str = "video_codec";
pub const VOICE_SESSION_UPDATE_BACKUP_VIDEO_CODEC_FIELD: &str = "backup_video_codec";
pub const VOICE_SESSION_UPDATE_BACKUP_VIDEO_QUALITY_FIELD: &str = "backup_video_quality";
pub const VOICE_BACKUP_VIDEO_QUALITY_MAX: u8 = 100;
pub const VOICE_QOS_LIMITS_VERSION: u16 = 2;
pub const VOICE_QOS_RECEIVE_BUDGET_VERSION: u16 = 2;
pub const VOICE_IDENTIFY_QOS_LIMITS_FIELD: &str = "qos_limits";
pub const VOICE_READY_QOS_LIMITS_FIELD: &str = VOICE_IDENTIFY_QOS_LIMITS_FIELD;
pub const VOICE_VIDEO_BROADCAST_STREAM_QOS_FIELDS: [&str; 3] =
    ["max_resolution", "max_framerate", "max_bitrate"];
pub const VOICE_MIGRATE_VERSION: u16 = 1;
pub const VOICE_IDENTIFY_MIGRATE_FIELD: &str = "migrate";
pub const VOICE_IDENTIFY_MOVE_FIELD: &str = "move";
pub const VOICE_READY_MIGRATE_FIELD: &str = VOICE_IDENTIFY_MIGRATE_FIELD;
pub const VOICE_READY_MOVE_FIELD: &str = VOICE_IDENTIFY_MOVE_FIELD;
pub const VOICE_IDENTIFY_TOKEN_BYTES_MAX: usize = 4_096;
pub const VOICE_HELLO_FEATURES_FIELD: &str = "features";
pub const VOICE_IDENTIFY_FEATURES_FIELD: &str = "features";
pub const VOICE_FEATURE_AUDIO_DTX: &str = "audio.dtx.v1";
pub const VOICE_FEATURE_VIDEO_MAX_FPS: &str = "video.max_fps.v1";
pub const VOICE_FEATURE_SCREEN_RUNG2: &str = "screen.rung2.v1";
pub const VOICE_FEATURE_DIRECT: &str = "direct.v1";
pub const VOICE_FEATURE_VIDEO_SOURCE: &str = "video.source.v1";
pub const VOICE_NODE_FEATURES: [&str; 5] = [
    VOICE_FEATURE_AUDIO_DTX,
    VOICE_FEATURE_VIDEO_MAX_FPS,
    VOICE_FEATURE_SCREEN_RUNG2,
    VOICE_FEATURE_DIRECT,
    VOICE_FEATURE_VIDEO_SOURCE,
];
pub const VOICE_SESSION_FEATURES: [&str; 2] = [VOICE_FEATURE_AUDIO_DTX, VOICE_FEATURE_VIDEO_SOURCE];
pub const VOICE_IDENTIFY_FEATURES_MAX: usize = 16;
pub const VOICE_FEATURE_NAME_BYTES_MAX: usize = 64;
pub const VOICE_AUDIO_DTX_ENABLED_FIELD: &str = "enabled";
pub const VOICE_SINK_WANTS_MAX_FPS_FIELD: &str = "maxFps";
pub const VOICE_SINK_WANTS_MAX_FPS_MAX: u16 = 240;

pub fn voice_gateway_version_supported(version: u32) -> bool {
    VOICE_GATEWAY_VERSIONS.contains(&version)
}

pub fn voice_qos_limits_version(offered: u64) -> Option<u16> {
    negotiated_version(offered, VOICE_QOS_LIMITS_VERSION)
}

pub fn voice_migrate_version(offered: u64) -> Option<u16> {
    negotiated_version(offered, VOICE_MIGRATE_VERSION)
}

#[derive(Clone, Copy, Debug, Default, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub struct VoiceSessionFeatures {
    pub audio_dtx: bool,
    pub direct: bool,
    pub video_source: bool,
}

impl VoiceSessionFeatures {
    pub fn from_identify<'a>(offered: impl IntoIterator<Item = &'a str>) -> Option<Self> {
        let mut features = Self::default();
        let mut seen = 0usize;
        for name in offered {
            seen += 1;
            if seen > VOICE_IDENTIFY_FEATURES_MAX
                || name.is_empty()
                || name.len() > VOICE_FEATURE_NAME_BYTES_MAX
            {
                return None;
            }
            let slot = match name {
                VOICE_FEATURE_AUDIO_DTX => &mut features.audio_dtx,
                VOICE_FEATURE_DIRECT => &mut features.direct,
                VOICE_FEATURE_VIDEO_SOURCE => &mut features.video_source,
                _ => continue,
            };
            if *slot {
                return None;
            }
            *slot = true;
        }
        Some(features)
    }
}

fn negotiated_version(offered: u64, supported: u16) -> Option<u16> {
    (offered >= 1 && offered <= u64::from(u32::MAX))
        .then(|| supported.min(u16::try_from(offered).unwrap_or(u16::MAX)))
}

#[derive(Clone, Copy, Debug, Default, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum VoiceQosNegotiation {
    #[default]
    Legacy,
    Negotiated {
        version: u16,
    },
}

impl VoiceQosNegotiation {
    pub fn from_identify(offered: Option<u64>) -> Option<Self> {
        match offered {
            None => Some(Self::Legacy),
            Some(offered) => {
                voice_qos_limits_version(offered).map(|version| Self::Negotiated { version })
            }
        }
    }

    pub const fn is_negotiated(self) -> bool {
        matches!(self, Self::Negotiated { .. })
    }

    pub const fn version(self) -> Option<u16> {
        match self {
            Self::Legacy => None,
            Self::Negotiated { version } => Some(version),
        }
    }
}

#[derive(Clone, Copy, Debug, Default, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum VoiceMigrateNegotiation {
    #[default]
    Legacy,
    Negotiated {
        version: u16,
    },
}

impl VoiceMigrateNegotiation {
    pub fn from_identify(offered: Option<u64>, claim_present: bool) -> Option<Self> {
        match (offered, claim_present) {
            (None, _) => Some(Self::Legacy),
            (Some(_), false) => None,
            (Some(offered), true) => {
                voice_migrate_version(offered).map(|version| Self::Negotiated { version })
            }
        }
    }

    pub const fn is_negotiated(self) -> bool {
        matches!(self, Self::Negotiated { .. })
    }

    pub const fn version(self) -> Option<u16> {
        match self {
            Self::Legacy => None,
            Self::Negotiated { version } => Some(version),
        }
    }
}

pub fn voice_identify_migrate_fields_valid<'a>(fields: impl IntoIterator<Item = &'a str>) -> bool {
    let mut migrate_seen = false;
    let mut move_seen = false;
    let mut rest = Vec::new();
    for field in fields {
        if field == VOICE_IDENTIFY_MIGRATE_FIELD && !migrate_seen {
            migrate_seen = true;
        } else if field == VOICE_IDENTIFY_MOVE_FIELD && !move_seen {
            move_seen = true;
        } else {
            rest.push(field);
        }
    }
    (migrate_seen || !move_seen) && voice_identify_fields_valid(rest)
}

pub fn voice_video_frame_without_granted_limits(
    d: &serde_json::Value,
) -> Option<serde_json::Value> {
    let granted = |stream: &serde_json::Value| stream.get("max_bitrate").is_some();
    if !d["streams"]
        .as_array()
        .is_some_and(|streams| streams.iter().any(granted))
    {
        return None;
    }
    let mut d = d.clone();
    for stream in d["streams"]
        .as_array_mut()
        .into_iter()
        .flatten()
        .filter(|stream| granted(stream))
        .filter_map(serde_json::Value::as_object_mut)
    {
        *stream = std::mem::take(stream)
            .into_iter()
            .filter(|(field, _)| !VOICE_VIDEO_BROADCAST_STREAM_QOS_FIELDS.contains(&field.as_str()))
            .collect();
    }
    Some(d)
}

pub fn voice_video_frame_without_declared_limits(
    d: &serde_json::Value,
) -> Option<serde_json::Value> {
    let declared = |stream: &serde_json::Value| {
        stream.get("max_bitrate").is_none()
            && VOICE_VIDEO_STREAM_DECLARED_FIELDS
                .iter()
                .any(|field| stream.get(*field).is_some())
    };
    if !d["streams"]
        .as_array()
        .is_some_and(|streams| streams.iter().any(declared))
    {
        return None;
    }
    let mut d = d.clone();
    for stream in d["streams"]
        .as_array_mut()
        .into_iter()
        .flatten()
        .filter(|stream| declared(stream))
        .filter_map(serde_json::Value::as_object_mut)
    {
        *stream = std::mem::take(stream)
            .into_iter()
            .filter(|(field, _)| !VOICE_VIDEO_STREAM_DECLARED_FIELDS.contains(&field.as_str()))
            .collect();
    }
    Some(d)
}

pub fn voice_camera_backup_rid(source: VoiceMediaSource, rid: &str) -> bool {
    source == VoiceMediaSource::Camera && rid == VOICE_CAMERA_BACKUP_RID
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum VoiceMediaTransportMode {
    Hosted,
}

impl VoiceMediaTransportMode {
    pub const ALL: &[Self] = &[Self::Hosted];

    pub const fn member_name(self) -> &'static str {
        match self {
            Self::Hosted => "HOSTED",
        }
    }

    pub const fn wire_value(self) -> &'static str {
        match self {
            Self::Hosted => "hosted",
        }
    }

    pub fn from_wire_value(value: &str) -> Option<Self> {
        Self::ALL
            .iter()
            .copied()
            .find(|mode| mode.wire_value() == value)
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum VoiceMediaSource {
    Camera,
    Screen,
}

impl VoiceMediaSource {
    pub const ALL: &[Self] = &[Self::Camera, Self::Screen];

    pub const fn wire_value(self) -> &'static str {
        match self {
            Self::Camera => "camera",
            Self::Screen => "screen",
        }
    }

    pub const fn offer_type(self) -> &'static str {
        match self {
            Self::Camera => "video",
            Self::Screen => "screen",
        }
    }

    pub fn from_wire_value(value: &str) -> Option<Self> {
        Self::ALL
            .iter()
            .copied()
            .find(|source| source.wire_value() == value)
    }

    pub fn from_offer_type(value: &str) -> Option<Self> {
        Self::ALL
            .iter()
            .copied()
            .find(|source| source.offer_type() == value)
    }
}

pub fn voice_video_fields_valid<'a>(fields: impl IntoIterator<Item = &'a str>) -> bool {
    exact_field_set(fields, &VOICE_VIDEO_FIELDS)
}

pub fn voice_video_stream_fields_valid<'a>(fields: impl IntoIterator<Item = &'a str>) -> bool {
    field_set_with_optional(
        fields,
        &VOICE_VIDEO_STREAM_FIELDS,
        &VOICE_VIDEO_STREAM_LIMIT_FIELDS,
    )
    .is_some()
}

fn field_set_with_optional<'a, const N: usize, const M: usize>(
    fields: impl IntoIterator<Item = &'a str>,
    required: &[&str; N],
    optional: &[&str; M],
) -> Option<[bool; M]> {
    let mut seen = [false; N];
    let mut optional_seen = [false; M];
    for field in fields {
        let slot = if let Some(index) = required.iter().position(|name| *name == field) {
            &mut seen[index]
        } else {
            &mut optional_seen[optional.iter().position(|name| *name == field)?]
        };
        if *slot {
            return None;
        }
        *slot = true;
    }
    seen.iter().all(|present| *present).then_some(optional_seen)
}

fn exact_field_set<'a, const N: usize>(
    fields: impl IntoIterator<Item = &'a str>,
    known: &[&str; N],
) -> bool {
    exact_field_set_with(fields, known, &[])
}

fn exact_field_set_with<'a, const N: usize, const M: usize>(
    fields: impl IntoIterator<Item = &'a str>,
    known: &[&str; N],
    added: &[&str; M],
) -> bool {
    let mut seen = [false; N];
    let mut added_seen = [false; M];
    for field in fields {
        if let Some(index) = known.iter().position(|name| *name == field) {
            if seen[index] {
                return false;
            }
            seen[index] = true;
        } else if let Some(index) = added.iter().position(|name| *name == field) {
            if added_seen[index] {
                return false;
            }
            added_seen[index] = true;
        } else {
            return false;
        }
    }
    seen.iter().chain(added_seen.iter()).all(|present| *present)
}

pub const VOICE_IDENTIFY_FIELDS: [&str; 5] =
    ["server_id", "channel_id", "user_id", "session_id", "token"];
pub const VOICE_IDENTIFY_ENGINE_FIELD: &str = "engine";
pub const VOICE_IDENTIFY_EARLY_MEDIA_FIELD: &str = "early_media";
pub const VOICE_RESUME_FIELDS: [&str; 4] = ["server_id", "channel_id", "session_id", "token"];
pub const VOICE_RESUME_SEQ_ACK_FIELD: &str = "seq_ack";
pub const VOICE_SELECT_PROTOCOL_FIELDS: [&str; 2] = ["protocol", "data"];

pub fn voice_identify_fields_valid<'a>(fields: impl IntoIterator<Item = &'a str>) -> bool {
    let mut seen = [false; VOICE_IDENTIFY_FIELDS.len()];
    for field in fields {
        if field == VOICE_IDENTIFY_MIGRATE_FIELD || field == VOICE_IDENTIFY_MOVE_FIELD {
            return false;
        }
        if let Some(index) = VOICE_IDENTIFY_FIELDS
            .iter()
            .position(|known| *known == field)
        {
            seen[index] = true;
        }
    }
    seen.iter().all(|present| *present)
}

pub fn voice_select_protocol_fields_valid<'a>(fields: impl IntoIterator<Item = &'a str>) -> bool {
    let mut seen = [false; VOICE_SELECT_PROTOCOL_FIELDS.len()];
    for field in fields {
        if let Some(index) = VOICE_SELECT_PROTOCOL_FIELDS
            .iter()
            .position(|known| *known == field)
        {
            seen[index] = true;
        }
    }
    seen.iter().all(|present| *present)
}

pub const VOICE_STREAM_ROOM_PREFIX: &str = "stream_";

fn voice_snowflake(text: &str) -> bool {
    !text.is_empty()
        && text.len() <= 20
        && !text.starts_with('0')
        && text.bytes().all(|byte| byte.is_ascii_digit())
        && text.parse::<u64>().is_ok()
}

pub fn voice_stream_key_channel(key: &str) -> Option<&str> {
    let mut parts = key.split(':');
    let channel = match parts.next()? {
        "guild" => {
            let guild = parts.next()?;
            voice_snowflake(guild).then_some(())?;
            parts.next()?
        }
        "call" => parts.next()?,
        _ => return None,
    };
    let owner = parts.next()?;
    (parts.next().is_none() && voice_snowflake(channel) && voice_snowflake(owner))
        .then_some(channel)
}

pub fn voice_stream_media_session_id(room: &str) -> Option<u64> {
    let server = room.strip_prefix(VOICE_STREAM_ROOM_PREFIX)?;
    voice_snowflake(server)
        .then(|| server.parse::<u64>().ok())
        .flatten()
        .filter(|server| (2..=i64::MAX as u64).contains(server))
        .map(|server| server - 1)
}

pub fn voice_resume_fields_valid<'a>(fields: impl IntoIterator<Item = &'a str>) -> bool {
    let mut seen = [false; VOICE_RESUME_FIELDS.len()];
    for field in fields {
        if let Some(index) = VOICE_RESUME_FIELDS.iter().position(|known| *known == field) {
            seen[index] = true;
        }
    }
    seen.iter().all(|present| *present)
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum VoiceIdentifyEngine {
    Native,
}

impl VoiceIdentifyEngine {
    pub const ALL: &[Self] = &[Self::Native];

    pub const fn wire_value(self) -> &'static str {
        match self {
            Self::Native => "native",
        }
    }

    pub fn from_wire_value(value: &str) -> Option<Self> {
        Self::ALL
            .iter()
            .copied()
            .find(|engine| engine.wire_value() == value)
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub struct VoiceWebSocketEndpoint {
    pub case_name: &'static str,
    pub path: &'static str,
}

pub const VOICE_WEBSOCKET_ENDPOINT: VoiceWebSocketEndpoint = VoiceWebSocketEndpoint {
    case_name: "voice",
    path: "/voice",
};

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum VoiceSessionState {
    AwaitingIdentify,
    AwaitingSelectProtocol,
    Established,
}

impl VoiceSessionState {
    pub const ALL: &[Self] = &[
        Self::AwaitingIdentify,
        Self::AwaitingSelectProtocol,
        Self::Established,
    ];

    pub const fn case_name(self) -> &'static str {
        match self {
            Self::AwaitingIdentify => "awaiting-identify",
            Self::AwaitingSelectProtocol => "awaiting-select-protocol",
            Self::Established => "established",
        }
    }

    pub const fn erlang_atom(self) -> &'static str {
        match self {
            Self::AwaitingIdentify => "awaiting_identify",
            Self::AwaitingSelectProtocol => "awaiting_select_protocol",
            Self::Established => "established",
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum VoiceTransitionReason {
    NotAuthenticated,
    AlreadyAuthenticated,
    InvalidResumeOrder,
    InvalidSelectProtocolOrder,
    InvalidDAVEFrame,
    InvalidDAVEProposals,
    InvalidDAVETransitionReady,
    InvalidDAVECommitWelcome,
    UnknownOpcode,
}

impl VoiceTransitionReason {
    pub const fn case_name(self) -> &'static str {
        match self {
            Self::NotAuthenticated => "not-authenticated",
            Self::AlreadyAuthenticated => "already-authenticated",
            Self::InvalidResumeOrder => "invalid-resume-order",
            Self::InvalidSelectProtocolOrder => "invalid-select-protocol-order",
            Self::InvalidDAVEFrame => "invalid-dave-frame",
            Self::InvalidDAVEProposals => "invalid-dave-proposals",
            Self::InvalidDAVETransitionReady => "invalid-dave-transition-ready",
            Self::InvalidDAVECommitWelcome => "invalid-dave-commit-welcome",
            Self::UnknownOpcode => "unknown-opcode",
        }
    }

    pub const fn erlang_atom(self) -> &'static str {
        match self {
            Self::NotAuthenticated => "not_authenticated",
            Self::AlreadyAuthenticated => "already_authenticated",
            Self::InvalidResumeOrder => "invalid_resume_order",
            Self::InvalidSelectProtocolOrder => "invalid_select_protocol_order",
            Self::InvalidDAVEFrame => "invalid_dave_frame",
            Self::InvalidDAVEProposals => "invalid_dave_proposals",
            Self::InvalidDAVETransitionReady => "invalid_dave_transition_ready",
            Self::InvalidDAVECommitWelcome => "invalid_dave_commit_welcome",
            Self::UnknownOpcode => "unknown_opcode",
        }
    }

    pub const fn wire_reason(self) -> &'static str {
        match self {
            Self::NotAuthenticated | Self::AlreadyAuthenticated | Self::UnknownOpcode => "",
            Self::InvalidResumeOrder => "invalid_resume_order",
            Self::InvalidSelectProtocolOrder => "invalid_select_protocol_order",
            Self::InvalidDAVEFrame => "invalid_dave_frame",
            Self::InvalidDAVEProposals => "invalid_dave_proposals",
            Self::InvalidDAVETransitionReady => "invalid_dave_transition_ready",
            Self::InvalidDAVECommitWelcome => "invalid_dave_commit_welcome",
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum VoiceTransitionDisposition {
    Legal,
    Illegal {
        close_code: VoiceCloseCode,
        reason: VoiceTransitionReason,
    },
}

const fn illegal_voice_transition(
    close_code: VoiceCloseCode,
    reason: VoiceTransitionReason,
) -> VoiceTransitionDisposition {
    VoiceTransitionDisposition::Illegal { close_code, reason }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum VoiceOpcodeDirection {
    ClientToServer,
    ServerToClient,
    Bidirectional,
}

impl VoiceOpcodeDirection {
    pub const fn typescript_name(self) -> &'static str {
        match self {
            Self::ClientToServer => "client-to-server",
            Self::ServerToClient => "server-to-client",
            Self::Bidirectional => "bidirectional",
        }
    }

    pub const fn erlang_atom(self) -> &'static str {
        match self {
            Self::ClientToServer => "client_to_server",
            Self::ServerToClient => "server_to_client",
            Self::Bidirectional => "bidirectional",
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum VoiceOpcodeFrame {
    JsonText,
    Binary,
}

impl VoiceOpcodeFrame {
    pub const fn typescript_name(self) -> &'static str {
        match self {
            Self::JsonText => "json-text",
            Self::Binary => "binary",
        }
    }

    pub const fn erlang_atom(self) -> &'static str {
        match self {
            Self::JsonText => "json_text",
            Self::Binary => "binary",
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum VoiceOpcodeFamily {
    Standard,
    Dave,
}

impl VoiceOpcodeFamily {
    pub const fn typescript_name(self) -> &'static str {
        match self {
            Self::Standard => "standard",
            Self::Dave => "dave",
        }
    }

    pub const fn erlang_atom(self) -> &'static str {
        match self {
            Self::Standard => "standard",
            Self::Dave => "dave",
        }
    }
}

macro_rules! voice_opcodes {
    ($((
        $variant:ident,
        $value:literal,
        $name:literal,
        $erlang_atom:literal,
        $direction:ident,
        $frame:ident,
        $family:ident
    )),+ $(,)?) => {
        #[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
        pub enum VoiceOpcode {
            $($variant),+
        }

        #[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
        pub struct VoiceOpcodeSpec {
            pub opcode: VoiceOpcode,
            pub value: u8,
            pub name: &'static str,
            pub erlang_atom: &'static str,
            pub direction: VoiceOpcodeDirection,
            pub frame: VoiceOpcodeFrame,
            pub family: VoiceOpcodeFamily,
        }

        impl VoiceOpcode {
            pub const ALL: &'static [Self] = &[$(Self::$variant),+];

            pub const fn spec(self) -> VoiceOpcodeSpec {
                match self {
                    $(Self::$variant => VoiceOpcodeSpec {
                        opcode: Self::$variant,
                        value: $value,
                        name: $name,
                        erlang_atom: $erlang_atom,
                        direction: VoiceOpcodeDirection::$direction,
                        frame: VoiceOpcodeFrame::$frame,
                        family: VoiceOpcodeFamily::$family,
                    }),+
                }
            }

            pub const fn value(self) -> u8 {
                self.spec().value
            }

            pub const fn from_value(value: u32) -> Option<Self> {
                match value {
                    $($value => Some(Self::$variant),)+
                    _ => None,
                }
            }

            pub const fn name(self) -> &'static str {
                self.spec().name
            }

            pub const fn erlang_atom(self) -> &'static str {
                self.spec().erlang_atom
            }

            pub const fn direction(self) -> VoiceOpcodeDirection {
                self.spec().direction
            }

            pub const fn frame(self) -> VoiceOpcodeFrame {
                self.spec().frame
            }

            pub const fn family(self) -> VoiceOpcodeFamily {
                self.spec().family
            }

            pub const fn is_client_to_server(self) -> bool {
                matches!(
                    self.direction(),
                    VoiceOpcodeDirection::ClientToServer | VoiceOpcodeDirection::Bidirectional
                )
            }

            pub const fn is_server_to_client(self) -> bool {
                matches!(
                    self.direction(),
                    VoiceOpcodeDirection::ServerToClient | VoiceOpcodeDirection::Bidirectional
                )
            }

            pub const fn is_dave(self) -> bool {
                matches!(self.family(), VoiceOpcodeFamily::Dave)
            }

            pub const fn qos_version_required(self) -> Option<u16> {
                match self {
                    Self::MediaSinkState => Some(VOICE_QOS_RECEIVE_BUDGET_VERSION),
                    Self::MediaLimits | Self::MediaLimitsAck | Self::MediaReceiveReport => Some(1),
                    _ => None,
                }
            }

            pub const fn allowed_for(self, negotiation: VoiceQosNegotiation) -> bool {
                match (self.qos_version_required(), negotiation) {
                    (None, _) => true,
                    (Some(_), VoiceQosNegotiation::Legacy) => false,
                    (Some(required), VoiceQosNegotiation::Negotiated { version }) => {
                        version >= required
                    }
                }
            }

            pub const fn requires_migrate_negotiation(self) -> bool {
                matches!(
                    self,
                    Self::Move | Self::MoveStatus | Self::MoveSwitch | Self::MoveTracks
                )
            }

            pub const fn requires_direct_negotiation(self) -> bool {
                matches!(
                    self,
                    Self::DirectPrepare
                        | Self::DirectOffer
                        | Self::DirectCandidate
                        | Self::DirectStatus
                        | Self::DirectSwitch
                        | Self::DirectEnd
                        | Self::DirectConsent
                        | Self::DirectIceServers
                        | Self::DirectAvailability
                        | Self::DirectGrant
                )
            }

            pub const fn inbound_transition_direct(
                self,
                state: VoiceSessionState,
                frame: VoiceOpcodeFrame,
                qos: VoiceQosNegotiation,
                migrate: VoiceMigrateNegotiation,
                direct: bool,
            ) -> VoiceTransitionDisposition {
                if self.requires_direct_negotiation() && !direct {
                    return illegal_voice_transition(
                        VoiceCloseCode::UnknownOpcode,
                        VoiceTransitionReason::UnknownOpcode,
                    );
                }
                if self.requires_direct_negotiation()
                    && self.is_client_to_server()
                    && matches!(state, VoiceSessionState::Established)
                    && matches!(frame, VoiceOpcodeFrame::JsonText)
                {
                    return VoiceTransitionDisposition::Legal;
                }
                self.inbound_transition_with(state, frame, qos, migrate)
            }

            pub const fn inbound_transition_with(
                self,
                state: VoiceSessionState,
                frame: VoiceOpcodeFrame,
                qos: VoiceQosNegotiation,
                migrate: VoiceMigrateNegotiation,
            ) -> VoiceTransitionDisposition {
                if migrate.is_negotiated() && matches!(frame, VoiceOpcodeFrame::JsonText) {
                    let legal = match self {
                        Self::MoveStatus => matches!(
                            state,
                            VoiceSessionState::AwaitingSelectProtocol
                                | VoiceSessionState::Established
                        ),
                        Self::MoveTracks => matches!(state, VoiceSessionState::Established),
                        _ => false,
                    };
                    if legal {
                        return VoiceTransitionDisposition::Legal;
                    }
                }
                self.inbound_transition_for(state, frame, qos)
            }

            pub const fn inbound_transition_for(
                self,
                state: VoiceSessionState,
                frame: VoiceOpcodeFrame,
                negotiation: VoiceQosNegotiation,
            ) -> VoiceTransitionDisposition {
                let negotiated_client_op = negotiation.is_negotiated()
                    && matches!(self, Self::MediaLimitsAck | Self::MediaReceiveReport);
                if negotiated_client_op
                    && matches!(state, VoiceSessionState::Established)
                    && matches!(frame, VoiceOpcodeFrame::JsonText)
                {
                    return VoiceTransitionDisposition::Legal;
                }
                self.inbound_transition(state, frame)
            }

            pub const fn inbound_transition(
                self,
                state: VoiceSessionState,
                frame: VoiceOpcodeFrame,
            ) -> VoiceTransitionDisposition {
                match state {
                    VoiceSessionState::AwaitingIdentify => {
                        self.awaiting_identify_transition(frame)
                    }
                    VoiceSessionState::AwaitingSelectProtocol => {
                        self.awaiting_select_protocol_transition(frame)
                    }
                    VoiceSessionState::Established => self.established_transition(frame),
                }
            }

            const fn awaiting_identify_transition(
                self,
                frame: VoiceOpcodeFrame,
            ) -> VoiceTransitionDisposition {
                if matches!(frame, VoiceOpcodeFrame::JsonText)
                    && matches!(self, Self::Identify | Self::Resume | Self::Heartbeat)
                {
                    return VoiceTransitionDisposition::Legal;
                }
                illegal_voice_transition(
                    VoiceCloseCode::NotAuthenticated,
                    VoiceTransitionReason::NotAuthenticated,
                )
            }

            const fn awaiting_select_protocol_transition(
                self,
                frame: VoiceOpcodeFrame,
            ) -> VoiceTransitionDisposition {
                if matches!(frame, VoiceOpcodeFrame::Binary) {
                    return illegal_voice_transition(
                        VoiceCloseCode::BadRequest,
                        VoiceTransitionReason::InvalidSelectProtocolOrder,
                    );
                }
                match self {
                    Self::SelectProtocol
                    | Self::Heartbeat
                    | Self::SessionUpdate
                    | Self::VoiceBackendVersion => VoiceTransitionDisposition::Legal,
                    Self::Identify => illegal_voice_transition(
                        VoiceCloseCode::AlreadyAuthenticated,
                        VoiceTransitionReason::AlreadyAuthenticated,
                    ),
                    Self::Resume => illegal_voice_transition(
                        VoiceCloseCode::BadRequest,
                        VoiceTransitionReason::InvalidResumeOrder,
                    ),
                    _ => illegal_voice_transition(
                        VoiceCloseCode::BadRequest,
                        VoiceTransitionReason::InvalidSelectProtocolOrder,
                    ),
                }
            }

            const fn established_transition(
                self,
                frame: VoiceOpcodeFrame,
            ) -> VoiceTransitionDisposition {
                match frame {
                    VoiceOpcodeFrame::JsonText => self.established_json_transition(),
                    VoiceOpcodeFrame::Binary => self.established_binary_transition(),
                }
            }

            const fn established_json_transition(self) -> VoiceTransitionDisposition {
                match self {
                    Self::Heartbeat
                    | Self::Speaking
                    | Self::Video
                    | Self::SessionUpdate
                    | Self::MediaSinkWants
                    | Self::VoiceBackendVersion
                    | Self::DaveTransitionReady
                    | Self::MlsInvalidCommitWelcome
                    | Self::NoRoute => VoiceTransitionDisposition::Legal,
                    Self::SelectProtocol => illegal_voice_transition(
                        VoiceCloseCode::BadRequest,
                        VoiceTransitionReason::InvalidSelectProtocolOrder,
                    ),
                    Self::Identify => illegal_voice_transition(
                        VoiceCloseCode::AlreadyAuthenticated,
                        VoiceTransitionReason::AlreadyAuthenticated,
                    ),
                    Self::Resume => illegal_voice_transition(
                        VoiceCloseCode::BadRequest,
                        VoiceTransitionReason::InvalidResumeOrder,
                    ),
                    Self::DavePrepareTransition | Self::DavePrepareEpoch => illegal_voice_transition(
                        VoiceCloseCode::DecodeError,
                        VoiceTransitionReason::InvalidDAVEFrame,
                    ),
                    _ => illegal_voice_transition(
                        VoiceCloseCode::UnknownOpcode,
                        VoiceTransitionReason::UnknownOpcode,
                    ),
                }
            }

            const fn established_binary_transition(self) -> VoiceTransitionDisposition {
                match self {
                    Self::MlsKeyPackage | Self::MlsCommitWelcome | Self::MlsCommitWelcomeChunk => {
                        VoiceTransitionDisposition::Legal
                    }
                    Self::DavePrepareTransition | Self::DavePrepareEpoch => illegal_voice_transition(
                        VoiceCloseCode::DecodeError,
                        VoiceTransitionReason::InvalidDAVEFrame,
                    ),
                    Self::MlsProposals => illegal_voice_transition(
                        VoiceCloseCode::DecodeError,
                        VoiceTransitionReason::InvalidDAVEProposals,
                    ),
                    Self::DaveTransitionReady => illegal_voice_transition(
                        VoiceCloseCode::DecodeError,
                        VoiceTransitionReason::InvalidDAVETransitionReady,
                    ),
                    Self::MlsInvalidCommitWelcome => illegal_voice_transition(
                        VoiceCloseCode::DecodeError,
                        VoiceTransitionReason::InvalidDAVECommitWelcome,
                    ),
                    _ => illegal_voice_transition(
                        VoiceCloseCode::UnknownOpcode,
                        VoiceTransitionReason::UnknownOpcode,
                    ),
                }
            }
        }
    };
}

voice_opcodes!(
    (
        Identify,
        0,
        "IDENTIFY",
        "identify",
        ClientToServer,
        JsonText,
        Standard
    ),
    (
        SelectProtocol,
        1,
        "SELECT_PROTOCOL",
        "select_protocol",
        ClientToServer,
        JsonText,
        Standard
    ),
    (
        Ready,
        2,
        "READY",
        "ready",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        Heartbeat,
        3,
        "HEARTBEAT",
        "heartbeat",
        Bidirectional,
        JsonText,
        Standard
    ),
    (
        SessionDescription,
        4,
        "SESSION_DESCRIPTION",
        "session_description",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        Speaking,
        5,
        "SPEAKING",
        "speaking",
        Bidirectional,
        JsonText,
        Standard
    ),
    (
        HeartbeatAck,
        6,
        "HEARTBEAT_ACK",
        "heartbeat_ack",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        Resume,
        7,
        "RESUME",
        "resume",
        ClientToServer,
        JsonText,
        Standard
    ),
    (
        Hello,
        8,
        "HELLO",
        "hello",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        Resumed,
        9,
        "RESUMED",
        "resumed",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        ClientsConnect,
        11,
        "CLIENTS_CONNECT",
        "clients_connect",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        Video,
        12,
        "VIDEO",
        "video",
        Bidirectional,
        JsonText,
        Standard
    ),
    (
        ClientDisconnect,
        13,
        "CLIENT_DISCONNECT",
        "client_disconnect",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        SessionUpdate,
        14,
        "SESSION_UPDATE",
        "session_update",
        Bidirectional,
        JsonText,
        Standard
    ),
    (
        MediaSinkWants,
        15,
        "MEDIA_SINK_WANTS",
        "media_sink_wants",
        Bidirectional,
        JsonText,
        Standard
    ),
    (
        VoiceBackendVersion,
        16,
        "VOICE_BACKEND_VERSION",
        "voice_backend_version",
        Bidirectional,
        JsonText,
        Standard
    ),
    (
        ClientFlags,
        18,
        "CLIENT_FLAGS",
        "client_flags",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        SpeedTest,
        19,
        "SPEED_TEST",
        "speed_test",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        ClientPlatform,
        20,
        "CLIENT_PLATFORM",
        "client_platform",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        DavePrepareTransition,
        21,
        "DAVE_PREPARE_TRANSITION",
        "dave_prepare_transition",
        ServerToClient,
        JsonText,
        Dave
    ),
    (
        DaveExecuteTransition,
        22,
        "DAVE_EXECUTE_TRANSITION",
        "dave_execute_transition",
        ServerToClient,
        JsonText,
        Dave
    ),
    (
        DaveTransitionReady,
        23,
        "DAVE_TRANSITION_READY",
        "dave_transition_ready",
        ClientToServer,
        JsonText,
        Dave
    ),
    (
        DavePrepareEpoch,
        24,
        "DAVE_PREPARE_EPOCH",
        "dave_prepare_epoch",
        ServerToClient,
        JsonText,
        Dave
    ),
    (
        MlsExternalSenderPackage,
        25,
        "MLS_EXTERNAL_SENDER_PACKAGE",
        "mls_external_sender_package",
        ServerToClient,
        Binary,
        Dave
    ),
    (
        MlsKeyPackage,
        26,
        "MLS_KEY_PACKAGE",
        "mls_key_package",
        ClientToServer,
        Binary,
        Dave
    ),
    (
        MlsProposals,
        27,
        "MLS_PROPOSALS",
        "mls_proposals",
        ServerToClient,
        Binary,
        Dave
    ),
    (
        MlsCommitWelcome,
        28,
        "MLS_COMMIT_WELCOME",
        "mls_commit_welcome",
        ClientToServer,
        Binary,
        Dave
    ),
    (
        MlsAnnounceCommit,
        29,
        "MLS_ANNOUNCE_COMMIT",
        "mls_announce_commit",
        ServerToClient,
        Binary,
        Dave
    ),
    (
        MlsWelcome,
        30,
        "MLS_WELCOME",
        "mls_welcome",
        ServerToClient,
        Binary,
        Dave
    ),
    (
        MlsInvalidCommitWelcome,
        31,
        "MLS_INVALID_COMMIT_WELCOME",
        "mls_invalid_commit_welcome",
        ClientToServer,
        JsonText,
        Dave
    ),
    (
        NoRoute,
        32,
        "NO_ROUTE",
        "no_route",
        ClientToServer,
        JsonText,
        Standard
    ),
    (
        DirectPrepare,
        33,
        "DIRECT_PREPARE",
        "direct_prepare",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        DirectOffer,
        34,
        "DIRECT_OFFER",
        "direct_offer",
        Bidirectional,
        JsonText,
        Standard
    ),
    (
        DirectCandidate,
        35,
        "DIRECT_CANDIDATE",
        "direct_candidate",
        Bidirectional,
        JsonText,
        Standard
    ),
    (
        DirectStatus,
        36,
        "DIRECT_STATUS",
        "direct_status",
        ClientToServer,
        JsonText,
        Standard
    ),
    (
        DirectSwitch,
        37,
        "DIRECT_SWITCH",
        "direct_switch",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        DirectEnd,
        38,
        "DIRECT_END",
        "direct_end",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        MediaLimits,
        39,
        "MEDIA_LIMITS",
        "media_limits",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        MediaLimitsAck,
        40,
        "MEDIA_LIMITS_ACK",
        "media_limits_ack",
        ClientToServer,
        JsonText,
        Standard
    ),
    (
        MediaReceiveReport,
        41,
        "MEDIA_RECEIVE_REPORT",
        "media_receive_report",
        ClientToServer,
        JsonText,
        Standard
    ),
    (Move, 42, "MOVE", "move", ServerToClient, JsonText, Standard),
    (
        MoveStatus,
        43,
        "MOVE_STATUS",
        "move_status",
        ClientToServer,
        JsonText,
        Standard
    ),
    (
        MoveSwitch,
        44,
        "MOVE_SWITCH",
        "move_switch",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        MoveTracks,
        45,
        "MOVE_TRACKS",
        "move_tracks",
        ClientToServer,
        JsonText,
        Standard
    ),
    (
        MediaSinkState,
        46,
        "MEDIA_SINK_STATE",
        "media_sink_state",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        AudioDtx,
        47,
        "AUDIO_DTX",
        "audio_dtx",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        MlsCommitWelcomeChunk,
        48,
        "MLS_COMMIT_WELCOME_CHUNK",
        "mls_commit_welcome_chunk",
        ClientToServer,
        Binary,
        Dave
    ),
    (
        DirectConsent,
        49,
        "DIRECT_CONSENT",
        "direct_consent",
        ClientToServer,
        JsonText,
        Standard
    ),
    (
        DirectIceServers,
        50,
        "DIRECT_ICE_SERVERS",
        "direct_ice_servers",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        DirectAvailability,
        51,
        "DIRECT_AVAILABILITY",
        "direct_availability",
        ServerToClient,
        JsonText,
        Standard
    ),
    (
        DirectGrant,
        52,
        "DIRECT_GRANT",
        "direct_grant",
        ServerToClient,
        JsonText,
        Standard
    ),
);

macro_rules! voice_close_codes {
    ($(($variant:ident, $value:literal, $name:literal)),+ $(,)?) => {
        #[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
        #[repr(u16)]
        pub enum VoiceCloseCode {
            $($variant = $value),+
        }

        #[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
        pub struct VoiceCloseCodeSpec {
            pub close_code: VoiceCloseCode,
            pub value: u16,
            pub name: &'static str,
        }

        impl VoiceCloseCode {
            pub const ALL: &'static [Self] = &[$(Self::$variant),+];

            pub const fn spec(self) -> VoiceCloseCodeSpec {
                match self {
                    $(Self::$variant => VoiceCloseCodeSpec {
                        close_code: Self::$variant,
                        value: $value,
                        name: $name,
                    }),+
                }
            }

            pub const fn value(self) -> u16 {
                self.spec().value
            }

            pub const fn from_value(value: u16) -> Option<Self> {
                match value {
                    $($value => Some(Self::$variant),)+
                    _ => None,
                }
            }

            pub const fn name(self) -> &'static str {
                self.spec().name
            }

            pub const fn case_name(self) -> &'static str {
                match self {
                    Self::UnknownOpcode => "unknown-opcode",
                    Self::DecodeError => "decode-error",
                    Self::NotAuthenticated => "not-authenticated",
                    Self::AuthenticationFailed => "authentication-failed",
                    Self::AlreadyAuthenticated => "already-authenticated",
                    Self::SessionNoLongerValid => "session-no-longer-valid",
                    Self::SessionTimeout => "session-timeout",
                    Self::ServerNotFound => "server-not-found",
                    Self::UnknownProtocol => "unknown-protocol",
                    Self::WebrtcCrashed => "webrtc-crashed",
                    Self::Disconnected => "disconnected",
                    Self::VoiceServerCrashed => "voice-server-crashed",
                    Self::UnknownEncryptionMode => "unknown-encryption-mode",
                    Self::DaveRequired => "dave-required",
                    Self::BadRequest => "bad-request",
                    Self::RateLimited => "rate-limited",
                    Self::DisconnectedAll => "disconnected-all",
                    Self::VoiceSessionMoved => "voice-session-moved",
                    Self::RoomKindMismatch => "room-kind-mismatch",
                }
            }

            pub const fn extension(self) -> bool {
                matches!(self, Self::VoiceSessionMoved | Self::RoomKindMismatch)
            }

            pub const fn resumes(self) -> bool {
                matches!(self, Self::WebrtcCrashed | Self::VoiceServerCrashed)
            }

            pub const fn requires_migrate_negotiation(self) -> bool {
                matches!(self, Self::VoiceSessionMoved)
            }

            pub const fn for_migrate(self, negotiation: VoiceMigrateNegotiation) -> Self {
                if self.requires_migrate_negotiation() && !negotiation.is_negotiated() {
                    Self::SessionNoLongerValid
                } else {
                    self
                }
            }
        }
    };
}

voice_close_codes!(
    (UnknownOpcode, 4001, "UNKNOWN_OPCODE"),
    (DecodeError, 4002, "DECODE_ERROR"),
    (NotAuthenticated, 4003, "NOT_AUTHENTICATED"),
    (AuthenticationFailed, 4004, "AUTHENTICATION_FAILED"),
    (AlreadyAuthenticated, 4005, "ALREADY_AUTHENTICATED"),
    (SessionNoLongerValid, 4006, "SESSION_NO_LONGER_VALID"),
    (SessionTimeout, 4009, "SESSION_TIMEOUT"),
    (ServerNotFound, 4011, "SERVER_NOT_FOUND"),
    (UnknownProtocol, 4012, "UNKNOWN_PROTOCOL"),
    (WebrtcCrashed, 4013, "WEBRTC_CRASHED"),
    (Disconnected, 4014, "DISCONNECTED"),
    (VoiceServerCrashed, 4015, "VOICE_SERVER_CRASHED"),
    (UnknownEncryptionMode, 4016, "UNKNOWN_ENCRYPTION_MODE"),
    (DaveRequired, 4017, "DAVE_REQUIRED"),
    (BadRequest, 4020, "BAD_REQUEST"),
    (RateLimited, 4021, "RATE_LIMITED"),
    (DisconnectedAll, 4022, "DISCONNECTED_ALL"),
    (VoiceSessionMoved, 4024, "VOICE_SESSION_MOVED"),
    (RoomKindMismatch, 4025, "ROOM_KIND_MISMATCH"),
);
