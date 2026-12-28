// SPDX-License-Identifier: AGPL-3.0-or-later

use std::net::{IpAddr, SocketAddr};

use bytes::{Buf, BufMut, BytesMut};
use serde::{Deserialize, Serialize};
use serde_json::Value;

use crate::media_contract::{
    CONTROL_DIRECT_HELLO, CONTROL_DIRECT_HELLO_ACK, CONTROL_DIRECT_WANTS, CONTROL_MESSAGE_LEN_MAX,
    CONTROL_REQUEST_KEYFRAME, MEDIA_DATAGRAM_LEN_MAX, RTP_DYNAMIC_PAYLOAD_TYPE_MIN,
    RTP_PAYLOAD_TYPE_MAX, VOICE_VIDEO_CODECS,
};
use crate::qos::{MaxResolution, wire_enum};
use crate::quic::framing::{
    FramingError, control_frame_bounds, read_varint, varint_len, write_varint,
};
use crate::signalling::VOICE_RTP_RID_BYTES_MAX;

pub const VOICE_DIRECT_ID_BYTES: usize = 16;
pub const VOICE_DIRECT_ID_HEX_LEN: usize = VOICE_DIRECT_ID_BYTES * 2;
pub const VOICE_DIRECT_PROBE_MS_MIN: u32 = 3_000;
pub const VOICE_DIRECT_PROBE_MS_MAX: u32 = 20_000;
pub const VOICE_DIRECT_PROBE_MS_DEFAULT: u32 = 8_000;
pub const VOICE_DIRECT_ENTER_MS: u32 = 2_000;
pub const VOICE_DIRECT_LEAVE_MS: u32 = 2_000;
pub const VOICE_DIRECT_STANDBY_MS_MAX: u32 = 30_000;
pub const VOICE_DIRECT_STABLE_MS: u32 = 5_000;
pub const VOICE_DIRECT_SILENCE_MS: u32 = 1_500;
pub const VOICE_DIRECT_RENOMINATE_MS: u32 = 500;
pub const VOICE_DIRECT_KEEP_ALIVE_MS: u32 = 250;
pub const VOICE_DIRECT_IDLE_MS: u32 = 15_000;
pub const VOICE_DIRECT_HELLO_MS: u32 = 2_000;
pub const VOICE_DIRECT_ATTEMPTS_MAX_MIN: u32 = 1;
pub const VOICE_DIRECT_ATTEMPTS_MAX_DEFAULT: u32 = 3;
pub const VOICE_DIRECT_ATTEMPTS_MAX_CEILING: u32 = 5;
pub const VOICE_DIRECT_RETRY_MS: [u32; 3] = [20_000, 60_000, 180_000];
pub const VOICE_DIRECT_MESH_RETRY_MS: [u32; 3] = [5_000, 20_000, 60_000];
pub const VOICE_DIRECT_ATTEMPT_RESET_MS: u32 = 60_000;
pub const VOICE_DIRECT_UNREACHABLE_RETRY_MS: u32 = 120_000;
pub const VOICE_DIRECT_UNREACHABLE_RETRIES_PER_HOUR: u32 = 10;
pub const VOICE_DIRECT_SWITCHES_MAX: u32 = 24;
pub const VOICE_DIRECT_SWITCH_WINDOW_MS: u32 = 3_600_000;
pub const VOICE_DIRECT_ICE_RESTARTS_MAX: u32 = 8;
pub const VOICE_DIRECT_ICE_RESTART_WINDOW_MS: u32 = 600_000;
pub const VOICE_DIRECT_UFRAG_LEN_MIN: usize = 4;
pub const VOICE_DIRECT_UFRAG_LEN_MAX: usize = 32;
pub const VOICE_DIRECT_UFRAG_LEN_LOCAL: usize = 8;
pub const VOICE_DIRECT_PWD_LEN_MIN: usize = 22;
pub const VOICE_DIRECT_PWD_LEN_MAX: usize = 64;
pub const VOICE_DIRECT_PWD_LEN_LOCAL: usize = 24;
pub const VOICE_DIRECT_FINGERPRINT_HEX_LEN: usize = 64;
pub const VOICE_DIRECT_FOUNDATION_LEN_MIN: usize = 1;
pub const VOICE_DIRECT_FOUNDATION_LEN_MAX: usize = 32;
pub const VOICE_DIRECT_REMOTE_CANDIDATES_MAX: usize = 32;
pub const VOICE_DIRECT_LOCAL_HOST_CANDIDATES_MAX: usize = 8;
pub const VOICE_DIRECT_LOCAL_SRFLX_CANDIDATES_MAX: usize = 2;
pub const VOICE_DIRECT_LOCAL_RELAY_CANDIDATES_MAX: usize = 2;
pub const VOICE_DIRECT_LOCAL_CANDIDATES_MAX: usize = VOICE_DIRECT_LOCAL_HOST_CANDIDATES_MAX
    + VOICE_DIRECT_LOCAL_SRFLX_CANDIDATES_MAX
    + VOICE_DIRECT_LOCAL_RELAY_CANDIDATES_MAX;
pub const VOICE_DIRECT_HOST_SOCKETS_MAX: usize = 8;
pub const VOICE_DIRECT_RELAY_SOCKETS_PER_FAMILY_MAX: usize = 2;
pub const VOICE_DIRECT_PAIRS_MAX: usize = 64;
pub const VOICE_DIRECT_PACING_MS: u32 = 50;
pub const VOICE_DIRECT_CHECK_RTO_MS: u32 = 500;
pub const VOICE_DIRECT_CHECK_TRANSMISSIONS_MAX: u32 = 5;
pub const VOICE_DIRECT_UNKNOWN_SOURCE_PROBE_MS: u32 = 200;
pub const VOICE_DIRECT_UNKNOWN_SOURCES_MAX: usize = 4;
pub const VOICE_DIRECT_BACKUP_PAIRS_MAX: usize = 2;
pub const VOICE_DIRECT_BACKUP_PING_MS: u32 = 2_500;
pub const VOICE_DIRECT_CONSENT_INTERVAL_MS: u32 = 5_000;
pub const VOICE_DIRECT_CONSENT_JITTER_PERMILLE: u32 = 200;
pub const VOICE_DIRECT_CONSENT_EXPIRY_MS: u32 = 30_000;
pub const VOICE_DIRECT_END_OF_CANDIDATES_MS: u32 = 10_000;
pub const VOICE_DIRECT_TURN_LIFETIME_S: u32 = 600;
pub const VOICE_DIRECT_TURN_REFRESH_BEFORE_S: u32 = 60;
pub const VOICE_DIRECT_TURN_PERMISSION_REFRESH_S: u32 = 240;
pub const VOICE_DIRECT_TURN_CHANNEL_REFRESH_S: u32 = 480;
pub const VOICE_DIRECT_TURN_CLOSE_MS: u32 = 1_000;
pub const VOICE_DIRECT_ICE_TTL_S_MIN: u32 = 1_800;
pub const VOICE_DIRECT_ICE_TTL_S_MAX: u32 = 86_400;
pub const VOICE_DIRECT_ICE_TTL_S_DEFAULT: u32 = 3_600;
pub const VOICE_DIRECT_ICE_RENEW_BEFORE_MS: u64 = 300_000;
pub const VOICE_DIRECT_ICE_EXPIRES_MS_MAX: u64 = VOICE_DIRECT_ICE_TTL_S_MAX as u64 * 1_000;
pub const VOICE_DIRECT_RETRY_AFTER_MS_MAX: u32 = 600_000;
pub const VOICE_DIRECT_STATUS_PER_SECOND_MAX: u32 = 4;
pub const VOICE_DIRECT_CONSENT_PER_SECOND_MAX: u32 = 2;
pub const VOICE_DIRECT_CONSENT_SEQ_MAX: u64 = (1 << 53) - 1;
pub const VOICE_DIRECT_RING_HOLD_MS_MAX: u32 = VOICE_DIRECT_STANDBY_MS_MAX;
pub const VOICE_DIRECT_WANTS_PER_SECOND_MAX: u32 = 4;
pub const VOICE_DIRECT_ICE_SERVERS_MAX: usize = 4;
pub const VOICE_DIRECT_ICE_URLS_MAX: usize = 4;
pub const VOICE_DIRECT_ICE_URL_BYTES_MAX: usize = 256;
pub const VOICE_DIRECT_ICE_CREDENTIAL_BYTES_MAX: usize = 256;
pub const VOICE_DIRECT_PEER_VIDEO_MAX: usize = 3;
pub const VOICE_DIRECT_GRANT_MAX: usize = 8;
pub const VOICE_DIRECT_MESH_MEMBERS_MAX: usize = 4;
pub const VOICE_DIRECT_LINKS_MAX: usize = VOICE_DIRECT_MESH_MEMBERS_MAX - 1;
pub const VOICE_DIRECT_MTU: u16 = 1_200;
pub const VOICE_DIRECT_DATAGRAM_LEN_MAX: usize = MEDIA_DATAGRAM_LEN_MAX;
pub const VOICE_DIRECT_NACK_MAP_MAX: usize = 2_048;
pub const VOICE_DIRECT_KEYFRAME_STREAMS_MAX: u32 = 8;
pub const VOICE_DIRECT_INGRESS_BUCKET_PERMILLE: u64 = 1_500;
pub const VOICE_DIRECT_INGRESS_VIOLATIONS_MAX: u32 = 8;
pub const VOICE_DIRECT_INGRESS_WINDOW_MS: u32 = 10_000;
pub const VOICE_DIRECT_CERT_VALIDITY_S: u64 = 24 * 60 * 60;
pub const VOICE_DIRECT_USER_ID_BYTES_MAX: usize = 20;
pub const VOICE_DIRECT_CONNECTION_ID_BYTES_MAX: usize = 32;
pub const VOICE_DIRECT_TURN_CHANNEL_DATA_HEADER_LEN: usize = 4;
pub const VOICE_DIRECT_IPV6_UDP_OVERHEAD_LEN: usize = 48;
pub const VOICE_DIRECT_IPV6_MIN_MTU: usize = 1_280;
pub const VOICE_DIRECT_AUDIO_CODEC: &str = "opus";

const _: () = assert!(VOICE_DIRECT_RETRY_MS.len() as u32 >= VOICE_DIRECT_ATTEMPTS_MAX_DEFAULT);
const _: () = assert!(VOICE_DIRECT_ATTEMPTS_MAX_MIN <= VOICE_DIRECT_ATTEMPTS_MAX_DEFAULT);
const _: () = assert!(VOICE_DIRECT_ATTEMPTS_MAX_DEFAULT <= VOICE_DIRECT_ATTEMPTS_MAX_CEILING);
const _: () = assert!(VOICE_DIRECT_MESH_RETRY_MS.len() == VOICE_DIRECT_RETRY_MS.len());
const _: () = assert!(VOICE_DIRECT_PROBE_MS_DEFAULT >= VOICE_DIRECT_PROBE_MS_MIN);
const _: () = assert!(VOICE_DIRECT_PROBE_MS_DEFAULT <= VOICE_DIRECT_PROBE_MS_MAX);
const _: () = assert!(VOICE_DIRECT_ICE_TTL_S_DEFAULT >= VOICE_DIRECT_ICE_TTL_S_MIN);
const _: () = assert!(VOICE_DIRECT_ICE_TTL_S_DEFAULT <= VOICE_DIRECT_ICE_TTL_S_MAX);
const _: () = assert!(VOICE_DIRECT_ICE_RENEW_BEFORE_MS < VOICE_DIRECT_ICE_TTL_S_MIN as u64 * 1_000);
const _: () = assert!(VOICE_DIRECT_STANDBY_MS_MAX >= VOICE_DIRECT_LEAVE_MS);
const _: () = assert!(VOICE_DIRECT_RENOMINATE_MS < VOICE_DIRECT_SILENCE_MS);
const _: () = assert!(VOICE_DIRECT_KEEP_ALIVE_MS * 4 <= VOICE_DIRECT_SILENCE_MS);
const _: () = assert!(VOICE_DIRECT_SILENCE_MS < VOICE_DIRECT_IDLE_MS);
const _: () = assert!(VOICE_DIRECT_HELLO_MS <= VOICE_DIRECT_PROBE_MS_MIN);
const _: () = assert!(VOICE_DIRECT_CONSENT_INTERVAL_MS * 2 < VOICE_DIRECT_CONSENT_EXPIRY_MS);
const _: () = assert!(VOICE_DIRECT_CONSENT_JITTER_PERMILLE < 1_000);
const _: () = assert!(VOICE_DIRECT_END_OF_CANDIDATES_MS <= VOICE_DIRECT_PROBE_MS_MAX);
const _: () = assert!(VOICE_DIRECT_UFRAG_LEN_LOCAL >= VOICE_DIRECT_UFRAG_LEN_MIN);
const _: () = assert!(VOICE_DIRECT_UFRAG_LEN_LOCAL <= VOICE_DIRECT_UFRAG_LEN_MAX);
const _: () = assert!(VOICE_DIRECT_PWD_LEN_LOCAL >= VOICE_DIRECT_PWD_LEN_MIN);
const _: () = assert!(VOICE_DIRECT_PWD_LEN_LOCAL <= VOICE_DIRECT_PWD_LEN_MAX);
const _: () = assert!(VOICE_DIRECT_LOCAL_CANDIDATES_MAX <= VOICE_DIRECT_REMOTE_CANDIDATES_MAX);
const _: () = assert!(VOICE_DIRECT_HOST_SOCKETS_MAX == VOICE_DIRECT_LOCAL_HOST_CANDIDATES_MAX);
const _: () = assert!(
    VOICE_DIRECT_LOCAL_CANDIDATES_MAX * VOICE_DIRECT_REMOTE_CANDIDATES_MAX
        >= VOICE_DIRECT_PAIRS_MAX
);
const _: () = assert!(VOICE_DIRECT_BACKUP_PAIRS_MAX < VOICE_DIRECT_PAIRS_MAX);
const _: () = assert!(VOICE_DIRECT_CHECK_RTO_MS >= VOICE_DIRECT_PACING_MS);
const _: () = assert!(VOICE_DIRECT_TURN_REFRESH_BEFORE_S < VOICE_DIRECT_TURN_LIFETIME_S);
const _: () = assert!(VOICE_DIRECT_TURN_PERMISSION_REFRESH_S < 300);
const _: () = assert!(VOICE_DIRECT_TURN_CHANNEL_REFRESH_S < 600);
const _: () = assert!(
    VOICE_DIRECT_MTU as usize
        + VOICE_DIRECT_TURN_CHANNEL_DATA_HEADER_LEN
        + VOICE_DIRECT_IPV6_UDP_OVERHEAD_LEN
        <= VOICE_DIRECT_IPV6_MIN_MTU
);
const _: () = assert!(VOICE_DIRECT_DATAGRAM_LEN_MAX < VOICE_DIRECT_MTU as usize);
const _: () = assert!(VOICE_DIRECT_LINKS_MAX == 3);
const _: () = assert!(VOICE_DIRECT_GRANT_MAX >= 6);
const _: () = assert!(VOICE_DIRECT_INGRESS_BUCKET_PERMILLE > 1_000);
const _: () = assert!(VOICE_DIRECT_CERT_VALIDITY_S * 2 <= 14 * 24 * 60 * 60);

#[derive(Clone, Debug, Eq, PartialEq, thiserror::Error)]
pub enum DirectWireError {
    #[error("malformed direct payload: {0}")]
    Malformed(String),
    #[error("direct field {0} is out of range")]
    OutOfRange(&'static str),
    #[error("direct field {0} repeats a value that must be unique")]
    Duplicate(&'static str),
    #[error("direct field {0} does not fit the rest of the payload")]
    Inconsistent(&'static str),
}

fn check(valid: bool, field: &'static str) -> Result<(), DirectWireError> {
    valid
        .then_some(())
        .ok_or(DirectWireError::OutOfRange(field))
}

fn decode<T: serde::de::DeserializeOwned>(value: &Value) -> Result<T, DirectWireError> {
    serde_json::from_value(value.clone()).map_err(|error| {
        DirectWireError::Malformed(if error.is_data() {
            "a field does not match the schema".to_owned()
        } else {
            "the payload is not an object".to_owned()
        })
    })
}

fn encode<T: Serialize>(value: &T) -> Value {
    serde_json::to_value(value).expect("a direct payload always serialises")
}

pub fn voice_direct_id_valid(id: &str) -> bool {
    lower_hex(id, VOICE_DIRECT_ID_HEX_LEN)
}

fn lower_hex(value: &str, len: usize) -> bool {
    value.len() == len
        && value
            .bytes()
            .all(|byte| byte.is_ascii_digit() || (b'a'..=b'f').contains(&byte))
}

pub fn voice_direct_id_bytes(id: &str) -> Option<[u8; VOICE_DIRECT_ID_BYTES]> {
    if !voice_direct_id_valid(id) {
        return None;
    }
    let mut out = [0u8; VOICE_DIRECT_ID_BYTES];
    for (index, pair) in id.as_bytes().as_chunks::<2>().0.iter().enumerate() {
        let text = std::str::from_utf8(pair).ok()?;
        out[index] = u8::from_str_radix(text, 16).ok()?;
    }
    Some(out)
}

pub fn voice_direct_id_hex(bytes: &[u8; VOICE_DIRECT_ID_BYTES]) -> String {
    bytes.iter().fold(
        String::with_capacity(VOICE_DIRECT_ID_HEX_LEN),
        |mut out, byte| {
            use std::fmt::Write as _;
            let _ = write!(out, "{byte:02x}");
            out
        },
    )
}

pub fn voice_direct_ice_char(byte: u8) -> bool {
    byte.is_ascii_alphanumeric() || byte == b'+' || byte == b'/'
}

fn ice_chars(value: &str, min: usize, max: usize) -> bool {
    (min..=max).contains(&value.len()) && value.bytes().all(voice_direct_ice_char)
}

fn snowflake_text(value: &str) -> bool {
    !value.is_empty()
        && value.len() <= VOICE_DIRECT_USER_ID_BYTES_MAX
        && !value.starts_with('0')
        && value.bytes().all(|byte| byte.is_ascii_digit())
}

fn connection_text(value: &str) -> bool {
    !value.is_empty()
        && value.len() <= VOICE_DIRECT_CONNECTION_ID_BYTES_MAX
        && value
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-' || byte == b'_')
}

fn printable_line(value: &str) -> bool {
    value.bytes().all(|byte| (0x20..0x7f).contains(&byte))
}

pub fn voice_direct_codec_known(codec: &str) -> bool {
    VOICE_VIDEO_CODECS
        .iter()
        .any(|reference| reference.protocol_name == codec)
}

fn dynamic_payload_type(payload_type: u8) -> bool {
    (RTP_DYNAMIC_PAYLOAD_TYPE_MIN..=RTP_PAYLOAD_TYPE_MAX).contains(&payload_type)
}

wire_enum!(DirectRoomMode {
    Pair => "pair",
    Mesh => "mesh",
});

wire_enum!(DirectRole {
    Controlling => "controlling",
    Controlled => "controlled",
});

wire_enum!(DirectIceOption {
    Renomination => "renomination",
});

wire_enum!(DirectCandidateKind {
    Host => "host",
    Srflx => "srflx",
    Relay => "relay",
});

wire_enum!(DirectState {
    Checking => "checking",
    Connected => "connected",
    Switched => "switched",
    Hosted => "hosted",
    Lost => "lost",
    Failed => "failed",
    Withdrawn => "withdrawn",
    Up => "up",
    Path => "path",
});

impl DirectState {
    pub const fn terminal(self) -> bool {
        matches!(
            self,
            Self::Lost | Self::Failed | Self::Withdrawn | Self::Hosted | Self::Switched
        )
    }

    const fn has_path(self) -> bool {
        matches!(
            self,
            Self::Connected | Self::Switched | Self::Up | Self::Path
        )
    }

    const fn has_reason(self) -> bool {
        matches!(
            self,
            Self::Checking | Self::Hosted | Self::Lost | Self::Failed | Self::Withdrawn
        )
    }
}

wire_enum!(DirectPath {
    Host => "host",
    Srflx => "srflx",
    Prflx => "prflx",
    Relay => "relay",
});

wire_enum!(DirectFamily {
    V4 => "v4",
    V6 => "v6",
});

wire_enum!(DirectStatusReason {
    Ice => "ice",
    Quic => "quic",
    Hello => "hello",
    Silence => "silence",
    ConsentExpired => "consent_expired",
    Closed => "closed",
    Moving => "moving",
    Consent => "consent",
    Network => "network",
    Ingress => "ingress",
});

wire_enum!(DirectMode {
    Direct => "direct",
    Hosted => "hosted",
});

wire_enum!(DirectEndReason {
    ThirdMember => "third_member",
    Left => "left",
    Replaced => "replaced",
    Timeout => "timeout",
    Failed => "failed",
    Lost => "lost",
    Withdrawn => "withdrawn",
    Moving => "moving",
    Disabled => "disabled",
    Attempts => "attempts",
    Budget => "budget",
    Unreachable => "unreachable",
    Grant => "grant",
});

impl DirectEndReason {
    pub const fn counts_attempt(self) -> bool {
        matches!(self, Self::Timeout | Self::Failed | Self::Lost)
    }
}

wire_enum!(DirectAvailabilityState {
    Available => "available",
    Unavailable => "unavailable",
});

wire_enum!(DirectAvailabilityReason {
    PeerWeb => "peer_web",
    PeerUnsupported => "peer_unsupported",
    Disabled => "disabled",
});

wire_enum!(DirectSource {
    Mic => "mic",
    Camera => "camera",
    Screen => "screen",
    ScreenAudio => "screen_audio",
});

impl DirectSource {
    pub const fn audio(self) -> bool {
        matches!(self, Self::Mic | Self::ScreenAudio)
    }

    pub const fn index(self) -> u8 {
        match self {
            Self::Mic => 0,
            Self::Camera => 1,
            Self::Screen => 2,
            Self::ScreenAudio => 3,
        }
    }

    pub const fn from_index(index: u8) -> Option<Self> {
        match index {
            0 => Some(Self::Mic),
            1 => Some(Self::Camera),
            2 => Some(Self::Screen),
            3 => Some(Self::ScreenAudio),
            _ => None,
        }
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectPeer {
    pub user_id: String,
    pub connection_id: String,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum DirectIceUrlKind {
    Stun,
    Turn,
}

pub fn voice_direct_ice_url_parse(url: &str) -> Option<(DirectIceUrlKind, SocketAddr)> {
    if url.len() > VOICE_DIRECT_ICE_URL_BYTES_MAX || !printable_line(url) || url.contains(' ') {
        return None;
    }
    let (kind, rest) = match url.split_once(':')? {
        ("stun", rest) => (DirectIceUrlKind::Stun, rest),
        ("turn", rest) => (DirectIceUrlKind::Turn, rest),
        _ => return None,
    };
    let address = match rest.split_once('?') {
        None => rest,
        Some((address, "transport=udp")) if kind == DirectIceUrlKind::Turn => address,
        Some(_) => return None,
    };
    let address: SocketAddr = address.parse().ok()?;
    let usable = address.port() != 0
        && !address.ip().is_unspecified()
        && !address.ip().is_multicast()
        && !ipv4_mapped(address.ip());
    usable.then_some((kind, address))
}

fn ipv4_mapped(ip: IpAddr) -> bool {
    match ip {
        IpAddr::V4(_) => false,
        IpAddr::V6(v6) => v6.to_ipv4_mapped().is_some(),
    }
}

#[derive(Clone, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectIceServer {
    pub urls: Vec<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub username: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub credential: Option<String>,
}

impl std::fmt::Debug for DirectIceServer {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("DirectIceServer")
            .field("urls", &self.urls.len())
            .field("authenticated", &self.credential.is_some())
            .finish()
    }
}

impl DirectIceServer {
    pub fn validate(&self) -> Result<(), DirectWireError> {
        check(
            (1..=VOICE_DIRECT_ICE_URLS_MAX).contains(&self.urls.len()),
            "ice_servers.urls",
        )?;
        let mut kinds = Vec::with_capacity(self.urls.len());
        for url in &self.urls {
            let (kind, _) = voice_direct_ice_url_parse(url)
                .ok_or(DirectWireError::OutOfRange("ice_servers.urls"))?;
            kinds.push(kind);
        }
        if kinds.iter().any(|kind| *kind != kinds[0]) {
            return Err(DirectWireError::Inconsistent("ice_servers.urls"));
        }
        if self.username.is_some() != self.credential.is_some() {
            return Err(DirectWireError::Inconsistent("ice_servers.credential"));
        }
        if kinds[0] == DirectIceUrlKind::Turn && self.credential.is_none() {
            return Err(DirectWireError::Inconsistent("ice_servers.credential"));
        }
        for text in self.username.iter().chain(self.credential.iter()) {
            check(
                !text.is_empty()
                    && text.len() <= VOICE_DIRECT_ICE_CREDENTIAL_BYTES_MAX
                    && printable_line(text),
                "ice_servers.credential",
            )?;
        }
        Ok(())
    }

    pub fn relays(&self) -> bool {
        self.urls
            .first()
            .and_then(|url| voice_direct_ice_url_parse(url))
            .is_some_and(|(kind, _)| kind == DirectIceUrlKind::Turn)
    }
}

fn validate_ice_servers(
    servers: &[DirectIceServer],
    expires_ms: u64,
) -> Result<(), DirectWireError> {
    check(
        !servers.is_empty() && servers.len() <= VOICE_DIRECT_ICE_SERVERS_MAX,
        "ice_servers",
    )?;
    for server in servers {
        server.validate()?;
    }
    check(
        expires_ms > 0 && expires_ms <= VOICE_DIRECT_ICE_EXPIRES_MS_MAX,
        "ice_expires_ms",
    )
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectPeerVideo {
    pub codec: String,
    pub payload_type: u8,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub rtx_payload_type: Option<u8>,
}

impl DirectPeerVideo {
    fn validate(&self) -> Result<(), DirectWireError> {
        check(voice_direct_codec_known(&self.codec), "peer_video.codec")?;
        check(
            dynamic_payload_type(self.payload_type),
            "peer_video.payload_type",
        )?;
        if let Some(rtx) = self.rtx_payload_type {
            check(
                dynamic_payload_type(rtx) && rtx != self.payload_type,
                "peer_video.rtx_payload_type",
            )?;
        }
        Ok(())
    }
}

fn validate_peer_video(videos: &[DirectPeerVideo]) -> Result<(), DirectWireError> {
    check(videos.len() <= VOICE_DIRECT_PEER_VIDEO_MAX, "peer_video")?;
    for (index, video) in videos.iter().enumerate() {
        video.validate()?;
        if videos[..index].iter().any(|earlier| {
            earlier.codec == video.codec || earlier.payload_type == video.payload_type
        }) {
            return Err(DirectWireError::Duplicate("peer_video"));
        }
    }
    Ok(())
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectGrantEntry {
    pub source: DirectSource,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub rid: Option<String>,
    pub ssrc: u32,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub rtx_ssrc: Option<u32>,
    pub codec: String,
    pub payload_type: u8,
    pub max_bitrate: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub max_framerate: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub max_resolution: Option<MaxResolution>,
    pub allowed: bool,
}

impl DirectGrantEntry {
    fn validate(&self) -> Result<(), DirectWireError> {
        check(self.ssrc != 0, "grant.ssrc")?;
        check(self.max_bitrate > 0, "grant.max_bitrate")?;
        if let Some(rid) = &self.rid {
            check(
                !rid.is_empty() && rid.len() <= VOICE_RTP_RID_BYTES_MAX && printable_line(rid),
                "grant.rid",
            )?;
        }
        if let Some(rtx) = self.rtx_ssrc {
            check(rtx != 0 && rtx != self.ssrc, "grant.rtx_ssrc")?;
        }
        if self.source.audio() {
            check(self.codec == VOICE_DIRECT_AUDIO_CODEC, "grant.codec")?;
            check(
                self.rid.is_none()
                    && self.rtx_ssrc.is_none()
                    && self.max_framerate.is_none()
                    && self.max_resolution.is_none(),
                "grant.source",
            )?;
            return check(
                dynamic_payload_type(self.payload_type),
                "grant.payload_type",
            );
        }
        check(voice_direct_codec_known(&self.codec), "grant.codec")?;
        check(
            dynamic_payload_type(self.payload_type),
            "grant.payload_type",
        )?;
        check(
            self.max_framerate.is_some_and(|fps| fps > 0),
            "grant.max_framerate",
        )?;
        check(
            self.max_resolution
                .is_some_and(|resolution| resolution.width() > 0 && resolution.height() > 0),
            "grant.max_resolution",
        )
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectPeerGrant {
    pub source: DirectSource,
    pub allowed: bool,
    pub max_bitrate: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub max_framerate: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub max_resolution: Option<MaxResolution>,
}

fn validate_grant(
    grant: &[DirectGrantEntry],
    peer_grant: &[DirectPeerGrant],
) -> Result<(), DirectWireError> {
    check(grant.len() <= VOICE_DIRECT_GRANT_MAX, "grant")?;
    for (index, entry) in grant.iter().enumerate() {
        entry.validate()?;
        if grant[..index].iter().any(|earlier| {
            (earlier.ssrc == entry.ssrc && earlier.source != entry.source)
                || (earlier.source == entry.source && earlier.rid == entry.rid)
        }) {
            return Err(DirectWireError::Duplicate("grant"));
        }
    }
    check(peer_grant.len() <= DirectSource::ALL.len(), "peer_grant")?;
    for (index, entry) in peer_grant.iter().enumerate() {
        if peer_grant[..index]
            .iter()
            .any(|earlier| earlier.source == entry.source)
        {
            return Err(DirectWireError::Duplicate("peer_grant"));
        }
        if entry.source.audio() && (entry.max_framerate.is_some() || entry.max_resolution.is_some())
        {
            return Err(DirectWireError::Inconsistent("peer_grant.source"));
        }
    }
    Ok(())
}

fn validate_attempt(direct_id: &str, generation: u32) -> Result<(), DirectWireError> {
    check(voice_direct_id_valid(direct_id), "direct_id")?;
    check(generation > 0, "generation")
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectPrepare {
    pub direct_id: String,
    pub generation: u32,
    pub mode: DirectRoomMode,
    pub peer: DirectPeer,
    pub role: DirectRole,
    pub probe_ms: u32,
    pub relay_only: bool,
    pub ice_servers: Vec<DirectIceServer>,
    pub ice_expires_ms: u64,
    pub servers_rev: u32,
    pub peer_video: Vec<DirectPeerVideo>,
    pub grant_rev: u32,
    pub grant: Vec<DirectGrantEntry>,
    pub peer_grant: Vec<DirectPeerGrant>,
}

impl DirectPrepare {
    pub fn from_value(value: &Value) -> Result<Self, DirectWireError> {
        let message: Self = decode(value)?;
        message.validate()?;
        Ok(message)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }

    pub fn validate(&self) -> Result<(), DirectWireError> {
        validate_attempt(&self.direct_id, self.generation)?;
        check(snowflake_text(&self.peer.user_id), "peer.user_id")?;
        check(
            connection_text(&self.peer.connection_id),
            "peer.connection_id",
        )?;
        check(
            (VOICE_DIRECT_PROBE_MS_MIN..=VOICE_DIRECT_PROBE_MS_MAX).contains(&self.probe_ms),
            "probe_ms",
        )?;
        validate_ice_servers(&self.ice_servers, self.ice_expires_ms)?;
        if self.relay_only && !self.ice_servers.iter().any(DirectIceServer::relays) {
            return Err(DirectWireError::Inconsistent("relay_only"));
        }
        check(self.servers_rev > 0, "servers_rev")?;
        check(self.grant_rev > 0, "grant_rev")?;
        validate_peer_video(&self.peer_video)?;
        validate_grant(&self.grant, &self.peer_grant)?;
        if self
            .grant
            .iter()
            .filter(|entry| !entry.source.audio())
            .any(|entry| {
                !self.peer_video.iter().any(|video| {
                    video.codec == entry.codec && video.payload_type == entry.payload_type
                })
            })
        {
            return Err(DirectWireError::Inconsistent("grant.codec"));
        }
        Ok(())
    }
}

#[derive(Clone, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectOffer {
    pub direct_id: String,
    pub generation: u32,
    pub ice_generation: u16,
    pub ufrag: String,
    pub pwd: String,
    pub fingerprint: String,
    pub ice_options: Vec<DirectIceOption>,
    pub end_of_candidates: bool,
}

impl std::fmt::Debug for DirectOffer {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("DirectOffer")
            .field("generation", &self.generation)
            .field("ice_generation", &self.ice_generation)
            .field("ice_options", &self.ice_options)
            .field("end_of_candidates", &self.end_of_candidates)
            .finish_non_exhaustive()
    }
}

impl DirectOffer {
    pub fn from_value(value: &Value) -> Result<Self, DirectWireError> {
        let message: Self = decode(value)?;
        message.validate()?;
        Ok(message)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }

    pub fn validate(&self) -> Result<(), DirectWireError> {
        validate_attempt(&self.direct_id, self.generation)?;
        check(self.ice_generation > 0, "ice_generation")?;
        check(
            ice_chars(
                &self.ufrag,
                VOICE_DIRECT_UFRAG_LEN_MIN,
                VOICE_DIRECT_UFRAG_LEN_MAX,
            ),
            "ufrag",
        )?;
        check(
            ice_chars(
                &self.pwd,
                VOICE_DIRECT_PWD_LEN_MIN,
                VOICE_DIRECT_PWD_LEN_MAX,
            ),
            "pwd",
        )?;
        check(
            lower_hex(&self.fingerprint, VOICE_DIRECT_FINGERPRINT_HEX_LEN),
            "fingerprint",
        )?;
        check(
            self.ice_options.len() <= DirectIceOption::ALL.len(),
            "ice_options",
        )?;
        for (index, option) in self.ice_options.iter().enumerate() {
            if self.ice_options[..index].contains(option) {
                return Err(DirectWireError::Duplicate("ice_options"));
            }
        }
        Ok(())
    }

    pub fn renomination(&self) -> bool {
        self.ice_options.contains(&DirectIceOption::Renomination)
    }
}

#[derive(Clone, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectIceCandidate {
    pub foundation: String,
    pub priority: u32,
    pub ip: IpAddr,
    pub port: u16,
    pub kind: DirectCandidateKind,
}

impl std::fmt::Debug for DirectIceCandidate {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("DirectIceCandidate")
            .field("kind", &self.kind)
            .field(
                "family",
                &if self.ip.is_ipv4() {
                    DirectFamily::V4
                } else {
                    DirectFamily::V6
                },
            )
            .finish_non_exhaustive()
    }
}

pub fn voice_direct_candidate_ip_usable(ip: IpAddr) -> bool {
    if ip.is_unspecified() || ip.is_loopback() || ip.is_multicast() || ipv4_mapped(ip) {
        return false;
    }
    match ip {
        IpAddr::V4(v4) => !v4.is_link_local() && !v4.is_broadcast(),
        IpAddr::V6(v6) => !v6.is_unicast_link_local(),
    }
}

impl DirectIceCandidate {
    fn validate(&self) -> Result<(), DirectWireError> {
        check(
            ice_chars(
                &self.foundation,
                VOICE_DIRECT_FOUNDATION_LEN_MIN,
                VOICE_DIRECT_FOUNDATION_LEN_MAX,
            ),
            "candidate.foundation",
        )?;
        check(self.priority > 0, "candidate.priority")?;
        check(self.port > 0, "candidate.port")?;
        check(voice_direct_candidate_ip_usable(self.ip), "candidate.ip")
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectCandidate {
    pub direct_id: String,
    pub generation: u32,
    pub ice_generation: u16,
    pub candidate: Option<DirectIceCandidate>,
}

impl DirectCandidate {
    pub fn from_value(value: &Value) -> Result<Self, DirectWireError> {
        let message: Self = decode(value)?;
        validate_attempt(&message.direct_id, message.generation)?;
        check(message.ice_generation > 0, "ice_generation")?;
        if let Some(candidate) = &message.candidate {
            candidate.validate()?;
        }
        Ok(message)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectStatus {
    pub direct_id: String,
    pub generation: u32,
    pub ice_generation: u16,
    pub state: DirectState,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub path: Option<DirectPath>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub family: Option<DirectFamily>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reason: Option<DirectStatusReason>,
}

impl DirectStatus {
    pub fn from_value(value: &Value) -> Result<Self, DirectWireError> {
        let message: Self = decode(value)?;
        validate_attempt(&message.direct_id, message.generation)?;
        check(message.ice_generation > 0, "ice_generation")?;
        if (message.path.is_some() || message.family.is_some()) && !message.state.has_path() {
            return Err(DirectWireError::Inconsistent("path"));
        }
        if message.path.is_some() != message.family.is_some() {
            return Err(DirectWireError::Inconsistent("family"));
        }
        if message.state == DirectState::Path && message.path.is_none() {
            return Err(DirectWireError::Inconsistent("path"));
        }
        if message.reason.is_some() && !message.state.has_reason() {
            return Err(DirectWireError::Inconsistent("reason"));
        }
        Ok(message)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }

    pub const fn budgeted(&self) -> bool {
        !self.state.terminal()
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectSwitch {
    pub direct_id: String,
    pub generation: u32,
    pub mode: DirectMode,
}

impl DirectSwitch {
    pub fn from_value(value: &Value) -> Result<Self, DirectWireError> {
        let message: Self = decode(value)?;
        validate_attempt(&message.direct_id, message.generation)?;
        Ok(message)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectEnd {
    pub direct_id: String,
    pub generation: u32,
    pub reason: DirectEndReason,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub retry_after_ms: Option<u32>,
}

impl DirectEnd {
    pub fn from_value(value: &Value) -> Result<Self, DirectWireError> {
        let message: Self = decode(value)?;
        validate_attempt(&message.direct_id, message.generation)?;
        if let Some(retry) = message.retry_after_ms {
            check(retry <= VOICE_DIRECT_RETRY_AFTER_MS_MAX, "retry_after_ms")?;
        }
        Ok(message)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectConsent {
    pub consent: bool,
    pub relay_only: bool,
    pub seq: u64,
}

impl DirectConsent {
    pub fn from_value(value: &Value) -> Result<Self, DirectWireError> {
        let message: Self = decode(value)?;
        check(
            (1..=VOICE_DIRECT_CONSENT_SEQ_MAX).contains(&message.seq),
            "seq",
        )?;
        Ok(message)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectIceServers {
    pub direct_id: String,
    pub generation: u32,
    pub servers_rev: u32,
    pub ice_servers: Vec<DirectIceServer>,
    pub ice_expires_ms: u64,
}

impl DirectIceServers {
    pub fn from_value(value: &Value) -> Result<Self, DirectWireError> {
        let message: Self = decode(value)?;
        message.validate()?;
        Ok(message)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }

    pub fn validate(&self) -> Result<(), DirectWireError> {
        validate_attempt(&self.direct_id, self.generation)?;
        check(self.servers_rev > 0, "servers_rev")?;
        validate_ice_servers(&self.ice_servers, self.ice_expires_ms)
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectAvailability {
    pub state: DirectAvailabilityState,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reason: Option<DirectAvailabilityReason>,
}

impl DirectAvailability {
    pub fn from_value(value: &Value) -> Result<Self, DirectWireError> {
        let message: Self = decode(value)?;
        if (message.state == DirectAvailabilityState::Available) == message.reason.is_some() {
            return Err(DirectWireError::Inconsistent("reason"));
        }
        Ok(message)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DirectGrant {
    pub direct_id: String,
    pub generation: u32,
    pub grant_rev: u32,
    pub grant: Vec<DirectGrantEntry>,
    pub peer_video: Vec<DirectPeerVideo>,
    pub peer_grant: Vec<DirectPeerGrant>,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub frozen: bool,
}

impl DirectGrant {
    pub fn from_value(value: &Value) -> Result<Self, DirectWireError> {
        let message: Self = decode(value)?;
        message.validate()?;
        Ok(message)
    }

    pub fn to_value(&self) -> Value {
        encode(self)
    }

    pub fn validate(&self) -> Result<(), DirectWireError> {
        validate_attempt(&self.direct_id, self.generation)?;
        check(self.grant_rev > 0, "grant_rev")?;
        validate_peer_video(&self.peer_video)?;
        validate_grant(&self.grant, &self.peer_grant)
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct DirectHello {
    pub direct_id: [u8; VOICE_DIRECT_ID_BYTES],
    pub generation: u32,
    pub capabilities: u64,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct DirectWants {
    pub source: DirectSource,
    pub max_width: u16,
    pub max_height: u16,
    pub max_fps: u16,
    pub paused: bool,
    pub audio_paused: bool,
}

const DIRECT_WANTS_PAUSED: u8 = 0x01;
const DIRECT_WANTS_AUDIO_PAUSED: u8 = 0x02;
const DIRECT_WANTS_LEN: usize = 1 + 1 + 2 + 2 + 2 + 1;

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum DirectControlMessage {
    Hello(DirectHello),
    HelloAck(DirectHello),
    Wants(DirectWants),
    RequestKeyframe { ssrc: u32 },
}

fn direct_control_len(message: &DirectControlMessage) -> usize {
    match message {
        DirectControlMessage::Hello(hello) | DirectControlMessage::HelloAck(hello) => {
            1 + VOICE_DIRECT_ID_BYTES + 4 + varint_len(hello.capabilities)
        }
        DirectControlMessage::Wants(_) => DIRECT_WANTS_LEN,
        DirectControlMessage::RequestKeyframe { .. } => 1 + 4,
    }
}

pub fn encode_direct_control_framed(buf: &mut impl BufMut, message: &DirectControlMessage) {
    write_varint(buf, direct_control_len(message) as u64);
    match message {
        DirectControlMessage::Hello(hello) | DirectControlMessage::HelloAck(hello) => {
            let kind = if matches!(message, DirectControlMessage::Hello(_)) {
                CONTROL_DIRECT_HELLO
            } else {
                CONTROL_DIRECT_HELLO_ACK
            };
            assert!(hello.generation > 0);
            buf.put_u8(kind);
            buf.put_slice(&hello.direct_id);
            buf.put_u32(hello.generation);
            write_varint(buf, hello.capabilities);
        }
        DirectControlMessage::Wants(wants) => {
            buf.put_u8(CONTROL_DIRECT_WANTS);
            buf.put_u8(wants.source.index());
            buf.put_u16(wants.max_width);
            buf.put_u16(wants.max_height);
            buf.put_u16(wants.max_fps);
            let mut flags = 0u8;
            if wants.paused {
                flags |= DIRECT_WANTS_PAUSED;
            }
            if wants.audio_paused {
                flags |= DIRECT_WANTS_AUDIO_PAUSED;
            }
            buf.put_u8(flags);
        }
        DirectControlMessage::RequestKeyframe { ssrc } => {
            assert!(*ssrc != 0);
            buf.put_u8(CONTROL_REQUEST_KEYFRAME);
            buf.put_u32(*ssrc);
        }
    }
}

pub fn decode_direct_control(mut data: &[u8]) -> Result<DirectControlMessage, FramingError> {
    if data.len() > CONTROL_MESSAGE_LEN_MAX {
        return Err(FramingError::FrameTooLarge {
            len: data.len(),
            limit: CONTROL_MESSAGE_LEN_MAX,
        });
    }
    if data.is_empty() {
        return Err(FramingError::Empty);
    }
    let kind = data.get_u8();
    let message = match kind {
        CONTROL_DIRECT_HELLO | CONTROL_DIRECT_HELLO_ACK => {
            if data.remaining() < VOICE_DIRECT_ID_BYTES + 4 {
                return Err(FramingError::Truncated);
            }
            let mut direct_id = [0u8; VOICE_DIRECT_ID_BYTES];
            data.copy_to_slice(&mut direct_id);
            let generation = data.get_u32();
            if generation == 0 {
                return Err(FramingError::Truncated);
            }
            let capabilities = read_varint(&mut data)?;
            let hello = DirectHello {
                direct_id,
                generation,
                capabilities,
            };
            if kind == CONTROL_DIRECT_HELLO {
                DirectControlMessage::Hello(hello)
            } else {
                DirectControlMessage::HelloAck(hello)
            }
        }
        CONTROL_DIRECT_WANTS => {
            if data.remaining() < DIRECT_WANTS_LEN - 1 {
                return Err(FramingError::Truncated);
            }
            let index = data.get_u8();
            let source = DirectSource::from_index(index).ok_or(FramingError::UnknownKind(index))?;
            let max_width = data.get_u16();
            let max_height = data.get_u16();
            let max_fps = data.get_u16();
            let flags = data.get_u8();
            if flags & !(DIRECT_WANTS_PAUSED | DIRECT_WANTS_AUDIO_PAUSED) != 0 {
                return Err(FramingError::UnknownKind(flags));
            }
            DirectControlMessage::Wants(DirectWants {
                source,
                max_width,
                max_height,
                max_fps,
                paused: flags & DIRECT_WANTS_PAUSED != 0,
                audio_paused: flags & DIRECT_WANTS_AUDIO_PAUSED != 0,
            })
        }
        CONTROL_REQUEST_KEYFRAME => {
            if data.remaining() < 4 {
                return Err(FramingError::Truncated);
            }
            let ssrc = data.get_u32();
            if ssrc == 0 {
                return Err(FramingError::SsrcZero);
            }
            DirectControlMessage::RequestKeyframe { ssrc }
        }
        other => return Err(FramingError::UnknownKind(other)),
    };
    if data.has_remaining() {
        return Err(FramingError::TrailingData);
    }
    Ok(message)
}

pub fn try_decode_direct_control_framed(
    buffer: &mut BytesMut,
) -> Result<Option<DirectControlMessage>, FramingError> {
    let Some(bounds) = control_frame_bounds(buffer)? else {
        return Ok(None);
    };
    let frame = buffer.split_to(bounds.frame_len);
    decode_direct_control(&frame[bounds.prefix_len..]).map(Some)
}
