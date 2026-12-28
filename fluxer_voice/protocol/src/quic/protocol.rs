// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use crate::media_contract::{
    CONTROL_CLIENT_SETUP, CONTROL_EARLY_CLIENT_SETUP, CONTROL_MESSAGE_LEN_MAX,
    CONTROL_REQUEST_KEYFRAME, CONTROL_SERVER_SETUP, DATAGRAM_FEC, DATAGRAM_MEDIA, DATAGRAM_RTCP,
    DATAGRAM_RTX, KEYFRAME_STREAM_LEN_MAX, KEYFRAME_STREAM_PACKET_LEN_MAX, MEDIA_DATAGRAM_LEN_MAX,
    STREAM_KEYFRAME, VOICE_KEYFRAME_STREAM_PACKETS_MAX,
};
use crate::signalling::{VOICE_CONNECT_TOKEN_BYTES, VOICE_EARLY_MEDIA_TOKEN_LEN_MAX};

pub const ALPN_WEBTRANSPORT: &[u8] = b"h3";
pub const ALPN_NATIVE: &[u8] = b"flx-voice-1";
pub const ALPN_DIRECT: &[u8] = b"flx-voice-direct-1";

pub const MEDIA_DATAGRAM_TRANSPORT_LEN_MIN: usize = 1024;
pub const CONTROL_CLIENT_SETUP_TOKEN_LEN_MAX: usize = CONTROL_MESSAGE_LEN_MAX - 1 - 8 - 8;

pub const SERVER_MAX_CONCURRENT_BIDI_STREAMS: u32 = 16;
pub const SERVER_MAX_CONCURRENT_UNI_STREAMS: u32 = 16;

pub const PREAUTH_MAX_CONCURRENT_BIDI_STREAMS: u32 = 3;
pub const PREAUTH_MAX_CONCURRENT_UNI_STREAMS: u32 = 4;
pub const PREAUTH_RECEIVE_WINDOW_BYTES: u32 = 64 * 1024;

const HTTP3_MIN_CONCURRENT_UNI_STREAMS: u32 = 3;

const _: () = assert!(PREAUTH_MAX_CONCURRENT_UNI_STREAMS >= HTTP3_MIN_CONCURRENT_UNI_STREAMS);
const _: () = assert!(PREAUTH_RECEIVE_WINDOW_BYTES as usize > CONTROL_MESSAGE_LEN_MAX);
const _: () = assert!(PREAUTH_MAX_CONCURRENT_UNI_STREAMS <= SERVER_MAX_CONCURRENT_UNI_STREAMS);
const _: () = assert!(PREAUTH_MAX_CONCURRENT_BIDI_STREAMS <= SERVER_MAX_CONCURRENT_BIDI_STREAMS);
const _: () = assert!(PREAUTH_RECEIVE_WINDOW_BYTES <= SERVER_RECEIVE_WINDOW_BYTES);
pub const SERVER_STREAM_RECEIVE_WINDOW_BYTES: u32 = 1024 * 1024;
pub const SERVER_RECEIVE_WINDOW_BYTES: u32 = 4 * 1024 * 1024;
pub const SERVER_SEND_WINDOW_BYTES: u64 = 4 * 1024 * 1024;
pub const SERVER_IDLE_TIMEOUT: Duration = Duration::from_secs(45);
pub const SERVER_KEEP_ALIVE_INTERVAL: Duration = Duration::from_secs(10);
pub const MEDIA_INITIAL_RTT: Duration = Duration::from_millis(100);
pub const MEDIA_LOSS_PACKET_THRESHOLD: u32 = u32::MAX;
pub const LINK_LOSS_TIME_THRESHOLD: f32 = 2.0;
pub const SERVER_DATAGRAM_RECEIVE_BUFFER_BYTES: usize = 512 * 1024;
pub const SERVER_DATAGRAM_SEND_BUFFER_BYTES: usize = 512 * 1024;
pub const SERVER_MIN_MTU: u16 = 1200;
pub const MEDIA_SHUTDOWN_CLOSE_CODE: u32 = 0;

pub const MEDIA_CLIENT_LEAVE_CLOSE_CODE: u32 = 0;
pub const MEDIA_CLIENT_PROTOCOL_VIOLATION_CLOSE_CODE: u32 = 1;
pub const MEDIA_CLIENT_MEDIA_UNREACHABLE_CLOSE_CODE: u32 = 2;
pub const MEDIA_CLIENT_CONTROL_ENDED_CLOSE_CODE: u32 = 3;
pub const MEDIA_CLIENT_TRANSPORT_FAILURE_CLOSE_CODE: u32 = 4;
pub const MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE: u32 = 1;
pub const MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE: u32 = 2;
pub const MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE: u32 = 3;
pub const MEDIA_SERVER_UNTRUSTED_MEDIA_CLOSE_CODE: u32 = 4;
pub const MEDIA_OVERLOAD_CLOSE_CODE: u32 = 5;
pub const MEDIA_PEER_REFUSED_CLOSE_CODE: u32 = 6;
pub const MEDIA_CIRCUIT_BREAKER_CLOSE_CODE: u32 = 7;

const _: () = assert!(MEDIA_CLIENT_LEAVE_CLOSE_CODE == MEDIA_SHUTDOWN_CLOSE_CODE);

pub const MEDIA_SERVER_CLOSE_CODES: &[u32] = &[
    MEDIA_SHUTDOWN_CLOSE_CODE,
    MEDIA_SERVER_SETUP_FAILED_CLOSE_CODE,
    MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE,
    MEDIA_SERVER_CONTROL_FAILED_CLOSE_CODE,
    MEDIA_SERVER_UNTRUSTED_MEDIA_CLOSE_CODE,
    MEDIA_OVERLOAD_CLOSE_CODE,
    MEDIA_CIRCUIT_BREAKER_CLOSE_CODE,
];

pub const MEDIA_CLIENT_CLOSE_CODES: &[u32] = &[
    MEDIA_CLIENT_LEAVE_CLOSE_CODE,
    MEDIA_CLIENT_PROTOCOL_VIOLATION_CLOSE_CODE,
    MEDIA_CLIENT_MEDIA_UNREACHABLE_CLOSE_CODE,
    MEDIA_CLIENT_CONTROL_ENDED_CLOSE_CODE,
    MEDIA_CLIENT_TRANSPORT_FAILURE_CLOSE_CODE,
];

const fn close_codes_distinct(codes: &[u32]) -> bool {
    let mut i = 0;
    while i < codes.len() {
        let mut j = i + 1;
        while j < codes.len() {
            if codes[i] == codes[j] {
                return false;
            }
            j += 1;
        }
        i += 1;
    }
    true
}

const fn close_code_listed(codes: &[u32], code: u32) -> bool {
    let mut i = 0;
    while i < codes.len() {
        if codes[i] == code {
            return true;
        }
        i += 1;
    }
    false
}

const _: () = assert!(close_codes_distinct(MEDIA_SERVER_CLOSE_CODES));
const _: () = assert!(close_codes_distinct(MEDIA_CLIENT_CLOSE_CODES));
const _: () = assert!(!close_code_listed(
    MEDIA_SERVER_CLOSE_CODES,
    MEDIA_PEER_REFUSED_CLOSE_CODE
));
const _: () = assert!(!close_code_listed(
    MEDIA_CLIENT_CLOSE_CODES,
    MEDIA_PEER_REFUSED_CLOSE_CODE
));

pub const MEDIA_OVERLOAD_REASON: &[u8] = b"voice session capacity overloaded";
pub const MEDIA_SHUTDOWN_REASON: &[u8] = b"shutdown";
pub const MEDIA_CIRCUIT_BREAKER_REASON: &[u8] = b"media circuit breaker";

const _: () = assert!(MEDIA_DATAGRAM_TRANSPORT_LEN_MIN < MEDIA_DATAGRAM_LEN_MAX);
const _: () = assert!(VOICE_CONNECT_TOKEN_BYTES <= CONTROL_CLIENT_SETUP_TOKEN_LEN_MAX);
const _: () = assert!(VOICE_EARLY_MEDIA_TOKEN_LEN_MAX <= CONTROL_CLIENT_SETUP_TOKEN_LEN_MAX);

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum MediaTransport {
    NativeQuic,
    WebTransport,
}

impl MediaTransport {
    pub const ALL: &[Self] = &[Self::NativeQuic, Self::WebTransport];

    pub const fn case_name(self) -> &'static str {
        match self {
            Self::NativeQuic => "native-quic",
            Self::WebTransport => "webtransport",
        }
    }

    pub const fn alpn(self) -> &'static [u8] {
        match self {
            Self::NativeQuic => ALPN_NATIVE,
            Self::WebTransport => ALPN_WEBTRANSPORT,
        }
    }

    pub const fn carrier(self) -> MediaCarrier {
        MediaCarrier::Udp
    }

    pub const fn datagram_delivery(self) -> MediaDatagramDelivery {
        MediaDatagramDelivery::UnreliableUnordered
    }

    pub const fn reconnect_policy(self) -> MediaReconnectPolicy {
        MediaReconnectPolicy::ReplacementConnection
    }

    pub const fn shutdown_policy(self) -> MediaShutdownPolicy {
        MediaShutdownPolicy::RevokeThenClose
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum MediaCarrier {
    Udp,
}

impl MediaCarrier {
    pub const fn case_name(self) -> &'static str {
        match self {
            Self::Udp => "udp",
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum MediaDatagramDelivery {
    UnreliableUnordered,
}

impl MediaDatagramDelivery {
    pub const fn loss_case_name(self) -> &'static str {
        match self {
            Self::UnreliableUnordered => "loss-tolerated",
        }
    }

    pub const fn reordering_case_name(self) -> &'static str {
        match self {
            Self::UnreliableUnordered => "reordering-tolerated",
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum MediaReconnectPolicy {
    ReplacementConnection,
}

impl MediaReconnectPolicy {
    pub const fn case_name(self) -> &'static str {
        match self {
            Self::ReplacementConnection => "replacement-connection",
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum MediaShutdownPolicy {
    RevokeThenClose,
}

impl MediaShutdownPolicy {
    pub const fn case_name(self) -> &'static str {
        match self {
            Self::RevokeThenClose => "revoke-then-close",
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
#[repr(u8)]
pub enum MediaDatagramKind {
    Rtp = DATAGRAM_MEDIA,
    Rtx = DATAGRAM_RTX,
    Rtcp = DATAGRAM_RTCP,
    Fec = DATAGRAM_FEC,
}

impl MediaDatagramKind {
    pub const ALL: &[Self] = &[Self::Rtp, Self::Rtx, Self::Rtcp, Self::Fec];

    pub const fn value(self) -> u8 {
        self as u8
    }

    pub const fn from_value(value: u8) -> Option<Self> {
        match value {
            DATAGRAM_MEDIA => Some(Self::Rtp),
            DATAGRAM_RTX => Some(Self::Rtx),
            DATAGRAM_RTCP => Some(Self::Rtcp),
            DATAGRAM_FEC => Some(Self::Fec),
            _ => None,
        }
    }

    pub const fn case_name(self) -> &'static str {
        match self {
            Self::Rtp => "rtp",
            Self::Rtx => "rtx",
            Self::Rtcp => "rtcp",
            Self::Fec => "fec",
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
#[repr(u8)]
pub enum MediaStreamKind {
    Keyframe = STREAM_KEYFRAME,
}

impl MediaStreamKind {
    pub const ALL: &[Self] = &[Self::Keyframe];

    pub const fn value(self) -> u8 {
        self as u8
    }

    pub const fn case_name(self) -> &'static str {
        match self {
            Self::Keyframe => "keyframe",
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
#[repr(u8)]
pub enum MediaControlKind {
    RequestKeyframe = CONTROL_REQUEST_KEYFRAME,
    ClientSetup = CONTROL_CLIENT_SETUP,
    ServerSetup = CONTROL_SERVER_SETUP,
    EarlyClientSetup = CONTROL_EARLY_CLIENT_SETUP,
}

impl MediaControlKind {
    pub const ALL: &[Self] = &[
        Self::RequestKeyframe,
        Self::ClientSetup,
        Self::ServerSetup,
        Self::EarlyClientSetup,
    ];

    pub const fn value(self) -> u8 {
        self as u8
    }

    pub const fn from_value(value: u8) -> Option<Self> {
        match value {
            CONTROL_REQUEST_KEYFRAME => Some(Self::RequestKeyframe),
            CONTROL_CLIENT_SETUP => Some(Self::ClientSetup),
            CONTROL_SERVER_SETUP => Some(Self::ServerSetup),
            CONTROL_EARLY_CLIENT_SETUP => Some(Self::EarlyClientSetup),
            _ => None,
        }
    }

    pub const fn case_name(self) -> &'static str {
        match self {
            Self::RequestKeyframe => "request-keyframe",
            Self::ClientSetup => "client-setup",
            Self::ServerSetup => "server-setup",
            Self::EarlyClientSetup => "early-client-setup",
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum MediaAuthenticationStage {
    ServerCertificate,
    WebTransportRequest,
    ConnectToken,
    CapabilityNegotiation,
}

impl MediaAuthenticationStage {
    pub const ALL: &[Self] = &[
        Self::ServerCertificate,
        Self::WebTransportRequest,
        Self::ConnectToken,
        Self::CapabilityNegotiation,
    ];

    pub const fn case_name(self) -> &'static str {
        match self {
            Self::ServerCertificate => "server-certificate",
            Self::WebTransportRequest => "webtransport-request",
            Self::ConnectToken => "connect-token",
            Self::CapabilityNegotiation => "capability-negotiation",
        }
    }

    pub const fn applies_to(self, transport: MediaTransport) -> bool {
        match self {
            Self::WebTransportRequest => matches!(transport, MediaTransport::WebTransport),
            Self::ServerCertificate | Self::ConnectToken | Self::CapabilityNegotiation => true,
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub struct MediaProtocolBound {
    pub case_name: &'static str,
    pub value: u64,
    pub unit: &'static str,
}

pub const MEDIA_PROTOCOL_BOUNDS: &[MediaProtocolBound] = &[
    MediaProtocolBound {
        case_name: "connect-token-bytes",
        value: VOICE_CONNECT_TOKEN_BYTES as u64,
        unit: "bytes",
    },
    MediaProtocolBound {
        case_name: "datagram-transport-minimum",
        value: MEDIA_DATAGRAM_TRANSPORT_LEN_MIN as u64,
        unit: "bytes",
    },
    MediaProtocolBound {
        case_name: "datagram-maximum",
        value: MEDIA_DATAGRAM_LEN_MAX as u64,
        unit: "bytes",
    },
    MediaProtocolBound {
        case_name: "control-message-maximum",
        value: CONTROL_MESSAGE_LEN_MAX as u64,
        unit: "bytes",
    },
    MediaProtocolBound {
        case_name: "keyframe-stream-packet-maximum",
        value: KEYFRAME_STREAM_PACKET_LEN_MAX as u64,
        unit: "bytes",
    },
    MediaProtocolBound {
        case_name: "keyframe-stream-packets-maximum",
        value: VOICE_KEYFRAME_STREAM_PACKETS_MAX as u64,
        unit: "packets",
    },
    MediaProtocolBound {
        case_name: "keyframe-stream-maximum",
        value: KEYFRAME_STREAM_LEN_MAX as u64,
        unit: "bytes",
    },
    MediaProtocolBound {
        case_name: "idle-timeout",
        value: SERVER_IDLE_TIMEOUT.as_millis() as u64,
        unit: "milliseconds",
    },
    MediaProtocolBound {
        case_name: "keep-alive-interval",
        value: SERVER_KEEP_ALIVE_INTERVAL.as_millis() as u64,
        unit: "milliseconds",
    },
    MediaProtocolBound {
        case_name: "minimum-mtu",
        value: SERVER_MIN_MTU as u64,
        unit: "bytes",
    },
];

pub fn valid_webtransport_request(
    scheme: &str,
    path: &str,
    has_query: bool,
    has_fragment: bool,
) -> bool {
    if scheme != "https" {
        return false;
    }
    if path != "/" {
        return false;
    }
    if has_query {
        return false;
    }
    !has_fragment
}
