// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod datagram;
pub mod frame;
pub mod room;
pub mod snapshot;
pub mod stage;

use std::collections::BTreeSet;

use hmac::{Hmac, KeyInit, Mac};
use serde::{Deserialize, Serialize};
use sha2::Sha256;

use crate::migrate::{
    VOICE_MIGRATE_CROSS_LINK_MINOR, VOICE_MIGRATE_SERVER_ID_BYTES_MAX,
    VOICE_MIGRATE_WIDE_SPAN_LINK_MINOR, VoiceSpanLimits, is_false, voice_migrate_server_id_valid,
};

pub const ALPN_LINK: &[u8] = b"flx-voice-link-1";
pub const LINK_PROTO_MAJOR: u16 = 1;
pub const LINK_PROTO_MINOR: u16 = 1;
pub const LINK_HEARTBEAT_MS: u32 = 500;
pub const LINK_LEASE_MS: u32 = 3_000;
pub const LINK_RELINK_ATTEMPTS: u8 = 3;
pub const LINK_RELINK_WINDOW_MS: u32 = 3_000;
pub const LINK_VOUCH_MS_MAX: u32 = 3_000;
pub const LINK_REPLICATION_ACK_MS: u32 = 1_000;
pub const LINK_RETRANSMIT_BUFFER_MS: u32 = 1_000;
pub const LINK_DEDUPE_WINDOW_MS: u32 = 2_000;
pub const LINK_DEDUPE_WINDOW_PACKETS: u32 = 1_024;
pub const LINK_DEDUPE_WINDOW_PACKETS_MAX: u32 = 65_536;
pub const LINK_FEEDBACK_TAG_MS: u32 = 1_000;
pub const LINK_EGRESS_SHARE_PERCENT: u8 = 25;
pub const LINK_EXPORTER_LABEL: &[u8] = b"EXPORTER-fluxer-voice-link-1";
pub const LINK_EXPORTER_BYTES: usize = 32;
pub const LINK_SECRET_BYTES: usize = 32;
pub const LINK_PROOF_BYTES: usize = 32;
pub const LINK_PROOF_DOMAIN: &[u8] = b"fluxer-voice-link-proof-1\0";
pub const LINK_FEATURES_MAX: usize = 32;
pub const LINK_FEATURE_BYTES_MAX: usize = 32;
pub const LINK_DAVE_VERSIONS_MAX: usize = 8;
const _: () = assert!(LINK_PROTO_MINOR >= VOICE_MIGRATE_WIDE_SPAN_LINK_MINOR);
const _: () = assert!(LINK_PROTO_MINOR >= VOICE_MIGRATE_CROSS_LINK_MINOR);
const _: () = assert!(LINK_DEDUPE_WINDOW_PACKETS.is_power_of_two());
const _: () = assert!(LINK_DEDUPE_WINDOW_PACKETS_MAX.is_power_of_two());

pub const fn link_dedupe_window_packets(packets_per_second: u32) -> u32 {
    let span = packets_per_second as u64 * LINK_DEDUPE_WINDOW_MS as u64 / 1_000;
    let wanted = if span > LINK_DEDUPE_WINDOW_PACKETS as u64 {
        span.next_power_of_two()
    } else {
        LINK_DEDUPE_WINDOW_PACKETS as u64
    };
    if wanted > LINK_DEDUPE_WINDOW_PACKETS_MAX as u64 {
        LINK_DEDUPE_WINDOW_PACKETS_MAX
    } else {
        wanted as u32
    }
}

pub const LINK_FEATURE_STREAM_CONN: &str = "stream_conn";
pub const LINK_FEATURE_PRE_BOUNDARY_RUN: &str = "pre_boundary_run";
pub const LINK_FEATURE_ROSTER_STREAM: &str = "roster_stream";
pub const LINK_FEATURE_DAVE_WELCOMES: &str = "dave_welcomes";

pub const LINK_FEATURES: [&str; 11] = [
    "continuity_handoff",
    "dave_relay",
    LINK_FEATURE_DAVE_WELCOMES,
    "decider",
    "feedback_relay",
    snapshot::LINK_FEATURE_PEER_FRAMES_WITH_LIMITS,
    LINK_FEATURE_PRE_BOUNDARY_RUN,
    LINK_FEATURE_ROSTER_STREAM,
    "speaker_set",
    LINK_FEATURE_STREAM_CONN,
    "union_ingest",
];

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum LinkWireError {
    #[error("malformed link message: {0}")]
    Malformed(String),
    #[error("link field {0} is out of range")]
    OutOfRange(&'static str),
    #[error("link field {0} repeats a value that must be unique")]
    Duplicate(&'static str),
    #[error("link frame of {0} bytes is above the bound")]
    TooLarge(u64),
    #[error("link snapshot schema {0} is not accepted")]
    Schema(u16),
}

impl LinkWireError {
    pub(crate) fn malformed(error: impl std::fmt::Display) -> Self {
        Self::Malformed(error.to_string())
    }
}

pub(crate) fn check(valid: bool, field: &'static str) -> Result<(), LinkWireError> {
    valid.then_some(()).ok_or(LinkWireError::OutOfRange(field))
}

pub(crate) mod bytes_field {
    use serde::de::{Error as _, SeqAccess, Visitor};
    use serde::{Deserializer, Serializer};

    pub fn serialize<S: Serializer>(bytes: &[u8], serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_bytes(bytes)
    }

    struct BytesVisitor;

    impl<'de> Visitor<'de> for BytesVisitor {
        type Value = Vec<u8>;

        fn expecting(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
            formatter.write_str("bytes")
        }

        fn visit_bytes<E: serde::de::Error>(self, bytes: &[u8]) -> Result<Vec<u8>, E> {
            Ok(bytes.to_vec())
        }

        fn visit_byte_buf<E: serde::de::Error>(self, bytes: Vec<u8>) -> Result<Vec<u8>, E> {
            Ok(bytes)
        }

        fn visit_seq<A: SeqAccess<'de>>(self, mut seq: A) -> Result<Vec<u8>, A::Error> {
            let mut bytes = Vec::with_capacity(seq.size_hint().unwrap_or(0).min(4_096));
            while let Some(byte) = seq.next_element::<u8>()? {
                bytes.push(byte);
            }
            Ok(bytes)
        }
    }

    pub fn deserialize<'de, D: Deserializer<'de>>(deserializer: D) -> Result<Vec<u8>, D::Error> {
        deserializer.deserialize_bytes(BytesVisitor)
    }

    pub mod fixed {
        use super::*;

        pub fn serialize<S: Serializer, const N: usize>(
            bytes: &[u8; N],
            serializer: S,
        ) -> Result<S::Ok, S::Error> {
            serializer.serialize_bytes(bytes)
        }

        pub fn deserialize<'de, D: Deserializer<'de>, const N: usize>(
            deserializer: D,
        ) -> Result<[u8; N], D::Error> {
            let bytes = deserializer.deserialize_bytes(BytesVisitor)?;
            let len = bytes.len();
            bytes
                .try_into()
                .map_err(|_| D::Error::invalid_length(len, &"a fixed byte length"))
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd, Serialize, Deserialize)]
pub struct LinkProto {
    pub major: u16,
    pub minor: u16,
}

impl LinkProto {
    pub const CURRENT: Self = Self {
        major: LINK_PROTO_MAJOR,
        minor: LINK_PROTO_MINOR,
    };

    pub fn capability(self) -> String {
        format!(
            "{}{}",
            crate::migrate::VOICE_MIGRATE_LINK_CAPABILITY_PREFIX,
            self.minor
        )
    }
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
pub struct LinkHello {
    pub proto: LinkProto,
    pub node: String,
    pub boot_id: String,
    pub generation: u64,
    pub features: Vec<String>,
    pub dave_versions: Vec<u16>,
    pub snapshot_schema: u16,
    #[serde(with = "bytes_field::fixed")]
    pub proof: [u8; LINK_PROOF_BYTES],
}

impl LinkHello {
    pub fn validate(&self) -> Result<(), LinkWireError> {
        check(voice_migrate_server_id_valid(&self.node), "node")?;
        check(
            !self.boot_id.is_empty() && self.boot_id.len() <= VOICE_MIGRATE_SERVER_ID_BYTES_MAX,
            "boot_id",
        )?;
        check(self.generation >= 1, "generation")?;
        check(self.features.len() <= LINK_FEATURES_MAX, "features")?;
        let mut features = BTreeSet::new();
        for feature in &self.features {
            check(
                !feature.is_empty()
                    && feature.len() <= LINK_FEATURE_BYTES_MAX
                    && feature
                        .bytes()
                        .all(|byte| byte.is_ascii_lowercase() || byte == b'_'),
                "features",
            )?;
            if !features.insert(feature) {
                return Err(LinkWireError::Duplicate("features"));
            }
        }
        check(
            !self.dave_versions.is_empty() && self.dave_versions.len() <= LINK_DAVE_VERSIONS_MAX,
            "dave_versions",
        )?;
        let versions: BTreeSet<u16> = self.dave_versions.iter().copied().collect();
        if versions.len() != self.dave_versions.len() {
            return Err(LinkWireError::Duplicate("dave_versions"));
        }
        check(!versions.contains(&0), "dave_versions")?;
        check(self.snapshot_schema >= 1, "snapshot_schema")
    }
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct LinkAgreement {
    pub proto: LinkProto,
    pub features: BTreeSet<String>,
    pub dave_versions: BTreeSet<u16>,
    pub snapshot_schema: u16,
}

impl LinkAgreement {
    pub fn has(&self, feature: &str) -> bool {
        self.features.contains(feature)
    }

    pub fn has_room(&self, room: &str) -> bool {
        !room.starts_with(crate::signalling::VOICE_STREAM_ROOM_PREFIX)
            || self.has(LINK_FEATURE_STREAM_CONN)
    }

    pub const fn span_limits(&self) -> VoiceSpanLimits {
        VoiceSpanLimits::for_link_minor(self.proto.minor)
    }

    pub const fn crosses(&self) -> bool {
        self.proto.minor >= VOICE_MIGRATE_CROSS_LINK_MINOR
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, thiserror::Error)]
pub enum LinkRefusal {
    #[error("the peers speak different link protocol majors")]
    ProtoMajor,
    #[error("the peers share no DAVE protocol version")]
    DaveVersions,
    #[error("the peers share no snapshot schema")]
    SnapshotSchema,
    #[error("the hello names a different node than the grant")]
    Peer,
}

pub fn link_agree(
    local: &LinkHello,
    remote: &LinkHello,
    expected_peer: &str,
) -> Result<LinkAgreement, LinkRefusal> {
    if remote.node != expected_peer {
        return Err(LinkRefusal::Peer);
    }
    if local.proto.major != remote.proto.major {
        return Err(LinkRefusal::ProtoMajor);
    }
    let dave_versions: BTreeSet<u16> = local
        .dave_versions
        .iter()
        .filter(|version| remote.dave_versions.contains(version))
        .copied()
        .collect();
    if dave_versions.is_empty() {
        return Err(LinkRefusal::DaveVersions);
    }
    let snapshot_schema = local.snapshot_schema.min(remote.snapshot_schema);
    let oldest = local
        .snapshot_schema
        .max(remote.snapshot_schema)
        .saturating_sub(1);
    if !snapshot::snapshot_schema_accepted(snapshot_schema) || snapshot_schema < oldest {
        return Err(LinkRefusal::SnapshotSchema);
    }
    Ok(LinkAgreement {
        proto: LinkProto {
            major: local.proto.major,
            minor: local.proto.minor.min(remote.proto.minor),
        },
        features: local
            .features
            .iter()
            .filter(|feature| remote.features.contains(feature))
            .cloned()
            .collect(),
        dave_versions,
        snapshot_schema,
    })
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum LinkRole {
    Dialler,
    Acceptor,
}

impl LinkRole {
    const fn tag(self) -> u8 {
        match self {
            Self::Dialler => 1,
            Self::Acceptor => 2,
        }
    }
}

const _: () = assert!(VOICE_MIGRATE_SERVER_ID_BYTES_MAX <= u8::MAX as usize);

#[derive(Clone, Copy, Debug)]
pub struct LinkProofInput<'a> {
    role: LinkRole,
    generation: u64,
    dialler: &'a str,
    acceptor: &'a str,
    exporter: &'a [u8; LINK_EXPORTER_BYTES],
}

impl<'a> LinkProofInput<'a> {
    pub fn new(
        role: LinkRole,
        generation: u64,
        dialler: &'a str,
        acceptor: &'a str,
        exporter: &'a [u8; LINK_EXPORTER_BYTES],
    ) -> Result<Self, LinkWireError> {
        check(voice_migrate_server_id_valid(dialler), "proof.dialler")?;
        check(voice_migrate_server_id_valid(acceptor), "proof.acceptor")?;
        Ok(Self {
            role,
            generation,
            dialler,
            acceptor,
            exporter,
        })
    }
}

fn proof_mac(secret: &[u8; LINK_SECRET_BYTES], input: &LinkProofInput<'_>) -> Hmac<Sha256> {
    let mut mac = Hmac::<Sha256>::new_from_slice(secret).expect("HMAC takes any key length");
    mac.update(LINK_PROOF_DOMAIN);
    mac.update(&[input.role.tag()]);
    mac.update(&input.generation.to_be_bytes());
    for node in [input.dialler, input.acceptor] {
        mac.update(&[node.len() as u8]);
        mac.update(node.as_bytes());
    }
    mac.update(input.exporter);
    mac
}

pub fn link_proof(
    secret: &[u8; LINK_SECRET_BYTES],
    input: &LinkProofInput<'_>,
) -> [u8; LINK_PROOF_BYTES] {
    proof_mac(secret, input).finalize().into_bytes().into()
}

pub fn link_proof_verify(
    secret: &[u8; LINK_SECRET_BYTES],
    input: &LinkProofInput<'_>,
    proof: &[u8; LINK_PROOF_BYTES],
) -> bool {
    proof_mac(secret, input).verify_slice(proof).is_ok()
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct LinkHeartbeat {
    pub seq: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub vouch_ms: Option<u32>,
}

impl LinkHeartbeat {
    pub fn validate(&self) -> Result<(), LinkWireError> {
        check(
            self.vouch_ms.is_none_or(|ms| ms <= LINK_VOUCH_MS_MAX),
            "vouch_ms",
        )
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct LinkHeartbeatAck {
    pub seq: u64,
    pub vouch_acknowledged: bool,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct LinkPins {
    pub certificate_hashes: Vec<String>,
}

impl LinkPins {
    pub fn validate(&self) -> Result<(), LinkWireError> {
        check(
            !self.certificate_hashes.is_empty()
                && crate::migrate::voice_migrate_certificate_hashes_valid(&self.certificate_hashes),
            "certificate_hashes",
        )
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum LinkCloseReason {
    Unlinked,
    Aborted,
    Superseded,
    Lapsed,
}

#[derive(Clone, Debug, Eq, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum LinkControl {
    Hello(LinkHello),
    Heartbeat(LinkHeartbeat),
    HeartbeatAck(LinkHeartbeatAck),
    RoomOpen {
        room: String,
        room_tag: u32,
        topology_epoch: u64,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        move_id: Option<String>,
        #[serde(default, skip_serializing_if = "is_false")]
        cross: bool,
    },
    RoomClose {
        room_tag: u32,
        reason: LinkCloseReason,
    },
    Pins(LinkPins),
}

impl LinkControl {
    pub fn validate(&self) -> Result<(), LinkWireError> {
        match self {
            Self::Hello(hello) => hello.validate(),
            Self::Heartbeat(heartbeat) => heartbeat.validate(),
            Self::HeartbeatAck(_) | Self::RoomClose { .. } => Ok(()),
            Self::Pins(pins) => pins.validate(),
            Self::RoomOpen {
                room,
                room_tag,
                move_id,
                cross,
                ..
            } => {
                check(crate::migrate::voice_migrate_room_valid(room), "room")?;
                check(*room_tag != 0, "room_tag")?;
                check(
                    move_id
                        .as_deref()
                        .is_none_or(crate::migrate::voice_migrate_id_valid),
                    "move_id",
                )?;
                check(!*cross || move_id.is_some(), "move_id")
            }
        }
    }
}
