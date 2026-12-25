// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod claim;
pub mod control;
pub mod steps;
pub mod wire;

use std::collections::BTreeSet;

use crate::signalling::{VOICE_CERTIFICATE_SHA256_BYTES, VOICE_CERTIFICATE_SHA256S_MAX};

pub const VOICE_MIGRATE_CAPABILITY: &str = "migrate.v2";
pub const VOICE_MIGRATE_HPKE_PUBLIC_KEY_BYTES: usize = 1_216;
pub const VOICE_MIGRATE_LINK_CAPABILITY_PREFIX: &str = "link.1.";
pub const VOICE_NODE_FEATURE_EVACUATE: &str = "evacuate";
pub const VOICE_NODE_FEATURE_MIGRATE: &str = "migrate";
pub const VOICE_NODE_FEATURE_OPERATOR_STATE: &str = "operator_state";
pub const VOICE_MIGRATE_ID_BYTES_MAX: usize = 64;
pub const VOICE_MIGRATE_SERVER_ID_BYTES_MAX: usize = 128;
pub const VOICE_MIGRATE_REGION_ID_BYTES_MAX: usize = 64;
pub const VOICE_MIGRATE_ROOM_BYTES_MAX: usize = 128;
pub const VOICE_MIGRATE_CONN_BYTES_MAX: usize = 32;
pub const VOICE_MIGRATE_USER_ID_BYTES_MAX: usize = 20;
pub const VOICE_MIGRATE_ENDPOINT_BYTES_MAX: usize = 253 + ":65535".len();
pub const VOICE_MIGRATE_GATEWAY_ENDPOINT_BYTES_MAX: usize = 512;
pub const VOICE_MIGRATE_SPAN_NODES_LEGACY: usize = 5;
pub const VOICE_MIGRATE_SPAN_NODES_ENVELOPE: usize = 64;
pub const VOICE_MIGRATE_SPAN_PEERS_PER_NODE: usize = 1_024;
pub const VOICE_MIGRATE_WIDE_SPAN_LINK_MINOR: u16 = 1;
pub const VOICE_MIGRATE_CROSS_LINK_MINOR: u16 = 1;

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct VoiceSpanLimits {
    pub nodes: usize,
    pub peers: usize,
}

impl VoiceSpanLimits {
    pub const LEGACY: Self = Self::of_nodes(VOICE_MIGRATE_SPAN_NODES_LEGACY);
    pub const ENVELOPE: Self = Self::of_nodes(VOICE_MIGRATE_SPAN_NODES_ENVELOPE);

    const fn of_nodes(nodes: usize) -> Self {
        Self {
            nodes,
            peers: nodes * VOICE_MIGRATE_SPAN_PEERS_PER_NODE,
        }
    }

    pub const fn for_link_minor(minor: u16) -> Self {
        if minor >= VOICE_MIGRATE_WIDE_SPAN_LINK_MINOR {
            Self::ENVELOPE
        } else {
            Self::LEGACY
        }
    }

    pub const fn satellites(self) -> usize {
        self.nodes - 1
    }

    pub const fn links(self) -> usize {
        self.nodes * (self.nodes - 1) / 2
    }

    pub const fn min(self, other: Self) -> Self {
        Self {
            nodes: if self.nodes < other.nodes {
                self.nodes
            } else {
                other.nodes
            },
            peers: if self.peers < other.peers {
                self.peers
            } else {
                other.peers
            },
        }
    }

    pub const fn admits(self, nodes: usize, peers: usize) -> bool {
        nodes <= self.nodes && peers <= self.peers
    }
}

const _: () = assert!(VoiceSpanLimits::LEGACY.peers == 5 * 1_024);
const _: () = assert!(VoiceSpanLimits::ENVELOPE.nodes > VoiceSpanLimits::LEGACY.nodes);
const _: () = assert!(VOICE_MIGRATE_CROSS_LINK_MINOR <= VOICE_MIGRATE_WIDE_SPAN_LINK_MINOR);

pub(crate) const fn is_false(value: &bool) -> bool {
    !*value
}
pub const VOICE_MOVE_TOMBSTONE_EXTRA_MS: u64 = 10_000;

pub const fn voice_move_tombstone_ms(resume_window_ms: u64) -> u64 {
    resume_window_ms + VOICE_MOVE_TOMBSTONE_EXTRA_MS
}

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum MigrateWireError {
    #[error("malformed migration payload: {0}")]
    Malformed(String),
    #[error("migration field {0} is out of range")]
    OutOfRange(&'static str),
    #[error("migration field {0} repeats a value that must be unique")]
    Duplicate(&'static str),
    #[error("migration field {0} does not fit the rest of the payload")]
    Inconsistent(&'static str),
    #[error("unsupported migration version {0}")]
    Version(u64),
    #[error("migration value is {0} bytes, above the bound")]
    TooLarge(usize),
}

impl MigrateWireError {
    pub(crate) fn malformed(error: impl std::fmt::Display) -> Self {
        Self::Malformed(error.to_string())
    }
}

pub(crate) fn check(valid: bool, field: &'static str) -> Result<(), MigrateWireError> {
    valid
        .then_some(())
        .ok_or(MigrateWireError::OutOfRange(field))
}

pub fn voice_migrate_id_valid(id: &str) -> bool {
    !id.is_empty()
        && id.len() <= VOICE_MIGRATE_ID_BYTES_MAX
        && id
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || byte == b'-' || byte == b'_')
}

pub fn voice_migrate_server_id_valid(id: &str) -> bool {
    !id.is_empty()
        && id.len() <= VOICE_MIGRATE_SERVER_ID_BYTES_MAX
        && id
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_' | b'.'))
}

pub fn voice_migrate_region_id_valid(id: &str) -> bool {
    !id.is_empty()
        && id.len() <= VOICE_MIGRATE_REGION_ID_BYTES_MAX
        && id
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_'))
}

pub fn voice_migrate_room_valid(room: &str) -> bool {
    !room.is_empty()
        && room.len() <= VOICE_MIGRATE_ROOM_BYTES_MAX
        && room
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || byte == b'_')
}

pub fn voice_migrate_conn_valid(conn: &str) -> bool {
    !conn.is_empty()
        && conn.len() <= VOICE_MIGRATE_CONN_BYTES_MAX
        && conn
            .bytes()
            .all(|byte| byte.is_ascii_lowercase() || byte.is_ascii_digit() || byte == b'-')
}

pub fn voice_migrate_user_id_valid(user_id: &str) -> bool {
    !user_id.is_empty()
        && user_id.len() <= VOICE_MIGRATE_USER_ID_BYTES_MAX
        && user_id.bytes().all(|byte| byte.is_ascii_digit())
        && !user_id.starts_with('0')
        && user_id.parse::<u64>().is_ok()
}

pub fn voice_migrate_endpoint_valid(endpoint: &str) -> bool {
    let Some((host, port)) = endpoint.rsplit_once(':') else {
        return false;
    };
    let host = host
        .strip_prefix('[')
        .and_then(|inner| inner.strip_suffix(']'))
        .unwrap_or(host);
    endpoint.len() <= VOICE_MIGRATE_ENDPOINT_BYTES_MAX
        && !host.is_empty()
        && host
            .bytes()
            .all(|byte| byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'.' | b':'))
        && port.parse::<u16>().is_ok_and(|port| port != 0)
        && !port.starts_with('0')
}

pub fn voice_migrate_gateway_endpoint_valid(endpoint: &str) -> bool {
    if endpoint.len() > VOICE_MIGRATE_GATEWAY_ENDPOINT_BYTES_MAX {
        return false;
    }
    let Some(rest) = endpoint
        .strip_prefix("wss://")
        .or_else(|| endpoint.strip_prefix("ws://"))
    else {
        return voice_migrate_endpoint_valid(endpoint);
    };
    let (authority, path) = rest.find('/').map_or((rest, ""), |at| rest.split_at(at));
    let authority_valid = if authority.ends_with(']') || !authority.contains(':') {
        let host = authority
            .strip_prefix('[')
            .and_then(|inner| inner.strip_suffix(']'))
            .unwrap_or(authority);
        !host.is_empty()
            && host
                .bytes()
                .all(|byte| byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'.' | b':'))
    } else {
        voice_migrate_endpoint_valid(authority)
    };
    authority_valid
        && path.bytes().all(|byte| {
            byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'.' | b'_' | b'~' | b'/')
        })
}

pub fn voice_migrate_certificate_hashes_valid(hashes: &[String]) -> bool {
    let unique: BTreeSet<&str> = hashes.iter().map(String::as_str).collect();
    hashes.len() <= VOICE_CERTIFICATE_SHA256S_MAX
        && unique.len() == hashes.len()
        && hashes.iter().all(|hash| {
            hash.len() == VOICE_CERTIFICATE_SHA256_BYTES * 2
                && hash
                    .bytes()
                    .all(|byte| byte.is_ascii_digit() || (b'a'..=b'f').contains(&byte))
        })
}

pub(crate) fn unique_nonzero_ssrcs(
    ssrcs: impl IntoIterator<Item = u32>,
    max: usize,
    field: &'static str,
) -> Result<(), MigrateWireError> {
    let mut seen = BTreeSet::new();
    for ssrc in ssrcs {
        if ssrc == 0 {
            return Err(MigrateWireError::OutOfRange(field));
        }
        if !seen.insert(ssrc) {
            return Err(MigrateWireError::Duplicate(field));
        }
    }
    check(!seen.is_empty() && seen.len() <= max, field)
}

pub(crate) mod base64url {
    use base64::Engine;
    use base64::engine::general_purpose::URL_SAFE_NO_PAD;
    use serde::de::Error as _;
    use serde::{Deserialize, Deserializer, Serializer};

    pub fn serialize<S: Serializer, const N: usize>(
        bytes: &[u8; N],
        serializer: S,
    ) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(&URL_SAFE_NO_PAD.encode(bytes))
    }

    pub fn deserialize<'de, D: Deserializer<'de>, const N: usize>(
        deserializer: D,
    ) -> Result<[u8; N], D::Error> {
        let text = String::deserialize(deserializer)?;
        decode(&text).ok_or_else(|| D::Error::custom(format!("expected {N} base64url bytes")))
    }

    pub fn decode<const N: usize>(text: &str) -> Option<[u8; N]> {
        let bytes = URL_SAFE_NO_PAD.decode(text).ok()?;
        let array: [u8; N] = bytes.try_into().ok()?;
        (URL_SAFE_NO_PAD.encode(array) == text).then_some(array)
    }
}
