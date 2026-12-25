// SPDX-License-Identifier: AGPL-3.0-or-later

pub use fluxer_voice_dave::transition::{
    MLS_FRAME_BYTES_MAX, WEBSOCKET_FRAME_BYTES_MAX as FRAME_BYTES_MAX,
};
use fluxer_voice_protocol::codec::contract::{
    CodecAdvertisement, codec_advertisement_count_is_valid, validate_codec_advertisements,
};
use fluxer_voice_protocol::media_contract::VOICE_OPUS_PRIORITY;
use fluxer_voice_protocol::signalling::{VOICE_DEFAULT_OPUS_PAYLOAD_TYPE, VoiceOpcode};
use serde_json::{Map, Value};

pub const SERVER_BINARY_HEADER_BYTES: usize = 3;

const _: () = assert!(
    FRAME_BYTES_MAX == fluxer_voice_protocol::commit_welcome::VOICE_GATEWAY_FRAME_BYTES_MAX
);
const _: () = assert!(
    MLS_FRAME_BYTES_MAX == fluxer_voice_protocol::commit_welcome::VOICE_MLS_FRAME_BYTES_MAX
);

pub const JSON_DEPTH_MAX: usize = 32;
pub const JSON_NODE_MAX: usize = 4_096;
pub const JSON_CONTAINER_ENTRY_MAX: usize = 4_096;
pub const JSON_STRING_BYTES_MAX: usize = 65_536;
pub const CODEC_TEXT_BYTES_MAX: usize = u16::MAX as usize;

pub const SPEAKING_FLAGS_MASK: u64 = 7;
pub const SPEAKING_VOICE: u64 = 1;
pub const SPEAKING_SOUNDSHARE: u64 = 2;
pub const SPEAKING_PRIORITY: u64 = 4;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum SpeakingSource {
    Microphone,
    Soundshare,
}

pub fn speaking_flags_valid(flags: u64) -> bool {
    flags & SPEAKING_FLAGS_MASK == flags
}

pub fn speaking_flags_valid_for_source(flags: u64, source: SpeakingSource) -> bool {
    match source {
        SpeakingSource::Microphone => {
            flags == 0 || flags == SPEAKING_VOICE || flags == SPEAKING_VOICE | SPEAKING_PRIORITY
        }
        SpeakingSource::Soundshare => flags == 0 || flags == SPEAKING_SOUNDSHARE,
    }
}

pub fn speaking_has_priority(flags: u64) -> bool {
    flags & SPEAKING_PRIORITY != 0
}

pub fn speaking_without_priority(flags: u64) -> u64 {
    flags & (SPEAKING_FLAGS_MASK ^ SPEAKING_PRIORITY)
}

pub fn json_within_limits(value: &Value) -> bool {
    let mut nodes = 0usize;
    let mut stack = vec![(value, 1usize)];
    while let Some((value, depth)) = stack.pop() {
        nodes += 1;
        if nodes > JSON_NODE_MAX || depth > JSON_DEPTH_MAX {
            return false;
        }
        match value {
            Value::String(text) if text.len() > JSON_STRING_BYTES_MAX => return false,
            Value::Array(items) => {
                if items.len() > JSON_CONTAINER_ENTRY_MAX {
                    return false;
                }
                stack.extend(items.iter().map(|item| (item, depth + 1)));
            }
            Value::Object(entries) => {
                if entries.len() > JSON_CONTAINER_ENTRY_MAX
                    || entries.keys().any(|key| key.len() > JSON_STRING_BYTES_MAX)
                {
                    return false;
                }
                stack.extend(entries.values().map(|item| (item, depth + 1)));
            }
            _ => {}
        }
    }
    true
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Codec {
    pub name: String,
    pub media_type: String,
    pub priority: u32,
    pub payload_type: u32,
    pub rtx_payload_type: Option<u32>,
    pub encode: bool,
    pub decode: bool,
}

pub fn parse_codecs(object: &Map<String, Value>) -> Option<Vec<Codec>> {
    let entries = object
        .get("codecs")?
        .as_array()
        .filter(|entries| codec_advertisement_count_is_valid(entries.len()))?;
    let codecs = entries
        .iter()
        .map(parse_codec)
        .collect::<Option<Vec<_>>>()?;
    validate_codec_advertisements(codecs.iter().map(|codec| CodecAdvertisement {
        name: &codec.name,
        media_type: &codec.media_type,
        priority: codec.priority,
        payload_type: codec.payload_type,
        rtx_payload_type: codec.rtx_payload_type,
        encode: Some(codec.encode),
        decode: Some(codec.decode),
    }))
    .ok()?;
    Some(codecs)
}

pub fn default_opus() -> Codec {
    Codec {
        name: "opus".to_owned(),
        media_type: "audio".to_owned(),
        priority: VOICE_OPUS_PRIORITY,
        payload_type: VOICE_DEFAULT_OPUS_PAYLOAD_TYPE,
        rtx_payload_type: None,
        encode: true,
        decode: true,
    }
}

pub fn parse_session_update(d: &Value) -> Option<Vec<Codec>> {
    let object = d.as_object().filter(|object| object.len() == 1)?;
    parse_codecs(object)
}

pub fn empty_object(d: &Value) -> bool {
    d.as_object().is_some_and(Map::is_empty)
}

fn parse_codec(entry: &Value) -> Option<Codec> {
    let object = entry.as_object().filter(|object| {
        (4..=7).contains(&object.len())
            && object.keys().all(|key| {
                matches!(
                    key.as_str(),
                    "name"
                        | "type"
                        | "payload_type"
                        | "rtx_payload_type"
                        | "priority"
                        | "encode"
                        | "decode"
                )
            })
    })?;
    Some(Codec {
        name: codec_text(object, "name")?,
        media_type: codec_text(object, "type")?,
        priority: uint32(object.get("priority")?)?,
        payload_type: uint32(object.get("payload_type")?)?,
        rtx_payload_type: match object.get("rtx_payload_type") {
            None => None,
            Some(value) => Some(uint32(value)?),
        },
        encode: optional_flag(object, "encode")?,
        decode: optional_flag(object, "decode")?,
    })
}

fn codec_text(object: &Map<String, Value>, key: &str) -> Option<String> {
    object
        .get(key)?
        .as_str()
        .filter(|text| !text.is_empty() && text.len() <= CODEC_TEXT_BYTES_MAX)
        .map(str::to_owned)
}

fn uint32(value: &Value) -> Option<u32> {
    value.as_u64().and_then(|value| u32::try_from(value).ok())
}

fn optional_flag(object: &Map<String, Value>, key: &str) -> Option<bool> {
    match object.get(key) {
        None => Some(true),
        Some(value) => value.as_bool(),
    }
}

pub fn frame_bytes_max(op: VoiceOpcode) -> usize {
    match op {
        VoiceOpcode::MlsProposals
        | VoiceOpcode::MlsCommitWelcome
        | VoiceOpcode::MlsAnnounceCommit
        | VoiceOpcode::MlsWelcome => MLS_FRAME_BYTES_MAX,
        _ => FRAME_BYTES_MAX,
    }
}

pub fn binary_payload_bytes_max(op: VoiceOpcode) -> usize {
    frame_bytes_max(op) - SERVER_BINARY_HEADER_BYTES
}

pub fn binary_header(seq: u16, op: u8) -> [u8; SERVER_BINARY_HEADER_BYTES] {
    let [high, low] = seq.to_be_bytes();
    [high, low, op]
}

pub fn encode_binary(seq: u16, op: u8, payload: &[u8]) -> Vec<u8> {
    let mut frame = Vec::with_capacity(SERVER_BINARY_HEADER_BYTES + payload.len());
    frame.extend_from_slice(&binary_header(seq, op));
    frame.extend_from_slice(payload);
    frame
}
