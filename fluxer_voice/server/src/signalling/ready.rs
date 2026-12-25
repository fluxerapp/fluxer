// SPDX-License-Identifier: AGPL-3.0-or-later

use base64::Engine;
use base64::engine::general_purpose::STANDARD;
use fluxer_voice_protocol::migrate::wire::ReadyMove;
use fluxer_voice_protocol::signalling::{
    VOICE_CERTIFICATE_SHA256_BYTES, VOICE_CONNECT_TOKEN_BYTES, VOICE_DAVE_PROTOCOL_VERSION,
    VOICE_HELLO_FEATURES_FIELD, VOICE_MEDIA_CAPABILITIES_SUPPORTED, VOICE_NODE_FEATURES,
    VOICE_READY_MIGRATE_FIELD, VOICE_READY_MOVE_FIELD, VOICE_READY_QOS_LIMITS_FIELD,
    VoiceMediaSource,
};
use fluxer_voice_protocol::stage::MediaProtection;
use serde_json::{Value, json};

use crate::config::VideoCeilings;

pub const MEDIA_MODE: &str = "aead_quic_tls13";
pub const AUDIO_CODEC: &str = "opus";
pub const STREAM_OFFERS_MAX: usize = 16;
pub const OFFER_BITRATE_MAX: u64 = 100_000_000;

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StreamOffer {
    pub source: VoiceMediaSource,
    pub rid: String,
    pub quality: u8,
    pub active: bool,
    pub max_bitrate: u64,
    pub max_framerate: u32,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct StreamAssignment {
    pub source: VoiceMediaSource,
    pub rid: String,
    pub ssrc: u32,
    pub rtx_ssrc: u32,
    pub quality: u8,
    pub active: bool,
    pub max_bitrate: u64,
    pub max_framerate: u32,
    pub max_height: u32,
    pub max_pixels: u64,
    pub max_long_edge: u32,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum QuicTlsAuthentication {
    WebPki,
    CertificateHash(Vec<[u8; VOICE_CERTIFICATE_SHA256_BYTES]>),
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct NodeMedia {
    pub hostname: String,
    pub quic_port: u16,
    pub ceilings: VideoCeilings,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Ready {
    pub ssrc: u32,
    pub screen_audio_ssrc: u32,
    pub streams: Vec<StreamAssignment>,
    pub hostname: String,
    pub quic_port: u16,
    pub connect_token: [u8; VOICE_CONNECT_TOKEN_BYTES],
    pub tls: QuicTlsAuthentication,
}

pub fn hello(heartbeat_interval_ms: u64, version: u32) -> Value {
    json!({
        "heartbeat_interval": heartbeat_interval_ms,
        "v": version,
        VOICE_HELLO_FEATURES_FIELD: VOICE_NODE_FEATURES,
    })
}

pub fn ready(ready: &Ready) -> Value {
    let streams: Vec<Value> = ready.streams.iter().map(assignment).collect();
    json!({
        "ssrc": ready.ssrc,
        "ip": ready.hostname,
        "port": ready.quic_port,
        "modes": [MEDIA_MODE],
        "experiments": [],
        "streams": streams,
        "media_capabilities": VOICE_MEDIA_CAPABILITIES_SUPPORTED,
        "connect_token": STANDARD.encode(ready.connect_token),
        "quic_tls_authentication": tls_authentication(&ready.tls),
    })
}

pub fn stream_ready(ready: &Ready) -> Value {
    let mut payload = self::ready(ready);
    if ready.screen_audio_ssrc != 0 {
        payload["ssrc"] = Value::from(ready.screen_audio_ssrc);
    }
    payload
}

fn assignment(stream: &StreamAssignment) -> Value {
    json!({
        "type": "video",
        "source": stream.source.wire_value(),
        "rid": stream.rid,
        "ssrc": stream.ssrc,
        "rtx_ssrc": stream.rtx_ssrc,
        "quality": stream.quality,
        "active": stream.active,
        "max_bitrate": stream.max_bitrate,
        "max_framerate": stream.max_framerate,
        "max_resolution": max_resolution(stream.max_height),
    })
}

pub fn max_resolution(max_height: u32) -> Value {
    if max_height == 0 {
        return json!({"type": "source", "width": 0, "height": 0});
    }
    json!({
        "type": "fixed",
        "width": crate::qos::policy::long_edge_for_height(max_height),
        "height": max_height,
    })
}

pub fn tls_authentication(tls: &QuicTlsAuthentication) -> Value {
    match tls {
        QuicTlsAuthentication::WebPki => json!({"mode": "web_pki"}),
        QuicTlsAuthentication::CertificateHash(hashes) => json!({
            "mode": "certificate_hash",
            "leaf_certificate_sha256s": hashes.iter().map(hex::encode).collect::<Vec<_>>(),
        }),
    }
}

pub fn negotiate_qos_limits(ready: &mut Value, version: u16, streams: &[StreamAssignment]) {
    ready[VOICE_READY_QOS_LIMITS_FIELD] = Value::from(version);
    if let Some(entries) = ready["streams"].as_array_mut() {
        for (entry, stream) in entries.iter_mut().zip(streams) {
            entry["max_pixels"] = Value::from(stream.max_pixels);
            entry["max_long_edge"] = Value::from(stream.max_long_edge);
        }
    }
}

pub fn negotiate_migrate(ready: &mut Value, version: u16) {
    ready[VOICE_READY_MIGRATE_FIELD] = Value::from(version);
}

pub fn bind_move(ready: &mut Value, moved: &ReadyMove) {
    ready[VOICE_READY_MOVE_FIELD] = moved.to_value();
}

pub fn session_description(
    video_codec: &str,
    media_session_id: &str,
    protection: MediaProtection,
) -> Value {
    json!({
        "audio_codec": AUDIO_CODEC,
        "video_codec": video_codec,
        "media_session_id": media_session_id,
        "mode": MEDIA_MODE,
        "dave_protocol_version":
            protection.announced_dave_protocol_version(VOICE_DAVE_PROTOCOL_VERSION),
    })
}
