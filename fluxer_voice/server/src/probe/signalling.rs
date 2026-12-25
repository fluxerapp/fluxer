// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::quic::endpoint::QuicTlsAuthentication;
use fluxer_voice_protocol::signalling::{
    VOICE_CERTIFICATE_SHA256_BYTES, VOICE_CERTIFICATE_SHA256S_MAX, VOICE_DAVE_PROTOCOL_VERSION,
    VOICE_GATEWAY_ENCODING, VOICE_GATEWAY_VERSION, VOICE_IDENTIFY_ENGINE_FIELD,
    VOICE_WEBSOCKET_ENDPOINT, VoiceCloseCode, VoiceIdentifyEngine, VoiceOpcode,
};
use serde_json::{Value, json};
use url::Url;

use crate::signalling::session::valid_connection_id;

const NORMAL_CLOSURE: u16 = 1000;
pub const HELLO_INTERVAL_MAX_MS: u64 = 60_000;

#[derive(Clone, Debug, PartialEq, Eq, thiserror::Error)]
pub enum IdentifyError {
    #[error("connection id must be 1 to 32 bytes of [a-z0-9-]")]
    InvalidConnectionId,
    #[error("endpoint must be a ws or wss URL without credentials")]
    InvalidEndpoint,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Identify {
    pub server_id: String,
    pub channel_id: String,
    pub user_id: String,
    pub connection_id: String,
    pub token: String,
    pub engine: Option<VoiceIdentifyEngine>,
}

impl Identify {
    pub fn validate(&self) -> Result<(), IdentifyError> {
        if valid_connection_id(&self.connection_id) {
            Ok(())
        } else {
            Err(IdentifyError::InvalidConnectionId)
        }
    }

    pub fn payload(&self) -> Value {
        let mut payload = json!({
            "server_id": self.server_id,
            "channel_id": self.channel_id,
            "user_id": self.user_id,
            "session_id": self.connection_id,
            "token": self.token,
            "video": false,
            "streams": [],
            "max_dave_protocol_version": VOICE_DAVE_PROTOCOL_VERSION,
        });
        if let Some(engine) = self.engine {
            payload[VOICE_IDENTIFY_ENGINE_FIELD] = Value::from(engine.wire_value());
        }
        payload
    }

    pub fn frame(&self) -> String {
        frame(VoiceOpcode::Identify, self.payload())
    }
}

pub fn frame(op: VoiceOpcode, d: Value) -> String {
    json!({"op": op.value(), "d": d}).to_string()
}

pub fn heartbeat_frame(t: u64) -> String {
    frame(VoiceOpcode::Heartbeat, json!({"t": t, "seq_ack": -1}))
}

pub fn voice_url(endpoint: &Url) -> Result<Url, IdentifyError> {
    if !matches!(endpoint.scheme(), "ws" | "wss")
        || endpoint.host_str().is_none()
        || !endpoint.username().is_empty()
        || endpoint.password().is_some()
    {
        return Err(IdentifyError::InvalidEndpoint);
    }
    let mut url = endpoint.clone();
    let base = endpoint.path().trim_end_matches('/');
    url.set_path(&format!("{base}{}", VOICE_WEBSOCKET_ENDPOINT.path));
    url.set_query(Some(&format!(
        "v={VOICE_GATEWAY_VERSION}&encoding={VOICE_GATEWAY_ENCODING}"
    )));
    url.set_fragment(None);
    Ok(url)
}

pub fn decode_frame(text: &str) -> Option<(VoiceOpcode, Value)> {
    let mut frame: Value = serde_json::from_str(text).ok()?;
    let op = frame
        .get("op")?
        .as_u64()
        .and_then(|op| u32::try_from(op).ok())
        .and_then(VoiceOpcode::from_value)?;
    let d = frame.get_mut("d")?.take();
    Some((op, d))
}

pub fn hello_interval_ms(d: &Value) -> Option<u64> {
    d.get("heartbeat_interval")?
        .as_u64()
        .filter(|interval| (1..=HELLO_INTERVAL_MAX_MS).contains(interval))
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ReadyMedia {
    pub hostname: String,
    pub quic_port: u16,
    pub tls: QuicTlsAuthentication,
}

pub fn parse_ready(d: &Value) -> Option<ReadyMedia> {
    let hostname = d
        .get("hostname")
        .or_else(|| d.get("ip"))?
        .as_str()
        .filter(|hostname| !hostname.is_empty())?;
    let quic_port = d
        .get("port")?
        .as_u64()
        .and_then(|port| u16::try_from(port).ok())
        .filter(|port| *port > 0)?;
    let tls = parse_tls(d.get("quic_tls_authentication")?)?;
    Some(ReadyMedia {
        hostname: hostname.to_owned(),
        quic_port,
        tls,
    })
}

fn parse_tls(value: &Value) -> Option<QuicTlsAuthentication> {
    match value.get("mode")?.as_str()? {
        "web_pki" => Some(QuicTlsAuthentication::WebPki),
        "certificate_hash" => {
            let hashes = value.get("leaf_certificate_sha256s")?.as_array()?;
            if hashes.is_empty() || hashes.len() > VOICE_CERTIFICATE_SHA256S_MAX {
                return None;
            }
            let leaf_certificate_sha256s = hashes
                .iter()
                .map(|hash| {
                    let bytes = hex::decode(hash.as_str()?).ok()?;
                    <[u8; VOICE_CERTIFICATE_SHA256_BYTES]>::try_from(bytes).ok()
                })
                .collect::<Option<Vec<_>>>()?;
            Some(QuicTlsAuthentication::CertificateHash {
                leaf_certificate_sha256s,
            })
        }
        _ => None,
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CloseClass {
    Normal,
    Voice(VoiceCloseCode),
    Unknown(u16),
    NoCloseFrame,
}

pub fn classify_close(code: Option<u16>) -> CloseClass {
    match code {
        None => CloseClass::NoCloseFrame,
        Some(NORMAL_CLOSURE) => CloseClass::Normal,
        Some(code) => {
            VoiceCloseCode::from_value(code).map_or(CloseClass::Unknown(code), CloseClass::Voice)
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ProbeClose {
    pub code: Option<u16>,
    pub reason: String,
}

impl ProbeClose {
    pub fn class(&self) -> CloseClass {
        classify_close(self.code)
    }
}
