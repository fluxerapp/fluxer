// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeSet, HashMap};

use base64::Engine;
use base64::engine::general_purpose::{STANDARD, URL_SAFE_NO_PAD};
use fluxer_voice_protocol::migrate::claim::MigrateClaim;
use hmac::{Hmac, KeyInit, Mac};
use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

type HmacSha256 = Hmac<Sha256>;

pub const ALGORITHM: &str = "HS256";
pub const TOKEN_TYPE: &str = "JWT";
pub const CONNECT_AUDIENCE: &str = "fluxer-voice-connect";
pub const CONTROL_AUDIENCE: &str = "fluxer-voice-control";
pub const EVENT_AUDIENCE: &str = "fluxer-voice-event";
pub const NODE_AUDIENCE: &str = "fluxer-voice-node";
pub const NODE_PATH: &str = "/voice/node";
pub const CLOCK_TOLERANCE_SECS: u64 = 60;
pub const CONNECT_TOKEN_TTL_SECS: u64 = 600;
pub const CONTROL_MAX_LIFETIME_SECS: u64 = 60;
pub const EVENT_LIFETIME_SECS: u64 = 300;
pub const CONTROL_REPLAY_WINDOW_SECS: u64 = 120;
pub const CONTROL_REPLAY_ENTRIES_MAX: usize = 65_536;
pub const NODE_LIFETIME_SECS: u64 = 120;
pub const NODE_JTI_BYTES: usize = 16;

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
pub enum AuthError {
    #[error("malformed token")]
    Malformed,
    #[error("unsupported token algorithm")]
    Algorithm,
    #[error("token issuer or key id does not match this node")]
    Issuer,
    #[error("token signature does not verify")]
    Signature,
    #[error("token audience does not match")]
    Audience,
    #[error("token expired")]
    Expired,
    #[error("token not valid yet")]
    NotYetValid,
    #[error("token lifetime exceeds the limit for its audience")]
    Lifetime,
    #[error("token method or path does not match the request")]
    Request,
    #[error("token body hash does not match the request body")]
    BodyHash,
    #[error("token already used")]
    Replay,
    #[error("the replay cache is full")]
    ReplayCacheFull,
}

impl AuthError {
    pub fn code(self) -> &'static str {
        match self {
            Self::Malformed => "malformed",
            Self::Algorithm => "bad_alg",
            Self::Issuer => "wrong_iss",
            Self::Signature => "bad_signature",
            Self::Audience => "wrong_aud",
            Self::Expired => "expired",
            Self::NotYetValid => "not_yet_valid",
            Self::Lifetime => "lifetime_too_long",
            Self::Request => "request_mismatch",
            Self::BodyHash => "bad_body_hash",
            Self::Replay => "replay",
            Self::ReplayCacheFull => "replay_cache_full",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Header {
    pub alg: String,
    pub kid: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub typ: Option<String>,
}

impl Header {
    pub fn hs256(kid: &str) -> Self {
        Self {
            alg: ALGORITHM.to_owned(),
            kid: kid.to_owned(),
            typ: Some(TOKEN_TYPE.to_owned()),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "lowercase")]
pub enum SessionKind {
    Guild,
    Call,
    Stream,
}

impl SessionKind {
    pub const fn wire_value(self) -> &'static str {
        match self {
            Self::Guild => "guild",
            Self::Call => "call",
            Self::Stream => "stream",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct Grants {
    pub speak: bool,
    pub stream: bool,
    pub subscribe: bool,
    pub video: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub priority_speaker: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub struct MediaCaps {
    pub camera_max_framerate: u32,
    pub camera_max_height: u32,
    pub screen_max_bitrate_bps: u64,
    pub screen_max_framerate: u32,
    pub screen_max_height: u32,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
pub struct DirectClaim {
    #[serde(default)]
    pub consent: bool,
    #[serde(default)]
    pub eligible: bool,
    #[serde(default)]
    pub assigned: bool,
    #[serde(default)]
    pub native: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub relay_only: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub mesh: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub mesh_max: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub probe_ms: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub attempts_max: Option<u32>,
}

impl DirectClaim {
    pub const fn pair_capable(self) -> bool {
        self.eligible && self.native && !self.mesh
    }

    pub const fn mesh_capable(self) -> bool {
        self.eligible && self.native && self.mesh
    }
}

pub struct TurnCredential {
    pub username: String,
    pub credential: String,
}

impl std::fmt::Debug for TurnCredential {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("TurnCredential")
            .finish_non_exhaustive()
    }
}

pub fn turn_rest_credential(
    secret: &[u8],
    expires_unix: u64,
    connection_id: &str,
    direct_id: &str,
) -> TurnCredential {
    let mut hasher = Sha256::new();
    hasher.update(connection_id.as_bytes());
    hasher.update(direct_id.as_bytes());
    let digest = hasher.finalize();
    let username = format!("{expires_unix}:{}", hex::encode(&digest[..8]));
    let mut mac = <Hmac<sha1::Sha1> as KeyInit>::new_from_slice(secret)
        .expect("HMAC accepts a key of any length");
    mac.update(username.as_bytes());
    let credential = STANDARD.encode(mac.finalize().into_bytes());
    TurnCredential {
        username,
        credential,
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct ConnectClaims {
    pub aud: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub authorized_us: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub rejoin_size: Option<u16>,
    pub cid: String,
    pub conn: String,
    pub deaf: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub direct: Option<DirectClaim>,
    pub entity_key: String,
    pub exp: u64,
    pub grants: Grants,
    pub iat: u64,
    pub iss: String,
    pub jti: String,
    pub kind: SessionKind,
    pub media_caps: MediaCaps,
    pub metadata: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub mig: Option<serde_json::Value>,
    pub mute: bool,
    pub nbf: u64,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub qos: Option<serde_json::Value>,
    pub room: String,
    pub sub: String,
    pub uid: String,
}

impl ConnectClaims {
    pub fn migrate_claim(&self) -> Option<MigrateClaim> {
        let value = self.mig.as_ref()?;
        let claim = match MigrateClaim::from_value(value) {
            Ok(claim) => claim,
            Err(error) => {
                tracing::warn!(
                    event = "voice_migrate_claim_refused",
                    error = %error,
                    "voice migrate claim did not validate and the session negotiates no moves"
                );
                return None;
            }
        };
        if claim.conn != self.conn {
            tracing::warn!(
                event = "voice_migrate_claim_refused",
                error = "connection_mismatch",
                "voice migrate claim is for another connection and the session negotiates no moves"
            );
            return None;
        }
        Some(claim)
    }

    pub fn authorized_us(&self) -> u64 {
        crate::control::revocation::token_authorized_us(self.authorized_us, self.iat)
    }

    pub fn early_media_key(&self) -> String {
        match self.migrate_claim().and_then(|claim| claim.move_id) {
            Some(move_id) => format!("{}/{move_id}/{}", self.jti, self.iat),
            None => self.jti.clone(),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct ControlClaims {
    pub aud: String,
    pub exp: u64,
    pub iat: u64,
    pub iss: String,
    pub jti: String,
    pub method: String,
    pub path: String,
    pub sha256: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct EventClaims {
    pub aud: String,
    pub exp: u64,
    pub iat: u64,
    pub iss: String,
    pub jti: String,
    pub sha256: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct NodeClaims {
    pub aud: String,
    pub exp: u64,
    pub iat: u64,
    pub iss: String,
    pub jti: String,
    pub method: String,
    pub path: String,
    pub sha256: String,
}

#[derive(Deserialize)]
struct RegisteredClaims {
    iss: String,
    aud: String,
    exp: u64,
    #[serde(default)]
    nbf: Option<u64>,
}

pub struct ControlRequest<'a> {
    pub method: &'a str,
    pub path: &'a str,
    pub body: &'a [u8],
}

pub struct NodeCredentials {
    api_key: String,
    secret: String,
    previous_secret: Option<String>,
}

impl NodeCredentials {
    pub fn new(
        api_key: impl Into<String>,
        secret: impl Into<String>,
        previous_secret: Option<String>,
    ) -> Self {
        Self {
            api_key: api_key.into(),
            secret: secret.into(),
            previous_secret: previous_secret.filter(|previous| !previous.is_empty()),
        }
    }

    pub fn from_config(config: &crate::config::Config) -> Self {
        Self::new(
            config.api_key.clone(),
            config.api_secret.expose(),
            config
                .api_secret_previous
                .as_ref()
                .map(|previous| previous.expose().to_owned()),
        )
    }

    pub fn api_key(&self) -> &str {
        &self.api_key
    }

    pub fn verify_connect(&self, token: &str, now: u64) -> Result<ConnectClaims, AuthError> {
        connect_lifetime(self.verify(token, CONNECT_AUDIENCE, now, Expiry::Checked)?)
    }

    pub fn verify_resume(&self, token: &str, now: u64) -> Result<ConnectClaims, AuthError> {
        connect_lifetime(self.verify(token, CONNECT_AUDIENCE, now, Expiry::Ignored)?)
    }

    pub fn verify_control(
        &self,
        token: &str,
        request: &ControlRequest<'_>,
        now: u64,
        replay: &mut ReplayCache,
    ) -> Result<ControlClaims, AuthError> {
        let claims: ControlClaims = self.verify(token, CONTROL_AUDIENCE, now, Expiry::Checked)?;
        check_lifetime(claims.exp, now, CONTROL_MAX_LIFETIME_SECS)?;
        if claims.method != request.method || claims.path != request.path {
            return Err(AuthError::Request);
        }
        check_body_hash(&claims.sha256, request.body)?;
        replay.check_and_insert(&claims.jti, claims.exp, now)?;
        Ok(claims)
    }

    pub fn sign_event(&self, jti: &str, body: &[u8], now: u64) -> String {
        let claims = EventClaims {
            aud: EVENT_AUDIENCE.to_owned(),
            exp: now + EVENT_LIFETIME_SECS,
            iat: now,
            iss: self.api_key.clone(),
            jti: jti.to_owned(),
            sha256: body_sha256(body),
        };
        sign(&self.api_key, &self.secret, &claims)
    }

    pub fn sign_node(&self, method: &str, body: &[u8], now: u64) -> String {
        self.sign_node_with_jti(method, &node_jti(), body, now)
    }

    pub fn sign_node_with_jti(&self, method: &str, jti: &str, body: &[u8], now: u64) -> String {
        let claims = NodeClaims {
            aud: NODE_AUDIENCE.to_owned(),
            exp: now + NODE_LIFETIME_SECS,
            iat: now,
            iss: self.api_key.clone(),
            jti: jti.to_owned(),
            method: method.to_owned(),
            path: NODE_PATH.to_owned(),
            sha256: node_body_sha256(body),
        };
        sign(&self.api_key, &self.secret, &claims)
    }

    fn verify<T: DeserializeOwned>(
        &self,
        token: &str,
        audience: &str,
        now: u64,
        expiry: Expiry,
    ) -> Result<T, AuthError> {
        let mut segments = token.split('.');
        let (Some(header_segment), Some(payload_segment), Some(signature_segment), None) = (
            segments.next(),
            segments.next(),
            segments.next(),
            segments.next(),
        ) else {
            return Err(AuthError::Malformed);
        };
        let header: Header = decode_json(header_segment)?;
        if header.alg != ALGORITHM {
            return Err(AuthError::Algorithm);
        }
        if header.kid != self.api_key {
            return Err(AuthError::Issuer);
        }
        let signature = URL_SAFE_NO_PAD
            .decode(signature_segment)
            .map_err(|_| AuthError::Malformed)?;
        let signing_input = &token[..header_segment.len() + 1 + payload_segment.len()];
        let verified = std::iter::once(self.secret.as_str())
            .chain(self.previous_secret.as_deref())
            .any(|secret| {
                keyed_mac(secret, signing_input)
                    .verify_slice(&signature)
                    .is_ok()
            });
        if !verified {
            return Err(AuthError::Signature);
        }
        let payload = URL_SAFE_NO_PAD
            .decode(payload_segment)
            .map_err(|_| AuthError::Malformed)?;
        let registered: RegisteredClaims =
            serde_json::from_slice(&payload).map_err(|_| AuthError::Malformed)?;
        if registered.iss != self.api_key {
            return Err(AuthError::Issuer);
        }
        if registered.aud != audience {
            return Err(AuthError::Audience);
        }
        if registered
            .nbf
            .is_some_and(|nbf| nbf > now.saturating_add(CLOCK_TOLERANCE_SECS))
        {
            return Err(AuthError::NotYetValid);
        }
        if expiry == Expiry::Checked && now > registered.exp.saturating_add(CLOCK_TOLERANCE_SECS) {
            return Err(AuthError::Expired);
        }
        serde_json::from_slice(&payload).map_err(|_| AuthError::Malformed)
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum Expiry {
    Checked,
    Ignored,
}

#[derive(Default)]
pub struct ReplayCache {
    seen_until: HashMap<String, u64>,
    expiries: BTreeSet<(u64, String)>,
}

impl ReplayCache {
    pub fn check_and_insert(&mut self, jti: &str, exp: u64, now: u64) -> Result<(), AuthError> {
        if jti.is_empty() {
            return Err(AuthError::Malformed);
        }
        while let Some((until, _)) = self.expiries.first()
            && *until < now
        {
            let (_, expired) = self
                .expiries
                .pop_first()
                .expect("the first entry is present");
            assert!(self.seen_until.remove(&expired).is_some());
        }
        if self.seen_until.contains_key(jti) {
            return Err(AuthError::Replay);
        }
        if self.seen_until.len() >= CONTROL_REPLAY_ENTRIES_MAX {
            return Err(AuthError::ReplayCacheFull);
        }
        let until = exp
            .saturating_add(CLOCK_TOLERANCE_SECS)
            .max(now.saturating_add(CONTROL_REPLAY_WINDOW_SECS));
        self.seen_until.insert(jti.to_owned(), until);
        self.expiries.insert((until, jti.to_owned()));
        assert_eq!(self.seen_until.len(), self.expiries.len());
        Ok(())
    }

    pub fn len(&self) -> usize {
        self.seen_until.len()
    }

    pub fn is_empty(&self) -> bool {
        self.seen_until.is_empty()
    }
}

pub fn sign<T: Serialize>(api_key: &str, secret: &str, claims: &T) -> String {
    encode(&Header::hs256(api_key), claims, secret)
}

pub fn encode<H: Serialize, T: Serialize>(header: &H, claims: &T, secret: &str) -> String {
    let mut token = encode_json(header);
    token.push('.');
    token.push_str(&encode_json(claims));
    let signature = keyed_mac(secret, &token).finalize().into_bytes();
    token.push('.');
    token.push_str(&URL_SAFE_NO_PAD.encode(signature));
    token
}

pub fn body_sha256(body: &[u8]) -> String {
    STANDARD.encode(Sha256::digest(body))
}

fn node_jti() -> String {
    let mut bytes = [0u8; NODE_JTI_BYTES];
    crate::entropy::fill(&mut bytes).expect("the operating system provides randomness");
    URL_SAFE_NO_PAD.encode(bytes)
}

pub fn node_body_sha256(body: &[u8]) -> String {
    if body.is_empty() {
        String::new()
    } else {
        body_sha256(body)
    }
}

pub fn unix_now() -> u64 {
    crate::clock::since_unix_epoch().as_secs()
}

pub fn unix_now_ms() -> u64 {
    u64::try_from(crate::clock::since_unix_epoch().as_millis()).unwrap_or(u64::MAX)
}

fn connect_lifetime(claims: ConnectClaims) -> Result<ConnectClaims, AuthError> {
    if claims.exp.saturating_sub(claims.iat) > CONNECT_TOKEN_TTL_SECS {
        return Err(AuthError::Lifetime);
    }
    Ok(claims)
}

fn check_lifetime(exp: u64, now: u64, max_lifetime: u64) -> Result<(), AuthError> {
    if exp > now.saturating_add(max_lifetime + CLOCK_TOLERANCE_SECS) {
        return Err(AuthError::Lifetime);
    }
    Ok(())
}

fn check_body_hash(claimed: &str, body: &[u8]) -> Result<(), AuthError> {
    if claimed != body_sha256(body) {
        return Err(AuthError::BodyHash);
    }
    Ok(())
}

fn keyed_mac(secret: &str, signing_input: &str) -> HmacSha256 {
    let mut mac =
        HmacSha256::new_from_slice(secret.as_bytes()).expect("HMAC accepts any key length");
    mac.update(signing_input.as_bytes());
    mac
}

fn encode_json<T: Serialize>(value: &T) -> String {
    let json = serde_json::to_vec(value).expect("token parts serialise to JSON");
    URL_SAFE_NO_PAD.encode(json)
}

fn decode_json<T: DeserializeOwned>(segment: &str) -> Result<T, AuthError> {
    let bytes = URL_SAFE_NO_PAD
        .decode(segment)
        .map_err(|_| AuthError::Malformed)?;
    serde_json::from_slice(&bytes).map_err(|_| AuthError::Malformed)
}
