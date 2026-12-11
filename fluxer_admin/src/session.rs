// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::config::AdminConfig;
use axum::{
    http::{HeaderValue, header},
    response::Response,
};
use base64::{Engine as _, engine::general_purpose::URL_SAFE_NO_PAD};
use hmac::{Hmac, KeyInit, Mac};
use rand::RngExt;
use ring::{aead, hkdf};
use serde::{Deserialize, Serialize};
use sha2::Sha256;
use std::time::{SystemTime, UNIX_EPOCH};

type HmacSha256 = Hmac<Sha256>;

const SESSION_COOKIE_PREFIX: &str = "v2.";
const SESSION_KEY_INFO: &[u8] = b"fluxer-admin-session-v2";

#[derive(Clone, Debug, Serialize, Deserialize)]
pub struct Session {
    #[serde(rename = "userId")]
    pub user_id: String,
    #[serde(rename = "accessToken")]
    pub access_token: String,
    #[serde(rename = "createdAt")]
    pub created_at: u64,
}

fn session_key(secret_key: &str) -> aead::LessSafeKey {
    let prk = hkdf::Salt::new(hkdf::HKDF_SHA256, &[]).extract(secret_key.as_bytes());
    let okm = prk
        .expand(&[SESSION_KEY_INFO], &aead::AES_256_GCM)
        .expect("HKDF-SHA256 can produce an AES-256-GCM key");
    aead::LessSafeKey::new(aead::UnboundKey::from(okm))
}

pub fn create_session(user_id: &str, access_token: &str, config: &AdminConfig) -> String {
    let now = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .expect("system clock before Unix epoch")
        .as_secs();
    let session = Session {
        user_id: user_id.to_owned(),
        access_token: access_token.to_owned(),
        created_at: now,
    };
    let mut sealed = serde_json::to_vec(&session).expect("session serialization cannot fail");
    let nonce: [u8; aead::NONCE_LEN] = rand::rng().random();
    session_key(&config.secret_key_base)
        .seal_in_place_append_tag(
            aead::Nonce::assume_unique_for_key(nonce),
            aead::Aad::from(SESSION_COOKIE_NAME.as_bytes()),
            &mut sealed,
        )
        .expect("AES-256-GCM sealing of a session cannot fail");
    let mut cookie = nonce.to_vec();
    cookie.extend_from_slice(&sealed);
    format!("{SESSION_COOKIE_PREFIX}{}", URL_SAFE_NO_PAD.encode(cookie))
}

pub fn parse_session(cookie_value: &str, config: &AdminConfig) -> Option<Session> {
    let encoded = cookie_value.strip_prefix(SESSION_COOKIE_PREFIX)?;
    let decoded = URL_SAFE_NO_PAD.decode(encoded.as_bytes()).ok()?;
    if decoded.len() < aead::NONCE_LEN {
        return None;
    }
    let (nonce, sealed) = decoded.split_at(aead::NONCE_LEN);
    let mut sealed = sealed.to_vec();
    let plain = session_key(&config.secret_key_base)
        .open_in_place(
            aead::Nonce::try_assume_unique_for_key(nonce).ok()?,
            aead::Aad::from(SESSION_COOKIE_NAME.as_bytes()),
            &mut sealed,
        )
        .ok()?;
    let session: Session = serde_json::from_slice(plain).ok()?;
    let now = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .expect("system clock before Unix epoch")
        .as_secs();
    if now.saturating_sub(session.created_at) > config.session_ttl_seconds {
        return None;
    }
    Some(session)
}

fn sign_data(data: &str, secret_key: &str) -> String {
    let mut mac =
        HmacSha256::new_from_slice(secret_key.as_bytes()).expect("HMAC can take key of any size");
    mac.update(data.as_bytes());
    let signature = URL_SAFE_NO_PAD.encode(mac.finalize().into_bytes());
    format!("{data}.{signature}")
}

fn verify_signature<'a>(signed_data: &'a str, secret_key: &str) -> Option<&'a str> {
    let dot_index = signed_data.rfind('.')?;
    let data = &signed_data[..dot_index];
    let provided_signature = &signed_data[dot_index + 1..];
    let mut mac =
        HmacSha256::new_from_slice(secret_key.as_bytes()).expect("HMAC can take key of any size");
    mac.update(data.as_bytes());
    let expected_signature = URL_SAFE_NO_PAD.encode(mac.finalize().into_bytes());
    let provided_bytes = URL_SAFE_NO_PAD.decode(provided_signature).ok()?;
    let expected_bytes = URL_SAFE_NO_PAD.decode(expected_signature.as_bytes()).ok()?;
    if provided_bytes.len() != expected_bytes.len() {
        return None;
    }
    let mut diff = 0u8;
    for (a, b) in provided_bytes.iter().zip(expected_bytes.iter()) {
        diff |= a ^ b;
    }
    if diff == 0 { Some(data) } else { None }
}

pub fn create_csrf_token(user_id: &str, secret_key: &str) -> String {
    let mut rng = rand::rng();
    let nonce: [u8; 16] = rng.random();
    let payload = URL_SAFE_NO_PAD.encode(format!(
        "{}:{}",
        URL_SAFE_NO_PAD.encode(user_id.as_bytes()),
        URL_SAFE_NO_PAD.encode(nonce)
    ));
    sign_data(&payload, secret_key)
}

pub fn verify_csrf_token(token: &str, user_id: &str, secret_key: &str) -> bool {
    let Some(data) = verify_signature(token, secret_key) else {
        return false;
    };
    let Ok(decoded) = URL_SAFE_NO_PAD.decode(data.as_bytes()) else {
        return false;
    };
    let Ok(payload) = String::from_utf8(decoded) else {
        return false;
    };
    let Some((encoded_uid, _nonce)) = payload.split_once(':') else {
        return false;
    };
    match URL_SAFE_NO_PAD.decode(encoded_uid.as_bytes()) {
        Ok(uid_bytes) => uid_bytes == user_id.as_bytes(),
        Err(_) => false,
    }
}

pub const SESSION_COOKIE_NAME: &str = "admin_session";
pub const RETURN_TO_COOKIE_NAME: &str = "admin_return_to";
const RETURN_TO_MAX_AGE_SECONDS: u64 = 600;
const RETURN_TO_MAX_LEN: usize = 2048;
const RETURN_TO_EXCLUDED_PATHS: [&str; 8] = [
    "/login",
    "/logout",
    "/auth",
    "/sso",
    "/oauth2_callback",
    "/static",
    "/_health",
    "/robots.txt",
];

pub(crate) fn cookie_name(name: &str, secure: bool) -> String {
    if secure {
        format!("__Host-{name}")
    } else {
        name.to_owned()
    }
}

pub(crate) fn admin_cookie_path(config: &AdminConfig) -> &str {
    if config.secure_cookies() || config.base_path.is_empty() {
        "/"
    } else {
        config.base_path.as_str()
    }
}

fn clear_cookie_value(name: &str, path: &str, secure: bool) -> String {
    let secure_flag = if secure { "; Secure" } else { "" };
    format!(
        "{}=; Path={path}; HttpOnly; SameSite=Lax; Max-Age=0{secure_flag}",
        cookie_name(name, secure)
    )
}

pub(crate) fn clear_cookie_values(name: &str, config: &AdminConfig) -> Vec<String> {
    let secure = config.secure_cookies();
    let admin_path = admin_cookie_path(config);
    let mut cookies = vec![clear_cookie_value(name, admin_path, secure)];
    if admin_path != "/" {
        cookies.push(clear_cookie_value(name, "/", secure));
    }
    cookies
}

pub(crate) fn is_safe_return_to(target: &str, config: &AdminConfig) -> bool {
    if target.len() > RETURN_TO_MAX_LEN
        || !target.starts_with('/')
        || !target.bytes().all(|byte| byte.is_ascii_graphic())
        || target.contains("//")
        || target.contains('\\')
    {
        return false;
    }
    let Some(rest) = target.strip_prefix(config.base_path.as_str()) else {
        return false;
    };
    if !rest.is_empty() && !rest.starts_with('/') {
        return false;
    }
    let path = rest.split(['?', '#']).next().unwrap_or_default();
    let dot_segment = path.split('/').any(|segment| {
        let segment = segment.to_ascii_lowercase().replace("%2e", ".");
        segment == "." || segment == ".."
    });
    let excluded = RETURN_TO_EXCLUDED_PATHS.iter().any(|excluded| {
        path.strip_prefix(excluded)
            .is_some_and(|tail| tail.is_empty() || tail.starts_with('/'))
    });
    !dot_segment && !excluded
}

pub(crate) fn return_to_cookie(target: &str, config: &AdminConfig) -> String {
    let secure = config.secure_cookies();
    let secure_flag = if secure { "; Secure" } else { "" };
    format!(
        "{}={}; Path={}; HttpOnly; SameSite=Lax; Max-Age={RETURN_TO_MAX_AGE_SECONDS}{secure_flag}",
        cookie_name(RETURN_TO_COOKIE_NAME, secure),
        URL_SAFE_NO_PAD.encode(target),
        admin_cookie_path(config)
    )
}

pub(crate) fn return_to_target(cookie_value: &str, config: &AdminConfig) -> Option<String> {
    let decoded = URL_SAFE_NO_PAD.decode(cookie_value.as_bytes()).ok()?;
    let target = String::from_utf8(decoded).ok()?;
    is_safe_return_to(&target, config).then_some(target)
}

pub(crate) fn append_cookie(response: &mut Response, cookie: &str) {
    if let Ok(value) = HeaderValue::from_str(cookie) {
        response.headers_mut().append(header::SET_COOKIE, value);
    }
}

pub(crate) fn append_cookies(response: &mut Response, cookies: &[String]) {
    for cookie in cookies {
        append_cookie(response, cookie);
    }
}
