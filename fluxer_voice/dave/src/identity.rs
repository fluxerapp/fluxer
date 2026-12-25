// SPDX-License-Identifier: AGPL-3.0-or-later

use std::hash::Hasher;

use siphasher::sip::SipHasher13;
use uuid::{Uuid, Variant, Version};

const USER_ID_HASH_KEY0: u64 = 0x9E37_79B9_7F4A_7C15;
const USER_ID_HASH_KEY1: u64 = 0xC2B2_AE3D_27D4_EB4F;
pub const USER_ID_DECIMAL_BYTES_MAX: usize = 20;
pub const SESSION_ID_BYTES_MAX: usize = 32;
pub const AUTH_SESSION_ID_HASH_BYTES: usize = 32;
pub const STATIC_CLIENT_SESSION_ID_BYTES: usize = 36;
pub const DAVE_PUBLIC_KEY_BYTES: usize = 2017;
pub const DAVE_PRIVATE_KEY_BYTES: usize = 83;
pub const DAVE_SELF_SIGNATURE_BYTES_MAX: usize = 3381;
pub const COMPOSITE_IDENTITY_BYTES_MAX: usize =
    USER_ID_DECIMAL_BYTES_MAX + 1 + SESSION_ID_BYTES_MAX;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum CompositeIdentityError {
    InvalidUserId,
    InvalidSessionId,
    InvalidAuthSessionIdHash,
    InvalidStaticClientSessionId,
    InvalidCompositeIdentity,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct CompositeIdentity<'a> {
    pub user_id: &'a str,
    pub user_id_value: u64,
    pub session_id: &'a str,
}

pub fn validate_user_id(user_id: &str) -> Result<u64, CompositeIdentityError> {
    if user_id.is_empty() || user_id.len() > USER_ID_DECIMAL_BYTES_MAX {
        return Err(CompositeIdentityError::InvalidUserId);
    }
    if user_id.len() > 1 && user_id.starts_with('0') {
        return Err(CompositeIdentityError::InvalidUserId);
    }
    if !user_id.bytes().all(|byte| byte.is_ascii_digit()) {
        return Err(CompositeIdentityError::InvalidUserId);
    }
    let user_id_value = user_id
        .parse::<u64>()
        .map_err(|_| CompositeIdentityError::InvalidUserId)?;
    if user_id_value == 0 {
        return Err(CompositeIdentityError::InvalidUserId);
    }
    Ok(user_id_value)
}

pub fn validate_session_id(session_id: &str) -> Result<(), CompositeIdentityError> {
    if session_id.is_empty() || session_id.len() > SESSION_ID_BYTES_MAX {
        return Err(CompositeIdentityError::InvalidSessionId);
    }
    if !session_id
        .bytes()
        .all(|byte| byte.is_ascii_lowercase() || byte.is_ascii_digit() || byte == b'-')
    {
        return Err(CompositeIdentityError::InvalidSessionId);
    }
    Ok(())
}

pub fn validate_static_client_session_id(
    static_client_session_id: &str,
) -> Result<(), CompositeIdentityError> {
    let parsed = Uuid::parse_str(static_client_session_id)
        .map_err(|_| CompositeIdentityError::InvalidStaticClientSessionId)?;
    if parsed.to_string() != static_client_session_id
        || parsed.get_version() != Some(Version::Custom)
        || parsed.get_variant() != Variant::RFC4122
    {
        return Err(CompositeIdentityError::InvalidStaticClientSessionId);
    }
    Ok(())
}

pub fn parse_composite_identity(
    identity: &str,
) -> Result<CompositeIdentity<'_>, CompositeIdentityError> {
    if identity.len() > COMPOSITE_IDENTITY_BYTES_MAX {
        return Err(CompositeIdentityError::InvalidCompositeIdentity);
    }
    let (user_id, session_id) = identity
        .split_once(':')
        .ok_or(CompositeIdentityError::InvalidCompositeIdentity)?;
    let user_id_value = validate_user_id(user_id)?;
    validate_session_id(session_id)?;
    Ok(CompositeIdentity {
        user_id,
        user_id_value,
        session_id,
    })
}

pub fn encode_composite_identity(
    user_id: &str,
    session_id: &str,
) -> Result<String, CompositeIdentityError> {
    validate_user_id(user_id)?;
    validate_session_id(session_id)?;
    let mut identity = String::with_capacity(user_id.len() + 1 + session_id.len());
    identity.push_str(user_id);
    identity.push(':');
    identity.push_str(session_id);
    Ok(identity)
}

pub fn derive_user_id(identity: &[u8]) -> u64 {
    let mut hasher = SipHasher13::new_with_keys(USER_ID_HASH_KEY0, USER_ID_HASH_KEY1);
    hasher.write(identity);
    hasher.finish() | 1
}
