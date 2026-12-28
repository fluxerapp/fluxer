// SPDX-License-Identifier: AGPL-3.0-or-later

use std::net::{IpAddr, Ipv4Addr, Ipv6Addr, SocketAddr};
use std::time::{Duration, Instant};

use hmac::{Hmac, KeyInit, Mac};
use md5::{Digest, Md5};
use sha1::Sha1;
use subtle::ConstantTimeEq;
use zeroize::Zeroizing;

pub const HEADER_LEN: usize = 20;
pub const MAGIC_COOKIE: u32 = 0x2112_A442;
pub const TRANSACTION_ID_LEN: usize = 12;
pub const MESSAGE_LEN_MAX: usize = 1_280;
pub const ATTRIBUTES_MAX: usize = 32;
pub const INTEGRITY_LEN: usize = 20;
pub const FINGERPRINT_XOR: u32 = 0x5354_554E;
pub const REALM_BYTES_MAX: usize = 763;
pub const NONCE_BYTES_MAX: usize = 763;
pub const TRANSACTIONS_MAX: usize = 2 * fluxer_voice_protocol::direct::VOICE_DIRECT_PAIRS_MAX + 2;

pub const METHOD_BINDING: u16 = 0x001;
pub const METHOD_ALLOCATE: u16 = 0x003;
pub const METHOD_REFRESH: u16 = 0x004;
pub const METHOD_SEND: u16 = 0x006;
pub const METHOD_DATA: u16 = 0x007;
pub const METHOD_CREATE_PERMISSION: u16 = 0x008;
pub const METHOD_CHANNEL_BIND: u16 = 0x009;

pub const ATTR_MAPPED_ADDRESS: u16 = 0x0001;
pub const ATTR_USERNAME: u16 = 0x0006;
pub const ATTR_MESSAGE_INTEGRITY: u16 = 0x0008;
pub const ATTR_ERROR_CODE: u16 = 0x0009;
pub const ATTR_UNKNOWN_ATTRIBUTES: u16 = 0x000A;
pub const ATTR_CHANNEL_NUMBER: u16 = 0x000C;
pub const ATTR_LIFETIME: u16 = 0x000D;
pub const ATTR_XOR_PEER_ADDRESS: u16 = 0x0012;
pub const ATTR_DATA: u16 = 0x0013;
pub const ATTR_REALM: u16 = 0x0014;
pub const ATTR_NONCE: u16 = 0x0015;
pub const ATTR_XOR_RELAYED_ADDRESS: u16 = 0x0016;
pub const ATTR_REQUESTED_ADDRESS_FAMILY: u16 = 0x0017;
pub const ATTR_EVEN_PORT: u16 = 0x0018;
pub const ATTR_REQUESTED_TRANSPORT: u16 = 0x0019;
pub const ATTR_DONT_FRAGMENT: u16 = 0x001A;
pub const ATTR_MESSAGE_INTEGRITY_SHA256: u16 = 0x001C;
pub const ATTR_PASSWORD_ALGORITHM: u16 = 0x001D;
pub const ATTR_USERHASH: u16 = 0x001E;
pub const ATTR_XOR_MAPPED_ADDRESS: u16 = 0x0020;
pub const ATTR_RESERVATION_TOKEN: u16 = 0x0022;
pub const ATTR_PRIORITY: u16 = 0x0024;
pub const ATTR_USE_CANDIDATE: u16 = 0x0025;
pub const ATTR_ADDITIONAL_ADDRESS_FAMILY: u16 = 0x8000;
pub const ATTR_ALTERNATE_SERVER: u16 = 0x8023;
pub const ATTR_FINGERPRINT: u16 = 0x8028;
pub const ATTR_ICE_CONTROLLED: u16 = 0x8029;
pub const ATTR_ICE_CONTROLLING: u16 = 0x802A;
pub const ATTR_NOMINATION: u16 = 0xC001;

const COMPREHENSION_REQUIRED_KNOWN: [u16; 23] = [
    ATTR_MAPPED_ADDRESS,
    ATTR_USERNAME,
    ATTR_MESSAGE_INTEGRITY,
    ATTR_ERROR_CODE,
    ATTR_UNKNOWN_ATTRIBUTES,
    ATTR_CHANNEL_NUMBER,
    ATTR_LIFETIME,
    ATTR_XOR_PEER_ADDRESS,
    ATTR_DATA,
    ATTR_REALM,
    ATTR_NONCE,
    ATTR_XOR_RELAYED_ADDRESS,
    ATTR_REQUESTED_ADDRESS_FAMILY,
    ATTR_EVEN_PORT,
    ATTR_REQUESTED_TRANSPORT,
    ATTR_DONT_FRAGMENT,
    ATTR_MESSAGE_INTEGRITY_SHA256,
    ATTR_PASSWORD_ALGORITHM,
    ATTR_USERHASH,
    ATTR_XOR_MAPPED_ADDRESS,
    ATTR_RESERVATION_TOKEN,
    ATTR_PRIORITY,
    ATTR_USE_CANDIDATE,
];

const FAMILY_IPV4: u8 = 0x01;
const FAMILY_IPV6: u8 = 0x02;

pub const ERROR_TRY_ALTERNATE: u16 = 300;
pub const ERROR_BAD_REQUEST: u16 = 400;
pub const ERROR_UNAUTHORIZED: u16 = 401;
pub const ERROR_ALLOCATION_MISMATCH: u16 = 437;
pub const ERROR_STALE_NONCE: u16 = 438;
pub const ERROR_ADDRESS_FAMILY_NOT_SUPPORTED: u16 = 440;
pub const ERROR_ALLOCATION_QUOTA: u16 = 486;
pub const ERROR_ROLE_CONFLICT: u16 = 487;
pub const ERROR_INSUFFICIENT_CAPACITY: u16 = 508;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Class {
    Request,
    Indication,
    Success,
    Error,
}

impl Class {
    const fn bits(self) -> u16 {
        match self {
            Self::Request => 0x0000,
            Self::Indication => 0x0010,
            Self::Success => 0x0100,
            Self::Error => 0x0110,
        }
    }

    const fn from_type(message_type: u16) -> Self {
        match message_type & 0x0110 {
            0x0000 => Self::Request,
            0x0010 => Self::Indication,
            0x0100 => Self::Success,
            _ => Self::Error,
        }
    }
}

const fn message_type(class: Class, method: u16) -> u16 {
    let method = method & 0x0FFF;
    (method & 0x000F) | ((method & 0x0070) << 1) | ((method & 0x0F80) << 2) | class.bits()
}

const fn method_of(message_type: u16) -> u16 {
    (message_type & 0x000F) | ((message_type & 0x00E0) >> 1) | ((message_type & 0x3E00) >> 2)
}

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum StunError {
    #[error("not a stun message")]
    NotStun,
    #[error("stun message truncated")]
    Truncated,
    #[error("stun attribute malformed")]
    Malformed,
    #[error("stun message has too many attributes")]
    TooManyAttributes,
    #[error("stun message has an unknown comprehension-required attribute")]
    UnknownRequired(Vec<u16>),
    #[error("stun fingerprint mismatch")]
    Fingerprint,
}

pub type TransactionId = [u8; TRANSACTION_ID_LEN];

#[derive(Clone, Copy)]
pub struct Attribute<'a> {
    pub kind: u16,
    pub value: &'a [u8],
    offset: usize,
}

pub struct Message<'a> {
    bytes: &'a [u8],
    pub class: Class,
    pub method: u16,
    pub transaction_id: TransactionId,
    attributes: Vec<Attribute<'a>>,
    integrity: Option<usize>,
    fingerprint: bool,
}

impl std::fmt::Debug for Message<'_> {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("Message")
            .field("class", &self.class)
            .field("method", &self.method)
            .field("attributes", &self.attributes.len())
            .finish_non_exhaustive()
    }
}

#[must_use]
pub fn looks_like_stun(bytes: &[u8]) -> bool {
    bytes.len() >= HEADER_LEN
        && bytes[0] & 0xC0 == 0
        && u32::from_be_bytes([bytes[4], bytes[5], bytes[6], bytes[7]]) == MAGIC_COOKIE
        && usize::from(u16::from_be_bytes([bytes[2], bytes[3]])) % 4 == 0
}

fn padded(len: usize) -> usize {
    (len + 3) & !3
}

impl<'a> Message<'a> {
    pub fn parse(bytes: &'a [u8]) -> Result<Self, StunError> {
        if !looks_like_stun(bytes) {
            return Err(StunError::NotStun);
        }
        let length = usize::from(u16::from_be_bytes([bytes[2], bytes[3]]));
        if bytes.len() != HEADER_LEN + length {
            return Err(StunError::Truncated);
        }
        let message_type = u16::from_be_bytes([bytes[0], bytes[1]]);
        let mut transaction_id = [0; TRANSACTION_ID_LEN];
        transaction_id.copy_from_slice(&bytes[8..HEADER_LEN]);
        let mut attributes = Vec::new();
        let mut unknown = Vec::new();
        let mut integrity = None;
        let mut fingerprint = false;
        let mut offset = HEADER_LEN;
        while offset < bytes.len() {
            if fingerprint {
                return Err(StunError::Malformed);
            }
            if offset + 4 > bytes.len() {
                return Err(StunError::Truncated);
            }
            let kind = u16::from_be_bytes([bytes[offset], bytes[offset + 1]]);
            let len = usize::from(u16::from_be_bytes([bytes[offset + 2], bytes[offset + 3]]));
            let start = offset + 4;
            let end = start + len;
            if end > bytes.len() || start + padded(len) > bytes.len() {
                return Err(StunError::Truncated);
            }
            if attributes.len() >= ATTRIBUTES_MAX {
                return Err(StunError::TooManyAttributes);
            }
            match kind {
                ATTR_MESSAGE_INTEGRITY => {
                    if len != INTEGRITY_LEN || integrity.is_some() {
                        return Err(StunError::Malformed);
                    }
                    integrity = Some(offset);
                }
                ATTR_FINGERPRINT => {
                    if len != 4 {
                        return Err(StunError::Malformed);
                    }
                    fingerprint = true;
                }
                _ if integrity.is_some() => {}
                _ if kind < 0x8000
                    && !COMPREHENSION_REQUIRED_KNOWN.contains(&kind)
                    && unknown.len() < ATTRIBUTES_MAX =>
                {
                    unknown.push(kind);
                }
                _ => {}
            }
            attributes.push(Attribute {
                kind,
                value: &bytes[start..end],
                offset,
            });
            offset = start + padded(len);
        }
        if !unknown.is_empty() {
            return Err(StunError::UnknownRequired(unknown));
        }
        let message = Self {
            bytes,
            class: Class::from_type(message_type),
            method: method_of(message_type),
            transaction_id,
            attributes,
            integrity,
            fingerprint,
        };
        if fingerprint && !message.fingerprint_valid() {
            return Err(StunError::Fingerprint);
        }
        Ok(message)
    }

    #[must_use]
    pub fn has_fingerprint(&self) -> bool {
        self.fingerprint
    }

    #[must_use]
    pub fn get(&self, kind: u16) -> Option<&'a [u8]> {
        let limit = self.integrity.unwrap_or(usize::MAX);
        self.attributes
            .iter()
            .find(|attribute| attribute.kind == kind && attribute.offset <= limit)
            .map(|attribute| attribute.value)
    }

    #[must_use]
    pub fn has(&self, kind: u16) -> bool {
        self.get(kind).is_some()
    }

    #[must_use]
    pub fn xor_address(&self, kind: u16) -> Option<SocketAddr> {
        decode_xor_address(self.get(kind)?, &self.transaction_id)
    }

    #[must_use]
    pub fn xor_addresses(&self, kind: u16) -> Vec<SocketAddr> {
        let limit = self.integrity.unwrap_or(usize::MAX);
        self.attributes
            .iter()
            .filter(|attribute| attribute.kind == kind && attribute.offset <= limit)
            .filter_map(|attribute| decode_xor_address(attribute.value, &self.transaction_id))
            .take(2)
            .collect()
    }

    #[must_use]
    pub fn plain_address(&self, kind: u16) -> Option<SocketAddr> {
        decode_plain_address(self.get(kind)?)
    }

    #[must_use]
    pub fn u32_attr(&self, kind: u16) -> Option<u32> {
        let value = self.get(kind)?;
        let bytes: [u8; 4] = value.try_into().ok()?;
        Some(u32::from_be_bytes(bytes))
    }

    #[must_use]
    pub fn u64_attr(&self, kind: u16) -> Option<u64> {
        let value = self.get(kind)?;
        let bytes: [u8; 8] = value.try_into().ok()?;
        Some(u64::from_be_bytes(bytes))
    }

    #[must_use]
    pub fn error_code(&self) -> Option<u16> {
        let value = self.get(ATTR_ERROR_CODE)?;
        if value.len() < 4 {
            return None;
        }
        let class = u16::from(value[2] & 0x07);
        let number = u16::from(value[3]);
        if !(3..=6).contains(&class) || number > 99 {
            return None;
        }
        Some(class * 100 + number)
    }

    #[must_use]
    pub fn channel_number(&self) -> Option<u16> {
        let value = self.get(ATTR_CHANNEL_NUMBER)?;
        if value.len() != 4 {
            return None;
        }
        Some(u16::from_be_bytes([value[0], value[1]]))
    }

    #[must_use]
    pub fn verify_integrity(&self, key: &[u8]) -> bool {
        let Some(offset) = self.integrity else {
            return false;
        };
        let received = &self.bytes[offset + 4..offset + 4 + INTEGRITY_LEN];
        let length = u16::try_from(offset + 4 + INTEGRITY_LEN - HEADER_LEN)
            .expect("message length fits the header field");
        let mut mac =
            <Hmac<Sha1> as KeyInit>::new_from_slice(key).expect("HMAC accepts any key length");
        mac.update(&self.bytes[..2]);
        mac.update(&length.to_be_bytes());
        mac.update(&self.bytes[4..offset]);
        let expected = mac.finalize().into_bytes();
        bool::from(expected.as_slice().ct_eq(received))
    }

    fn fingerprint_valid(&self) -> bool {
        let Some(attribute) = self
            .attributes
            .iter()
            .find(|attribute| attribute.kind == ATTR_FINGERPRINT)
        else {
            return false;
        };
        let received = u32::from_be_bytes(
            attribute
                .value
                .try_into()
                .expect("fingerprint length checked at parse"),
        );
        let length = u16::try_from(attribute.offset + 8 - HEADER_LEN)
            .expect("message length fits the header field");
        let mut hasher = crc32fast::Hasher::new();
        hasher.update(&self.bytes[..2]);
        hasher.update(&length.to_be_bytes());
        hasher.update(&self.bytes[4..attribute.offset]);
        (hasher.finalize() ^ FINGERPRINT_XOR) == received
    }
}

fn decode_plain_address(value: &[u8]) -> Option<SocketAddr> {
    if value.len() < 4 || value[0] != 0 {
        return None;
    }
    let port = u16::from_be_bytes([value[2], value[3]]);
    match (value[1], value.len()) {
        (FAMILY_IPV4, 8) => {
            let ip = Ipv4Addr::new(value[4], value[5], value[6], value[7]);
            Some(SocketAddr::new(IpAddr::V4(ip), port))
        }
        (FAMILY_IPV6, 20) => {
            let mut octets = [0; 16];
            octets.copy_from_slice(&value[4..20]);
            Some(SocketAddr::new(IpAddr::V6(Ipv6Addr::from(octets)), port))
        }
        _ => None,
    }
}

fn decode_xor_address(value: &[u8], transaction_id: &TransactionId) -> Option<SocketAddr> {
    let plain = decode_plain_address(value)?;
    let cookie = MAGIC_COOKIE.to_be_bytes();
    let port = plain.port() ^ u16::from_be_bytes([cookie[0], cookie[1]]);
    let ip = match plain.ip() {
        IpAddr::V4(v4) => {
            let mut octets = v4.octets();
            for (octet, key) in octets.iter_mut().zip(cookie) {
                *octet ^= key;
            }
            IpAddr::V4(Ipv4Addr::from(octets))
        }
        IpAddr::V6(v6) => {
            let mut octets = v6.octets();
            let key = cookie.iter().chain(transaction_id.iter());
            for (octet, key) in octets.iter_mut().zip(key) {
                *octet ^= key;
            }
            IpAddr::V6(Ipv6Addr::from(octets))
        }
    };
    Some(SocketAddr::new(ip, port))
}

pub struct MessageBuilder {
    bytes: Vec<u8>,
    transaction_id: TransactionId,
}

impl MessageBuilder {
    #[must_use]
    pub fn new(class: Class, method: u16, transaction_id: TransactionId) -> Self {
        let mut bytes = Vec::with_capacity(256);
        bytes.extend_from_slice(&message_type(class, method).to_be_bytes());
        bytes.extend_from_slice(&[0, 0]);
        bytes.extend_from_slice(&MAGIC_COOKIE.to_be_bytes());
        bytes.extend_from_slice(&transaction_id);
        Self {
            bytes,
            transaction_id,
        }
    }

    fn set_length(&mut self, extra: usize) {
        let length = u16::try_from(self.bytes.len() - HEADER_LEN + extra)
            .expect("stun message stays under 64 KiB");
        self.bytes[2..4].copy_from_slice(&length.to_be_bytes());
    }

    pub fn attr(&mut self, kind: u16, value: &[u8]) -> &mut Self {
        let len = u16::try_from(value.len()).expect("stun attribute stays under 64 KiB");
        self.bytes.extend_from_slice(&kind.to_be_bytes());
        self.bytes.extend_from_slice(&len.to_be_bytes());
        self.bytes.extend_from_slice(value);
        let pad = padded(value.len()) - value.len();
        self.bytes.extend(std::iter::repeat_n(0, pad));
        self.set_length(0);
        self
    }

    pub fn u32_attr(&mut self, kind: u16, value: u32) -> &mut Self {
        self.attr(kind, &value.to_be_bytes())
    }

    pub fn u64_attr(&mut self, kind: u16, value: u64) -> &mut Self {
        self.attr(kind, &value.to_be_bytes())
    }

    pub fn flag(&mut self, kind: u16) -> &mut Self {
        self.attr(kind, &[])
    }

    pub fn xor_address(&mut self, kind: u16, address: SocketAddr) -> &mut Self {
        let cookie = MAGIC_COOKIE.to_be_bytes();
        let port = address.port() ^ u16::from_be_bytes([cookie[0], cookie[1]]);
        let mut value = Vec::with_capacity(20);
        value.push(0);
        match address.ip() {
            IpAddr::V4(v4) => {
                value.push(FAMILY_IPV4);
                value.extend_from_slice(&port.to_be_bytes());
                value.extend(
                    v4.octets()
                        .iter()
                        .zip(cookie)
                        .map(|(octet, key)| octet ^ key),
                );
            }
            IpAddr::V6(v6) => {
                value.push(FAMILY_IPV6);
                value.extend_from_slice(&port.to_be_bytes());
                let key = cookie.iter().chain(self.transaction_id.iter());
                value.extend(v6.octets().iter().zip(key).map(|(octet, key)| octet ^ key));
            }
        }
        self.attr(kind, &value)
    }

    pub fn error_code(&mut self, code: u16) -> &mut Self {
        let class = u8::try_from(code / 100).expect("error class fits a byte");
        let number = u8::try_from(code % 100).expect("error number fits a byte");
        self.attr(ATTR_ERROR_CODE, &[0, 0, class, number])
    }

    pub fn requested_transport_udp(&mut self) -> &mut Self {
        self.attr(ATTR_REQUESTED_TRANSPORT, &[17, 0, 0, 0])
    }

    pub fn additional_family_ipv6(&mut self) -> &mut Self {
        self.attr(ATTR_ADDITIONAL_ADDRESS_FAMILY, &[FAMILY_IPV6, 0, 0, 0])
    }

    pub fn channel_number(&mut self, channel: u16) -> &mut Self {
        let bytes = channel.to_be_bytes();
        self.attr(ATTR_CHANNEL_NUMBER, &[bytes[0], bytes[1], 0, 0])
    }

    pub fn integrity(&mut self, key: &[u8]) -> &mut Self {
        self.set_length(4 + INTEGRITY_LEN);
        let mut mac =
            <Hmac<Sha1> as KeyInit>::new_from_slice(key).expect("HMAC accepts any key length");
        mac.update(&self.bytes);
        let digest = mac.finalize().into_bytes();
        self.attr(ATTR_MESSAGE_INTEGRITY, digest.as_slice())
    }

    pub fn fingerprint(&mut self) -> &mut Self {
        self.set_length(8);
        let crc = crc32fast::hash(&self.bytes) ^ FINGERPRINT_XOR;
        self.attr(ATTR_FINGERPRINT, &crc.to_be_bytes())
    }

    #[must_use]
    pub fn finish(self) -> Vec<u8> {
        debug_assert!(self.bytes.len() <= MESSAGE_LEN_MAX);
        self.bytes
    }
}

#[must_use]
pub fn long_term_key(username: &str, realm: &str, password: &str) -> Zeroizing<[u8; 16]> {
    let mut hasher = Md5::new();
    hasher.update(username.as_bytes());
    hasher.update(b":");
    hasher.update(realm.as_bytes());
    hasher.update(b":");
    hasher.update(password.as_bytes());
    let digest = hasher.finalize();
    let mut key = Zeroizing::new([0; 16]);
    key.copy_from_slice(digest.as_slice());
    key
}

pub fn random_bytes(out: &mut [u8]) {
    fluxer_voice_protocol::quic::endpoint::crypto_provider()
        .secure_random
        .fill(out)
        .expect("the platform random source never fails");
}

#[must_use]
pub fn new_transaction_id() -> TransactionId {
    let mut id = [0; TRANSACTION_ID_LEN];
    random_bytes(&mut id);
    id
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Retransmit {
    pub rto: Duration,
    pub transmissions: u32,
    pub backoff: bool,
}

impl Retransmit {
    pub const GATHER: Self = Self {
        rto: Duration::from_millis(500),
        transmissions: 4,
        backoff: true,
    };
    pub const TURN: Self = Self {
        rto: Duration::from_millis(500),
        transmissions: 5,
        backoff: true,
    };

    fn wait(self, sent: u32) -> Duration {
        if !self.backoff {
            return self.rto;
        }
        self.rto.saturating_mul(1 << sent.saturating_sub(1).min(6))
    }
}

pub struct Transaction<T> {
    pub id: TransactionId,
    pub destination: SocketAddr,
    pub tag: T,
    bytes: Vec<u8>,
    schedule: Retransmit,
    sent: u32,
    deadline: Instant,
}

pub enum TransactionTimer<T> {
    Retransmit {
        destination: SocketAddr,
        bytes: Vec<u8>,
        tag: T,
    },
    Expired {
        tag: T,
    },
}

pub struct Transactions<T> {
    entries: Vec<Transaction<T>>,
    capacity: usize,
}

impl<T: Clone> Transactions<T> {
    #[must_use]
    pub fn new(capacity: usize) -> Self {
        assert!(capacity > 0 && capacity <= TRANSACTIONS_MAX);
        Self {
            entries: Vec::with_capacity(capacity),
            capacity,
        }
    }

    #[must_use]
    pub fn len(&self) -> usize {
        self.entries.len()
    }

    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    #[must_use]
    pub fn is_full(&self) -> bool {
        self.entries.len() >= self.capacity
    }

    pub fn start(
        &mut self,
        now: Instant,
        id: TransactionId,
        destination: SocketAddr,
        bytes: Vec<u8>,
        schedule: Retransmit,
        tag: T,
    ) -> bool {
        if self.is_full() {
            return false;
        }
        self.entries.push(Transaction {
            id,
            destination,
            tag,
            bytes,
            schedule,
            sent: 1,
            deadline: now + schedule.wait(1),
        });
        true
    }

    pub fn take(&mut self, id: &TransactionId) -> Option<Transaction<T>> {
        let index = self.entries.iter().position(|entry| entry.id == *id)?;
        Some(self.entries.swap_remove(index))
    }

    #[must_use]
    pub fn get(&self, id: &TransactionId) -> Option<&Transaction<T>> {
        self.entries.iter().find(|entry| entry.id == *id)
    }

    #[must_use]
    pub fn contains(&self, id: &TransactionId) -> bool {
        self.entries.iter().any(|entry| entry.id == *id)
    }

    pub fn retain(&mut self, mut keep: impl FnMut(&T) -> bool) {
        self.entries.retain(|entry| keep(&entry.tag));
    }

    pub fn clear(&mut self) {
        self.entries.clear();
    }

    #[must_use]
    pub fn next_deadline(&self) -> Option<Instant> {
        self.entries.iter().map(|entry| entry.deadline).min()
    }

    pub fn iter(&self) -> impl Iterator<Item = &Transaction<T>> {
        self.entries.iter()
    }

    pub fn poll(&mut self, now: Instant) -> Option<TransactionTimer<T>> {
        let index = self
            .entries
            .iter()
            .position(|entry| entry.deadline <= now)?;
        let entry = &mut self.entries[index];
        if entry.sent >= entry.schedule.transmissions {
            let expired = self.entries.swap_remove(index);
            return Some(TransactionTimer::Expired { tag: expired.tag });
        }
        entry.sent += 1;
        entry.deadline = now + entry.schedule.wait(entry.sent);
        Some(TransactionTimer::Retransmit {
            destination: entry.destination,
            bytes: entry.bytes.clone(),
            tag: entry.tag.clone(),
        })
    }
}
