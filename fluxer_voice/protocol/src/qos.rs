// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeSet;

use base64::Engine;
use base64::engine::general_purpose::URL_SAFE_NO_PAD;
use serde::de::Error as _;
use serde::{Deserialize, Deserializer, Serialize, Serializer};
use serde_json::{Map, Value};
use sha2::{Digest, Sha256};

use crate::signalling::{
    VOICE_QOS_RECEIVE_BUDGET_VERSION, VOICE_RTP_RID_BYTES_MAX, VOICE_VIDEO_LAYERS_PER_SOURCE_MAX,
    VoiceMediaSource, VoiceQosNegotiation,
};

pub const VOICE_QOS_CLAIM_FIELD: &str = "qos";
pub const VOICE_QOS_CLAIM_VERSION: u16 = 1;
pub const VOICE_QOS_CLAIM_BYTES_MAX: usize = 512;
pub const VOICE_QOS_DIGEST_BYTES: usize = 16;
pub const VOICE_QOS_DIGEST_DOMAIN: &[u8] = b"fluxer-voice-qos-v1\0";
pub const VOICE_QOS_DIGEST_EXCLUDED_FIELDS: [&str; 3] = ["dg", "rm", "ver"];
pub const VOICE_QOS_STEPS_MAX: usize = 4;
pub const VOICE_QOS_DENY_SCREEN: u8 = 1 << 0;
pub const VOICE_QOS_DENY_CAMERA: u8 = 1 << 1;
pub const VOICE_QOS_DENY_MIC: u8 = 1 << 2;
pub const VOICE_QOS_DENY_SCREEN_AUDIO: u8 = 1 << 3;
pub const VOICE_QOS_DENY_ALL: u8 = VOICE_QOS_DENY_SCREEN
    | VOICE_QOS_DENY_CAMERA
    | VOICE_QOS_DENY_MIC
    | VOICE_QOS_DENY_SCREEN_AUDIO;
pub const VOICE_QOS_DIMENSION_MAX: u32 = 16_384;
pub const VOICE_QOS_PIXELS_MAX: u64 =
    VOICE_QOS_DIMENSION_MAX as u64 * VOICE_QOS_DIMENSION_MAX as u64;
pub const VOICE_QOS_FRAMERATE_MAX: u32 = 240;
pub const VOICE_QOS_VIDEO_BITRATE_MAX: u64 = 100_000_000;
pub const VOICE_QOS_AUDIO_BITRATE_MAX: u32 = 512_000;
pub const VOICE_QOS_BUDGET_BPS_MAX: u64 = 100_000_000_000;
pub const VOICE_QOS_RESOLUTION_TOLERANCE_PERCENT: u64 = 5;
pub const VOICE_MEDIA_LIMITS_SOURCES_MAX: usize = VoiceMediaSource::ALL.len();
pub const VOICE_MEDIA_LIMITS_GRACE_MS_MAX: u32 = 60_000;
pub const VOICE_MEDIA_LIMITS_ATTEST_SSRCS_MAX: usize = 64;
pub const VOICE_MEDIA_LIMITS_ATTEST_INTERVAL_MS_MIN: u32 = 1_000;
pub const VOICE_MEDIA_LIMITS_ATTEST_INTERVAL_MS_MAX: u32 = 60_000;
pub const VOICE_MEDIA_LIMITS_ATTEST_INTERVAL_MS_DEFAULT: u32 = 5_000;
pub const VOICE_MEDIA_LIMITS_ACK_LAYERS_MAX: usize =
    VOICE_MEDIA_LIMITS_SOURCES_MAX * VOICE_VIDEO_LAYERS_PER_SOURCE_MAX;
pub const VOICE_MEDIA_LIMITS_ACKS_PER_SECOND_MAX: u32 = 2;
pub const VOICE_MEDIA_RECEIVE_REPORTS_MAX: usize = 64;
pub const VOICE_MEDIA_RECEIVE_BUDGET_LIVE_VIDEOS_MAX: u32 = 4_096;
pub const VOICE_MEDIA_RECEIVE_BUDGET_PIXELS_PER_SECOND_MAX: u64 =
    VOICE_QOS_PIXELS_MAX * VOICE_QOS_FRAMERATE_MAX as u64;
pub const VOICE_MEDIA_RECEIVE_BUDGET_PIXELS_PER_VIDEO_MIN: u64 = 320 * 180 * 30;
pub const VOICE_MEDIA_SINK_STATE_ENTRIES_MAX: usize = 256;

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum QosWireError {
    #[error("malformed QoS payload: {0}")]
    Malformed(String),
    #[error("QoS field {0} is out of range")]
    OutOfRange(&'static str),
    #[error("QoS field {0} repeats a value that must be unique")]
    Duplicate(&'static str),
    #[error("unsupported QoS claim version {0}")]
    Version(u64),
    #[error("QoS claim digest does not match its content")]
    DigestMismatch,
    #[error("QoS value cannot be encoded canonically: {0}")]
    NotCanonical(&'static str),
    #[error("QoS claim is {0} bytes, above the bound")]
    TooLarge(usize),
}

impl QosWireError {
    fn malformed(error: impl std::fmt::Display) -> Self {
        Self::Malformed(error.to_string())
    }
}

macro_rules! wire_enum {
    ($(#[$meta:meta])* $name:ident { $($variant:ident => $wire:literal),+ $(,)? }) => {
        $(#[$meta])*
        #[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
        pub enum $name {
            $($variant),+
        }

        impl $name {
            pub const ALL: &'static [Self] = &[$(Self::$variant),+];

            pub const fn wire_value(self) -> &'static str {
                match self {
                    $(Self::$variant => $wire),+
                }
            }

            pub fn from_wire_value(value: &str) -> Option<Self> {
                Self::ALL.iter().copied().find(|item| item.wire_value() == value)
            }
        }

        impl ::serde::Serialize for $name {
            fn serialize<S: ::serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
                serializer.serialize_str(self.wire_value())
            }
        }

        impl<'de> ::serde::Deserialize<'de> for $name {
            fn deserialize<D: ::serde::Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
                let value = <String as ::serde::Deserialize>::deserialize(deserializer)?;
                Self::from_wire_value(&value).ok_or_else(|| {
                    <D::Error as ::serde::de::Error>::custom(format!("unknown {} {value:?}", stringify!($name)))
                })
            }
        }
    };
}

pub(crate) use wire_enum;

wire_enum!(QosMode {
    Off => "off",
    Observe => "observe",
    Hint => "hint",
    Enforce => "enforce",
});

impl QosMode {
    pub const fn claim_code(self) -> &'static str {
        match self {
            Self::Off => "n",
            Self::Observe => "o",
            Self::Hint => "h",
            Self::Enforce => "e",
        }
    }

    pub fn from_claim_code(code: &str) -> Option<Self> {
        Self::ALL
            .iter()
            .copied()
            .find(|mode| mode.claim_code() == code)
    }
}

wire_enum!(QosTier {
    Standard => "standard",
    Premium => "premium",
    GuildPerk => "guild_perk",
    Staff => "staff",
});

impl QosTier {
    pub const fn claim_code(self) -> &'static str {
        match self {
            Self::Standard => "s",
            Self::Premium => "p",
            Self::GuildPerk => "g",
            Self::Staff => "t",
        }
    }
}

wire_enum!(QosResolutionTrust {
    DeclaredOk => "declared_ok",
    Attested => "attested",
    VerifiedRequired => "verified_required",
});

impl QosResolutionTrust {
    pub const fn claim_code(self) -> &'static str {
        match self {
            Self::DeclaredOk => "d",
            Self::Attested => "a",
            Self::VerifiedRequired => "v",
        }
    }
}

wire_enum!(QosReason {
    Entitlement => "entitlement",
    Channel => "channel",
    Community => "community",
    Staff => "staff",
    NodeBusy => "node_busy",
    Network => "network",
    OverLimit => "over_limit",
    Restored => "restored",
});

wire_enum!(QosDegradation {
    MaintainResolution => "maintain_resolution",
    MaintainFramerate => "maintain_framerate",
    Balanced => "balanced",
});

impl QosDegradation {
    pub const fn for_source(source: VoiceMediaSource) -> Self {
        match source {
            VoiceMediaSource::Camera => Self::MaintainFramerate,
            VoiceMediaSource::Screen => Self::MaintainResolution,
        }
    }
}

macro_rules! claim_code_serde {
    ($name:ident, $target:ident) => {
        #[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
        pub struct $name(pub $target);

        impl Serialize for $name {
            fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
                serializer.serialize_str(self.0.claim_code())
            }
        }

        impl<'de> Deserialize<'de> for $name {
            fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
                let code = String::deserialize(deserializer)?;
                $target::ALL
                    .iter()
                    .copied()
                    .find(|item| item.claim_code() == code)
                    .map(Self)
                    .ok_or_else(|| {
                        D::Error::custom(format!("unknown {} code {code:?}", stringify!($target)))
                    })
            }
        }
    };
}

claim_code_serde!(QosModeCode, QosMode);
claim_code_serde!(QosTierCode, QosTier);
claim_code_serde!(QosTrustCode, QosResolutionTrust);

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd, Serialize, Deserialize)]
#[serde(try_from = "u8", into = "u8")]
pub struct QosClass(u8);

impl QosClass {
    pub const BACKGROUND: Self = Self(0);
    pub const STANDARD: Self = Self(1);
    pub const ELEVATED: Self = Self(2);
    pub const HIGH: Self = Self(3);
    pub const CRITICAL: Self = Self(4);
    pub const ALL: [Self; 5] = [
        Self::BACKGROUND,
        Self::STANDARD,
        Self::ELEVATED,
        Self::HIGH,
        Self::CRITICAL,
    ];

    pub const fn new(value: u8) -> Option<Self> {
        if value <= Self::CRITICAL.0 {
            Some(Self(value))
        } else {
            None
        }
    }

    pub const fn value(self) -> u8 {
        self.0
    }

    pub const fn protected(self) -> bool {
        self.0 >= Self::ELEVATED.0
    }
}

impl TryFrom<u8> for QosClass {
    type Error = String;

    fn try_from(value: u8) -> Result<Self, Self::Error> {
        Self::new(value).ok_or_else(|| format!("QoS class {value} is above 4"))
    }
}

impl From<QosClass> for u8 {
    fn from(class: QosClass) -> Self {
        class.0
    }
}

#[derive(
    Clone, Copy, Debug, Default, Eq, Hash, Ord, PartialEq, PartialOrd, Serialize, Deserialize,
)]
pub struct QosVersion(pub u64, pub u64);

impl QosVersion {
    pub const fn epoch(self) -> u64 {
        self.0
    }

    pub const fn hlc(self) -> u64 {
        self.1
    }
}

#[derive(Clone, Copy, Debug, Default, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub struct QosDigest(pub [u8; VOICE_QOS_DIGEST_BYTES]);

impl QosDigest {
    pub fn encode(&self) -> String {
        URL_SAFE_NO_PAD.encode(self.0)
    }

    pub fn decode(text: &str) -> Option<Self> {
        let bytes = URL_SAFE_NO_PAD.decode(text).ok()?;
        let bytes: [u8; VOICE_QOS_DIGEST_BYTES] = bytes.try_into().ok()?;
        (Self(bytes).encode() == text).then_some(Self(bytes))
    }
}

impl Serialize for QosDigest {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(&self.encode())
    }
}

impl<'de> Deserialize<'de> for QosDigest {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let text = String::deserialize(deserializer)?;
        Self::decode(&text)
            .ok_or_else(|| D::Error::custom("QoS digest is not 16 bytes of unpadded base64url"))
    }
}

#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct QosSourceLimits {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub b: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub f: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub p: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub e: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub l: Option<u8>,
}

impl QosSourceLimits {
    pub const fn is_empty(&self) -> bool {
        self.b.is_none()
            && self.f.is_none()
            && self.p.is_none()
            && self.e.is_none()
            && self.l.is_none()
    }

    pub fn from_max_height(height: u32) -> (u64, u32) {
        let height = u64::from(height);
        let pixels = height * height * 16 / 9;
        let long_edge = u32::try_from(height * 16 / 9).unwrap_or(u32::MAX);
        (pixels, long_edge)
    }

    fn apply(&mut self, diff: &Self) {
        self.b = diff.b.or(self.b);
        self.f = diff.f.or(self.f);
        self.p = diff.p.or(self.p);
        self.e = diff.e.or(self.e);
        self.l = diff.l.or(self.l);
    }

    fn validate(&self, field: &'static str) -> Result<(), QosWireError> {
        let in_range = self
            .b
            .is_none_or(|b| (1..=VOICE_QOS_VIDEO_BITRATE_MAX).contains(&b))
            && self
                .f
                .is_none_or(|f| (1..=VOICE_QOS_FRAMERATE_MAX).contains(&f))
            && self
                .p
                .is_none_or(|p| (1..=VOICE_QOS_PIXELS_MAX).contains(&p))
            && self
                .e
                .is_none_or(|e| (1..=VOICE_QOS_DIMENSION_MAX).contains(&e))
            && self
                .l
                .is_none_or(|l| (1..=VOICE_VIDEO_LAYERS_PER_SOURCE_MAX).contains(&usize::from(l)));
        in_range
            .then_some(())
            .ok_or(QosWireError::OutOfRange(field))
    }
}

#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct QosAudioLimits {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub m: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub s: Option<u32>,
}

impl QosAudioLimits {
    pub const fn is_empty(&self) -> bool {
        self.m.is_none() && self.s.is_none()
    }

    fn apply(&mut self, diff: &Self) {
        self.m = diff.m.or(self.m);
        self.s = diff.s.or(self.s);
    }

    fn validate(&self) -> Result<(), QosWireError> {
        let valid = |bps: Option<u32>| {
            bps.is_none_or(|bps| (1..=VOICE_QOS_AUDIO_BITRATE_MAX).contains(&bps))
        };
        (valid(self.m) && valid(self.s))
            .then_some(())
            .ok_or(QosWireError::OutOfRange("a"))
    }
}

#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct QosStepDiff {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub c: Option<QosClass>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub m: Option<QosModeCode>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub t: Option<QosTierCode>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub s: Option<QosSourceLimits>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub k: Option<QosSourceLimits>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub a: Option<QosAudioLimits>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub x: Option<u8>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub r: Option<QosTrustCode>,
}

impl QosStepDiff {
    pub fn is_empty(&self) -> bool {
        self.c.is_none()
            && self.m.is_none()
            && self.t.is_none()
            && self.s.is_none_or(|s| s.is_empty())
            && self.k.is_none_or(|k| k.is_empty())
            && self.a.is_none_or(|a| a.is_empty())
            && self.x.is_none()
            && self.r.is_none()
    }

    pub fn between(before: &QosClaim, after: &QosClaim) -> Self {
        let source = |old: &QosSourceLimits, new: &QosSourceLimits| {
            let diff = QosSourceLimits {
                b: (old.b != new.b).then_some(new.b).flatten(),
                f: (old.f != new.f).then_some(new.f).flatten(),
                p: (old.p != new.p).then_some(new.p).flatten(),
                e: (old.e != new.e).then_some(new.e).flatten(),
                l: (old.l != new.l).then_some(new.l).flatten(),
            };
            (!diff.is_empty()).then_some(diff)
        };
        let audio = QosAudioLimits {
            m: (before.a.m != after.a.m).then_some(after.a.m).flatten(),
            s: (before.a.s != after.a.s).then_some(after.a.s).flatten(),
        };
        Self {
            c: (before.c != after.c).then_some(after.c),
            m: (before.m != after.m).then_some(after.m),
            t: (before.t != after.t).then_some(after.t),
            s: source(&before.s, &after.s),
            k: source(&before.k, &after.k),
            a: (!audio.is_empty()).then_some(audio),
            x: (before.x != after.x).then_some(after.x),
            r: (before.r != after.r).then_some(after.r),
        }
    }

    fn validate(&self) -> Result<(), QosWireError> {
        if self.is_empty() {
            return Err(QosWireError::OutOfRange("st.d"));
        }
        if let Some(s) = &self.s {
            s.validate("st.d.s")?;
        }
        if let Some(k) = &self.k {
            k.validate("st.d.k")?;
        }
        if let Some(a) = &self.a {
            a.validate()?;
        }
        if self.x.is_some_and(|x| x & !VOICE_QOS_DENY_ALL != 0) {
            return Err(QosWireError::OutOfRange("st.d.x"));
        }
        Ok(())
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct QosStep {
    pub at: u64,
    pub d: QosStepDiff,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct QosRoomSeed {
    pub rv: QosVersion,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub vc: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub eb: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub ib: Option<u64>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub m: Option<QosModeCode>,
}

impl QosRoomSeed {
    fn validate(&self) -> Result<(), QosWireError> {
        let budget =
            |bps: Option<u64>| bps.is_none_or(|bps| (1..=VOICE_QOS_BUDGET_BPS_MAX).contains(&bps));
        (budget(self.vc) && budget(self.eb) && budget(self.ib))
            .then_some(())
            .ok_or(QosWireError::OutOfRange("rm"))
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct QosClaim {
    pub v: u16,
    pub ver: QosVersion,
    pub dg: QosDigest,
    pub c: QosClass,
    pub m: QosModeCode,
    pub t: QosTierCode,
    #[serde(default)]
    pub s: QosSourceLimits,
    #[serde(default)]
    pub k: QosSourceLimits,
    #[serde(default)]
    pub a: QosAudioLimits,
    #[serde(default)]
    pub x: u8,
    pub r: QosTrustCode,
    #[serde(default)]
    pub u: u64,
    #[serde(default)]
    pub st: Vec<QosStep>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub rm: Option<QosRoomSeed>,
}

impl QosClaim {
    pub fn from_value(value: &Value) -> Result<Self, QosWireError> {
        let version = value
            .get("v")
            .and_then(Value::as_u64)
            .ok_or_else(|| QosWireError::Malformed("QoS claim has no version".to_owned()))?;
        if version != u64::from(VOICE_QOS_CLAIM_VERSION) {
            return Err(QosWireError::Version(version));
        }
        let size = qos_canonical_json(value)?.len();
        if size > VOICE_QOS_CLAIM_BYTES_MAX {
            return Err(QosWireError::TooLarge(size));
        }
        let claim: Self = serde_json::from_value(value.clone()).map_err(QosWireError::malformed)?;
        claim.validate()?;
        if qos_content_digest(value)? != claim.dg {
            return Err(QosWireError::DigestMismatch);
        }
        Ok(claim)
    }

    pub fn to_value(&self) -> Value {
        serde_json::to_value(self).expect("a QoS claim always serialises")
    }

    pub fn content_digest(&self) -> QosDigest {
        qos_content_digest(&self.to_value()).expect("a QoS claim is canonical JSON")
    }

    pub fn sealed(mut self) -> Self {
        self.dg = self.content_digest();
        self
    }

    pub fn denies(&self, bit: u8) -> bool {
        self.x & bit != 0
    }

    pub fn validate(&self) -> Result<(), QosWireError> {
        if self.v != VOICE_QOS_CLAIM_VERSION {
            return Err(QosWireError::Version(u64::from(self.v)));
        }
        self.s.validate("s")?;
        self.k.validate("k")?;
        self.a.validate()?;
        if self.x & !VOICE_QOS_DENY_ALL != 0 {
            return Err(QosWireError::OutOfRange("x"));
        }
        if self.st.len() > VOICE_QOS_STEPS_MAX {
            return Err(QosWireError::OutOfRange("st"));
        }
        let mut previous = None;
        for step in &self.st {
            if previous.is_some_and(|at| step.at <= at) {
                return Err(QosWireError::OutOfRange("st.at"));
            }
            step.d.validate()?;
            previous = Some(step.at);
        }
        let first_change = self.st.first().map_or(0, |step| step.at);
        if self.u != first_change {
            return Err(QosWireError::OutOfRange("u"));
        }
        if let Some(room) = &self.rm {
            room.validate()?;
        }
        Ok(())
    }

    pub fn advanced_to(&self, now_ms: u64) -> Self {
        let mut next = self.clone();
        let due = next.st.iter().take_while(|step| step.at <= now_ms).count();
        for step in self.st.iter().take(due) {
            next.apply(&step.d);
        }
        next.st.drain(..due);
        next.u = next.st.first().map_or(0, |step| step.at);
        next.sealed()
    }

    fn apply(&mut self, diff: &QosStepDiff) {
        self.c = diff.c.unwrap_or(self.c);
        self.m = diff.m.unwrap_or(self.m);
        self.t = diff.t.unwrap_or(self.t);
        if let Some(s) = &diff.s {
            self.s.apply(s);
        }
        if let Some(k) = &diff.k {
            self.k.apply(k);
        }
        if let Some(a) = &diff.a {
            self.a.apply(a);
        }
        self.x = diff.x.unwrap_or(self.x);
        self.r = diff.r.unwrap_or(self.r);
    }
}

pub fn qos_canonical_json(value: &Value) -> Result<Vec<u8>, QosWireError> {
    let mut out = Vec::new();
    write_canonical(value, &mut out)?;
    Ok(out)
}

fn write_canonical(value: &Value, out: &mut Vec<u8>) -> Result<(), QosWireError> {
    match value {
        Value::Null => out.extend_from_slice(b"null"),
        Value::Bool(true) => out.extend_from_slice(b"true"),
        Value::Bool(false) => out.extend_from_slice(b"false"),
        Value::Number(number) => {
            let text = match (number.as_u64(), number.as_i64()) {
                (Some(unsigned), _) => unsigned.to_string(),
                (None, Some(signed)) => signed.to_string(),
                (None, None) => {
                    return Err(QosWireError::NotCanonical("a number is not an integer"));
                }
            };
            out.extend_from_slice(text.as_bytes());
        }
        Value::String(text) => write_string(text, out)?,
        Value::Array(items) => {
            out.push(b'[');
            for (index, item) in items.iter().enumerate() {
                if index > 0 {
                    out.push(b',');
                }
                write_canonical(item, out)?;
            }
            out.push(b']');
        }
        Value::Object(object) => {
            let mut keys: Vec<&String> = object.keys().collect();
            keys.sort_unstable_by(|left, right| left.as_bytes().cmp(right.as_bytes()));
            out.push(b'{');
            for (index, key) in keys.into_iter().enumerate() {
                if index > 0 {
                    out.push(b',');
                }
                write_string(key, out)?;
                out.push(b':');
                write_canonical(&object[key.as_str()], out)?;
            }
            out.push(b'}');
        }
    }
    Ok(())
}

fn write_string(text: &str, out: &mut Vec<u8>) -> Result<(), QosWireError> {
    if !text.is_ascii() {
        return Err(QosWireError::NotCanonical("a string is not ASCII"));
    }
    serde_json::to_writer(&mut *out, text).map_err(|_| QosWireError::NotCanonical("a string"))
}

pub fn qos_content_digest(claim: &Value) -> Result<QosDigest, QosWireError> {
    let object = claim
        .as_object()
        .ok_or_else(|| QosWireError::Malformed("a QoS claim is an object".to_owned()))?;
    let content: Map<String, Value> = object
        .iter()
        .filter(|(key, _)| !VOICE_QOS_DIGEST_EXCLUDED_FIELDS.contains(&key.as_str()))
        .map(|(key, value)| (key.clone(), value.clone()))
        .collect();
    let canonical = qos_canonical_json(&Value::Object(content))?;
    let mut hasher = Sha256::new();
    hasher.update(VOICE_QOS_DIGEST_DOMAIN);
    hasher.update(&canonical);
    let hash = hasher.finalize();
    let mut digest = [0u8; VOICE_QOS_DIGEST_BYTES];
    digest.copy_from_slice(&hash[..VOICE_QOS_DIGEST_BYTES]);
    Ok(QosDigest(digest))
}

impl Serialize for VoiceMediaSource {
    fn serialize<S: Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(self.wire_value())
    }
}

impl<'de> Deserialize<'de> for VoiceMediaSource {
    fn deserialize<D: Deserializer<'de>>(deserializer: D) -> Result<Self, D::Error> {
        let value = String::deserialize(deserializer)?;
        Self::from_wire_value(&value)
            .ok_or_else(|| D::Error::custom(format!("unknown media source {value:?}")))
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(tag = "type", rename_all = "snake_case", deny_unknown_fields)]
pub enum MaxResolution {
    Fixed { width: u32, height: u32 },
}

impl MaxResolution {
    pub const fn width(self) -> u32 {
        match self {
            Self::Fixed { width, .. } => width,
        }
    }

    pub const fn height(self) -> u32 {
        match self {
            Self::Fixed { height, .. } => height,
        }
    }

    pub fn admits(self, width: u32, height: u32, max_pixels: u64) -> bool {
        let tolerance = |limit: u64| limit + limit * VOICE_QOS_RESOLUTION_TOLERANCE_PERCENT / 100;
        let (box_long, box_short) = long_short(self.width(), self.height());
        let (long, short) = long_short(width, height);
        let pixels = u64::from(width) * u64::from(height);
        let in_box = u64::from(long) <= tolerance(u64::from(box_long))
            && u64::from(short) <= tolerance(u64::from(box_short));
        in_box && pixels <= tolerance(max_pixels)
    }

    fn valid(self) -> bool {
        (1..=VOICE_QOS_DIMENSION_MAX).contains(&self.width())
            && (1..=VOICE_QOS_DIMENSION_MAX).contains(&self.height())
    }
}

fn long_short(width: u32, height: u32) -> (u32, u32) {
    (width.max(height), width.min(height))
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MediaLimitsLayer {
    pub rid: String,
    pub ssrc: u32,
    pub max_bitrate: u64,
    pub max_framerate: u32,
    pub max_resolution: MaxResolution,
    pub max_pixels: u64,
    pub active: bool,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MediaLimitsSource {
    pub source: VoiceMediaSource,
    pub ssrc: u32,
    pub degradation: QosDegradation,
    pub active: bool,
    pub layers: Vec<MediaLimitsLayer>,
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MediaLimitsAudio {
    pub mic_max_bitrate: u32,
    pub screen_audio_max_bitrate: u32,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MediaLimitsAttest {
    pub ssrcs: Vec<u32>,
    pub interval_ms: u32,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MediaLimits {
    pub revision: u64,
    pub reason: QosReason,
    pub mode: QosMode,
    pub grace_ms: u32,
    pub sources: Vec<MediaLimitsSource>,
    pub audio: MediaLimitsAudio,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub attest: Option<MediaLimitsAttest>,
}

impl MediaLimits {
    pub fn from_value(value: &Value) -> Result<Self, QosWireError> {
        let limits: Self =
            serde_json::from_value(value.clone()).map_err(QosWireError::malformed)?;
        limits.validate()?;
        Ok(limits)
    }

    pub fn to_value(&self) -> Value {
        serde_json::to_value(self).expect("media limits always serialise")
    }

    pub fn validate(&self) -> Result<(), QosWireError> {
        if self.revision == 0 {
            return Err(QosWireError::OutOfRange("revision"));
        }
        if self.grace_ms > VOICE_MEDIA_LIMITS_GRACE_MS_MAX {
            return Err(QosWireError::OutOfRange("grace_ms"));
        }
        if self.sources.len() > VOICE_MEDIA_LIMITS_SOURCES_MAX {
            return Err(QosWireError::OutOfRange("sources"));
        }
        let mut sources = BTreeSet::new();
        let mut ssrcs = BTreeSet::new();
        let mut rids = BTreeSet::new();
        for source in &self.sources {
            if !sources.insert(source.source) {
                return Err(QosWireError::Duplicate("sources.source"));
            }
            if source.layers.is_empty() || source.layers.len() > VOICE_VIDEO_LAYERS_PER_SOURCE_MAX {
                return Err(QosWireError::OutOfRange("sources.layers"));
            }
            for layer in &source.layers {
                validate_layer(layer)?;
                if !ssrcs.insert(layer.ssrc) {
                    return Err(QosWireError::Duplicate("layers.ssrc"));
                }
                if !rids.insert(layer.rid.as_str()) {
                    return Err(QosWireError::Duplicate("layers.rid"));
                }
            }
            if !source.layers.iter().any(|layer| layer.ssrc == source.ssrc) {
                return Err(QosWireError::OutOfRange("sources.ssrc"));
            }
        }
        let audio = |bps: u32| bps <= VOICE_QOS_AUDIO_BITRATE_MAX;
        if !audio(self.audio.mic_max_bitrate) || !audio(self.audio.screen_audio_max_bitrate) {
            return Err(QosWireError::OutOfRange("audio"));
        }
        if let Some(attest) = &self.attest {
            validate_ssrc_list(
                &attest.ssrcs,
                VOICE_MEDIA_LIMITS_ATTEST_SSRCS_MAX,
                "attest.ssrcs",
            )?;
            if !(VOICE_MEDIA_LIMITS_ATTEST_INTERVAL_MS_MIN
                ..=VOICE_MEDIA_LIMITS_ATTEST_INTERVAL_MS_MAX)
                .contains(&attest.interval_ms)
            {
                return Err(QosWireError::OutOfRange("attest.interval_ms"));
            }
        }
        Ok(())
    }
}

fn validate_layer(layer: &MediaLimitsLayer) -> Result<(), QosWireError> {
    let in_range = !layer.rid.is_empty()
        && layer.rid.len() <= VOICE_RTP_RID_BYTES_MAX
        && layer.ssrc != 0
        && (1..=VOICE_QOS_VIDEO_BITRATE_MAX).contains(&layer.max_bitrate)
        && (1..=VOICE_QOS_FRAMERATE_MAX).contains(&layer.max_framerate)
        && layer.max_resolution.valid()
        && (1..=VOICE_QOS_PIXELS_MAX).contains(&layer.max_pixels);
    in_range
        .then_some(())
        .ok_or(QosWireError::OutOfRange("layers"))
}

fn validate_ssrc_list(ssrcs: &[u32], max: usize, field: &'static str) -> Result<(), QosWireError> {
    if ssrcs.is_empty() || ssrcs.len() > max {
        return Err(QosWireError::OutOfRange(field));
    }
    let mut seen = BTreeSet::new();
    for &ssrc in ssrcs {
        if ssrc == 0 || !seen.insert(ssrc) {
            return Err(QosWireError::Duplicate(field));
        }
    }
    Ok(())
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MediaLimitsAckLayer {
    pub ssrc: u32,
    pub width: u32,
    pub height: u32,
    pub framerate: u32,
    pub bitrate: u64,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MediaLimitsAck {
    pub revision: u64,
    pub applied: bool,
    pub layers: Vec<MediaLimitsAckLayer>,
}

impl MediaLimitsAck {
    pub fn from_value(value: &Value) -> Result<Self, QosWireError> {
        let ack: Self = serde_json::from_value(value.clone()).map_err(QosWireError::malformed)?;
        ack.validate()?;
        Ok(ack)
    }

    pub fn to_value(&self) -> Value {
        serde_json::to_value(self).expect("a media limits ack always serialises")
    }

    pub fn validate(&self) -> Result<(), QosWireError> {
        if self.revision == 0 {
            return Err(QosWireError::OutOfRange("revision"));
        }
        if self.layers.len() > VOICE_MEDIA_LIMITS_ACK_LAYERS_MAX {
            return Err(QosWireError::OutOfRange("layers"));
        }
        let mut seen = BTreeSet::new();
        for layer in &self.layers {
            let in_range = layer.width <= VOICE_QOS_DIMENSION_MAX
                && layer.height <= VOICE_QOS_DIMENSION_MAX
                && layer.framerate <= VOICE_QOS_FRAMERATE_MAX
                && layer.bitrate <= VOICE_QOS_VIDEO_BITRATE_MAX;
            if !in_range {
                return Err(QosWireError::OutOfRange("layers"));
            }
            if layer.ssrc == 0 || !seen.insert(layer.ssrc) {
                return Err(QosWireError::Duplicate("layers.ssrc"));
            }
        }
        Ok(())
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MediaReceiveReportEntry {
    pub ssrc: u32,
    pub decoded_width: u32,
    pub decoded_height: u32,
    pub decoded_fps: u32,
    pub frames_dropped: u32,
}

wire_enum!(CpuPressure {
    Nominal => "nominal",
    Fair => "fair",
    Serious => "serious",
    Critical => "critical",
});

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MediaReceiveBudget {
    pub max_live_videos: u32,
    pub max_decoded_pixels_per_second: u64,
    pub cpu_pressure: CpuPressure,
}

impl MediaReceiveBudget {
    #[doc = "The decoded pixels per second the node spends on the layers it forwards: the budget scaled"]
    #[doc = "by the CPU pressure it has. The lowest layers are admitted against the whole budget."]
    pub const fn layer_pixels_per_second(&self) -> u64 {
        let pixels = self.max_decoded_pixels_per_second;
        match self.cpu_pressure {
            CpuPressure::Nominal | CpuPressure::Fair => pixels,
            CpuPressure::Serious => pixels - pixels / 4,
            CpuPressure::Critical => pixels / 2,
        }
    }

    #[doc = "The smallest decoded pixel budget whose layer pixels under `pressure` reach"]
    #[doc = "`layer_pixels`."]
    pub const fn decoded_pixels_for_layers(layer_pixels: u64, pressure: CpuPressure) -> u64 {
        match pressure {
            CpuPressure::Nominal | CpuPressure::Fair => layer_pixels,
            CpuPressure::Serious => match layer_pixels {
                0 => 0,
                pixels => (pixels - 1).saturating_mul(4) / 3 + 1,
            },
            CpuPressure::Critical => layer_pixels.saturating_mul(2),
        }
    }

    pub fn validate(&self) -> Result<(), QosWireError> {
        if self.max_live_videos > VOICE_MEDIA_RECEIVE_BUDGET_LIVE_VIDEOS_MAX {
            return Err(QosWireError::OutOfRange("budget.max_live_videos"));
        }
        if self.max_decoded_pixels_per_second > VOICE_MEDIA_RECEIVE_BUDGET_PIXELS_PER_SECOND_MAX {
            return Err(QosWireError::OutOfRange(
                "budget.max_decoded_pixels_per_second",
            ));
        }
        Ok(())
    }
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MediaReceiveReport {
    pub reports: Vec<MediaReceiveReportEntry>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub budget: Option<MediaReceiveBudget>,
}

impl MediaReceiveReport {
    pub fn from_value(value: &Value) -> Result<Self, QosWireError> {
        let report: Self =
            serde_json::from_value(value.clone()).map_err(QosWireError::malformed)?;
        report.validate()?;
        Ok(report)
    }

    pub fn from_value_for(
        value: &Value,
        negotiation: VoiceQosNegotiation,
    ) -> Result<Self, QosWireError> {
        let report = Self::from_value(value)?;
        if report.budget.is_some() && !receive_budget_negotiated(negotiation) {
            return Err(QosWireError::OutOfRange("budget"));
        }
        Ok(report)
    }

    pub fn to_value(&self) -> Value {
        serde_json::to_value(self).expect("a media receive report always serialises")
    }

    pub fn validate(&self) -> Result<(), QosWireError> {
        let ssrcs: Vec<u32> = self.reports.iter().map(|report| report.ssrc).collect();
        match &self.budget {
            Some(budget) => {
                budget.validate()?;
                if !ssrcs.is_empty() {
                    validate_ssrc_list(&ssrcs, VOICE_MEDIA_RECEIVE_REPORTS_MAX, "reports.ssrc")?;
                }
            }
            None => validate_ssrc_list(&ssrcs, VOICE_MEDIA_RECEIVE_REPORTS_MAX, "reports.ssrc")?,
        }
        for report in &self.reports {
            let in_range = report.decoded_width <= VOICE_QOS_DIMENSION_MAX
                && report.decoded_height <= VOICE_QOS_DIMENSION_MAX
                && report.decoded_fps <= VOICE_QOS_FRAMERATE_MAX;
            if !in_range {
                return Err(QosWireError::OutOfRange("reports"));
            }
        }
        Ok(())
    }
}

pub fn receive_budget_negotiated(negotiation: VoiceQosNegotiation) -> bool {
    negotiation
        .version()
        .is_some_and(|version| version >= VOICE_QOS_RECEIVE_BUDGET_VERSION)
}

wire_enum!(MediaSinkStateKind {
    Forwarded => "forwarded",
    Paused => "paused",
});

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MediaSinkStateEntry {
    pub ssrc: u32,
    pub state: MediaSinkStateKind,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub rid: Option<String>,
}

#[derive(Clone, Debug, Eq, Hash, PartialEq, Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct MediaSinkState {
    pub revision: u64,
    pub sinks: Vec<MediaSinkStateEntry>,
}

impl MediaSinkState {
    pub fn from_value(value: &Value) -> Result<Self, QosWireError> {
        let state: Self = serde_json::from_value(value.clone()).map_err(QosWireError::malformed)?;
        state.validate()?;
        Ok(state)
    }

    pub fn from_json(text: &str) -> Result<Self, QosWireError> {
        let state: Self = serde_json::from_str(text).map_err(QosWireError::malformed)?;
        state.validate()?;
        Ok(state)
    }

    pub fn to_value(&self) -> Value {
        serde_json::to_value(self).expect("a media sink state always serialises")
    }

    pub fn validate(&self) -> Result<(), QosWireError> {
        if self.revision == 0 {
            return Err(QosWireError::OutOfRange("revision"));
        }
        if self.sinks.len() > VOICE_MEDIA_SINK_STATE_ENTRIES_MAX {
            return Err(QosWireError::OutOfRange("sinks"));
        }
        let mut seen = BTreeSet::new();
        for entry in &self.sinks {
            if entry.ssrc == 0 || !seen.insert(entry.ssrc) {
                return Err(QosWireError::Duplicate("sinks.ssrc"));
            }
            let rid_valid = match (&entry.rid, entry.state) {
                (None, _) => true,
                (Some(rid), MediaSinkStateKind::Forwarded) => {
                    !rid.is_empty() && rid.len() <= VOICE_RTP_RID_BYTES_MAX
                }
                (Some(_), MediaSinkStateKind::Paused) => false,
            };
            if !rid_valid {
                return Err(QosWireError::OutOfRange("sinks.rid"));
            }
        }
        Ok(())
    }
}
