// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::qos::{
    QosAudioLimits, QosClaim, QosResolutionTrust, QosRoomSeed, QosSourceLimits, QosTier,
};
use serde::Serialize;

use crate::auth::MediaCaps;
use crate::qos::events::Reason;
use crate::qos::ladder::CLASS_MAX;
use crate::qos::mode::QosMode;

pub const CLASS_STANDARD: u8 = 1;
pub const STEPS_MAX: usize = 4;
pub const LABELS_MAX: usize = 8;
pub const AUDIO_BITRATE_BPS_MAX: u32 = 512_000;
pub const LAYERS_MAX: u8 = 4;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize)]
pub struct Version {
    pub epoch: u64,
    pub hlc: u64,
}

impl Version {
    pub const ZERO: Self = Self { epoch: 0, hlc: 0 };
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash)]
pub struct Digest(pub [u8; 16]);

impl Digest {
    pub fn hex(self) -> String {
        hex::encode(self.0)
    }
}

impl Serialize for Digest {
    fn serialize<S: serde::Serializer>(&self, serializer: S) -> Result<S::Ok, S::Error> {
        serializer.serialize_str(&self.hex())
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Tier {
    Standard,
    Premium,
    GuildPerk,
    Staff,
}

impl Tier {
    pub const ALL: [Self; 4] = [Self::Standard, Self::Premium, Self::GuildPerk, Self::Staff];

    pub fn label(self) -> &'static str {
        match self {
            Self::Standard => "standard",
            Self::Premium => "premium",
            Self::GuildPerk => "guild_perk",
            Self::Staff => "staff",
        }
    }

    pub fn parse(value: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|tier| tier.label() == value)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Trust {
    DeclaredOk,
    Attested,
    VerifiedRequired,
}

impl Trust {
    pub fn label(self) -> &'static str {
        match self {
            Self::DeclaredOk => "declared_ok",
            Self::Attested => "attested",
            Self::VerifiedRequired => "verified_required",
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, Serialize)]
pub struct Deny(pub u8);

impl Deny {
    pub const SCREEN: u8 = 1;
    pub const CAMERA: u8 = 2;
    pub const MIC: u8 = 4;
    pub const SCREEN_AUDIO: u8 = 8;
    pub const ALL: u8 = Self::SCREEN | Self::CAMERA | Self::MIC | Self::SCREEN_AUDIO;

    pub fn new(bits: u8) -> Self {
        Self(bits & Self::ALL)
    }

    pub fn screen(self) -> bool {
        self.0 & Self::SCREEN != 0
    }

    pub fn camera(self) -> bool {
        self.0 & Self::CAMERA != 0
    }

    pub fn mic(self) -> bool {
        self.0 & Self::MIC != 0
    }

    pub fn screen_audio(self) -> bool {
        self.0 & Self::SCREEN_AUDIO != 0
    }

    pub fn union(self, other: Self) -> Self {
        Self(self.0 | other.0)
    }

    pub fn is_empty(self) -> bool {
        self.0 == 0
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, Serialize)]
pub struct SourceLimits {
    pub max_bitrate_bps: u64,
    pub max_framerate: u32,
    pub max_pixels: u64,
    pub max_long_edge: u32,
    pub max_layers: u8,
}

impl SourceLimits {
    pub const UNBOUNDED: Self = Self {
        max_bitrate_bps: u64::MAX,
        max_framerate: u32::MAX,
        max_pixels: u64::MAX,
        max_long_edge: u32::MAX,
        max_layers: u8::MAX,
    };

    pub fn from_height(max_bitrate_bps: u64, max_framerate: u32, height: u32) -> Self {
        Self {
            max_bitrate_bps,
            max_framerate,
            max_pixels: pixels_for_height(height),
            max_long_edge: long_edge_for_height(height),
            max_layers: LAYERS_MAX,
        }
    }

    pub fn max_height(self) -> u32 {
        if self.max_long_edge == 0 {
            return 0;
        }
        u32::try_from(self.max_pixels / u64::from(self.max_long_edge)).unwrap_or(u32::MAX)
    }

    pub fn min(self, other: Self) -> Self {
        Self {
            max_bitrate_bps: self.max_bitrate_bps.min(other.max_bitrate_bps),
            max_framerate: self.max_framerate.min(other.max_framerate),
            max_pixels: self.max_pixels.min(other.max_pixels),
            max_long_edge: self.max_long_edge.min(other.max_long_edge),
            max_layers: self.max_layers.min(other.max_layers),
        }
    }

    pub fn max(self, other: Self) -> Self {
        Self {
            max_bitrate_bps: self.max_bitrate_bps.max(other.max_bitrate_bps),
            max_framerate: self.max_framerate.max(other.max_framerate),
            max_pixels: self.max_pixels.max(other.max_pixels),
            max_long_edge: self.max_long_edge.max(other.max_long_edge),
            max_layers: self.max_layers.max(other.max_layers),
        }
    }

    pub fn rose_from(self, before: Self) -> bool {
        self.max_bitrate_bps > before.max_bitrate_bps
            || self.max_framerate > before.max_framerate
            || self.max_pixels > before.max_pixels
            || self.max_long_edge > before.max_long_edge
            || self.max_layers > before.max_layers
    }

    pub fn lowered_from(self, before: Self) -> bool {
        before.rose_from(self)
    }

    fn bounds(self, granted: Self) -> bool {
        (self.max_bitrate_bps != u64::MAX && self.max_bitrate_bps <= granted.max_bitrate_bps)
            || (self.max_framerate != u32::MAX && self.max_framerate <= granted.max_framerate)
            || (self.max_pixels != u64::MAX && self.max_pixels <= granted.max_pixels)
            || (self.max_long_edge != u32::MAX && self.max_long_edge <= granted.max_long_edge)
            || (self.max_layers != u8::MAX && self.max_layers <= granted.max_layers)
    }
}

pub const ENTITLEMENT_HOLD_MS: u64 = 30 * 60 * 1_000;
pub const ENTITLEMENT_HOLD_KEEP_MS: u64 =
    fluxer_voice_protocol::migrate::wire::VOICE_MOVE_DEADLINE_MS_MAX as u64;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct CapBounds {
    pub screen: SourceLimits,
    pub camera: SourceLimits,
}

impl CapBounds {
    pub const NONE: Self = Self {
        screen: SourceLimits::UNBOUNDED,
        camera: SourceLimits::UNBOUNDED,
    };

    pub fn binds(&self, fields: &PolicyFields) -> bool {
        self.screen.bounds(fields.screen) || self.camera.bounds(fields.camera)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Lowering {
    Entitlement,
    Capped(CapBounds),
    Immediate,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub struct EntitlementHold {
    pub limits: SourceLimits,
    pub until_ms: u64,
}

impl EntitlementHold {
    pub fn next(
        current: Option<Self>,
        before: SourceLimits,
        granted: SourceLimits,
        bound: Option<SourceLimits>,
        now_ms: u64,
    ) -> Option<Self> {
        let current = current.filter(|hold| hold.until_ms > now_ms);
        let bound = bound?;
        let kept = current
            .map_or(before, |hold| hold.limits.max(before))
            .min(bound);
        kept.rose_from(granted).then(|| Self {
            limits: kept,
            until_ms: current.map_or(now_ms.saturating_add(ENTITLEMENT_HOLD_MS), |hold| {
                hold.until_ms
            }),
        })
    }

    pub fn holding(self, granted: SourceLimits) -> SourceLimits {
        granted.max(self.limits)
    }

    pub fn ended(self, now_ms: u64) -> bool {
        now_ms >= self.until_ms
    }

    pub fn capped(self, granted: SourceLimits, cap: SourceLimits) -> Option<Self> {
        let limits = self.limits.min(cap);
        limits.rose_from(granted).then_some(Self { limits, ..self })
    }

    pub const fn to_wire(self) -> fluxer_voice_protocol::link::snapshot::QosHold {
        fluxer_voice_protocol::link::snapshot::QosHold {
            max_bitrate_bps: self.limits.max_bitrate_bps,
            max_framerate: self.limits.max_framerate,
            max_pixels: self.limits.max_pixels,
            max_long_edge: self.limits.max_long_edge,
            max_layers: self.limits.max_layers,
            until_ms: self.until_ms,
        }
    }

    pub const fn from_wire(hold: fluxer_voice_protocol::link::snapshot::QosHold) -> Self {
        Self {
            limits: SourceLimits {
                max_bitrate_bps: hold.max_bitrate_bps,
                max_framerate: hold.max_framerate,
                max_pixels: hold.max_pixels,
                max_long_edge: hold.max_long_edge,
                max_layers: hold.max_layers,
            },
            until_ms: hold.until_ms,
        }
    }
}

pub fn pixels_for_height(height: u32) -> u64 {
    u64::from(height) * u64::from(height) * 16 / 9
}

pub fn long_edge_for_height(height: u32) -> u32 {
    u32::try_from(u64::from(height) * 16 / 9).unwrap_or(u32::MAX)
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, Serialize)]
pub struct AudioLimits {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub mic_max_bitrate_bps: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub screen_audio_max_bitrate_bps: Option<u32>,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash, Serialize)]
pub struct PolicyFields {
    pub class: u8,
    pub screen: SourceLimits,
    pub camera: SourceLimits,
    pub audio: AudioLimits,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub egress_max_bps: Option<u64>,
    pub deny: Deny,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Origin {
    MediaCaps,
    Claim,
    Control,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct SessionPolicy {
    pub origin: Origin,
    pub version: Version,
    pub digest: Digest,
    pub mode: Option<QosMode>,
    pub tier: Tier,
    pub trust: Trust,
    pub fields: PolicyFields,
    pub labels: Vec<String>,
    pub reason: Reason,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub valid_until_ms: Option<u64>,
    pub steps: Vec<u64>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Bounds {
    pub screen: SourceLimits,
    pub camera: SourceLimits,
}

impl SessionPolicy {
    pub fn from_media_caps(caps: &MediaCaps, camera_bitrate_bps: u64, bounds: &Bounds) -> Self {
        let fields = PolicyFields {
            class: CLASS_STANDARD,
            screen: SourceLimits::from_height(
                caps.screen_max_bitrate_bps,
                caps.screen_max_framerate,
                caps.screen_max_height,
            ),
            camera: SourceLimits::from_height(
                camera_bitrate_bps,
                caps.camera_max_framerate,
                caps.camera_max_height,
            ),
            audio: AudioLimits::default(),
            egress_max_bps: None,
            deny: Deny::default(),
        };
        let mut policy = Self {
            origin: Origin::MediaCaps,
            version: Version::ZERO,
            digest: Digest::default(),
            mode: None,
            tier: Tier::Standard,
            trust: Trust::Attested,
            fields,
            labels: Vec::new(),
            reason: Reason::Entitlement,
            valid_until_ms: None,
            steps: Vec::new(),
        };
        policy.clamp(bounds);
        policy
    }

    pub fn from_claim(claim: &QosClaim, base: &Self, bounds: &Bounds) -> Self {
        let mut fields = base.fields;
        fields.class = claim.c.value();
        fields.screen = overlay_source(fields.screen, &claim.s);
        fields.camera = overlay_source(fields.camera, &claim.k);
        fields.audio = overlay_audio(fields.audio, &claim.a);
        fields.deny = Deny::new(claim.x);
        let mut policy = Self {
            origin: Origin::Claim,
            version: Version {
                epoch: claim.ver.epoch(),
                hlc: claim.ver.hlc(),
            },
            digest: Digest(claim.dg.0),
            mode: Some(QosMode::from_protocol(claim.m.0)),
            tier: tier(claim.t.0),
            trust: trust(claim.r.0),
            fields,
            labels: Vec::new(),
            reason: Reason::Entitlement,
            valid_until_ms: (claim.u > 0).then_some(claim.u),
            steps: claim.st.iter().map(|step| step.at).collect(),
        };
        policy.clamp(bounds);
        policy
    }

    pub fn advanced(
        claim: &QosClaim,
        now_ms: u64,
        base: &Self,
        bounds: &Bounds,
    ) -> (QosClaim, Self) {
        let advanced = claim.advanced_to(now_ms);
        let policy = Self::from_claim(&advanced, base, bounds);
        (advanced, policy)
    }

    pub fn clamp(&mut self, bounds: &Bounds) {
        self.fields.class = self.fields.class.min(CLASS_MAX);
        self.fields.screen = self.fields.screen.min(bounds.screen);
        self.fields.camera = self.fields.camera.min(bounds.camera);
        let audio = &mut self.fields.audio;
        audio.mic_max_bitrate_bps = audio
            .mic_max_bitrate_bps
            .map(|bps| bps.min(AUDIO_BITRATE_BPS_MAX));
        audio.screen_audio_max_bitrate_bps = audio
            .screen_audio_max_bitrate_bps
            .map(|bps| bps.min(AUDIO_BITRATE_BPS_MAX));
        self.steps.sort_unstable();
        self.steps.dedup();
        self.steps.truncate(STEPS_MAX);
        self.labels.truncate(LABELS_MAX);
    }

    pub fn newer_than(&self, other: &Self) -> bool {
        self.version > other.version
    }

    pub fn same_content(&self, other: &Self) -> bool {
        self.version == other.version && self.digest == other.digest
    }

    pub fn next_step_ms(&self) -> Option<u64> {
        self.steps.first().copied()
    }

    pub fn expired(&self, now_ms: u64) -> bool {
        self.valid_until_ms.is_some_and(|until| now_ms >= until)
    }
}

fn overlay_source(base: SourceLimits, claim: &QosSourceLimits) -> SourceLimits {
    SourceLimits {
        max_bitrate_bps: claim.b.unwrap_or(base.max_bitrate_bps),
        max_framerate: claim.f.unwrap_or(base.max_framerate),
        max_pixels: claim.p.unwrap_or(base.max_pixels),
        max_long_edge: claim.e.unwrap_or(base.max_long_edge),
        max_layers: claim.l.unwrap_or(base.max_layers),
    }
}

fn overlay_audio(base: AudioLimits, claim: &QosAudioLimits) -> AudioLimits {
    AudioLimits {
        mic_max_bitrate_bps: claim.m.or(base.mic_max_bitrate_bps),
        screen_audio_max_bitrate_bps: claim.s.or(base.screen_audio_max_bitrate_bps),
    }
}

fn tier(tier: QosTier) -> Tier {
    match tier {
        QosTier::Standard => Tier::Standard,
        QosTier::Premium => Tier::Premium,
        QosTier::GuildPerk => Tier::GuildPerk,
        QosTier::Staff => Tier::Staff,
    }
}

fn trust(trust: QosResolutionTrust) -> Trust {
    match trust {
        QosResolutionTrust::DeclaredOk => Trust::DeclaredOk,
        QosResolutionTrust::Attested => Trust::Attested,
        QosResolutionTrust::VerifiedRequired => Trust::VerifiedRequired,
    }
}

impl RoomPolicy {
    pub fn from_seed(seed: &QosRoomSeed) -> Self {
        Self {
            version: Version {
                epoch: seed.rv.epoch(),
                hlc: seed.rv.hlc(),
            },
            video_ceiling_bps: seed.vc,
            egress_budget_bps: seed.eb,
            ingress_budget_bps: seed.ib,
            mode: seed.m.map(|code| QosMode::from_protocol(code.0)),
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct RoomPolicy {
    pub version: Version,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub video_ceiling_bps: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub egress_budget_bps: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub ingress_budget_bps: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub mode: Option<QosMode>,
}
