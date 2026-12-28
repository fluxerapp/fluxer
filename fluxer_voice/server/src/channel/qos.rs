// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};
use std::sync::Arc;
use std::time::Duration;

use fluxer_voice_protocol::qos::{
    MaxResolution, MediaLimits, MediaLimitsAck, MediaLimitsAttest, MediaLimitsAudio,
    MediaLimitsLayer, MediaLimitsSource, MediaReceiveReport, QosClaim, QosDegradation, QosReason,
    VOICE_MEDIA_LIMITS_ACKS_PER_SECOND_MAX, VOICE_MEDIA_LIMITS_ATTEST_INTERVAL_MS_DEFAULT,
};
use fluxer_voice_protocol::signalling::{
    VoiceCloseCode, VoiceMediaSource, VoiceOpcode, VoiceQosNegotiation,
};
use serde::Serialize;
use serde_json::Value;
use tokio::sync::oneshot;
use tokio::time::Instant;

use crate::channel::api::{MediaRemoval, OwnerToken, RosterKey};
use crate::channel::caps::{
    VIDEO_LAYER_FLOOR_BPS, camera_allowance_bps, source_grants, standard_screen_limits,
};
use crate::channel::room::{Room, TimerKind};
use crate::channel::roster::{Peer, TimerId};
use crate::metrics::QosMetrics;
use crate::qos::attest::{
    ATTEST_ROUND_MS, Certain, OsDraw, Report, StreamAttestation, Viewer, account_age_band,
};
use crate::qos::events::{EventDraft, EventKind, EventLimits, Measured, Reason};
use crate::qos::ladder::{
    CLASS_GRACE_PERMILLE, CLASS_MAX, Cause, Client, Kind, Ladder, LadderTimings, Movement,
    Transition, Window,
};
use crate::qos::mode::{Level, QosMode};
use crate::qos::policy::{
    CapBounds, Deny, Digest, ENTITLEMENT_HOLD_KEEP_MS, EntitlementHold, Lowering, Origin,
    PolicyFields, RoomPolicy, SessionPolicy, SourceLimits, Tier, Trust,
};
use crate::qos::strikes::{RevokeOutcome, StrikeKey, StrikeKind, StrikeSource};
use crate::qos::{LayerGrant, NodeQos, QosAction, RoomContention, SourceSample};
use crate::sfu::qos::ScreenId;
use crate::signalling::rate::{Admission, Cadence, TelemetryCap};
use crate::signalling::ready::{StreamAssignment, StreamOffer};
use crate::signalling::resume::ServerFrame;

pub const INSPECT_MS: u64 = 300_000;
pub const ATTEST_CODEC_PIXELS_MAX: u64 = 8_192 * 4_352;
pub const POLICE_HEADROOM_PERCENT: u32 = 110;
pub const POLICE_RELEASED_HEADROOM_PERCENT: u32 = 150;
pub const PACE_PERMILLE: u32 = 900;
pub const RECEIVE_REPORTS_PER_SECOND_MAX: u32 = 2;
pub const VIDEO_QOS_FIELDS: [&str; 3] = ["max_resolution", "max_framerate", "max_bitrate"];

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct AttachQos {
    pub base: SessionPolicy,
    pub policy: SessionPolicy,
    pub claim: Option<QosClaim>,
    pub negotiated: Option<u16>,
    pub offers: Vec<StreamOffer>,
    pub ready: Vec<StreamAssignment>,
    pub revision: u64,
    pub client_class: &'static str,
    pub native: bool,
    pub enforcing: bool,
    pub room_seed: Option<RoomPolicy>,
    pub holds: BTreeMap<VoiceMediaSource, EntitlementHold>,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
struct Enacted {
    pace: bool,
    shed: u8,
    thin: bool,
    police: bool,
    pause: bool,
    revoke: bool,
}

impl Enacted {
    fn any_above(self, level: Level) -> bool {
        (self.pace && level < Level::Pace)
            || (self.shed > 0 && level < Level::Shed)
            || (self.thin && level < Level::Thin)
            || (self.police && level < Level::Police)
            || (self.pause && level < Level::Pause)
            || (self.revoke && level < Level::Revoke)
    }

    fn take(&mut self, release: impl Fn(Level) -> bool) -> Self {
        let taken = Self {
            pace: self.pace && release(Level::Pace),
            shed: if release(Level::Shed) { self.shed } else { 0 },
            thin: self.thin && release(Level::Thin),
            police: self.police && release(Level::Police),
            pause: self.pause && release(Level::Pause),
            revoke: self.revoke && release(Level::Revoke),
        };
        self.pace &= !taken.pace;
        self.shed -= taken.shed;
        self.thin &= !taken.thin;
        self.police &= !taken.police;
        self.pause &= !taken.pause;
        self.revoke &= !taken.revoke;
        taken
    }

    fn is_empty(self) -> bool {
        self == Self::default()
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct SentCaps {
    framerate: u32,
    pixels: u64,
    long_edge: u32,
    at_ms: u64,
}

impl SentCaps {
    fn of(limits: SourceLimits, at_ms: u64) -> Self {
        Self {
            framerate: limits.max_framerate,
            pixels: limits.max_pixels,
            long_edge: limits.max_long_edge,
            at_ms,
        }
    }

    fn differs(self, limits: SourceLimits) -> bool {
        self.framerate != limits.max_framerate
            || self.pixels != limits.max_pixels
            || self.long_edge != limits.max_long_edge
    }

    fn lowered_to(self, next: Self) -> bool {
        next.framerate < self.framerate
            || next.pixels < self.pixels
            || next.long_edge < self.long_edge
    }

    fn hold(self, limits: &mut SourceLimits) {
        limits.max_framerate = self.framerate;
        limits.max_pixels = self.pixels;
        limits.max_long_edge = self.long_edge;
    }
}

#[derive(Debug)]
pub struct SourceLive {
    limits: SourceLimits,
    previous: Option<SourceLimits>,
    told: SourceLimits,
    premium: bool,
    ladder: Ladder,
    informed_ms: Option<u64>,
    attested_over: bool,
    opaque: bool,
    sent: Option<SentCaps>,
    enacted: Enacted,
    hold: Option<EntitlementHold>,
    keep_until_ms: Option<u64>,
}

impl SourceLive {
    fn running(&self, publishing: bool, wall: u64) -> bool {
        publishing || self.keep_until_ms.is_some_and(|until| until > wall)
    }

    fn policed(&self) -> SourceLimits {
        let mut bound = self.limits;
        if let Some(sent) = self.sent {
            let mut told = bound;
            sent.hold(&mut told);
            bound = bound.max(told);
        }
        bound
    }
}

fn policy_source(fields: &PolicyFields, source: VoiceMediaSource) -> SourceLimits {
    match source {
        VoiceMediaSource::Camera => fields.camera,
        VoiceMediaSource::Screen => fields.screen,
    }
}

fn cap_source(caps: &CapBounds, source: VoiceMediaSource) -> SourceLimits {
    match source {
        VoiceMediaSource::Camera => caps.camera,
        VoiceMediaSource::Screen => caps.screen,
    }
}

fn block_slot(source: VoiceMediaSource) -> usize {
    match source {
        VoiceMediaSource::Camera => 0,
        VoiceMediaSource::Screen => 1,
    }
}

#[derive(Debug)]
pub struct PeerQos {
    base: SessionPolicy,
    policy: SessionPolicy,
    claim: Option<QosClaim>,
    blocks: [Option<u64>; 2],
    negotiated: Option<u16>,
    offers: Vec<StreamOffer>,
    client_class: &'static str,
    revision: u64,
    room_seed: Option<RoomPolicy>,
    initialized: bool,
    inspected_until_ms: u64,
    acks: Cadence,
    reports: Cadence,
    sources: BTreeMap<VoiceMediaSource, SourceLive>,
    resend_at_ms: Option<u64>,
    attesting: BTreeSet<u32>,
    ready: Vec<StreamAssignment>,
    enforcing: bool,
    cause: Option<Reason>,
    capped: bool,
}

impl PeerQos {
    pub fn new(attach: AttachQos) -> Self {
        let told = |source: VoiceMediaSource| {
            let layers: Vec<&StreamAssignment> = attach
                .ready
                .iter()
                .filter(|stream| stream.source == source)
                .collect();
            SourceLimits {
                max_bitrate_bps: layers.iter().map(|stream| stream.max_bitrate).sum(),
                max_framerate: layers
                    .iter()
                    .map(|stream| stream.max_framerate)
                    .max()
                    .unwrap_or(0),
                max_pixels: layers
                    .iter()
                    .map(|stream| stream.max_pixels)
                    .max()
                    .unwrap_or(0),
                max_long_edge: layers
                    .iter()
                    .map(|stream| stream.max_long_edge)
                    .max()
                    .unwrap_or(0),
                max_layers: u8::try_from(layers.len()).unwrap_or(u8::MAX),
            }
        };
        let client = if attach.negotiated.is_some() {
            Client::Negotiated
        } else {
            Client::Legacy
        };
        let class = attach.policy.fields.class;
        let sources = VoiceMediaSource::ALL
            .iter()
            .copied()
            .filter(|source| attach.offers.iter().any(|offer| offer.source == *source))
            .map(|source| {
                let kind = match (source, attach.native) {
                    (VoiceMediaSource::Camera, _) => Kind::Camera,
                    (VoiceMediaSource::Screen, true) => Kind::NativeScreen,
                    (VoiceMediaSource::Screen, false) => Kind::Screen,
                };
                let single_layer = attach
                    .offers
                    .iter()
                    .filter(|offer| offer.source == source)
                    .count()
                    <= 1;
                let limits = match source {
                    VoiceMediaSource::Camera => attach.policy.fields.camera,
                    VoiceMediaSource::Screen => attach.policy.fields.screen,
                };
                let hold = attach.holds.get(&source).copied();
                let limits = hold.map_or(limits, |hold| hold.holding(limits));
                (
                    source,
                    SourceLive {
                        limits,
                        previous: None,
                        told: told(source),
                        premium: false,
                        ladder: Ladder::new(kind, client, class, single_layer),
                        informed_ms: None,
                        attested_over: false,
                        opaque: false,
                        sent: None,
                        enacted: Enacted::default(),
                        hold,
                        keep_until_ms: hold.map(|hold| hold.until_ms),
                    },
                )
            })
            .collect();
        Self {
            base: attach.base,
            policy: attach.policy,
            claim: attach.claim,
            blocks: [None; 2],
            negotiated: attach.negotiated,
            offers: attach.offers,
            client_class: attach.client_class,
            revision: attach.revision,
            room_seed: attach.room_seed,
            initialized: false,
            inspected_until_ms: 0,
            acks: Cadence::default(),
            reports: Cadence::default(),
            sources,
            resend_at_ms: None,
            attesting: BTreeSet::new(),
            ready: attach.ready,
            enforcing: attach.enforcing,
            cause: None,
            capped: false,
        }
    }

    pub const fn client_class(&self) -> &'static str {
        self.client_class
    }

    pub fn class(&self) -> u8 {
        self.policy.fields.class.min(CLASS_MAX)
    }

    pub fn snapshot(&self) -> Option<fluxer_voice_protocol::link::snapshot::PeerQos> {
        let claim = self.claim.as_ref()?;
        Some(fluxer_voice_protocol::link::snapshot::PeerQos {
            ver: claim.ver,
            digest: claim.dg.0,
            claim: claim.to_value().to_string(),
            negotiated: self.negotiated,
            revision: self.revision,
            screen_hold: self.held(VoiceMediaSource::Screen),
            camera_hold: self.held(VoiceMediaSource::Camera),
        })
    }

    fn held(
        &self,
        source: VoiceMediaSource,
    ) -> Option<fluxer_voice_protocol::link::snapshot::QosHold> {
        self.sources
            .get(&source)
            .and_then(|live| live.hold)
            .map(EntitlementHold::to_wire)
    }

    pub fn negotiation(&self) -> VoiceQosNegotiation {
        self.negotiated
            .map_or(VoiceQosNegotiation::Legacy, |version| {
                VoiceQosNegotiation::Negotiated { version }
            })
    }

    pub fn policy(&self) -> &SessionPolicy {
        &self.policy
    }

    fn enforced(
        &self,
        layers: &[crate::channel::media::AssignedLayer],
        source: VoiceMediaSource,
    ) -> Option<(SourceLimits, Vec<LayerGrant>)> {
        let live = self.sources.get(&source)?;
        if self.enforcing {
            return Some((live.limits, layer_grants(self, layers, source, live.limits)));
        }
        let grants = self
            .ready
            .iter()
            .filter(|stream| stream.source == source)
            .map(|stream| LayerGrant {
                rid: stream.rid.clone(),
                ssrc: stream.ssrc,
                max_bitrate_bps: stream.max_bitrate,
                max_framerate: stream.max_framerate,
                max_pixels: stream.max_pixels,
            })
            .collect();
        Some((live.told, grants))
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct SessionFilter {
    pub user_id: Option<u64>,
    pub tier: Option<Tier>,
    pub min_class: Option<u8>,
    pub after: Option<(String, String)>,
    pub limit: Option<usize>,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct LayerView {
    pub rid: String,
    pub ssrc: u32,
    pub granted_bps: u64,
    pub granted_framerate: u32,
    pub granted_pixels: u64,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct SourceView {
    pub source: &'static str,
    pub codec: String,
    pub level: Level,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub cause: Option<&'static str>,
    pub premium: bool,
    pub opaque: bool,
    pub attested_over: bool,
    pub limits: SourceLimits,
    pub layers: Vec<LayerView>,
    pub strikes: crate::qos::strikes::Strikes,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub observed: Option<ObservedView>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub hold_until_ms: Option<u64>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub struct ObservedView {
    pub bps: u64,
    pub user_bps: u64,
    pub framerate: u32,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub verified_pixels: Option<u64>,
    pub grade: &'static str,
    pub dropped_permille: u32,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct SessionView {
    pub room: String,
    pub user_id: String,
    pub connection_id: String,
    pub tier: Tier,
    pub class: u8,
    pub mode: QosMode,
    pub labels: Vec<String>,
    pub version: crate::qos::policy::Version,
    pub digest: crate::qos::policy::Digest,
    pub client_class: &'static str,
    pub negotiated: bool,
    pub deny: Deny,
    pub trust: Trust,
    pub audio: crate::qos::policy::AudioLimits,
    pub watching: usize,
    pub sources: Vec<SourceView>,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SessionDigest {
    pub user_id: u64,
    pub connection_id: String,
    pub digest: Digest,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum QosLiveAction {
    ResetStrikes,
    ClearLadder,
}

#[derive(Debug)]
pub enum QosCommand {
    Apply {
        user_id: u64,
        connection_id: Option<String>,
        claim: Box<QosClaim>,
        caps: Option<CapBounds>,
        reply: oneshot::Sender<Vec<Digest>>,
    },
    SetRoom {
        policy: RoomPolicy,
        reply: oneshot::Sender<bool>,
    },
    Refresh,
    Ack {
        key: RosterKey,
        owner: OwnerToken,
        ack: MediaLimitsAck,
    },
    Report {
        key: RosterKey,
        owner: OwnerToken,
        report: MediaReceiveReport,
    },
    Resumed {
        key: RosterKey,
        claim: Option<Box<QosClaim>>,
        reply: oneshot::Sender<VoiceQosNegotiation>,
    },
    Sessions {
        filter: SessionFilter,
        reply: oneshot::Sender<Vec<SessionView>>,
    },
    Digests {
        users: BTreeSet<u64>,
        reply: oneshot::Sender<Vec<SessionDigest>>,
    },
    Action {
        user_id: u64,
        action: QosLiveAction,
        reply: oneshot::Sender<usize>,
    },
}

#[derive(Debug)]
pub struct RoomQos {
    policy: RoomPolicy,
    seeded: bool,
    premium_screens: BTreeMap<u64, RosterKey>,
    attestations: BTreeMap<(RosterKey, VoiceMediaSource), StreamAttestation>,
    tick: Option<TimerId>,
    step: Option<(TimerId, Instant)>,
    started: Instant,
    next_round_ms: u64,
    reported: BTreeMap<(Tier, u8), i64>,
    reported_ladder: BTreeMap<(Level, VoiceMediaSource, &'static str), i64>,
    metrics: Option<Arc<QosMetrics>>,
    dirty_all: bool,
    dirty_users: BTreeSet<u64>,
    screen_caps: BTreeMap<RosterKey, u32>,
}

impl Default for RoomQos {
    fn default() -> Self {
        Self {
            policy: RoomPolicy::default(),
            seeded: false,
            premium_screens: BTreeMap::new(),
            attestations: BTreeMap::new(),
            tick: None,
            step: None,
            started: Instant::now(),
            next_round_ms: 0,
            reported: BTreeMap::new(),
            reported_ladder: BTreeMap::new(),
            metrics: None,
            dirty_all: false,
            dirty_users: BTreeSet::new(),
            screen_caps: BTreeMap::new(),
        }
    }
}

impl Drop for RoomQos {
    fn drop(&mut self) {
        let Some(metrics) = &self.metrics else {
            return;
        };
        for ((tier, class), count) in std::mem::take(&mut self.reported) {
            metrics.session(tier.label(), class, -count);
        }
        for ((level, source, cause), count) in std::mem::take(&mut self.reported_ladder) {
            metrics.ladder_source(level.label(), source_label(source), cause, -count);
        }
    }
}

pub fn source_label(source: VoiceMediaSource) -> &'static str {
    source.wire_value()
}

fn strike_source(source: VoiceMediaSource) -> StrikeSource {
    match source {
        VoiceMediaSource::Camera => StrikeSource::Camera,
        VoiceMediaSource::Screen => StrikeSource::Screen,
    }
}

fn deny_bit(source: VoiceMediaSource) -> u8 {
    match source {
        VoiceMediaSource::Camera => Deny::CAMERA,
        VoiceMediaSource::Screen => Deny::SCREEN,
    }
}

fn wire_reason(reason: Reason) -> QosReason {
    QosReason::from_wire_value(reason.label()).expect("QoS reasons share their wire values")
}

fn max_resolution(limits: SourceLimits) -> MaxResolution {
    let width = limits.max_long_edge.clamp(1, 16_384);
    let height = limits.max_height().clamp(1, 16_384);
    MaxResolution::Fixed { width, height }
}

fn cause_label(cause: Option<Cause>) -> &'static str {
    cause.map_or("none", Cause::label)
}

fn reason_for(cause: Option<Cause>) -> Reason {
    match cause {
        Some(Cause::Load) => Reason::NodeBusy,
        Some(_) => Reason::OverLimit,
        None => Reason::Restored,
    }
}

impl Room {
    fn qos_node(&self) -> Arc<NodeQos> {
        Arc::clone(&self.deps.qos)
    }

    fn qos_now_ms(&self) -> u64 {
        u64::try_from(Instant::now().duration_since(self.qos.started).as_millis())
            .unwrap_or(u64::MAX)
    }

    pub(super) fn qos_mode(&self, key: &RosterKey) -> QosMode {
        let session = self
            .roster
            .get(key)
            .and_then(|peer| peer.qos.as_ref())
            .and_then(|qos| qos.policy.mode);
        self.deps.qos.effective_mode(self.qos.policy.mode, session)
    }

    pub(super) fn qos_negotiation(&self, key: &RosterKey) -> VoiceQosNegotiation {
        self.roster
            .get(key)
            .and_then(|peer| peer.qos.as_ref())
            .map_or(VoiceQosNegotiation::Legacy, PeerQos::negotiation)
    }

    pub(super) fn qos_frame(&self, key: &RosterKey, frame: ServerFrame) -> ServerFrame {
        let ServerFrame::Text {
            op: VoiceOpcode::Video,
            d,
        } = &frame
        else {
            return frame;
        };
        if self.qos_negotiation(key).is_negotiated() {
            return frame;
        }
        match d.downgraded(without_video_qos) {
            Some(d) => ServerFrame::Text {
                op: VoiceOpcode::Video,
                d,
            },
            None => frame,
        }
    }

    pub(super) fn qos_published(&mut self, key: &RosterKey, source: VoiceMediaSource) {
        if let Some(live) = self
            .roster
            .get_mut(key)
            .and_then(|peer| peer.qos.as_mut())
            .and_then(|qos| qos.sources.get_mut(&source))
        {
            live.keep_until_ms = None;
        }
        if source == VoiceMediaSource::Screen {
            let publishing = self.roster.get(key).is_some_and(|peer| {
                peer.published
                    .declared(VoiceMediaSource::Screen)
                    .and_then(|state| state.primary())
                    .is_some()
            });
            if publishing && !self.qos.premium_screens.contains_key(&key.user_id) {
                self.qos.premium_screens.insert(key.user_id, key.clone());
            }
        }
        self.qos.dirty_users.insert(key.user_id);
    }

    pub(super) fn qos_denied(&self, key: &RosterKey, source: VoiceMediaSource) -> bool {
        self.roster.get(key).is_some_and(|peer| match source {
            VoiceMediaSource::Camera => peer.entry.grant.deny.camera(),
            VoiceMediaSource::Screen => peer.entry.grant.deny.screen(),
        })
    }

    pub(super) async fn qos_settle(&mut self) {
        let all = std::mem::take(&mut self.qos.dirty_all);
        let mut users = std::mem::take(&mut self.roster.qos_dirty);
        users.append(&mut self.qos.dirty_users);
        if !all && users.is_empty() {
            return;
        }
        if self.qos.metrics.is_none() {
            self.qos.metrics = Some(self.deps.qos.metrics());
        }
        let dirty = if all {
            self.roster.keys()
        } else {
            users
                .iter()
                .flat_map(|user| self.roster.user_keys(*user))
                .cloned()
                .collect()
        };
        let keys: Vec<RosterKey> = dirty
            .into_iter()
            .filter(|key| self.roster.get(key).is_some_and(|peer| peer.qos.is_some()))
            .collect();
        for key in &keys {
            let uninitialized = self
                .roster
                .get(key)
                .and_then(|peer| peer.qos.as_ref())
                .is_some_and(|qos| !qos.initialized);
            if uninitialized {
                self.qos_initialize(key).await;
            }
        }
        self.qos.dirty_users.clear();
        let holders: Vec<(u64, RosterKey)> = self
            .qos
            .premium_screens
            .iter()
            .map(|(user, key)| (*user, key.clone()))
            .collect();
        for (user, holder) in holders {
            if !self.qos_publishes_screen(&holder) {
                self.qos.premium_screens.remove(&user);
            }
        }
        for key in &keys {
            if !self.qos.premium_screens.contains_key(&key.user_id)
                && self.qos_publishes_screen(key)
            {
                self.qos.premium_screens.insert(key.user_id, key.clone());
            }
        }
        for key in &keys {
            let reason = self.qos_close_ended_holds(key);
            self.qos_regrant(key, reason, true).await;
        }
        self.qos_actuate_room();
        let roster = &self.roster;
        self.qos
            .attestations
            .retain(|(publisher, _), _| roster.get(publisher).is_some());
        self.qos_reconcile_gauges();
        self.qos_arm();
    }

    fn qos_publishes_screen(&self, key: &RosterKey) -> bool {
        self.roster.get(key).is_some_and(|peer| {
            peer.published
                .declared(VoiceMediaSource::Screen)
                .and_then(|state| state.primary())
                .is_some()
        })
    }

    fn qos_close_ended_holds(&mut self, key: &RosterKey) -> Reason {
        let wall = self.deps.qos.now_ms();
        let Some(peer) = self.roster.get_mut(key) else {
            return Reason::Entitlement;
        };
        let published = &peer.published;
        let Some(qos) = peer.qos.as_mut() else {
            return Reason::Entitlement;
        };
        for (source, live) in &mut qos.sources {
            let publishing = published
                .declared(*source)
                .and_then(|state| state.primary())
                .is_some();
            if !live.running(publishing, wall) {
                live.hold = None;
                live.keep_until_ms = None;
            }
        }
        qos.cause.take().unwrap_or(Reason::Entitlement)
    }

    fn qos_lower(&mut self, key: &RosterKey, before: &PolicyFields, lowering: Lowering) {
        let wall = self.deps.qos.now_ms();
        let Some(peer) = self.roster.get_mut(key) else {
            return;
        };
        let published = &peer.published;
        let Some(qos) = peer.qos.as_mut() else {
            return;
        };
        let fields = qos.policy.fields;
        let mut capped = false;
        for (source, live) in &mut qos.sources {
            let granted = policy_source(&fields, *source);
            let previous = policy_source(before, *source);
            let held = live
                .hold
                .filter(|hold| !hold.ended(wall))
                .map_or(previous, |hold| hold.holding(previous));
            let publishing = published
                .declared(*source)
                .and_then(|state| state.primary())
                .is_some();
            let denied = fields.deny.0 & deny_bit(*source) != 0;
            let bound = match lowering {
                _ if !live.running(publishing, wall) || denied => None,
                Lowering::Entitlement => Some(SourceLimits::UNBOUNDED),
                Lowering::Capped(caps) => Some(cap_source(&caps, *source)),
                Lowering::Immediate => None,
            };
            if let Lowering::Capped(caps) = lowering {
                let cap = cap_source(&caps, *source);
                capped |= granted.lowered_from(held) && held.rose_from(held.min(cap));
            }
            live.hold = EntitlementHold::next(live.hold, previous, granted, bound, wall);
        }
        qos.cause = Some(if capped || qos.cause == Some(Reason::Staff) {
            Reason::Staff
        } else {
            Reason::Entitlement
        });
    }

    fn qos_expire_holds(&mut self, key: &RosterKey, wall: u64) -> bool {
        let Some(peer) = self.roster.get_mut(key) else {
            return false;
        };
        let published = &peer.published;
        let Some(qos) = peer.qos.as_mut() else {
            return false;
        };
        let mut expired = false;
        for (source, live) in &mut qos.sources {
            let publishing = published
                .declared(*source)
                .and_then(|state| state.primary())
                .is_some();
            let unclaimed = live.hold.is_some() && !live.running(publishing, wall);
            if live.hold.is_some_and(|hold| hold.ended(wall)) || unclaimed {
                live.hold = None;
                expired = true;
            }
            if live.keep_until_ms.is_some_and(|until| until <= wall) {
                live.keep_until_ms = None;
            }
        }
        expired
    }

    fn qos_cap_holds(&mut self, key: &RosterKey, caps: &CapBounds) -> bool {
        let wall = self.deps.qos.now_ms();
        let Some(qos) = self.roster.get_mut(key).and_then(|peer| peer.qos.as_mut()) else {
            return false;
        };
        let fields = qos.policy.fields;
        let mut capped = false;
        for (source, live) in &mut qos.sources {
            let Some(hold) = live.hold.filter(|hold| !hold.ended(wall)) else {
                continue;
            };
            let next = hold.capped(policy_source(&fields, *source), cap_source(caps, *source));
            if next != Some(hold) {
                live.hold = next;
                capped = true;
            }
        }
        if capped {
            qos.cause = Some(Reason::Staff);
        }
        capped
    }

    async fn qos_initialize(&mut self, key: &RosterKey) {
        let node = self.qos_node();
        let wall = self.deps.qos.now_ms();
        let now_secs = crate::auth::unix_now();
        let room = self.id.0.clone();
        let (seed, pending) = {
            let Some(qos) = self.roster.get_mut(key).and_then(|peer| peer.qos.as_mut()) else {
                return;
            };
            qos.initialized = true;
            let keep_until = wall.saturating_add(ENTITLEMENT_HOLD_KEEP_MS);
            let fields = qos.policy.fields;
            for (source, live) in &mut qos.sources {
                live.keep_until_ms = live.keep_until_ms.map(|until| until.min(keep_until));
                if live.hold.is_some_and(|hold| hold.ended(wall)) {
                    live.hold = None;
                    live.keep_until_ms = None;
                    live.limits = policy_source(&fields, *source);
                }
            }
            (
                qos.room_seed.take(),
                node.pending_for(&room, key.user_id, &key.connection_id, now_secs),
            )
        };
        if let Some(seed) = seed
            && !self.qos.seeded
        {
            self.qos.policy = seed;
            self.qos.seeded = true;
            node.metrics().policy_apply("room", "claim", "applied");
        }
        if let Some(pending) = pending {
            self.qos_apply_claim(key, &pending, "pending", Lowering::Immediate)
                .await;
        }
    }

    fn qos_reconcile_gauges(&mut self) {
        let Some(metrics) = self.qos.metrics.clone() else {
            return;
        };
        let mut sessions: BTreeMap<(Tier, u8), i64> = BTreeMap::new();
        let mut ladder: BTreeMap<(Level, VoiceMediaSource, &'static str), i64> = BTreeMap::new();
        for peer in self.roster.peers() {
            let Some(qos) = peer.qos.as_ref() else {
                continue;
            };
            *sessions
                .entry((qos.policy.tier, qos.policy.fields.class))
                .or_default() += 1;
            for (source, live) in &qos.sources {
                *ladder
                    .entry((
                        live.ladder.level(),
                        *source,
                        cause_label(live.ladder.cause()),
                    ))
                    .or_default() += 1;
            }
        }
        for key in self
            .qos
            .reported
            .keys()
            .chain(sessions.keys())
            .copied()
            .collect::<BTreeSet<_>>()
        {
            let before = self.qos.reported.get(&key).copied().unwrap_or(0);
            let after = sessions.get(&key).copied().unwrap_or(0);
            if before != after {
                metrics.session(key.0.label(), key.1, after - before);
            }
        }
        for key in self
            .qos
            .reported_ladder
            .keys()
            .chain(ladder.keys())
            .copied()
            .collect::<BTreeSet<_>>()
        {
            let before = self.qos.reported_ladder.get(&key).copied().unwrap_or(0);
            let after = ladder.get(&key).copied().unwrap_or(0);
            if before != after {
                metrics.ladder_source(key.0.label(), source_label(key.1), key.2, after - before);
            }
        }
        self.qos.reported = sessions;
        self.qos.reported_ladder = ladder;
    }

    fn qos_arm(&mut self) {
        let active = self.roster.peers().any(|peer| {
            peer.qos.is_some()
                && (peer.published.declared(VoiceMediaSource::Camera).is_some()
                    || peer.published.declared(VoiceMediaSource::Screen).is_some())
        });
        let mode = self.deps.qos.ceiling_mode();
        if active && mode != QosMode::Off && self.qos.tick.is_none() {
            let window = Duration::from_millis(self.deps.qos.ladder().window_ms);
            self.qos.tick = Some(self.timers.arm(Instant::now() + window, TimerKind::QosTick));
        }
        let wall = self.deps.qos.now_ms();
        let now = self.qos_now_ms();
        let next = self
            .roster
            .peers()
            .filter_map(|peer| peer.qos.as_ref())
            .flat_map(|qos| {
                qos.policy
                    .next_step_ms()
                    .into_iter()
                    .chain(qos.policy.valid_until_ms)
                    .chain(
                        qos.blocks
                            .iter()
                            .flatten()
                            .copied()
                            .filter(|until| *until > wall),
                    )
                    .chain(qos.resend_at_ms.map(|ms| wall + ms.saturating_sub(now)))
                    .chain(
                        qos.sources
                            .values()
                            .filter_map(|live| live.hold.map(|hold| hold.until_ms)),
                    )
                    .chain(
                        qos.sources
                            .values()
                            .filter(|live| live.hold.is_some())
                            .filter_map(|live| live.keep_until_ms),
                    )
            })
            .min();
        let Some(next) = next else {
            if let Some((timer, _)) = self.qos.step.take() {
                self.timers.cancel(Some(timer));
            }
            return;
        };
        let at = Instant::now() + Duration::from_millis(next.saturating_sub(wall));
        if self.qos.step.is_some_and(|(_, armed)| armed <= at) {
            return;
        }
        if let Some((timer, _)) = self.qos.step.take() {
            self.timers.cancel(Some(timer));
        }
        self.qos.step = Some((self.timers.arm(at, TimerKind::QosStep), at));
    }

    pub(super) async fn qos_steps_due(&mut self, timer: TimerId) {
        if self.qos.step.is_none_or(|(armed, _)| armed != timer) {
            return;
        }
        self.qos.step = None;
        let wall = self.deps.qos.now_ms();
        let now = self.qos_now_ms();
        let bounds = self.deps.qos.source_bounds();
        let metrics = self.deps.qos.metrics();
        for key in self.roster.keys() {
            let lifted = self.qos_mode(&key).applies_grants()
                && self.roster.get(&key).is_some_and(|peer| {
                    peer.entry.grant.deny.0 & !self.qos_effective_deny(&key).0 != 0
                });
            let (stepped, resend, before) = {
                let Some(qos) = self.roster.get_mut(&key).and_then(|peer| peer.qos.as_mut()) else {
                    continue;
                };
                let before = qos.policy.fields;
                let stepped = match &qos.claim {
                    Some(claim) if claim.u != 0 && claim.u <= wall => {
                        let (advanced, mut policy) =
                            SessionPolicy::advanced(claim, wall, &qos.base, &bounds);
                        let fired = claim.st.len() - advanced.st.len();
                        policy.origin = qos.policy.origin;
                        for live in qos.sources.values_mut() {
                            live.ladder.set_class(policy.fields.class);
                        }
                        let expired = advanced.u == 0;
                        qos.policy = policy;
                        qos.claim = Some(advanced);
                        for _ in 0..fired {
                            metrics.policy_apply("session", "step", "applied");
                        }
                        if expired {
                            metrics.policy_apply("session", "expiry", "applied");
                        }
                        fired
                    }
                    _ => 0,
                };
                let resend = qos.resend_at_ms.is_some_and(|at| at <= now);
                if resend {
                    qos.resend_at_ms = None;
                }
                (stepped, resend, before)
            };
            if stepped > 0 {
                self.qos_lower(&key, &before, Lowering::Entitlement);
            }
            let released = self.qos_expire_holds(&key, wall);
            if stepped > 0 || lifted || released {
                self.qos.dirty_users.insert(key.user_id);
            } else if resend {
                self.qos_send_limits(&key, Reason::Entitlement, 0);
            }
        }
        self.qos_arm();
    }

    pub(super) async fn qos_command(&mut self, command: QosCommand) {
        match command {
            QosCommand::Apply {
                user_id,
                connection_id,
                claim,
                caps,
                reply,
            } => {
                let keys: Vec<RosterKey> = self
                    .roster
                    .keys()
                    .into_iter()
                    .filter(|key| {
                        key.user_id == user_id
                            && connection_id
                                .as_deref()
                                .is_none_or(|connection| connection == key.connection_id)
                    })
                    .collect();
                let mut digests = Vec::new();
                for key in keys {
                    if self.roster.get(&key).is_some_and(|peer| peer.qos.is_some()) {
                        let lowering = caps.map_or(Lowering::Immediate, Lowering::Capped);
                        self.qos_apply_claim(&key, &claim, "control", lowering)
                            .await;
                        if let Some(qos) = self.roster.get(&key).and_then(|peer| peer.qos.as_ref())
                        {
                            digests.push(qos.policy.digest);
                        }
                        if self.span.as_ref().is_some_and(|span| !span.is_satellite()) {
                            self.mig_qos_peer(&key.connection_id, claim.to_value().to_string());
                        }
                    }
                }
                digests.extend(self.span_qos(user_id, connection_id.as_deref(), &claim));
                let _ = reply.send(digests);
            }
            QosCommand::SetRoom { policy, reply } => {
                let applied = policy.version >= self.qos.policy.version;
                if applied {
                    self.qos.policy = policy;
                    self.qos.seeded = true;
                    self.qos.dirty_all = true;
                }
                self.deps.qos.metrics().policy_apply(
                    "room",
                    "control",
                    if applied { "applied" } else { "older" },
                );
                let _ = reply.send(applied);
            }
            QosCommand::Refresh => self.qos.dirty_all = true,
            QosCommand::Ack { key, owner, ack } => {
                if self.owns(&key, owner) {
                    self.qos_ack(&key, &ack);
                }
            }
            QosCommand::Report { key, owner, report } => {
                if self.owns(&key, owner) {
                    self.qos_report(&key, &report);
                    self.receive_report(&key, report.budget).await;
                }
            }
            QosCommand::Resumed { key, claim, reply } => {
                if let Some(claim) = claim {
                    self.qos_apply_claim(&key, &claim, "resume", Lowering::Immediate)
                        .await;
                }
                let _ = reply.send(self.qos_negotiation(&key));
            }
            QosCommand::Sessions { filter, reply } => {
                let _ = reply.send(self.qos_sessions(&filter));
            }
            QosCommand::Digests { users, reply } => {
                let _ = reply.send(self.qos_digests(&users));
            }
            QosCommand::Action {
                user_id,
                action,
                reply,
            } => {
                let _ = reply.send(self.qos_action(user_id, action).await);
            }
        }
    }

    pub(super) async fn qos_apply_claim(
        &mut self,
        key: &RosterKey,
        claim: &QosClaim,
        origin: &'static str,
        lowering: Lowering,
    ) {
        let metrics = self.deps.qos.metrics();
        let bounds = self.deps.qos.source_bounds();
        let wall = self.deps.qos.now_ms();
        let (outcome, before) = {
            let Some(qos) = self.roster.get_mut(key).and_then(|peer| peer.qos.as_mut()) else {
                metrics.policy_apply("session", origin, "unmatched");
                return;
            };
            let before = qos.policy.fields;
            let (advanced, mut policy) = SessionPolicy::advanced(claim, wall, &qos.base, &bounds);
            policy.origin = if origin == "control" {
                Origin::Control
            } else {
                Origin::Claim
            };
            let outcome = if policy.version < qos.policy.version {
                "older"
            } else if policy.same_content(&qos.policy) {
                "same"
            } else {
                for live in qos.sources.values_mut() {
                    live.ladder.set_class(policy.fields.class);
                }
                qos.policy = policy;
                qos.claim = Some(advanced);
                "applied"
            };
            (outcome, before)
        };
        metrics.policy_apply("session", origin, outcome);
        if outcome != "older"
            && let Lowering::Capped(caps) = lowering
            && let Some(qos) = self.roster.get_mut(key).and_then(|peer| peer.qos.as_mut())
        {
            qos.capped = caps.binds(&qos.policy.fields);
        }
        match (outcome, lowering) {
            ("applied", _) => {
                self.qos_lower(key, &before, lowering);
                self.qos.dirty_users.insert(key.user_id);
            }
            ("same", Lowering::Capped(caps)) if self.qos_cap_holds(key, &caps) => {
                self.qos.dirty_users.insert(key.user_id);
            }
            _ => {}
        }
    }

    pub(super) async fn qos_keep(
        &mut self,
        key: &RosterKey,
        adopted: &fluxer_voice_protocol::link::snapshot::PeerQos,
    ) {
        let Some(claim) = serde_json::from_str::<serde_json::Value>(&adopted.claim)
            .ok()
            .and_then(|value| QosClaim::from_value(&value).ok())
        else {
            return;
        };
        let newer = self
            .roster
            .get(key)
            .and_then(|peer| peer.qos.as_ref())
            .is_some_and(|qos| {
                qos.claim
                    .as_ref()
                    .is_none_or(|current| current.ver < claim.ver)
            });
        if newer {
            self.qos_apply_claim(key, &claim, "control", Lowering::Immediate)
                .await;
        }
    }

    fn qos_live_limits(&self, key: &RosterKey) -> BTreeMap<VoiceMediaSource, SourceLimits> {
        let mut limits = BTreeMap::new();
        let Some(peer) = self.roster.get(key) else {
            return limits;
        };
        let Some(qos) = peer.qos.as_ref() else {
            return limits;
        };
        let standard = self.deps.qos.standard_screen();
        let wall = self.deps.qos.now_ms();
        for (source, live) in &qos.sources {
            let granted = policy_source(&qos.policy.fields, *source);
            let mut source_limits = live
                .hold
                .filter(|hold| !hold.ended(wall))
                .map_or(granted, |hold| hold.holding(granted));
            if *source == VoiceMediaSource::Screen
                && self
                    .qos
                    .premium_screens
                    .get(&key.user_id)
                    .is_some_and(|holder| holder != key)
            {
                source_limits = standard_screen_limits(source_limits, standard);
            }
            if live.opaque && qos.policy.trust == Trust::VerifiedRequired {
                source_limits = standard_screen_limits(source_limits, standard);
            }
            if *source == VoiceMediaSource::Screen
                && let Some(cap) = self.qos.screen_caps.get(key)
            {
                source_limits.max_bitrate_bps = source_limits.max_bitrate_bps.min(u64::from(*cap));
            }
            if *source == VoiceMediaSource::Camera {
                let cap = source_limits.max_bitrate_bps;
                let others: u64 = self
                    .roster
                    .of_user(key.user_id)
                    .take_while(|(other, _)| *other < key)
                    .map(|(_, other)| other)
                    .filter(|other| {
                        other
                            .published
                            .declared(VoiceMediaSource::Camera)
                            .and_then(|state| state.primary())
                            .is_some()
                    })
                    .filter_map(|other| other.qos.as_ref())
                    .filter_map(|other| other.sources.get(&VoiceMediaSource::Camera))
                    .map(|other| other.limits.max_bitrate_bps)
                    .sum();
                source_limits.max_bitrate_bps = camera_allowance_bps(cap, others);
                if let Some(ceiling) = self.qos.policy.video_ceiling_bps {
                    source_limits.max_bitrate_bps = source_limits.max_bitrate_bps.min(ceiling);
                }
            }
            limits.insert(*source, source_limits);
        }
        limits
    }

    fn qos_effective_deny(&self, key: &RosterKey) -> Deny {
        let Some(qos) = self.roster.get(key).and_then(|peer| peer.qos.as_ref()) else {
            return Deny::default();
        };
        let now = self.deps.qos.now_ms();
        let blocked = [VoiceMediaSource::Camera, VoiceMediaSource::Screen]
            .into_iter()
            .filter(|source| qos.blocks[block_slot(*source)].is_some_and(|until| until > now))
            .fold(0, |bits, source| bits | deny_bit(source));
        qos.policy.fields.deny.union(Deny::new(blocked))
    }

    fn qos_granted_deny(&self, key: &RosterKey) -> Deny {
        if self.qos_mode(key).applies_grants() {
            self.qos_effective_deny(key)
        } else {
            Deny::default()
        }
    }

    fn qos_refresh_blocks(&mut self, key: &RosterKey) {
        let node = self.qos_node();
        let blocks = node.blocks(key.user_id, &self.id.0, node.now_ms());
        if let Some(qos) = self.roster.get_mut(key).and_then(|peer| peer.qos.as_mut()) {
            qos.blocks = [blocks.camera, blocks.screen];
        }
    }

    pub(super) async fn qos_regrant(&mut self, key: &RosterKey, reason: Reason, inform: bool) {
        self.qos_refresh_blocks(key);
        let mode = self.qos_mode(key);
        self.qos_actuate_contention(key, mode);
        let live = self.qos_live_limits(key);
        let now = self.qos_now_ms();
        let timings = self.deps.qos.ladder();
        let mut raised = Vec::new();
        let mut lowered = Vec::new();
        let mut resets = Vec::new();
        let mut grace_ms = 0;
        let enforcing;
        let flipped;
        {
            let standard_bps = u64::from(self.deps.qos.standard_screen().bitrate_bps);
            let Some(qos) = self.roster.get_mut(key).and_then(|peer| peer.qos.as_mut()) else {
                return;
            };
            enforcing = mode.applies_grants() && qos.policy.origin != Origin::MediaCaps;
            flipped = qos.enforcing != enforcing;
            qos.enforcing = enforcing;
            if flipped && enforcing {
                for source_live in qos.sources.values_mut() {
                    let told = source_live.told;
                    source_live.ladder.enforced(now, &timings);
                    source_live.previous = source_live.limits.lowered_from(told).then_some(told);
                    grace_ms = grace_ms.max(source_live.ladder.grace_ms(&timings));
                }
            }
            for (source, limits) in &live {
                let Some(source_live) = qos.sources.get_mut(source) else {
                    continue;
                };
                source_live.premium =
                    *source == VoiceMediaSource::Screen && limits.max_bitrate_bps > standard_bps;
                let before = source_live.limits;
                if before == *limits {
                    continue;
                }
                let rose = limits.rose_from(before);
                let fell = limits.lowered_from(before);
                let policed = source_live.policed();
                let prior = source_live
                    .previous
                    .filter(|_| source_live.ladder.in_grace(now));
                source_live.previous = if fell {
                    Some(prior.map_or(policed, |prior| prior.max(policed)))
                } else {
                    prior
                };
                source_live.limits = *limits;
                if let Some(transition) =
                    source_live.ladder.policy_changed(now, rose, fell, &timings)
                {
                    resets.push((*source, transition));
                }
                if fell {
                    grace_ms = grace_ms.max(source_live.ladder.grace_ms(&timings));
                    lowered.push(*source);
                } else if rose {
                    raised.push(*source);
                }
                source_live.informed_ms = Some(now);
            }
        }
        for (source, transition) in resets {
            self.qos_transition(key, source, transition, Window::default())
                .await;
        }
        for source in live.keys() {
            self.qos_release(key, *source, |level| !mode.applies(level))
                .await;
        }
        let deny = self.qos_granted_deny(key);
        if flipped {
            let flip_grace_ms = if enforcing { grace_ms } else { 0 };
            for source in live.keys() {
                self.qos_actuate_grants(key, *source, flip_grace_ms);
            }
            if inform {
                self.qos_send_limits(key, reason, flip_grace_ms);
            }
        } else if enforcing {
            for source in &raised {
                self.qos_actuate_grants(key, *source, 0);
            }
        }
        {
            let previous = self
                .roster
                .get(key)
                .map_or(Deny::default(), |peer| peer.entry.grant.deny);
            let newly_denied = Deny::new(deny.0 & !previous.0);
            if newly_denied.screen() {
                self.qos_end_screen(key);
            }
            self.set_deny(key, deny).await;
        }
        if enforcing || flipped {
            self.qos_actuate_session(key, deny, enforcing, &timings);
        }
        let changed = !raised.is_empty() || !lowered.is_empty();
        let mut actuated = Vec::new();
        if inform && changed && enforcing && !flipped {
            let reason = if lowered.is_empty() {
                Reason::Restored
            } else {
                reason
            };
            actuated = self.qos_send_limits(key, reason, grace_ms);
        }
        if enforcing && !flipped {
            for source in lowered.iter().filter(|source| !actuated.contains(source)) {
                self.qos_actuate_grants(key, *source, grace_ms);
            }
        }
    }

    fn qos_actuate_grants(&self, key: &RosterKey, source: VoiceMediaSource, grace_ms: u64) {
        let Some(peer) = self.roster.get(key) else {
            return;
        };
        let Some(qos) = peer.qos.as_ref() else {
            return;
        };
        let Some(live) = qos.sources.get(&source) else {
            return;
        };
        let (max_long_edge, layers) = if qos.enforcing {
            let policed = live.policed();
            (
                policed.max_long_edge,
                layer_grants(qos, &peer.media.layers, source, policed),
            )
        } else {
            let Some((told, layers)) = qos.enforced(&peer.media.layers, source) else {
                return;
            };
            (told.max_long_edge, layers)
        };
        let previous = live
            .previous
            .filter(|_| qos.enforcing)
            .map(|previous| layer_grants(qos, &peer.media.layers, source, previous))
            .unwrap_or_default();
        self.deps.qos.actuator().apply(
            self.channel_id,
            key.user_id,
            &key.connection_id,
            QosAction::SetGrants {
                source,
                layers,
                previous,
                max_long_edge,
                grace_ms,
            },
        );
    }

    fn qos_actuate_session(
        &self,
        key: &RosterKey,
        deny: Deny,
        enforcing: bool,
        timings: &LadderTimings,
    ) {
        let Some(qos) = self.roster.get(key).and_then(|peer| peer.qos.as_ref()) else {
            return;
        };
        let action = if enforcing {
            let class = qos.policy.fields.class.min(CLASS_MAX);
            let audio = qos.policy.fields.audio;
            QosAction::SetSession {
                class,
                deny: deny.0,
                mic_bps: audio.mic_max_bitrate_bps.unwrap_or(0),
                screen_audio_bps: audio.screen_audio_max_bitrate_bps.unwrap_or(0),
                grace_ms: timings.grace_camera_ms
                    * u64::from(CLASS_GRACE_PERMILLE[usize::from(class)])
                    / 1_000,
            }
        } else {
            QosAction::SetSession {
                class: 0,
                deny: 0,
                mic_bps: 0,
                screen_audio_bps: 0,
                grace_ms: 0,
            }
        };
        self.qos_act(key, action);
    }

    pub(super) fn qos_reclass(&self, key: &RosterKey) {
        let mode = self.qos_mode(key);
        self.qos_actuate_contention(key, mode);
    }

    fn qos_actuate_contention(&self, key: &RosterKey, mode: QosMode) {
        let Some(qos) = self.roster.get(key).and_then(|peer| peer.qos.as_ref()) else {
            return;
        };
        self.qos_act(
            key,
            QosAction::SetContention {
                class: self
                    .stage_class(key, qos.policy.fields.class)
                    .min(CLASS_MAX),
                mode,
                egress_max_bps: qos.policy.fields.egress_max_bps,
            },
        );
    }

    fn qos_actuate_room(&self) {
        let policy = self.qos.policy;
        self.deps.qos.actuator().apply_room(
            self.channel_id,
            RoomContention {
                mode: self.deps.qos.effective_mode(policy.mode, None),
                video_ceiling_bps: policy.video_ceiling_bps,
                egress_budget_bps: policy.egress_budget_bps,
                ingress_budget_bps: policy.ingress_budget_bps,
            },
        );
    }

    fn qos_cap_publisher_layers(&mut self, key: &RosterKey, source: VoiceMediaSource, shed: u8) {
        let cap = (shed > 0)
            .then(|| {
                let peer = self.roster.get(key)?;
                let mut qualities: Vec<u8> = peer
                    .media
                    .layers
                    .iter()
                    .filter(|layer| layer.source == source)
                    .map(|layer| layer.quality)
                    .collect();
                qualities.sort_unstable_by(|left, right| right.cmp(left));
                qualities
                    .get(usize::from(shed))
                    .or(qualities.last())
                    .copied()
            })
            .flatten();
        self.set_publisher_layer_cap(key, source, cap);
    }

    fn qos_act(&self, key: &RosterKey, action: QosAction) {
        self.deps
            .qos
            .actuator()
            .apply(self.channel_id, key.user_id, &key.connection_id, action);
    }

    pub(super) fn qos_send_limits(
        &mut self,
        key: &RosterKey,
        reason: Reason,
        grace_ms: u64,
    ) -> Vec<VoiceMediaSource> {
        let mode = self.qos_mode(key);
        let now = self.qos_now_ms();
        let timings = self.deps.qos.ladder();
        let dwell = timings.limits_dwell_ms;
        let camera_paused = if self
            .roster
            .get(key)
            .is_some_and(|peer| self.receive.camera_paused(key, peer.entry.generation))
        {
            Deny::CAMERA
        } else {
            0
        };
        let deny = self.roster.get(key).map_or(Deny::default(), |peer| {
            peer.entry
                .grant
                .publish_deny()
                .union(Deny::new(camera_paused))
        });
        let direct_exempt = self.direct_exempt(key);
        let Some(peer) = self.roster.get_mut(key) else {
            return Vec::new();
        };
        let layers = peer.media.layers.clone();
        let Some(qos) = peer.qos.as_mut() else {
            return Vec::new();
        };
        if qos.negotiated.is_none() {
            return Vec::new();
        }
        let reason = match reason {
            Reason::Restored | Reason::Entitlement if qos.capped => Reason::Staff,
            reason => reason,
        };
        let mut grace_ms = grace_ms;
        let mut sources = Vec::new();
        let mut relimited = Vec::new();
        let mut resend_at = None;
        let relimits: Vec<(VoiceMediaSource, SourceLimits)> = qos
            .sources
            .keys()
            .filter_map(|source| {
                qos.enforced(&layers, *source)
                    .map(|(limits, _)| (*source, limits))
            })
            .collect();
        for (source, mut limits) in relimits {
            let live = qos.sources.get_mut(&source).expect("the source is present");
            match live.sent {
                Some(sent) if sent.differs(limits) && now.saturating_sub(sent.at_ms) < dwell => {
                    sent.hold(&mut limits);
                    let due = sent.at_ms + dwell;
                    resend_at = Some(resend_at.map_or(due, |at: u64| at.min(due)));
                }
                Some(sent) if sent.differs(limits) => {
                    let next = SentCaps::of(limits, now);
                    if sent.lowered_to(next) {
                        let policed = live.policed();
                        live.previous = Some(
                            live.previous
                                .filter(|_| live.ladder.in_grace(now))
                                .map_or(policed, |previous| previous.max(policed)),
                        );
                        live.ladder.policy_changed(now, false, true, &timings);
                        grace_ms = grace_ms.max(live.ladder.grace_ms(&timings));
                        relimited.push(source);
                    }
                    live.sent = Some(next);
                }
                Some(_) => {}
                None => live.sent = Some(SentCaps::of(limits, now)),
            }
            let shed = live.enacted.shed;
            let source_active = deny.0 & deny_bit(source) == 0 && !live.enacted.pause;
            let grants = if qos.enforcing {
                layer_grants(qos, &layers, source, limits)
            } else {
                qos.enforced(&layers, source)
                    .map(|(_, grants)| grants)
                    .unwrap_or_default()
            };
            let assigned: Vec<_> = layers
                .iter()
                .filter(|layer| layer.source == source)
                .collect();
            if assigned.is_empty() {
                continue;
            }
            let active_count = grants.len().saturating_sub(usize::from(shed));
            let mut kept = 0;
            let mut wire_layers = Vec::new();
            let mut ordered: Vec<_> = assigned.clone();
            ordered.sort_by_key(|layer| layer.quality);
            for layer in ordered {
                let grant = grants.iter().find(|grant| grant.ssrc == layer.ssrc);
                let active = grant.is_some() && source_active && kept < active_count;
                if grant.is_some() {
                    kept += 1;
                }
                wire_layers.push(MediaLimitsLayer {
                    rid: layer.rid.clone(),
                    ssrc: layer.ssrc,
                    max_bitrate: grant
                        .map_or(VIDEO_LAYER_FLOOR_BPS, |grant| grant.max_bitrate_bps.max(1)),
                    max_framerate: grant.map_or(limits.max_framerate.max(1), |grant| {
                        grant.max_framerate.max(1)
                    }),
                    max_resolution: max_resolution(limits),
                    max_pixels: limits
                        .max_pixels
                        .clamp(1, fluxer_voice_protocol::qos::VOICE_QOS_PIXELS_MAX),
                    active,
                });
            }
            let top = wire_layers
                .last()
                .map(|layer| layer.ssrc)
                .expect("a source with assigned layers has a top layer");
            sources.push(MediaLimitsSource {
                source,
                ssrc: top,
                degradation: QosDegradation::for_source(source),
                active: source_active,
                layers: wire_layers,
            });
        }
        if let Some(at) = resend_at {
            qos.resend_at_ms = Some(qos.resend_at_ms.map_or(at, |due| due.min(at)));
        }
        qos.revision += 1;
        let enforcing = qos.enforcing;
        let attest = (!qos.attesting.is_empty() && !direct_exempt).then(|| MediaLimitsAttest {
            ssrcs: qos.attesting.iter().copied().collect(),
            interval_ms: VOICE_MEDIA_LIMITS_ATTEST_INTERVAL_MS_DEFAULT,
        });
        let limits = MediaLimits {
            revision: qos.revision,
            reason: wire_reason(reason),
            mode: mode.to_protocol(),
            grace_ms: u32::try_from(grace_ms)
                .unwrap_or(u32::MAX)
                .min(fluxer_voice_protocol::qos::VOICE_MEDIA_LIMITS_GRACE_MS_MAX),
            sources,
            audio: MediaLimitsAudio {
                mic_max_bitrate: qos.policy.fields.audio.mic_max_bitrate_bps.unwrap_or(0),
                screen_audio_max_bitrate: qos
                    .policy
                    .fields
                    .audio
                    .screen_audio_max_bitrate_bps
                    .unwrap_or(0),
            },
            attest,
        };
        if limits.validate().is_err() {
            tracing::error!(
                event = "voice_qos_media_limits_invalid",
                room = self.id.0.as_str(),
                "voice qos built media limits the protocol refuses"
            );
            return Vec::new();
        }
        self.deliver_to(key, VoiceOpcode::MediaLimits, limits.to_value());
        if !enforcing {
            return Vec::new();
        }
        for source in &relimited {
            self.qos_actuate_grants(key, *source, grace_ms);
        }
        relimited
    }

    fn qos_ack(&mut self, key: &RosterKey, ack: &MediaLimitsAck) {
        let now = self.qos_now_ms();
        let timings = self.deps.qos.ladder();
        let metrics = self.deps.qos.metrics();
        let Some(qos) = self.roster.get_mut(key).and_then(|peer| peer.qos.as_mut()) else {
            return;
        };
        let admitted = qos.acks.admit(
            TelemetryCap::room(VOICE_MEDIA_LIMITS_ACKS_PER_SECOND_MAX),
            Instant::now(),
        );
        if admitted == Admission::Limited || ack.revision != qos.revision {
            return;
        }
        let client_class = qos.client_class;
        for (source, live) in &mut qos.sources {
            live.ladder.acked(now, &timings);
            if ack.applied
                && let Some(informed) = live.informed_ms.take()
            {
                metrics.compliance(
                    client_class,
                    source_label(*source),
                    now.saturating_sub(informed) as f64 / 1_000.0,
                );
            }
        }
    }

    fn qos_report(&mut self, key: &RosterKey, report: &MediaReceiveReport) {
        let metrics = self.deps.qos.metrics();
        if self.direct_exempt(key) {
            return;
        }
        let Some(qos) = self.roster.get_mut(key).and_then(|peer| peer.qos.as_mut()) else {
            return;
        };
        let admitted = qos.reports.admit(
            TelemetryCap::room(RECEIVE_REPORTS_PER_SECOND_MAX),
            Instant::now(),
        );
        if admitted == Admission::Limited {
            metrics.attestation("unsolicited");
            return;
        }
        for entry in &report.reports {
            let roster = &self.roster;
            let accepted = self
                .qos
                .attestations
                .iter_mut()
                .find(|((publisher, source), _)| {
                    roster.get(publisher).is_some_and(|peer| {
                        peer.media
                            .layers
                            .iter()
                            .any(|layer| layer.source == *source && layer.ssrc == entry.ssrc)
                    })
                })
                .is_some_and(|(_, attestation)| {
                    attestation.report(
                        key.user_id,
                        &key.connection_id,
                        Report {
                            decoded_width: entry.decoded_width,
                            decoded_height: entry.decoded_height,
                            decoded_fps: entry.decoded_fps,
                            frames_dropped: entry.frames_dropped,
                        },
                    )
                });
            metrics.attestation(if accepted { "accepted" } else { "unsolicited" });
        }
    }

    fn qos_digests(&self, users: &BTreeSet<u64>) -> Vec<SessionDigest> {
        users
            .iter()
            .flat_map(|user_id| self.roster.of_user(*user_id))
            .filter_map(|(key, peer)| {
                peer.qos.as_ref().map(|qos| SessionDigest {
                    user_id: key.user_id,
                    connection_id: key.connection_id.clone(),
                    digest: qos.policy.digest,
                })
            })
            .collect()
    }

    fn qos_sessions(&mut self, filter: &SessionFilter) -> Vec<SessionView> {
        let node = self.qos_node();
        let wall = node.now_ms();
        let now = self.qos_now_ms();
        let mut keys: Vec<(String, RosterKey)> = self
            .roster
            .keys()
            .into_iter()
            .filter(|key| filter.user_id.is_none_or(|user| user == key.user_id))
            .map(|key| (key.user_id.to_string(), key))
            .filter(|(user, key)| {
                filter
                    .after
                    .as_ref()
                    .is_none_or(|(after_user, after_conn)| {
                        (user.as_str(), key.connection_id.as_str())
                            > (after_user.as_str(), after_conn.as_str())
                    })
            })
            .collect();
        keys.sort_by(|(left_user, left), (right_user, right)| {
            (left_user, &left.connection_id).cmp(&(right_user, &right.connection_id))
        });
        let mut views = Vec::new();
        for (_, key) in keys {
            if filter.limit.is_some_and(|limit| views.len() >= limit) {
                break;
            }
            let mode = self.qos_mode(&key);
            let deny = self
                .roster
                .get(&key)
                .map_or(Deny::default(), |peer| peer.entry.grant.deny);
            let samples: BTreeMap<VoiceMediaSource, SourceSample> = VoiceMediaSource::ALL
                .iter()
                .filter_map(|source| {
                    node.actuator()
                        .sample(self.channel_id, key.user_id, &key.connection_id, *source)
                        .map(|sample| (*source, sample))
                })
                .collect();
            let room = self.id.0.clone();
            let stream_room = self.id.is_stream();
            let Some(peer) = self.roster.get_mut(&key) else {
                continue;
            };
            let watching = usize::from(stream_room && !peer.entry.grant.stream);
            let layers = peer.media.layers.clone();
            let codecs = [
                (VoiceMediaSource::Camera, peer.video_codec.clone()),
                (VoiceMediaSource::Screen, peer.screen_codec.clone()),
            ];
            let Some(qos) = peer.qos.as_mut() else {
                continue;
            };
            if filter.tier.is_some_and(|tier| tier != qos.policy.tier)
                || filter
                    .min_class
                    .is_some_and(|class| qos.policy.fields.class < class)
            {
                continue;
            }
            if filter.user_id.is_some() {
                qos.inspected_until_ms = now + INSPECT_MS;
            }
            let sources = qos
                .sources
                .iter()
                .map(|(source, live)| SourceView {
                    source: source_label(*source),
                    codec: codecs
                        .iter()
                        .find(|(codec_source, _)| codec_source == source)
                        .map(|(_, codec)| codec.clone())
                        .unwrap_or_default(),
                    level: live.ladder.level(),
                    cause: live.ladder.cause().map(Cause::label),
                    premium: live.premium,
                    opaque: live.opaque,
                    attested_over: live.attested_over,
                    limits: live.limits,
                    layers: layer_grants(qos, &layers, *source, live.limits)
                        .into_iter()
                        .map(|grant| LayerView {
                            rid: grant.rid,
                            ssrc: grant.ssrc,
                            granted_bps: grant.max_bitrate_bps,
                            granted_framerate: grant.max_framerate,
                            granted_pixels: grant.max_pixels,
                        })
                        .collect(),
                    strikes: node.strikes(
                        &StrikeKey {
                            user_id: key.user_id,
                            room: room.clone(),
                            source: strike_source(*source),
                        },
                        wall,
                    ),
                    observed: samples.get(source).map(|sample| ObservedView {
                        bps: sample.ingress_bps,
                        user_bps: sample.user_ingress_bps,
                        framerate: sample.framerate,
                        verified_pixels: sample.verified_pixels,
                        grade: if sample.verified_pixels.is_some() {
                            "verified"
                        } else if live.attested_over {
                            "attested"
                        } else {
                            "certain"
                        },
                        dropped_permille: sample.dropped_permille,
                    }),
                    hold_until_ms: live.hold.map(|hold| hold.until_ms),
                })
                .collect();
            views.push(SessionView {
                room,
                user_id: key.user_id.to_string(),
                connection_id: key.connection_id.clone(),
                tier: qos.policy.tier,
                class: qos.policy.fields.class,
                mode,
                labels: qos.policy.labels.clone(),
                version: qos.policy.version,
                digest: qos.policy.digest,
                client_class: qos.client_class,
                negotiated: qos.negotiated.is_some(),
                deny,
                trust: qos.policy.trust,
                audio: qos.policy.fields.audio,
                watching,
                sources,
            });
        }
        views
    }

    async fn qos_action(&mut self, user_id: u64, action: QosLiveAction) -> usize {
        match action {
            QosLiveAction::ResetStrikes => {
                self.deps.qos.reset_strikes(user_id, &self.id.0);
                let keys: Vec<RosterKey> = self
                    .roster
                    .keys()
                    .into_iter()
                    .filter(|key| key.user_id == user_id)
                    .collect();
                for key in &keys {
                    self.qos_regrant(key, Reason::Staff, true).await;
                }
                keys.len()
            }
            QosLiveAction::ClearLadder => {
                self.deps.qos.lift_blocks(user_id, &self.id.0);
                let now = self.qos_now_ms();
                let keys: Vec<RosterKey> = self
                    .roster
                    .keys()
                    .into_iter()
                    .filter(|key| key.user_id == user_id)
                    .collect();
                for key in &keys {
                    let transitions: Vec<(VoiceMediaSource, Transition)> = {
                        let Some(qos) = self.roster.get_mut(key).and_then(|peer| peer.qos.as_mut())
                        else {
                            continue;
                        };
                        qos.sources
                            .iter_mut()
                            .filter_map(|(source, live)| {
                                live.ladder
                                    .clear(now)
                                    .map(|transition| (*source, transition))
                            })
                            .collect()
                    };
                    for (source, transition) in transitions {
                        self.qos_transition(key, source, transition, Window::default())
                            .await;
                    }
                    self.qos_regrant(key, Reason::Staff, true).await;
                }
                keys.len()
            }
        }
    }

    pub(super) async fn qos_tick(&mut self, timer: TimerId) {
        if self.qos.tick != Some(timer) {
            return;
        }
        self.qos.tick = None;
        let node = self.qos_node();
        let timings = node.ladder();
        let frozen = node.frozen_by().is_some();
        let now = self.qos_now_ms();
        let mut windows = Vec::new();
        for key in self.roster.keys() {
            if self.direct_exempt(&key) {
                continue;
            }
            let Some(peer) = self.roster.get(&key) else {
                continue;
            };
            let Some(qos) = peer.qos.as_ref() else {
                continue;
            };
            for (source, live) in &qos.sources {
                let published = peer
                    .published
                    .declared(*source)
                    .and_then(|state| state.primary())
                    .is_some();
                if !published {
                    continue;
                }
                let Some(sample) = node.actuator().sample(
                    self.channel_id,
                    key.user_id,
                    &key.connection_id,
                    *source,
                ) else {
                    continue;
                };
                windows.push((
                    key.clone(),
                    *source,
                    sample,
                    window_for(qos, live, &sample, now),
                ));
            }
        }
        for (key, source, sample, window) in windows {
            let (transition, class, degraded, opaque_changed) = {
                let Some(qos) = self.roster.get_mut(&key).and_then(|peer| peer.qos.as_mut()) else {
                    continue;
                };
                let class = qos.policy.fields.class;
                let Some(live) = qos.sources.get_mut(&source) else {
                    continue;
                };
                let opaque_changed = live.opaque != sample.opaque;
                live.opaque = sample.opaque;
                let transition = live.ladder.window(now, window, frozen, &timings);
                (
                    transition,
                    class,
                    live.ladder.level() > Level::Inform,
                    opaque_changed,
                )
            };
            if degraded {
                node.metrics()
                    .degraded(class, source_label(source), timings.window_ms);
            }
            if let Some(transition) = transition {
                self.qos_transition(&key, source, transition, window).await;
            }
            if opaque_changed {
                self.qos_regrant(&key, Reason::OverLimit, true).await;
            }
        }
        self.qos_follow_screen_caps().await;
        if now >= self.qos.next_round_ms {
            self.qos.next_round_ms = now + ATTEST_ROUND_MS;
            self.qos_attest_round(now).await;
        }
        self.qos_reconcile_gauges();
        self.qos_arm();
    }

    pub(super) fn qos_screen_id(&self, key: &RosterKey) -> ScreenId {
        ScreenId {
            room: Arc::from(self.channel_id.to_string()),
            user_id: Arc::from(key.user_id.to_string()),
            session_id: Arc::from(key.connection_id.as_str()),
        }
    }

    pub(super) fn qos_screen_floor_bps(&self, key: &RosterKey) -> u64 {
        let Some(peer) = self.roster.get(key) else {
            return 0;
        };
        let Some(qos) = peer.qos.as_ref() else {
            return 0;
        };
        let standard = self.deps.qos.standard_screen();
        let limits = SourceLimits::from_height(
            u64::from(standard.bitrate_bps),
            standard.framerate,
            standard.height,
        );
        layer_grants(qos, &peer.media.layers, VoiceMediaSource::Screen, limits)
            .iter()
            .map(|grant| grant.max_bitrate_bps)
            .min()
            .unwrap_or(0)
    }

    async fn qos_follow_screen_caps(&mut self) {
        let contention = Arc::clone(self.deps.qos.contention());
        let roster = &self.roster;
        self.qos
            .screen_caps
            .retain(|key, _| roster.get(key).is_some());
        let mut changed = Vec::new();
        for key in self.roster.keys() {
            if !self.qos_publishes_screen(&key) && !self.qos.screen_caps.contains_key(&key) {
                continue;
            }
            let cap = contention.screen_cap_bps(&self.qos_screen_id(&key));
            if self.qos.screen_caps.get(&key).copied() != cap {
                match cap {
                    Some(cap) => self.qos.screen_caps.insert(key.clone(), cap),
                    None => self.qos.screen_caps.remove(&key),
                };
                changed.push(key);
            }
        }
        for key in changed {
            self.qos_regrant(&key, Reason::NodeBusy, true).await;
        }
    }

    async fn qos_attest_round(&mut self, now: u64) {
        let node = self.qos_node();
        let wall = node.now_ms();
        let mode = node.ceiling_mode();
        let mut wanted: Vec<(RosterKey, VoiceMediaSource, u64, Certain)> = Vec::new();
        for key in self.roster.keys() {
            if self.direct_exempt(&key) {
                continue;
            }
            let Some(peer) = self.roster.get(&key) else {
                continue;
            };
            let Some(qos) = peer.qos.as_ref() else {
                continue;
            };
            for (source, live) in &qos.sources {
                let published = peer
                    .published
                    .declared(*source)
                    .and_then(|state| state.primary())
                    .is_some();
                let capped = live.limits.max_pixels < ATTEST_CODEC_PIXELS_MAX;
                let inspected = qos.inspected_until_ms > now;
                let allowed = match mode {
                    QosMode::Off => false,
                    QosMode::Observe => inspected,
                    QosMode::Hint | QosMode::Enforce => inspected || capped,
                };
                if !(published && live.opaque && allowed) {
                    continue;
                }
                let sample = node
                    .actuator()
                    .sample(self.channel_id, key.user_id, &key.connection_id, *source)
                    .unwrap_or_default();
                wanted.push((
                    key.clone(),
                    *source,
                    live.limits.max_pixels,
                    Certain {
                        bitrate_bps: sample.ingress_bps,
                        framerate: sample.framerate,
                    },
                ));
            }
        }
        let wanted_keys: BTreeSet<(RosterKey, VoiceMediaSource)> = wanted
            .iter()
            .map(|(key, source, _, _)| (key.clone(), *source))
            .collect();
        self.qos
            .attestations
            .retain(|stream, _| wanted_keys.contains(stream));
        let mut asked: BTreeMap<RosterKey, BTreeSet<u32>> = BTreeMap::new();
        for (publisher, source, cap_pixels, certain) in wanted {
            let stream = (publisher.clone(), source);
            if !self.qos.attestations.contains_key(&stream) {
                let Some(slot) = node.slots().acquire() else {
                    continue;
                };
                self.qos.attestations.insert(
                    stream.clone(),
                    StreamAttestation::new(publisher.user_id, cap_pixels, slot),
                );
            }
            let viewers = self.qos_viewers(&publisher);
            let ssrcs: Vec<u32> = self
                .roster
                .get(&publisher)
                .map(|peer| {
                    peer.media
                        .layers
                        .iter()
                        .filter(|layer| layer.source == source)
                        .map(|layer| layer.ssrc)
                        .collect()
                })
                .unwrap_or_default();
            let mut draw = OsDraw;
            let attestation = self
                .qos
                .attestations
                .get_mut(&stream)
                .expect("the attestation was just ensured");
            attestation.set_cap(cap_pixels);
            let outcome = attestation.close_round(certain);
            let sampled = attestation.draw(&viewers, &mut draw).to_vec();
            if outcome.attested_over {
                node.metrics().attestation("attested_over");
            }
            for user in &outcome.contradicting {
                node.metrics().attestation("contradicting");
                node.strike(
                    StrikeKey {
                        user_id: *user,
                        room: self.id.0.clone(),
                        source: StrikeSource::Report,
                    },
                    StrikeKind::ContradictingReport,
                    wall,
                );
            }
            if outcome.reports > 0 || outcome.attested_over {
                node.record(EventDraft {
                    kind: EventKind::Attestation,
                    room: self.id.0.clone(),
                    user_id: publisher.user_id,
                    source: source_label(source),
                    from: None,
                    to: None,
                    reason: Reason::OverLimit.label(),
                    applied: mode.applies(Level::Shed),
                    measured: Measured {
                        bps: certain.bitrate_bps,
                        fps: certain.framerate,
                        pixels: None,
                    },
                    limits: EventLimits {
                        max_bitrate_bps: 0,
                        max_framerate: 0,
                        max_pixels: cap_pixels,
                    },
                    at: wall,
                });
            }
            if let Some(live) = self
                .roster
                .get_mut(&publisher)
                .and_then(|peer| peer.qos.as_mut())
                .and_then(|qos| qos.sources.get_mut(&source))
            {
                live.attested_over = outcome.attested_over;
            }
            for viewer in sampled {
                asked
                    .entry(RosterKey {
                        user_id: viewer.user_id,
                        connection_id: viewer.connection_id,
                    })
                    .or_default()
                    .extend(ssrcs.iter().copied());
            }
        }
        let mut changed = Vec::new();
        for key in self.roster.keys() {
            let Some(qos) = self.roster.get_mut(&key).and_then(|peer| peer.qos.as_mut()) else {
                continue;
            };
            let next = asked.remove(&key).unwrap_or_default();
            if qos.attesting != next {
                qos.attesting = next;
                changed.push(key);
            }
        }
        for key in changed {
            self.qos_send_limits(&key, Reason::Entitlement, 0);
        }
    }

    fn qos_viewers(&self, publisher: &RosterKey) -> Vec<Viewer> {
        let wall_ms = self.deps.qos.now_ms();
        self.roster
            .peers()
            .filter(|peer| peer.entry.key != *publisher)
            .filter(|peer| peer.entry.grant.permissions().receive)
            .filter_map(|peer| {
                let qos = peer.qos.as_ref()?;
                qos.negotiated?;
                Some(Viewer {
                    user_id: peer.entry.key.user_id,
                    connection_id: peer.entry.key.connection_id.clone(),
                    age_band: account_age_band(peer.entry.key.user_id, wall_ms),
                })
            })
            .collect()
    }

    async fn qos_transition(
        &mut self,
        key: &RosterKey,
        source: VoiceMediaSource,
        transition: Transition,
        window: Window,
    ) {
        let node = self.qos_node();
        let metrics = node.metrics();
        let mode = self.qos_mode(key);
        let (limits, enacted) = self
            .roster
            .get(key)
            .and_then(|peer| peer.qos.as_ref())
            .and_then(|qos| qos.sources.get(&source))
            .map_or((SourceLimits::default(), Enacted::default()), |live| {
                (live.limits, live.enacted)
            });
        let (acting, applied, reason) = match transition.movement {
            Movement::Escalate => (
                transition.to,
                mode.applies(transition.to),
                reason_for(transition.cause),
            ),
            Movement::RestoreLayer => (transition.from, enacted.shed > 0, Reason::Restored),
            Movement::Relax | Movement::Reset => (
                transition.from,
                enacted.any_above(transition.to),
                Reason::Restored,
            ),
        };
        metrics.action(
            acting.label(),
            reason.label(),
            source_label(source),
            applied,
        );
        let wall = node.now_ms();
        if transition.from >= Level::Police || transition.to >= Level::Police {
            node.record(EventDraft {
                kind: EventKind::Ladder,
                room: self.id.0.clone(),
                user_id: key.user_id,
                source: source_label(source),
                from: Some(transition.from),
                to: Some(transition.to),
                reason: reason.label(),
                applied,
                measured: Measured {
                    bps: u64::from(window.ratio_permille) * limits.max_bitrate_bps / 1_000,
                    fps: window.framerate_permille * limits.max_framerate / 1_000,
                    pixels: None,
                },
                limits: EventLimits {
                    max_bitrate_bps: limits.max_bitrate_bps,
                    max_framerate: limits.max_framerate,
                    max_pixels: limits.max_pixels,
                },
                at: wall,
            });
        }
        match transition.movement {
            Movement::Escalate if applied => {
                self.qos_enact(key, source, transition, limits, reason)
                    .await;
            }
            Movement::Escalate => self.qos_shadow(key, source, transition),
            Movement::RestoreLayer => {
                self.qos_restore_layer(key, source, transition.shed_layers);
            }
            Movement::Relax | Movement::Reset => {
                self.qos_release(key, source, |level| level > transition.to)
                    .await;
            }
        }
    }

    fn qos_source_mut(
        &mut self,
        key: &RosterKey,
        source: VoiceMediaSource,
    ) -> Option<&mut SourceLive> {
        self.roster
            .get_mut(key)
            .and_then(|peer| peer.qos.as_mut())
            .and_then(|qos| qos.sources.get_mut(&source))
    }

    async fn qos_enact(
        &mut self,
        key: &RosterKey,
        source: VoiceMediaSource,
        transition: Transition,
        limits: SourceLimits,
        reason: Reason,
    ) {
        let node = self.qos_node();
        let wall = node.now_ms();
        match transition.to {
            Level::Inform => {}
            Level::Pace => {
                if let Some(live) = self.qos_source_mut(key, source) {
                    live.enacted.pace = true;
                }
                self.qos_act(
                    key,
                    QosAction::Pace {
                        source,
                        permille: PACE_PERMILLE,
                    },
                );
            }
            Level::Shed => {
                if let Some(live) = self.qos_source_mut(key, source) {
                    live.enacted.shed = transition.shed_layers;
                }
                self.qos_act(
                    key,
                    QosAction::Shed {
                        source,
                        layers: transition.shed_layers,
                    },
                );
                self.qos_cap_publisher_layers(key, source, transition.shed_layers);
                self.qos_send_limits(key, reason, 0);
            }
            Level::Thin => {
                if let Some(live) = self.qos_source_mut(key, source) {
                    live.enacted.thin = true;
                }
                self.qos_act(
                    key,
                    QosAction::Thin {
                        source,
                        framerate: limits.max_framerate,
                    },
                );
            }
            Level::Police => {
                if let Some(live) = self.qos_source_mut(key, source) {
                    live.enacted.police = true;
                }
                self.qos_act(
                    key,
                    QosAction::Police {
                        source,
                        headroom_percent: POLICE_HEADROOM_PERCENT,
                    },
                );
            }
            Level::Pause => {
                node.strike(self.strike_key(key, source), StrikeKind::Pause, wall);
                if let Some(live) = self.qos_source_mut(key, source) {
                    live.enacted.pause = true;
                }
                self.qos_act(key, QosAction::Pause { source });
                self.qos_send_limits(key, reason, 0);
                self.qos_republish(key, source);
            }
            Level::Revoke => {
                let outcome = node.strike(self.strike_key(key, source), StrikeKind::Revoke, wall);
                let cooldown = match outcome {
                    RevokeOutcome::Cooldown(ms) | RevokeOutcome::Blocked(ms) => ms,
                };
                let now = self.qos_now_ms();
                if let Some(live) = self.qos_source_mut(key, source) {
                    live.ladder.revoked(now, cooldown);
                    live.enacted.revoke = true;
                }
                if source == VoiceMediaSource::Screen {
                    self.qos_end_screen(key);
                }
                self.qos_refresh_blocks(key);
                let deny = self.qos_effective_deny(key);
                self.set_deny(key, deny).await;
                self.qos_send_limits(key, reason, 0);
                self.qos.dirty_users.insert(key.user_id);
                self.qos_arm();
            }
            Level::Disconnect => {
                node.strike(self.strike_key(key, source), StrikeKind::Revoke, wall);
                if let Some(generation) = self.roster.get(key).map(|peer| peer.entry.generation) {
                    self.media_remove(key, generation, MediaRemoval::IngressAbuse)
                        .await;
                }
            }
        }
    }

    fn qos_shadow(&mut self, key: &RosterKey, source: VoiceMediaSource, transition: Transition) {
        let now = self.qos_now_ms();
        let cooldown = self.deps.qos.ladder().revoke_cooldown_ms;
        let Some(live) = self.qos_source_mut(key, source) else {
            return;
        };
        match transition.to {
            Level::Revoke => live.ladder.revoked(now, cooldown),
            Level::Disconnect => live.ladder.rejoined(now),
            _ => {}
        }
    }

    fn qos_restore_layer(&mut self, key: &RosterKey, source: VoiceMediaSource, layers: u8) {
        let Some(live) = self.qos_source_mut(key, source) else {
            return;
        };
        if live.enacted.shed == 0 {
            return;
        }
        live.enacted.shed = live.enacted.shed.min(layers);
        let layers = live.enacted.shed;
        self.qos_act(key, QosAction::Shed { source, layers });
        self.qos_cap_publisher_layers(key, source, layers);
        self.qos_send_limits(key, Reason::Restored, 0);
    }

    async fn qos_release(
        &mut self,
        key: &RosterKey,
        source: VoiceMediaSource,
        release: impl Fn(Level) -> bool,
    ) {
        let Some(live) = self.qos_source_mut(key, source) else {
            return;
        };
        let released = live.enacted.take(release);
        if released.is_empty() {
            return;
        }
        if released.revoke {
            self.qos_refresh_blocks(key);
            let deny = self.qos_granted_deny(key);
            self.set_deny(key, deny).await;
        }
        if released.pause {
            self.qos_act(key, QosAction::Resume { source });
            self.qos_republish(key, source);
        }
        if released.police {
            self.qos_act(
                key,
                QosAction::Police {
                    source,
                    headroom_percent: POLICE_RELEASED_HEADROOM_PERCENT,
                },
            );
        }
        if released.thin {
            self.qos_act(key, QosAction::Unthin { source });
        }
        if released.shed > 0 {
            self.qos_act(key, QosAction::Shed { source, layers: 0 });
            self.qos_cap_publisher_layers(key, source, 0);
        }
        if released.pace {
            self.qos_act(
                key,
                QosAction::Pace {
                    source,
                    permille: 1_000,
                },
            );
        }
        self.qos_send_limits(key, Reason::Restored, 0);
    }

    fn strike_key(&self, key: &RosterKey, source: VoiceMediaSource) -> StrikeKey {
        StrikeKey {
            user_id: key.user_id,
            room: self.id.0.clone(),
            source: strike_source(source),
        }
    }

    fn qos_republish(&mut self, key: &RosterKey, source: VoiceMediaSource) {
        if self
            .roster
            .get(key)
            .is_some_and(|peer| peer.published.declared(source).is_some())
        {
            self.publish_video(key, source);
        }
    }

    fn qos_end_screen(&mut self, key: &RosterKey) {
        let screen_live = self.roster.get(key).is_some_and(|peer| {
            peer.published
                .declared(VoiceMediaSource::Screen)
                .and_then(super::media::SourceState::primary)
                .is_some()
        });
        if self.id.is_stream() && screen_live {
            self.close_into_grace(
                key,
                VoiceCloseCode::Disconnected,
                crate::signalling::session::reason::QOS_LIMIT,
            );
        }
    }
}

pub(super) fn granted_framerate(peer: &Peer, source: VoiceMediaSource) -> Option<u32> {
    let (limits, grants) = peer.qos.as_ref()?.enforced(&peer.media.layers, source)?;
    let top = grants
        .iter()
        .map(|grant| grant.max_framerate)
        .max()
        .unwrap_or(limits.max_framerate);
    (top > 0).then_some(top)
}

pub(super) fn video_qos_fields(peer: &Peer, source: VoiceMediaSource, frame: &mut Value) {
    let Some(qos) = peer.qos.as_ref() else {
        return;
    };
    let Some((limits, grants)) = qos.enforced(&peer.media.layers, source) else {
        return;
    };
    if limits.max_bitrate_bps == 0 || limits.max_pixels == 0 {
        return;
    }
    let Some(streams) = frame["streams"].as_array_mut() else {
        return;
    };
    for stream in streams {
        let Some(ssrc) = stream["ssrc"].as_u64() else {
            continue;
        };
        let grant = grants.iter().find(|grant| u64::from(grant.ssrc) == ssrc);
        let (bitrate, framerate) = grant.map_or((VIDEO_LAYER_FLOOR_BPS, 1), |grant| {
            (grant.max_bitrate_bps.max(1), grant.max_framerate.max(1))
        });
        stream["max_resolution"] =
            serde_json::to_value(max_resolution(limits)).expect("a resolution serialises");
        stream["max_framerate"] = Value::from(framerate);
        stream["max_bitrate"] = Value::from(bitrate);
    }
}

fn layer_grants(
    qos: &PeerQos,
    layers: &[crate::channel::media::AssignedLayer],
    source: VoiceMediaSource,
    limits: SourceLimits,
) -> Vec<LayerGrant> {
    let offers: Vec<&StreamOffer> = qos
        .offers
        .iter()
        .filter(|offer| offer.source == source)
        .collect();
    let grants = source_grants(&offers, limits, u64::MAX, u32::MAX);
    offers
        .iter()
        .zip(grants)
        .filter_map(|(offer, grant)| {
            let grant = grant?;
            let layer = layers
                .iter()
                .find(|layer| layer.source == source && layer.rid == offer.rid)?;
            Some(LayerGrant {
                rid: layer.rid.clone(),
                ssrc: layer.ssrc,
                max_bitrate_bps: u64::from(grant.max_bitrate_bps),
                max_framerate: grant.max_framerate,
                max_pixels: grant.max_pixels,
            })
        })
        .collect()
}

fn window_for(qos: &PeerQos, live: &SourceLive, sample: &SourceSample, now: u64) -> Window {
    let mut bound = if qos.policy.origin == Origin::MediaCaps {
        live.told
    } else {
        live.policed()
    };
    if live.ladder.in_grace(now)
        && let Some(previous) = live.previous
    {
        bound.max_bitrate_bps = bound.max_bitrate_bps.max(previous.max_bitrate_bps);
        bound.max_framerate = bound.max_framerate.max(previous.max_framerate);
        bound.max_pixels = bound.max_pixels.max(previous.max_pixels);
        bound.max_long_edge = bound.max_long_edge.max(previous.max_long_edge);
    }
    let ratio_permille =
        u32::try_from(sample.ingress_bps.saturating_mul(1_000) / bound.max_bitrate_bps.max(1))
            .unwrap_or(u32::MAX);
    let framerate_permille =
        u32::try_from(u64::from(sample.framerate) * 1_000 / u64::from(bound.max_framerate.max(1)))
            .unwrap_or(u32::MAX);
    let over = |value: u64, limit: u64| value * 100 > limit.saturating_mul(105);
    let resolution_over = match (qos.negotiated, sample.verified_pixels) {
        (_, None) => false,
        (Some(_), Some(pixels)) => {
            over(pixels, bound.max_pixels)
                || sample
                    .verified_long_edge
                    .is_some_and(|edge| over(u64::from(edge), u64::from(bound.max_long_edge)))
        }
        (None, Some(pixels)) => {
            let within_height = sample
                .verified_height
                .is_some_and(|height| height <= bound.max_height());
            !within_height && pixels > bound.max_pixels
        }
    };
    let told = qos.negotiated.is_some() || !bound.lowered_from(live.told);
    Window {
        ratio_permille,
        framerate_permille,
        droppable_frames: sample.droppable_frames,
        resolution_over,
        attested_over: live.attested_over,
        excess_layers: sample.active_layers.saturating_sub(bound.max_layers),
        dropped_permille: sample.dropped_permille,
        sending: sample.ingress_bps > 0,
        load_paced: sample.load_paced,
        told,
    }
}

fn without_video_qos(d: &Value) -> Option<Value> {
    fluxer_voice_protocol::signalling::voice_video_frame_without_granted_limits(d)
}
