// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod attest;
pub mod events;
pub mod ladder;
pub mod mode;
pub mod policy;
pub mod strikes;

use std::collections::{HashMap, VecDeque};
use std::sync::{Arc, Mutex, MutexGuard};

use serde::Serialize;
use sha2::{Digest as _, Sha256};

use crate::config::{Config, QosConfig, StandardScreen, VideoCeilings};
use crate::control::pending::PENDING_OVERRIDE_TTL_SECS;
use crate::limits::framerate_max;
use crate::metrics::QosMetrics;
use crate::qos::attest::AttestationSlots;
use crate::qos::events::{
    EVENT_RING_ENTRIES, EventDraft, EventKind, EventLimits, EventPage, EventRing, Measured, Reason,
};
use crate::qos::ladder::LadderTimings;
use crate::qos::mode::{FrozenBy, ModeInputs, QosMode};
use crate::qos::policy::{Bounds, Digest, SourceLimits, Version};
use crate::qos::strikes::{
    RevokeOutcome, StrikeBook, StrikeKey, StrikeKind, StrikeSource, Strikes,
};
use crate::sfu::qos::{
    Contention, ContentionPolicy, GUARD_THRESHOLDS_DEFAULT, GUARD_THRESHOLDS_MAX,
    GUARD_THRESHOLDS_MIN, GuardThresholds, clamp_percent,
};
use fluxer_voice_protocol::qos::QosClaim;
use fluxer_voice_protocol::signalling::VoiceMediaSource;

pub const PENDING_POLICIES_MAX: usize = 65_536;
pub const ACTION_IDS_MAX: usize = 4_096;
pub const QOS_CAPABILITY: &str = "qos.v1";

pub const EVENT_SEQS_PER_MS: u64 = 1_000;

pub fn event_seq_base(boot_ms: u64) -> u64 {
    boot_ms.saturating_mul(EVENT_SEQS_PER_MS).max(1)
}

pub fn wall_clock_ms() -> u64 {
    u64::try_from(crate::clock::since_unix_epoch().as_millis()).unwrap_or(u64::MAX)
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct SourceSample {
    pub ingress_bps: u64,
    pub user_ingress_bps: u64,
    pub framerate: u32,
    pub droppable_frames: bool,
    pub verified_pixels: Option<u64>,
    pub verified_long_edge: Option<u32>,
    pub verified_height: Option<u32>,
    pub active_layers: u8,
    pub dropped_permille: u32,
    pub load_paced: bool,
    pub opaque: bool,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LayerGrant {
    pub rid: String,
    pub ssrc: u32,
    pub max_bitrate_bps: u64,
    pub max_framerate: u32,
    pub max_pixels: u64,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub enum QosAction {
    SetGrants {
        source: VoiceMediaSource,
        layers: Vec<LayerGrant>,
        previous: Vec<LayerGrant>,
        max_long_edge: u32,
        grace_ms: u64,
    },
    SetSession {
        class: u8,
        deny: u8,
        mic_bps: u32,
        screen_audio_bps: u32,
        grace_ms: u64,
    },
    SetContention {
        class: u8,
        mode: QosMode,
        egress_max_bps: Option<u64>,
    },
    Pace {
        source: VoiceMediaSource,
        permille: u32,
    },
    Shed {
        source: VoiceMediaSource,
        layers: u8,
    },
    Thin {
        source: VoiceMediaSource,
        framerate: u32,
    },
    Unthin {
        source: VoiceMediaSource,
    },
    Police {
        source: VoiceMediaSource,
        headroom_percent: u32,
    },
    Pause {
        source: VoiceMediaSource,
    },
    Resume {
        source: VoiceMediaSource,
    },
}

pub trait QosActuator: Send + Sync + std::fmt::Debug {
    fn sample(
        &self,
        channel_id: u64,
        user_id: u64,
        session_id: &str,
        source: VoiceMediaSource,
    ) -> Option<SourceSample>;
    fn apply(&self, channel_id: u64, user_id: u64, session_id: &str, action: QosAction);
    fn apply_room(&self, channel_id: u64, policy: RoomContention);
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct RoomContention {
    pub mode: QosMode,
    pub video_ceiling_bps: Option<u64>,
    pub egress_budget_bps: Option<u64>,
    pub ingress_budget_bps: Option<u64>,
}

#[derive(Debug, Default)]
pub struct DetachedActuator;

impl QosActuator for DetachedActuator {
    fn sample(
        &self,
        _channel_id: u64,
        _user_id: u64,
        _session_id: &str,
        _source: VoiceMediaSource,
    ) -> Option<SourceSample> {
        None
    }

    fn apply(&self, _channel_id: u64, _user_id: u64, _session_id: &str, _action: QosAction) {}

    fn apply_room(&self, _channel_id: u64, _policy: RoomContention) {}
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub struct NodeBounds {
    pub mode: QosMode,
    pub egress_budget_bps: u64,
    pub ingress_budget_bps: u64,
    pub protected_share_max_percent: u8,
    pub ingress_reserve_percent: u8,
    pub session_reserve_percent: u8,
    pub attestation_streams_max: u32,
    pub screen_max_bitrate_bps: u64,
    pub screen_max_framerate: u32,
    pub camera_max_bitrate_bps: u64,
    pub camera_max_framerate: u32,
}

impl NodeBounds {
    pub fn from_config(config: &Config) -> Self {
        Self::new(
            &config.qos,
            &config.video_ceilings,
            config.egress_budget_bps(),
            config.ingress_bps_max,
        )
    }

    pub fn new(
        qos: &QosConfig,
        ceilings: &VideoCeilings,
        egress_budget_bps: u64,
        ingress_budget_bps: u64,
    ) -> Self {
        Self {
            mode: qos.mode,
            egress_budget_bps,
            ingress_budget_bps,
            protected_share_max_percent: qos.protected_share_max_percent,
            ingress_reserve_percent: qos.ingress_reserve_percent,
            session_reserve_percent: qos.session_reserve_percent,
            attestation_streams_max: qos.attestation_streams_max,
            screen_max_bitrate_bps: u64::from(ceilings.screen.bitrate_bps),
            screen_max_framerate: ceilings.screen.framerate,
            camera_max_bitrate_bps: u64::from(
                ceilings
                    .camera
                    .bitrate_bps
                    .min(ceilings.channel_bitrate_bps),
            ),
            camera_max_framerate: ceilings.camera.framerate,
        }
    }

    pub fn source_bounds(&self) -> Bounds {
        let open = |bitrate: u64, framerate: u32| SourceLimits {
            max_bitrate_bps: bitrate,
            max_framerate: framerate,
            max_pixels: u64::MAX,
            max_long_edge: u32::MAX,
            max_layers: policy::LAYERS_MAX,
        };
        Bounds {
            screen: open(self.screen_max_bitrate_bps, self.screen_max_framerate),
            camera: open(self.camera_max_bitrate_bps, self.camera_max_framerate),
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct LadderOverrides {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub pace_permille: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub police_permille: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub gross_permille: Option<u32>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub grace_camera_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub grace_screen_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub grace_native_screen_ms: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub revoke_cooldown_ms: Option<u64>,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct GuardOverrides {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub start_below_top_percent: Option<u8>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub over_budget_percent: Option<u8>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub recovery_below_percent: Option<u8>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub refusal_lift_below_percent: Option<u8>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub room_screen_share_percent: Option<u8>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub room_screen_recovery_below_percent: Option<u8>,
}

impl GuardOverrides {
    fn clamped(self) -> Self {
        let low = GUARD_THRESHOLDS_MIN;
        let high = GUARD_THRESHOLDS_MAX;
        let clamp = |value: Option<u8>, low: u8, high: u8| {
            value.map(|value| clamp_percent(value, low, high))
        };
        Self {
            start_below_top_percent: clamp(
                self.start_below_top_percent,
                low.start_below_top_percent,
                high.start_below_top_percent,
            ),
            over_budget_percent: clamp(
                self.over_budget_percent,
                low.over_budget_percent,
                high.over_budget_percent,
            ),
            recovery_below_percent: clamp(
                self.recovery_below_percent,
                low.recovery_below_percent,
                high.recovery_below_percent,
            ),
            refusal_lift_below_percent: clamp(
                self.refusal_lift_below_percent,
                low.refusal_lift_below_percent,
                high.refusal_lift_below_percent,
            ),
            room_screen_share_percent: clamp(
                self.room_screen_share_percent,
                low.room_screen_share_percent,
                high.room_screen_share_percent,
            ),
            room_screen_recovery_below_percent: clamp(
                self.room_screen_recovery_below_percent,
                low.room_screen_recovery_below_percent,
                high.room_screen_recovery_below_percent,
            ),
        }
    }

    pub fn thresholds(self) -> GuardThresholds {
        let base = GUARD_THRESHOLDS_DEFAULT;
        GuardThresholds {
            start_below_top_percent: self
                .start_below_top_percent
                .unwrap_or(base.start_below_top_percent),
            over_budget_percent: self.over_budget_percent.unwrap_or(base.over_budget_percent),
            recovery_below_percent: self
                .recovery_below_percent
                .unwrap_or(base.recovery_below_percent),
            refusal_lift_below_percent: self
                .refusal_lift_below_percent
                .unwrap_or(base.refusal_lift_below_percent),
            room_screen_share_percent: self
                .room_screen_share_percent
                .unwrap_or(base.room_screen_share_percent),
            room_screen_recovery_below_percent: self
                .room_screen_recovery_below_percent
                .unwrap_or(base.room_screen_recovery_below_percent),
        }
        .usable()
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct NodePolicy {
    pub version: Version,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub mode: Option<QosMode>,
    pub freeze: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub egress_budget_bps: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub ingress_budget_bps: Option<u64>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub protected_share_max_percent: Option<u8>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub ingress_reserve_percent: Option<u8>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub session_reserve_percent: Option<u8>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub attestation_streams_max: Option<u32>,
    pub ladder: LadderOverrides,
    pub guard: GuardOverrides,
}

impl NodePolicy {
    pub fn clamped(mut self, bounds: &NodeBounds) -> Self {
        self.mode = self.mode.map(|mode| mode.min(bounds.mode));
        self.egress_budget_bps = self
            .egress_budget_bps
            .map(|bps| bps.min(bounds.egress_budget_bps));
        self.ingress_budget_bps = self
            .ingress_budget_bps
            .map(|bps| bps.min(bounds.ingress_budget_bps));
        self.protected_share_max_percent = self
            .protected_share_max_percent
            .map(|percent| percent.min(bounds.protected_share_max_percent));
        self.ingress_reserve_percent = self
            .ingress_reserve_percent
            .map(|percent| percent.min(bounds.ingress_reserve_percent));
        self.session_reserve_percent = self
            .session_reserve_percent
            .map(|percent| percent.min(bounds.session_reserve_percent));
        self.attestation_streams_max = self
            .attestation_streams_max
            .map(|max| max.min(bounds.attestation_streams_max));
        let ladder = &mut self.ladder;
        ladder.pace_permille = ladder.pace_permille.map(|value| value.clamp(1_050, 3_000));
        ladder.police_permille = ladder
            .police_permille
            .map(|value| value.clamp(ladder.pace_permille.unwrap_or(1_100), 5_000));
        ladder.gross_permille = ladder
            .gross_permille
            .map(|value| value.clamp(ladder.police_permille.unwrap_or(1_500), 10_000));
        ladder.grace_camera_ms = ladder.grace_camera_ms.map(|ms| ms.clamp(500, 30_000));
        ladder.grace_screen_ms = ladder.grace_screen_ms.map(|ms| ms.clamp(500, 30_000));
        ladder.grace_native_screen_ms = ladder
            .grace_native_screen_ms
            .map(|ms| ms.clamp(500, 60_000));
        ladder.revoke_cooldown_ms = ladder.revoke_cooldown_ms.map(|ms| ms.clamp(1_000, 600_000));
        self.guard = self.guard.clamped();
        self
    }

    pub fn digest(&self) -> Digest {
        let canonical = serde_json::to_vec(self).expect("a node policy serialises");
        let hash = Sha256::digest(&canonical);
        let mut digest = [0u8; 16];
        digest.copy_from_slice(&hash[..16]);
        Digest(digest)
    }
}

fn contention_policy(ceiling: QosMode, bounds: &NodeBounds, node: &NodePolicy) -> ContentionPolicy {
    ContentionPolicy {
        ceiling_mode: ceiling,
        egress_budget_bps: node.egress_budget_bps,
        ingress_budget_bps: node.ingress_budget_bps,
        thresholds: node.guard.thresholds(),
        protected_share_max_percent: node
            .protected_share_max_percent
            .unwrap_or(bounds.protected_share_max_percent),
        ingress_reserve_percent: node
            .ingress_reserve_percent
            .unwrap_or(bounds.ingress_reserve_percent),
        session_reserve_percent: node
            .session_reserve_percent
            .unwrap_or(bounds.session_reserve_percent),
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct PendingPolicy {
    pub connection_id: Option<String>,
    pub claim: QosClaim,
    pub expires_at: u64,
}

#[derive(Debug, Default)]
struct State {
    node: NodePolicy,
    local_freeze: bool,
    strikes: StrikeBook,
    events: EventRing,
    pending: HashMap<(String, u64), Vec<PendingPolicy>>,
    pending_len: usize,
    actions: VecDeque<String>,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Blocks {
    pub camera: Option<u64>,
    pub screen: Option<u64>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum NodeApplied {
    Applied(NodePolicy),
    Older(NodePolicy),
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub struct NodeView {
    pub mode: QosMode,
    pub env_mode: QosMode,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub frozen_by: Option<&'static str>,
    pub policy: NodePolicy,
}

#[derive(Debug)]
pub struct NodeQos {
    config: QosConfig,
    bounds: NodeBounds,
    state: Mutex<State>,
    slots: Arc<AttestationSlots>,
    metrics: Arc<QosMetrics>,
    contention: Arc<Contention>,
    actuator: Arc<dyn QosActuator>,
    clock_ms: fn() -> u64,
}

impl Default for NodeQos {
    fn default() -> Self {
        let config = QosConfig::default();
        let ceilings = VideoCeilings {
            channel_bitrate_bps: crate::limits::CHANNEL_BITRATE_CEILING_BPS_DEFAULT,
            camera: crate::config::SourceCeiling {
                bitrate_bps: crate::config::VIDEO_CEILING_CAMERA_BITRATE_BPS_DEFAULT,
                framerate: framerate_max(VoiceMediaSource::Camera),
            },
            screen: crate::config::SourceCeiling {
                bitrate_bps: crate::limits::SCREEN_BITRATE_BPS_DEFAULT,
                framerate: framerate_max(VoiceMediaSource::Screen),
            },
        };
        let bounds = NodeBounds::new(
            &config,
            &ceilings,
            crate::sfu::egress_budget::EGRESS_BPS_MAX_DEFAULT,
            crate::limits::INGRESS_BPS_MAX_DEFAULT,
        );
        Self::new(config, bounds, wall_clock_ms)
    }
}

impl NodeQos {
    pub fn new(config: QosConfig, bounds: NodeBounds, clock_ms: fn() -> u64) -> Self {
        let metrics = Arc::new(QosMetrics::default());
        metrics.set_mode(config.mode.label());
        let contention = Arc::new(Contention::new(
            contention_policy(config.mode, &bounds, &NodePolicy::default()),
            Arc::clone(&metrics.sfu),
        ));
        Self {
            slots: Arc::new(AttestationSlots::new(
                usize::try_from(config.attestation_streams_max).unwrap_or(usize::MAX),
            )),
            config,
            bounds,
            state: Mutex::new(State {
                events: EventRing::starting_at(EVENT_RING_ENTRIES, event_seq_base(clock_ms())),
                ..State::default()
            }),
            metrics,
            contention,
            actuator: Arc::new(DetachedActuator),
            clock_ms,
        }
    }

    pub fn contention(&self) -> &Arc<Contention> {
        &self.contention
    }

    fn sync_contention(&self) {
        let node = self.lock().node;
        self.contention
            .replace_policy(contention_policy(self.ceiling_mode(), &self.bounds, &node));
    }

    #[must_use]
    pub fn with_actuator(mut self, actuator: Arc<dyn QosActuator>) -> Self {
        self.actuator = actuator;
        self
    }

    #[must_use]
    pub fn with_clock(mut self, clock_ms: fn() -> u64) -> Self {
        self.clock_ms = clock_ms;
        self
    }

    pub fn actuator(&self) -> &Arc<dyn QosActuator> {
        &self.actuator
    }

    pub fn from_config(config: &Config) -> Self {
        Self::new(config.qos, NodeBounds::from_config(config), wall_clock_ms)
    }

    fn lock(&self) -> MutexGuard<'_, State> {
        self.state
            .lock()
            .unwrap_or_else(|poison| poison.into_inner())
    }

    pub fn now_ms(&self) -> u64 {
        (self.clock_ms)()
    }

    pub fn config(&self) -> &QosConfig {
        &self.config
    }

    pub fn bounds(&self) -> &NodeBounds {
        &self.bounds
    }

    pub fn source_bounds(&self) -> Bounds {
        self.bounds.source_bounds()
    }

    pub fn standard_screen(&self) -> StandardScreen {
        self.config.standard_screen
    }

    pub fn metrics(&self) -> Arc<QosMetrics> {
        self.metrics.clone()
    }

    pub fn slots(&self) -> &Arc<AttestationSlots> {
        &self.slots
    }

    pub fn env_mode(&self) -> QosMode {
        self.config.mode
    }

    pub fn ceiling_mode(&self) -> QosMode {
        ModeInputs {
            env: self.config.mode,
            node: self.lock().node.mode,
            room: None,
            session: None,
        }
        .ceiling()
    }

    pub fn effective_mode(&self, room: Option<QosMode>, session: Option<QosMode>) -> QosMode {
        ModeInputs {
            env: self.config.mode,
            node: self.lock().node.mode,
            room,
            session,
        }
        .effective()
    }

    pub fn frozen_by(&self) -> Option<FrozenBy> {
        let state = self.lock();
        if state.local_freeze {
            Some(FrozenBy::Local)
        } else if state.node.freeze {
            Some(FrozenBy::Node)
        } else {
            None
        }
    }

    pub fn ladder(&self) -> LadderTimings {
        let overrides = self.lock().node.ladder;
        let base = self.config.ladder;
        let pace_permille = overrides.pace_permille.unwrap_or(base.pace_permille);
        let police_permille = overrides
            .police_permille
            .unwrap_or(base.police_permille)
            .max(pace_permille);
        let gross_permille = overrides
            .gross_permille
            .unwrap_or(base.gross_permille)
            .max(police_permille);
        LadderTimings {
            pace_permille,
            police_permille,
            gross_permille,
            grace_camera_ms: overrides.grace_camera_ms.unwrap_or(base.grace_camera_ms),
            grace_screen_ms: overrides.grace_screen_ms.unwrap_or(base.grace_screen_ms),
            grace_native_screen_ms: overrides
                .grace_native_screen_ms
                .unwrap_or(base.grace_native_screen_ms),
            revoke_cooldown_ms: overrides
                .revoke_cooldown_ms
                .unwrap_or(base.revoke_cooldown_ms)
                .min(base.revoke_cooldown_max_ms),
            ..base
        }
    }

    pub fn node_policy(&self) -> NodePolicy {
        self.lock().node
    }

    pub fn node_view(&self) -> NodeView {
        let state = self.lock();
        let frozen_by = if state.local_freeze {
            Some(FrozenBy::Local.label())
        } else if state.node.freeze {
            Some(FrozenBy::Node.label())
        } else {
            None
        };
        NodeView {
            mode: ModeInputs {
                env: self.config.mode,
                node: state.node.mode,
                room: None,
                session: None,
            }
            .ceiling(),
            env_mode: self.config.mode,
            frozen_by,
            policy: state.node,
        }
    }

    pub fn set_node(&self, policy: NodePolicy) -> NodeApplied {
        let clamped = policy.clamped(&self.bounds);
        let mut state = self.lock();
        if clamped.version < state.node.version {
            self.metrics.policy_apply("node", "control", "older");
            return NodeApplied::Older(state.node);
        }
        state.node = clamped;
        self.metrics
            .set_frozen(FrozenBy::Node.label(), clamped.freeze);
        drop(state);
        if let Some(max) = clamped.attestation_streams_max {
            self.slots
                .set_max(usize::try_from(max).unwrap_or(usize::MAX));
        } else {
            self.slots.set_max(
                usize::try_from(self.config.attestation_streams_max).unwrap_or(usize::MAX),
            );
        }
        self.metrics.set_mode(self.ceiling_mode().label());
        self.sync_contention();
        self.metrics.policy_apply("node", "control", "applied");
        NodeApplied::Applied(clamped)
    }

    pub fn node_digest(&self) -> Digest {
        self.lock().node.digest()
    }

    pub fn freeze_local(&self) -> bool {
        let mut state = self.lock();
        let changed = !state.local_freeze;
        state.local_freeze = true;
        self.metrics.set_frozen(FrozenBy::Local.label(), true);
        changed
    }

    pub fn unfreeze_local(&self) -> bool {
        let mut state = self.lock();
        let changed = state.local_freeze;
        state.local_freeze = false;
        self.metrics.set_frozen(FrozenBy::Local.label(), false);
        changed
    }

    pub fn record(&self, draft: EventDraft) -> u64 {
        self.lock().events.push(draft)
    }

    pub fn last_event_seq(&self) -> u64 {
        self.lock().events.last_seq()
    }

    pub fn events_since(&self, since_seq: u64, limit: usize) -> EventPage {
        self.lock().events.since(since_seq, limit)
    }

    pub fn strike(&self, key: StrikeKey, kind: StrikeKind, now_ms: u64) -> RevokeOutcome {
        let ladder = self.ladder();
        self.metrics.strike(kind.label());
        let mut state = self.lock();
        let draft = EventDraft {
            kind: EventKind::Strike,
            room: key.room.clone(),
            user_id: key.user_id,
            source: key.source.label(),
            from: None,
            to: kind.level(),
            reason: Reason::OverLimit.label(),
            applied: true,
            measured: Measured::default(),
            limits: EventLimits::default(),
            at: now_ms,
        };
        let outcome = state.strikes.record(
            key,
            kind,
            now_ms,
            ladder.revoke_cooldown_ms,
            ladder.revoke_cooldown_max_ms,
        );
        state.events.push(draft);
        outcome
    }

    pub fn blocked_until(&self, key: &StrikeKey, now_ms: u64) -> Option<u64> {
        self.lock().strikes.blocked_until(key, now_ms)
    }

    pub fn blocks(&self, user_id: u64, room: &str, now_ms: u64) -> Blocks {
        let state = self.lock();
        let until = |source: StrikeSource| {
            state.strikes.blocked_until(
                &StrikeKey {
                    user_id,
                    room: room.to_owned(),
                    source,
                },
                now_ms,
            )
        };
        Blocks {
            camera: until(StrikeSource::Camera),
            screen: until(StrikeSource::Screen),
        }
    }

    pub fn strikes(&self, key: &StrikeKey, now_ms: u64) -> Strikes {
        self.lock().strikes.get(key, now_ms)
    }

    pub fn merge_strikes(&self, key: StrikeKey, kept: Strikes, now_ms: u64) {
        self.lock().strikes.merge(key, kept, now_ms);
    }

    pub fn reset_strikes(&self, user_id: u64, room: &str) -> usize {
        self.lock().strikes.reset(user_id, room)
    }

    pub fn lift_blocks(&self, user_id: u64, room: &str) -> usize {
        self.lock().strikes.lift(user_id, room)
    }

    pub fn first_action(&self, action_id: &str) -> bool {
        let mut state = self.lock();
        if state.actions.iter().any(|seen| seen == action_id) {
            return false;
        }
        if state.actions.len() >= ACTION_IDS_MAX {
            state.actions.pop_front();
        }
        state.actions.push_back(action_id.to_owned());
        true
    }

    pub fn forget_action(&self, action_id: &str) {
        self.lock().actions.retain(|seen| seen != action_id);
    }

    pub fn record_pending(
        &self,
        room: &str,
        user_id: u64,
        connection_id: Option<&str>,
        claim: QosClaim,
        now_secs: u64,
    ) -> bool {
        let mut state = self.lock();
        if state.pending_len >= PENDING_POLICIES_MAX {
            prune(&mut state, now_secs);
            if state.pending_len >= PENDING_POLICIES_MAX {
                return false;
            }
        }
        let expires_at = now_secs + PENDING_OVERRIDE_TTL_SECS;
        let entries = state.pending.entry((room.to_owned(), user_id)).or_default();
        if let Some(existing) = entries
            .iter_mut()
            .find(|entry| entry.connection_id.as_deref() == connection_id)
        {
            if existing.expires_at >= now_secs && claim.ver <= existing.claim.ver {
                return true;
            }
            existing.claim = claim;
            existing.expires_at = expires_at;
            return true;
        }
        entries.push(PendingPolicy {
            connection_id: connection_id.map(str::to_owned),
            claim,
            expires_at,
        });
        state.pending_len += 1;
        true
    }

    pub fn pending_for(
        &self,
        room: &str,
        user_id: u64,
        connection_id: &str,
        now_secs: u64,
    ) -> Option<QosClaim> {
        let state = self.lock();
        state
            .pending
            .get(&(room.to_owned(), user_id))?
            .iter()
            .filter(|entry| entry.expires_at >= now_secs)
            .filter(|entry| {
                entry
                    .connection_id
                    .as_deref()
                    .is_none_or(|connection| connection == connection_id)
            })
            .max_by_key(|entry| (entry.claim.ver, entry.connection_id.is_some()))
            .map(|entry| entry.claim.clone())
    }
}

fn prune(state: &mut State, now_secs: u64) {
    let mut len = 0;
    state.pending.retain(|_, entries| {
        entries.retain(|entry| entry.expires_at >= now_secs);
        len += entries.len();
        !entries.is_empty()
    });
    state.pending_len = len;
}
