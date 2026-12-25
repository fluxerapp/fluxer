// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap, HashSet};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, MutexGuard, RwLock};
use std::time::{Duration, Instant};

use crate::config::{
    QOS_INGRESS_RESERVE_PERCENT_DEFAULT, QOS_PROTECTED_SHARE_MAX_PERCENT_DEFAULT,
    QOS_SESSION_RESERVE_PERCENT_DEFAULT,
};
use crate::qos::mode::QosMode;
use crate::sfu::metrics::SfuQosMetrics;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct QosClass(u8);

impl QosClass {
    pub const BACKGROUND: Self = Self(0);
    pub const STANDARD: Self = Self(1);
    pub const ELEVATED: Self = Self(2);
    pub const HIGH: Self = Self(3);
    pub const CRITICAL: Self = Self(4);

    pub const fn clamped(value: u8) -> Self {
        if value > Self::CRITICAL.0 {
            Self::CRITICAL
        } else {
            Self(value)
        }
    }

    pub const fn get(self) -> u8 {
        self.0
    }

    pub const fn protected(self) -> bool {
        self.0 >= Self::ELEVATED.0
    }

    pub const fn reserved(self) -> bool {
        self.0 >= Self::HIGH.0
    }
}

impl Default for QosClass {
    fn default() -> Self {
        Self::STANDARD
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct SessionContention {
    pub class: QosClass,
    pub mode: Option<QosMode>,
    pub egress_max_bps: Option<u32>,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct RoomQosPolicy {
    pub video_ceiling_bps: Option<u32>,
    pub egress_budget_bps: Option<u64>,
    pub ingress_budget_bps: Option<u64>,
    pub mode: Option<QosMode>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct GuardThresholds {
    pub start_below_top_percent: u8,
    pub over_budget_percent: u8,
    pub recovery_below_percent: u8,
    pub refusal_lift_below_percent: u8,
    pub room_screen_share_percent: u8,
    pub room_screen_recovery_below_percent: u8,
}

pub const GUARD_THRESHOLDS_DEFAULT: GuardThresholds = GuardThresholds {
    start_below_top_percent: 90,
    over_budget_percent: 100,
    recovery_below_percent: 80,
    refusal_lift_below_percent: 90,
    room_screen_share_percent: 50,
    room_screen_recovery_below_percent: 40,
};

pub const GUARD_THRESHOLDS_MIN: GuardThresholds = GuardThresholds {
    start_below_top_percent: 60,
    over_budget_percent: 80,
    recovery_below_percent: 40,
    refusal_lift_below_percent: 60,
    room_screen_share_percent: 20,
    room_screen_recovery_below_percent: 10,
};

pub const GUARD_THRESHOLDS_MAX: GuardThresholds = GuardThresholds {
    start_below_top_percent: 95,
    over_budget_percent: 100,
    recovery_below_percent: 90,
    refusal_lift_below_percent: 95,
    room_screen_share_percent: 80,
    room_screen_recovery_below_percent: 70,
};

const _: () = assert!(GUARD_THRESHOLDS_DEFAULT.consistent());
const _: () = assert!(GUARD_THRESHOLDS_MIN.start_below_top_percent <= 90);
const _: () = assert!(GUARD_THRESHOLDS_MAX.over_budget_percent == 100);

pub const fn clamp_percent(value: u8, low: u8, high: u8) -> u8 {
    if value < low {
        low
    } else if value > high {
        high
    } else {
        value
    }
}

impl GuardThresholds {
    pub const fn consistent(&self) -> bool {
        self.recovery_below_percent < self.start_below_top_percent
            && self.start_below_top_percent < self.over_budget_percent
            && self.refusal_lift_below_percent <= self.start_below_top_percent
            && self.room_screen_recovery_below_percent < self.room_screen_share_percent
    }

    pub const fn clamped(&self) -> Self {
        let low = GUARD_THRESHOLDS_MIN;
        let high = GUARD_THRESHOLDS_MAX;
        Self {
            start_below_top_percent: clamp_percent(
                self.start_below_top_percent,
                low.start_below_top_percent,
                high.start_below_top_percent,
            ),
            over_budget_percent: clamp_percent(
                self.over_budget_percent,
                low.over_budget_percent,
                high.over_budget_percent,
            ),
            recovery_below_percent: clamp_percent(
                self.recovery_below_percent,
                low.recovery_below_percent,
                high.recovery_below_percent,
            ),
            refusal_lift_below_percent: clamp_percent(
                self.refusal_lift_below_percent,
                low.refusal_lift_below_percent,
                high.refusal_lift_below_percent,
            ),
            room_screen_share_percent: clamp_percent(
                self.room_screen_share_percent,
                low.room_screen_share_percent,
                high.room_screen_share_percent,
            ),
            room_screen_recovery_below_percent: clamp_percent(
                self.room_screen_recovery_below_percent,
                low.room_screen_recovery_below_percent,
                high.room_screen_recovery_below_percent,
            ),
        }
    }

    pub const fn usable(&self) -> Self {
        let clamped = self.clamped();
        if clamped.consistent() {
            clamped
        } else {
            GUARD_THRESHOLDS_DEFAULT
        }
    }
}

impl Default for GuardThresholds {
    fn default() -> Self {
        GUARD_THRESHOLDS_DEFAULT
    }
}

pub const PROTECTED_OVER_BUDGET_WINDOWS: u32 = 3;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ContentionPolicy {
    pub ceiling_mode: QosMode,
    pub egress_budget_bps: Option<u64>,
    pub ingress_budget_bps: Option<u64>,
    pub thresholds: GuardThresholds,
    pub protected_share_max_percent: u8,
    pub ingress_reserve_percent: u8,
    pub session_reserve_percent: u8,
}

impl Default for ContentionPolicy {
    fn default() -> Self {
        Self {
            ceiling_mode: QosMode::Observe,
            egress_budget_bps: None,
            ingress_budget_bps: None,
            thresholds: GUARD_THRESHOLDS_DEFAULT,
            protected_share_max_percent: QOS_PROTECTED_SHARE_MAX_PERCENT_DEFAULT,
            ingress_reserve_percent: QOS_INGRESS_RESERVE_PERCENT_DEFAULT,
            session_reserve_percent: QOS_SESSION_RESERVE_PERCENT_DEFAULT,
        }
    }
}

impl ContentionPolicy {
    pub fn node_mode(&self) -> QosMode {
        self.ceiling_mode
    }

    pub fn room_mode(&self, room: &RoomQosPolicy) -> QosMode {
        room.mode
            .map_or(self.ceiling_mode, |mode| mode.min(self.ceiling_mode))
    }

    pub fn session_mode(&self, room: &RoomQosPolicy, session: &SessionContention) -> QosMode {
        session
            .mode
            .or(room.mode)
            .map_or(self.ceiling_mode, |mode| mode.min(self.ceiling_mode))
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum ContentionAction {
    AllocationOrder,
    ViewerAllowance,
    DownlinkImplausible,
    RembPace,
    PublisherLayerWants,
    LayerShed,
    Thinning,
    PliCoalesce,
    GuardStep,
    GuardRecovery,
    GuardStart,
    IngressReserve,
    MakeRoom,
    SessionReserve,
    SpeakerAgeing,
    RoomCeiling,
    RoomBudget,
}

impl ContentionAction {
    pub const ALL: [Self; 17] = [
        Self::AllocationOrder,
        Self::ViewerAllowance,
        Self::DownlinkImplausible,
        Self::RembPace,
        Self::PublisherLayerWants,
        Self::LayerShed,
        Self::Thinning,
        Self::PliCoalesce,
        Self::GuardStep,
        Self::GuardRecovery,
        Self::GuardStart,
        Self::IngressReserve,
        Self::MakeRoom,
        Self::SessionReserve,
        Self::SpeakerAgeing,
        Self::RoomCeiling,
        Self::RoomBudget,
    ];

    pub const fn label(self) -> &'static str {
        match self {
            Self::AllocationOrder => "allocation_order",
            Self::ViewerAllowance => "viewer_allowance",
            Self::DownlinkImplausible => "downlink_implausible",
            Self::RembPace => "remb_pace",
            Self::PublisherLayerWants => "publisher_layer_wants",
            Self::LayerShed => "layer_shed",
            Self::Thinning => "thinning",
            Self::PliCoalesce => "pli_coalesce",
            Self::GuardStep => "guard_step",
            Self::GuardRecovery => "guard_recovery",
            Self::GuardStart => "guard_start",
            Self::IngressReserve => "ingress_reserve",
            Self::MakeRoom => "make_room",
            Self::SessionReserve => "session_reserve",
            Self::SpeakerAgeing => "speaker_ageing",
            Self::RoomCeiling => "room_ceiling",
            Self::RoomBudget => "room_budget",
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ScreenId {
    pub room: Arc<str>,
    pub user_id: Arc<str>,
    pub session_id: Arc<str>,
}

pub const SCREEN_UNCONFIRMED_GRACE: Duration = Duration::from_secs(10);

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct LiveScreen {
    pub user_id: Arc<str>,
    pub session_id: Arc<str>,
    pub class: QosClass,
    pub rate_bps: u64,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct LedgerScreen {
    pub class: QosClass,
    pub granted_bps: u64,
    pub floor_bps: Option<u64>,
    pub rate_bps: Option<u64>,
    pub cap_bps: Option<u64>,
    pub capped_for: Option<u64>,
    pub admission: u64,
    pub unconfirmed_until: Option<Instant>,
}

impl LedgerScreen {
    pub fn current_bps(&self) -> u64 {
        let running = self
            .rate_bps
            .filter(|rate| *rate > 0)
            .unwrap_or(self.granted_bps);
        self.cap_bps.map_or(running, |cap| cap.min(running))
    }

    pub fn stepped_bps(&self) -> Option<u64> {
        let floor_bps = self.floor_bps?;
        let current = self.current_bps();
        let stepped = (current / 2).max(floor_bps);
        (stepped < current).then_some(stepped)
    }
}

#[derive(Clone, Debug, Default)]
pub struct RoomScreenPresence(Arc<AtomicBool>);

impl RoomScreenPresence {
    pub fn occupied(&self) -> bool {
        self.0.load(Ordering::Relaxed)
    }
}

#[derive(Debug, Default)]
pub struct ScreenLedger {
    screens: BTreeMap<ScreenId, LedgerScreen>,
    rooms: HashMap<Arc<str>, HashSet<ScreenId>>,
    capped_by: HashMap<u64, HashSet<ScreenId>>,
    presence: HashMap<Arc<str>, RoomScreenPresence>,
    next_admission: u64,
}

impl ScreenLedger {
    pub fn next_admission(&mut self) -> u64 {
        self.next_admission = self
            .next_admission
            .checked_add(1)
            .expect("screen admission sequence exhausted");
        self.next_admission
    }

    pub fn peek_admission(&self) -> u64 {
        self.next_admission
            .checked_add(1)
            .expect("screen admission sequence exhausted")
    }

    pub fn screens(&self) -> &BTreeMap<ScreenId, LedgerScreen> {
        &self.screens
    }

    pub fn insert(&mut self, id: ScreenId, screen: LedgerScreen) {
        self.remove(&id);
        if let Some(imposer) = screen.capped_for {
            self.capped_by
                .entry(imposer)
                .or_default()
                .insert(id.clone());
        }
        self.rooms
            .entry(Arc::clone(&id.room))
            .or_default()
            .insert(id.clone());
        self.presence
            .entry(Arc::clone(&id.room))
            .or_default()
            .0
            .store(true, Ordering::Relaxed);
        assert!(self.screens.insert(id, screen).is_none());
    }

    pub fn cap(&mut self, id: &ScreenId, cap_bps: u64, imposer: u64) -> Option<u64> {
        let screen = self.screens.get_mut(id)?;
        let running_bps = screen.current_bps();
        if let Some(previous) = screen.capped_for.replace(imposer) {
            unindex_cap(&mut self.capped_by, previous, id);
        }
        screen.cap_bps = Some(cap_bps);
        self.capped_by
            .entry(imposer)
            .or_default()
            .insert(id.clone());
        Some(running_bps)
    }

    fn presence(&mut self, room: &Arc<str>) -> RoomScreenPresence {
        let occupied = self.rooms.contains_key(room);
        let presence = self.presence.entry(Arc::clone(room)).or_default();
        presence.0.store(occupied, Ordering::Relaxed);
        presence.clone()
    }

    fn detach(&mut self, id: &ScreenId) -> bool {
        let Some(removed) = self.screens.remove(id) else {
            return false;
        };
        if let Some(imposer) = removed.capped_for {
            unindex_cap(&mut self.capped_by, imposer, id);
        }
        for victim in self
            .capped_by
            .remove(&removed.admission)
            .unwrap_or_default()
        {
            let screen = self
                .screens
                .get_mut(&victim)
                .expect("a capped screen is in the ledger");
            screen.cap_bps = None;
            screen.capped_for = None;
        }
        true
    }

    fn remove(&mut self, id: &ScreenId) {
        if !self.detach(id) {
            return;
        }
        let bucket = self
            .rooms
            .get_mut(&id.room)
            .expect("a ledger screen is indexed by its room");
        assert!(bucket.remove(id));
        if !bucket.is_empty() {
            return;
        }
        self.rooms.remove(&id.room);
        let Some(presence) = self.presence.get(&id.room) else {
            return;
        };
        presence.0.store(false, Ordering::Relaxed);
        if Arc::strong_count(&presence.0) == 1 {
            self.presence.remove(&id.room);
        }
    }

    fn sync_room(&mut self, room: &Arc<str>, live: &[LiveScreen], now: Instant) {
        let live_keys: HashSet<(&str, &str)> = live
            .iter()
            .map(|screen| (screen.user_id.as_ref(), screen.session_id.as_ref()))
            .collect();
        let ended: Vec<ScreenId> = self
            .rooms
            .get(room)
            .into_iter()
            .flatten()
            .filter(|id| {
                self.screens[*id]
                    .unconfirmed_until
                    .is_none_or(|until| now >= until)
                    && !live_keys.contains(&(id.user_id.as_ref(), id.session_id.as_ref()))
            })
            .cloned()
            .collect();
        for id in ended {
            self.remove(&id);
        }
        for screen in live {
            let id = ScreenId {
                room: Arc::clone(room),
                user_id: Arc::clone(&screen.user_id),
                session_id: Arc::clone(&screen.session_id),
            };
            if let Some(known) = self.screens.get_mut(&id) {
                known.class = screen.class;
                known.rate_bps = Some(screen.rate_bps);
                known.unconfirmed_until = None;
                continue;
            }
            let admission = self.next_admission();
            self.insert(
                id,
                LedgerScreen {
                    class: screen.class,
                    granted_bps: screen.rate_bps,
                    floor_bps: None,
                    rate_bps: Some(screen.rate_bps),
                    cap_bps: None,
                    capped_for: None,
                    admission,
                    unconfirmed_until: None,
                },
            );
        }
    }

    fn forget_room(&mut self, room: &str) {
        if let Some(presence) = self.presence.remove(room) {
            presence.0.store(false, Ordering::Relaxed);
        }
        for id in self.rooms.remove(room).unwrap_or_default() {
            assert!(self.detach(&id));
        }
    }
}

fn unindex_cap(capped_by: &mut HashMap<u64, HashSet<ScreenId>>, imposer: u64, id: &ScreenId) {
    let Some(victims) = capped_by.get_mut(&imposer) else {
        return;
    };
    victims.remove(id);
    if victims.is_empty() {
        capped_by.remove(&imposer);
    }
}

const RESOLVED_MODE_BITS: u32 = 8;
const POLICY_EPOCH_MAX: u64 = u64::MAX >> RESOLVED_MODE_BITS;

const fn mode_bits(mode: QosMode) -> u64 {
    match mode {
        QosMode::Off => 0,
        QosMode::Observe => 1,
        QosMode::Hint => 2,
        QosMode::Enforce => 3,
    }
}

fn mode_from_bits(bits: u64) -> QosMode {
    QosMode::ALL[usize::try_from(bits & 0xf).expect("mode bits fit usize")]
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ResolvedModes {
    pub ceiling: QosMode,
    pub room: QosMode,
}

impl ResolvedModes {
    fn resolve(policy: &ContentionPolicy, room: &RoomQosPolicy) -> Self {
        Self {
            ceiling: policy.node_mode(),
            room: policy.room_mode(room),
        }
    }

    pub fn session(&self, room: &RoomQosPolicy, session: &SessionContention) -> QosMode {
        session
            .mode
            .or(room.mode)
            .map_or(self.ceiling, |mode| mode.min(self.ceiling))
    }

    fn pack(self, epoch: u64) -> u64 {
        assert!(epoch <= POLICY_EPOCH_MAX);
        (epoch << RESOLVED_MODE_BITS) | (mode_bits(self.ceiling) << 4) | mode_bits(self.room)
    }

    fn unpack(packed: u64) -> Self {
        Self {
            ceiling: mode_from_bits(packed >> 4),
            room: mode_from_bits(packed),
        }
    }
}

#[derive(Debug, Default)]
pub struct RoomModeCache(AtomicU64);

impl RoomModeCache {
    pub fn get(&self, node: &Contention, room: &RoomQosPolicy) -> ResolvedModes {
        let packed = self.0.load(Ordering::Relaxed);
        if packed >> RESOLVED_MODE_BITS == node.policy_epoch() {
            return ResolvedModes::unpack(packed);
        }
        self.refresh(node, room)
    }

    pub fn refresh(&self, node: &Contention, room: &RoomQosPolicy) -> ResolvedModes {
        let (epoch, policy) = node.policy_at_epoch();
        let modes = ResolvedModes::resolve(&policy, room);
        self.0.store(modes.pack(epoch), Ordering::Relaxed);
        modes
    }
}

#[derive(Debug)]
pub struct Contention {
    policy: RwLock<ContentionPolicy>,
    policy_epoch: AtomicU64,
    metrics: Arc<SfuQosMetrics>,
    ledger: Mutex<ScreenLedger>,
}

impl Default for Contention {
    fn default() -> Self {
        Self::new(ContentionPolicy::default(), Arc::default())
    }
}

impl Contention {
    pub fn new(policy: ContentionPolicy, metrics: Arc<SfuQosMetrics>) -> Self {
        Self {
            policy: RwLock::new(policy),
            policy_epoch: AtomicU64::new(1),
            metrics,
            ledger: Mutex::new(ScreenLedger::default()),
        }
    }

    pub fn policy(&self) -> ContentionPolicy {
        *self
            .policy
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    pub fn policy_epoch(&self) -> u64 {
        self.policy_epoch.load(Ordering::Relaxed)
    }

    fn policy_at_epoch(&self) -> (u64, ContentionPolicy) {
        let policy = self
            .policy
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        (self.policy_epoch.load(Ordering::Relaxed), *policy)
    }

    pub fn replace_policy(&self, policy: ContentionPolicy) {
        let mut current = self
            .policy
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if *current == policy {
            return;
        }
        *current = policy;
        let previous = self.policy_epoch.fetch_add(1, Ordering::Relaxed);
        assert!(previous < POLICY_EPOCH_MAX);
    }

    pub fn record(&self, action: ContentionAction, applied: bool) {
        self.metrics.contention(action.label(), applied);
    }

    pub fn record_in(&self, action: ContentionAction, mode: QosMode) {
        match mode {
            QosMode::Off => {}
            QosMode::Observe => self.record(action, false),
            QosMode::Hint | QosMode::Enforce => self.record(action, true),
        }
    }

    pub fn count(&self, action: ContentionAction, applied: bool) -> u64 {
        self.metrics.contentions(action.label(), applied)
    }

    pub fn ledger(&self) -> MutexGuard<'_, ScreenLedger> {
        self.ledger
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
    }

    pub fn room_screen_presence(&self, room: &Arc<str>) -> RoomScreenPresence {
        self.ledger().presence(room)
    }

    pub fn screen_cap_bps(&self, id: &ScreenId) -> Option<u32> {
        self.ledger()
            .screens
            .get(id)
            .and_then(|screen| screen.cap_bps)
            .map(|cap| u32::try_from(cap).unwrap_or(u32::MAX))
    }

    pub fn high_class_publishing(&self) -> bool {
        self.ledger()
            .screens
            .values()
            .any(|screen| screen.class.reserved())
    }

    pub fn sync_room_screens(&self, room: &Arc<str>, live: &[LiveScreen], now: Instant) {
        self.ledger().sync_room(room, live, now);
    }

    pub fn forget_room(&self, room: &str) {
        self.ledger().forget_room(room);
    }
}
