// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap};
use std::sync::atomic::{AtomicU64, Ordering};
use std::sync::{Arc, Mutex, MutexGuard};

use crate::qos::mode::QosMode;
use crate::sfu::qos::{
    Contention, ContentionAction, ContentionPolicy, GuardThresholds, PROTECTED_OVER_BUDGET_WINDOWS,
    QosClass, RoomQosPolicy,
};
use crate::sfu::session::{SessionKey, TrackSource, VideoLayer};

pub const EGRESS_BPS_MAX_DEFAULT: u64 = 800_000_000;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum DowngradeReason {
    NodeBudget,
    RoomShare,
    SubscriptionRefused,
}

impl DowngradeReason {
    pub const ALL: [Self; 3] = [Self::NodeBudget, Self::RoomShare, Self::SubscriptionRefused];

    pub const fn label(self) -> &'static str {
        match self {
            Self::NodeBudget => "node_budget",
            Self::RoomShare => "room_share",
            Self::SubscriptionRefused => "subscription_refused",
        }
    }

    const fn slot(self) -> usize {
        match self {
            Self::NodeBudget => 0,
            Self::RoomShare => 1,
            Self::SubscriptionRefused => 2,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct GuardedVideo {
    pub publisher: SessionKey,
    pub subscriber: SessionKey,
    pub source: TrackSource,
}

impl GuardedVideo {
    pub fn new(publisher: SessionKey, subscriber: SessionKey, source: TrackSource) -> Option<Self> {
        if !matches!(source, TrackSource::Camera | TrackSource::ScreenVideo) {
            return None;
        }
        assert_ne!(publisher, subscriber);
        Some(Self {
            publisher,
            subscriber,
            source,
        })
    }

    fn is_screen(&self) -> bool {
        self.source == TrackSource::ScreenVideo
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ReportedVideo {
    pub video: GuardedVideo,
    pub layers: u8,
    pub layer_index: u8,
    pub rate_bps: u64,
    pub layer_rates_bps: Vec<u64>,
}

impl ReportedVideo {
    pub fn top_rate_bps(&self) -> u64 {
        self.layer_rates_bps.first().copied().unwrap_or(0)
    }
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct RoomEgressReport {
    pub videos: Vec<ReportedVideo>,
    pub classes: HashMap<GuardedVideo, QosClass>,
    pub ingress_bps: u64,
    pub policy: RoomQosPolicy,
}

impl RoomEgressReport {
    pub fn new(videos: Vec<ReportedVideo>) -> Self {
        Self {
            videos,
            ..Self::default()
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct VideoCap {
    pub steps_down: u8,
    pub refused: bool,
}

#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct ChannelEgressView {
    pub(super) conserve_audio: bool,
    caps: HashMap<GuardedVideo, VideoCap>,
    start_below_top: bool,
    refuse_new: bool,
}

impl ChannelEgressView {
    pub fn admits_padding(&self) -> bool {
        !self.start_below_top && !self.refuse_new
    }

    pub fn admits(&self, video: &GuardedVideo) -> bool {
        match self.caps.get(video) {
            Some(cap) => !cap.refused,
            None => !self.refuse_new,
        }
    }

    pub fn steps_down(&self, video: &GuardedVideo) -> u8 {
        match self.caps.get(video) {
            Some(cap) => cap.steps_down,
            None => u8::from(self.start_below_top && video.is_screen()),
        }
    }
}

pub fn quality_ceiling(layers: &[VideoLayer], steps_down: u8) -> u8 {
    if steps_down == 0 {
        return u8::MAX;
    }
    let qualities = active_qualities(layers);
    let Some(last) = qualities.len().checked_sub(1) else {
        return u8::MAX;
    };
    qualities[usize::from(steps_down).min(last)]
}

pub fn active_qualities(layers: &[VideoLayer]) -> Vec<u8> {
    let mut qualities: Vec<u8> = layers
        .iter()
        .filter(|layer| layer.active)
        .map(|layer| layer.quality)
        .collect();
    qualities.sort_unstable_by(|left, right| right.cmp(left));
    qualities.dedup();
    qualities
}

#[derive(Clone, Debug)]
struct Tracked {
    cap: VideoCap,
    room_capped: bool,
    budget_capped: bool,
    class: QosClass,
    order: u64,
    layers: u8,
    layer_index: u8,
    rate_bps: u64,
    layer_rates_bps: Vec<u64>,
}

impl Tracked {
    fn lift_rate_bps(&self) -> u64 {
        let top = self.layer_rates_bps.first().copied().unwrap_or(0);
        usize::from(self.cap.steps_down)
            .checked_sub(1)
            .and_then(|index| self.layer_rates_bps.get(index).copied())
            .filter(|rate| *rate > 0)
            .unwrap_or(top)
    }

    fn lowest_index(&self) -> u8 {
        self.layers - 1
    }

    fn effective_index(&self) -> u8 {
        self.cap.steps_down.max(self.layer_index)
    }

    fn can_step_down(&self) -> bool {
        !self.cap.refused && self.effective_index() < self.lowest_index()
    }

    fn step_down(&mut self) {
        assert!(self.can_step_down());
        self.cap.steps_down = self.effective_index() + 1;
    }
}

#[derive(Clone, Debug, PartialEq, Eq, PartialOrd, Ord)]
struct TrackedId {
    channel: Arc<str>,
    video: GuardedVideo,
}

#[derive(Clone, Copy, Debug, Default)]
struct RoomGuard {
    policy: RoomQosPolicy,
    ingress_bps: u64,
}

#[derive(Clone, Copy, Debug)]
struct Protection {
    active: bool,
    exhausted: bool,
}

#[derive(Debug)]
pub struct EgressGuard {
    conserve_audio: bool,
    env_budget_bps: u64,
    budget_bps: u64,
    estimate_bps: u64,
    refusing: bool,
    next_order: u64,
    over_windows: u32,
    policy: ContentionPolicy,
    qos: Arc<Contention>,
    channels: BTreeMap<Arc<str>, BTreeMap<GuardedVideo, Tracked>>,
    protected_bps: u128,
    rooms: BTreeMap<Arc<str>, RoomGuard>,
    downgrades: [u64; DowngradeReason::ALL.len()],
}

impl EgressGuard {
    pub fn new(budget_bps: u64) -> Self {
        Self::with_qos(budget_bps, Arc::new(Contention::default()))
    }

    pub fn with_qos(budget_bps: u64, qos: Arc<Contention>) -> Self {
        assert!(budget_bps > 0);
        let policy = qos.policy();
        let mut guard = Self {
            env_budget_bps: budget_bps,
            conserve_audio: false,
            budget_bps,
            estimate_bps: 0,
            refusing: false,
            next_order: 0,
            over_windows: 0,
            policy,
            qos,
            channels: BTreeMap::new(),
            protected_bps: 0,
            rooms: BTreeMap::new(),
            downgrades: [0; DowngradeReason::ALL.len()],
        };
        guard.apply_policy(policy);
        guard
    }

    pub fn apply_policy(&mut self, policy: ContentionPolicy) {
        self.policy = policy;
        self.budget_bps = if policy.node_mode().orders_contention() {
            policy
                .egress_budget_bps
                .map_or(self.env_budget_bps, |bps| bps.min(self.env_budget_bps))
        } else {
            self.env_budget_bps
        };
        assert!(self.budget_bps > 0);
    }

    fn mode(&self) -> QosMode {
        self.policy.node_mode()
    }

    fn thresholds(&self) -> GuardThresholds {
        if self.mode().orders_contention() {
            self.policy.thresholds
        } else {
            GuardThresholds::default()
        }
    }

    pub fn budget_bps(&self) -> u64 {
        self.budget_bps
    }

    pub fn downgrades(&self, reason: DowngradeReason) -> u64 {
        self.downgrades[reason.slot()]
    }

    pub fn refusing(&self) -> bool {
        self.refusing
    }

    fn at_or_above(&self, percent: u8) -> bool {
        u128::from(self.estimate_bps) * 100 >= u128::from(self.budget_bps) * u128::from(percent)
    }

    fn below(&self, percent: u8) -> bool {
        !self.at_or_above(percent)
    }

    fn share_bps(&self, percent: u8) -> u64 {
        u64::try_from(u128::from(self.budget_bps) * u128::from(percent) / 100)
            .expect("a share of the budget fits u64")
    }

    fn count(&mut self, reason: DowngradeReason) {
        self.downgrades[reason.slot()] += 1;
    }

    fn record(&self, action: ContentionAction, mode: QosMode) {
        self.qos.record_in(action, mode);
    }

    fn next_order(&mut self) -> u64 {
        let order = self.next_order;
        self.next_order = order.checked_add(1).expect("egress order exhausted");
        order
    }

    pub fn report(&mut self, channel: &Arc<str>, videos: Vec<ReportedVideo>) -> ChannelEgressView {
        self.report_room(channel, RoomEgressReport::new(videos))
    }

    pub fn report_room(
        &mut self,
        channel: &Arc<str>,
        report: RoomEgressReport,
    ) -> ChannelEgressView {
        let RoomEgressReport {
            videos,
            classes,
            ingress_bps,
            policy,
        } = report;
        let previous = self.take_channel(channel);
        let thresholds = self.thresholds();
        let mut room_screen_bps: u64 = videos
            .iter()
            .filter(|reported| reported.video.is_screen() && previous.contains_key(&reported.video))
            .map(|reported| reported.rate_bps)
            .fold(0, u64::saturating_add);
        let room_share_bps = self.share_bps(thresholds.room_screen_share_percent);
        let mut protection = None;
        let mut next = BTreeMap::new();
        for reported in videos {
            assert!(reported.layers > 0);
            assert!(reported.layer_index < reported.layers);
            let class = classes.get(&reported.video).copied().unwrap_or_default();
            let tracked = match previous.get(&reported.video) {
                Some(known) => {
                    let steps_down = known.cap.steps_down.min(reported.layers - 1);
                    Tracked {
                        cap: VideoCap {
                            steps_down,
                            refused: known.cap.refused,
                        },
                        room_capped: known.room_capped && steps_down > 0,
                        budget_capped: known.budget_capped && steps_down > 0,
                        class,
                        order: known.order,
                        layers: reported.layers,
                        layer_index: reported.layer_index,
                        rate_bps: reported.rate_bps,
                        layer_rates_bps: reported.layer_rates_bps.clone(),
                    }
                }
                None => {
                    let (cap, room_capped) = self.initial_cap(
                        &reported,
                        class,
                        room_screen_bps,
                        room_share_bps,
                        &mut protection,
                    );
                    if reported.video.is_screen() && cap == VideoCap::default() {
                        room_screen_bps = room_screen_bps.saturating_add(reported.top_rate_bps());
                    }
                    Tracked {
                        cap,
                        room_capped,
                        budget_capped: false,
                        class,
                        order: self.next_order(),
                        layers: reported.layers,
                        layer_index: reported.layer_index,
                        rate_bps: reported.rate_bps,
                        layer_rates_bps: reported.layer_rates_bps.clone(),
                    }
                }
            };
            assert!(next.insert(reported.video, tracked).is_none());
        }
        let view = self.view_of(&next);
        if next.is_empty() {
            self.rooms.remove(channel);
        } else {
            self.put_channel(channel, next);
            self.rooms.insert(
                Arc::clone(channel),
                RoomGuard {
                    policy,
                    ingress_bps,
                },
            );
        }
        view
    }

    fn tracked_protected_bps(tracked: &BTreeMap<GuardedVideo, Tracked>) -> u128 {
        tracked
            .values()
            .filter(|tracked| tracked.class.protected())
            .map(|tracked| u128::from(tracked.rate_bps))
            .sum()
    }

    fn recount_protected_bps(&self) -> u128 {
        self.channels
            .values()
            .map(Self::tracked_protected_bps)
            .sum()
    }

    fn take_channel(&mut self, channel: &str) -> BTreeMap<GuardedVideo, Tracked> {
        let Some(tracked) = self.channels.remove(channel) else {
            return BTreeMap::new();
        };
        self.protected_bps = self
            .protected_bps
            .checked_sub(Self::tracked_protected_bps(&tracked))
            .expect("the protected egress total covers every tracked channel");
        debug_assert_eq!(self.protected_bps, self.recount_protected_bps());
        tracked
    }

    fn put_channel(&mut self, channel: &Arc<str>, tracked: BTreeMap<GuardedVideo, Tracked>) {
        assert!(!tracked.is_empty());
        self.protected_bps += Self::tracked_protected_bps(&tracked);
        assert!(self.channels.insert(Arc::clone(channel), tracked).is_none());
        debug_assert_eq!(self.protected_bps, self.recount_protected_bps());
    }

    fn protection(&self) -> Protection {
        let share = self.share_bps(self.policy.protected_share_max_percent);
        Protection {
            active: self.protected_bps < u128::from(share),
            exhausted: self.over_windows > PROTECTED_OVER_BUDGET_WINDOWS,
        }
    }

    fn initial_cap(
        &mut self,
        reported: &ReportedVideo,
        class: QosClass,
        room_screen_bps: u64,
        room_share_bps: u64,
        protection: &mut Option<Protection>,
    ) -> (VideoCap, bool) {
        if self.refusing {
            self.count(DowngradeReason::SubscriptionRefused);
            let refused = VideoCap {
                steps_down: 0,
                refused: true,
            };
            return (refused, false);
        }
        if reported.layers < 2 || !reported.video.is_screen() {
            return (VideoCap::default(), false);
        }
        let below_top = VideoCap {
            steps_down: 1,
            refused: false,
        };
        let mode = self.mode();
        if self.at_or_above(self.thresholds().start_below_top_percent) {
            if class.protected() && protection.get_or_insert_with(|| self.protection()).active {
                self.record(ContentionAction::GuardStart, mode);
                if mode.orders_contention() {
                    return (VideoCap::default(), false);
                }
            }
            self.count(DowngradeReason::NodeBudget);
            return (below_top, false);
        }
        if room_screen_bps.saturating_add(reported.top_rate_bps()) > room_share_bps {
            self.count(DowngradeReason::RoomShare);
            return (below_top, true);
        }
        (VideoCap::default(), false)
    }

    fn view_of(&self, tracked: &BTreeMap<GuardedVideo, Tracked>) -> ChannelEgressView {
        ChannelEgressView {
            caps: tracked
                .iter()
                .map(|(video, tracked)| (video.clone(), tracked.cap))
                .collect(),
            start_below_top: self.at_or_above(self.thresholds().start_below_top_percent),
            refuse_new: self.refusing,
            conserve_audio: self.conserve_audio,
        }
    }

    pub fn view(&self, channel: &str) -> ChannelEgressView {
        match self.channels.get(channel) {
            Some(tracked) => self.view_of(tracked),
            None => self.view_of(&BTreeMap::new()),
        }
    }

    pub fn forget_channel(&mut self, channel: &str) {
        self.take_channel(channel);
        self.rooms.remove(channel);
    }

    pub fn window(&mut self, estimate_bps: u64) {
        self.apply_policy(self.qos.policy());
        self.estimate_bps = estimate_bps;
        let thresholds = self.thresholds();
        let scale = if self.conserve_audio { 200 } else { 100 };
        self.conserve_audio = u128::from(estimate_bps) * scale
            >= u128::from(self.budget_bps) * u128::from(thresholds.start_below_top_percent);
        if self.refusing && self.below(thresholds.refusal_lift_below_percent) {
            self.refusing = false;
            for tracked in self.channels.values_mut().flat_map(BTreeMap::values_mut) {
                tracked.cap.refused = false;
            }
        }
        let mut stepped = self.enforce_room_shares();
        stepped.extend(self.enforce_room_budgets(&stepped));
        if self.at_or_above(thresholds.over_budget_percent) {
            self.over_windows = self.over_windows.saturating_add(1);
            self.enforce_node_budget(&stepped);
        } else {
            self.over_windows = 0;
            if self.below(thresholds.recovery_below_percent) {
                self.recover_one_step();
            }
        }
    }

    fn room_screen_bps(tracked: &BTreeMap<GuardedVideo, Tracked>) -> u64 {
        tracked
            .iter()
            .filter(|(video, _)| video.is_screen())
            .map(|(_, tracked)| tracked.rate_bps)
            .fold(0, u64::saturating_add)
    }

    fn room_egress_bps(tracked: &BTreeMap<GuardedVideo, Tracked>) -> u64 {
        tracked
            .values()
            .map(|tracked| tracked.rate_bps)
            .fold(0, u64::saturating_add)
    }

    fn enforce_room_shares(&mut self) -> Vec<TrackedId> {
        let share_bps = self.share_bps(self.thresholds().room_screen_share_percent);
        let mut stepped = Vec::new();
        for (channel, tracked) in &mut self.channels {
            if Self::room_screen_bps(tracked) <= share_bps {
                continue;
            }
            let candidate = tracked
                .iter_mut()
                .filter(|(video, tracked)| video.is_screen() && tracked.can_step_down())
                .max_by(|(_, left), (_, right)| {
                    left.rate_bps
                        .cmp(&right.rate_bps)
                        .then_with(|| right.order.cmp(&left.order))
                });
            if let Some((video, tracked)) = candidate {
                tracked.step_down();
                tracked.room_capped = true;
                stepped.push(TrackedId {
                    channel: Arc::clone(channel),
                    video: video.clone(),
                });
            }
        }
        for _ in &stepped {
            self.count(DowngradeReason::RoomShare);
        }
        stepped
    }

    fn room_over_budget(&self, channel: &str, tracked: &BTreeMap<GuardedVideo, Tracked>) -> bool {
        let Some(room) = self.rooms.get(channel) else {
            return false;
        };
        room.policy
            .egress_budget_bps
            .is_some_and(|budget| Self::room_egress_bps(tracked) > budget)
            || room
                .policy
                .ingress_budget_bps
                .is_some_and(|budget| room.ingress_bps > budget)
    }

    fn enforce_room_budgets(&mut self, stepped: &[TrackedId]) -> Vec<TrackedId> {
        let mut budget_stepped = Vec::new();
        let over: Vec<(Arc<str>, QosMode)> = self
            .channels
            .iter()
            .filter(|(channel, tracked)| self.room_over_budget(channel, tracked))
            .map(|(channel, _)| {
                let policy = self.rooms.get(channel).map(|room| room.policy);
                (
                    Arc::clone(channel),
                    self.policy.room_mode(&policy.unwrap_or_default()),
                )
            })
            .collect();
        for (channel, mode) in over {
            if mode == QosMode::Off {
                continue;
            }
            let victim = self.channels.get(&channel).and_then(|tracked| {
                tracked
                    .iter()
                    .filter(|(video, tracked)| {
                        tracked.can_step_down()
                            && !stepped
                                .iter()
                                .any(|id| id.channel == channel && &id.video == *video)
                    })
                    .min_by(|(left_video, left), (right_video, right)| {
                        victim_order(
                            (left_video, left, left.class),
                            (right_video, right, right.class),
                        )
                    })
                    .map(|(video, _)| video.clone())
            });
            let Some(video) = victim else {
                continue;
            };
            self.record(ContentionAction::RoomBudget, mode);
            if !mode.orders_contention() {
                continue;
            }
            let id = TrackedId {
                channel: Arc::clone(&channel),
                video,
            };
            let tracked = self.tracked_mut(&id);
            tracked.step_down();
            tracked.budget_capped = true;
            budget_stepped.push(id);
        }
        budget_stepped
    }

    fn enforce_node_budget(&mut self, stepped: &[TrackedId]) {
        let legacy = [TrackSource::ScreenVideo, TrackSource::Camera]
            .into_iter()
            .find_map(|source| self.largest_oldest(source, stepped));
        let mode = self.mode();
        let classed = self.classed_victim(stepped);
        if mode != QosMode::Off && classed != legacy {
            self.record(ContentionAction::GuardStep, mode);
        }
        let candidate = if mode.orders_contention() {
            classed
        } else {
            legacy
        };
        match candidate {
            Some(id) => {
                self.tracked_mut(&id).step_down();
                self.count(DowngradeReason::NodeBudget);
            }
            None if stepped.is_empty() => self.refusing = true,
            None => {}
        }
    }

    fn largest_oldest(&self, source: TrackSource, stepped: &[TrackedId]) -> Option<TrackedId> {
        self.channels
            .iter()
            .flat_map(|(channel, tracked)| {
                tracked
                    .iter()
                    .map(move |(video, tracked)| (channel, video, tracked))
            })
            .filter(|(channel, video, tracked)| {
                video.source == source
                    && tracked.can_step_down()
                    && !stepped
                        .iter()
                        .any(|id| &id.channel == *channel && &id.video == *video)
            })
            .max_by(|(_, _, left), (_, _, right)| {
                left.rate_bps
                    .cmp(&right.rate_bps)
                    .then_with(|| right.order.cmp(&left.order))
            })
            .map(|(channel, video, _)| TrackedId {
                channel: Arc::clone(channel),
                video: video.clone(),
            })
    }

    fn classed_victim(&self, stepped: &[TrackedId]) -> Option<TrackedId> {
        let protection = self.protection();
        let rank = |class: QosClass| {
            if !class.protected() || protection.exhausted {
                class
            } else {
                class.min(QosClass::STANDARD)
            }
        };
        self.channels
            .iter()
            .flat_map(|(channel, tracked)| {
                tracked
                    .iter()
                    .map(move |(video, tracked)| (channel, video, tracked))
            })
            .filter(|(channel, video, tracked)| {
                tracked.can_step_down()
                    && !(tracked.class.protected() && protection.active && !protection.exhausted)
                    && !stepped
                        .iter()
                        .any(|id| &id.channel == *channel && &id.video == *video)
            })
            .min_by(|(_, left_video, left), (_, right_video, right)| {
                victim_order(
                    (left_video, left, rank(left.class)),
                    (right_video, right, rank(right.class)),
                )
            })
            .map(|(channel, video, _)| TrackedId {
                channel: Arc::clone(channel),
                video: video.clone(),
            })
    }

    fn recover_one_step(&mut self) {
        let thresholds = self.thresholds();
        let room_recovery_bps = self.share_bps(thresholds.room_screen_recovery_below_percent);
        let room_share_bps = self.share_bps(thresholds.room_screen_share_percent);
        let rooms = &self.rooms;
        let candidates: Vec<(TrackedId, QosClass, bool, u64)> = self
            .channels
            .iter()
            .flat_map(|(channel, tracked)| {
                let room_bps = Self::room_screen_bps(tracked);
                let room_egress_bps = Self::room_egress_bps(tracked);
                let room = rooms.get(channel).copied().unwrap_or_default();
                tracked
                    .iter()
                    .filter(move |(video, tracked)| {
                        tracked.cap.steps_down > 0
                            && !tracked.cap.refused
                            && (!video.is_screen()
                                || Self::room_allows_lift(
                                    tracked,
                                    room_bps,
                                    room_recovery_bps,
                                    room_share_bps,
                                ))
                            && Self::room_budget_allows_lift(tracked, &room, room_egress_bps)
                    })
                    .map(move |(video, tracked)| {
                        (
                            TrackedId {
                                channel: Arc::clone(channel),
                                video: video.clone(),
                            },
                            tracked.class,
                            video.is_screen(),
                            tracked.order,
                        )
                    })
            })
            .collect();
        let legacy = candidates
            .iter()
            .min_by(|left, right| left.2.cmp(&right.2).then_with(|| left.3.cmp(&right.3)))
            .map(|candidate| candidate.0.clone());
        let classed = candidates
            .iter()
            .min_by(|left, right| {
                right
                    .1
                    .cmp(&left.1)
                    .then_with(|| left.2.cmp(&right.2))
                    .then_with(|| left.3.cmp(&right.3))
            })
            .map(|candidate| candidate.0.clone());
        let mode = self.mode();
        if mode != QosMode::Off && classed != legacy {
            self.record(ContentionAction::GuardRecovery, mode);
        }
        let candidate = if mode.orders_contention() {
            classed
        } else {
            legacy
        };
        if let Some(id) = candidate {
            let tracked = self.tracked_mut(&id);
            tracked.cap.steps_down -= 1;
            tracked.room_capped &= tracked.cap.steps_down > 0;
            tracked.budget_capped &= tracked.cap.steps_down > 0;
        }
    }

    fn room_allows_lift(
        tracked: &Tracked,
        room_bps: u64,
        room_recovery_bps: u64,
        room_share_bps: u64,
    ) -> bool {
        if tracked.room_capped {
            return room_bps < room_recovery_bps;
        }
        room_bps
            .saturating_sub(tracked.rate_bps)
            .saturating_add(tracked.lift_rate_bps())
            <= room_share_bps
    }

    fn room_budget_allows_lift(tracked: &Tracked, room: &RoomGuard, room_egress_bps: u64) -> bool {
        if !tracked.budget_capped {
            return true;
        }
        let egress_fits = room.policy.egress_budget_bps.is_none_or(|budget| {
            room_egress_bps
                .saturating_sub(tracked.rate_bps)
                .saturating_add(tracked.lift_rate_bps())
                <= budget
        });
        let ingress_fits = room
            .policy
            .ingress_budget_bps
            .is_none_or(|budget| room.ingress_bps <= budget);
        egress_fits && ingress_fits
    }

    fn tracked_mut(&mut self, id: &TrackedId) -> &mut Tracked {
        self.channels
            .get_mut(&id.channel)
            .and_then(|tracked| tracked.get_mut(&id.video))
            .expect("a chosen egress subscription is tracked")
    }
}

fn victim_order(
    left: (&GuardedVideo, &Tracked, QosClass),
    right: (&GuardedVideo, &Tracked, QosClass),
) -> std::cmp::Ordering {
    let (left_video, left, left_class) = left;
    let (right_video, right, right_class) = right;
    left_class
        .cmp(&right_class)
        .then_with(|| right_video.is_screen().cmp(&left_video.is_screen()))
        .then_with(|| right.rate_bps.cmp(&left.rate_bps))
        .then_with(|| left.order.cmp(&right.order))
}

#[derive(Debug)]
pub struct EgressBudget {
    estimate_bps: AtomicU64,
    transfer_bytes: AtomicU64,
    qos: Arc<Contention>,
    guard: Mutex<EgressGuard>,
}

impl EgressBudget {
    pub fn new(budget_bps: u64) -> Self {
        Self::with_qos(budget_bps, Arc::new(Contention::default()))
    }

    pub fn with_qos(budget_bps: u64, qos: Arc<Contention>) -> Self {
        Self {
            estimate_bps: AtomicU64::new(0),
            transfer_bytes: AtomicU64::new(0),
            guard: Mutex::new(EgressGuard::with_qos(budget_bps, Arc::clone(&qos))),
            qos,
        }
    }

    fn guard(&self) -> MutexGuard<'_, EgressGuard> {
        self.guard.lock().expect("egress guard lock poisoned")
    }

    pub fn qos(&self) -> &Arc<Contention> {
        &self.qos
    }

    pub fn budget_bps(&self) -> u64 {
        self.guard().budget_bps()
    }

    pub fn estimate_bps(&self) -> u64 {
        self.estimate_bps.load(Ordering::Relaxed)
    }

    pub fn transfer_bytes(&self) -> u64 {
        self.transfer_bytes.load(Ordering::Relaxed)
    }

    pub fn downgrades(&self, reason: DowngradeReason) -> u64 {
        self.guard().downgrades(reason)
    }

    pub fn record_window(&self, estimate_bps: u64) {
        self.estimate_bps.store(estimate_bps, Ordering::Relaxed);
        self.guard().window(estimate_bps);
    }

    pub fn record_transfer(&self, bytes_total: u64) {
        self.transfer_bytes
            .fetch_max(bytes_total, Ordering::Relaxed);
    }

    pub fn report(&self, channel: &Arc<str>, videos: Vec<ReportedVideo>) -> ChannelEgressView {
        self.guard().report(channel, videos)
    }

    pub fn report_room(&self, channel: &Arc<str>, report: RoomEgressReport) -> ChannelEgressView {
        self.guard().report_room(channel, report)
    }

    pub fn forget_channel(&self, channel: &str) {
        self.guard().forget_channel(channel);
        self.qos.forget_room(channel);
    }
}

impl Default for EgressBudget {
    fn default() -> Self {
        Self::new(EGRESS_BPS_MAX_DEFAULT)
    }
}
