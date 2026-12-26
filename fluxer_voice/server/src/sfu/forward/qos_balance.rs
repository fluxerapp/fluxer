// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cmp::Ordering;

use super::layer_switch::PublisherMediaHandleKey;
use super::*;
use crate::qos::mode::{Level, QosMode};
use crate::sfu::egress_budget::{GuardedVideo, RoomEgressReport, active_qualities};
use crate::sfu::ingress_qos::LayerIngress;
use crate::sfu::qos::{
    Contention, ContentionAction, LiveScreen, QosClass, RoomModeCache, RoomQosPolicy,
    RoomScreenPresence, ScreenId, SessionContention,
};

pub(super) const POLICED_PLI_COALESCE_INTERVAL: Duration = Duration::from_secs(2);
const PACE_PERMILLE_FULL: u16 = 1_000;
const DOWNLINK_IMPLAUSIBLE_FACTOR: u64 = 4;
const DOWNLINK_IMPLAUSIBLE_FLOOR_BPS: u64 = 1_000_000;
const DOWNLINK_IMPLAUSIBLE_LOSS_FRACTION: u8 = 26;
const DOWNLINK_IMPLAUSIBLE_AFTER: Duration = Duration::from_secs(30);
const DOWNLINK_IMPLAUSIBLE_DECAY: Duration = Duration::from_secs(300);

const _: () = assert!(DOWNLINK_IMPLAUSIBLE_AFTER.as_secs() < DOWNLINK_IMPLAUSIBLE_DECAY.as_secs());
const _: () = assert!(
    POLICED_PLI_COALESCE_INTERVAL.as_millis() >= KEYFRAME_PLI_COALESCE_INTERVAL.as_millis()
);

#[derive(Debug, Default)]
pub(super) struct DownlinkPlausibility {
    delivered_max_bps: u64,
    claim_since: Option<Instant>,
    loss_since: Option<Instant>,
    flagged_until: Option<Instant>,
}

impl DownlinkPlausibility {
    pub(super) fn observe_loss(&mut self, fraction_lost: u8, now: Instant) {
        if fraction_lost >= DOWNLINK_IMPLAUSIBLE_LOSS_FRACTION {
            self.loss_since.get_or_insert(now);
        } else {
            self.loss_since = None;
        }
    }

    fn observe(&mut self, claimed_bps: u64, delivered_bps: Option<u64>, now: Instant) -> bool {
        if let Some(delivered) = delivered_bps
            && self.loss_since.is_none()
        {
            self.delivered_max_bps = self.delivered_max_bps.max(delivered);
        }
        if self.flagged_until.is_some_and(|until| now >= until) {
            self.flagged_until = None;
        }
        let plausible_bps = self
            .delivered_max_bps
            .max(DOWNLINK_IMPLAUSIBLE_FLOOR_BPS)
            .saturating_mul(DOWNLINK_IMPLAUSIBLE_FACTOR);
        if claimed_bps <= plausible_bps {
            self.claim_since = None;
            return false;
        }
        let claim_since = *self.claim_since.get_or_insert(now);
        let sustained = |since: Instant| {
            now.checked_duration_since(since)
                .is_some_and(|elapsed| elapsed >= DOWNLINK_IMPLAUSIBLE_AFTER)
        };
        let corroborated = self.loss_since.is_some_and(sustained);
        if !sustained(claim_since) || !corroborated || self.flagged_until.is_some() {
            return false;
        }
        self.flagged_until = Some(now + DOWNLINK_IMPLAUSIBLE_DECAY);
        true
    }
}

pub(super) struct ChannelQos {
    node: Arc<Contention>,
    key: Option<Arc<str>>,
    room: RoomQosPolicy,
    modes: RoomModeCache,
    screens: RoomScreenPresence,
    pub(super) env_ceiling_bps: u32,
    pub(super) policed: HashMap<PublisherMediaKey, Vec<u32>>,
}

impl ChannelQos {
    pub(super) fn new(env_ceiling_bps: u32) -> Self {
        let qos = Self {
            node: Arc::new(Contention::default()),
            key: None,
            room: RoomQosPolicy::default(),
            modes: RoomModeCache::default(),
            screens: RoomScreenPresence::default(),
            env_ceiling_bps,
            policed: HashMap::new(),
        };
        qos.modes.refresh(&qos.node, &qos.room);
        qos
    }

    pub(super) fn node(&self) -> &Arc<Contention> {
        &self.node
    }

    fn attach(&mut self, key: &Arc<str>, node: Arc<Contention>) {
        self.screens = node.room_screen_presence(key);
        self.key = Some(Arc::clone(key));
        self.node = node;
        self.modes.refresh(&self.node, &self.room);
    }

    fn set_room(&mut self, room: RoomQosPolicy) -> bool {
        if self.room == room {
            return false;
        }
        self.room = room;
        self.modes.refresh(&self.node, &self.room);
        true
    }

    pub(super) fn room_mode(&self) -> QosMode {
        self.modes.get(&self.node, &self.room).room
    }

    fn session_mode(&self, session: &SessionContention) -> QosMode {
        self.modes
            .get(&self.node, &self.room)
            .session(&self.room, session)
    }

    pub(super) fn record(&self, action: ContentionAction, mode: QosMode) {
        self.node.record_in(action, mode);
    }
}

pub(super) fn qos_allocation_priority(
    left: &VideoAllocationPlan,
    right: &VideoAllocationPlan,
) -> Ordering {
    right
        .want_quality
        .cmp(&left.want_quality)
        .then_with(|| right.demand.weight.cmp(&left.demand.weight))
        .then_with(|| right.publisher_class.cmp(&left.publisher_class))
        .then_with(|| video_allocation_priority(left, right))
}

fn paced_bps(grant_bps: u32, pace_permille: u16) -> u32 {
    if pace_permille == 0 || pace_permille >= PACE_PERMILLE_FULL {
        return grant_bps;
    }
    let paced = u64::from(grant_bps) * u64::from(pace_permille) / u64::from(PACE_PERMILLE_FULL);
    u32::try_from(paced)
        .expect("a paced grant fits u32")
        .max(BITRATE_BPS_FLOOR)
}

pub(super) fn thin_temporal_target(
    temporal_ids: u8,
    droppable_seen: bool,
    framerate: u32,
    target_framerate: u32,
) -> Option<u8> {
    if target_framerate == 0 || !droppable_seen {
        return None;
    }
    if framerate != 0 && framerate <= target_framerate {
        return None;
    }
    if temporal_ids == 0 {
        return Some(0);
    }
    let top =
        u8::try_from(u8::BITS - 1 - temporal_ids.leading_zeros()).expect("a temporal id fits u8");
    if framerate == 0 {
        return Some(top.saturating_sub(1));
    }
    (0..top)
        .rev()
        .find(|target| framerate >> (top - target) <= target_framerate)
        .or(Some(0))
}

fn layer_thin_target(layer: &mut LayerIngress, target_framerate: u32, now: Instant) -> Option<u8> {
    let framerate = layer.frames.last_window(now).framerate();
    thin_temporal_target(
        layer.temporal_ids,
        layer.droppable_seen,
        framerate,
        target_framerate,
    )
}

impl Channel {
    pub(super) fn attach_qos(&mut self, key: &Arc<str>, node: Arc<Contention>) {
        self.qos.attach(key, node);
    }

    pub(super) fn qos_contention(&self, key: &SessionKey) -> SessionContention {
        self.sessions
            .get(key)
            .map(|session| session.contention)
            .unwrap_or_default()
    }

    pub(super) fn qos_class(&self, key: &SessionKey) -> QosClass {
        self.qos_contention(key).class
    }

    pub(super) fn edge_class(&self, publisher: &SessionKey, subscriber: &SessionKey) -> QosClass {
        let audience = self
            .sessions
            .get(subscriber)
            .is_some_and(|session| session.ingress_limit.listen_only());
        if audience {
            QosClass::BACKGROUND
        } else {
            self.qos_class(publisher).max(self.qos_class(subscriber))
        }
    }

    pub(super) fn qos_session_mode(&self, key: &SessionKey) -> QosMode {
        self.qos.session_mode(&self.qos_contention(key))
    }

    pub fn set_session_contention(
        &mut self,
        key: &SessionKey,
        contention: SessionContention,
    ) -> bool {
        let Some(session) = self.sessions.get_mut(key) else {
            return false;
        };
        if session.contention == contention {
            return true;
        }
        session.contention = contention;
        self.audio_forward.invalidate();
        self.video.reconciliation_requested = true;
        self.qos_source_changed(key);
        true
    }

    pub fn set_room_qos(&mut self, policy: RoomQosPolicy) {
        if !self.qos.set_room(policy) {
            return;
        }
        self.apply_room_ceiling();
        self.audio_forward.invalidate();
        self.mark_video_admission_structure_changed();
    }

    pub fn room_qos(&self) -> RoomQosPolicy {
        self.qos.room
    }

    pub(super) fn apply_room_ceiling(&mut self) {
        let env = self.qos.env_ceiling_bps;
        let mode = self.qos.room_mode();
        let room = self
            .qos
            .room
            .video_ceiling_bps
            .map(|ceiling| ceiling.clamp(CHANNEL_BITRATE_CEILING_BPS_MIN, env));
        if room.is_some_and(|ceiling| ceiling != env) {
            self.qos.record(ContentionAction::RoomCeiling, mode);
        }
        self.feedback.bitrate_ceiling_bps = match room {
            Some(ceiling) if mode.orders_contention() => ceiling,
            _ => env,
        };
    }

    pub(super) fn qos_source_changed(&mut self, publisher: &SessionKey) {
        let now = crate::clock::now();
        for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
            self.apply_source_qos(publisher, source, now);
        }
        self.video.reconciliation_requested = true;
    }

    pub(super) fn apply_source_qos(
        &mut self,
        publisher: &SessionKey,
        source: TrackSource,
        now: Instant,
    ) {
        let Some(publisher_handle) = self.sessions.handle_for_key(publisher) else {
            return;
        };
        self.apply_source_thinning(publisher, publisher_handle, source, now);
        self.apply_source_policing(publisher, source);
    }

    fn apply_source_thinning(
        &mut self,
        publisher: &SessionKey,
        publisher_handle: SessionHandle,
        source: TrackSource,
        now: Instant,
    ) {
        let media = PublisherMediaHandleKey {
            publisher: publisher_handle,
            source,
        };
        let mode = self.qos_session_mode(publisher);
        let Some(session) = self.sessions.get_mut(publisher) else {
            return;
        };
        let level = session.qos.level(source);
        let targets: HashMap<u32, u8> = if mode.applies(Level::Thin) && level.thin_framerate > 0 {
            let ssrcs: Vec<u32> = session
                .all_video_layers(source)
                .map(|layer| layer.ssrc)
                .collect();
            ssrcs
                .into_iter()
                .filter_map(|ssrc| {
                    let layer = session.qos.layer_mut(source, ssrc);
                    layer_thin_target(layer, level.thin_framerate, now).map(|target| (ssrc, target))
                })
                .collect()
        } else {
            HashMap::new()
        };
        if targets.is_empty() && !self.tracking.egress_continuity.publisher_thinning(media) {
            return;
        }
        let engaged = self
            .tracking
            .egress_continuity
            .set_publisher_thinning(media, |ingress_ssrc| targets.get(&ingress_ssrc).copied());
        if engaged {
            self.qos.record(ContentionAction::Thinning, mode);
        }
    }

    pub(super) fn apply_source_policing(&mut self, publisher: &SessionKey, source: TrackSource) {
        let Some(session) = self.sessions.get(publisher) else {
            return;
        };
        let policed: Vec<u32> = session
            .all_video_layers(source)
            .filter(|layer| layer.policed())
            .map(|layer| layer.ssrc)
            .collect();
        let key = PublisherMediaKey {
            publisher: publisher.clone(),
            source,
        };
        if self
            .qos
            .policed
            .get(&key)
            .map_or(policed.is_empty(), |current| *current == policed)
        {
            return;
        }
        let mode = self.qos_session_mode(publisher);
        self.clear_policed(&key);
        if policed.is_empty() {
            return;
        }
        for ssrc in &policed {
            self.tracking
                .keyframe_pli_last
                .set_coalesce_interval(*ssrc, POLICED_PLI_COALESCE_INTERVAL);
        }
        self.qos.record(ContentionAction::PliCoalesce, mode);
        self.qos.policed.insert(key, policed);
    }

    pub(super) fn clear_policed(&mut self, key: &PublisherMediaKey) {
        for ssrc in self.qos.policed.remove(key).unwrap_or_default() {
            self.tracking
                .keyframe_pli_last
                .clear_coalesce_interval(ssrc);
        }
    }

    pub(super) fn sync_live_screens(&self, now: Instant) {
        let Some(room) = self.qos.key.as_ref() else {
            return;
        };
        let live: Vec<LiveScreen> = self
            .sessions
            .iter_sessions()
            .filter(|session| self.video_source_is_active(&session.key, TrackSource::ScreenVideo))
            .map(|session| {
                let layers = session.video_layers_for(TrackSource::ScreenVideo);
                let rate_bps = if layers.is_empty() {
                    session
                        .egress_ssrc_for(TrackSource::ScreenVideo)
                        .and_then(|ssrc| self.tracking.layer_rates.get(&ssrc))
                        .and_then(|rate| rate.estimate(now))
                        .map_or(0, u64::from)
                } else {
                    layers
                        .iter()
                        .filter_map(|layer| self.tracking.layer_rates.get(&layer.ssrc))
                        .filter_map(|rate| rate.estimate(now))
                        .map(u64::from)
                        .fold(0, u64::saturating_add)
                };
                LiveScreen {
                    user_id: Arc::clone(&session.key.user_id),
                    session_id: Arc::clone(&session.key.session_id),
                    class: session.contention.class,
                    rate_bps,
                }
            })
            .collect();
        if live.is_empty() && !self.qos.screens.occupied() {
            return;
        }
        self.qos.node.sync_room_screens(room, &live, now);
    }

    pub(super) fn reapply_source_qos(&mut self, now: Instant) {
        let continuity = &self.tracking.egress_continuity;
        let mut due: Vec<(SessionKey, SessionHandle, TrackSource)> = Vec::new();
        for session in self.sessions.iter_sessions() {
            let publisher = self
                .sessions
                .handle_for_key(&session.key)
                .expect("a live session has a handle");
            for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
                let thins = session.qos.level(source).thin_framerate > 0
                    && session.all_video_layers(source).next().is_some();
                if thins
                    || continuity.publisher_thinning(PublisherMediaHandleKey { publisher, source })
                {
                    due.push((session.key.clone(), publisher, source));
                }
            }
        }
        for (publisher, handle, source) in due {
            self.apply_source_thinning(&publisher, handle, source, now);
        }
    }

    pub(super) fn qos_shed_ceiling(&self, publisher: &Session, source: TrackSource) -> u8 {
        let shed = publisher.qos.level(source).shed_layers;
        if shed == 0 {
            return u8::MAX;
        }
        let qualities = active_qualities(publisher.video_layers_for(source));
        if qualities.len() < 2 {
            return u8::MAX;
        }
        let kept = usize::from(shed).min(qualities.len() - 1);
        qualities[kept]
    }

    fn qos_remb_cap_bps(&self, publisher: &SessionKey, source: TrackSource) -> Option<u32> {
        let grant = self
            .sessions
            .get(publisher)
            .filter(|session| session.qos.applied)
            .and_then(|session| {
                let pace = session.qos.level(source).pace_permille;
                session
                    .all_video_layers(source)
                    .map(VideoLayer::granted_bitrate_bps)
                    .max()
                    .map(|grant| paced_bps(grant, pace))
            });
        let make_room = self
            .qos
            .key
            .as_ref()
            .filter(|_| source == TrackSource::ScreenVideo)
            .and_then(|room| {
                self.qos.node.screen_cap_bps(&ScreenId {
                    room: Arc::clone(room),
                    user_id: Arc::clone(&publisher.user_id),
                    session_id: Arc::clone(&publisher.session_id),
                })
            });
        match (grant, make_room) {
            (Some(grant), Some(room)) => Some(grant.min(room)),
            (grant, room) => grant.or(room),
        }
        .map(|cap| cap.max(BITRATE_BPS_FLOOR))
    }

    pub(super) fn qos_remb_advice(
        &self,
        publisher: &SessionKey,
        source: TrackSource,
        advised_bps: u32,
    ) -> u32 {
        let Some(cap) = self
            .qos_remb_cap_bps(publisher, source)
            .filter(|cap| *cap < advised_bps)
        else {
            return advised_bps;
        };
        let mode = self.qos_session_mode(publisher);
        self.qos.record(ContentionAction::RembPace, mode);
        if mode.orders_contention() {
            cap
        } else {
            advised_bps
        }
    }

    pub(super) fn qos_want_quality(&self, subscriber: &SessionKey, demand: &VideoDemand) -> u8 {
        self.current_sink_wants(&demand.publisher, subscriber)
            .and_then(|wants| {
                self.video
                    .layer_ceiling
                    .get(&wants.media_key(demand.source))
                    .copied()
            })
            .unwrap_or(u8::MAX)
    }

    pub(super) fn sort_video_allocation_plans(
        &self,
        subscriber: &SessionKey,
        plans: &mut [VideoAllocationPlan],
    ) {
        let mode = self.qos_session_mode(subscriber);
        plans.sort_by(video_allocation_priority);
        if mode == QosMode::Off {
            return;
        }
        let mut classed: Vec<usize> = (0..plans.len()).collect();
        classed.sort_by(|left, right| qos_allocation_priority(&plans[*left], &plans[*right]));
        let differs = classed
            .iter()
            .enumerate()
            .any(|(position, index)| position != *index);
        if !differs {
            return;
        }
        self.qos.record(ContentionAction::AllocationOrder, mode);
        if mode.orders_contention() {
            plans.sort_by(qos_allocation_priority);
        }
    }

    pub(super) fn viewer_video_budget_bps(&self, subscriber: &SessionKey, budget_bps: u32) -> u32 {
        let Some(allowance) = self.qos_contention(subscriber).egress_max_bps else {
            return budget_bps;
        };
        if budget_bps <= allowance {
            return budget_bps;
        }
        let mode = self.qos_session_mode(subscriber);
        self.qos.record(ContentionAction::ViewerAllowance, mode);
        if mode.orders_contention() {
            allowance
        } else {
            budget_bps
        }
    }

    pub(super) fn observe_downlink_plausibility(
        &mut self,
        subscriber: &SessionKey,
        claimed_bps: u32,
        now: Instant,
    ) {
        let Some(handle) = self.sessions.handle_for_key(subscriber) else {
            return;
        };
        let mode = self.qos_session_mode(subscriber);
        let Some(downlink) = self.feedback.downlink.get_mut(&handle) else {
            return;
        };
        let delivered_bps = downlink.estimator.measured_throughput_bps().map(u64::from);
        let flagged = downlink
            .plausibility
            .observe(u64::from(claimed_bps), delivered_bps, now);
        if flagged {
            self.qos.record(ContentionAction::DownlinkImplausible, mode);
            tracing::info!(
                subscriber_user_id = subscriber.user_id.as_ref(),
                subscriber_session_id = subscriber.session_id.as_ref(),
                claimed_bps,
                delivered_bps = delivered_bps.unwrap_or(0),
                "downlink estimate implausible against loss-free delivered video"
            );
        }
    }

    pub(super) fn qos_egress_report(&self, now: Instant) -> RoomEgressReport {
        let mut videos = self.egress_report(now);
        let mut classes: HashMap<GuardedVideo, QosClass> = videos
            .iter()
            .map(|reported| {
                let video: &GuardedVideo = &reported.video;
                let class = self.edge_class(&video.publisher, &video.subscriber);
                (video.clone(), class)
            })
            .collect();
        for (reported, class) in self.link_egress_report(now) {
            classes.insert(reported.video.clone(), class);
            videos.push(reported);
        }
        let ingress_bps = self
            .tracking
            .layer_rates
            .values()
            .filter_map(|rate| rate.estimate(now))
            .map(u64::from)
            .fold(0, u64::saturating_add);
        RoomEgressReport {
            videos,
            classes,
            ingress_bps,
            policy: self.qos.room,
        }
    }
}
