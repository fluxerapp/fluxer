// SPDX-License-Identifier: AGPL-3.0-or-later

use super::bwe::elapsed_since;
use super::channel_feedback_reports::deliver_transport_cc_feedback;
use super::video_over_budget::{OverBudget, over_budget};
use super::*;

struct AppliedVideoAllocationPlan {
    admission: AdmittedVideo,
    emitted: usize,
    changed_publisher: Option<SessionKey>,
}

struct ProbedDownlink {
    bitrate_bps: u32,
    upgrade_bps: u32,
    verified: bool,
}

struct PendingVideoAllocationLayerRequest<'a> {
    subscriber: &'a SessionKey,
    plan: &'a VideoAllocationPlan,
    required_rid: Option<&'a str>,
    now: Instant,
    last_keyframe_request: &'a mut Option<Instant>,
}

const CAMERA_ADMISSION_HYSTERESIS_PERCENT: u64 = 120;
const SCREEN_ADMISSION_HYSTERESIS_PERCENT: u64 = 135;

fn paused_layer_admission_bps(required_bps: u32, source: TrackSource) -> u32 {
    let percent = match source {
        TrackSource::ScreenVideo => SCREEN_ADMISSION_HYSTERESIS_PERCENT,
        _ => CAMERA_ADMISSION_HYSTERESIS_PERCENT,
    };
    let admission = (u64::from(required_bps) * percent).div_ceil(100);
    u32::try_from(admission).unwrap_or(u32::MAX)
}

fn held_for_us(since: Option<Instant>, now: Instant) -> Option<u64> {
    since.map(|since| {
        let held_for = elapsed_since(now, since, "video over budget clock moved backwards");
        u64::try_from(held_for.as_micros()).unwrap_or(u64::MAX)
    })
}

fn plan_over_budget(plan: &VideoAllocationPlan, fits: bool, now: Instant) -> OverBudget {
    over_budget(
        plan.previous_rank.is_some() && plan.was_ready,
        fits,
        held_for_us(plan.over_budget_since, now),
    )
}

fn publisher_rate_for_allocation_bps(allocation_bps: u32) -> u32 {
    assert!(allocation_bps > 0);
    let rate =
        (u64::from(allocation_bps) * LAYER_RATE_HEADROOM_DEN).div_ceil(LAYER_RATE_HEADROOM_NUM);
    u32::try_from(rate).expect("a headroom-scaled allocation fits u32")
}

fn plan_runs_layer(plan: &VideoAllocationPlan, temporal_floor: bool) -> bool {
    plan.previous_rank.is_some() && (temporal_floor || !plan.temporal_floor)
}

fn plan_admission_bps(plan: &VideoAllocationPlan, required_bps: u32, temporal_floor: bool) -> u32 {
    if plan_runs_layer(plan, temporal_floor) || plan.single_layer || !plan.minimum_measured {
        return required_bps;
    }
    paused_layer_admission_bps(required_bps, plan.demand.source)
}

fn reuse_thumbnail_bandwidth(plans: &mut [VideoAllocationPlan]) {
    if plans.len() < 2 {
        return;
    }
    let eligible = |plan: &VideoAllocationPlan| {
        plan.demand.source == TrackSource::Camera
            && plan.allocation_bps > 0
            && !plan.single_layer
            && !plan.paused_for_budget
            && !plan.temporal_floor
            && plan.over_budget_since.is_none()
    };
    let Some(quality) = plans
        .iter()
        .filter(|plan| {
            eligible(plan)
                && plan
                    .probe_bps
                    .is_some_and(|cost| cost > plan.allocation_bps)
        })
        .map(|plan| plan.want_quality)
        .max()
    else {
        return;
    };
    let amounts = |plan: &VideoAllocationPlan| -> (u64, u64) {
        let (Some(probe), Some(minimum)) = (plan.probe_bps, plan.minimum_bps) else {
            return (0, 0);
        };
        if !eligible(plan) {
            return (0, 0);
        }
        if plan.want_quality < quality {
            let keep = probe.max(plan_admission_bps(plan, minimum, false));
            (u64::from(plan.allocation_bps.saturating_sub(keep)), 0)
        } else {
            (0, u64::from(probe.saturating_sub(plan.allocation_bps)))
        }
    };
    let (mut spare, mut wanted) = plans
        .iter()
        .map(amounts)
        .fold((0, 0), |(s, w), (a, b)| (s + a, w + b));
    if spare == 0 || wanted == 0 {
        return;
    }
    let mut take = spare.min(wanted);
    let mut give = take;
    for plan in plans {
        let (excess, need) = amounts(plan);
        if excess != 0 {
            let sent = take * excess / spare;
            plan.allocation_bps -= u32::try_from(sent).expect("transfer fits surplus");
            take -= sent;
            spare -= excess;
        } else if need != 0 {
            let received = give * need / wanted;
            plan.allocation_bps += u32::try_from(received).expect("transfer fits layer cost");
            give -= received;
            wanted -= need;
        }
    }
    assert_eq!((take, give), (0, 0));
}

fn allocation_probe_video_bps(plans: &[VideoAllocationPlan], upgrades: bool) -> u64 {
    plans
        .iter()
        .filter(|plan| !plan.paused_for_budget)
        .filter_map(|plan| {
            let minimum_bps = plan_admission_bps(plan, plan.minimum_bps?, false);
            if !upgrades {
                return Some(minimum_bps);
            }
            Some(
                plan.probe_bps
                    .map_or(minimum_bps, |probe_bps| probe_bps.max(minimum_bps)),
            )
        })
        .take(ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX)
        .map(u64::from)
        .sum()
}

fn clamped_demand_bps(video_bps: u64, audio_reserve_bps: u32) -> u32 {
    let demand_bps = video_bps.saturating_add(u64::from(audio_reserve_bps));
    u32::try_from(demand_bps.min(u64::from(u32::MAX))).expect("clamped probe demand fits u32")
}

fn allocation_probe_demand_bps(plans: &[VideoAllocationPlan], audio_reserve_bps: u32) -> u32 {
    clamped_demand_bps(allocation_probe_video_bps(plans, false), audio_reserve_bps)
}

fn video_budget_bps(
    total_bps: u32,
    audio_reserve_bps: u32,
    ceiling_bps: u32,
    protection_share: f64,
) -> u32 {
    assert!((0.0..1.0).contains(&protection_share));
    let video_bps = total_bps.saturating_sub(audio_reserve_bps).min(ceiling_bps);
    (f64::from(video_bps) * (1.0 - protection_share)) as u32
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct VideoBudget {
    pub(super) running_bps: u32,
    pub(super) resuming_bps: u32,
    pub(super) upgrade_bps: u32,
}

fn proven_video_budget(
    budget: VideoBudget,
    upgrade_bps: u32,
    audio_reserve_bps: u32,
    ceiling_bps: u32,
    protection: VideoProtection,
) -> VideoBudget {
    VideoBudget {
        upgrade_bps: video_budget_bps(
            upgrade_bps,
            audio_reserve_bps,
            ceiling_bps,
            protection.running,
        )
        .min(budget.running_bps),
        ..budget
    }
}

fn video_budget(
    total_bps: u32,
    audio_reserve_bps: u32,
    ceiling_bps: u32,
    protection: VideoProtection,
) -> VideoBudget {
    assert!(protection.resuming >= protection.running);
    let running_bps = video_budget_bps(
        total_bps,
        audio_reserve_bps,
        ceiling_bps,
        protection.running,
    );
    VideoBudget {
        running_bps,
        upgrade_bps: running_bps,
        resuming_bps: video_budget_bps(
            total_bps,
            audio_reserve_bps,
            ceiling_bps,
            protection.resuming,
        ),
    }
}

impl Channel {
    pub(super) fn seed_downlink(
        &mut self,
        subscriber_handle: SessionHandle,
        initial_bps: u32,
        now: Instant,
    ) -> bool {
        let ceiling = self.feedback.bitrate_ceiling_bps;
        match self.feedback.downlink.entry(subscriber_handle) {
            std::collections::btree_map::Entry::Vacant(entry) => {
                entry.insert(DownlinkEstimate::seeded(ceiling, initial_bps, now));
                true
            }
            std::collections::btree_map::Entry::Occupied(entry) => {
                entry.into_mut().reseed(ceiling, initial_bps)
            }
        }
    }

    pub(super) fn publisher_bwe_target_for_source(
        &self,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> Option<PublisherBweTarget> {
        publisher_bwe_target_for_source(&self.sessions, publisher, source)
    }

    pub(super) fn observe_transport_cc(&mut self, media_ssrc: u32, sequence: u16, now: Instant) {
        if media_ssrc == 0 {
            return;
        }
        let Channel {
            sessions, feedback, ..
        } = self;
        let Some(session) = sessions.get_by_ssrc(media_ssrc) else {
            return;
        };
        let receiver = feedback
            .transport_cc
            .entry(session.key.clone())
            .or_default();
        receiver.observe_uplink(
            sequence,
            now,
            session.source_for_ssrc(media_ssrc) == Some(TrackSource::Camera),
        );
        if !receiver.wants_flush() && !receiver.camera_feedback_due() {
            return;
        }
        let Some(handle) = session.quic.as_ref() else {
            return;
        };
        deliver_transport_cc_feedback(receiver, session.base_ssrc, handle, now);
    }

    pub(super) fn observe_downlink_transport_cc(
        &mut self,
        report: DownlinkTransportCcReport<'_>,
    ) -> Option<u32> {
        let DownlinkTransportCcReport {
            subscriber_handle,
            base_sequence,
            reference_time_64ms,
            feedback_count,
            statuses,
            now,
        } = report;
        if statuses.is_empty() {
            return None;
        }
        let ceiling = self.feedback.bitrate_ceiling_bps;
        let entry =
            downlink_entry_mut(&mut self.feedback.downlink, subscriber_handle, ceiling, now);
        entry.observe_delay_feedback(
            base_sequence,
            reference_time_64ms,
            feedback_count,
            statuses,
            now,
        )
    }

    pub(super) fn observe_subscriber_downlink_feedback(
        &mut self,
        subscriber_handle: SessionHandle,
        feedback: SubscriberFeedback,
        now: Instant,
    ) -> Option<u32> {
        let ceiling = self.feedback.bitrate_ceiling_bps;
        let entry =
            downlink_entry_mut(&mut self.feedback.downlink, subscriber_handle, ceiling, now);
        Some(match feedback {
            SubscriberFeedback::Estimate(bitrate_bps) => {
                entry.observe_remb_feedback(bitrate_bps, now)
            }
            SubscriberFeedback::Loss(fraction_lost) => {
                entry.observe_loss_feedback(fraction_lost, now)
            }
        })
    }

    pub(super) fn observe_media_rate(&mut self, observation: MediaRateObservation) {
        let now = observation.now;
        let bytes = observation.bytes;
        let overhead = observation.overhead;
        if let Some(rate) = self.observed_layer_rate(observation) {
            rate.add_overhead(overhead);
            rate.observe(bytes, now);
        }
    }

    pub(super) fn observe_camera_keyframe(
        &mut self,
        observation: MediaRateObservation,
        timestamp: u32,
    ) {
        let now = observation.now;
        let bytes = observation.bytes;
        let overhead = observation.overhead;
        if let Some(rate) = self.observed_layer_rate(observation) {
            rate.add_overhead(overhead);
            rate.observe_camera_keyframe(bytes, timestamp, now);
        }
    }

    pub(super) fn observe_media_rate_with_primary(
        &mut self,
        observation: MediaRateObservation,
        primary_bytes: usize,
    ) {
        let now = observation.now;
        let bytes = observation.bytes;
        let overhead = observation.overhead;
        if let Some(rate) = self.observed_layer_rate(observation) {
            rate.add_overhead(overhead);
            rate.observe_with_primary(bytes, primary_bytes.min(bytes), now);
        }
    }

    fn observed_layer_rate(
        &mut self,
        observation: MediaRateObservation,
    ) -> Option<&mut ObservedLayerRate> {
        let MediaRateObservation {
            ssrc,
            source,
            bytes,
            now,
            ..
        } = observation;
        if ssrc == 0 || bytes == 0 {
            return None;
        }
        let ceiling = self.feedback.bitrate_ceiling_bps;
        Some(
            self.tracking
                .layer_rates
                .entry(ssrc)
                .or_insert_with(|| ObservedLayerRate::new(ceiling, source, now)),
        )
    }

    pub(super) fn enqueue_allocated_downlink_estimate(
        &mut self,
        subscriber: &SessionKey,
        bitrate_bps: u32,
        now: Instant,
    ) -> (usize, Vec<SessionKey>) {
        self.retain_video_budget(subscriber, bitrate_bps, RetainedBudgetBasis::Estimate, now);
        self.recompute_video_allocation_if_due(subscriber, bitrate_bps, now)
    }

    pub(super) fn reconcile_retained_video_budget_snapshot(
        &mut self,
        snapshot: SubscriberVideoAdmissionSnapshot,
        bitrate_bps: u32,
        now: Instant,
    ) -> (usize, Vec<SessionKey>) {
        if !self.claim_video_allocation_recompute(&snapshot.subscriber, now) {
            return (0, Vec::new());
        }
        let subscriber = snapshot.subscriber;
        let mut plans =
            self.build_video_allocation_plans_from_demands(&subscriber, snapshot.demands, now);
        let audio = self.settle_audio_red_policy(AudioRedSettlement {
            subscriber: &subscriber,
            audio: snapshot.audio_reserve,
            plans: &plans,
            estimate_bps: bitrate_bps,
            now,
        });
        let probed = self.probed_downlink_bps(&subscriber, &plans, audio, bitrate_bps, now);
        let audio_reserve_bps = audio.sent_bps;
        let protection = self.video_protection(&subscriber, now);
        let video_budget = proven_video_budget(
            video_budget(
                probed.bitrate_bps,
                audio_reserve_bps,
                self.feedback.bitrate_ceiling_bps,
                protection,
            ),
            probed.upgrade_bps,
            audio_reserve_bps,
            self.feedback.bitrate_ceiling_bps,
            protection,
        );
        self.observe_downlink_plausibility(&subscriber, bitrate_bps, now);
        let video_budget = self.viewer_video_budget(&subscriber, video_budget);
        let admitted_count = Self::fund_video_allocation_plans(&mut plans, video_budget, now);
        self.apply_video_allocation_plans(&subscriber, plans, admitted_count, probed.verified, now)
    }

    fn recompute_video_allocation_if_due(
        &mut self,
        subscriber: &SessionKey,
        bitrate_bps: u32,
        now: Instant,
    ) -> (usize, Vec<SessionKey>) {
        if !self.claim_video_allocation_recompute(subscriber, now) {
            return (0, Vec::new());
        }
        let audio = self.subscriber_audio_reserve(subscriber, now);
        let mut plans = self.build_video_allocation_plans(subscriber, now);
        let audio = self.settle_audio_red_policy(AudioRedSettlement {
            subscriber,
            audio,
            plans: &plans,
            estimate_bps: bitrate_bps,
            now,
        });
        let probed = self.probed_downlink_bps(subscriber, &plans, audio, bitrate_bps, now);
        let audio_reserve_bps = audio.sent_bps;
        let protection = self.video_protection(subscriber, now);
        let video_budget = proven_video_budget(
            video_budget(
                probed.bitrate_bps,
                audio_reserve_bps,
                self.feedback.bitrate_ceiling_bps,
                protection,
            ),
            probed.upgrade_bps,
            audio_reserve_bps,
            self.feedback.bitrate_ceiling_bps,
            protection,
        );
        self.observe_downlink_plausibility(subscriber, bitrate_bps, now);
        let video_budget = self.viewer_video_budget(subscriber, video_budget);
        let admitted_count = Self::fund_video_allocation_plans(&mut plans, video_budget, now);
        self.apply_video_allocation_plans(subscriber, plans, admitted_count, probed.verified, now)
    }

    fn probed_downlink_bps(
        &mut self,
        subscriber: &SessionKey,
        plans: &[VideoAllocationPlan],
        audio: SettledAudio,
        bitrate_bps: u32,
        now: Instant,
    ) -> ProbedDownlink {
        let unprobed = ProbedDownlink {
            bitrate_bps,
            upgrade_bps: bitrate_bps,
            verified: true,
        };
        let audio_reserve_bps = audio.sent_bps;
        let demand_bps = allocation_probe_demand_bps(plans, audio_reserve_bps);
        let probe_demand =
            self.allocation_probe_demand(subscriber, plans, audio, demand_bps, bitrate_bps);
        let demand = AllocationDemand {
            demand_bps,
            video: demand_bps > audio_reserve_bps,
            observed: plans.iter().all(|plan| {
                plan.minimum_bps.is_none() || !plan.single_layer || plan.observed_bps.is_some()
            }),
        };
        let Some(subscriber_handle) = self.sessions.handle_for_key(subscriber) else {
            return unprobed;
        };
        let Some(downlink) = self.feedback.downlink.get_mut(&subscriber_handle) else {
            return unprobed;
        };
        let verified = downlink.verify_allocation_demand(demand, now);
        if probe_demand.probe_bps <= bitrate_bps {
            if probe_demand.padding {
                downlink.request_upgrade_proof(probe_demand.probe_bps, now);
            }
            return ProbedDownlink {
                bitrate_bps,
                upgrade_bps: downlink.upgrade_bps(probe_demand.padding),
                verified,
            };
        }
        let probed_bps = downlink.request_allocation_probe(probe_demand, now);
        let upgrade_bps = downlink.upgrade_bps(probe_demand.padding);
        if probed_bps > bitrate_bps {
            self.retain_video_budget(subscriber, probed_bps, RetainedBudgetBasis::Estimate, now);
        }
        ProbedDownlink {
            bitrate_bps: probed_bps.max(bitrate_bps),
            upgrade_bps,
            verified,
        }
    }

    fn allocation_probe_demand(
        &self,
        subscriber: &SessionKey,
        plans: &[VideoAllocationPlan],
        audio: SettledAudio,
        demand_bps: u32,
        bitrate_bps: u32,
    ) -> AllocationProbeDemand {
        let padding = self.downlink_probes_allowed(subscriber);
        let fundable_video_bps = allocation_probe_video_bps(plans, false);
        let full_bps = clamped_demand_bps(fundable_video_bps, audio.probe_bps);
        if !padding {
            return AllocationProbeDemand {
                probe_bps: full_bps,
                fundable_bps: full_bps,
                padding,
                multiple_cameras: false,
            };
        }
        let multiple_cameras = plans
            .iter()
            .filter(|plan| {
                plan.demand.source == TrackSource::Camera
                    && plan.minimum_bps.is_some()
                    && !plan.paused_for_budget
            })
            .nth(1)
            .is_some();
        let upgrade_video_bps = allocation_probe_video_bps(plans, true);
        let allowance_bps = self.viewer_probe_allowance_bps(subscriber);
        let probe_video_bps = allowance_bps.map_or(upgrade_video_bps, |allowance_bps| {
            upgrade_video_bps.min(u64::from(allowance_bps).max(fundable_video_bps))
        });
        let mut probe_bps = clamped_demand_bps(probe_video_bps, audio.probe_bps).max(full_bps);
        let fundable_bps = if multiple_cameras
            && audio.probe_bps > audio.sent_bps
            && demand_bps > audio.sent_bps
        {
            if demand_bps > bitrate_bps {
                let step = bitrate_bps.saturating_add(bitrate_bps / 10);
                probe_bps = probe_bps.min(demand_bps.max(step));
            }
            demand_bps
        } else {
            full_bps
        };
        AllocationProbeDemand {
            probe_bps,
            fundable_bps,
            padding,
            multiple_cameras,
        }
    }

    fn video_protection(&self, subscriber: &SessionKey, now: Instant) -> VideoProtection {
        self.sessions
            .handle_for_key(subscriber)
            .and_then(|handle| self.feedback.downlink.get(&handle))
            .map_or(VideoProtection::default(), |downlink| {
                downlink.video_protection(now)
            })
    }

    fn viewer_video_budget(&mut self, subscriber: &SessionKey, budget: VideoBudget) -> VideoBudget {
        let running_bps = self.viewer_video_budget_bps(subscriber, budget.running_bps);
        VideoBudget {
            running_bps,
            resuming_bps: budget.resuming_bps.min(running_bps),
            upgrade_bps: budget.upgrade_bps.min(running_bps),
        }
    }

    fn downlink_probes_allowed(&self, subscriber: &SessionKey) -> bool {
        let negotiated = self
            .sessions
            .get(subscriber)
            .and_then(|session| session.quic.as_ref())
            .is_some_and(QuicHandle::downlink_probes_negotiated);
        negotiated && self.video.egress.admits_padding()
    }

    fn viewer_probe_allowance_bps(&self, subscriber: &SessionKey) -> Option<u32> {
        let allowance_bps = self.qos_contention(subscriber).egress_max_bps?;
        self.qos_session_mode(subscriber)
            .orders_contention()
            .then_some(allowance_bps)
    }

    fn claim_video_allocation_recompute(&mut self, subscriber: &SessionKey, now: Instant) -> bool {
        let Some(subscriber_handle) = self.sessions.handle_for_key(subscriber) else {
            return false;
        };
        let Some(estimate) = self.feedback.downlink.get_mut(&subscriber_handle) else {
            return false;
        };
        estimate.allocation_recompute_due(now)
    }

    fn build_video_allocation_plans(
        &mut self,
        subscriber: &SessionKey,
        now: Instant,
    ) -> Vec<VideoAllocationPlan> {
        let demands = self.video_demands(subscriber);
        self.build_video_allocation_plans_from_demands(subscriber, demands, now)
    }

    pub(super) fn build_video_allocation_plans_from_demands(
        &mut self,
        subscriber: &SessionKey,
        demands: Vec<VideoDemand>,
        now: Instant,
    ) -> Vec<VideoAllocationPlan> {
        let mut plans: Vec<VideoAllocationPlan> = demands
            .into_iter()
            .map(|demand| {
                let (previous_rank, previous) = self
                    .video
                    .admitted_video
                    .get(subscriber)
                    .and_then(|admissions| admissions.ranked(&demand.publisher, demand.source))
                    .unzip();
                let single_layer_rate = self.single_layer_video_rate_bps(subscriber, &demand, now);
                let want_quality = self.qos_want_quality(subscriber, &demand);
                let publisher_class = self.qos_class(&demand.publisher);
                VideoAllocationPlan {
                    want_quality,
                    publisher_class,
                    minimum_bps: self.demand_minimum_bps(subscriber, &demand, now),
                    probe_bps: self.layer_probe_bps(subscriber, &demand, now),
                    minimum_measured: self.demand_minimum_measured(subscriber, &demand, now),
                    temporal_minimum_bps: self
                        .demand_temporal_minimum_bps(subscriber, &demand, now),
                    previous_rank,
                    was_ready: previous.is_some_and(|entry| entry.ready),
                    required_rid: previous.and_then(|entry| entry.required_rid.clone()),
                    last_keyframe_request: previous.and_then(|entry| entry.last_keyframe_request),
                    single_layer: single_layer_rate.is_some(),
                    observed_bps: single_layer_rate.flatten(),
                    over_budget_since: previous.and_then(|entry| entry.over_budget_since),
                    temporal_floor: previous.is_some_and(|entry| entry.temporal_floor),
                    unfunded_budget_bps: 0,
                    demand,
                    allocation_bps: 0,
                    paused_for_budget: false,
                }
            })
            .collect();
        self.sort_video_allocation_plans(subscriber, &mut plans);
        self.apply_receive_budget(subscriber, &mut plans, now);
        plans
    }

    pub(super) fn fund_video_allocation_plans(
        plans: &mut [VideoAllocationPlan],
        video_budget: VideoBudget,
        now: Instant,
    ) -> usize {
        let mut remaining_bps = video_budget.running_bps;
        let mut resuming_bps = video_budget.resuming_bps.min(remaining_bps);
        let mut admitted_count = 0usize;
        for plan in plans.iter_mut() {
            if admitted_count >= ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX {
                break;
            }
            if plan.paused_for_budget {
                plan.over_budget_since = None;
                continue;
            }
            let Some(minimum_bps) = plan.minimum_bps else {
                continue;
            };
            let required_bps = match plan.observed_bps {
                Some(observed_bps) if plan.single_layer && plan.was_ready => observed_bps,
                _ => minimum_bps,
            };
            let temporal_bps = plan
                .temporal_minimum_bps
                .filter(|temporal_bps| !plan.single_layer && *temporal_bps < required_bps);
            let fits = |bps: u32, temporal_floor: bool| {
                let admission_bps = plan_admission_bps(plan, bps, temporal_floor);
                admission_bps <= remaining_bps
                    && (plan_runs_layer(plan, temporal_floor) || admission_bps <= resuming_bps)
            };
            let funded_bps = if fits(required_bps, false) {
                Some(required_bps)
            } else {
                temporal_bps.filter(|temporal_bps| fits(*temporal_bps, true))
            };
            if let Some(funded_bps) = funded_bps {
                plan.allocation_bps = funded_bps;
                plan.temporal_floor = funded_bps < required_bps;
                if plan.single_layer {
                    plan.over_budget_since = None;
                }
                remaining_bps = remaining_bps
                    .checked_sub(funded_bps)
                    .expect("admitted video minimum fits remaining bandwidth");
                resuming_bps = resuming_bps.saturating_sub(funded_bps);
                admitted_count += 1;
                continue;
            }
            let held = remaining_bps > 0 && plan_over_budget(plan, false, now).held();
            if !held {
                plan.over_budget_since = None;
                plan.unfunded_budget_bps = remaining_bps;
                continue;
            }
            plan.allocation_bps = remaining_bps;
            plan.over_budget_since.get_or_insert(now);
            remaining_bps = 0;
            resuming_bps = 0;
            admitted_count += 1;
        }
        let funded_bps = video_budget.running_bps - remaining_bps;
        remaining_bps = remaining_bps.min(video_budget.upgrade_bps.saturating_sub(funded_bps));
        let mut remaining_weight: u64 = plans
            .iter()
            .filter(|plan| plan.allocation_bps > 0)
            .map(|plan| u64::from(plan.demand.weight))
            .sum();
        for plan in plans.iter_mut() {
            if plan.allocation_bps == 0 {
                continue;
            }
            assert!(remaining_weight > 0);
            let share = u32::try_from(
                u64::from(remaining_bps) * u64::from(plan.demand.weight) / remaining_weight,
            )
            .expect("weighted allocation share fits remaining u32 bandwidth");
            plan.allocation_bps = plan
                .allocation_bps
                .checked_add(share)
                .expect("funded video allocation fits u32 bandwidth");
            remaining_bps = remaining_bps
                .checked_sub(share)
                .expect("weighted share fits remaining video bandwidth");
            remaining_weight = remaining_weight
                .checked_sub(u64::from(plan.demand.weight))
                .expect("funded plan weight remains in allocation denominator");
        }
        reuse_thumbnail_bandwidth(plans);
        admitted_count
    }

    pub(super) fn apply_video_allocation_plans(
        &mut self,
        subscriber: &SessionKey,
        plans: Vec<VideoAllocationPlan>,
        admitted_count: usize,
        verified: bool,
        now: Instant,
    ) -> (usize, Vec<SessionKey>) {
        let mut emitted = 0usize;
        let mut changed = Vec::new();
        let mut changed_set = HashSet::with_capacity(admitted_count);
        let mut admitted = Vec::with_capacity(admitted_count);
        for plan in plans {
            if plan.allocation_bps == 0 {
                if plan.unfunded_budget_bps > 0 {
                    emitted = emitted
                        .checked_add(self.enqueue_allocated_publisher_estimate(
                            AllocatedPublisherEstimate {
                                subscriber,
                                demand: &plan.demand,
                                allocation_bps: plan.unfunded_budget_bps,
                                verified,
                            },
                            now,
                        ))
                        .expect("bounded allocation event count fits usize");
                } else {
                    self.forget_allocated_publisher_estimate(subscriber, &plan.demand);
                }
                continue;
            }
            assert!(admitted.len() < ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX);
            let applied = self.apply_funded_video_allocation_plan(subscriber, plan, verified, now);
            emitted = emitted
                .checked_add(applied.emitted)
                .expect("bounded allocation event count fits usize");
            if let Some(publisher) = applied.changed_publisher
                && changed_set.insert(publisher.clone())
            {
                changed.push(publisher);
            }
            admitted.push(applied.admission);
        }
        assert!(admitted.len() <= ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX);
        self.replace_video_admissions(subscriber, admitted);
        self.request_pending_admission_keyframes(subscriber, now);
        (emitted, changed)
    }

    fn apply_funded_video_allocation_plan(
        &mut self,
        subscriber: &SessionKey,
        plan: VideoAllocationPlan,
        verified: bool,
        now: Instant,
    ) -> AppliedVideoAllocationPlan {
        assert!(plan.allocation_bps > 0);
        let required_rid =
            self.admission_target_rid(subscriber, &plan.demand, plan.allocation_bps, now);
        let target_changed = plan.required_rid != required_rid;
        let fits = if plan.single_layer {
            plan.over_budget_since.is_none()
        } else {
            self.current_video_layer_fits_allocation(
                subscriber,
                &plan.demand,
                plan.allocation_bps,
                now,
            )
        };
        let over_budget = plan_over_budget(&plan, fits, now);
        let ready = over_budget.ready();
        let over_budget_since = if over_budget.held() {
            Some(plan.over_budget_since.unwrap_or(now))
        } else {
            None
        };
        let mut last_keyframe_request = if target_changed {
            None
        } else {
            plan.last_keyframe_request
        };
        let layer_changed = if ready {
            self.apply_allocated_layer(subscriber, &plan.demand, plan.allocation_bps, now)
        } else {
            self.select_pending_video_allocation_layer(PendingVideoAllocationLayerRequest {
                subscriber,
                plan: &plan,
                required_rid: required_rid.as_deref(),
                now,
                last_keyframe_request: &mut last_keyframe_request,
            })
        };
        self.apply_allocated_temporal(subscriber, &plan.demand, plan.allocation_bps, now);
        let emitted = self.enqueue_allocated_publisher_estimate(
            AllocatedPublisherEstimate {
                subscriber,
                demand: &plan.demand,
                allocation_bps: plan.allocation_bps,
                verified,
            },
            now,
        );
        let changed_publisher = if layer_changed {
            Some(plan.demand.publisher.clone())
        } else {
            None
        };
        AppliedVideoAllocationPlan {
            admission: AdmittedVideo {
                publisher: plan.demand.publisher,
                source: plan.demand.source,
                ready,
                required_rid,
                last_keyframe_request,
                attempt: None,
                over_budget_since,
                temporal_floor: plan.temporal_floor,
            },
            emitted,
            changed_publisher,
        }
    }

    fn select_pending_video_allocation_layer(
        &mut self,
        request: PendingVideoAllocationLayerRequest<'_>,
    ) -> bool {
        let PendingVideoAllocationLayerRequest {
            subscriber,
            plan,
            required_rid,
            now,
            last_keyframe_request,
        } = request;
        let Some(rid) = required_rid else {
            return false;
        };
        let quality = self
            .sessions
            .get(&plan.demand.publisher)
            .and_then(|session| session.layer_by_rid(plan.demand.source, rid))
            .map(|layer| u32::from(layer.quality));
        let Some(quality) = quality else {
            return false;
        };
        let Some(request) = self.select_layer(LayerSelectionRequest {
            publisher: &plan.demand.publisher,
            subscriber,
            source: plan.demand.source,
            desired: rid,
            quality,
        }) else {
            return false;
        };
        if self.dispatch_subscriber_layer_keyframe(subscriber, &plan.demand.publisher, request, now)
        {
            *last_keyframe_request = Some(now);
        }
        true
    }

    pub(super) fn forget_allocated_publisher_estimate(
        &mut self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
    ) {
        let key = PublisherMediaKey {
            publisher: demand.publisher.clone(),
            source: demand.source,
        };
        if let Some(bwe) = self.feedback.bwe.get_mut(&key) {
            bwe.forget_subscriber(subscriber);
        }
    }

    pub(super) fn enqueue_allocated_publisher_estimate(
        &mut self,
        estimate: AllocatedPublisherEstimate<'_>,
        now: Instant,
    ) -> usize {
        let AllocatedPublisherEstimate {
            subscriber,
            demand,
            allocation_bps,
            verified,
        } = estimate;
        let Some(target) = self.publisher_bwe_target_for_source(&demand.publisher, demand.source)
        else {
            return 0;
        };
        let overhead_bps = self.forwarded_video_overhead_bps(subscriber, demand, now);
        let dispatch = self.observe_allocated_estimate_for_target(AllocatedEstimateObservation {
            subscriber,
            bitrate_bps: publisher_rate_for_allocation_bps(allocation_bps)
                .saturating_sub(overhead_bps)
                .max(1),
            verified,
            publisher: &demand.publisher,
            target,
            now,
        });
        dispatch.map(dispatch_bwe).unwrap_or(0)
    }

    pub(super) fn expire_stale_publisher_estimate(
        &mut self,
        key: &PublisherMediaKey,
        now: Instant,
    ) {
        let Some(publisher_bwe) = self.feedback.bwe.get_mut(key) else {
            return;
        };
        let (target_bps, empty, emit_due) = {
            publisher_bwe.expire_stale(now);
            let target_bps = publisher_bwe.target_bps;
            let empty = publisher_bwe.is_empty();
            let emit_due = publisher_bwe.should_emit(now);
            (target_bps, empty, emit_due)
        };
        if !emit_due {
            return;
        }
        let Some(target) = self.publisher_bwe_target_for_source(&key.publisher, key.source) else {
            if empty {
                self.feedback.bwe.remove(key);
            }
            return;
        };
        let advised = self.qos_remb_advice(
            &key.publisher,
            key.source,
            video_remb_advice(target_bps, self.feedback.bitrate_ceiling_bps),
        );
        let Some(dispatch) = bwe_dispatch(target, advised) else {
            return;
        };
        self.feedback
            .bwe
            .get_mut(key)
            .expect("publisher BWE entry remains present")
            .mark_emit(now);
        dispatch_bwe(dispatch);
        if empty {
            self.feedback.bwe.remove(key);
        }
    }

    pub(super) fn forget_downlink(
        &mut self,
        subscriber_handle: SessionHandle,
        subscriber: &SessionKey,
    ) {
        self.feedback.downlink.remove(&subscriber_handle);
        self.video.admitted_video.remove(subscriber);
        self.remove_retained_video_budget(subscriber);
    }

    pub(super) fn observe_allocated_estimate_for_target(
        &mut self,
        observation: AllocatedEstimateObservation<'_>,
    ) -> Option<RtcpDatagram> {
        let AllocatedEstimateObservation {
            subscriber,
            bitrate_bps,
            verified,
            publisher,
            target,
            now,
        } = observation;
        let ceiling = self.feedback.bitrate_ceiling_bps;
        let key = PublisherMediaKey {
            publisher: publisher.clone(),
            source: target.source(),
        };
        let target_bps = if verified {
            let has_simulcast = target.has_simulcast();
            self.feedback
                .bwe
                .get_or_create(key.clone(), ceiling, has_simulcast)?
                .observe_estimate(subscriber, bitrate_bps, ceiling, now)
        } else {
            self.feedback
                .bwe
                .get_mut(&key)?
                .observe_unverified_estimate(subscriber, bitrate_bps, ceiling, now)
        };
        let bwe = self
            .feedback
            .bwe
            .get_mut(&key)
            .expect("an observed publisher BWE entry remains present");
        if !bwe.should_emit(now) {
            return None;
        }
        bwe.mark_emit(now);
        let advised = self.qos_remb_advice(
            publisher,
            target.source(),
            video_remb_advice(target_bps, ceiling),
        );
        bwe_dispatch(target, advised)
    }
}
