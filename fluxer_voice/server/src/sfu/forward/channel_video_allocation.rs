// SPDX-License-Identifier: AGPL-3.0-or-later

use super::channel_layer_selection::TemporalBounds;
use super::*;

const VIDEO_UNOBSERVED_BOOTSTRAP_BPS: u32 = 2_000_000;
const _: () = assert!(VIDEO_UNOBSERVED_BOOTSTRAP_BPS > BITRATE_BPS_FLOOR);
const _: () = assert!(VIDEO_UNOBSERVED_BOOTSTRAP_BPS < VIDEO_REMB_CEILING_BPS);

struct BootstrapVideoAdmissionDecision {
    allocation_bps: u32,
    required_rid: Option<Arc<str>>,
    ready: bool,
    last_keyframe_request: Option<Instant>,
}

impl Channel {
    pub(super) fn video_allocation(
        &self,
        subscriber: &SessionKey,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> Option<&AdmittedVideo> {
        self.video
            .admitted_video
            .get(subscriber)?
            .get(publisher, source)
    }

    pub(super) fn replace_video_admissions(
        &mut self,
        subscriber: &SessionKey,
        mut admitted: Vec<AdmittedVideo>,
    ) {
        if let Some(previous_admissions) = self.video.admitted_video.get(subscriber) {
            for next in &mut admitted {
                assert!(next.attempt.is_none());
                if next.ready {
                    continue;
                }
                let Some(previous) = previous_admissions.get(&next.publisher, next.source) else {
                    continue;
                };
                if previous.ready || previous.required_rid != next.required_rid {
                    continue;
                }
                next.attempt = previous.attempt;
            }
        }
        let next_admissions = SubscriberVideoAdmissions::from_priority(admitted);
        let previous_ready: HashSet<PublisherMediaKey> = self
            .video
            .admitted_video
            .get(subscriber)
            .into_iter()
            .flat_map(SubscriberVideoAdmissions::iter)
            .filter(|entry| entry.ready)
            .map(|entry| PublisherMediaKey {
                publisher: entry.publisher.clone(),
                source: entry.source,
            })
            .collect();
        let next_ready: HashSet<PublisherMediaKey> = next_admissions
            .iter()
            .filter(|entry| entry.ready)
            .map(|entry| PublisherMediaKey {
                publisher: entry.publisher.clone(),
                source: entry.source,
            })
            .collect();
        let invalidated: Vec<(SessionKey, TrackSource)> = self
            .video
            .admitted_video
            .get(subscriber)
            .into_iter()
            .flat_map(SubscriberVideoAdmissions::iter)
            .filter(|previous| {
                next_admissions
                    .get(&previous.publisher, previous.source)
                    .is_none_or(|next| {
                        (previous.ready && !next.ready)
                            || (!previous.ready && next.required_rid != previous.required_rid)
                    })
            })
            .map(|entry| (entry.publisher.clone(), entry.source))
            .collect();
        self.video
            .admitted_video
            .insert(subscriber.clone(), next_admissions);
        for key in next_ready.difference(&previous_ready) {
            self.feedback
                .ltr_acks
                .entry(key.clone())
                .or_insert_with(LtrAckAggregator::new)
                .admit_subscriber(subscriber);
        }
        for (publisher, source) in invalidated {
            self.invalidate_video_admission(subscriber, publisher, source);
        }
        self.refresh_sink_state(subscriber);
    }

    pub(super) fn invalidate_video_admission(
        &mut self,
        subscriber: &SessionKey,
        publisher: SessionKey,
        source: TrackSource,
    ) {
        let key = PublisherMediaKey {
            publisher: publisher.clone(),
            source,
        };
        if let Some(aggregator) = self.feedback.ltr_acks.get_mut(&key) {
            aggregator.forget_subscriber(subscriber);
            if aggregator.is_empty() {
                self.feedback.ltr_acks.remove(&key);
            }
        }
        if let Some(handle) = self
            .sessions
            .get(subscriber)
            .and_then(|session| session.quic.as_ref())
        {
            handle.release_sink(publisher, source);
        }
    }

    pub(super) fn invalidate_subscriber_video_admissions_for_transport(
        &mut self,
        subscriber: &SessionKey,
        now: Instant,
    ) {
        let Some(admissions) = self.video.admitted_video.get_mut(subscriber) else {
            return;
        };
        let mut previous_ready = Vec::with_capacity(admissions.len());
        for admission in admissions.iter_mut() {
            if admission.ready {
                previous_ready.push(PublisherMediaKey {
                    publisher: admission.publisher.clone(),
                    source: admission.source,
                });
            }
            admission.ready = false;
            admission.attempt = None;
            admission.last_keyframe_request = None;
        }
        for key in &previous_ready {
            if let Some(aggregator) = self.feedback.ltr_acks.get_mut(key) {
                aggregator.forget_subscriber(subscriber);
            }
        }
        for key in previous_ready {
            if self
                .feedback
                .ltr_acks
                .get(&key)
                .is_some_and(LtrAckAggregator::is_empty)
            {
                self.feedback.ltr_acks.remove(&key);
            }
        }
        self.request_pending_admission_keyframes(subscriber, now);
    }

    pub(super) fn video_is_admitted(
        &self,
        subscriber: &SessionKey,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> bool {
        video_is_admitted_in_map(&self.video.admitted_video, subscriber, publisher, source)
    }

    pub(super) fn video_demands(&mut self, subscriber: &SessionKey) -> Vec<VideoDemand> {
        if !self
            .sessions
            .get(subscriber)
            .is_some_and(Session::can_receive)
        {
            return Vec::new();
        }
        let Some(publishers) = self.sinks.publishers_by_subscriber.get(subscriber) else {
            return Vec::new();
        };
        let capacity = publishers
            .len()
            .checked_mul(2)
            .expect("video demand capacity overflow")
            .min(ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX);
        let mut demands = Vec::with_capacity(capacity);
        let mut truncated = false;
        for publisher in publishers {
            if publisher == subscriber {
                continue;
            }
            let Some(wants) = self.current_sink_wants(publisher, subscriber) else {
                continue;
            };
            for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
                if wants.wants(source)
                    && self.video_source_is_active(publisher, source)
                    && self.egress_admits(publisher, subscriber, source)
                {
                    if demands.len() >= ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX {
                        truncated = true;
                        break;
                    }
                    demands.push(VideoDemand::new(publisher.clone(), source));
                }
            }
            if truncated {
                break;
            }
        }
        if truncated {
            if self
                .video
                .active_stream_limit_warned
                .insert(subscriber.clone())
            {
                tracing::warn!(
                    subscriber_user_id = subscriber.user_id.as_ref(),
                    subscriber_session_id = subscriber.session_id.as_ref(),
                    limit = ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX,
                    "subscriber active video stream safety bound reached"
                );
            }
        } else {
            self.video.active_stream_limit_warned.remove(subscriber);
        }
        demands
    }

    pub(super) fn video_source_is_active(
        &self,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> bool {
        assert!(source.is_video());
        if source == TrackSource::Camera && self.camera_paused(publisher) {
            return false;
        }
        let Some(session) = self.sessions.get(publisher) else {
            return false;
        };
        if !session.can_publish(source) {
            return false;
        }
        let layers = session.video_layers_for(source);
        if layers.is_empty() {
            return session.egress_ssrc_for(source).is_some();
        }
        layers.iter().any(|layer| layer.active)
    }

    fn demand_minimum_ssrc(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        now: Instant,
    ) -> Option<u32> {
        let session = self.sessions.get(&demand.publisher)?;
        if session.has_simulcast(demand.source) {
            return Some(
                self.lowest_eligible_video_layer(subscriber, demand, now)?
                    .ssrc,
            );
        }
        session.egress_ssrc_for(demand.source)
    }

    pub(super) fn demand_minimum_bps(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        now: Instant,
    ) -> Option<u32> {
        let ssrc = self.demand_minimum_ssrc(subscriber, demand, now)?;
        Some(self.video_layer_cost_bps(subscriber, demand, ssrc, now))
    }

    pub(super) fn forwarded_video_ssrc(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
    ) -> Option<u32> {
        let session = self.sessions.get(&demand.publisher)?;
        if !session.has_simulcast(demand.source) {
            return session.egress_ssrc_for(demand.source);
        }
        let media_key = self
            .current_sink_wants(&demand.publisher, subscriber)?
            .media_key(demand.source);
        let rid = forwarding_rid_for(ForwardingRidQuery {
            layer_switch: &self.video.layer_switch,
            publisher: session,
            media_key,
            layers_pending: self.sinks.layers_pending.contains(&demand.publisher),
            source: demand.source,
            view: self.video_view(session, subscriber, demand.source),
        })?;
        session.layer_egress_ssrc(demand.source, &rid)
    }

    pub(super) fn video_layer_rate_bps(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        ssrc: u32,
        now: Instant,
    ) -> Option<u32> {
        let rate = self.tracking.layer_rates.get(&ssrc)?;
        let observed = rate.estimate(now)?;
        if demand.source != TrackSource::Camera
            || !self.video_is_admitted(subscriber, &demand.publisher, demand.source)
            || self.forwarded_video_ssrc(subscriber, demand) != Some(ssrc)
        {
            return Some(observed);
        }
        Some(
            rate.primary_estimate(now)
                .filter(|delta_bps| *delta_bps > 0)
                .unwrap_or(observed),
        )
    }

    pub(super) fn forwarded_video_overhead_bps(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        now: Instant,
    ) -> u32 {
        self.forwarded_video_ssrc(subscriber, demand)
            .and_then(|ssrc| self.tracking.layer_rates.get(&ssrc))
            .and_then(|rate| rate.overhead_estimate(now))
            .unwrap_or(0)
    }

    pub(super) fn video_layer_cost_bps(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        ssrc: u32,
        now: Instant,
    ) -> u32 {
        assert!(ssrc != 0);
        self.video_layer_rate_bps(subscriber, demand, ssrc, now)
            .map_or(VIDEO_UNOBSERVED_BOOTSTRAP_BPS, layer_allocation_bps)
    }

    pub(super) fn demand_minimum_measured(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        now: Instant,
    ) -> bool {
        self.demand_minimum_ssrc(subscriber, demand, now)
            .filter(|ssrc| *ssrc != 0)
            .and_then(|ssrc| self.tracking.layer_rates.get(&ssrc))
            .and_then(|rate| rate.estimate(now))
            .is_some()
    }

    pub(super) fn single_layer_video_rate_bps(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        now: Instant,
    ) -> Option<Option<u32>> {
        let session = self.sessions.get(&demand.publisher)?;
        if session.has_simulcast(demand.source) {
            return None;
        }
        let ssrc = session.egress_ssrc_for(demand.source)?;
        Some(self.video_layer_rate_bps(subscriber, demand, ssrc, now))
    }

    pub(super) fn video_source_requirement_bps(&self, ssrc: u32, now: Instant) -> u32 {
        assert!(ssrc != 0);
        self.tracking
            .layer_rates
            .get(&ssrc)
            .and_then(|rate| rate.estimate(now))
            .map(layer_allocation_bps)
            .unwrap_or(VIDEO_UNOBSERVED_BOOTSTRAP_BPS)
    }

    pub(super) fn video_layer_liveness(&self, ssrc: u32, now: Instant) -> LayerLiveness {
        self.tracking
            .layer_rates
            .get(&ssrc)
            .map_or(LayerLiveness::Warming, |rate| rate.liveness(now))
    }

    pub(super) fn lowest_eligible_video_layer<'a>(
        &'a self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        now: Instant,
    ) -> Option<&'a VideoLayer> {
        let session = self.sessions.get(&demand.publisher)?;
        let key = self
            .current_sink_wants(&demand.publisher, subscriber)?
            .media_key(demand.source);
        let quality_ceiling = if self.sinks.layers_pending.contains(&demand.publisher) {
            u8::MAX
        } else {
            self.video
                .layer_ceiling
                .get(&key)
                .copied()
                .unwrap_or(u8::MAX)
        }
        .min(self.egress_quality_ceiling(session, subscriber, demand.source));
        if self.video_view(session, subscriber, demand.source) == LayerView::Backup {
            return session.camera_backup_layer().filter(|layer| layer.active);
        }
        let layers = session.video_layers_for(demand.source);
        let flowing = |layer: &&VideoLayer| {
            self.video_layer_liveness(layer.ssrc, now) != LayerLiveness::Stalled
        };
        let active = || layers.iter().filter(|layer| layer.active);
        let within_ceiling = || active().filter(|layer| layer.quality <= quality_ceiling);
        within_ceiling()
            .filter(flowing)
            .min_by_key(|layer| layer.quality)
            .or_else(|| {
                active()
                    .filter(flowing)
                    .filter(|layer| {
                        demand.source != TrackSource::Camera
                            || self
                                .tracking
                                .layer_rates
                                .get(&layer.ssrc)
                                .is_some_and(|rate| !rate.silent(now))
                    })
                    .min_by_key(|layer| layer.quality)
            })
            .or_else(|| within_ceiling().min_by_key(|layer| layer.quality))
            .or_else(|| active().filter(flowing).min_by_key(|layer| layer.quality))
            .or_else(|| active().min_by_key(|layer| layer.quality))
    }

    pub(super) fn admission_target_rid(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        allocation: u32,
        now: Instant,
    ) -> Option<Arc<str>> {
        let session = self
            .sessions
            .get(&demand.publisher)
            .expect("allocated video publisher remains live");
        if !session.has_simulcast(demand.source) {
            return None;
        }
        let (rid, _) = self
            .layer_for_allocation_or_lowest(subscriber, demand, allocation, now)
            .expect("allocated simulcast demand has an eligible layer");
        Some(rid)
    }

    pub(super) fn layer_for_allocation_or_lowest(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        allocation: u32,
        now: Instant,
    ) -> Option<(Arc<str>, u32)> {
        self.layer_for_allocation(subscriber, demand, allocation, now)
            .or_else(|| {
                self.lowest_eligible_video_layer(subscriber, demand, now)
                    .map(|layer| (layer.rid.clone(), u32::from(layer.quality)))
            })
    }

    pub(super) fn current_video_layer_fits_allocation(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        allocation: u32,
        now: Instant,
    ) -> bool {
        let Some(ssrc) = self.forwarded_video_ssrc(subscriber, demand) else {
            return false;
        };
        self.video_layer_cost_bps(subscriber, demand, ssrc, now) <= allocation
            || self
                .temporal_fit(
                    subscriber,
                    demand,
                    ssrc,
                    allocation,
                    TemporalBounds {
                        spatial_choice: true,
                        fps_cap: None,
                    },
                    now,
                )
                .is_some()
    }

    fn bootstrap_video_admission_snapshot(
        &mut self,
        snapshot: SubscriberVideoAdmissionSnapshot,
        now: Instant,
    ) -> (usize, Vec<SessionKey>) {
        let SubscriberVideoAdmissionSnapshot {
            subscriber,
            demands,
            ..
        } = snapshot;
        let plans = self.build_video_allocation_plans_from_demands(&subscriber, demands, now);
        let Some(selected) = plans
            .iter()
            .find(|plan| !plan.paused_for_budget && plan.minimum_bps.is_some())
        else {
            self.forget_bootstrap_video_estimates(&subscriber, &plans);
            self.replace_video_admissions(&subscriber, Vec::new());
            return (0, Vec::new());
        };
        let Some(mut decision) =
            self.bootstrap_video_admission_decision(&subscriber, selected, now)
        else {
            self.forget_bootstrap_video_estimates(&subscriber, &plans);
            self.replace_video_admissions(&subscriber, Vec::new());
            return (0, Vec::new());
        };
        let mut changed = Vec::new();
        if self.select_bootstrap_video_layer(&subscriber, selected, &mut decision, now) {
            changed.push(selected.demand.publisher.clone());
        }
        let admitted = vec![AdmittedVideo {
            publisher: selected.demand.publisher.clone(),
            source: selected.demand.source,
            ready: decision.ready,
            required_rid: decision.required_rid,
            last_keyframe_request: decision.last_keyframe_request,
            attempt: None,
            over_budget_since: None,
            temporal_floor: false,
        }];
        self.forget_bootstrap_video_estimates(&subscriber, &plans);
        self.replace_video_admissions(&subscriber, admitted);
        self.request_pending_admission_keyframes(&subscriber, now);
        let emitted = self.enqueue_allocated_publisher_estimate(
            AllocatedPublisherEstimate {
                subscriber: &subscriber,
                demand: &selected.demand,
                allocation_bps: decision.allocation_bps,
                verified: false,
            },
            now,
        );
        (emitted, changed)
    }

    fn bootstrap_video_admission_decision(
        &self,
        subscriber: &SessionKey,
        selected: &VideoAllocationPlan,
        now: Instant,
    ) -> Option<BootstrapVideoAdmissionDecision> {
        let allocation_bps = selected
            .minimum_bps
            .expect("active video demand has a bounded allocation");
        assert!(allocation_bps > 0);
        let has_simulcast = self
            .sessions
            .get(&selected.demand.publisher)
            .is_some_and(|session| session.has_simulcast(selected.demand.source));
        let required_rid = if has_simulcast {
            Some(
                self.lowest_eligible_video_layer(subscriber, &selected.demand, now)?
                    .rid
                    .clone(),
            )
        } else {
            None
        };
        let current_matches = required_rid.as_ref().is_none_or(|required| {
            self.current_bootstrap_video_rid(subscriber, &selected.demand)
                .is_some_and(|current| current.as_ref() == required.as_ref())
        });
        let target_changed = selected.required_rid != required_rid;
        Some(BootstrapVideoAdmissionDecision {
            allocation_bps,
            required_rid,
            ready: selected.previous_rank.is_some() && selected.was_ready && current_matches,
            last_keyframe_request: if target_changed {
                None
            } else {
                selected.last_keyframe_request
            },
        })
    }

    fn current_bootstrap_video_rid(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
    ) -> Option<Arc<str>> {
        let publisher = self.sessions.get(&demand.publisher)?;
        let media_key = self
            .current_sink_wants(&demand.publisher, subscriber)?
            .media_key(demand.source);
        forwarding_rid_for(ForwardingRidQuery {
            layer_switch: &self.video.layer_switch,
            publisher,
            media_key,
            layers_pending: self.sinks.layers_pending.contains(&demand.publisher),
            source: demand.source,
            view: self.video_view(publisher, subscriber, demand.source),
        })
    }

    fn select_bootstrap_video_layer(
        &mut self,
        subscriber: &SessionKey,
        selected: &VideoAllocationPlan,
        decision: &mut BootstrapVideoAdmissionDecision,
        now: Instant,
    ) -> bool {
        if decision.ready {
            return false;
        }
        let Some(rid) = decision.required_rid.as_ref() else {
            return false;
        };
        let quality = self
            .sessions
            .get(&selected.demand.publisher)
            .and_then(|session| session.layer_by_rid(selected.demand.source, rid))
            .map(|layer| u32::from(layer.quality));
        let Some(request) = quality.and_then(|quality| {
            self.select_layer(LayerSelectionRequest {
                publisher: &selected.demand.publisher,
                subscriber,
                source: selected.demand.source,
                desired: rid,
                quality,
            })
        }) else {
            return false;
        };
        if self.dispatch_subscriber_layer_keyframe(
            subscriber,
            &selected.demand.publisher,
            request,
            now,
        ) {
            decision.last_keyframe_request = Some(now);
        }
        true
    }

    fn forget_bootstrap_video_estimates(
        &mut self,
        subscriber: &SessionKey,
        plans: &[VideoAllocationPlan],
    ) {
        for plan in plans {
            self.forget_allocated_publisher_estimate(subscriber, &plan.demand);
        }
    }

    pub(super) fn reconcile_subscriber_video_admission_snapshot(
        &mut self,
        snapshot: SubscriberVideoAdmissionSnapshot,
        now: Instant,
    ) -> (usize, Vec<SessionKey>) {
        let retained = self
            .video
            .retained_budget
            .get(&snapshot.subscriber)
            .filter(|budget| now < budget.expires_at)
            .map(|budget| budget.bitrate_bps);
        match retained {
            Some(bitrate_bps) => {
                self.reconcile_retained_video_budget_snapshot(snapshot, bitrate_bps, now)
            }
            None => {
                self.remove_retained_video_budget(&snapshot.subscriber);
                self.bootstrap_video_admission_snapshot(snapshot, now)
            }
        }
    }

    pub(super) fn request_pending_admission_keyframes(
        &mut self,
        subscriber: &SessionKey,
        now: Instant,
    ) {
        self.ask_pending_admission_keyframes(subscriber, now, PendingKeyframeAsk::Any);
    }

    pub(super) fn ask_pending_admission_keyframes(
        &mut self,
        subscriber: &SessionKey,
        now: Instant,
        ask: PendingKeyframeAsk<'_>,
    ) {
        ask_pending_admission_keyframes_in_parts(
            PendingAdmissionKeyframeSweep {
                admitted_video: &mut self.video.admitted_video,
                keyframe_pli_last: &mut self.tracking.keyframe_pli_last,
                layer_switch: &self.video.layer_switch,
                publisher_sink_layers_pending: &self.sinks.layers_pending,
                sessions: &self.sessions,
                remote: self.remote.as_deref(),
                subscriber,
                now,
            },
            ask,
        );
    }

    pub(super) fn apply_allocated_layer(
        &mut self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        allocation: u32,
        now: Instant,
    ) -> bool {
        let Some((rid, quality)) =
            self.layer_for_allocation_or_lowest(subscriber, demand, allocation, now)
        else {
            return false;
        };
        let (rid, quality) = if self.forwarded_video_layer_silent(subscriber, demand, &rid, now) {
            (rid, quality)
        } else {
            self.layer_to_wake(subscriber, demand, allocation, quality, now)
                .unwrap_or((rid, quality))
        };
        let Some(request) = self.select_auto_layer(AutoLayerSelectionRequest {
            publisher: &demand.publisher,
            subscriber,
            source: demand.source,
            desired: &rid,
            desired_quality: quality,
            now,
        }) else {
            return false;
        };
        if !self.subscriber_media_bound(subscriber) {
            return true;
        }
        self.dispatch_layer_keyframe(&demand.publisher, request, now)
    }

    pub(super) fn retain_video_budget(
        &mut self,
        subscriber: &SessionKey,
        bitrate_bps: u32,
        basis: RetainedBudgetBasis,
        now: Instant,
    ) {
        self.remove_retained_video_budget(subscriber);
        self.video.next_retained_budget_expiry_id = self
            .video
            .next_retained_budget_expiry_id
            .checked_add(1)
            .expect("retained video budget expiry identifier exhausted");
        let expiry_id = self.video.next_retained_budget_expiry_id;
        let expires_at = now + BWE_ESTIMATE_STALE;
        assert!(
            self.video
                .retained_budget_expiries
                .insert((expires_at, expiry_id), subscriber.clone())
                .is_none()
        );
        assert!(
            self.video
                .retained_budget
                .insert(
                    subscriber.clone(),
                    RetainedVideoBudget {
                        bitrate_bps,
                        basis,
                        expires_at,
                        expiry_id,
                    },
                )
                .is_none()
        );
    }

    pub(super) fn remove_retained_video_budget(&mut self, subscriber: &SessionKey) -> bool {
        let Some(budget) = self.video.retained_budget.remove(subscriber) else {
            return false;
        };
        assert!(
            self.video
                .retained_budget_expiries
                .remove(&(budget.expires_at, budget.expiry_id))
                .is_some()
        );
        true
    }

    pub(super) fn advance_expired_retained_video_budgets(
        &mut self,
        now: Instant,
        limit: usize,
    ) -> usize {
        assert!(limit > 0);
        let mut examined = 0usize;
        while examined < limit {
            let Some((&(expires_at, expiry_id), _)) =
                self.video.retained_budget_expiries.first_key_value()
            else {
                break;
            };
            if now < expires_at {
                break;
            }
            let (_, subscriber) = self
                .video
                .retained_budget_expiries
                .pop_first()
                .expect("observed retained video budget expiry remains present");
            examined += 1;
            if self
                .video
                .retained_budget
                .get(&subscriber)
                .is_some_and(|budget| budget.expiry_id == expiry_id)
            {
                self.video.retained_budget.remove(&subscriber);
            }
        }
        examined
    }

    pub(super) fn expired_retained_video_budget_pending(&self, now: Instant) -> bool {
        self.video
            .retained_budget_expiries
            .first_key_value()
            .is_some_and(|(&(expires_at, _), _)| now >= expires_at)
    }
}
