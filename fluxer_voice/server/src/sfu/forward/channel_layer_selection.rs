// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

const LAYER_DOWNSWITCH_HOLD: Duration = Duration::from_millis(50);
const LAYER_UPSWITCH_HOLD: Duration = Duration::from_millis(25);
const CAMERA_TEMPORAL_STEPS_DOWN_MAX: u8 = 1;

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) struct AllocatedVideoLayer {
    pub(super) rid: Arc<str>,
    pub(super) quality: u8,
    pub(super) temporal_id: Option<u8>,
}

#[derive(Debug, Clone, Copy)]
pub(super) struct TemporalBounds {
    pub(super) spatial_choice: bool,
    pub(super) fps_cap: Option<u8>,
}

fn temporal_rank(temporal_id: Option<u8>) -> u16 {
    temporal_id.map_or(u16::MAX, u16::from)
}

enum LayerSwitchChange {
    Unchanged,
    Cleared,
    Pending,
}

impl Channel {
    pub(super) fn rewrite_egress_identity(
        rewrite: EgressIdentityRewrite<'_>,
    ) -> Option<(u32, u16, u32)> {
        let EgressIdentityRewrite {
            continuity,
            media_key,
            egress_ssrc,
            meta,
        } = rewrite;
        if !media_key.source.is_video() {
            return Some((egress_ssrc, meta.sequence, meta.timestamp));
        }
        continuity
            .get_or_start(media_key, egress_ssrc, meta)
            .rewrite(meta)
    }

    pub(super) fn select_layer(
        &mut self,
        selection: LayerSelectionRequest<'_>,
    ) -> Option<LayerKeyframeRequest> {
        let LayerSelectionRequest {
            publisher,
            subscriber,
            source,
            desired,
            quality,
        } = selection;
        if !source.is_video() {
            return None;
        }
        if !self.subscriber_requests_source(subscriber, publisher, source) {
            return None;
        }
        assert!(quality > 0);
        assert!(quality <= u32::from(u8::MAX));
        let key = self
            .current_sink_wants(publisher, subscriber)?
            .media_key(source);
        let (resolved, primary) = {
            let session = self.sessions.get(publisher)?;
            if !session.has_simulcast(source) {
                return None;
            }
            let view = self.video_view(session, subscriber, source);
            let resolved = match view {
                LayerView::Backup => session.default_rid(source, view)?,
                LayerView::Primary => {
                    let requested_quality = u8::try_from(quality).ok().map(|quality| {
                        quality.min(self.egress_quality_ceiling(session, subscriber, source))
                    });
                    session.best_active_rid_for_quality(source, desired, requested_quality)?
                }
            };
            let primary = session
                .default_rid(source, view)
                .unwrap_or_else(|| resolved.clone());
            (resolved, primary)
        };
        match self.stage_layer_switch(key, &resolved, primary) {
            LayerSwitchChange::Unchanged => return None,
            LayerSwitchChange::Cleared => {
                self.update_edge_active_rids(publisher, subscriber, source);
                return None;
            }
            LayerSwitchChange::Pending => {}
        }
        self.update_edge_active_rids(publisher, subscriber, source);
        let layer_ssrc = self
            .sessions
            .get(publisher)?
            .layer_egress_ssrc(source, &resolved)?;
        Some(LayerKeyframeRequest { source, layer_ssrc })
    }

    fn stage_layer_switch(
        &mut self,
        key: SessionMediaKey,
        resolved: &Arc<str>,
        primary: Arc<str>,
    ) -> LayerSwitchChange {
        if let Some(switch) = self.video.layer_switch.get(&key) {
            if switch.target().as_ref() == resolved.as_ref() {
                return LayerSwitchChange::Unchanged;
            }
            if switch.forwarding.as_ref() == resolved.as_ref() {
                let switch = self
                    .video
                    .layer_switch
                    .get_mut(&key)
                    .expect("checked layer switch remains present");
                switch.pending = None;
                switch.pending_generation = None;
                assert!(self.video.layer_switch_pending.remove(&key));
                return LayerSwitchChange::Cleared;
            }
        } else if resolved.as_ref() == primary.as_ref() {
            return LayerSwitchChange::Unchanged;
        }
        let generation = self
            .video
            .layer_switch_generation
            .checked_add(1)
            .expect("layer switch generation exhausted");
        self.video.layer_switch_generation = generation;
        match self.video.layer_switch.get_mut(&key) {
            Some(switch) => {
                switch.pending = Some(Arc::clone(resolved));
                switch.pending_generation = Some(generation);
            }
            None => {
                self.video.layer_switch.insert(
                    key,
                    LayerSwitch {
                        forwarding: primary,
                        pending: Some(Arc::clone(resolved)),
                        pending_generation: Some(generation),
                        camera_reduction: None,
                    },
                );
                self.video
                    .layer_switch_subscribers
                    .entry(key.publisher_media())
                    .or_default()
                    .insert(key.subscriber);
            }
        }
        self.video.layer_switch_pending.insert(key);
        LayerSwitchChange::Pending
    }

    pub(super) fn set_layer_ceiling(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        source: TrackSource,
        quality: u8,
    ) {
        assert!(source.is_video());
        let Some(key) = self
            .current_sink_wants(publisher, subscriber)
            .map(|wants| wants.media_key(source))
        else {
            return;
        };
        self.video.layer_ceiling.insert(key, quality);
        self.video.auto_layer.remove(&key);
    }

    pub(super) fn set_layer_max_fps(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        source: TrackSource,
        max_fps: Option<u16>,
    ) {
        assert!(source.is_video());
        let Some(key) = self
            .current_sink_wants(publisher, subscriber)
            .map(|wants| wants.media_key(source))
        else {
            return;
        };
        match max_fps {
            Some(max_fps) => self.video.layer_max_fps.insert(key, max_fps),
            None => self.video.layer_max_fps.remove(&key),
        };
    }

    fn max_fps_temporal_id(
        &self,
        session: &Session,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        ssrc: u32,
        now: Instant,
    ) -> Option<u8> {
        let key = self
            .current_sink_wants(&demand.publisher, subscriber)?
            .media_key(demand.source);
        let requested = self.video.layer_max_fps.get(&key).copied();
        let max_fps = if demand.source == TrackSource::Camera {
            self.receive_camera_fps(subscriber, requested)?
        } else {
            requested?
        };
        session
            .qos
            .layer(ssrc)?
            .temporal_bytes
            .temporal_id_for_fps(max_fps, now)
    }

    pub(super) fn clear_layer_preferences(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
    ) {
        if self.video.auto_layer.is_empty()
            && self.video.layer_ceiling.is_empty()
            && self.video.layer_max_fps.is_empty()
        {
            return;
        }
        let Some(wants) = self.current_sink_wants(publisher, subscriber) else {
            return;
        };
        let media_keys = [
            wants.media_key(TrackSource::Camera),
            wants.media_key(TrackSource::ScreenVideo),
        ];
        for key in media_keys {
            self.video.auto_layer.remove(&key);
            self.video.layer_ceiling.remove(&key);
            self.video.layer_max_fps.remove(&key);
        }
    }

    pub(super) fn remove_layer_switch(&mut self, key: SessionMediaKey) {
        let Some(switch) = self.video.layer_switch.remove(&key) else {
            return;
        };
        assert_eq!(
            self.video.layer_switch_pending.remove(&key),
            switch.pending.is_some()
        );
        let media_key = key.publisher_media();
        let remove_media_key = self
            .video
            .layer_switch_subscribers
            .get_mut(&media_key)
            .is_some_and(|subscribers| {
                assert!(subscribers.remove(&key.subscriber));
                subscribers.is_empty()
            });
        if remove_media_key {
            self.video.layer_switch_subscribers.remove(&media_key);
        }
    }

    pub(super) fn layer_for_allocation(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        allocation: u32,
        now: Instant,
    ) -> Option<(Arc<str>, u32)> {
        self.allocated_video_layer(subscriber, demand, allocation, now)
            .map(|layer| (layer.rid, u32::from(layer.quality)))
    }

    pub(super) fn allocated_video_layer(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        allocation: u32,
        now: Instant,
    ) -> Option<AllocatedVideoLayer> {
        let session = self.sessions.get(&demand.publisher)?;
        if !session.has_simulcast(demand.source) {
            return None;
        }
        let lowest = self.lowest_eligible_video_layer(subscriber, demand, now)?;
        let lowest_temporal = self.temporal_fit(
            subscriber,
            demand,
            lowest.ssrc,
            allocation,
            TemporalBounds {
                spatial_choice: true,
                fps_cap: self.max_fps_temporal_id(session, subscriber, demand, lowest.ssrc, now),
            },
            now,
        );
        if self.video_layer_cost_bps(subscriber, demand, lowest.ssrc, now) > allocation
            && lowest_temporal.is_none()
        {
            return None;
        }
        if self.video_view(session, subscriber, demand.source) == LayerView::Backup {
            return Some(AllocatedVideoLayer {
                rid: lowest.rid.clone(),
                quality: lowest.quality,
                temporal_id: None,
            });
        }
        let layers = session.video_layers_for(demand.source);
        let step_ceiling = if self.video_is_admitted(subscriber, &demand.publisher, demand.source) {
            self.forwarded_video_ssrc(subscriber, demand)
                .and_then(|ssrc| layers.iter().find(|layer| layer.ssrc == ssrc))
                .and_then(|current| {
                    layers
                        .iter()
                        .filter(|layer| layer.active && layer.quality > current.quality)
                        .map(|layer| layer.quality)
                        .min()
                        .or(Some(current.quality))
                })
                .unwrap_or(u8::MAX)
        } else {
            u8::MAX
        };
        let quality_ceiling = self
            .layer_quality_ceiling(session, subscriber, demand)?
            .min(step_ceiling);
        let mut selected = (lowest, lowest_temporal.flatten());
        for layer in layers {
            if !layer.active
                || layer.quality > quality_ceiling
                || layer.quality < selected.0.quality
            {
                continue;
            }
            if layer.ssrc != selected.0.ssrc
                && self.video_layer_liveness(layer.ssrc, now) != LayerLiveness::Live
            {
                continue;
            }
            let fps_cap = self.max_fps_temporal_id(session, subscriber, demand, layer.ssrc, now);
            let Some(temporal_id) = self.temporal_fit(
                subscriber,
                demand,
                layer.ssrc,
                allocation,
                TemporalBounds {
                    spatial_choice: true,
                    fps_cap,
                },
                now,
            ) else {
                continue;
            };
            if temporal_id.is_some()
                && temporal_id != fps_cap
                && self.retrying_camera_layer(session, subscriber, demand, layer.quality, now)
            {
                continue;
            }
            let better = layer.quality > selected.0.quality
                || temporal_rank(temporal_id) > temporal_rank(selected.1);
            if better {
                selected = (layer, temporal_id);
            }
        }
        Some(AllocatedVideoLayer {
            rid: selected.0.rid.clone(),
            quality: selected.0.quality,
            temporal_id: selected.1,
        })
    }

    fn retrying_camera_layer(
        &self,
        session: &Session,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        quality: u8,
        now: Instant,
    ) -> bool {
        if demand.source != TrackSource::Camera {
            return false;
        }
        let Some(wants) = self.current_sink_wants(&demand.publisher, subscriber) else {
            return false;
        };
        let Some(switch) = self.video.layer_switch.get(&wants.media_key(demand.source)) else {
            return false;
        };
        switch.camera_recovery_hold(quality, now).is_some()
            && session
                .layer_by_rid(demand.source, switch.target())
                .is_some_and(|current| {
                    quality > current.quality
                        && self.video_layer_liveness(current.ssrc, now) == LayerLiveness::Live
                })
    }

    pub(super) fn temporal_fit(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        ssrc: u32,
        allocation: u32,
        bounds: TemporalBounds,
        now: Instant,
    ) -> Option<Option<u8>> {
        let TemporalBounds {
            spatial_choice,
            fps_cap,
        } = bounds;
        let session = self.sessions.get(&demand.publisher)?;
        let observed = self.video_layer_rate_bps(subscriber, demand, ssrc, now)?;
        let temporal = session.qos.layer(ssrc).map(|layer| &layer.temporal_bytes);
        let top = temporal.and_then(|temporal| temporal.top_temporal_id(now));
        let capped = fps_cap.filter(|cap| top.is_some_and(|top| *cap < top));
        if capped.is_none() && layer_allocation_bps(observed) <= allocation {
            return Some(None);
        }
        let temporal = temporal?;
        let top = top?;
        let lowest = if spatial_choice && demand.source == TrackSource::Camera {
            top.saturating_sub(CAMERA_TEMPORAL_STEPS_DOWN_MAX)
        } else {
            0
        };
        let (lowest, highest) = match capped {
            Some(cap) => (lowest.min(cap), cap + 1),
            None => (lowest, top),
        };
        (lowest..highest)
            .rev()
            .find(|temporal_id| {
                temporal
                    .rate_through(*temporal_id, observed, now)
                    .is_some_and(|rate| layer_allocation_bps(rate) <= allocation)
            })
            .map(Some)
    }

    pub(super) fn demand_temporal_minimum_bps(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        now: Instant,
    ) -> Option<u32> {
        let session = self.sessions.get(&demand.publisher)?;
        if !session.has_simulcast(demand.source)
            || self.video_view(session, subscriber, demand.source) == LayerView::Backup
        {
            return None;
        }
        let lowest = self.lowest_eligible_video_layer(subscriber, demand, now)?;
        let observed = self.video_layer_rate_bps(subscriber, demand, lowest.ssrc, now)?;
        let temporal = &session.qos.layer(lowest.ssrc)?.temporal_bytes;
        let top = temporal.top_temporal_id(now)?;
        let floor = if demand.source == TrackSource::Camera {
            top.saturating_sub(CAMERA_TEMPORAL_STEPS_DOWN_MAX)
        } else {
            0
        };
        if floor >= top {
            return None;
        }
        let rate_bps = temporal.rate_through(floor, observed, now)?;
        Some(layer_allocation_bps(rate_bps))
    }

    pub(super) fn apply_allocated_temporal(
        &mut self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        allocation: u32,
        now: Instant,
    ) {
        let Some(key) = self
            .current_sink_wants(&demand.publisher, subscriber)
            .map(|wants| wants.media_key(demand.source))
        else {
            return;
        };
        let Some(session) = self.sessions.get(&demand.publisher) else {
            return;
        };
        let selection: Vec<(u32, u8)> = session
            .all_video_layers(demand.source)
            .filter_map(|layer| {
                self.tracking.layer_rates.get(&layer.ssrc)?.estimate(now)?;
                let temporal_id = match self.temporal_fit(
                    subscriber,
                    demand,
                    layer.ssrc,
                    allocation,
                    TemporalBounds {
                        spatial_choice: false,
                        fps_cap: self
                            .max_fps_temporal_id(session, subscriber, demand, layer.ssrc, now),
                    },
                    now,
                ) {
                    Some(fit) => fit?,
                    None => {
                        session
                            .qos
                            .layer(layer.ssrc)?
                            .temporal_bytes
                            .top_temporal_id(now)?;
                        0
                    }
                };
                Some((layer.ssrc, temporal_id))
            })
            .collect();
        self.tracking
            .egress_continuity
            .set_selection(&key, &selection);
    }

    pub(super) fn layer_quality_ceiling(
        &self,
        session: &Session,
        subscriber: &SessionKey,
        demand: &VideoDemand,
    ) -> Option<u8> {
        let key = self
            .current_sink_wants(&demand.publisher, subscriber)?
            .media_key(demand.source);
        let ceiling = if self.sinks.layers_pending.contains(&demand.publisher) {
            u8::MAX
        } else {
            self.video
                .layer_ceiling
                .get(&key)
                .copied()
                .unwrap_or(u8::MAX)
        };
        Some(ceiling.min(self.egress_quality_ceiling(session, subscriber, demand.source)))
    }

    pub(super) fn layer_probe_bps(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        now: Instant,
    ) -> Option<u32> {
        let session = self.sessions.get(&demand.publisher)?;
        if !session.has_simulcast(demand.source)
            || self.video_view(session, subscriber, demand.source) == LayerView::Backup
        {
            return None;
        }
        let lowest = self.lowest_eligible_video_layer(subscriber, demand, now)?;
        let quality_ceiling = self.layer_quality_ceiling(session, subscriber, demand)?;
        session
            .video_layers_for(demand.source)
            .iter()
            .filter(|layer| {
                layer.active
                    && layer.quality <= quality_ceiling
                    && layer.quality >= lowest.quality
                    && (layer.ssrc == lowest.ssrc
                        || self.video_layer_liveness(layer.ssrc, now) == LayerLiveness::Live)
            })
            .filter_map(|layer| {
                self.tracking
                    .layer_rates
                    .get(&layer.ssrc)
                    .and_then(|rate| rate.estimate(now))
            })
            .map(layer_allocation_bps)
            .max()
            .max(self.layer_wake_probe_bps(subscriber, demand, now))
    }

    pub(super) fn select_auto_layer(
        &mut self,
        selection: AutoLayerSelectionRequest<'_>,
    ) -> Option<LayerKeyframeRequest> {
        let AutoLayerSelectionRequest {
            publisher,
            subscriber,
            source,
            desired,
            desired_quality,
            now,
        } = selection;
        let key = self
            .current_sink_wants(publisher, subscriber)?
            .media_key(source);
        let (current, current_quality, leaves_silent) = {
            let session = self.sessions.get(publisher)?;
            let view = self.video_view(session, subscriber, source);
            let current = match self.video.layer_switch.get(&key) {
                Some(layer_switch) => layer_switch.target().clone(),
                None => session.default_rid(source, view)?,
            };
            let quality = session.layer_by_rid(source, &current)?.quality;
            let leaves_silent =
                self.forwards_silent_layer(session, subscriber, source, key, desired, now);
            (current, quality, leaves_silent)
        };
        if current.as_ref() == desired.as_ref() {
            self.video.auto_layer.remove(&key);
            return None;
        }
        let desired_quality_u8 = u8::try_from(desired_quality).ok()?;
        let reducing = desired_quality_u8 < current_quality;
        let hold = if reducing {
            LAYER_DOWNSWITCH_HOLD
        } else if source == TrackSource::Camera && desired_quality_u8 > current_quality {
            self.video
                .layer_switch
                .get(&key)
                .and_then(|switch| switch.camera_recovery_hold(desired_quality_u8, now))
                .unwrap_or(LAYER_UPSWITCH_HOLD)
        } else {
            LAYER_UPSWITCH_HOLD
        };
        if !leaves_silent && !self.auto_layer_candidate_ready(key, desired, now, hold) {
            return None;
        }
        self.video.auto_layer.remove(&key);
        let request = self.select_layer(LayerSelectionRequest {
            publisher,
            subscriber,
            source,
            desired,
            quality: desired_quality,
        });
        if reducing
            && !leaves_silent
            && source == TrackSource::Camera
            && let Some(switch) = self.video.layer_switch.get_mut(&key)
            && switch.target().as_ref() == desired.as_ref()
        {
            switch.note_camera_reduction(current_quality, now);
        }
        request
    }

    fn video_rid_silent(
        &self,
        session: &Session,
        source: TrackSource,
        rid: &str,
        now: Instant,
    ) -> Option<bool> {
        let layer = session.layer_by_rid(source, rid)?;
        self.tracking
            .layer_rates
            .get(&layer.ssrc)
            .map(|rate| rate.silent(now))
    }

    fn forwards_silent_layer(
        &self,
        session: &Session,
        subscriber: &SessionKey,
        source: TrackSource,
        key: SessionMediaKey,
        running: &str,
        now: Instant,
    ) -> bool {
        let forwarding = match self.video.layer_switch.get(&key) {
            Some(layer_switch) => layer_switch.forwarding.clone(),
            None => {
                let view = self.video_view(session, subscriber, source);
                let Some(rid) = session.default_rid(source, view) else {
                    return false;
                };
                rid
            }
        };
        self.video_rid_silent(session, source, &forwarding, now) == Some(true)
            && self.video_rid_silent(session, source, running, now) == Some(false)
    }

    pub(super) fn forwarded_video_layer_silent(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        running: &str,
        now: Instant,
    ) -> bool {
        let Some(session) = self.sessions.get(&demand.publisher) else {
            return false;
        };
        let Some(wants) = self.current_sink_wants(&demand.publisher, subscriber) else {
            return false;
        };
        let key = wants.media_key(demand.source);
        self.forwards_silent_layer(session, subscriber, demand.source, key, running, now)
    }

    pub(super) fn auto_layer_candidate_ready(
        &mut self,
        key: SessionMediaKey,
        desired: &Arc<str>,
        now: Instant,
        hold: Duration,
    ) -> bool {
        if let Some(decision) = self.video.auto_layer.get_mut(&key) {
            if decision.candidate.as_ref() != desired.as_ref() {
                decision.candidate = desired.clone();
                decision.since = now;
                return false;
            }
            let elapsed = now
                .checked_duration_since(decision.since)
                .expect("automatic layer selection time moved backwards");
            return elapsed >= hold;
        }
        self.video.auto_layer.insert(
            key,
            AutoLayerDecision {
                candidate: desired.clone(),
                since: now,
            },
        );
        false
    }

    pub(super) fn subscriber_media_bound(&self, subscriber: &SessionKey) -> bool {
        self.sessions
            .get(subscriber)
            .is_some_and(Session::is_connected)
    }

    pub(super) fn dispatch_subscriber_layer_keyframe(
        &mut self,
        subscriber: &SessionKey,
        publisher: &SessionKey,
        request: LayerKeyframeRequest,
        now: Instant,
    ) -> bool {
        self.subscriber_media_bound(subscriber)
            && !(request.source.sealed_by_call_group()
                && self.dave_seal_holds_back(subscriber, publisher, now))
            && self.dispatch_layer_keyframe(publisher, request, now)
    }

    pub(super) fn dispatch_layer_keyframe(
        &mut self,
        publisher: &SessionKey,
        request: LayerKeyframeRequest,
        now: Instant,
    ) -> bool {
        if !self
            .tracking
            .keyframe_pli_last
            .should_relay(request.layer_ssrc, now)
        {
            return false;
        }
        if !dispatch_layer_keyframe_with_sessions(
            &self.sessions,
            self.remote.as_deref(),
            publisher,
            &request,
        ) {
            return false;
        }
        self.tracking
            .keyframe_pli_last
            .record_relay(request.layer_ssrc, now);
        true
    }

    pub(super) fn start_layer_switch_keyframe_sweep(&mut self) {
        assert!(self.maintenance.layer_switch_keyframe_sweep.is_none());
        self.maintenance.layer_switch_keyframe_sweep =
            self.video
                .layer_switch_pending
                .last()
                .map(|&upper_bound| LayerSwitchKeyframeSweep {
                    after: None,
                    upper_bound,
                });
    }

    pub(super) fn advance_layer_switch_keyframe_sweep(
        &mut self,
        now: Instant,
        limit: usize,
    ) -> usize {
        assert!(limit > 0);
        let Some(mut sweep) = self.maintenance.layer_switch_keyframe_sweep.take() else {
            return 0;
        };
        let mut examined = 0usize;
        while examined < limit {
            let lower = sweep
                .after
                .map_or(std::ops::Bound::Unbounded, std::ops::Bound::Excluded);
            let Some(key) = self
                .video
                .layer_switch_pending
                .range((lower, std::ops::Bound::Included(sweep.upper_bound)))
                .next()
                .copied()
            else {
                return examined;
            };
            sweep.after = Some(key);
            examined += 1;
            self.request_pending_layer_switch_keyframe(key, now);
        }
        self.maintenance.layer_switch_keyframe_sweep = Some(sweep);
        examined
    }

    fn request_pending_layer_switch_keyframe(&mut self, key: SessionMediaKey, now: Instant) {
        let pending = self
            .video
            .layer_switch
            .get(&key)
            .and_then(|switch| switch.pending.clone())
            .expect("an indexed layer switch is pending");
        let Some(publisher) = self.sessions.get_handle(key.publisher) else {
            return;
        };
        let Some(layer_ssrc) = publisher.layer_egress_ssrc(key.source, &pending) else {
            return;
        };
        let publisher = publisher.key.clone();
        let Some(subscriber) = self
            .sessions
            .get_handle(key.subscriber)
            .map(|subscriber| subscriber.key.clone())
        else {
            return;
        };
        self.dispatch_subscriber_layer_keyframe(
            &subscriber,
            &publisher,
            LayerKeyframeRequest {
                source: key.source,
                layer_ssrc,
            },
            now,
        );
    }

    pub(super) fn ingress_frame_start(&mut self, meta: &IngestMeta) -> bool {
        self.tracking
            .layer_frame_boundary
            .entry(meta.ssrc)
            .or_default()
            .observe(meta.timestamp, meta.sequence, meta.marker)
    }

    pub(super) fn commit_fanout_layer_switch(
        &mut self,
        continuation: &ForwardFanoutContinuation,
        subscriber_handle: SessionHandle,
    ) {
        if continuation.recovery_only {
            return;
        }
        if !continuation.meta.keyframe {
            return;
        }
        if continuation.video_frame_start != Some(true) {
            return;
        }
        let Some(ingress_rid) = continuation.ingress_rid.as_deref() else {
            return;
        };
        let key = SessionMediaKey::new(
            continuation.publisher_handle,
            subscriber_handle,
            continuation.source,
        );
        let Some(switch) = self.video.layer_switch.get(&key) else {
            return;
        };
        if switch.pending.as_deref() != Some(ingress_rid) {
            return;
        }
        let Some(pending_generation) = switch.pending_generation else {
            unreachable!("pending layer switch has a generation")
        };
        if pending_generation > continuation.layer_switch_generation {
            return;
        }
        let subscriber = self
            .sessions
            .get_handle(subscriber_handle)
            .expect("fanout subscriber handle remains present")
            .key
            .clone();
        if let Some(wants) = self.current_sink_wants(&continuation.publisher, &subscriber) {
            assert_eq!(wants.media_key(continuation.source), key);
            let _ = match continuation.source {
                TrackSource::Camera => wants.camera_media_epoch.advance(),
                TrackSource::ScreenVideo => wants.screen_media_epoch.advance(),
                TrackSource::Mic | TrackSource::ScreenAudio | TrackSource::Rtx => {
                    unreachable!("layer switches are video media sources")
                }
            };
        }
        let switch = self
            .video
            .layer_switch
            .get_mut(&key)
            .expect("ready layer switch remains present");
        assert_eq!(switch.pending.as_deref(), Some(ingress_rid));
        assert!(switch.pending_generation.is_some());
        switch.forwarding = Arc::from(ingress_rid);
        switch.pending = None;
        switch.pending_generation = None;
        assert!(self.video.layer_switch_pending.remove(&key));
        self.update_edge_active_rids(&continuation.publisher, &subscriber, continuation.source);
    }
}
