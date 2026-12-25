// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

const LAYER_WAKE_KEEP_NUM: u64 = 9;
const LAYER_WAKE_KEEP_DEN: u64 = 10;

impl Channel {
    pub(super) fn layer_to_wake(
        &self,
        subscriber: &SessionKey,
        demand: &VideoDemand,
        allocation: u32,
        selected_quality: u32,
        now: Instant,
    ) -> Option<(Arc<str>, u32)> {
        let session = self.sessions.get(&demand.publisher)?;
        if !session.has_simulcast(demand.source)
            || self.video_view(session, subscriber, demand.source) == LayerView::Backup
        {
            return None;
        }
        let key = self
            .current_sink_wants(&demand.publisher, subscriber)?
            .media_key(demand.source);
        let target = self.video.layer_switch.get(&key).map(LayerSwitch::target);
        let quality_ceiling = self.layer_quality_ceiling(session, subscriber, demand)?;
        session
            .video_layers_for(demand.source)
            .iter()
            .filter(|layer| {
                layer.active
                    && u32::from(layer.quality) > selected_quality
                    && layer.quality <= quality_ceiling
            })
            .filter(|layer| {
                let targeted = target.is_some_and(|rid| rid.as_ref() == layer.rid.as_ref());
                self.layer_wake_fits(layer, allocation, targeted, now)
            })
            .max_by_key(|layer| layer.quality)
            .map(|layer| (layer.rid.clone(), u32::from(layer.quality)))
    }

    pub(super) fn layer_wake_probe_bps(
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
        let quality_ceiling = self.layer_quality_ceiling(session, subscriber, demand)?;
        session
            .video_layers_for(demand.source)
            .iter()
            .filter(|layer| {
                layer.active && layer.quality <= quality_ceiling && self.layer_waking(layer, now)
            })
            .map(VideoLayer::granted_bitrate_bps)
            .filter(|granted| *granted > 0)
            .map(layer_allocation_bps)
            .max()
    }

    fn layer_waking(&self, layer: &VideoLayer, now: Instant) -> bool {
        self.tracking
            .layer_rates
            .get(&layer.ssrc)
            .is_none_or(|rate| rate.waking(now))
    }

    fn layer_wake_fits(
        &self,
        layer: &VideoLayer,
        allocation: u32,
        targeted: bool,
        now: Instant,
    ) -> bool {
        let expected = layer.granted_bitrate_bps();
        if expected == 0 || !self.layer_waking(layer, now) {
            return false;
        }
        let (num, den) = if targeted {
            (LAYER_WAKE_KEEP_NUM, LAYER_WAKE_KEEP_DEN)
        } else {
            (LAYER_RATE_HEADROOM_NUM, LAYER_RATE_HEADROOM_DEN)
        };
        u64::from(expected) * num <= u64::from(allocation) * den
    }

    pub fn publisher_active_rids(
        &self,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> Vec<Arc<str>> {
        let Some(session) = self.sessions.get(publisher) else {
            return Vec::new();
        };
        if !session.can_publish(source) || !session.has_simulcast(source) {
            return Vec::new();
        }
        let active = self.tracking.active_rids.active(publisher, source);
        if self.remote.is_none() {
            return active;
        }
        let mut active = active;
        for rid in self.link_wanted_rids(publisher, source) {
            if !active.contains(&rid) {
                active.push(rid);
            }
        }
        let order: Vec<Arc<str>> = session
            .video_layers_for(source)
            .iter()
            .map(|layer| Arc::clone(&layer.rid))
            .collect();
        active.sort_by_key(|rid| order.iter().position(|known| known == rid));
        active
    }

    pub(super) fn edge_active_rids(
        &self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        source: TrackSource,
        wants: Option<&SinkWants>,
    ) -> Vec<Arc<str>> {
        assert!(source.is_video());
        let Some(wants) = wants else {
            return Vec::new();
        };
        let Some(publisher_handle) = self.sessions.handle_for_key(publisher) else {
            return Vec::new();
        };
        let Some(subscriber_handle) = self.sessions.handle_for_key(subscriber) else {
            return Vec::new();
        };
        if publisher_handle == subscriber_handle
            || !wants.handles_match(publisher_handle, subscriber_handle)
            || !wants.wants(source)
        {
            return Vec::new();
        }
        let Some(subscriber_session) = self.sessions.get_handle(subscriber_handle) else {
            return Vec::new();
        };
        if !subscriber_session.can_receive() {
            return Vec::new();
        }
        let Some(publisher_session) = self.sessions.get_handle(publisher_handle) else {
            return Vec::new();
        };
        if !publisher_session.can_publish(source) || !publisher_session.has_simulcast(source) {
            return Vec::new();
        }
        let key = wants.media_key(source);
        if let Some(layer) = self.video.layer_switch.get(&key) {
            let mut active = vec![layer.forwarding.clone()];
            if let Some(pending) = &layer.pending
                && pending.as_ref() != layer.forwarding.as_ref()
            {
                active.push(pending.clone());
            }
            return active;
        }
        let view = publisher_session.video_view(source, subscriber_session);
        publisher_session
            .default_rid(source, view)
            .into_iter()
            .collect()
    }

    pub(super) fn current_edge_active_rids(
        &self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        source: TrackSource,
    ) -> Vec<Arc<str>> {
        self.edge_active_rids(
            publisher,
            subscriber,
            source,
            self.current_sink_wants(publisher, subscriber),
        )
    }

    pub(super) fn update_edge_active_rids(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        source: TrackSource,
    ) {
        let current = self.current_edge_active_rids(publisher, subscriber, source);
        self.tracking
            .active_rids
            .replace_edge(publisher, subscriber, source, current);
    }

    pub(super) fn subscriber_requests_source(
        &self,
        subscriber: &SessionKey,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> bool {
        let Some(publisher_handle) = self.sessions.handle_for_key(publisher) else {
            return false;
        };
        let Some(subscriber_handle) = self.sessions.handle_for_key(subscriber) else {
            return false;
        };
        if publisher_handle == subscriber_handle {
            return false;
        }
        if !self
            .sessions
            .get_handle(subscriber_handle)
            .is_some_and(Session::can_receive)
        {
            return false;
        }
        if !self
            .sessions
            .get_handle(publisher_handle)
            .is_some_and(|session| session.can_publish(source))
        {
            return false;
        }
        if source == TrackSource::Mic {
            return true;
        }
        self.current_sink_wants(publisher, subscriber)
            .is_some_and(|wants| wants.wants(source))
    }

    pub(super) fn subscriber_keyframe_ssrc(
        &self,
        subscriber: &SessionKey,
        publisher: &Session,
        source: TrackSource,
        media_ssrc: u32,
    ) -> Option<u32> {
        if !self.subscriber_requests_source(subscriber, &publisher.key, source) {
            return None;
        }
        let admission = self.video_allocation(subscriber, &publisher.key, source)?;
        if !admission.ready
            && let Some(required_rid) = admission.required_rid.as_ref()
        {
            return publisher.layer_egress_ssrc(source, required_rid);
        }
        if !publisher.has_simulcast(source) {
            return Some(media_ssrc);
        }
        let wants = self.current_sink_wants(&publisher.key, subscriber)?;
        let forwarded = forwarding_rid_for(ForwardingRidQuery {
            layer_switch: &self.video.layer_switch,
            publisher,
            media_key: wants.media_key(source),
            layers_pending: self.sinks.layers_pending.contains(&publisher.key),
            source,
            view: self.video_view(publisher, subscriber, source),
        })
        .and_then(|rid| publisher.layer_egress_ssrc(source, &rid));
        Some(forwarded.unwrap_or(media_ssrc))
    }

    pub(super) fn subscriber_wants_source(
        &self,
        subscriber: &SessionKey,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> bool {
        self.subscriber_requests_source(subscriber, publisher, source)
            && (!source.is_video() || self.video_is_admitted(subscriber, publisher, source))
    }
}
