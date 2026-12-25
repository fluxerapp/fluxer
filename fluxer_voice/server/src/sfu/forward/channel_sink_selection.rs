// SPDX-License-Identifier: AGPL-3.0-or-later

use super::{
    Channel, ForwardingRidQuery, KeyframeTarget, LayerKeyframeRequest, LayerSelection,
    LayerSelectionRequest, LayerSwitch, LayerView, PublisherSinkMaintenance, RtcpDatagram, Session,
    SessionKey, SinkWants, TrackSource, forwarding_rid_for, keyframe_relay_pli,
};
use std::collections::hash_map::Entry;
use std::sync::Arc;

const CODEC_VIEW_QUALITY_DEFAULT: u8 = 100;

pub(super) struct CameraForwarding {
    publisher: SessionKey,
    subscriber: SessionKey,
    rid: Option<Arc<str>>,
    view: LayerView,
}

impl Channel {
    pub(super) fn apply_streamed_layer_selections(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        selections: &[LayerSelection],
    ) -> Vec<KeyframeTarget> {
        self.clear_layer_preferences(publisher, subscriber);
        self.clear_wanted_pixels(publisher, subscriber);
        let mut targets = Vec::new();
        for selection in selections {
            let Some(quality) = u8::try_from(selection.quality).ok() else {
                continue;
            };
            if !self.subscriber_requests_source(subscriber, publisher, selection.source) {
                continue;
            }
            self.set_layer_ceiling(publisher, subscriber, selection.source, quality);
            self.set_layer_max_fps(publisher, subscriber, selection.source, selection.max_fps);
            self.record_wanted_pixels(
                publisher,
                subscriber,
                selection.source,
                selection.pixel_count,
            );
            if selection.rid.is_empty() {
                continue;
            }
            let Some(request) = self.select_layer(LayerSelectionRequest {
                publisher,
                subscriber,
                source: selection.source,
                desired: &selection.rid,
                quality: selection.quality,
            }) else {
                continue;
            };
            if !self.subscriber_media_bound(subscriber) {
                continue;
            }
            let Some(target) = self.sessions.get(publisher).and_then(|session| {
                let handle = session.quic.clone()?;
                let pli = keyframe_relay_pli(session.base_ssrc, request.layer_ssrc)?;
                Some(KeyframeTarget {
                    media_ssrc: request.layer_ssrc,
                    rtcp: RtcpDatagram::new(handle, pli),
                })
            }) else {
                continue;
            };
            targets.push(target);
        }
        targets
    }

    pub(super) fn record_streamed_active_rids(
        &self,
        task: &mut PublisherSinkMaintenance,
        subscriber: &SessionKey,
        wants: &SinkWants,
    ) {
        if !self
            .current_sink_wants(&task.publisher, subscriber)
            .is_some_and(|current| {
                current.handles_match(wants.publisher_handle, wants.subscriber_handle)
            })
        {
            return;
        }
        let Some(subscriber_session) = self
            .sessions
            .get(subscriber)
            .filter(|session| session.can_receive())
        else {
            return;
        };
        let Some(publisher) = self.sessions.get(&task.publisher) else {
            return;
        };
        for (source, active) in [
            (TrackSource::Camera, &mut task.active_camera_edges),
            (TrackSource::ScreenVideo, &mut task.active_screen_edges),
        ] {
            if !wants.wants(source) {
                continue;
            }
            if !publisher.can_publish(source) {
                continue;
            }
            if !publisher.has_simulcast(source) {
                continue;
            }
            let key = wants.media_key(source);
            let mut rids = Vec::with_capacity(2);
            if let Some(layer) = self.video.layer_switch.get(&key) {
                rids.push(layer.forwarding.clone());
                if let Some(pending) = distinct_pending_rid(layer) {
                    rids.push(pending.clone());
                }
            } else if let Some(default) =
                publisher.default_rid(source, publisher.video_view(source, subscriber_session))
            {
                rids.push(default);
            }
            if !rids.is_empty() {
                assert!(active.insert(subscriber.clone(), rids).is_none());
            }
        }
    }

    pub(super) fn camera_forwarding(&self) -> Vec<CameraForwarding> {
        let mut forwarding = Vec::new();
        for (publisher, subscribers) in &self.sinks.wants {
            let Some(publisher_session) = self
                .sessions
                .get(publisher)
                .filter(|session| session.has_simulcast(TrackSource::Camera))
            else {
                continue;
            };
            for (subscriber, wants) in subscribers {
                if !wants.wants(TrackSource::Camera)
                    || self.current_sink_wants(publisher, subscriber).is_none()
                {
                    continue;
                }
                let view = self.video_view(publisher_session, subscriber, TrackSource::Camera);
                let rid = forwarding_rid_for(ForwardingRidQuery {
                    layer_switch: &self.video.layer_switch,
                    publisher: publisher_session,
                    media_key: wants.media_key(TrackSource::Camera),
                    layers_pending: self.sinks.layers_pending.contains(publisher),
                    source: TrackSource::Camera,
                    view,
                });
                forwarding.push(CameraForwarding {
                    publisher: publisher.clone(),
                    subscriber: subscriber.clone(),
                    rid,
                    view,
                });
            }
        }
        forwarding
    }

    pub(super) fn retarget_camera_forwarding(
        &mut self,
        before: Vec<CameraForwarding>,
    ) -> Vec<(SessionKey, LayerKeyframeRequest)> {
        let mut keyframes = Vec::new();
        for CameraForwarding {
            publisher,
            subscriber,
            rid,
            view,
        } in before
        {
            if let Some(request) = self.retarget_camera_view(&publisher, &subscriber, rid, view)
                && self.subscriber_media_bound(&subscriber)
            {
                keyframes.push((publisher, request));
            }
        }
        keyframes
    }

    fn retarget_camera_view(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        before: Option<Arc<str>>,
        view_before: LayerView,
    ) -> Option<LayerKeyframeRequest> {
        let source = TrackSource::Camera;
        let key = self
            .current_sink_wants(publisher, subscriber)?
            .media_key(source);
        let session = self.sessions.get(publisher)?;
        let view = self.video_view(session, subscriber, source);
        if view == view_before || !session.has_simulcast(source) {
            return None;
        }
        let backup_quality = session
            .camera_backup_layer()
            .map_or(CODEC_VIEW_QUALITY_DEFAULT, |layer| layer.quality);
        let desired = session.default_rid(source, view)?;
        if let Entry::Vacant(vacant) = self.video.layer_switch.entry(key) {
            let before = before?;
            if before.as_ref() == desired.as_ref() {
                return None;
            }
            vacant.insert(LayerSwitch {
                forwarding: before,
                pending: None,
                pending_generation: None,
                camera_reduction: None,
            });
            self.video
                .layer_switch_subscribers
                .entry(key.publisher_media())
                .or_default()
                .insert(key.subscriber);
        }
        let quality = self
            .video
            .layer_ceiling
            .get(&key)
            .copied()
            .unwrap_or(CODEC_VIEW_QUALITY_DEFAULT)
            .min(backup_quality);
        if quality == 0 {
            return None;
        }
        let request = self.select_layer(LayerSelectionRequest {
            publisher,
            subscriber,
            source,
            desired: &desired,
            quality: u32::from(quality),
        });
        self.update_edge_active_rids(publisher, subscriber, source);
        request
    }

    pub(super) fn video_view(
        &self,
        publisher: &Session,
        subscriber: &SessionKey,
        source: TrackSource,
    ) -> LayerView {
        self.sessions
            .get(subscriber)
            .map_or(LayerView::Primary, |subscriber| {
                publisher.video_view(source, subscriber)
            })
    }

    pub(super) fn publisher_sink_maintenance_is_current(
        &self,
        task: &PublisherSinkMaintenance,
    ) -> bool {
        if self.publisher_sink_plan_generation(&task.publisher)
            != Some(task.publisher_plan_generation)
        {
            return false;
        }
        self.sessions
            .get(&task.publisher)
            .is_some_and(|session| session.generation == task.publisher_generation)
    }
}

fn distinct_pending_rid(layer: &LayerSwitch) -> Option<&Arc<str>> {
    let pending = layer.pending.as_ref()?;
    if pending.as_ref() == layer.forwarding.as_ref() {
        return None;
    }
    Some(pending)
}
