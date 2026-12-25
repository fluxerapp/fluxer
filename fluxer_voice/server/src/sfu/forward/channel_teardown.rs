// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

impl Channel {
    pub(super) fn revoke_subscriber_receive(
        &mut self,
        subscriber: &SessionKey,
        subscriber_handle: SessionHandle,
    ) {
        self.forget_downlink(subscriber_handle, subscriber);
        self.video.active_stream_limit_warned.remove(subscriber);
    }

    pub(super) fn reconcile_permission_incoming_edge(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
    ) {
        let can_receive = self
            .sessions
            .get(subscriber)
            .is_some_and(Session::can_receive);
        if !can_receive && let Some(loss) = self.feedback.downlink_audio_loss.get_mut(publisher) {
            loss.forget_subscriber(subscriber);
            if loss.is_empty() {
                self.feedback.downlink_audio_loss.remove(publisher);
            }
        }
        for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
            if !can_receive {
                let media_key = PublisherMediaKey {
                    publisher: publisher.clone(),
                    source,
                };
                if let Some(bwe) = self.feedback.bwe.get_mut(&media_key) {
                    bwe.forget_subscriber(subscriber);
                    if bwe.is_empty() {
                        self.feedback.bwe.remove(&media_key);
                    }
                }
                if let Some(aggregator) = self.feedback.ltr_acks.get_mut(&media_key) {
                    aggregator.forget_subscriber(subscriber);
                    if aggregator.is_empty() {
                        self.feedback.ltr_acks.remove(&media_key);
                    }
                }
                if let Some(layer_key) = self
                    .current_sink_wants(publisher, subscriber)
                    .map(|wants| wants.media_key(source))
                {
                    self.retire_session_media_state(layer_key);
                }
            }
            self.update_edge_active_rids(publisher, subscriber, source);
        }
    }

    pub(super) fn reconcile_permission_outgoing_edge(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
    ) {
        for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
            let can_publish = self
                .sessions
                .get(publisher)
                .is_some_and(|session| session.can_publish(source));
            if !can_publish {
                if let Some(media_key) = self
                    .current_sink_wants(publisher, subscriber)
                    .map(|wants| wants.media_key(source))
                {
                    self.remove_layer_switch(media_key);
                }
                let remove_admitted = if let Some(admitted) =
                    self.video.admitted_video.get_mut(subscriber)
                {
                    admitted
                        .retain(|entry| &entry.publisher != publisher || entry.source != source);
                    admitted.is_empty()
                } else {
                    false
                };
                if remove_admitted {
                    self.video.admitted_video.remove(subscriber);
                }
            }
            self.update_edge_active_rids(publisher, subscriber, source);
        }
    }

    pub(super) fn revoke_publisher_sources(
        &mut self,
        publisher: &SessionKey,
        publisher_handle: SessionHandle,
        revoked_sources: &[TrackSource],
    ) -> Vec<u32> {
        let mut revoked_ssrcs = HashSet::new();
        if let Some(session) = self.sessions.get(publisher) {
            for ssrc in session.ingress_media_ssrcs() {
                if session
                    .source_for_ssrc(ssrc)
                    .is_some_and(|source| revoked_sources.contains(&source))
                {
                    revoked_ssrcs.insert(ssrc);
                }
            }
        }
        self.feedback
            .ingress_reception
            .retain(|ssrc, _| !revoked_ssrcs.contains(ssrc));
        self.tracking
            .layer_rates
            .retain(|ssrc, _| !revoked_ssrcs.contains(ssrc));
        self.tracking
            .layer_frame_boundary
            .retain(|ssrc, _| !revoked_ssrcs.contains(ssrc));
        self.feedback.transport_cc.remove(publisher);
        if revoked_sources.iter().any(|source| source.is_video()) {
            self.feedback.nacks.remove(publisher);
            self.feedback.history.forget_publisher(publisher);
        }
        for source in revoked_sources
            .iter()
            .copied()
            .filter(|source| source.is_video())
        {
            let publisher_media_key = PublisherMediaKey {
                publisher: publisher.clone(),
                source,
            };
            self.feedback.bwe.remove(&publisher_media_key);
            self.feedback.ltr_acks.remove(&publisher_media_key);
        }
        self.video.auto_layer.retain(|key, _| {
            key.publisher != publisher_handle || !revoked_sources.contains(&key.source)
        });
        self.video.layer_ceiling.retain(|key, _| {
            key.publisher != publisher_handle || !revoked_sources.contains(&key.source)
        });
        self.video.layer_max_fps.retain(|key, _| {
            key.publisher != publisher_handle || !revoked_sources.contains(&key.source)
        });
        self.tracking.egress_continuity.retain_publishers(|key| {
            key.publisher != publisher_handle || !revoked_sources.contains(&key.source)
        });
        self.tracking
            .layer_wants
            .retain(|key, _| &key.publisher != publisher || !revoked_sources.contains(&key.source));
        self.fanout
            .retain_publisher_sources(publisher, revoked_sources);
        if revoked_sources.iter().any(|source| source.is_audio()) {
            self.feedback.downlink_audio_loss.remove(publisher);
        }
        revoked_ssrcs.into_iter().collect()
    }

    pub(super) fn forget_subscriber(
        &mut self,
        key: &SessionKey,
        handle: SessionHandle,
        generation: u64,
    ) {
        self.mark_video_admission_structure_changed();
        self.invalidate_publisher_sink_stream_for_session(key);
        self.forget_receive_subscriber(key);
        let incoming_publishers = self
            .sinks
            .publishers_by_subscriber
            .remove(key)
            .unwrap_or_default();
        for publisher in &incoming_publishers {
            self.update_edge_active_rids(publisher, key, TrackSource::Camera);
            self.update_edge_active_rids(publisher, key, TrackSource::ScreenVideo);
        }
        if !incoming_publishers.is_empty() {
            self.sinks.session_cleanup.push_back(SessionSinkCleanup {
                session: key.clone(),
                session_generation: generation,
                outgoing_wants: std::collections::BTreeMap::new().into_iter(),
                outgoing_selections: std::collections::BTreeMap::new().into_iter(),
                incoming_publishers: incoming_publishers.into_iter(),
                phase: SessionSinkCleanupPhase::OutgoingWants,
            });
        }
        self.feedback.nacks.remove(key);
        self.feedback.history.forget(key);
        self.feedback.transport_cc.remove(key);
        self.forget_downlink(handle, key);
        self.finish_parting_sinks_where(|key| key.subscriber == handle);
        self.tracking.egress_continuity.forget_unapplied(handle);
        if self.tracking.egress_continuity.moving() {
            self.tracking
                .egress_continuity
                .moves_mut()
                .forget_subscriber(handle);
            self.tracking.egress_continuity.settle_moves();
        }
    }

    pub(super) fn forget_publisher(
        &mut self,
        key: &SessionKey,
        handle: SessionHandle,
        generation: u64,
    ) {
        self.mark_video_admission_structure_changed();
        self.invalidate_publisher_sink_stream_for_session(key);
        self.retire_publisher_sink_epoch(key);
        self.forget_broadcast_mic_reserve(key);
        self.forget_audio_forward_slot(key);
        self.forget_receive_session(key);
        self.forget_dave_seal_publisher(handle);
        self.previous_codecs.remove(key);
        self.forget_departed_mic_sequences();
        let outgoing_wants = self.sinks.wants.remove(key).unwrap_or_default();
        let outgoing_selections = self.sinks.selections.remove(key).unwrap_or_default();
        let incoming_publishers = self
            .sinks
            .publishers_by_subscriber
            .remove(key)
            .unwrap_or_default();
        self.tracking.active_rids.remove_publisher(key);
        for publisher in &incoming_publishers {
            self.update_edge_active_rids(publisher, key, TrackSource::Camera);
            self.update_edge_active_rids(publisher, key, TrackSource::ScreenVideo);
        }
        if !outgoing_wants.is_empty()
            || !outgoing_selections.is_empty()
            || !incoming_publishers.is_empty()
        {
            self.sinks.session_cleanup.push_back(SessionSinkCleanup {
                session: key.clone(),
                session_generation: generation,
                outgoing_wants: outgoing_wants.into_iter(),
                outgoing_selections: outgoing_selections.into_iter(),
                incoming_publishers: incoming_publishers.into_iter(),
                phase: SessionSinkCleanupPhase::OutgoingWants,
            });
        }
        self.feedback.nacks.remove(key);
        self.feedback.history.forget(key);
        self.feedback.transport_cc.remove(key);
        self.forget_downlink(handle, key);
        self.feedback.downlink_audio_loss.remove(key);
        for source in [
            TrackSource::Mic,
            TrackSource::Camera,
            TrackSource::ScreenVideo,
            TrackSource::ScreenAudio,
            TrackSource::Rtx,
        ] {
            let media_key = PublisherMediaKey {
                publisher: key.clone(),
                source,
            };
            self.feedback.bwe.remove(&media_key);
            self.feedback.ltr_acks.remove(&media_key);
            self.tracking.layer_wants.remove(&media_key);
            self.fanout.remove(&media_key);
            self.clear_policed(&media_key);
        }
        self.finish_parting_sinks_where(|key| key.subscriber == handle || key.publisher == handle);
        self.tracking.egress_continuity.forget_unapplied(handle);
        if self.tracking.egress_continuity.moving() {
            self.tracking
                .egress_continuity
                .moves_mut()
                .forget_session(handle);
            self.tracking.egress_continuity.settle_moves();
        }
    }

    pub(super) fn dispatch_sink_releases(&self, released: &[SinkRelease]) {
        for release in released {
            let Some(session) = self.sessions.get(&release.subscriber) else {
                continue;
            };
            if let Some(handle) = &session.quic {
                handle.release_sink(release.publisher.clone(), release.source);
            }
        }
    }
}
