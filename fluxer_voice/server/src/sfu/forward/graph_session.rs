// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

impl ChannelGraph {
    pub fn session_generation_matches(
        &self,
        channel: &str,
        key: &SessionKey,
        generation: u64,
    ) -> bool {
        self.channels
            .get(channel)
            .and_then(|entry| entry.sessions.get(key))
            .is_some_and(|session| session.generation == generation)
    }

    pub fn session_base_ssrc_matches(&self, channel: &str, key: &SessionKey, ssrc: u32) -> bool {
        self.channels
            .get(channel)
            .and_then(|entry| entry.sessions.get(key))
            .is_some_and(|session| session.base_ssrc == ssrc)
    }

    pub(crate) fn seed_downlink(
        &mut self,
        channel_key: &str,
        key: &SessionKey,
        initial_bps: u32,
        now: Instant,
    ) -> bool {
        let Some(entry) = self.channels.get_mut(channel_key) else {
            return false;
        };
        let Some(handle) = entry.sessions.handle_for_key(key) else {
            return false;
        };
        entry.seed_downlink(handle, initial_bps, now)
    }

    pub(crate) fn add_session_with_generation(
        &mut self,
        channel_key: &str,
        admission: SessionAdmission,
        reserved_capacity: Option<ProvisionedSessionPermit>,
    ) -> Result<(), SessionError> {
        let base_ssrc = admission.base_ssrc;
        assert!(base_ssrc != 0);
        self.supersede_remote_publisher(channel_key, &admission.key);
        if !self.try_claim_ssrcs(channel_key, &[base_ssrc]) {
            return Err(SessionError::DuplicateSsrc(base_ssrc));
        }
        let result = self.add_session_with_claimed_ssrc(channel_key, admission, reserved_capacity);
        if result.is_err() {
            self.release_claimed_ssrcs(channel_key, &[base_ssrc]);
        }
        result
    }

    fn add_session_with_claimed_ssrc(
        &mut self,
        channel_key: &str,
        admission: SessionAdmission,
        reserved_capacity: Option<ProvisionedSessionPermit>,
    ) -> Result<(), SessionError> {
        if self.convert_held_remote(channel_key, &admission) {
            return Ok(());
        }
        let key = admission.key.clone();
        let generation = admission.generation;
        let ingress_caps = self.voice_caps.ingress;
        let capacity_permit = match self.evict_existing_session(channel_key, &key, generation)? {
            Some(permit) => permit,
            None => match reserved_capacity {
                Some(permit) => permit,
                None => self.provisioned_session_capacity.try_acquire()?,
            },
        };
        self.create_channel(channel_key);
        let entry = self
            .channels
            .get_mut(channel_key)
            .expect("created channel must remain present");
        entry
            .sessions
            .insert(Session::new(admission, ingress_caps), Some(capacity_permit))
            .expect("preflighted session replacement must remain insertable");
        entry.register_publisher_sink_epoch(&key);
        Ok(())
    }

    pub fn set_session_permissions(
        &mut self,
        channel: &str,
        key: &SessionKey,
        update: SessionPermissionUpdate,
    ) -> Result<bool, SessionError> {
        let SessionPermissionUpdate {
            session_generation,
            permissions_generation,
            permissions,
            dave_executed_at,
        } = update;
        let now = crate::clock::now();
        let mut layer_wants_publishers = {
            let Some(entry) = self.channels.get_mut(channel) else {
                return Err(SessionError::StaleGeneration);
            };
            let (previous, target_quic, session_handle, changed) = {
                let session_handle = entry
                    .sessions
                    .handle_for_key(key)
                    .ok_or(SessionError::StaleGeneration)?;
                let Some(session) = entry.sessions.get_mut(key) else {
                    return Err(SessionError::StaleGeneration);
                };
                if session.generation != session_generation {
                    return Err(SessionError::StaleGeneration);
                }
                let previous = session.permissions;
                let target_quic = session.quic.clone();
                let changed = session.update_permissions(permissions_generation, permissions)?;
                (previous, target_quic, session_handle, changed)
            };
            if !changed {
                return Ok(false);
            }
            if previous.publish_mic != permissions.publish_mic {
                entry.mic_permissions_changed();
            }
            entry.invalidate_publisher_sink_stream_for_session(key);
            if !previous.receive
                && permissions.receive
                && let Some(executed_at) = dave_executed_at
            {
                entry.hold_dave_seal_for_joiner(key, executed_at, now);
            }
            if previous.receive != permissions.receive {
                if let Some(handle) = &target_quic {
                    let barrier = handle.set_receive_enabled(permissions.receive);
                    entry.record_teardown_barrier(barrier);
                    entry
                        .sinks
                        .connected_media
                        .set_receive_enabled(session_handle, permissions.receive);
                }
                if !permissions.receive {
                    entry.revoke_subscriber_receive(key, session_handle);
                }
            }
            let revoked_sources: Vec<TrackSource> = [
                (previous.publish_mic && !permissions.publish_mic).then_some(TrackSource::Mic),
                (previous.publish_camera && !permissions.publish_camera)
                    .then_some(TrackSource::Camera),
                (previous.publish_screen && !permissions.publish_screen)
                    .then_some(TrackSource::ScreenVideo),
                (previous.publish_screen && !permissions.publish_screen)
                    .then_some(TrackSource::ScreenAudio),
            ]
            .into_iter()
            .flatten()
            .collect();
            if !revoked_sources.is_empty() {
                assert!(entry.advance_publisher_sink_epoch(key));
            }
            if !revoked_sources.is_empty()
                && let Some(handle) = &target_quic
            {
                let barrier = handle.revoke_rtcp_egress();
                entry.record_teardown_barrier(barrier);
            }
            let revoked_ssrcs =
                entry.revoke_publisher_sources(key, session_handle, &revoked_sources);
            for ssrc in revoked_ssrcs {
                entry.tracking.keyframe_pli_last.remove(&ssrc);
                entry.forget_link_ssrc(ssrc);
            }
            let permission_graph_changed = previous.receive != permissions.receive
                || previous.publish_camera != permissions.publish_camera
                || previous.publish_screen != permissions.publish_screen;
            if permission_graph_changed {
                entry.enqueue_permission_change_maintenance(key, session_generation);
            }
            entry.refresh_broadcast_mic_reserve(key, now);
            entry.mark_video_admission_structure_changed();
            entry
                .advance_video_admission_reconciliation(now, CHANNEL_GRAPH_PERIODIC_WORK_MAX)
                .changed_publishers
        };
        Self::sort_channel_sink_session_keys(&mut layer_wants_publishers);
        layer_wants_publishers.dedup();
        for publisher in layer_wants_publishers {
            self.refresh_publisher_layer_wants(channel, &publisher);
        }
        self.schedule_publisher_sink_maintenance(channel);
        Ok(true)
    }

    pub(super) fn evict_existing_session(
        &mut self,
        channel_key: &str,
        key: &SessionKey,
        generation: u64,
    ) -> Result<Option<ProvisionedSessionPermit>, SessionError> {
        let removed = match self.channels.get_mut(channel_key) {
            Some(entry) => {
                if let Some(existing) = entry.sessions.get(key)
                    && existing.generation >= generation
                {
                    return Err(SessionError::StaleGeneration);
                }
                let removed = entry.sessions.remove(key);
                if let Some(removed) = &removed {
                    entry.sinks.connected_media.detach(removed.handle);
                    entry.forget_publisher(key, removed.handle, removed.session.generation);
                }
                removed
            }
            None => return Ok(None),
        };
        let Some(removed) = removed else {
            return Ok(None);
        };
        let RemovedSession {
            handle: _,
            session,
            capacity_permit,
        } = removed;
        let receive_barrier = session.quic.as_ref().and_then(QuicHandle::shutdown);
        if let Some(entry) = self.channels.get_mut(channel_key) {
            entry.record_teardown_barrier(receive_barrier);
        }
        self.schedule_publisher_sink_maintenance(channel_key);
        self.drop_session_routes(channel_key, &session);
        Ok(Some(capacity_permit))
    }

    pub fn remove_session(&mut self, channel: &str, key: &SessionKey) -> bool {
        self.hand_off_departing_publisher(channel, key);
        if self.rehome_shadowed_remote(channel, key) {
            return true;
        }
        let removed = {
            let Some(entry) = self.channels.get_mut(channel) else {
                return false;
            };
            entry.sessions.remove(key)
        };
        let Some(removed) = removed else {
            return false;
        };
        let session = removed.session;
        if let Some(entry) = self.channels.get_mut(channel) {
            entry.sinks.connected_media.detach(removed.handle);
            entry.forget_publisher(key, removed.handle, session.generation);
            entry.record_teardown_barrier(session.quic.as_ref().and_then(QuicHandle::shutdown));
        }
        self.drop_session_routes(channel, &session);
        self.schedule_publisher_sink_maintenance(channel);
        self.restore_shadowed_remote(channel, key);
        true
    }

    pub fn remove_session_through_generation(
        &mut self,
        channel_key: &str,
        key: &SessionKey,
        generation: u64,
    ) -> bool {
        if self
            .channels
            .get(channel_key)
            .is_some_and(|entry| entry.remote_publisher(key))
        {
            return false;
        }
        let held = self
            .channels
            .get(channel_key)
            .and_then(|entry| entry.sessions.get(key))
            .is_some_and(|session| session.generation <= generation);
        if held {
            self.hand_off_departing_publisher(channel_key, key);
        }
        if held && self.rehome_shadowed_remote(channel_key, key) {
            return true;
        }
        let removed = {
            let Some(entry) = self.channels.get_mut(channel_key) else {
                return false;
            };
            entry.sessions.remove_through_generation(key, generation)
        };
        let Some(removed) = removed else {
            return false;
        };
        let session = removed.session;
        if let Some(entry) = self.channels.get_mut(channel_key) {
            entry.sinks.connected_media.detach(removed.handle);
            entry.forget_publisher(key, removed.handle, session.generation);
            entry.record_teardown_barrier(session.quic.as_ref().and_then(QuicHandle::shutdown));
        }
        self.drop_session_routes(channel_key, &session);
        self.schedule_publisher_sink_maintenance(channel_key);
        self.restore_shadowed_remote(channel_key, key);
        true
    }

    pub(super) fn drop_session_routes(&mut self, channel: &str, session: &Session) {
        self.purge_session_connect_tokens(&session.key);

        let session_ssrcs = session.routing_ssrcs();
        for &ssrc in &session_ssrcs {
            self.unregister_ssrc(ssrc, channel);
        }

        if let Some(entry) = self.channels.get_mut(channel) {
            entry.feedback.transport_cc.remove(&session.key);
            for ssrc in session_ssrcs {
                entry.tracking.keyframe_pli_last.remove(&ssrc);
                entry.feedback.ingress_reception.remove(&ssrc);
                entry.tracking.layer_rates.remove(&ssrc);
                entry.tracking.layer_frame_boundary.remove(&ssrc);
                entry.forget_link_ssrc(ssrc);
            }
        }
    }

    pub(crate) fn hold_screen_audio_claim(&mut self, channel: &str, key: &SessionKey) {
        let session = self
            .channels
            .get_mut(channel)
            .and_then(|entry| entry.sessions.get_mut(key))
            .expect("an admitted session holds its screen audio claim");
        assert_eq!(
            session.ssrcs.screen_audio,
            crate::sfu::session::screen_audio_ssrc(session.base_ssrc)
        );
        session.screen_audio_claimed = true;
    }

    pub fn declare_ssrcs(
        &mut self,
        channel: &str,
        key: &SessionKey,
        ssrcs: DeclaredSsrcs,
    ) -> Result<(), SessionError> {
        if !self.channels.contains_key(channel) {
            return Ok(());
        }
        let ssrc_routes = Arc::clone(&self.ssrc_channel);
        let graph_owner = self.ssrc_route_graph_owner;
        let Some(entry) = self.channels.get_mut(channel) else {
            return Ok(());
        };
        let previous_routes = entry
            .sessions
            .get(key)
            .map(Session::routing_ssrcs)
            .unwrap_or_default();
        let mut routes = write_ssrc_routes(&ssrc_routes);
        if let Some(conflict) = Self::first_conflicting_ssrc(
            &routes,
            graph_owner,
            channel,
            previous_routes.iter().copied().chain(ssrcs.values()),
        ) {
            return Err(SessionError::DuplicateSsrc(conflict));
        }
        entry.sessions.declare_ssrcs(key, ssrcs)?;
        let Some(current_routes) = entry.sessions.get(key).map(Session::routing_ssrcs) else {
            return Ok(());
        };
        Self::commit_ssrc_route_replacement(
            &mut routes,
            graph_owner,
            channel,
            &previous_routes,
            &current_routes,
        );
        drop(routes);
        entry.mark_video_admission_structure_changed();
        entry.refresh_broadcast_mic_reserve(key, crate::clock::now());
        for stale in previous_routes {
            if !current_routes.contains(&stale) {
                entry.tracking.keyframe_pli_last.remove(&stale);
                entry.feedback.ingress_reception.remove(&stale);
                entry.tracking.layer_rates.remove(&stale);
                entry.tracking.layer_frame_boundary.remove(&stale);
            }
        }
        self.schedule_periodic_channel_work(channel);
        Ok(())
    }

    pub fn assign_video_layers(
        &mut self,
        request: VideoLayerAssignmentRequest<'_>,
    ) -> Result<(), SessionError> {
        let VideoLayerAssignmentRequest {
            channel,
            key,
            source,
            assignments,
            now,
        } = request;
        if !self.channels.contains_key(channel) {
            return Ok(());
        }
        let ssrc_routes = Arc::clone(&self.ssrc_channel);
        let graph_owner = self.ssrc_route_graph_owner;
        let Some(entry) = self.channels.get_mut(channel) else {
            return Ok(());
        };
        let previous_routes = entry
            .sessions
            .get(key)
            .map(Session::routing_ssrcs)
            .unwrap_or_default();
        let mut routes = write_ssrc_routes(&ssrc_routes);
        if let Some(conflict) = Self::first_conflicting_ssrc(
            &routes,
            graph_owner,
            channel,
            previous_routes.iter().copied().chain(
                assignments
                    .iter()
                    .flat_map(|assignment| [assignment.ssrc, assignment.rtx_ssrc]),
            ),
        ) {
            return Err(SessionError::DuplicateSsrc(conflict));
        }
        entry
            .sessions
            .assign_video_layers(key, source, assignments, now)?;
        let current_routes = entry
            .sessions
            .get(key)
            .expect("session must remain live after assigning video layers")
            .routing_ssrcs();
        Self::commit_ssrc_route_replacement(
            &mut routes,
            graph_owner,
            channel,
            &previous_routes,
            &current_routes,
        );
        drop(routes);
        entry.mark_video_admission_structure_changed();
        entry.feedback.bwe.remove(&PublisherMediaKey {
            publisher: key.clone(),
            source,
        });
        for stale in previous_routes {
            if !current_routes.contains(&stale) {
                entry.tracking.keyframe_pli_last.remove(&stale);
                entry.feedback.ingress_reception.remove(&stale);
                entry.tracking.layer_rates.remove(&stale);
                entry.tracking.layer_frame_boundary.remove(&stale);
            }
        }
        entry.apply_source_policing(key, source);
        self.refresh_publisher_layer_wants(channel, key);
        self.schedule_periodic_channel_work(channel);
        Ok(())
    }

    pub fn set_layers_active(&mut self, channel: &str, key: &SessionKey, active_rids: &[String]) {
        let changed = {
            let Some(entry) = self.channels.get_mut(channel) else {
                return;
            };
            let Some(session) = entry.sessions.get_mut(key) else {
                return;
            };
            let changed = session.set_layers_active(active_rids);
            if changed {
                entry.mark_video_admission_structure_changed();
            }
            changed
        };
        if changed {
            self.refresh_publisher_layer_wants(channel, key);
            self.schedule_periodic_channel_work(channel);
        }
    }

    pub(super) fn refresh_publisher_layer_wants(&mut self, channel: &str, publisher: &SessionKey) {
        for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
            self.emit_publisher_layer_wants_if_changed(channel, publisher, source);
        }
    }

    pub(super) fn emit_publisher_layer_wants_if_changed(
        &mut self,
        channel: &str,
        publisher: &SessionKey,
        source: TrackSource,
    ) {
        let events = self.events.clone();
        let Some(entry) = self.channels.get_mut(channel) else {
            return;
        };
        emit_publisher_layer_wants(PublisherLayerWantsRefresh {
            events: &events,
            channel: entry,
            channel_key: channel,
            publisher,
            source,
        });
    }

    pub fn set_speaking(&mut self, channel: &str, key: &SessionKey, active: bool, priority: bool) {
        let now = crate::clock::now();
        let Some(entry) = self.channels.get_mut(channel) else {
            return;
        };
        let Some(change) = entry.set_mic_speaking(key, active, priority, now) else {
            return;
        };
        if change.capped {
            self.metrics.record_audio_forward_capped();
        }
        let reserve_changed = entry.refresh_broadcast_mic_reserve(key, now);
        entry.update_broadcast_mic_grace(key, active, now);
        let admission_changed = change.speaking_changed || reserve_changed;
        if !admission_changed {
            return;
        }
        entry.mark_video_admission_structure_changed();
        let changed_publishers = entry
            .advance_video_admission_reconciliation(now, CHANNEL_GRAPH_PERIODIC_WORK_MAX)
            .changed_publishers;
        for publisher in changed_publishers {
            self.refresh_publisher_layer_wants(channel, &publisher);
        }
        self.flush_media_sink_states(channel);
        self.schedule_periodic_channel_work(channel);
    }

    pub fn replace_codecs(
        &mut self,
        channel: &str,
        key: &SessionKey,
        codecs: VoiceCodecMappings,
    ) -> bool {
        let Some(session) = self
            .channels
            .get_mut(channel)
            .and_then(|entry| entry.sessions.get_mut(key))
        else {
            return false;
        };
        session.replace_codec_map(codecs);
        true
    }

    pub fn apply_codec_states(
        &mut self,
        channel: &str,
        states: Vec<(SessionKey, VoiceCodecMappings, VideoCodecSelection)>,
    ) -> bool {
        let Some(entry) = self.channels.get_mut(channel) else {
            return false;
        };
        let before = entry.camera_forwarding();
        let now = crate::clock::now();
        for (key, codecs, selection) in states {
            let Some(session) = entry.sessions.get_mut(&key) else {
                return false;
            };
            let layers = layer_codecs(session);
            session.replace_codec_map(codecs.clone());
            if !session.set_video_codecs(selection) {
                return false;
            }
            let mut previous = entry.previous_codecs.remove(&key).unwrap_or_default();
            previous.record(session, &codecs, &layers, now);
            if !previous.is_empty() {
                entry.previous_codecs.insert(key, previous);
            }
        }
        let keyframes = entry.retarget_camera_forwarding(before);
        let mut publishers = BTreeSet::new();
        for (publisher, request) in keyframes {
            entry.dispatch_layer_keyframe(&publisher, request, now);
            publishers.insert(publisher);
        }
        entry.mark_video_admission_structure_changed();
        for publisher in &publishers {
            self.refresh_publisher_layer_wants(channel, publisher);
        }
        self.schedule_periodic_channel_work(channel);
        true
    }

    pub(crate) fn accepts_previous_codec(
        &self,
        channel: &str,
        key: &SessionKey,
        ssrc: u32,
        payload_type: u8,
        now: Instant,
    ) -> bool {
        let Some(entry) = self.channels.get(channel) else {
            return false;
        };
        let Some(previous) = entry.previous_codecs.get(key) else {
            return false;
        };
        entry
            .sessions
            .get(key)
            .is_some_and(|session| previous.accepts(session.generation, ssrc, payload_type, now))
    }

    pub fn reporter_owned_by(&self, channel: &str, key: &SessionKey, reporter_ssrc: u32) -> bool {
        if reporter_ssrc == 0 {
            return false;
        }
        self.channels
            .get(channel)
            .and_then(|entry| entry.sessions.get(key))
            .is_some_and(|session| {
                session.can_receive() && session.source_for_ssrc(reporter_ssrc).is_some()
            })
    }

    pub fn session_uses_sfu_ssrcs(&self, channel: &str, key: &SessionKey) -> bool {
        self.channels
            .get(channel)
            .and_then(|entry| entry.sessions.get(key))
            .is_some_and(|session| session.sfu_assigned_ssrcs)
    }
}
