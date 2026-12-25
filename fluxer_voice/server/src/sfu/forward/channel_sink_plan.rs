// SPDX-License-Identifier: AGPL-3.0-or-later

use super::{
    Channel, PUBLISHER_SINK_MAINTENANCE_QUEUE_MAX, PublisherSinkEpoch, PublisherSinkEpochSource,
    PublisherSinkMaintenance, PublisherSinkMaintenancePhase, SessionKey, StagedPublisherSinkStream,
    TrackSource,
};
use crate::sfu::media_write_epoch::MediaWriteBarrier;
use std::collections::BTreeMap;
use std::time::Instant;

impl Channel {
    pub(super) fn register_publisher_sink_epoch(&mut self, publisher: &SessionKey) {
        let previous = self
            .sinks
            .publisher_epochs
            .insert(publisher.clone(), PublisherSinkEpochSource::new());
        assert!(previous.is_none());
        assert!(
            self.sinks
                .plan_generations
                .insert(publisher.clone(), 1)
                .is_none()
        );
    }

    pub(in crate::sfu) fn publisher_sink_epoch(
        &self,
        publisher: &SessionKey,
    ) -> Option<PublisherSinkEpoch> {
        self.sinks
            .publisher_epochs
            .get(publisher)
            .map(PublisherSinkEpochSource::snapshot)
    }

    pub(super) fn record_teardown_barrier(&mut self, barrier: Option<MediaWriteBarrier>) {
        if let Some(barrier) = barrier {
            self.sinks.teardown_barriers.push(barrier);
        }
    }

    pub(super) fn take_teardown_barriers(&mut self) -> Vec<MediaWriteBarrier> {
        std::mem::take(&mut self.sinks.teardown_barriers)
    }

    pub(super) fn advance_publisher_sink_epoch(&mut self, publisher: &SessionKey) -> bool {
        if !self.sinks.publisher_epochs.contains_key(publisher) {
            return false;
        }
        self.release_publisher_sink_writes(publisher);
        let epoch = self
            .sinks
            .publisher_epochs
            .get(publisher)
            .expect("checked publisher sink epoch remains present");
        let barrier = epoch.advance();
        self.record_teardown_barrier(barrier);
        true
    }

    pub(super) fn retire_publisher_sink_epoch(&mut self, publisher: &SessionKey) {
        if !self.sinks.publisher_epochs.contains_key(publisher) {
            return;
        }
        self.release_publisher_sink_writes(publisher);
        let epoch = self
            .sinks
            .publisher_epochs
            .remove(publisher)
            .expect("checked publisher sink epoch remains present");
        let barrier = epoch.advance();
        self.record_teardown_barrier(barrier);
        assert!(self.sinks.plan_generations.remove(publisher).is_some());
    }

    fn release_publisher_sink_writes(&self, publisher: &SessionKey) {
        let Some(subscribers) = self.sinks.wants.get(publisher) else {
            return;
        };
        for subscriber in subscribers.keys() {
            let Some(session) = self.sessions.get(subscriber) else {
                continue;
            };
            let Some(handle) = &session.quic else {
                continue;
            };
            handle.release_sink(publisher.clone(), TrackSource::Camera);
            handle.release_sink(publisher.clone(), TrackSource::ScreenVideo);
        }
    }

    pub(super) fn publisher_sink_plan_generation(&self, publisher: &SessionKey) -> Option<u64> {
        self.sinks.plan_generations.get(publisher).copied()
    }

    pub(super) fn advance_publisher_sink_plan_generation(
        &mut self,
        publisher: &SessionKey,
    ) -> Option<u64> {
        let generation = self.sinks.plan_generations.get_mut(publisher)?;
        *generation = generation
            .checked_add(1)
            .expect("publisher sink plan generation exhausted");
        Some(*generation)
    }

    pub(super) fn expire_publisher_sink_stream(&mut self, now: Instant) {
        let expired = self
            .sinks
            .stream
            .as_ref()
            .is_some_and(|stream| now >= stream.expires_at);
        if expired {
            self.sinks
                .stream
                .as_mut()
                .expect("expired publisher sink stream must remain present")
                .invalidated = true;
        }
        self.retire_invalidated_publisher_sink_stream();
    }

    pub(super) fn invalidate_publisher_sink_stream_for_session(&mut self, key: &SessionKey) {
        let references_session = self
            .sinks
            .stream
            .as_ref()
            .is_some_and(|stream| self.publisher_sink_stream_references_session(stream, key));
        if !references_session {
            return;
        }
        if let Some(stream) = self.sinks.stream.as_mut() {
            stream.invalidated = true;
        }
        self.retire_invalidated_publisher_sink_stream();
    }

    pub(super) fn retire_invalidated_publisher_sink_stream(&mut self) {
        let Some(stream) = self.sinks.stream.as_ref() else {
            return;
        };
        if !stream.invalidated {
            return;
        }
        if stream.changes.is_empty() {
            self.sinks.stream = None;
            return;
        }
        let stream = self
            .sinks
            .stream
            .take()
            .expect("checked invalidated publisher sink stream must be present");
        if self.publisher_maintenance_is_blocked(&stream.publisher.key) {
            assert!(self.sinks.deferred_cleanup.is_none());
            self.sinks.deferred_cleanup = Some(stream);
        } else {
            self.enqueue_staged_publisher_sink_cleanup(stream);
        }
    }

    pub(super) fn admit_deferred_publisher_sink_cleanup(&mut self) {
        let Some(stream) = self.sinks.deferred_cleanup.as_ref() else {
            return;
        };
        if self.publisher_maintenance_is_blocked(&stream.publisher.key) {
            return;
        }
        let stream = self
            .sinks
            .deferred_cleanup
            .take()
            .expect("checked deferred publisher sink cleanup must be present");
        self.enqueue_staged_publisher_sink_cleanup(stream);
    }

    pub(super) fn enqueue_staged_publisher_sink_cleanup(
        &mut self,
        stream: StagedPublisherSinkStream,
    ) {
        if stream.changes.is_empty() {
            return;
        }
        let publisher = stream.publisher.key.clone();
        let publisher_generation = stream.publisher.generation;
        if !self.sinks.maintenance_pending.insert(publisher.clone()) {
            self.sinks.stream = Some(stream);
            return;
        }
        self.sinks
            .publisher_maintenance
            .push_back(PublisherSinkMaintenance {
                publisher,
                publisher_generation,
                publisher_plan_generation: stream.publisher_plan_generation,
                mode: stream.mode,
                stream_generation: stream.stream_generation,
                changes: stream.changes,
                existing_upper_bound: None,
                existing_subscriber_after: None,
                new_subscriber_after: None,
                phase: PublisherSinkMaintenancePhase::RemoveStaged,
                fence_layers: false,
                active_camera_edges: BTreeMap::new(),
                active_screen_edges: BTreeMap::new(),
            });
    }

    fn publisher_maintenance_is_blocked(&self, publisher: &SessionKey) -> bool {
        if self.sinks.publisher_maintenance.len() >= PUBLISHER_SINK_MAINTENANCE_QUEUE_MAX {
            return true;
        }
        self.sinks.maintenance_pending.contains(publisher)
    }

    fn publisher_sink_stream_references_session(
        &self,
        stream: &StagedPublisherSinkStream,
        key: &SessionKey,
    ) -> bool {
        if stream.publisher.key == *key {
            return true;
        }
        if stream.changes.contains_key(key) {
            return true;
        }
        self.sinks
            .wants
            .get(&stream.publisher.key)
            .and_then(|subscribers| subscribers.get(key))
            .is_some_and(|wants| wants.staged_stream_generation == stream.stream_generation)
    }
}
