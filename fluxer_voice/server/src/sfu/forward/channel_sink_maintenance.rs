// SPDX-License-Identifier: AGPL-3.0-or-later

use super::channel_sink_connection::continue_sink_edge;
use super::{
    Channel, CompletedPublisherSinkMaintenance, PermissionChangeMaintenance,
    PermissionChangeMaintenancePhase, PublisherSinkMaintenance, PublisherSinkMaintenanceOutcome,
    PublisherSinkMaintenancePhase, PublisherSinkStreamMode, SessionKey, SessionSinkCleanup,
    SessionSinkCleanupPhase, SinkWants, StagedPublisherSinkChange, TrackSource,
};
use std::ops::Bound;
use std::sync::Arc;

impl Channel {
    pub(super) fn advance_session_sink_cleanup(&mut self, limit: usize) -> usize {
        assert!(limit > 0);
        let mut examined = 0usize;
        while examined < limit {
            let Some(mut task) = self.sinks.session_cleanup.pop_front() else {
                break;
            };
            self.advance_session_cleanup_task(&mut task, &mut examined, limit);
            if task.phase != SessionSinkCleanupPhase::Complete {
                self.sinks.session_cleanup.push_back(task);
            }
        }
        examined
    }

    pub(super) fn maintenance_work_pending(&self) -> bool {
        if !self.sinks.permission_maintenance_order.is_empty() {
            return true;
        }
        if !self.sinks.publisher_maintenance.is_empty() {
            return true;
        }
        !self.sinks.session_cleanup.is_empty()
    }

    pub(super) fn advance_publisher_sink_maintenance(
        &mut self,
        limit: usize,
    ) -> PublisherSinkMaintenanceOutcome {
        assert!(limit >= 4);
        if self.maintenance_work_pending() {
            self.mark_video_admission_structure_changed();
        }
        let mut outcome = PublisherSinkMaintenanceOutcome {
            ..PublisherSinkMaintenanceOutcome::default()
        };
        let permission_limit = limit.div_ceil(2);
        self.advance_permission_change_maintenance(&mut outcome, permission_limit);
        if outcome.examined == limit {
            return outcome;
        }
        let remaining = limit - outcome.examined;
        let session_limit = if self.sinks.publisher_maintenance.is_empty() {
            remaining
        } else {
            remaining / 2
        };
        if session_limit > 0 {
            outcome.examined += self.advance_session_sink_cleanup(session_limit);
        }
        if outcome.examined == limit {
            return outcome;
        }
        let Some(mut task) = self.sinks.publisher_maintenance.pop_front() else {
            return outcome;
        };
        self.advance_publisher_maintenance_task(&mut task, &mut outcome, limit);
        if task.phase == PublisherSinkMaintenancePhase::Complete {
            self.complete_publisher_maintenance(task, &mut outcome);
        } else {
            self.sinks.publisher_maintenance.push_back(task);
        }
        outcome
    }

    pub(super) fn enqueue_permission_change_maintenance(
        &mut self,
        session: &SessionKey,
        session_generation: u64,
    ) {
        if let Some(task) = self.sinks.permission_maintenance.get_mut(session) {
            task.session_generation = session_generation;
            task.incoming_publisher_after = None;
            task.outgoing_subscriber_after = None;
            task.phase = PermissionChangeMaintenancePhase::IncomingPublishers;
            return;
        }
        assert!(
            self.sinks
                .permission_maintenance
                .insert(
                    session.clone(),
                    PermissionChangeMaintenance {
                        session: session.clone(),
                        session_generation,
                        incoming_publisher_after: None,
                        outgoing_subscriber_after: None,
                        phase: PermissionChangeMaintenancePhase::IncomingPublishers,
                    },
                )
                .is_none()
        );
        self.sinks
            .permission_maintenance_order
            .push_back(session.clone());
    }

    fn advance_permission_change_maintenance(
        &mut self,
        outcome: &mut PublisherSinkMaintenanceOutcome,
        limit: usize,
    ) {
        while outcome.examined < limit {
            let Some(session) = self.sinks.permission_maintenance_order.pop_front() else {
                break;
            };
            let Some(mut task) = self.sinks.permission_maintenance.remove(&session) else {
                unreachable!("queued permission maintenance must have owner state")
            };
            self.advance_permission_change_task(&mut task, outcome, limit);
            if task.phase != PermissionChangeMaintenancePhase::Complete {
                assert!(
                    self.sinks
                        .permission_maintenance
                        .insert(session.clone(), task)
                        .is_none()
                );
                self.sinks.permission_maintenance_order.push_back(session);
            }
        }
    }

    fn advance_permission_change_task(
        &mut self,
        task: &mut PermissionChangeMaintenance,
        outcome: &mut PublisherSinkMaintenanceOutcome,
        limit: usize,
    ) {
        if !self
            .sessions
            .get(&task.session)
            .is_some_and(|session| session.generation == task.session_generation)
        {
            task.phase = PermissionChangeMaintenancePhase::Complete;
            return;
        }
        while outcome.examined < limit {
            match task.phase {
                PermissionChangeMaintenancePhase::IncomingPublishers => {
                    self.advance_permission_incoming_edge(task, outcome)
                }
                PermissionChangeMaintenancePhase::OutgoingSubscribers => {
                    self.advance_permission_outgoing_edge(task, outcome)
                }
                PermissionChangeMaintenancePhase::RefreshPublisher => {
                    outcome.changed_publishers.push(task.session.clone());
                    outcome.examined += 1;
                    task.phase = PermissionChangeMaintenancePhase::Complete;
                }
                PermissionChangeMaintenancePhase::Complete => break,
            }
        }
    }

    fn advance_permission_incoming_edge(
        &mut self,
        task: &mut PermissionChangeMaintenance,
        outcome: &mut PublisherSinkMaintenanceOutcome,
    ) {
        let next = self.next_permission_incoming_publisher(task);
        let Some(publisher) = next else {
            task.phase = PermissionChangeMaintenancePhase::OutgoingSubscribers;
            return;
        };
        task.incoming_publisher_after = Some(publisher.clone());
        self.reconcile_permission_incoming_edge(&publisher, &task.session);
        outcome.changed_publishers.push(publisher);
        outcome.examined += 1;
    }

    fn next_permission_incoming_publisher(
        &self,
        task: &PermissionChangeMaintenance,
    ) -> Option<SessionKey> {
        let publishers = self.sinks.publishers_by_subscriber.get(&task.session)?;
        let lower = task
            .incoming_publisher_after
            .as_ref()
            .map_or(Bound::Unbounded, Bound::Excluded);
        publishers.range((lower, Bound::Unbounded)).next().cloned()
    }

    fn advance_permission_outgoing_edge(
        &mut self,
        task: &mut PermissionChangeMaintenance,
        outcome: &mut PublisherSinkMaintenanceOutcome,
    ) {
        let next = self.next_permission_outgoing_subscriber(task);
        let Some(subscriber) = next else {
            task.phase = PermissionChangeMaintenancePhase::RefreshPublisher;
            return;
        };
        task.outgoing_subscriber_after = Some(subscriber.clone());
        self.reconcile_permission_outgoing_edge(&task.session, &subscriber);
        outcome.examined += 1;
    }

    fn next_permission_outgoing_subscriber(
        &self,
        task: &PermissionChangeMaintenance,
    ) -> Option<SessionKey> {
        let subscribers = self.sinks.wants.get(&task.session)?;
        let lower = task
            .outgoing_subscriber_after
            .as_ref()
            .map_or(Bound::Unbounded, Bound::Excluded);
        subscribers
            .range((lower, Bound::Unbounded))
            .next()
            .map(|(subscriber, _)| subscriber.clone())
    }

    fn advance_session_cleanup_task(
        &mut self,
        task: &mut SessionSinkCleanup,
        examined: &mut usize,
        limit: usize,
    ) {
        while *examined < limit {
            match task.phase {
                SessionSinkCleanupPhase::OutgoingWants => {
                    let Some((subscriber, previous)) = task.outgoing_wants.next() else {
                        task.phase = SessionSinkCleanupPhase::OutgoingSelections;
                        continue;
                    };
                    self.retire_replaced_sink_wants(&task.session, &subscriber, &previous);
                    *examined += 1;
                }
                SessionSinkCleanupPhase::OutgoingSelections => {
                    if task.outgoing_selections.next().is_none() {
                        task.phase = SessionSinkCleanupPhase::IncomingPublishers;
                        continue;
                    }
                    *examined += 1;
                }
                SessionSinkCleanupPhase::IncomingPublishers => {
                    let Some(publisher) = task.incoming_publishers.next() else {
                        task.phase = SessionSinkCleanupPhase::Complete;
                        continue;
                    };
                    self.remove_incoming_session_sink(task, &publisher);
                    *examined += 1;
                }
                SessionSinkCleanupPhase::Complete => break,
            }
        }
    }

    fn remove_incoming_session_sink(&mut self, task: &SessionSinkCleanup, publisher: &SessionKey) {
        let previous = self
            .sinks
            .wants
            .get(publisher)
            .and_then(|subscribers| subscribers.get(&task.session))
            .filter(|wants| wants.subscriber_generation == task.session_generation)
            .cloned();
        let Some(previous) = previous else {
            return;
        };
        if let Some(subscribers) = self.sinks.wants.get_mut(publisher) {
            subscribers.remove(&task.session);
            if subscribers.is_empty() {
                self.sinks.wants.remove(publisher);
            }
        }
        if let Some(subscribers) = self.sinks.selections.get_mut(publisher) {
            subscribers.remove(&task.session);
            if subscribers.is_empty() {
                self.sinks.selections.remove(publisher);
            }
        }
        self.retire_replaced_sink_wants(publisher, &task.session, &previous);
    }

    fn advance_publisher_maintenance_task(
        &mut self,
        task: &mut PublisherSinkMaintenance,
        outcome: &mut PublisherSinkMaintenanceOutcome,
        limit: usize,
    ) {
        while outcome.examined < limit {
            match task.phase {
                PublisherSinkMaintenancePhase::RemoveStaged => {
                    Self::remove_staged_change(task, outcome)
                }
                PublisherSinkMaintenancePhase::ReconcileExisting => {
                    self.reconcile_existing_sink(task, outcome)
                }
                PublisherSinkMaintenancePhase::AddChanges => {
                    self.add_replacement_sink(task, outcome)
                }
                PublisherSinkMaintenancePhase::ApplyDifferential => {
                    self.apply_differential_sink(task, outcome)
                }
                PublisherSinkMaintenancePhase::ApplyCurrent => {
                    self.apply_current_sink(task, outcome)
                }
                PublisherSinkMaintenancePhase::Complete => break,
            }
        }
    }

    fn remove_staged_change(
        task: &mut PublisherSinkMaintenance,
        outcome: &mut PublisherSinkMaintenanceOutcome,
    ) {
        if task.changes.pop_first().is_none() {
            task.phase = PublisherSinkMaintenancePhase::Complete;
            return;
        }
        outcome.examined += 1;
    }

    fn reconcile_existing_sink(
        &mut self,
        task: &mut PublisherSinkMaintenance,
        outcome: &mut PublisherSinkMaintenanceOutcome,
    ) {
        if !self.publisher_sink_maintenance_is_current(task) {
            task.phase = PublisherSinkMaintenancePhase::RemoveStaged;
            return;
        }
        let Some(subscriber) = self.next_existing_subscriber(task) else {
            task.phase = PublisherSinkMaintenancePhase::AddChanges;
            return;
        };
        task.existing_subscriber_after = Some(subscriber.clone());
        if self.existing_sink_is_unchanged(task, &subscriber) {
            outcome.examined += 1;
            return;
        }
        let previous = self
            .sinks
            .wants
            .get_mut(&task.publisher)
            .and_then(|subscribers| subscribers.remove(&subscriber))
            .expect("captured publisher sink edge remains present");
        let continued = self.replace_existing_sink(task, &subscriber, &previous);
        self.retire_replaced_sink_wants(&task.publisher, &subscriber, &previous);
        if !continued {
            self.reset_sink_media_state(&task.publisher, &subscriber);
        }
        outcome.examined += 1;
    }

    fn next_existing_subscriber(&self, task: &PublisherSinkMaintenance) -> Option<SessionKey> {
        let subscribers = self.sinks.wants.get(&task.publisher)?;
        let upper_bound = task.existing_upper_bound.as_ref()?;
        let lower = task
            .existing_subscriber_after
            .as_ref()
            .map_or(Bound::Unbounded, Bound::Excluded);
        subscribers
            .range((lower, Bound::Included(upper_bound)))
            .next()
            .map(|(subscriber, _)| subscriber.clone())
    }

    fn existing_sink_is_unchanged(
        &self,
        task: &PublisherSinkMaintenance,
        subscriber: &SessionKey,
    ) -> bool {
        self.sinks
            .wants
            .get(&task.publisher)
            .and_then(|subscribers| subscribers.get(subscriber))
            .is_some_and(|wants| wants.staged_stream_generation == task.stream_generation)
    }

    fn replace_existing_sink(
        &mut self,
        task: &mut PublisherSinkMaintenance,
        subscriber: &SessionKey,
        previous: &SinkWants,
    ) -> bool {
        let Some(change) = task.changes.remove(subscriber) else {
            self.remove_sink_selection(&task.publisher, subscriber);
            return false;
        };
        let StagedPublisherSinkChange::Replace(staged) = change else {
            unreachable!("replacement sink stream cannot remove an edge")
        };
        let Some(mut active) =
            self.activate_staged_sink_connection(&task.publisher, subscriber, staged)
        else {
            self.remove_sink_selection(&task.publisher, subscriber);
            return false;
        };
        let continued = continue_sink_edge(&mut active.wants, previous);
        self.sinks
            .wants
            .entry(task.publisher.clone())
            .or_default()
            .insert(subscriber.clone(), active.wants);
        self.sinks
            .selections
            .entry(task.publisher.clone())
            .or_default()
            .insert(subscriber.clone(), active.selections);
        continued
    }

    fn remove_sink_selection(&mut self, publisher: &SessionKey, subscriber: &SessionKey) {
        if let Some(selections) = self.sinks.selections.get_mut(publisher) {
            selections.remove(subscriber);
            if selections.is_empty() {
                self.sinks.selections.remove(publisher);
            }
        }
    }

    fn add_replacement_sink(
        &mut self,
        task: &mut PublisherSinkMaintenance,
        outcome: &mut PublisherSinkMaintenanceOutcome,
    ) {
        if !self.publisher_sink_maintenance_is_current(task) {
            task.phase = PublisherSinkMaintenancePhase::RemoveStaged;
            return;
        }
        let Some((subscriber, change)) = task.changes.pop_first() else {
            task.phase = PublisherSinkMaintenancePhase::ApplyCurrent;
            return;
        };
        let StagedPublisherSinkChange::Replace(staged) = change else {
            unreachable!("replacement sink stream cannot remove an edge")
        };
        let Some(active) =
            self.activate_staged_sink_connection(&task.publisher, &subscriber, staged)
        else {
            outcome.examined += 1;
            return;
        };
        assert!(
            self.sinks
                .wants
                .entry(task.publisher.clone())
                .or_default()
                .insert(subscriber.clone(), active.wants)
                .is_none()
        );
        assert!(
            self.sinks
                .selections
                .entry(task.publisher.clone())
                .or_default()
                .insert(subscriber.clone(), active.selections)
                .is_none()
        );
        self.reset_sink_media_state(&task.publisher, &subscriber);
        outcome.examined += 1;
    }

    fn apply_differential_sink(
        &mut self,
        task: &mut PublisherSinkMaintenance,
        outcome: &mut PublisherSinkMaintenanceOutcome,
    ) {
        if !self.publisher_sink_maintenance_is_current(task) {
            task.phase = PublisherSinkMaintenancePhase::RemoveStaged;
            return;
        }
        let Some((subscriber, change)) = task.changes.pop_first() else {
            task.phase = PublisherSinkMaintenancePhase::Complete;
            return;
        };
        outcome
            .keyframes
            .extend(self.apply_differential_sink_change(&task.publisher, &subscriber, change));
        outcome.examined += 1;
    }

    fn apply_current_sink(
        &mut self,
        task: &mut PublisherSinkMaintenance,
        outcome: &mut PublisherSinkMaintenanceOutcome,
    ) {
        if !self.publisher_sink_maintenance_is_current(task) {
            task.phase = PublisherSinkMaintenancePhase::Complete;
            return;
        }
        let Some((subscriber, wants)) = self.next_current_sink(task) else {
            task.phase = PublisherSinkMaintenancePhase::Complete;
            return;
        };
        task.new_subscriber_after = Some(subscriber.clone());
        if !self.current_sink_handles_match(&task.publisher, &subscriber, &wants) {
            self.remove_stale_current_sink(&task.publisher, &subscriber);
            outcome.examined += 1;
            return;
        }
        self.apply_live_current_sink(task, &subscriber, &wants, outcome);
        outcome.examined += 1;
    }

    fn next_current_sink(
        &self,
        task: &PublisherSinkMaintenance,
    ) -> Option<(SessionKey, SinkWants)> {
        let subscribers = self.sinks.wants.get(&task.publisher)?;
        let next = if let Some(after) = &task.new_subscriber_after {
            subscribers
                .range((Bound::Excluded(after), Bound::Unbounded))
                .next()
        } else {
            subscribers.first_key_value()
        };
        next.map(|(subscriber, wants)| (subscriber.clone(), wants.clone()))
    }

    fn current_sink_handles_match(
        &self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        wants: &SinkWants,
    ) -> bool {
        self.current_sink_wants(publisher, subscriber)
            .is_some_and(|current| {
                current.handles_match(wants.publisher_handle, wants.subscriber_handle)
            })
    }

    fn remove_stale_current_sink(&mut self, publisher: &SessionKey, subscriber: &SessionKey) {
        let previous = self.remove_active_sink_connection(publisher, subscriber);
        if let Some(previous) = previous {
            self.retire_replaced_sink_wants(publisher, subscriber, &previous);
        }
    }

    fn apply_live_current_sink(
        &mut self,
        task: &mut PublisherSinkMaintenance,
        subscriber: &SessionKey,
        wants: &SinkWants,
        outcome: &mut PublisherSinkMaintenanceOutcome,
    ) {
        self.sinks
            .publishers_by_subscriber
            .entry(subscriber.clone())
            .or_default()
            .insert(task.publisher.clone());
        let selections = self
            .sinks
            .selections
            .get(&task.publisher)
            .and_then(|subscribers| subscribers.get(subscriber))
            .cloned();
        outcome
            .keyframes
            .extend(self.apply_streamed_layer_selections(
                &task.publisher,
                subscriber,
                selections.as_deref().unwrap_or(&[]),
            ));
        self.record_streamed_active_rids(task, subscriber, wants);
    }

    fn complete_publisher_maintenance(
        &mut self,
        mut task: PublisherSinkMaintenance,
        outcome: &mut PublisherSinkMaintenanceOutcome,
    ) {
        self.sinks.maintenance_pending.remove(&task.publisher);
        if !task.fence_layers {
            self.admit_deferred_publisher_sink_cleanup();
            return;
        }
        self.sinks.layers_pending.remove(&task.publisher);
        if !self.publisher_sink_maintenance_is_current(&task) {
            self.admit_deferred_publisher_sink_cleanup();
            return;
        }
        let (active_camera_rids, active_screen_rids) = self.complete_active_rids(&mut task);
        outcome.completed.push(CompletedPublisherSinkMaintenance {
            publisher: task.publisher,
            publisher_generation: task.publisher_generation,
            publisher_plan_generation: task.publisher_plan_generation,
            active_camera_rids,
            active_screen_rids,
        });
        self.admit_deferred_publisher_sink_cleanup();
    }

    fn complete_active_rids(
        &mut self,
        task: &mut PublisherSinkMaintenance,
    ) -> (Vec<Arc<str>>, Vec<Arc<str>>) {
        if task.mode == PublisherSinkStreamMode::Replacement {
            self.tracking.active_rids.replace_publisher(
                &task.publisher,
                std::mem::take(&mut task.active_camera_edges),
                std::mem::take(&mut task.active_screen_edges),
            );
        }
        let camera = self.publisher_active_rids(&task.publisher, TrackSource::Camera);
        let screen = self.publisher_active_rids(&task.publisher, TrackSource::ScreenVideo);
        (camera, screen)
    }
}
