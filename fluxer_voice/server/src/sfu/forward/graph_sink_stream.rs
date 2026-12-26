// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

const CHANNEL_SINK_TRANSACTION_IDLE_TTL: Duration = Duration::from_secs(60);
const PUBLISHER_SINK_MAINTENANCE_BATCH_MAX: usize = 256;

impl ChannelGraph {
    pub(super) fn schedule_publisher_sink_maintenance(&mut self, channel: &str) {
        let now = crate::clock::now();
        let Some((channel_key, entry)) = self.channels.get_key_value(channel) else {
            return;
        };
        let periodic_work_pending = entry.periodic_maintenance_work_pending(now);
        let publisher_sink_work_pending = entry.maintenance_work_pending();
        let channel_key = Arc::clone(channel_key);
        if periodic_work_pending {
            self.periodic_maintenance.make_channel_ready(&channel_key);
        }
        if !publisher_sink_work_pending
            || self
                .publisher_sink_maintenance_channels_pending
                .contains(&channel_key)
        {
            return;
        }
        assert!(
            self.publisher_sink_maintenance_channels_pending
                .insert(Arc::clone(&channel_key))
        );
        self.publisher_sink_maintenance_channels
            .push_back(channel_key);
    }

    pub(super) fn advance_publisher_sink_maintenance(&mut self) -> usize {
        let Some(channel_key) = self.publisher_sink_maintenance_channels.pop_front() else {
            return 0;
        };
        assert!(
            self.publisher_sink_maintenance_channels_pending
                .remove(&channel_key)
        );
        let outcome = self
            .channels
            .get_mut(&channel_key)
            .map(|channel| {
                channel.advance_publisher_sink_maintenance(PUBLISHER_SINK_MAINTENANCE_BATCH_MAX)
            })
            .unwrap_or_default();
        self.schedule_publisher_sink_maintenance(&channel_key);
        let mut changed_publishers = outcome.changed_publishers;
        Self::sort_channel_sink_session_keys(&mut changed_publishers);
        changed_publishers.dedup();
        for publisher in changed_publishers {
            self.refresh_publisher_layer_wants(&channel_key, &publisher);
        }
        let events = self.events.clone();
        for completed in outcome.completed {
            let Some(channel) = self.channels.get_mut(&channel_key) else {
                continue;
            };
            if channel.publisher_sink_plan_generation(&completed.publisher)
                != Some(completed.publisher_plan_generation)
            {
                continue;
            }
            if !channel
                .sessions
                .get(&completed.publisher)
                .is_some_and(|session| session.generation == completed.publisher_generation)
            {
                continue;
            }
            emit_known_publisher_layer_wants(KnownPublisherLayerWants {
                events: &events,
                channel,
                channel_key: &channel_key,
                publisher: &completed.publisher,
                source: TrackSource::Camera,
                active: completed.active_camera_rids,
            });
            emit_known_publisher_layer_wants(KnownPublisherLayerWants {
                events: &events,
                channel,
                channel_key: &channel_key,
                publisher: &completed.publisher,
                source: TrackSource::ScreenVideo,
                active: completed.active_screen_rids,
            });
        }
        let now = crate::clock::now();
        for target in outcome.keyframes {
            let Some(channel) = self.channels.get_mut(&channel_key) else {
                continue;
            };
            if !channel
                .tracking
                .keyframe_pli_last
                .should_relay(target.media_ssrc, now)
            {
                continue;
            }
            channel
                .tracking
                .keyframe_pli_last
                .record_relay(target.media_ssrc, now);
            target.rtcp.deliver();
        }
        outcome.examined
    }

    pub(super) fn begin_publisher_sink_maintenance_pump(&mut self) -> bool {
        if self.publisher_sink_maintenance_channels.is_empty()
            || self.publisher_sink_maintenance_pump_running
        {
            return false;
        }
        self.publisher_sink_maintenance_pump_running = true;
        true
    }

    pub(super) fn reject_publisher_sink_maintenance_pump_start(&mut self) {
        assert!(self.publisher_sink_maintenance_pump_running);
        self.publisher_sink_maintenance_pump_running = false;
    }

    pub(super) fn pump_publisher_sink_maintenance(&mut self) -> bool {
        assert!(self.publisher_sink_maintenance_pump_running);
        self.advance_publisher_sink_maintenance();
        let pending = !self.publisher_sink_maintenance_channels.is_empty();
        if !pending {
            self.publisher_sink_maintenance_pump_running = false;
        }
        pending
    }

    pub fn start_publisher_sink_stream(
        &mut self,
        start: PublisherSinkStreamStart<'_>,
    ) -> ChannelSinkApplyResult {
        let PublisherSinkStreamStart {
            channel,
            incarnation,
            revision,
            publisher,
            mode,
        } = start;
        self.advance_publisher_sink_maintenance();
        if !self.session_generation_matches(channel, &publisher.key, publisher.generation) {
            return ChannelSinkApplyResult::StaleSession;
        }
        let Some(entry) = self.channels.get_mut(channel) else {
            return ChannelSinkApplyResult::MissingChannel;
        };
        entry.expire_publisher_sink_stream(crate::clock::now());
        let supersedes_staged = mode == PublisherSinkStreamMode::Replacement
            && revision == 1
            && !entry.sinks.maintenance_pending.contains(&publisher.key)
            && channel_sink_predecessor_is_current(
                entry.sinks.revision,
                incarnation,
                revision,
                mode,
            )
            && entry
                .sinks
                .stream
                .as_ref()
                .is_some_and(|stream| !stream.invalidated && stream.incarnation != incarnation);
        if supersedes_staged {
            entry
                .sinks
                .stream
                .as_mut()
                .expect("superseded publisher sink stream must remain present")
                .invalidated = true;
            entry.retire_invalidated_publisher_sink_stream();
            self.schedule_publisher_sink_maintenance(channel);
        }
        let entry = self
            .channels
            .get_mut(channel)
            .expect("channel present while starting a publisher sink stream");
        if let Some(stream) = entry.sinks.stream.as_mut() {
            if stream.invalidated {
                return ChannelSinkApplyResult::Backpressure;
            }
            if stream.incarnation == incarnation
                && stream.revision == revision
                && stream.publisher == publisher
                && stream.mode == mode
            {
                stream.expires_at = crate::clock::now() + CHANNEL_SINK_TRANSACTION_IDLE_TTL;
                return ChannelSinkApplyResult::Idempotent;
            }
            return ChannelSinkApplyResult::RevisionConflict;
        }
        if entry.sinks.maintenance_pending.contains(&publisher.key)
            || entry.sinks.publisher_maintenance.len() >= PUBLISHER_SINK_MAINTENANCE_QUEUE_MAX
            || entry.sinks.deferred_cleanup.is_some()
        {
            return ChannelSinkApplyResult::Backpressure;
        }
        if !channel_sink_predecessor_is_current(entry.sinks.revision, incarnation, revision, mode) {
            return ChannelSinkApplyResult::RevisionGap;
        }
        let Some(publisher_plan_generation) = entry.publisher_sink_plan_generation(&publisher.key)
        else {
            return ChannelSinkApplyResult::StaleSession;
        };
        entry.sinks.next_stream_generation = entry
            .sinks
            .next_stream_generation
            .checked_add(1)
            .expect("publisher sink stream generation exhausted");
        let stream_generation = entry.sinks.next_stream_generation;
        entry.sinks.stream = Some(StagedPublisherSinkStream {
            incarnation,
            revision,
            publisher,
            publisher_plan_generation,
            mode,
            stream_generation,
            next_sequence: 0,
            last_sequence: None,
            connection_count: 0,
            payload_hash: [0; 32],
            changes: BTreeMap::new(),
            expires_at: crate::clock::now() + CHANNEL_SINK_TRANSACTION_IDLE_TTL,
            invalidated: false,
        });
        ChannelSinkApplyResult::Staged
    }

    pub fn append_publisher_sink_stream(
        &mut self,
        command: PublisherSinkStreamAppend<'_>,
    ) -> ChannelSinkApplyResult {
        let PublisherSinkStreamAppend {
            channel,
            incarnation,
            revision,
            publisher,
            mode,
            sequence,
            connection_count,
            payload_hash,
            payload,
            changes,
        } = command;
        self.advance_publisher_sink_maintenance();
        let mut absent_subscribers = BTreeSet::new();
        for change in &changes {
            let subscriber = change.subscriber();
            let session = self
                .channels
                .get(channel)
                .and_then(|entry| entry.sessions.get(&subscriber.key));
            let stale = match change {
                StreamPublisherSinkChange::Replace(_) if session.is_none() => {
                    absent_subscribers.insert(subscriber.key.clone());
                    false
                }
                StreamPublisherSinkChange::Replace(_)
                | StreamPublisherSinkChange::Add(_)
                | StreamPublisherSinkChange::Update(_) => {
                    !session.is_some_and(|session| session.generation == subscriber.generation)
                }
                StreamPublisherSinkChange::Remove(_) => {
                    session.is_some_and(|session| session.generation != subscriber.generation)
                }
            };
            if stale {
                return ChannelSinkApplyResult::StaleSession;
            }
        }
        let Some(entry) = self.channels.get_mut(channel) else {
            return ChannelSinkApplyResult::MissingChannel;
        };
        entry.expire_publisher_sink_stream(crate::clock::now());
        let current_plan_generation = entry.publisher_sink_plan_generation(&publisher.key);
        let ChannelSinkRouting {
            stream: publisher_sink_stream,
            wants,
            selections: sink_selections,
            ..
        } = &mut entry.sinks;
        let Some(stream) = publisher_sink_stream.as_mut() else {
            return ChannelSinkApplyResult::InvalidSnapshot;
        };
        if stream.invalidated {
            return ChannelSinkApplyResult::StaleSession;
        }
        if current_plan_generation != Some(stream.publisher_plan_generation) {
            return ChannelSinkApplyResult::RevisionConflict;
        }
        if stream.incarnation != incarnation
            || stream.revision != revision
            || stream.publisher != *publisher
            || stream.mode != mode
        {
            return ChannelSinkApplyResult::RevisionConflict;
        }
        if stream.last_sequence == Some(sequence) {
            if stream.connection_count == connection_count && stream.payload_hash == payload_hash {
                stream.expires_at = crate::clock::now() + CHANNEL_SINK_TRANSACTION_IDLE_TTL;
                return ChannelSinkApplyResult::Idempotent;
            }
            return ChannelSinkApplyResult::RevisionConflict;
        }
        if stream.next_sequence != sequence {
            return ChannelSinkApplyResult::RevisionConflict;
        }
        let Some(next_sequence) = stream.next_sequence.checked_add(1) else {
            return ChannelSinkApplyResult::TransactionTooLarge;
        };
        let Ok(new_connection_count) = u64::try_from(changes.len()) else {
            return ChannelSinkApplyResult::TransactionTooLarge;
        };
        let Some(expected_connection_count) =
            stream.connection_count.checked_add(new_connection_count)
        else {
            return ChannelSinkApplyResult::TransactionTooLarge;
        };
        if connection_count != expected_connection_count {
            return ChannelSinkApplyResult::TransactionTooLarge;
        }
        let mut hasher = Sha256::new();
        hasher.update(stream.payload_hash);
        hasher.update(sequence.to_be_bytes());
        hasher.update(payload);
        if hasher.finalize()[..] != payload_hash {
            return ChannelSinkApplyResult::InvalidPayloadHash;
        }
        let mut fragment_subscribers = BTreeSet::new();
        for change in &changes {
            let subscriber = change.subscriber();
            let current = wants
                .get(&stream.publisher.key)
                .and_then(|subscribers| subscribers.get(&subscriber.key));
            let repeated_replacement_edge = stream.mode == PublisherSinkStreamMode::Replacement
                && current.is_some_and(|current| {
                    current.staged_stream_generation == stream.stream_generation
                });
            let mode_valid = matches!(
                (stream.mode, change),
                (
                    PublisherSinkStreamMode::Replacement,
                    StreamPublisherSinkChange::Replace(_)
                ) | (
                    PublisherSinkStreamMode::Differential,
                    StreamPublisherSinkChange::Add(_)
                        | StreamPublisherSinkChange::Update(_)
                        | StreamPublisherSinkChange::Remove(_),
                )
            );
            let existence_valid = match change {
                StreamPublisherSinkChange::Replace(_) => true,
                StreamPublisherSinkChange::Add(_) => current.is_none(),
                StreamPublisherSinkChange::Update(_) | StreamPublisherSinkChange::Remove(_) => {
                    current.is_some()
                }
            };
            let stale_generation = matches!(
                change,
                StreamPublisherSinkChange::Update(_) | StreamPublisherSinkChange::Remove(_)
            ) && current
                .is_some_and(|current| current.subscriber_generation != subscriber.generation);
            if subscriber.key == stream.publisher.key
                || !mode_valid
                || !existence_valid
                || stream.changes.contains_key(&subscriber.key)
                || repeated_replacement_edge
                || !fragment_subscribers.insert(subscriber.key.clone())
            {
                return ChannelSinkApplyResult::InvalidSnapshot;
            }
            if stale_generation {
                return ChannelSinkApplyResult::StaleSession;
            }
        }
        for change in changes {
            match change {
                StreamPublisherSinkChange::Replace(connection) => {
                    let subscriber = connection.subscriber.key.clone();
                    if absent_subscribers.contains(&subscriber) {
                        continue;
                    }
                    let unchanged = wants
                        .get(&stream.publisher.key)
                        .and_then(|subscribers| subscribers.get(&subscriber))
                        .is_some_and(|current| {
                            current.matches_stream_snapshot(
                                connection.sources.as_ref(),
                                stream.publisher.generation,
                                connection.subscriber.generation,
                            )
                        })
                        && sink_selections
                            .get(&stream.publisher.key)
                            .and_then(|subscribers| subscribers.get(&subscriber))
                            .is_some_and(|current| current == &connection.selections);
                    if unchanged {
                        wants
                            .get_mut(&stream.publisher.key)
                            .and_then(|subscribers| subscribers.get_mut(&subscriber))
                            .expect("unchanged publisher sink edge remains present")
                            .staged_stream_generation = stream.stream_generation;
                    } else {
                        assert!(
                            stream
                                .changes
                                .insert(
                                    subscriber,
                                    StagedPublisherSinkChange::Replace(
                                        stage_publisher_sink_connection(
                                            connection,
                                            stream.publisher.generation,
                                        ),
                                    ),
                                )
                                .is_none()
                        );
                    }
                }
                StreamPublisherSinkChange::Add(connection) => {
                    let subscriber = connection.subscriber.key.clone();
                    assert!(
                        stream
                            .changes
                            .insert(
                                subscriber,
                                StagedPublisherSinkChange::Add(stage_publisher_sink_connection(
                                    connection,
                                    stream.publisher.generation,
                                ),),
                            )
                            .is_none()
                    );
                }
                StreamPublisherSinkChange::Update(connection) => {
                    let subscriber = connection.subscriber.key.clone();
                    assert!(
                        stream
                            .changes
                            .insert(
                                subscriber,
                                StagedPublisherSinkChange::Update(stage_publisher_sink_connection(
                                    connection,
                                    stream.publisher.generation,
                                ),),
                            )
                            .is_none()
                    );
                }
                StreamPublisherSinkChange::Remove(subscriber) => {
                    assert!(
                        stream
                            .changes
                            .insert(
                                subscriber.key,
                                StagedPublisherSinkChange::Remove {
                                    subscriber_generation: subscriber.generation,
                                },
                            )
                            .is_none()
                    );
                }
            }
        }
        stream.last_sequence = Some(sequence);
        stream.next_sequence = next_sequence;
        stream.connection_count = connection_count;
        stream.payload_hash = payload_hash;
        stream.expires_at = crate::clock::now() + CHANNEL_SINK_TRANSACTION_IDLE_TTL;
        ChannelSinkApplyResult::Staged
    }

    pub fn commit_publisher_sink_stream(
        &mut self,
        command: PublisherSinkStreamCommit<'_>,
    ) -> ChannelSinkApplyResult {
        let PublisherSinkStreamCommit {
            channel,
            incarnation,
            revision,
            publisher,
            mode,
            sequence,
            connection_count,
            payload_hash,
        } = command;
        self.advance_publisher_sink_maintenance();
        let Some(entry) = self.channels.get_mut(channel) else {
            return ChannelSinkApplyResult::MissingChannel;
        };
        entry.expire_publisher_sink_stream(crate::clock::now());
        let Some(stream) = entry.sinks.stream.as_ref() else {
            if entry
                .sinks
                .last_completion
                .as_ref()
                .is_some_and(|completion| {
                    completion.incarnation == incarnation
                        && completion.revision == revision
                        && completion.publisher == *publisher
                        && completion.mode == mode
                        && completion.sequence == sequence
                        && completion.connection_count == connection_count
                        && completion.payload_hash == payload_hash
                })
            {
                return ChannelSinkApplyResult::Idempotent;
            }
            return ChannelSinkApplyResult::InvalidSnapshot;
        };
        if stream.invalidated {
            return ChannelSinkApplyResult::StaleSession;
        }
        if entry.publisher_sink_plan_generation(&publisher.key)
            != Some(stream.publisher_plan_generation)
        {
            return ChannelSinkApplyResult::RevisionConflict;
        }
        if stream.incarnation != incarnation
            || stream.revision != revision
            || stream.publisher != *publisher
            || stream.mode != mode
            || stream.next_sequence != sequence
            || stream.connection_count != connection_count
            || stream.payload_hash != payload_hash
        {
            return ChannelSinkApplyResult::RevisionConflict;
        }
        let predecessor_is_current =
            channel_sink_predecessor_is_current(entry.sinks.revision, incarnation, revision, mode);
        if !predecessor_is_current {
            return ChannelSinkApplyResult::RevisionConflict;
        }
        if !entry
            .sessions
            .get(&publisher.key)
            .is_some_and(|session| session.generation == publisher.generation)
        {
            return ChannelSinkApplyResult::StaleSession;
        }
        if entry.sinks.maintenance_pending.contains(&publisher.key)
            || entry.sinks.publisher_maintenance.len() >= PUBLISHER_SINK_MAINTENANCE_QUEUE_MAX
        {
            if let Some(stream) = entry.sinks.stream.as_mut() {
                stream.expires_at = crate::clock::now() + CHANNEL_SINK_TRANSACTION_IDLE_TTL;
            }
            return ChannelSinkApplyResult::Backpressure;
        }
        if entry.sinks.publisher_maintenance.try_reserve(1).is_err()
            || entry.sinks.maintenance_pending.try_reserve(1).is_err()
            || entry.sinks.layers_pending.try_reserve(1).is_err()
        {
            return ChannelSinkApplyResult::Backpressure;
        }

        let transaction = entry
            .sinks
            .stream
            .take()
            .expect("validated publisher sink stream must be present");
        let StagedPublisherSinkStream {
            publisher: applied_publisher,
            stream_generation,
            mode: applied_mode,
            changes,
            ..
        } = transaction;
        let publisher_key = applied_publisher.key.clone();
        let existing_upper_bound = (applied_mode == PublisherSinkStreamMode::Replacement)
            .then(|| {
                entry
                    .sinks
                    .wants
                    .get(&publisher_key)
                    .and_then(|subscribers| subscribers.last_key_value())
                    .map(|(subscriber, _)| subscriber.clone())
            })
            .flatten();
        let has_existing = existing_upper_bound.is_some();
        let has_changes = !changes.is_empty();
        assert!(entry.publisher_sink_epoch(&publisher_key).is_some());
        let committed_plan_generation = entry
            .advance_publisher_sink_plan_generation(&publisher_key)
            .expect("committed publisher has a sink plan generation");
        if has_existing || has_changes || connection_count > 0 {
            entry
                .sinks
                .maintenance_pending
                .insert(publisher_key.clone());
            entry.sinks.layers_pending.insert(publisher_key.clone());
            entry
                .sinks
                .publisher_maintenance
                .push_back(PublisherSinkMaintenance {
                    publisher: publisher_key,
                    publisher_generation: applied_publisher.generation,
                    publisher_plan_generation: committed_plan_generation,
                    mode: applied_mode,
                    stream_generation,
                    changes,
                    existing_upper_bound,
                    existing_subscriber_after: None,
                    new_subscriber_after: None,
                    phase: match (applied_mode, has_existing) {
                        (PublisherSinkStreamMode::Replacement, true) => {
                            PublisherSinkMaintenancePhase::ReconcileExisting
                        }
                        (PublisherSinkStreamMode::Replacement, false) => {
                            PublisherSinkMaintenancePhase::AddChanges
                        }
                        (PublisherSinkStreamMode::Differential, _) => {
                            PublisherSinkMaintenancePhase::ApplyDifferential
                        }
                    },
                    fence_layers: true,
                    active_camera_edges: BTreeMap::new(),
                    active_screen_edges: BTreeMap::new(),
                });
        }
        entry.sinks.revision = Some(AppliedChannelSinkRevision {
            incarnation,
            revision,
        });
        entry.sinks.last_completion = Some(AppliedPublisherSinkCompletion {
            incarnation,
            revision,
            publisher: applied_publisher,
            sequence,
            connection_count,
            payload_hash,
            mode: applied_mode,
        });
        self.schedule_publisher_sink_maintenance(channel);
        ChannelSinkApplyResult::Applied
    }

    pub fn abort_publisher_sink_stream(
        &mut self,
        abort: PublisherSinkStreamAbort<'_>,
    ) -> ChannelSinkApplyResult {
        let PublisherSinkStreamAbort {
            channel,
            incarnation,
            revision,
            publisher,
            mode,
        } = abort;
        self.advance_publisher_sink_maintenance();
        let Some(entry) = self.channels.get_mut(channel) else {
            return ChannelSinkApplyResult::MissingChannel;
        };
        let Some(stream) = entry.sinks.stream.as_ref() else {
            return ChannelSinkApplyResult::Idempotent;
        };
        if stream.incarnation != incarnation
            || stream.revision != revision
            || stream.publisher != *publisher
            || stream.mode != mode
        {
            return ChannelSinkApplyResult::RevisionConflict;
        }
        if let Some(stream) = entry.sinks.stream.as_mut() {
            stream.invalidated = true;
        }
        entry.retire_invalidated_publisher_sink_stream();
        let backpressured = entry.sinks.stream.is_some();
        self.schedule_publisher_sink_maintenance(channel);
        if backpressured {
            ChannelSinkApplyResult::Backpressure
        } else {
            ChannelSinkApplyResult::Applied
        }
    }

    pub(super) fn sort_channel_sink_session_keys(keys: &mut [SessionKey]) {
        keys.sort_unstable_by(|left, right| {
            left.user_id
                .cmp(&right.user_id)
                .then_with(|| left.session_id.cmp(&right.session_id))
        });
    }
}
