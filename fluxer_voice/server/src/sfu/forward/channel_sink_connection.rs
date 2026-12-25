// SPDX-License-Identifier: AGPL-3.0-or-later

use super::move_handoff::{PartingSink, UnappliedTakeover};
use super::{
    ActivePublisherSinkConnection, AdmittedVideo, Channel, KeyframeTarget, LtrAckAggregator,
    PublisherBwe, PublisherDownlinkLoss, PublisherMediaKey, SessionKey, SessionMediaKey,
    SinkRelease, SinkWants, StagedPublisherSinkChange, StagedPublisherSinkConnection,
    SubscriberVideoAdmissions, TrackSource,
};
use crate::sfu::media_write_epoch::SinkMediaEpochSource;
use std::collections::BTreeMap;
use std::sync::Arc;

struct SinkSourceRetirement<'a> {
    publisher: &'a SessionKey,
    subscriber: &'a SessionKey,
    previous: &'a SinkWants,
    current: Option<&'a SinkWants>,
    source: TrackSource,
    same_edge_identity: bool,
}

impl Channel {
    pub(super) fn remove_reverse_publisher(
        &mut self,
        subscriber: &SessionKey,
        publisher: &SessionKey,
    ) {
        let remove_subscriber = self
            .sinks
            .publishers_by_subscriber
            .get_mut(subscriber)
            .is_some_and(|publishers| {
                publishers.remove(publisher);
                publishers.is_empty()
            });
        if remove_subscriber {
            self.sinks.publishers_by_subscriber.remove(subscriber);
        }
    }

    pub(super) fn activate_staged_sink_connection(
        &self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        staged: StagedPublisherSinkConnection,
    ) -> Option<ActivePublisherSinkConnection> {
        let publisher_handle = self.sessions.handle_for_key(publisher)?;
        let subscriber_handle = self.sessions.handle_for_key(subscriber)?;
        let publisher_session = self.sessions.get_handle(publisher_handle)?;
        let subscriber_session = self.sessions.get_handle(subscriber_handle)?;
        if publisher_session.generation != staged.wants.publisher_generation {
            return None;
        }
        if subscriber_session.generation != staged.wants.subscriber_generation {
            return None;
        }
        Some(ActivePublisherSinkConnection {
            wants: staged.wants.activate(publisher_handle, subscriber_handle),
            selections: staged.selections,
        })
    }

    pub(super) fn retire_session_media_state(&mut self, key: SessionMediaKey) {
        self.hand_off_retiring_track(key, crate::clock::now());
        self.remove_layer_switch(key);
        self.video.auto_layer.remove(&key);
        self.video.layer_ceiling.remove(&key);
        self.video.layer_max_fps.remove(&key);
        let retired = self.tracking.egress_continuity.remove(&key);
        if let Some(continuity) = retired.filter(|continuity| {
            continuity.handed()
                && self.receives_here(key.subscriber)
                && self.sessions.get_handle(key.publisher).is_some()
        }) {
            self.tracking
                .egress_continuity
                .keep_unapplied(key.subscriber, UnappliedTakeover::resuming(&continuity));
        }
    }

    fn retire_sink_source(&mut self, retirement: SinkSourceRetirement<'_>) -> Option<SinkRelease> {
        let SinkSourceRetirement {
            publisher,
            subscriber,
            previous,
            current,
            source,
            same_edge_identity,
        } = retirement;
        if sink_source_remains_active(same_edge_identity, current, source) {
            return None;
        }
        let release = SinkRelease {
            subscriber: subscriber.clone(),
            publisher: publisher.clone(),
            source,
        };
        self.retire_source_feedback(publisher, subscriber, source);
        if !source.is_video() {
            return Some(release);
        }
        self.retire_session_media_state(previous.media_key(source));
        self.update_edge_active_rids(publisher, subscriber, source);
        self.remove_video_admission(subscriber, publisher, source);
        Some(release)
    }

    pub(super) fn retire_replaced_sink_wants(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        previous: &SinkWants,
    ) {
        let current = self
            .sinks
            .wants
            .get(publisher)
            .and_then(|subscribers| subscribers.get(subscriber))
            .cloned();
        let same_edge_identity = current
            .as_ref()
            .is_some_and(|wants| sink_edge_identity_matches(wants, previous));
        let now = crate::clock::now();
        for paused in previous
            .sources
            .iter()
            .filter(|item| !item.any && item.source.is_video())
        {
            let kept = same_edge_identity
                && current.as_ref().is_some_and(|wants| {
                    wants
                        .sources
                        .iter()
                        .any(|item| item.source == paused.source)
                });
            if !kept {
                self.part_paused_track(previous.media_key(paused.source), now);
            }
        }
        let parting: Vec<TrackSource> = previous
            .active_sources()
            .filter(|source| source.is_video())
            .filter(|source| {
                !sink_source_remains_active(same_edge_identity, current.as_ref(), *source)
            })
            .filter(|source| self.hands_off_track(previous.media_key(*source)))
            .collect();
        let retired_epochs = |source: TrackSource| {
            (!same_edge_identity)
                .then(|| media_epoch_of(previous, source).clone())
                .into_iter()
                .collect()
        };
        if !same_edge_identity {
            for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
                if !parting.contains(&source) {
                    self.record_teardown_barrier(media_epoch_of(previous, source).advance());
                }
            }
            if current.is_some() {
                for source in previous.active_sources().filter(|source| source.is_video()) {
                    self.retire_session_media_state(previous.media_key(source));
                    if parting.contains(&source) {
                        self.part_sink(
                            previous.media_key(source),
                            PartingSink {
                                release: SinkRelease {
                                    subscriber: subscriber.clone(),
                                    publisher: publisher.clone(),
                                    source,
                                },
                                epochs: retired_epochs(source),
                            },
                        );
                    }
                }
                return;
            }
        }
        let mut released = Vec::new();
        for source in previous.active_sources() {
            let Some(release) = self.retire_sink_source(SinkSourceRetirement {
                publisher,
                subscriber,
                previous,
                current: current.as_ref(),
                source,
                same_edge_identity,
            }) else {
                continue;
            };
            if parting.contains(&source) {
                self.part_sink(
                    previous.media_key(source),
                    PartingSink {
                        release,
                        epochs: retired_epochs(source),
                    },
                );
            } else {
                released.push(release);
            }
        }
        self.remove_empty_video_admissions(subscriber);
        self.dispatch_sink_releases(&released);
        if current.is_none() {
            self.remove_reverse_publisher(subscriber, publisher);
        }
    }

    pub(super) fn reset_sink_media_state(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
    ) {
        let Some(wants) = self.current_sink_wants(publisher, subscriber) else {
            return;
        };
        let video_media = [
            (TrackSource::Camera, wants.media_key(TrackSource::Camera)),
            (
                TrackSource::ScreenVideo,
                wants.media_key(TrackSource::ScreenVideo),
            ),
        ];
        self.retire_source_feedback(publisher, subscriber, TrackSource::Mic);
        for (source, layer_key) in video_media {
            self.retire_source_feedback(publisher, subscriber, source);
            self.retire_session_media_state(layer_key);
            self.update_edge_active_rids(publisher, subscriber, source);
            self.remove_video_admission(subscriber, publisher, source);
        }
        self.remove_empty_video_admissions(subscriber);
    }

    pub(super) fn remove_active_sink_connection(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
    ) -> Option<SinkWants> {
        let previous = self
            .sinks
            .wants
            .get_mut(publisher)
            .and_then(|subscribers| subscribers.remove(subscriber));
        if self
            .sinks
            .wants
            .get(publisher)
            .is_some_and(BTreeMap::is_empty)
        {
            self.sinks.wants.remove(publisher);
        }
        if let Some(selections) = self.sinks.selections.get_mut(publisher) {
            selections.remove(subscriber);
            if selections.is_empty() {
                self.sinks.selections.remove(publisher);
            }
        }
        previous
    }

    fn apply_active_sink_connection(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        staged: StagedPublisherSinkConnection,
    ) -> Vec<KeyframeTarget> {
        let Some(mut active) = self.activate_staged_sink_connection(publisher, subscriber, staged)
        else {
            if let Some(previous) = self.remove_active_sink_connection(publisher, subscriber) {
                self.retire_replaced_sink_wants(publisher, subscriber, &previous);
            }
            self.remove_reverse_publisher(subscriber, publisher);
            return Vec::new();
        };
        let continued = self
            .current_sink_wants(publisher, subscriber)
            .is_some_and(|previous| continue_sink_edge(&mut active.wants, previous));
        let previous = self
            .sinks
            .wants
            .entry(publisher.clone())
            .or_default()
            .insert(subscriber.clone(), active.wants);
        self.sinks
            .selections
            .entry(publisher.clone())
            .or_default()
            .insert(subscriber.clone(), Arc::clone(&active.selections));
        if let Some(previous) = previous {
            self.retire_replaced_sink_wants(publisher, subscriber, &previous);
        }
        if !continued {
            self.reset_sink_media_state(publisher, subscriber);
        }
        self.sinks
            .publishers_by_subscriber
            .entry(subscriber.clone())
            .or_default()
            .insert(publisher.clone());
        self.apply_streamed_layer_selections(publisher, subscriber, &active.selections)
    }

    pub(super) fn apply_differential_sink_change(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        change: StagedPublisherSinkChange,
    ) -> Vec<KeyframeTarget> {
        match change {
            StagedPublisherSinkChange::Replace(_) => {
                unreachable!("differential sink stream cannot replace an edge")
            }
            StagedPublisherSinkChange::Add(staged) | StagedPublisherSinkChange::Update(staged) => {
                self.apply_active_sink_connection(publisher, subscriber, staged)
            }
            StagedPublisherSinkChange::Remove {
                subscriber_generation,
            } => {
                let previous = self.remove_active_sink_connection(publisher, subscriber);
                if let Some(previous) = previous {
                    assert_eq!(previous.subscriber_generation, subscriber_generation);
                    self.retire_replaced_sink_wants(publisher, subscriber, &previous);
                }
                Vec::new()
            }
        }
    }

    fn retire_source_feedback(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        source: TrackSource,
    ) {
        if source.is_audio() {
            self.retire_audio_feedback(publisher, subscriber);
            return;
        }
        if !source.is_video() {
            return;
        }
        let media_key = PublisherMediaKey {
            publisher: publisher.clone(),
            source,
        };
        if let Some(bwe) = self.feedback.bwe.get_mut(&media_key) {
            bwe.forget_subscriber(subscriber);
        }
        if self
            .feedback
            .bwe
            .get(&media_key)
            .is_some_and(PublisherBwe::is_empty)
        {
            self.feedback.bwe.remove(&media_key);
        }
        if let Some(aggregator) = self.feedback.ltr_acks.get_mut(&media_key) {
            aggregator.forget_subscriber(subscriber);
        }
        if self
            .feedback
            .ltr_acks
            .get(&media_key)
            .is_some_and(LtrAckAggregator::is_empty)
        {
            self.feedback.ltr_acks.remove(&media_key);
        }
    }

    fn retire_audio_feedback(&mut self, publisher: &SessionKey, subscriber: &SessionKey) {
        if let Some(loss) = self.feedback.downlink_audio_loss.get_mut(publisher) {
            loss.forget_subscriber(subscriber);
        }
        if self
            .feedback
            .downlink_audio_loss
            .get(publisher)
            .is_some_and(PublisherDownlinkLoss::is_empty)
        {
            self.feedback.downlink_audio_loss.remove(publisher);
        }
    }

    fn remove_video_admission(
        &mut self,
        subscriber: &SessionKey,
        publisher: &SessionKey,
        source: TrackSource,
    ) {
        if let Some(admitted) = self.video.admitted_video.get_mut(subscriber) {
            admitted.retain(|entry| !video_admission_matches(entry, publisher, source));
        }
    }

    fn remove_empty_video_admissions(&mut self, subscriber: &SessionKey) {
        if self
            .video
            .admitted_video
            .get(subscriber)
            .is_some_and(SubscriberVideoAdmissions::is_empty)
        {
            self.video.admitted_video.remove(subscriber);
        }
    }
}

fn sink_edge_identity_matches(current: &SinkWants, previous: &SinkWants) -> bool {
    if current.publisher_generation != previous.publisher_generation {
        return false;
    }
    if current.subscriber_generation != previous.subscriber_generation {
        return false;
    }
    current.handles_match(previous.publisher_handle, previous.subscriber_handle)
}

pub(super) fn continue_sink_edge(current: &mut SinkWants, previous: &SinkWants) -> bool {
    if !sink_edge_identity_matches(current, previous) {
        return false;
    }
    current.camera_media_epoch = previous.camera_media_epoch.clone();
    current.screen_media_epoch = previous.screen_media_epoch.clone();
    true
}

fn media_epoch_of(wants: &SinkWants, source: TrackSource) -> &SinkMediaEpochSource {
    match source {
        TrackSource::ScreenVideo => &wants.screen_media_epoch,
        _ => &wants.camera_media_epoch,
    }
}

fn sink_source_remains_active(
    same_edge_identity: bool,
    current: Option<&SinkWants>,
    source: TrackSource,
) -> bool {
    if !same_edge_identity {
        return false;
    }
    current.is_some_and(|wants| wants.wants(source))
}

fn video_admission_matches(
    admission: &AdmittedVideo,
    publisher: &SessionKey,
    source: TrackSource,
) -> bool {
    if admission.publisher != *publisher {
        return false;
    }
    admission.source == source
}
