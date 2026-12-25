// SPDX-License-Identifier: AGPL-3.0-or-later

use super::remote_publisher::{ChannelRemote, keyframe_handle};
use super::*;

pub(super) const ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX: usize = 4096;

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum VideoAdmissionAttemptPhase {
    Enqueuing,
    Settling,
}

#[derive(Clone, Copy)]
pub(super) struct VideoAdmissionAttempt {
    pub(super) id: u64,
    pub(super) timestamp: u32,
    pub(super) phase: VideoAdmissionAttemptPhase,
}

const TRACK_SOURCE_SLOTS: usize = 5;

#[derive(Clone, Copy, Default)]
struct PublisherAdmissionPositions([Option<usize>; TRACK_SOURCE_SLOTS]);

fn track_source_slot(source: TrackSource) -> usize {
    match source {
        TrackSource::Mic => 0,
        TrackSource::Camera => 1,
        TrackSource::ScreenVideo => 2,
        TrackSource::ScreenAudio => 3,
        TrackSource::Rtx => 4,
    }
}

fn index_admission(
    index: &mut HashMap<SessionKey, PublisherAdmissionPositions>,
    admission: &AdmittedVideo,
    position: usize,
) {
    let positions = match index.get_mut(&admission.publisher) {
        Some(positions) => positions,
        None => index.entry(admission.publisher.clone()).or_default(),
    };
    let slot = &mut positions.0[track_source_slot(admission.source)];
    assert!(slot.is_none());
    *slot = Some(position);
}

pub(super) struct AdmittedVideo {
    pub(super) publisher: SessionKey,
    pub(super) source: TrackSource,
    pub(super) ready: bool,
    pub(super) required_rid: Option<Arc<str>>,
    pub(super) last_keyframe_request: Option<Instant>,
    pub(super) attempt: Option<VideoAdmissionAttempt>,
    pub(super) over_budget_since: Option<Instant>,
    pub(super) temporal_floor: bool,
}

#[derive(Default)]
pub(super) struct SubscriberVideoAdmissions {
    priority: Vec<AdmittedVideo>,
    index: HashMap<SessionKey, PublisherAdmissionPositions>,
}

impl SubscriberVideoAdmissions {
    pub(super) fn from_priority(priority: Vec<AdmittedVideo>) -> Self {
        let mut index = HashMap::with_capacity(priority.len());
        for (position, admission) in priority.iter().enumerate() {
            index_admission(&mut index, admission, position);
        }
        Self { priority, index }
    }

    fn position(&self, publisher: &SessionKey, source: TrackSource) -> Option<usize> {
        self.index.get(publisher)?.0[track_source_slot(source)]
    }

    pub(super) fn len(&self) -> usize {
        self.priority.len()
    }

    pub(super) fn is_empty(&self) -> bool {
        self.priority.is_empty()
    }

    pub(super) fn get(
        &self,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> Option<&AdmittedVideo> {
        self.ranked(publisher, source).map(|(_, entry)| entry)
    }

    pub(super) fn ranked(
        &self,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> Option<(usize, &AdmittedVideo)> {
        let position = self.position(publisher, source)?;
        self.priority.get(position).map(|entry| (position, entry))
    }

    pub(super) fn get_mut(
        &mut self,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> Option<&mut AdmittedVideo> {
        let position = self.position(publisher, source)?;
        self.priority.get_mut(position)
    }

    pub(super) fn admit_ready(
        &mut self,
        publisher: &SessionKey,
        source: TrackSource,
        required_rid: Option<Arc<str>>,
    ) -> bool {
        if let Some(entry) = self.get_mut(publisher, source) {
            let newly = !entry.ready;
            entry.ready = true;
            entry.attempt = None;
            entry.required_rid = required_rid;
            return newly;
        }
        self.push(AdmittedVideo {
            publisher: publisher.clone(),
            source,
            ready: true,
            required_rid,
            last_keyframe_request: None,
            attempt: None,
            over_budget_since: None,
            temporal_floor: false,
        })
    }

    pub(super) fn admit_pending(
        &mut self,
        publisher: &SessionKey,
        source: TrackSource,
        required_rid: Option<Arc<str>>,
        keyframe_requested_at: Option<Instant>,
    ) -> bool {
        if let Some(entry) = self.get_mut(publisher, source) {
            let invalidate =
                entry.ready || entry.attempt.is_some() || entry.required_rid != required_rid;
            if invalidate {
                entry.ready = false;
                entry.required_rid = required_rid;
                entry.attempt = None;
                entry.last_keyframe_request = None;
            }
            if keyframe_requested_at.is_some() {
                entry.last_keyframe_request = keyframe_requested_at;
            }
            return invalidate;
        }
        self.push(AdmittedVideo {
            publisher: publisher.clone(),
            source,
            ready: false,
            required_rid,
            last_keyframe_request: keyframe_requested_at,
            attempt: None,
            over_budget_since: None,
            temporal_floor: false,
        });
        false
    }

    fn push(&mut self, admission: AdmittedVideo) -> bool {
        if self.priority.len() >= ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX {
            return false;
        }
        index_admission(&mut self.index, &admission, self.priority.len());
        self.priority.push(admission);
        true
    }

    pub(super) fn priority_entry(&self, position: usize) -> Option<&AdmittedVideo> {
        self.priority.get(position)
    }

    pub(super) fn priority_entry_mut(&mut self, position: usize) -> Option<&mut AdmittedVideo> {
        self.priority.get_mut(position)
    }

    pub(super) fn iter(&self) -> impl Iterator<Item = &AdmittedVideo> {
        self.priority.iter()
    }

    pub(super) fn iter_mut(&mut self) -> impl Iterator<Item = &mut AdmittedVideo> {
        self.priority.iter_mut()
    }

    pub(super) fn retain(&mut self, mut keep: impl FnMut(&AdmittedVideo) -> bool) {
        self.priority.retain(|admission| keep(admission));
        self.rebuild_index();
    }

    fn rebuild_index(&mut self) {
        self.index.clear();
        self.index.reserve(self.priority.len());
        for (position, admission) in self.priority.iter().enumerate() {
            index_admission(&mut self.index, admission, position);
        }
    }
}

pub(super) fn forwarding_rid_for(query: ForwardingRidQuery<'_>) -> Option<Arc<str>> {
    let ForwardingRidQuery {
        layer_switch,
        publisher,
        media_key,
        layers_pending,
        source,
        view,
    } = query;
    if layers_pending {
        return publisher.default_rid(source, view);
    }
    if let Some(switch) = layer_switch.get(&media_key) {
        return Some(switch.forwarding.clone());
    }
    publisher.default_rid(source, view)
}

pub(super) fn video_is_admitted_in_map(
    admitted_video: &HashMap<SessionKey, SubscriberVideoAdmissions>,
    subscriber: &SessionKey,
    publisher: &SessionKey,
    source: TrackSource,
) -> bool {
    admitted_video
        .get(subscriber)
        .and_then(|entries| entries.get(publisher, source))
        .is_some_and(|entry| entry.ready)
}

fn follows_admission_keyframe(attempt: &VideoAdmissionAttempt, meta: &IngestMeta) -> bool {
    assert!(attempt.phase == VideoAdmissionAttemptPhase::Settling);
    let advance = meta.timestamp.wrapping_sub(attempt.timestamp);
    advance != 0 && advance < (1 << 31)
}

pub(super) fn recovery_video_admission(
    admitted_video: &HashMap<SessionKey, SubscriberVideoAdmissions>,
    packet: VideoAdmissionPacket<'_>,
) -> VideoAdmissionDecision {
    let VideoAdmissionPacket {
        subscriber,
        publisher,
        source,
        ingress_rid,
        meta,
        ..
    } = packet;
    let Some(entry) = admitted_video
        .get(subscriber)
        .and_then(|entries| entries.get(publisher, source))
    else {
        return VideoAdmissionDecision::Rejected;
    };
    if entry.ready {
        return VideoAdmissionDecision::Admitted;
    }
    if entry.required_rid.as_deref() != ingress_rid {
        return VideoAdmissionDecision::Rejected;
    }
    let settled_keyframe_precedes = entry
        .attempt
        .filter(|attempt| attempt.phase == VideoAdmissionAttemptPhase::Settling)
        .is_some_and(|attempt| follows_admission_keyframe(&attempt, meta));
    if settled_keyframe_precedes {
        return VideoAdmissionDecision::Admitted;
    }
    VideoAdmissionDecision::Rejected
}

pub(super) fn prepare_video_admission_packet(
    admitted_video: &mut HashMap<SessionKey, SubscriberVideoAdmissions>,
    next_attempt_id: &mut u64,
    packet: VideoAdmissionPacket<'_>,
) -> VideoAdmissionDecision {
    let VideoAdmissionPacket {
        subscriber,
        publisher,
        source,
        ingress_rid,
        meta,
        frame_start,
    } = packet;
    let Some(entry) = admitted_video
        .get_mut(subscriber)
        .and_then(|entries| entries.get_mut(publisher, source))
    else {
        return VideoAdmissionDecision::Rejected;
    };
    if entry.ready {
        assert!(entry.attempt.is_none());
        return VideoAdmissionDecision::Admitted;
    }
    let required_matches = match (&entry.required_rid, ingress_rid) {
        (None, None) => true,
        (Some(required), Some(ingress)) => required.as_ref() == ingress,
        _ => false,
    };
    if !required_matches {
        return VideoAdmissionDecision::Rejected;
    }
    if let Some(attempt) = entry
        .attempt
        .filter(|attempt| attempt.phase == VideoAdmissionAttemptPhase::Settling)
    {
        if follows_admission_keyframe(&attempt, meta) {
            return VideoAdmissionDecision::Admitted;
        }
        return VideoAdmissionDecision::Rejected;
    }
    if frame_start {
        if !meta.keyframe {
            entry.attempt = None;
            return VideoAdmissionDecision::Rejected;
        }
        let attempt_id = *next_attempt_id;
        assert!(attempt_id != 0);
        *next_attempt_id = next_attempt_id
            .checked_add(1)
            .expect("video admission attempt identifier exhausted");
        entry.attempt = Some(VideoAdmissionAttempt {
            id: attempt_id,
            timestamp: meta.timestamp,
            phase: VideoAdmissionAttemptPhase::Enqueuing,
        });
    }
    if !meta.keyframe {
        return VideoAdmissionDecision::Rejected;
    }
    let Some(attempt) = entry.attempt.as_mut() else {
        return VideoAdmissionDecision::Rejected;
    };
    if attempt.phase != VideoAdmissionAttemptPhase::Enqueuing {
        return VideoAdmissionDecision::Rejected;
    }
    if attempt.timestamp != meta.timestamp {
        return VideoAdmissionDecision::Rejected;
    }
    let prepared = PreparedVideoAdmission {
        attempt_id: attempt.id,
        timestamp: attempt.timestamp,
        activates: meta.marker,
    };
    if meta.marker {
        attempt.phase = VideoAdmissionAttemptPhase::Settling;
    }
    VideoAdmissionDecision::Pending(prepared)
}

pub(super) fn cancel_prepared_video_admission(cancel: PreparedVideoAdmissionCancel<'_>) -> bool {
    let PreparedVideoAdmissionCancel {
        admitted_video,
        sessions,
        subscriber,
        publisher,
        source,
        attempt_id,
    } = cancel;
    let Some(entry) = admitted_video
        .get_mut(subscriber)
        .and_then(|entries| entries.get_mut(publisher, source))
        .filter(|entry| !entry.ready)
        .filter(|entry| {
            entry
                .attempt
                .is_some_and(|attempt| attempt.id == attempt_id)
        })
    else {
        return false;
    };
    entry.attempt = None;
    entry.last_keyframe_request = None;
    if let Some(handle) = sessions
        .get(subscriber)
        .and_then(|session| session.quic.clone())
    {
        handle.release_sink(publisher.clone(), source);
    }
    true
}

fn pending_admission_keyframe_request(
    query: PendingAdmissionKeyframeQuery<'_>,
) -> Option<(SessionKey, LayerKeyframeRequest)> {
    let PendingAdmissionKeyframeQuery {
        sessions,
        layer_switch,
        publisher_sink_layers_pending,
        subscriber,
        admission,
        now,
    } = query;
    if admission.ready {
        return None;
    }
    if admission
        .attempt
        .is_some_and(|attempt| attempt.phase == VideoAdmissionAttemptPhase::Settling)
    {
        return None;
    }
    if let Some(last) = admission.last_keyframe_request {
        let elapsed = now
            .checked_duration_since(last)
            .expect("video admission keyframe time moved backwards");
        if elapsed < KEYFRAME_PLI_COALESCE_INTERVAL {
            return None;
        }
    }
    let publisher = admission.publisher.clone();
    let session = sessions.get(&publisher)?;
    let publisher_handle = sessions.handle_for_key(&publisher)?;
    let subscriber_handle = sessions.handle_for_key(subscriber)?;
    let media_key = SessionMediaKey::new(publisher_handle, subscriber_handle, admission.source);
    let layer_ssrc = if session.has_simulcast(admission.source) {
        let rid = match admission.required_rid.clone() {
            Some(required_rid) => required_rid,
            None => forwarding_rid_for(ForwardingRidQuery {
                layer_switch,
                publisher: session,
                media_key,
                layers_pending: publisher_sink_layers_pending.contains(&publisher),
                source: admission.source,
                view: sessions
                    .get(subscriber)
                    .map_or(LayerView::Primary, |subscriber| {
                        session.video_view(admission.source, subscriber)
                    }),
            })?,
        };
        session.layer_egress_ssrc(admission.source, &rid)?
    } else {
        session.egress_ssrc_for(admission.source)?
    };
    Some((
        publisher,
        LayerKeyframeRequest {
            source: admission.source,
            layer_ssrc,
        },
    ))
}

pub(super) fn dispatch_layer_keyframe_with_sessions(
    sessions: &SessionTable,
    remote: Option<&ChannelRemote>,
    publisher: &SessionKey,
    request: &LayerKeyframeRequest,
) -> bool {
    let Some(session) = sessions.get(publisher) else {
        return false;
    };
    if !session.can_publish(request.source) {
        return false;
    }
    if session.source_for_ssrc(request.layer_ssrc) != Some(request.source) {
        return false;
    }
    let Some(handle) = keyframe_handle(session, remote) else {
        return false;
    };
    let Some(pli) = keyframe_relay_pli(session.base_ssrc, request.layer_ssrc) else {
        return false;
    };
    RtcpDatagram::new(handle, pli).deliver();
    true
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum PendingKeyframeAsk<'a> {
    Any,
    RepeatOnly,
    Publisher(&'a SessionKey),
}

pub(super) fn ask_pending_admission_keyframes_in_parts(
    sweep: PendingAdmissionKeyframeSweep<'_>,
    ask: PendingKeyframeAsk<'_>,
) {
    let PendingAdmissionKeyframeSweep {
        admitted_video,
        keyframe_pli_last,
        layer_switch,
        publisher_sink_layers_pending,
        sessions,
        remote,
        subscriber,
        now,
    } = sweep;
    if !sessions.get(subscriber).is_some_and(Session::is_connected) {
        return;
    }
    let entry_count = admitted_video
        .get(subscriber)
        .map_or(0, SubscriberVideoAdmissions::len);
    assert!(entry_count <= ACTIVE_VIDEO_STREAMS_PER_SUBSCRIBER_MAX);
    for index in 0..entry_count {
        let request = admitted_video.get(subscriber).and_then(|entries| {
            let admission = entries.priority_entry(index)?;
            let request = pending_admission_keyframe_request(PendingAdmissionKeyframeQuery {
                sessions,
                layer_switch,
                publisher_sink_layers_pending,
                subscriber,
                admission,
                now,
            })?;
            Some((request, admission.last_keyframe_request.is_some()))
        });
        let Some(((publisher, request), admission_asked)) = request else {
            continue;
        };
        let wanted = match ask {
            PendingKeyframeAsk::Any => true,
            PendingKeyframeAsk::RepeatOnly => {
                admission_asked || keyframe_pli_last.relayed(request.layer_ssrc)
            }
            PendingKeyframeAsk::Publisher(bound) => publisher == *bound,
        };
        if !wanted {
            continue;
        }
        if request.source.sealed_by_call_group()
            && sessions.get(subscriber).is_some_and(|session| {
                !session.dave_holds.is_empty()
                    && sessions
                        .handle_for_key(&publisher)
                        .is_some_and(|publisher| session.dave_holds.holds_back(publisher, now))
            })
        {
            continue;
        }
        if !keyframe_pli_last.should_relay(request.layer_ssrc, now) {
            continue;
        }
        if !dispatch_layer_keyframe_with_sessions(sessions, remote, &publisher, &request) {
            continue;
        }
        keyframe_pli_last.record_relay(request.layer_ssrc, now);
        let entry = admitted_video
            .get_mut(subscriber)
            .and_then(|entries| entries.priority_entry_mut(index))
            .expect("admission index must remain stable during keyframe dispatch");
        assert_eq!(entry.publisher, publisher);
        assert_eq!(entry.source, request.source);
        entry.last_keyframe_request = Some(now);
    }
}
