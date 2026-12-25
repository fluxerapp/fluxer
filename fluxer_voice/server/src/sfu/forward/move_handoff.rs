// SPDX-License-Identifier: AGPL-3.0-or-later

use super::layer_switch::{LayerSwitch, SessionMediaKey};
use super::remote_publisher::ChannelRemote;
use super::*;
use crate::migrate::continuity::{BoundaryPicker, IngressPacket};
use crate::sfu::ingress_report::PublisherReception;
use crate::sfu::media_write_epoch::SinkMediaEpochSource;
use fluxer_voice_protocol::link::room::{
    EgressMapping, IngressBoundary, LINK_MOVE_SEED_RTT_MS_MAX,
};
use fluxer_voice_protocol::link::snapshot::LinkWant;
use fluxer_voice_protocol::migrate::wire::{
    MoveSwitchMode, MoveSwitchTrack, VOICE_MOVE_DEADLINE_MS_MAX,
};
use tokio::sync::mpsc::UnboundedSender;

pub const TAKEOVER_RECOVERY_PACKETS_MAX: u16 = 64;
pub const TAKEOVER_RECEPTION_GRACE: Duration = Duration::from_secs(1);
const SERIAL_HALF: u16 = 1 << 15;
pub(super) const PARTED_FOR: Duration = Duration::from_millis(VOICE_MOVE_DEADLINE_MS_MAX as u64);

const _: () = assert!(TAKEOVER_RECOVERY_PACKETS_MAX as usize <= RTCP_NACK_SEQUENCES_MAX);

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TrackHandoff {
    pub subscriber: SessionKey,
    pub track: u32,
    pub boundary: IngressBoundary,
    pub mapping: EgressMapping,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TrackTakeover {
    pub track: u32,
    pub boundary: IngressBoundary,
    pub mapping: EgressMapping,
    pub forced: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MoveEstimate {
    pub downlink_bps: u32,
    pub uplink_bps: u64,
    pub rtt_ms: u32,
}

#[derive(Debug, Default)]
pub struct TakenTracks {
    pub switches: Vec<MoveSwitchTrack>,
    pub rtcp: Vec<RtcpDatagram>,
}

pub(super) struct MoveStep<'a> {
    pub(super) key: SessionMediaKey,
    pub(super) meta: &'a IngestMeta,
    pub(super) subscriber: &'a SessionKey,
    pub(super) egress_ssrc: u32,
    pub(super) layer: u8,
}

pub(super) enum TrackStep {
    Forward,
    Drop,
    HandOff,
}

enum TrackMove {
    Handing {
        subscriber: SessionKey,
        track: u32,
        sink: UnboundedSender<TrackHandoff>,
        ssrc: Option<u32>,
        extended: Option<u64>,
        picker: BoundaryPicker,
    },
    Handed {
        subscriber: SessionKey,
        ssrc: u32,
        boundary: u16,
    },
    Taken {
        subscriber: SessionKey,
        ssrc: u32,
    },
    Keyframe {
        subscriber: SessionKey,
        ssrc: u32,
    },
    Live {
        subscriber: SessionKey,
    },
}

impl TrackMove {
    fn subscriber(&self) -> &SessionKey {
        match self {
            Self::Handing { subscriber, .. }
            | Self::Handed { subscriber, .. }
            | Self::Taken { subscriber, .. }
            | Self::Keyframe { subscriber, .. }
            | Self::Live { subscriber } => subscriber,
        }
    }
}

struct PartedTrack {
    handoff: TrackHandoff,
    at: Instant,
}

pub(super) struct UnappliedTakeover {
    pub(super) continuity: EgressContinuity,
    at: Instant,
}

impl UnappliedTakeover {
    pub(super) fn resuming(continuity: &EgressContinuity) -> Self {
        Self {
            continuity: continuity.resumed(),
            at: crate::clock::now(),
        }
    }

    pub(super) fn alive(&self, now: Instant) -> bool {
        now.saturating_duration_since(self.at) < PARTED_FOR
    }

    pub(super) fn fresh(&self, egress_ssrc: u32, now: Instant) -> bool {
        self.continuity.egress_ssrc() == egress_ssrc && self.alive(now)
    }

    pub(super) fn resumed(&self, now: Instant) -> EgressContinuity {
        self.continuity
            .clone()
            .resumed_after(now.saturating_duration_since(self.at))
    }
}

pub(super) struct PartingSink {
    pub(super) release: SinkRelease,
    pub(super) epochs: Vec<SinkMediaEpochSource>,
}

#[derive(Default)]
pub(super) struct TrackMoves {
    held: HashSet<SessionKey>,
    departing: HashSet<SessionHandle>,
    tracks: HashMap<SessionMediaKey, TrackMove>,
    departed: HashSet<SessionHandle>,
    parted: HashMap<(SessionHandle, u32), PartedTrack>,
    delivered: HashSet<(SessionHandle, u32)>,
    parting: HashMap<SessionMediaKey, PartingSink>,
}

const fn serial_at_or_after(value: u16, reference: u16) -> bool {
    value.wrapping_sub(reference) < SERIAL_HALF
}

fn extend(extended: &mut Option<u64>, sequence: u16) -> u64 {
    let next = match *extended {
        None => u64::from(sequence) + 0x1_0000,
        Some(last) => {
            let delta = sequence.wrapping_sub(last as u16);
            if delta < SERIAL_HALF {
                last + u64::from(delta)
            } else {
                last - u64::from(delta.wrapping_neg())
            }
        }
    };
    if extended.is_none_or(|last| next > last) {
        *extended = Some(next);
    }
    next
}

fn starts_keyframe(meta: &IngestMeta) -> bool {
    meta.keyframe && meta.keyframe_start
}

fn receives_at(
    sessions: &SessionTable,
    remote: Option<&ChannelRemote>,
    subscriber: SessionHandle,
) -> bool {
    sessions
        .get_handle(subscriber)
        .is_some_and(|session| !remote.is_some_and(|remote| remote.is_remote(&session.key)))
}

fn boundary_meta(boundary: &IngressBoundary, ssrc: u32) -> IngestMeta {
    IngestMeta {
        payload_type: 0,
        sequence: boundary.ext_seq as u16,
        timestamp: boundary.rtp_timestamp,
        ssrc,
        marker: false,
        csrcs: RtpCsrcs::default(),
        header_extension: None,
        keyframe: false,
        keyframe_start: false,
    }
}

impl TrackMoves {
    pub(super) fn is_empty(&self) -> bool {
        self.held.is_empty()
            && self.departing.is_empty()
            && self.tracks.is_empty()
            && self.parted.is_empty()
            && self.delivered.is_empty()
            && self.parting.is_empty()
    }

    pub(super) fn forget_parted_before(&mut self, now: Instant) {
        self.parted
            .retain(|_, parted| now.saturating_duration_since(parted.at) < PARTED_FOR);
    }

    fn take_parted(&mut self, subscriber: SessionHandle, track: u32) -> Option<TrackHandoff> {
        let parted = self.parted.remove(&(subscriber, track))?;
        self.delivered.insert((subscriber, track));
        Some(parted.handoff)
    }

    fn delivered(&self, subscriber: SessionHandle, track: u32) -> bool {
        self.delivered.contains(&(subscriber, track))
    }

    fn take_all_parted(&mut self, subscriber: SessionHandle) -> Vec<TrackHandoff> {
        let tracks: Vec<u32> = self
            .parted
            .keys()
            .filter(|(handle, _)| *handle == subscriber)
            .map(|(_, track)| *track)
            .collect();
        tracks
            .into_iter()
            .filter_map(|track| self.take_parted(subscriber, track))
            .collect()
    }

    pub(super) fn holds(&self, subscriber: &SessionKey) -> bool {
        self.held.contains(subscriber)
    }

    pub(super) fn hands_off(&self, key: &SessionMediaKey) -> bool {
        matches!(
            self.tracks.get(key),
            Some(TrackMove::Handing { .. } | TrackMove::Handed { .. })
        )
    }

    pub(super) fn part(&mut self, key: SessionMediaKey, sink: PartingSink) {
        self.parting
            .entry(key)
            .and_modify(|parting| parting.epochs.extend(sink.epochs.iter().cloned()))
            .or_insert(sink);
    }

    pub(super) fn take_parting(
        &mut self,
        leaving: impl Fn(&SessionMediaKey, &PartingSink) -> bool,
    ) -> Vec<PartingSink> {
        let keys: Vec<SessionMediaKey> = self
            .parting
            .iter()
            .filter(|(key, sink)| leaving(key, sink))
            .map(|(key, _)| *key)
            .collect();
        keys.iter()
            .filter_map(|key| self.parting.remove(key))
            .collect()
    }

    pub(super) fn step(&mut self, step: &MoveStep<'_>) -> TrackStep {
        let MoveStep {
            key,
            meta,
            subscriber,
            ..
        } = *step;
        let Some(track) = self.tracks.get_mut(&key) else {
            return if self.held.contains(subscriber) {
                TrackStep::Drop
            } else {
                TrackStep::Forward
            };
        };
        match track {
            TrackMove::Live { .. } => TrackStep::Forward,
            TrackMove::Handing {
                ssrc,
                extended,
                picker,
                ..
            } => {
                if *ssrc != Some(meta.ssrc) {
                    *ssrc = Some(meta.ssrc);
                    *extended = None;
                    *picker = BoundaryPicker::default();
                    picker.ask();
                }
                let ext_seq = extend(extended, meta.sequence);
                let boundary = picker.observe(IngressPacket {
                    ext_seq,
                    timestamp: meta.timestamp,
                    marker: meta.marker,
                });
                if boundary.is_some() {
                    TrackStep::HandOff
                } else {
                    TrackStep::Forward
                }
            }
            TrackMove::Handed { ssrc, boundary, .. } => {
                if meta.ssrc == *ssrc && !serial_at_or_after(meta.sequence, *boundary) {
                    TrackStep::Forward
                } else {
                    TrackStep::Drop
                }
            }
            TrackMove::Taken { subscriber, ssrc } => {
                if meta.ssrc == *ssrc {
                    TrackStep::Forward
                } else if starts_keyframe(meta) {
                    *track = TrackMove::Live {
                        subscriber: subscriber.clone(),
                    };
                    TrackStep::Forward
                } else {
                    TrackStep::Drop
                }
            }
            TrackMove::Keyframe { subscriber, .. } => {
                if starts_keyframe(meta) {
                    *track = TrackMove::Live {
                        subscriber: subscriber.clone(),
                    };
                    TrackStep::Forward
                } else {
                    TrackStep::Drop
                }
            }
        }
    }

    pub(super) fn handed_off(
        &mut self,
        key: SessionMediaKey,
        meta: &IngestMeta,
        mapping: EgressMapping,
    ) {
        let Some(track) = self.tracks.get_mut(&key) else {
            return;
        };
        let TrackMove::Handing {
            subscriber,
            track: track_ssrc,
            sink,
            extended,
            ..
        } = track
        else {
            return;
        };
        let ext_seq = extended.unwrap_or(u64::from(meta.sequence));
        self.delivered.insert((key.subscriber, *track_ssrc));
        let _ = sink.send(TrackHandoff {
            subscriber: subscriber.clone(),
            track: *track_ssrc,
            boundary: IngressBoundary {
                ext_seq,
                rtp_timestamp: meta.timestamp,
            },
            mapping,
        });
        *track = TrackMove::Handed {
            subscriber: subscriber.clone(),
            ssrc: meta.ssrc,
            boundary: meta.sequence,
        };
    }

    fn release(&mut self, subscriber: &SessionKey, handle: Option<SessionHandle>) -> Vec<u32> {
        self.held.remove(subscriber);
        self.parted
            .retain(|_, parted| parted.handoff.subscriber != *subscriber);
        if let Some(handle) = handle {
            self.delivered.retain(|(delivered, _)| *delivered != handle);
        }
        let mut stopped = Vec::new();
        self.tracks.retain(|_, track| {
            if track.subscriber() != subscriber {
                return true;
            }
            if let TrackMove::Handed { ssrc, .. } = track {
                stopped.push(*ssrc);
            }
            false
        });
        stopped
    }

    fn take_handing(
        &mut self,
        taking: impl Fn(&SessionMediaKey) -> bool,
    ) -> Vec<(
        SessionMediaKey,
        SessionKey,
        u32,
        UnboundedSender<TrackHandoff>,
    )> {
        let keys: Vec<SessionMediaKey> = self
            .tracks
            .iter()
            .filter(|(key, track)| taking(key) && matches!(track, TrackMove::Handing { .. }))
            .map(|(key, _)| *key)
            .collect();
        keys.into_iter()
            .filter_map(|key| match self.tracks.remove(&key) {
                Some(TrackMove::Handing {
                    subscriber,
                    track,
                    sink,
                    ..
                }) => Some((key, subscriber, track, sink)),
                _ => None,
            })
            .collect()
    }

    fn taken_ssrcs(&self, subscriber: SessionHandle) -> Vec<u32> {
        self.tracks
            .iter()
            .filter(|(key, _)| key.subscriber == subscriber)
            .filter_map(|(_, track)| match track {
                TrackMove::Taken { ssrc, .. } | TrackMove::Keyframe { ssrc, .. } => Some(*ssrc),
                _ => None,
            })
            .collect()
    }

    pub(super) fn awaits_keyframe(&self, ssrc: u32) -> bool {
        self.tracks.values().any(
            |track| matches!(track, TrackMove::Keyframe { ssrc: awaited, .. } if *awaited == ssrc),
        )
    }

    pub(super) fn forget_subscriber(&mut self, handle: SessionHandle) {
        self.departing.remove(&handle);
        self.tracks.retain(|key, _| key.subscriber != handle);
        self.parted
            .retain(|(subscriber, _), _| *subscriber != handle);
        self.delivered
            .retain(|(subscriber, _)| *subscriber != handle);
    }

    pub(super) fn forget_session(&mut self, handle: SessionHandle) {
        self.departing.remove(&handle);
        self.tracks
            .retain(|key, _| key.subscriber != handle && key.publisher != handle);
        self.parted
            .retain(|(subscriber, _), _| *subscriber != handle);
        self.delivered
            .retain(|(subscriber, _)| *subscriber != handle);
    }
}

fn takeover_layer(
    publisher: &Session,
    source: TrackSource,
    quality: u8,
) -> Option<(u32, Option<&VideoLayer>)> {
    if !publisher.has_simulcast(source) {
        return Some((publisher.egress_ssrc_for(source)?, None));
    }
    let layer = publisher
        .video_layers_for(source)
        .iter()
        .find(|layer| layer.quality == quality)
        .or_else(|| publisher.primary_layer(source))?;
    Some((layer.ssrc, Some(layer)))
}

impl Channel {
    pub(super) fn hands_off_track(&self, key: SessionMediaKey) -> bool {
        let continuity = &self.tracking.egress_continuity;
        let Some(moves) = continuity.moves() else {
            return false;
        };
        if moves.hands_off(&key) {
            return true;
        }
        moves.departing.contains(&key.subscriber)
            && continuity.get(&key).is_some()
            && self
                .sessions
                .get_handle(key.publisher)
                .and_then(|publisher| publisher.egress_ssrc_for(key.source))
                .is_some_and(|track| !moves.delivered(key.subscriber, track))
    }

    pub(super) fn part_sink(&mut self, key: SessionMediaKey, sink: PartingSink) {
        self.tracking.egress_continuity.moves_mut().part(key, sink);
    }

    pub(super) fn finish_parting_sinks_where(
        &mut self,
        leaving: impl Fn(&SessionMediaKey) -> bool,
    ) {
        if !self.tracking.egress_continuity.moving() {
            return;
        }
        let parting = self
            .tracking
            .egress_continuity
            .moves_mut()
            .take_parting(|key, _| leaving(key));
        self.finish_parting_sinks(parting);
    }

    fn finish_parting_sinks(&mut self, parting: Vec<PartingSink>) {
        let mut released = Vec::new();
        for PartingSink { release, epochs } in parting {
            for epoch in epochs {
                self.record_teardown_barrier(epoch.advance());
            }
            let wanted = self
                .current_sink_wants(&release.publisher, &release.subscriber)
                .is_some_and(|wants| wants.wants(release.source));
            if !wanted {
                released.push(release);
            }
        }
        self.dispatch_sink_releases(&released);
    }

    fn release_move(&mut self, subscriber: &SessionKey) -> Vec<u32> {
        let handle = self.sessions.handle_for_key(subscriber);
        let moves = self.tracking.egress_continuity.moves_mut();
        if let Some(handle) = handle {
            moves.departing.remove(&handle);
        }
        let stopped = moves.release(subscriber, handle);
        let parting = moves.take_parting(|_, sink| sink.release.subscriber == *subscriber);
        self.finish_parting_sinks(parting);
        self.tracking.egress_continuity.settle_moves();
        stopped
    }

    fn take_parted(&mut self, subscriber: &SessionKey, track: u32) -> Option<TrackHandoff> {
        let handle = self.sessions.handle_for_key(subscriber)?;
        if !self.tracking.egress_continuity.moving() {
            return None;
        }
        self.tracking
            .egress_continuity
            .moves_mut()
            .take_parted(handle, track)
    }

    fn hand_off_paused(
        &mut self,
        subscriber: &SessionKey,
        track: u32,
        key: SessionMediaKey,
    ) -> Option<TrackHandoff> {
        if self
            .tracking
            .egress_continuity
            .moves()
            .is_some_and(|moves| moves.delivered(key.subscriber, track))
        {
            return None;
        }
        let handoff = self.paused_handoff(subscriber, track, key)?;
        let moves = self.tracking.egress_continuity.moves_mut();
        moves.parted.remove(&(key.subscriber, track));
        moves.delivered.insert((key.subscriber, track));
        Some(handoff)
    }

    pub(super) fn part_paused_track(&mut self, key: SessionMediaKey, now: Instant) {
        if !self.tracking.egress_continuity.moving() {
            return;
        }
        let Some(subscriber) = self
            .sessions
            .get_handle(key.subscriber)
            .map(|session| session.key.clone())
        else {
            return;
        };
        let Some(track) = self
            .sessions
            .get_handle(key.publisher)
            .and_then(|session| session.egress_ssrc_for(key.source))
        else {
            return;
        };
        if self
            .tracking
            .egress_continuity
            .moves()
            .is_some_and(|moves| moves.delivered(key.subscriber, track))
        {
            return;
        }
        let Some(handoff) = self.paused_handoff(&subscriber, track, key) else {
            return;
        };
        let moves = self.tracking.egress_continuity.moves_mut();
        moves.forget_parted_before(now);
        moves
            .parted
            .insert((key.subscriber, track), PartedTrack { handoff, at: now });
    }

    fn paused_handoff(
        &mut self,
        subscriber: &SessionKey,
        track: u32,
        key: SessionMediaKey,
    ) -> Option<TrackHandoff> {
        let session = self.sessions.get_handle(key.publisher)?;
        let (boundary, mapping) = match self.tracking.egress_continuity.hand_off_now(
            key,
            &subscriber.session_id,
            |ssrc| layer_quality(session, ssrc),
        ) {
            Some(handed) => handed,
            None => {
                let (ssrc, _) = takeover_layer(session, key.source, u8::MAX)?;
                let newest = self
                    .feedback
                    .ingress_reception
                    .get(&ssrc)
                    .map_or(0, PublisherReception::newest_sequence);
                let boundary = IngressBoundary {
                    ext_seq: u64::from(newest.wrapping_add(1)),
                    rtp_timestamp: 0,
                };
                let mapping = EgressMapping {
                    subscriber: subscriber.session_id.to_string(),
                    egress_ssrc: track,
                    seq_offset: 0,
                    timestamp_offset: 0,
                    last_egress_seq: newest,
                    last_egress_timestamp: 0,
                    layer: layer_quality(session, ssrc),
                    pre_boundary_run: None,
                };
                (boundary, mapping)
            }
        };
        Some(TrackHandoff {
            subscriber: subscriber.clone(),
            track,
            boundary,
            mapping,
        })
    }

    fn moving_media_key(
        &self,
        subscriber: &SessionKey,
        track: u32,
    ) -> Option<(SessionKey, TrackSource, SessionMediaKey)> {
        let publisher = self.sessions.get_by_ssrc(track)?;
        let source = publisher.source_for_ssrc(track)?;
        if !source.is_video() || publisher.key == *subscriber {
            return None;
        }
        let key = self
            .current_sink_wants(&publisher.key, subscriber)?
            .media_key(source);
        Some((publisher.key.clone(), source, key))
    }

    fn pin_layer(
        &mut self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        source: TrackSource,
        key: SessionMediaKey,
        rid: Arc<str>,
    ) {
        match self.video.layer_switch.get_mut(&key) {
            Some(switch) => {
                let was_pending = switch.pending.take().is_some();
                switch.forwarding = rid;
                switch.pending_generation = None;
                assert_eq!(self.video.layer_switch_pending.remove(&key), was_pending);
            }
            None => {
                self.video.layer_switch.insert(
                    key,
                    LayerSwitch {
                        forwarding: rid,
                        pending: None,
                        pending_generation: None,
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
        self.update_edge_active_rids(publisher, subscriber, source);
    }

    fn take_over(
        &mut self,
        subscriber: &SessionKey,
        takeover: &TrackTakeover,
        now: Instant,
    ) -> Option<(
        MoveSwitchTrack,
        Vec<RtcpDatagram>,
        Option<AuthorizedKeyframeRelay>,
    )> {
        let (publisher_key, source, key) = self.moving_media_key(subscriber, takeover.track)?;
        let subscriber_handle = self.sessions.handle_for_key(subscriber)?;
        let publisher = self.sessions.get(&publisher_key)?;
        let (layer_ssrc, layer) = takeover_layer(publisher, source, takeover.mapping.layer)?;
        let layer = layer.map(|l| Arc::clone(&l.rid));
        let publisher_base_ssrc = publisher.base_ssrc;
        let publisher_quic = self.publisher_keyframe_handle(publisher);
        let boundary_sequence = takeover.boundary.ext_seq as u16;
        let reception = self.feedback.ingress_reception.get(&layer_ssrc);
        let receiving =
            reception.is_some_and(|reception| reception.is_active(now, TAKEOVER_RECEPTION_GRACE));
        let missing: Vec<u16> = match reception.map(PublisherReception::newest_sequence) {
            Some(newest) if serial_at_or_after(newest, boundary_sequence) => {
                let count = newest.wrapping_sub(boundary_sequence).wrapping_add(1);
                (0..count)
                    .map(|step| boundary_sequence.wrapping_add(step))
                    .collect()
            }
            _ => Vec::new(),
        };
        let continuous = !takeover.forced
            && receiving
            && missing.len() <= usize::from(TAKEOVER_RECOVERY_PACKETS_MAX);
        let boundary_meta = boundary_meta(&takeover.boundary, layer_ssrc);
        if !self
            .current_sink_wants(&publisher_key, subscriber)
            .is_some_and(|wants| wants.wants(source))
        {
            let continued = EgressContinuity::continued(&takeover.mapping, &boundary_meta);
            let first_seq = continued.last_egress_sequence().wrapping_add(1);
            self.tracking.egress_continuity.replace(key, continued);
            let paused = MoveSwitchTrack {
                ssrc: takeover.track,
                first_seq,
                mode: MoveSwitchMode::Keyframe,
            };
            return Some((paused, Vec::new(), None));
        }
        let mut rtcp = Vec::new();
        let mut keyframe = None;
        let switch = if continuous {
            self.tracking.egress_continuity.replace(
                key,
                EgressContinuity::taken_over(&takeover.mapping, &boundary_meta),
            );
            let required_rid = layer.clone();
            if self
                .video
                .admitted_video
                .entry(subscriber.clone())
                .or_default()
                .admit_ready(&publisher_key, source, required_rid)
            {
                self.feedback
                    .ltr_acks
                    .entry(PublisherMediaKey {
                        publisher: publisher_key.clone(),
                        source,
                    })
                    .or_insert_with(LtrAckAggregator::new)
                    .admit_subscriber(subscriber);
            }
            self.tracking.egress_continuity.moves_mut().tracks.insert(
                key,
                TrackMove::Taken {
                    subscriber: subscriber.clone(),
                    ssrc: layer_ssrc,
                },
            );
            if !missing.is_empty()
                && let Some(handle) = publisher_quic.clone()
            {
                let mut relay = [0u16; RTCP_NACK_SEQUENCES_MAX];
                let outcome = self.record_subscriber_recovery(
                    &publisher_key,
                    SubscriberRecoveryBatch {
                        media_ssrc: layer_ssrc,
                        sequences: &missing,
                        target: subscriber_handle,
                        now,
                    },
                    &mut relay,
                );
                let relayed: &[u16] = if outcome.relay_len > 0 {
                    &relay[..outcome.relay_len]
                } else if !outcome.accepted {
                    &missing
                } else {
                    &[]
                };
                if !relayed.is_empty()
                    && let Some(datagram) =
                        crate::sfu::rtcp::publisher_nack(publisher_base_ssrc, layer_ssrc, relayed)
                {
                    rtcp.push(RtcpDatagram::nack(handle, datagram, relayed.len()));
                }
            }
            MoveSwitchTrack {
                ssrc: takeover.track,
                first_seq: boundary_sequence.wrapping_add(takeover.mapping.seq_offset),
                mode: MoveSwitchMode::Continuous,
            }
        } else {
            let continued = EgressContinuity::continued(&takeover.mapping, &boundary_meta);
            let first_seq = continued.last_egress_sequence().wrapping_add(1);
            self.tracking.egress_continuity.replace(key, continued);
            let moves = self.tracking.egress_continuity.moves_mut();
            moves.tracks.insert(
                key,
                TrackMove::Keyframe {
                    subscriber: subscriber.clone(),
                    ssrc: layer_ssrc,
                },
            );
            let asked = publisher_quic.is_some()
                && self
                    .tracking
                    .egress_continuity
                    .keyframes_mut()
                    .ask(layer_ssrc, now);
            if asked && let Some(handle) = publisher_quic {
                keyframe = Some(AuthorizedKeyframeRelay {
                    handle,
                    sender_ssrc: publisher_base_ssrc,
                    media_ssrc: layer_ssrc,
                });
            }
            let invalidated = self
                .video
                .admitted_video
                .entry(subscriber.clone())
                .or_default()
                .admit_pending(&publisher_key, source, layer.clone(), asked.then_some(now));
            if invalidated {
                self.invalidate_video_admission(subscriber, publisher_key.clone(), source);
            }
            MoveSwitchTrack {
                ssrc: takeover.track,
                first_seq,
                mode: MoveSwitchMode::Keyframe,
            }
        };
        self.retain_taken_over_budget(subscriber, subscriber_handle, now);
        if let Some(rid) = layer {
            self.pin_layer(&publisher_key, subscriber, source, key, rid);
        }
        Some((switch, rtcp, keyframe))
    }

    pub(super) fn receives_here(&self, subscriber: SessionHandle) -> bool {
        receives_at(&self.sessions, self.remote.as_deref(), subscriber)
    }

    pub(super) fn expire_unapplied_takeovers(&mut self, now: Instant) {
        let Self {
            sessions,
            remote,
            tracking,
            ..
        } = self;
        tracking
            .egress_continuity
            .expire_unapplied(now, |subscriber| {
                receives_at(sessions, remote.as_deref(), subscriber)
            });
    }

    fn keep_unapplied_takeover(
        &mut self,
        subscriber: &SessionKey,
        takeover: &TrackTakeover,
        now: Instant,
    ) {
        let Some(subscriber_handle) = self.sessions.handle_for_key(subscriber) else {
            return;
        };
        let live = self
            .sessions
            .get_by_ssrc(takeover.track)
            .is_some_and(|publisher| {
                let (Some(source), Some(publisher_handle)) = (
                    publisher.source_for_ssrc(takeover.track),
                    self.sessions.handle_for_key(&publisher.key),
                ) else {
                    return false;
                };
                publisher_handle != subscriber_handle
                    && self
                        .tracking
                        .egress_continuity
                        .get(&SessionMediaKey::new(
                            publisher_handle,
                            subscriber_handle,
                            source,
                        ))
                        .is_some()
            });
        if live {
            return;
        }
        self.tracking.egress_continuity.keep_unapplied(
            subscriber_handle,
            UnappliedTakeover {
                continuity: EgressContinuity::continued(
                    &takeover.mapping,
                    &boundary_meta(&takeover.boundary, 0),
                ),
                at: now,
            },
        );
    }

    fn retain_taken_over_budget(
        &mut self,
        subscriber: &SessionKey,
        subscriber_handle: SessionHandle,
        now: Instant,
    ) {
        downlink_entry_mut(
            &mut self.feedback.downlink,
            subscriber_handle,
            self.feedback.bitrate_ceiling_bps,
            now,
        );
        let taken: Vec<u32> = self
            .tracking
            .egress_continuity
            .moves()
            .map(|moves| moves.taken_ssrcs(subscriber_handle))
            .unwrap_or_default();
        let needed = taken
            .iter()
            .map(|ssrc| self.video_source_requirement_bps(*ssrc, now))
            .fold(
                self.subscriber_audio_reserve(subscriber, now).red_bps,
                u32::saturating_add,
            );
        let kept = self
            .video
            .retained_budget
            .get(subscriber)
            .filter(|budget| now < budget.expires_at)
            .is_some_and(|budget| {
                budget.basis == RetainedBudgetBasis::Estimate || budget.bitrate_bps >= needed
            });
        if kept {
            return;
        }
        self.retain_video_budget(subscriber, needed, RetainedBudgetBasis::Takeover, now);
    }

    pub(super) fn hand_off_retiring_track(&mut self, key: SessionMediaKey, now: Instant) {
        if !self.tracking.egress_continuity.moving() {
            return;
        }
        let (Some(session), Some(subscriber)) = (
            self.sessions.get_handle(key.publisher),
            self.sessions.get_handle(key.subscriber),
        ) else {
            return;
        };
        let layer_for = |ssrc: u32| layer_quality(session, ssrc);
        let continuity = &mut self.tracking.egress_continuity;
        if hand_off_handing(continuity, layer_for, |handing| *handing == key) {
            return;
        }
        let Some(track) = session.egress_ssrc_for(key.source) else {
            return;
        };
        if continuity
            .moves()
            .is_some_and(|moves| moves.delivered(key.subscriber, track))
        {
            return;
        }
        let Some((boundary, mapping)) =
            continuity.hand_off_now(key, &subscriber.key.session_id, layer_for)
        else {
            return;
        };
        let moves = continuity.moves_mut();
        moves.forget_parted_before(now);
        moves.parted.insert(
            (key.subscriber, track),
            PartedTrack {
                handoff: TrackHandoff {
                    subscriber: subscriber.key.clone(),
                    track,
                    boundary,
                    mapping,
                },
                at: now,
            },
        );
    }
}

fn layer_quality(session: &Session, ssrc: u32) -> u8 {
    session
        .layer_rid_for_ssrc(ssrc)
        .and_then(|(source, rid)| session.layer_by_rid(source, &rid))
        .map_or(0, |layer| layer.quality)
}

fn hand_off_handing(
    continuity: &mut EgressContinuities,
    layer_for: impl Fn(u32) -> u8,
    taking: impl Fn(&SessionMediaKey) -> bool,
) -> bool {
    let taken = continuity.moves_mut().take_handing(taking);
    let took = !taken.is_empty();
    for (key, subscriber, track, sink) in taken {
        let handed = continuity.hand_off_now(key, &subscriber.session_id, &layer_for);
        let ssrc = continuity
            .get(&key)
            .map(|state| state.current.ingress_ssrc)
            .unwrap_or_default();
        let Some((boundary, mapping)) = handed else {
            let mut picker = BoundaryPicker::default();
            picker.ask();
            continuity.moves_mut().tracks.insert(
                key,
                TrackMove::Handing {
                    subscriber,
                    track,
                    sink,
                    ssrc: None,
                    extended: None,
                    picker,
                },
            );
            continue;
        };
        let _ = sink.send(TrackHandoff {
            subscriber: subscriber.clone(),
            track,
            boundary,
            mapping,
        });
        let moves = continuity.moves_mut();
        moves.delivered.insert((key.subscriber, track));
        moves.tracks.insert(
            key,
            TrackMove::Handed {
                subscriber,
                ssrc,
                boundary: boundary.ext_seq as u16,
            },
        );
    }
    took
}

impl ChannelGraph {
    pub(super) fn hand_off_departing_publisher(&mut self, channel: &str, publisher: &SessionKey) {
        let Some(entry) = self.channels.get_mut(channel) else {
            return;
        };
        if !entry.tracking.egress_continuity.moving() {
            return;
        }
        let (Some(handle), Some(session)) = (
            entry.sessions.handle_for_key(publisher),
            entry.sessions.get(publisher),
        ) else {
            return;
        };
        let continuity = &mut entry.tracking.egress_continuity;
        continuity.moves_mut().departed.insert(handle);
        hand_off_handing(
            continuity,
            |ssrc| layer_quality(session, ssrc),
            |key| key.publisher == handle,
        );
    }

    pub fn moving_subscriber(&self, channel: &str, conn: &str) -> Option<SessionKey> {
        let entry = self.channels.get(channel)?;
        let departing = entry
            .tracking
            .egress_continuity
            .moves()
            .map(|moves| &moves.departing);
        entry
            .sessions
            .iter_sessions()
            .find(|session| {
                session.key.session_id.as_ref() == conn
                    && (!entry.remote_publisher(&session.key)
                        || departing.is_some_and(|departing| {
                            entry
                                .sessions
                                .handle_for_key(&session.key)
                                .is_some_and(|handle| departing.contains(&handle))
                        }))
            })
            .map(|session| session.key.clone())
    }

    pub fn moving_wants(&self, channel: &str, subscriber: &SessionKey) -> Vec<LinkWant> {
        self.channels
            .get(channel)
            .map(|entry| entry.subscriber_link_wants(subscriber))
            .unwrap_or_default()
    }

    pub fn move_estimate(
        &mut self,
        channel: &str,
        subscriber: &SessionKey,
        now: Instant,
    ) -> Option<MoveEstimate> {
        let entry = self.channels.get_mut(channel)?;
        let handle = entry.sessions.handle_for_key(subscriber)?;
        let downlink = entry.feedback.downlink.get(&handle)?;
        let downlink_bps = downlink.estimator.target_bps();
        let rtt_ms = downlink.rtt().map_or(0, |rtt| {
            u32::try_from(rtt.as_millis())
                .unwrap_or(u32::MAX)
                .min(LINK_MOVE_SEED_RTT_MS_MAX)
        });
        let session = entry.sessions.get_mut(subscriber)?;
        let uplink_bps = [
            TrackSource::Mic,
            TrackSource::Camera,
            TrackSource::ScreenVideo,
            TrackSource::ScreenAudio,
        ]
        .into_iter()
        .map(|source| session.qos.ingress_bps(source, now))
        .sum();
        Some(MoveEstimate {
            downlink_bps,
            uplink_bps,
            rtt_ms,
        })
    }

    pub fn hold_arriving_video(&mut self, channel: &str, subscriber: &SessionKey) -> bool {
        let Some(entry) = self.channels.get_mut(channel) else {
            return false;
        };
        entry
            .tracking
            .egress_continuity
            .moves_mut()
            .held
            .insert(subscriber.clone());
        true
    }

    pub fn depart_moving_subscriber(&mut self, channel: &str, subscriber: &SessionKey) -> bool {
        let Some(entry) = self.channels.get_mut(channel) else {
            return false;
        };
        let Some(handle) = entry.sessions.handle_for_key(subscriber) else {
            return false;
        };
        entry
            .tracking
            .egress_continuity
            .moves_mut()
            .departing
            .insert(handle);
        true
    }

    pub fn drain_departing_subscriber(&mut self, channel: &str, subscriber: &SessionKey) {
        if let Some(transport) = self
            .channels
            .get_mut(channel)
            .and_then(|entry| entry.sessions.get_mut(subscriber))
            .and_then(|session| session.quic.as_mut())
        {
            transport.drain_after_move();
        }
    }

    pub fn release_moving_subscriber(&mut self, channel: &str, subscriber: &SessionKey) {
        let Some(entry) = self.channels.get_mut(channel) else {
            return;
        };
        if !entry.tracking.egress_continuity.moving() {
            return;
        }
        entry.release_move(subscriber);
    }

    pub fn restore_moving_subscriber(
        &mut self,
        channel: &str,
        subscriber: &SessionKey,
        now: Instant,
    ) -> Vec<RtcpDatagram> {
        let mut keyframes = Vec::new();
        {
            let Some(entry) = self.channels.get_mut(channel) else {
                return Vec::new();
            };
            if !entry.tracking.egress_continuity.moving() {
                return Vec::new();
            }
            let stopped = entry.release_move(subscriber);
            for ssrc in stopped {
                let Some(publisher) = entry.sessions.get_by_ssrc(ssrc) else {
                    continue;
                };
                let Some(handle) = publisher.quic.clone() else {
                    continue;
                };
                let sender_ssrc = publisher.base_ssrc;
                if entry
                    .tracking
                    .egress_continuity
                    .keyframes_mut()
                    .ask(ssrc, now)
                {
                    keyframes.push(AuthorizedKeyframeRelay {
                        handle,
                        sender_ssrc,
                        media_ssrc: ssrc,
                    });
                }
            }
        }
        keyframes
            .into_iter()
            .filter_map(|authorized| {
                match self.prepare_authorized_keyframe_relay(channel, authorized, now) {
                    KeyframeRelayDecision::Deliver(rtcp) => Some(rtcp),
                    _ => None,
                }
            })
            .collect()
    }

    pub fn hand_off_tracks(
        &mut self,
        channel: &str,
        subscriber: &SessionKey,
        tracks: &[u32],
        sink: &UnboundedSender<TrackHandoff>,
    ) -> Vec<u32> {
        let Some(entry) = self.channels.get_mut(channel) else {
            return Vec::new();
        };
        let mut asked = Vec::new();
        for track in tracks {
            let Some((publisher, source, key)) = entry.moving_media_key(subscriber, *track) else {
                if let Some(handoff) = entry.take_parted(subscriber, *track) {
                    let _ = sink.send(handoff);
                    asked.push(*track);
                }
                continue;
            };
            if !entry.subscriber_requests_source(subscriber, &publisher, source) {
                if let Some(handoff) = entry.hand_off_paused(subscriber, *track, key) {
                    let _ = sink.send(handoff);
                    asked.push(*track);
                }
                continue;
            }
            let previous = entry
                .tracking
                .egress_continuity
                .get(&key)
                .and_then(|state| state.last_frame_end());
            let moves = entry.tracking.egress_continuity.moves_mut();
            if moves.tracks.contains_key(&key) || moves.delivered(key.subscriber, *track) {
                continue;
            }
            moves.parted.remove(&(key.subscriber, *track));
            let mut picker = BoundaryPicker::default();
            let mut extended = None;
            let ssrc = previous.map(|(ssrc, sequence, timestamp)| {
                let ext_seq = extend(&mut extended, sequence);
                picker.observe(IngressPacket {
                    ext_seq,
                    timestamp,
                    marker: true,
                });
                ssrc
            });
            picker.ask();
            moves.tracks.insert(
                key,
                TrackMove::Handing {
                    subscriber: subscriber.clone(),
                    track: *track,
                    sink: sink.clone(),
                    ssrc,
                    extended,
                    picker,
                },
            );
            asked.push(*track);
            if moves.departed.contains(&key.publisher)
                && let Some(session) = entry.sessions.get(&publisher)
            {
                hand_off_handing(
                    &mut entry.tracking.egress_continuity,
                    |ssrc| layer_quality(session, ssrc),
                    |handing| *handing == key,
                );
            }
        }
        entry.tracking.egress_continuity.settle_moves();
        asked
    }

    pub fn take_remaining_handoffs(
        &mut self,
        channel: &str,
        subscriber: &SessionKey,
        now: Instant,
    ) -> Vec<TrackHandoff> {
        let tracks = self.moving_video_tracks(channel, subscriber);
        let mut handed = self.hand_off_tracks_now(channel, subscriber, &tracks);
        let Some(entry) = self.channels.get_mut(channel) else {
            return handed;
        };
        let Some(handle) = entry.sessions.handle_for_key(subscriber) else {
            return handed;
        };
        if entry.tracking.egress_continuity.moving() {
            let moves = entry.tracking.egress_continuity.moves_mut();
            moves.forget_parted_before(now);
            handed.extend(moves.take_all_parted(handle));
            entry.tracking.egress_continuity.settle_moves();
        }
        handed.sort_unstable_by_key(|handoff| handoff.track);
        handed
    }

    pub fn hand_off_tracks_now(
        &mut self,
        channel: &str,
        subscriber: &SessionKey,
        tracks: &[u32],
    ) -> Vec<TrackHandoff> {
        let Some(entry) = self.channels.get_mut(channel) else {
            return Vec::new();
        };
        let mut handed = Vec::new();
        for track in tracks {
            let Some((publisher, _, key)) = entry.moving_media_key(subscriber, *track) else {
                handed.extend(entry.take_parted(subscriber, *track));
                continue;
            };
            if entry
                .tracking
                .egress_continuity
                .moves()
                .is_some_and(|moves| moves.delivered(key.subscriber, *track))
            {
                continue;
            }
            let Some(publisher) = entry.sessions.get(&publisher) else {
                continue;
            };
            let layer_for = |ssrc: u32| layer_quality(publisher, ssrc);
            let Some((boundary, mapping)) = entry.tracking.egress_continuity.hand_off_now(
                key,
                &subscriber.session_id,
                layer_for,
            ) else {
                continue;
            };
            let ssrc = entry
                .tracking
                .egress_continuity
                .get(&key)
                .map(|continuity| continuity.current.ingress_ssrc)
                .unwrap_or_default();
            let moves = entry.tracking.egress_continuity.moves_mut();
            moves.parted.remove(&(key.subscriber, *track));
            moves.delivered.insert((key.subscriber, *track));
            moves.tracks.insert(
                key,
                TrackMove::Handed {
                    subscriber: subscriber.clone(),
                    ssrc,
                    boundary: boundary.ext_seq as u16,
                },
            );
            handed.push(TrackHandoff {
                subscriber: subscriber.clone(),
                track: *track,
                boundary,
                mapping,
            });
        }
        handed
    }

    pub fn takeover_awaits_packet(
        &self,
        channel: &str,
        subscriber: &SessionKey,
        takeover: &TrackTakeover,
        now: Instant,
    ) -> bool {
        if takeover.forced {
            return false;
        }
        let Some(entry) = self.channels.get(channel) else {
            return false;
        };
        let Some((publisher_key, source, _)) = entry.moving_media_key(subscriber, takeover.track)
        else {
            return false;
        };
        let Some(publisher) = entry.sessions.get(&publisher_key) else {
            return false;
        };
        takeover_layer(publisher, source, takeover.mapping.layer).is_some_and(|(ssrc, _)| {
            !entry
                .feedback
                .ingress_reception
                .get(&ssrc)
                .is_some_and(|reception| reception.is_active(now, TAKEOVER_RECEPTION_GRACE))
        })
    }

    pub fn takeover_awaits_bound_publisher(
        &self,
        channel: &str,
        subscriber: &SessionKey,
        takeover: &TrackTakeover,
        now: Instant,
    ) -> bool {
        self.takeover_awaits_packet(channel, subscriber, takeover, now)
            && self
                .channels
                .get(channel)
                .and_then(|entry| {
                    let (publisher, _, _) = entry.moving_media_key(subscriber, takeover.track)?;
                    entry.sessions.get(&publisher)?.quic_bound_at
                })
                .is_some_and(|bound_at| {
                    now.saturating_duration_since(bound_at) < TAKEOVER_RECEPTION_GRACE
                })
    }

    pub fn takeover_awaits_sink(&self, channel: &str, subscriber: &SessionKey, track: u32) -> bool {
        let Some(entry) = self.channels.get(channel) else {
            return false;
        };
        let Some(publisher) = entry.sessions.get_by_ssrc(track) else {
            return false;
        };
        publisher.key != *subscriber
            && publisher
                .source_for_ssrc(track)
                .is_some_and(TrackSource::is_video)
            && entry.sessions.handle_for_key(subscriber).is_some()
            && entry
                .current_sink_wants(&publisher.key, subscriber)
                .is_none()
    }

    pub fn take_over_tracks(
        &mut self,
        channel: &str,
        subscriber: &SessionKey,
        takeovers: &[TrackTakeover],
        now: Instant,
    ) -> TakenTracks {
        let mut taken = TakenTracks::default();
        let mut keyframes = Vec::new();
        {
            let Some(entry) = self.channels.get_mut(channel) else {
                return taken;
            };
            for takeover in takeovers {
                match entry.take_over(subscriber, takeover, now) {
                    Some((switch, rtcp, keyframe)) => {
                        taken.switches.push(switch);
                        taken.rtcp.extend(rtcp);
                        keyframes.extend(keyframe);
                    }
                    None => entry.keep_unapplied_takeover(subscriber, takeover, now),
                }
            }
        }
        for authorized in keyframes {
            if let KeyframeRelayDecision::Deliver(rtcp) =
                self.prepare_authorized_keyframe_relay(channel, authorized, now)
            {
                taken.rtcp.push(rtcp);
            }
        }
        taken
    }

    pub fn keep_landed_takeover(
        &mut self,
        channel: &str,
        subscriber: &SessionKey,
        takeover: &TrackTakeover,
        now: Instant,
    ) {
        if let Some(entry) = self.channels.get_mut(channel) {
            entry.keep_unapplied_takeover(subscriber, takeover, now);
        }
    }

    pub fn moving_video_tracks(&self, channel: &str, subscriber: &SessionKey) -> Vec<u32> {
        let Some(entry) = self.channels.get(channel) else {
            return Vec::new();
        };
        let mut tracks = BTreeSet::new();
        for (publisher, subscribers) in &entry.sinks.wants {
            if !subscribers.contains_key(subscriber) {
                continue;
            }
            let Some(session) = entry.sessions.get(publisher) else {
                continue;
            };
            for source in [TrackSource::Camera, TrackSource::ScreenVideo] {
                if entry.subscriber_wants_source(subscriber, publisher, source)
                    && let Some(ssrc) = session.egress_ssrc_for(source)
                {
                    tracks.insert(ssrc);
                }
            }
        }
        tracks.into_iter().collect()
    }
}
