// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::collections::hash_map::Entry;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::link::room::{
    EgressMapping, IngressBoundary, LINK_PRE_BOUNDARY_RUN_MAX,
};
use fluxer_voice_protocol::video_rtp::codec::VideoRtpCodec;

use crate::sfu::session_table::SessionHandle;

use super::egress_sequence_map::{
    SEQUENCE_SEGMENTS_MAX, SERIAL_HALF, SequenceSegments, Slot, serial_after, serial_at_or_after,
};
use super::layer_switch::{PublisherMediaHandleKey, SessionMediaKey};
use super::move_handoff::{MoveStep, TrackMoves, TrackStep, UnappliedTakeover};
use super::{IngestMeta, ResendLedger};
use crate::migrate::continuity::KeyframeCoalescer;
use fluxer_voice_protocol::rtp::reception::RTP_VIDEO_CLOCK_RATE_HZ;
use fluxer_voice_protocol::video_inspect::temporal::{
    Layering, TemporalReach, packet_layering, packet_temporal_switch_up,
};

const VIDEO_TIMESTAMP_STEP_DEFAULT: u32 = 3_000;
const THINNED_FRAMES_MAX: usize = 8;

const _: () = assert!(SEQUENCE_SEGMENTS_MAX > 1);

#[derive(Clone)]
pub struct EgressContinuity {
    egress_ssrc: u32,
    pub(super) current: ContinuityMapping,
    segments: SequenceSegments,
    newest: IngressPacket,
    last_sequence: u16,
    last_timestamp: u32,
    timestamp_step: u32,
    thinning: Option<u8>,
    selection: Vec<(u32, u8)>,
    forwarding: Option<u8>,
    thinned_frames: Vec<u32>,
    resends: ResendLedger,
    handed: bool,
}

#[derive(Clone, Copy)]
pub(super) struct ContinuityMapping {
    pub(super) ingress_ssrc: u32,
    pub(super) timestamp_offset: u32,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct IngressPacket {
    sequence: u16,
    timestamp: u32,
    marker: bool,
}

impl IngressPacket {
    fn of(meta: &IngestMeta) -> Self {
        Self {
            sequence: meta.sequence,
            timestamp: meta.timestamp,
            marker: meta.marker,
        }
    }

    fn before(meta: &IngestMeta) -> Self {
        Self {
            sequence: meta.sequence.wrapping_sub(1),
            timestamp: meta.timestamp.wrapping_sub(1),
            marker: true,
        }
    }
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) struct EgressSequenceMap {
    segments: SequenceSegments,
}

impl EgressSequenceMap {
    pub(super) fn ingress_sequence(&self, egress_sequence: u16) -> Option<u16> {
        self.segments.ingress_sequence(egress_sequence)
    }
}

#[derive(Default)]
pub(super) struct EgressContinuities {
    by_publisher: HashMap<PublisherMediaHandleKey, PublisherContinuities>,
    moves: Option<Box<TrackMoves>>,
    unapplied: HashMap<SessionHandle, HashMap<u32, UnappliedTakeover>>,
    keyframes: KeyframeCoalescer,
}

#[derive(Default)]
struct PublisherContinuities {
    subscribers: HashMap<SessionHandle, EgressContinuity>,
    thinning: usize,
}

impl PublisherContinuities {
    fn forget(&mut self, continuity: &EgressContinuity) {
        if continuity.thinning.is_some() {
            self.thinning -= 1;
        }
    }
}

impl EgressContinuities {
    pub(super) fn get(&self, key: &SessionMediaKey) -> Option<&EgressContinuity> {
        self.by_publisher
            .get(&key.publisher_media())?
            .subscribers
            .get(&key.subscriber)
    }

    pub(super) fn get_mut(&mut self, key: &SessionMediaKey) -> Option<&mut EgressContinuity> {
        self.by_publisher
            .get_mut(&key.publisher_media())?
            .subscribers
            .get_mut(&key.subscriber)
    }

    pub(super) fn get_or_start(
        &mut self,
        key: SessionMediaKey,
        egress_ssrc: u32,
        meta: &IngestMeta,
    ) -> &mut EgressContinuity {
        let Self {
            by_publisher,
            unapplied,
            ..
        } = self;
        let group = by_publisher.entry(key.publisher_media()).or_default();
        match group.subscribers.entry(key.subscriber) {
            Entry::Occupied(occupied) => occupied.into_mut(),
            Entry::Vacant(vacant) => {
                let now = crate::clock::now();
                let resumed = take_unapplied(unapplied, key.subscriber, egress_ssrc)
                    .filter(|unapplied| unapplied.fresh(egress_ssrc, now));
                let continuity = resumed.map_or_else(
                    || EgressContinuity::new(egress_ssrc, meta),
                    |resumed| resumed.resumed(now),
                );
                assert!(continuity.thinning.is_none());
                vacant.insert(continuity)
            }
        }
    }

    pub(super) fn keep_unapplied(&mut self, subscriber: SessionHandle, kept: UnappliedTakeover) {
        keep_unapplied(&mut self.unapplied, subscriber, kept);
    }

    pub(super) fn forget_unapplied(&mut self, subscriber: SessionHandle) {
        self.unapplied.remove(&subscriber);
    }

    pub(super) fn replace(&mut self, key: SessionMediaKey, continuity: EgressContinuity) {
        assert!(continuity.thinning.is_none());
        self.remove(&key);
        take_unapplied(&mut self.unapplied, key.subscriber, continuity.egress_ssrc);
        let group = self.by_publisher.entry(key.publisher_media()).or_default();
        group.subscribers.insert(key.subscriber, continuity);
    }

    #[inline]
    pub(super) fn moving(&self) -> bool {
        self.moves.is_some()
    }

    pub(super) fn moves_mut(&mut self) -> &mut TrackMoves {
        self.moves.get_or_insert_with(Box::default)
    }

    pub(super) fn moves(&self) -> Option<&TrackMoves> {
        self.moves.as_deref()
    }

    pub(super) fn keyframes_mut(&mut self) -> &mut KeyframeCoalescer {
        &mut self.keyframes
    }

    pub(super) fn settle_moves(&mut self) {
        if let Some(moves) = self.moves.as_deref_mut() {
            moves.forget_parted_before(crate::clock::now());
        }
        if self.moves.as_deref().is_some_and(TrackMoves::is_empty) {
            self.moves = None;
        }
    }

    pub(super) fn admits_move(&mut self, step: MoveStep<'_>) -> bool {
        let Self {
            by_publisher,
            moves,
            unapplied,
            ..
        } = self;
        let Some(moves) = moves.as_deref_mut() else {
            return true;
        };
        match moves.step(&step) {
            TrackStep::Forward => true,
            TrackStep::Drop => false,
            TrackStep::HandOff => {
                let now = crate::clock::now();
                let current = by_publisher
                    .get(&step.key.publisher_media())
                    .and_then(|group| group.subscribers.get(&step.key.subscriber))
                    .cloned()
                    .or_else(|| {
                        unapplied
                            .get(&step.key.subscriber)
                            .and_then(|tracks| tracks.get(&step.egress_ssrc))
                            .filter(|unapplied| unapplied.fresh(step.egress_ssrc, now))
                            .map(|unapplied| unapplied.resumed(now))
                    })
                    .unwrap_or_else(|| EgressContinuity::new(step.egress_ssrc, step.meta));
                let mapping = current.handoff(step.meta, &step.subscriber.session_id, step.layer);
                moves.handed_off(step.key, step.meta, mapping);
                false
            }
        }
    }

    pub(super) fn hand_off_now(
        &mut self,
        key: SessionMediaKey,
        subscriber: &str,
        layer_for: impl Fn(u32) -> u8,
    ) -> Option<(IngressBoundary, EgressMapping)> {
        let continuity = self.get(&key)?;
        let boundary = continuity.next_ingress();
        let mapping = continuity.handoff(
            &boundary,
            subscriber,
            layer_for(continuity.current.ingress_ssrc),
        );
        Some((
            IngressBoundary {
                ext_seq: u64::from(boundary.sequence),
                rtp_timestamp: boundary.timestamp,
            },
            mapping,
        ))
    }

    pub(super) fn remove(&mut self, key: &SessionMediaKey) -> Option<EgressContinuity> {
        let publisher = key.publisher_media();
        let group = self.by_publisher.get_mut(&publisher)?;
        let removed = group.subscribers.remove(&key.subscriber);
        if let Some(continuity) = &removed {
            group.forget(continuity);
        }
        if group.subscribers.is_empty() {
            assert_eq!(group.thinning, 0);
            self.by_publisher.remove(&publisher);
        }
        removed
    }

    pub(super) fn retain_publishers(&mut self, keep: impl Fn(PublisherMediaHandleKey) -> bool) {
        self.by_publisher.retain(|publisher, _| keep(*publisher));
    }

    pub(super) fn expire_unapplied(&mut self, now: Instant, live: impl Fn(SessionHandle) -> bool) {
        self.unapplied.retain(|subscriber, tracks| {
            tracks.retain(|_, unapplied| unapplied.alive(now));
            !tracks.is_empty() && live(*subscriber)
        });
    }

    pub(super) fn publisher_thinning(&self, publisher: PublisherMediaHandleKey) -> bool {
        self.by_publisher
            .get(&publisher)
            .is_some_and(|group| group.thinning > 0)
    }

    pub(super) fn set_publisher_thinning(
        &mut self,
        publisher: PublisherMediaHandleKey,
        target_for: impl Fn(u32) -> Option<u8>,
    ) -> bool {
        let Some(group) = self.by_publisher.get_mut(&publisher) else {
            return false;
        };
        let mut engaged = false;
        let mut thinning = 0;
        for continuity in group.subscribers.values_mut() {
            let target = target_for(continuity.current.ingress_ssrc);
            engaged |= target.is_some() && continuity.thinning != target;
            continuity.set_thinning(target);
            thinning += usize::from(target.is_some());
        }
        group.thinning = thinning;
        engaged
    }

    pub(super) fn set_selection(&mut self, key: &SessionMediaKey, selection: &[(u32, u8)]) {
        if let Some(continuity) = self.get_mut(key) {
            continuity.set_selection(selection);
        }
    }
}

fn take_unapplied(
    unapplied: &mut HashMap<SessionHandle, HashMap<u32, UnappliedTakeover>>,
    subscriber: SessionHandle,
    egress_ssrc: u32,
) -> Option<UnappliedTakeover> {
    let tracks = unapplied.get_mut(&subscriber)?;
    let taken = tracks.remove(&egress_ssrc);
    if tracks.is_empty() {
        unapplied.remove(&subscriber);
    }
    taken
}

fn keep_unapplied(
    unapplied: &mut HashMap<SessionHandle, HashMap<u32, UnappliedTakeover>>,
    subscriber: SessionHandle,
    kept: UnappliedTakeover,
) {
    let now = crate::clock::now();
    let tracks = unapplied.entry(subscriber).or_default();
    tracks.retain(|_, unapplied| unapplied.alive(now));
    match tracks.entry(kept.continuity.egress_ssrc) {
        Entry::Occupied(mut held) => {
            if !serial_after(
                held.get().continuity.last_sequence,
                kept.continuity.last_sequence,
            ) {
                held.insert(kept);
            }
        }
        Entry::Vacant(vacant) => {
            vacant.insert(kept);
        }
    }
}

fn temporal_rank(temporal_id: Option<u8>) -> u16 {
    temporal_id.map_or(u16::MAX, u16::from)
}

fn timestamp_after(value: u32, reference: u32) -> bool {
    let forward = value.wrapping_sub(reference);
    forward != 0 && forward < 1 << 31
}

impl EgressContinuity {
    pub(super) fn new(egress_ssrc: u32, meta: &IngestMeta) -> Self {
        Self {
            egress_ssrc,
            current: ContinuityMapping {
                ingress_ssrc: meta.ssrc,
                timestamp_offset: 0,
            },
            segments: SequenceSegments::new(meta.sequence, 0, false),
            newest: IngressPacket::before(meta),
            last_sequence: meta.sequence,
            last_timestamp: meta.timestamp,
            timestamp_step: VIDEO_TIMESTAMP_STEP_DEFAULT,
            thinning: None,
            selection: Vec::new(),
            forwarding: None,
            thinned_frames: Vec::new(),
            resends: ResendLedger::default(),
            handed: false,
        }
    }

    pub fn handoff(&self, boundary: &IngestMeta, subscriber: &str, layer: u8) -> EgressMapping {
        let mut ahead = self.clone();
        let (egress_sequence, timestamp_offset, run) = match ahead.rewrite(boundary) {
            Some((_, sequence, _)) => (
                sequence,
                ahead.current.timestamp_offset,
                ahead
                    .segments
                    .run_before(boundary.sequence)
                    .min(LINK_PRE_BOUNDARY_RUN_MAX),
            ),
            None => (
                self.last_sequence.wrapping_add(1),
                self.current.timestamp_offset,
                0,
            ),
        };
        EgressMapping {
            subscriber: subscriber.to_owned(),
            egress_ssrc: self.egress_ssrc,
            seq_offset: egress_sequence.wrapping_sub(boundary.sequence),
            timestamp_offset,
            last_egress_seq: self.last_sequence,
            last_egress_timestamp: self.last_timestamp,
            layer,
            pre_boundary_run: Some(run),
        }
    }

    pub fn taken_over(mapping: &EgressMapping, boundary: &IngestMeta) -> Self {
        let run = mapping
            .pre_boundary_run
            .unwrap_or(0)
            .min(LINK_PRE_BOUNDARY_RUN_MAX);
        let mapped_from = boundary.sequence.wrapping_sub(run);
        Self {
            egress_ssrc: mapping.egress_ssrc,
            current: ContinuityMapping {
                ingress_ssrc: boundary.ssrc,
                timestamp_offset: mapping.timestamp_offset,
            },
            segments: SequenceSegments::new(mapped_from, mapping.seq_offset, true),
            newest: IngressPacket::before(boundary),
            last_sequence: mapping.last_egress_seq,
            last_timestamp: mapping.last_egress_timestamp,
            timestamp_step: VIDEO_TIMESTAMP_STEP_DEFAULT,
            thinning: None,
            selection: Vec::new(),
            forwarding: None,
            thinned_frames: Vec::new(),
            resends: ResendLedger::default(),
            handed: true,
        }
    }

    pub fn continued(mapping: &EgressMapping, boundary: &IngestMeta) -> Self {
        let source_last = boundary
            .sequence
            .wrapping_add(mapping.seq_offset)
            .wrapping_sub(1);
        let source_last_timestamp = boundary.timestamp.wrapping_add(mapping.timestamp_offset);
        Self {
            egress_ssrc: mapping.egress_ssrc,
            current: ContinuityMapping {
                ingress_ssrc: 0,
                timestamp_offset: mapping.timestamp_offset,
            },
            segments: SequenceSegments::new(0, mapping.seq_offset, false),
            newest: IngressPacket {
                sequence: 0,
                timestamp: 0,
                marker: true,
            },
            last_sequence: if serial_after(source_last, mapping.last_egress_seq) {
                source_last
            } else {
                mapping.last_egress_seq
            },
            last_timestamp: if timestamp_after(source_last_timestamp, mapping.last_egress_timestamp)
            {
                source_last_timestamp
            } else {
                mapping.last_egress_timestamp
            },
            timestamp_step: VIDEO_TIMESTAMP_STEP_DEFAULT,
            thinning: None,
            selection: Vec::new(),
            forwarding: None,
            thinned_frames: Vec::new(),
            resends: ResendLedger::default(),
            handed: true,
        }
    }

    pub(super) fn egress_ssrc(&self) -> u32 {
        self.egress_ssrc
    }

    pub(super) fn resumed(&self) -> Self {
        Self {
            egress_ssrc: self.egress_ssrc,
            current: ContinuityMapping {
                ingress_ssrc: 0,
                timestamp_offset: self.current.timestamp_offset,
            },
            segments: SequenceSegments::new(0, 0, false),
            newest: IngressPacket {
                sequence: 0,
                timestamp: 0,
                marker: true,
            },
            last_sequence: self.last_sequence,
            last_timestamp: self.last_timestamp,
            timestamp_step: self.timestamp_step,
            thinning: None,
            selection: Vec::new(),
            forwarding: None,
            thinned_frames: Vec::new(),
            resends: ResendLedger::default(),
            handed: self.handed,
        }
    }

    pub(super) fn handed(&self) -> bool {
        self.handed
    }

    pub(super) fn resumed_after(mut self, paused: Duration) -> Self {
        let ticks = paused.as_micros() * u128::from(RTP_VIDEO_CLOCK_RATE_HZ) / 1_000_000;
        self.last_timestamp = self.last_timestamp.wrapping_add(ticks as u32);
        self
    }

    pub(super) fn last_egress_sequence(&self) -> u16 {
        self.last_sequence
    }

    fn next_ingress(&self) -> IngestMeta {
        IngestMeta {
            payload_type: 0,
            sequence: self.newest.sequence.wrapping_add(1),
            timestamp: self.newest.timestamp,
            ssrc: self.current.ingress_ssrc,
            marker: false,
            csrcs: fluxer_voice_protocol::rtp::packet::RtpCsrcs::default(),
            header_extension: None,
            keyframe: false,
            keyframe_start: false,
        }
    }

    pub(super) fn last_frame_end(&self) -> Option<(u32, u16, u32)> {
        let newest = self.newest;
        (newest.marker
            && self.forwarded_ingress_sequence(self.last_sequence) == Some(newest.sequence)
            && newest.timestamp.wrapping_add(self.current.timestamp_offset) == self.last_timestamp)
            .then_some((self.current.ingress_ssrc, newest.sequence, newest.timestamp))
    }

    pub(super) fn last_egress_timestamp(&self) -> u32 {
        self.last_timestamp
    }

    pub(super) fn forwarded_ingress_sequence(&self, egress_sequence: u16) -> Option<u16> {
        let ingress = self.segments.segment_ingress(egress_sequence)?;
        serial_at_or_after(self.newest.sequence, ingress).then_some(ingress)
    }

    pub(super) fn reproduces(&self, meta: &IngestMeta, egress_sequence: u16) -> bool {
        let timestamp = meta.timestamp.wrapping_add(self.current.timestamp_offset);
        meta.ssrc == self.current.ingress_ssrc
            && self.segments.slot(meta.sequence) == Slot::Egress(egress_sequence)
            && self.last_timestamp.wrapping_sub(timestamp) < 1 << 31
    }

    pub(super) fn admits_resend(
        &self,
        egress_sequence: u16,
        now: Instant,
        round_trip: Option<Duration>,
    ) -> bool {
        self.resends.admits(egress_sequence, now, round_trip)
    }

    pub(super) fn record_resend(&mut self, egress_sequence: u16, now: Instant) {
        self.resends.record(egress_sequence, now);
    }

    pub(super) fn sequence_map(&self) -> EgressSequenceMap {
        EgressSequenceMap {
            segments: self.segments.clone(),
        }
    }

    fn set_thinning(&mut self, target_temporal_id: Option<u8>) {
        self.thinning = target_temporal_id;
    }

    fn set_selection(&mut self, selection: &[(u32, u8)]) {
        if self.selection != selection {
            self.selection = selection.to_vec();
        }
    }

    pub(super) fn wanted_temporal_id(&self) -> Option<u8> {
        let selected = self
            .selection
            .iter()
            .find(|(ssrc, _)| *ssrc == self.current.ingress_ssrc)
            .map(|(_, temporal_id)| *temporal_id);
        match (self.thinning, selected) {
            (Some(thinning), Some(selected)) => Some(thinning.min(selected)),
            (thinning, selected) => thinning.or(selected),
        }
    }

    pub(super) fn thins(
        &mut self,
        meta: &IngestMeta,
        codec: VideoRtpCodec,
        payload: &[u8],
    ) -> bool {
        if meta.ssrc != self.current.ingress_ssrc {
            return false;
        }
        self.close_unterminated_run(meta);
        if self.thinned_frames.contains(&meta.timestamp) {
            return self.drop_sequence(meta);
        }
        let wanted = self.wanted_temporal_id();
        if wanted.is_none() && self.forwarding.is_none() {
            return false;
        }
        if meta.keyframe {
            self.forwarding = wanted;
            return false;
        }
        if !self.starts_next_frame(meta) {
            return false;
        }
        let drop = match packet_layering(codec, payload) {
            Layering::TemporalId(temporal_id) => {
                self.follow_temporal_target(wanted, codec, payload);
                temporal_rank(Some(temporal_id)) > temporal_rank(self.forwarding)
            }
            Layering::ReferenceIdc(reference_idc) => {
                self.forwarding = wanted;
                wanted.is_some() && reference_idc == 0
            }
            Layering::Unknown => false,
        };
        if !drop {
            return false;
        }
        if self.thinned_frames.len() >= THINNED_FRAMES_MAX {
            self.thinned_frames.remove(0);
        }
        self.thinned_frames.push(meta.timestamp);
        self.drop_sequence(meta)
    }

    fn follow_temporal_target(&mut self, wanted: Option<u8>, codec: VideoRtpCodec, payload: &[u8]) {
        let forwarding = temporal_rank(self.forwarding);
        let target = temporal_rank(wanted);
        if target <= forwarding {
            self.forwarding = wanted;
            return;
        }
        let Some(switch) = packet_temporal_switch_up(codec, payload) else {
            return;
        };
        if temporal_rank(Some(switch.requires)) > forwarding {
            return;
        }
        let reached = match switch.reaches {
            TemporalReach::All => wanted,
            TemporalReach::Layer(temporal_id) => Some(temporal_id),
        };
        let reached_rank = temporal_rank(reached);
        if reached_rank > forwarding && reached_rank <= target {
            self.forwarding = reached;
        }
    }

    fn starts_next_frame(&self, meta: &IngestMeta) -> bool {
        meta.sequence == self.newest.sequence.wrapping_add(1)
            && meta.timestamp != self.newest.timestamp
    }

    fn close_unterminated_run(&mut self, meta: &IngestMeta) {
        let newest = self.newest;
        if newest.marker
            || meta.timestamp == newest.timestamp
            || !serial_after(meta.sequence, newest.sequence.wrapping_add(1))
            || !self.thinned_frames.contains(&newest.timestamp)
        {
            return;
        }
        let tail = newest.sequence.wrapping_add(1);
        self.segments.advance(newest.sequence, tail);
        self.segments.absorb_through(tail);
        self.newest = IngressPacket {
            sequence: tail,
            timestamp: newest.timestamp,
            marker: true,
        };
    }

    fn drop_sequence(&mut self, meta: &IngestMeta) -> bool {
        let sequence = meta.sequence;
        if !serial_after(sequence, self.newest.sequence) {
            return !matches!(self.segments.slot(sequence), Slot::Egress(_));
        }
        self.segments.drop_packet(
            self.newest.sequence,
            sequence,
            self.newest.timestamp == meta.timestamp,
        );
        self.newest = IngressPacket::of(meta);
        true
    }

    pub(super) fn resume_at(&mut self, meta: &IngestMeta) {
        if meta.ssrc != self.current.ingress_ssrc
            || !serial_after(meta.sequence, self.newest.sequence)
        {
            return;
        }
        self.segments
            .skip(self.newest.sequence.wrapping_add(1), meta.sequence);
        self.newest = IngressPacket::before(meta);
    }

    pub(super) fn rewrite(&mut self, meta: &IngestMeta) -> Option<(u32, u16, u32)> {
        if self.current.ingress_ssrc != meta.ssrc {
            self.current.ingress_ssrc = meta.ssrc;
            let sequence_offset = self
                .last_sequence
                .wrapping_add(1)
                .wrapping_sub(meta.sequence);
            let next_timestamp = self.last_timestamp.wrapping_add(self.timestamp_step.max(1));
            self.current.timestamp_offset = next_timestamp.wrapping_sub(meta.timestamp);
            self.segments.restart(meta.sequence, sequence_offset);
            self.newest = IngressPacket::before(meta);
            self.thinned_frames.clear();
            self.forwarding = None;
        }
        self.close_unterminated_run(meta);
        let ahead = serial_after(meta.sequence, self.newest.sequence);
        if ahead {
            self.segments.advance(self.newest.sequence, meta.sequence);
        }
        let Slot::Egress(sequence) = self.segments.slot(meta.sequence) else {
            return None;
        };
        if ahead {
            self.newest = IngressPacket::of(meta);
        }
        let timestamp = meta.timestamp.wrapping_add(self.current.timestamp_offset);
        let sequence_advance = sequence.wrapping_sub(self.last_sequence);
        let advances = sequence_advance != 0 && sequence_advance < SERIAL_HALF;
        if advances && timestamp != self.last_timestamp {
            let step = timestamp.wrapping_sub(self.last_timestamp);
            if step < (1 << 31) {
                self.timestamp_step = step.max(1);
            }
        }
        if advances {
            self.last_sequence = sequence;
            self.last_timestamp = timestamp;
        }
        Some((self.egress_ssrc, sequence, timestamp))
    }
}
