// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::sync::Arc;
use std::time::Instant;

use bytes::BufMut;
use fluxer_voice_protocol::media_contract::VOICE_KEYFRAME_STREAM_PACKETS_MAX;
use fluxer_voice_protocol::quic::framing::{
    KeyframeStreamHeader, encode_keyframe_header, varint_len, write_varint,
};

use crate::sfu::forward::egress::EgressPayload;
use crate::sfu::forward::rtp_header::EgressRtpHeader;
use crate::sfu::media_write_epoch::{PublisherSinkEpoch, SinkMediaEpoch};
use crate::sfu::metrics::{
    KEYFRAME_OVERLOAD_REASONS, KEYFRAME_STREAM_DROP_REASONS, KeyframeOverloadReason,
    KeyframeStreamDropReason, QUIC_MEDIA_DROP_REASONS, QuicMediaDropReason,
};
use crate::sfu::session::{SessionKey, TrackSource};

use super::transport_quic_egress::{EgressRing, lock_egress_ring};
use super::transport_quic_egress_fencing::sink_matches_release;
use super::transport_quic_egress_generation::{SinkGeneration, SinkGenerations};
use super::transport_quic_keyframe_admission::KeyframeAdmissionSettlement;
use super::transport_quic_keyframe_capacity::{
    KeyframeBufferExtendError, KeyframeEgressBuffer, ReliableKeyframeCapacity,
};
use super::{
    KEYFRAME_EGRESS_ASSEMBLY_MAX_AGE, KEYFRAME_EGRESS_BYTES_MAX, KEYFRAME_EGRESS_STREAMS_MAX,
    KEYFRAME_EGRESS_TOTAL_BYTES_MAX, QUIC_EGRESS_QUEUE_DEPTH_MAX,
};

const KEYFRAME_REJECTED_GROUPS_MAX: usize =
    QUIC_EGRESS_QUEUE_DEPTH_MAX + KEYFRAME_EGRESS_STREAMS_MAX;

const _: () = assert!(KEYFRAME_REJECTED_GROUPS_MAX > KEYFRAME_EGRESS_STREAMS_MAX);

pub(super) struct KeyframeAccumulator {
    pub(super) publisher: SessionKey,
    pub(super) publisher_epoch: PublisherSinkEpoch,
    pub(super) sink_media_epoch: SinkMediaEpoch,
    pub(super) receive_epoch: SinkMediaEpoch,
    pub(super) source: TrackSource,
    pub(super) group_id: u32,
    payload_type: u8,
    next_sequence: Option<u16>,
    pub(super) packets: usize,
    pub(super) bytes: usize,
    pub(super) pacing_bps: u32,
    pub(super) keyframe_bps: u32,
    pub(super) sink_generation: SinkGeneration,
    pub(super) stream: KeyframeEgressBuffer,
    pub(super) keyframe_admission: Option<KeyframeAdmissionSettlement>,
    updated_at: Instant,
}

pub(super) struct KeyframePackets {
    pub(super) ssrc: u32,
    pub(super) timestamp: u32,
    pub(super) next_sequence: u16,
    pub(super) count: usize,
}

impl KeyframePackets {
    pub(super) fn contains(&self, ssrc: u32, timestamp: u32, sequence: u16) -> bool {
        let back = usize::from(self.next_sequence.wrapping_sub(sequence));
        self.ssrc == ssrc && self.timestamp == timestamp && (1..=self.count).contains(&back)
    }
}

impl KeyframeAccumulator {
    pub(super) fn packet_range(&self, ssrc: u32) -> KeyframePackets {
        assert!((1..=VOICE_KEYFRAME_STREAM_PACKETS_MAX).contains(&self.packets));
        KeyframePackets {
            ssrc,
            timestamp: self.group_id,
            next_sequence: self
                .next_sequence
                .expect("a completed stream contains a packet"),
            count: self.packets,
        }
    }
}

pub(super) struct KeyframePushOutcome {
    media_drops: [(usize, usize); QUIC_MEDIA_DROP_REASONS],
    overload_events: [usize; KEYFRAME_OVERLOAD_REASONS],
    stream_drop_events: [usize; KEYFRAME_STREAM_DROP_REASONS],
    pub(super) close_for_overload: bool,
    pub(super) ready: Option<KeyframeAccumulator>,
}

impl KeyframePushOutcome {
    fn empty() -> Self {
        Self {
            media_drops: [(0, 0); QUIC_MEDIA_DROP_REASONS],
            overload_events: [0; KEYFRAME_OVERLOAD_REASONS],
            stream_drop_events: [0; KEYFRAME_STREAM_DROP_REASONS],
            close_for_overload: false,
            ready: None,
        }
    }

    fn record_drop(&mut self, reason: QuicMediaDropReason, packets: usize, bytes: usize) {
        let (dropped_packets, dropped_bytes) = &mut self.media_drops[reason.slot()];
        *dropped_packets = dropped_packets
            .checked_add(packets)
            .expect("bounded keyframe drop count fits usize");
        *dropped_bytes = dropped_bytes
            .checked_add(bytes)
            .expect("bounded keyframe drop bytes fit usize");
    }

    pub(super) fn media_drops(
        &self,
    ) -> impl Iterator<Item = (QuicMediaDropReason, usize, usize)> + '_ {
        QuicMediaDropReason::ALL
            .into_iter()
            .map(|reason| {
                let (packets, bytes) = self.media_drops[reason.slot()];
                (reason, packets, bytes)
            })
            .filter(|(_, packets, _)| *packets > 0)
    }

    fn record_overload(&mut self, reason: KeyframeOverloadReason) {
        let events = &mut self.overload_events[reason.slot()];
        *events = events
            .checked_add(1)
            .expect("bounded keyframe overload count fits usize");
    }

    pub(super) fn overloads(&self) -> impl Iterator<Item = (KeyframeOverloadReason, usize)> + '_ {
        KeyframeOverloadReason::ALL
            .into_iter()
            .map(|reason| (reason, self.overload_events[reason.slot()]))
            .filter(|(_, events)| *events > 0)
    }

    fn record_stream_drop(&mut self, reason: KeyframeStreamDropReason) {
        let events = &mut self.stream_drop_events[reason.slot()];
        *events = events
            .checked_add(1)
            .expect("bounded keyframe stream drop count fits usize");
    }

    pub(super) fn stream_drops(
        &self,
    ) -> impl Iterator<Item = (KeyframeStreamDropReason, usize)> + '_ {
        KeyframeStreamDropReason::ALL
            .into_iter()
            .map(|reason| (reason, self.stream_drop_events[reason.slot()]))
            .filter(|(_, events)| *events > 0)
    }

    fn record_accumulator(
        &mut self,
        reason: QuicMediaDropReason,
        accumulator: &KeyframeAccumulator,
    ) {
        self.record_drop(reason, accumulator.packets, accumulator.bytes);
    }
}

pub(super) struct KeyframeAssemblyFragment<'a> {
    pub(super) publisher: &'a SessionKey,
    pub(super) publisher_epoch: &'a PublisherSinkEpoch,
    pub(super) sink_media_epoch: &'a SinkMediaEpoch,
    pub(super) receive_epoch: &'a SinkMediaEpoch,
    pub(super) source: TrackSource,
    pub(super) ssrc: u32,
    pub(super) group_id: u32,
    pub(super) payload_type: u8,
    pub(super) sequence: u16,
    pub(super) sink_generation: SinkGeneration,
    pub(super) header: EgressRtpHeader,
    pub(super) payload: EgressPayload,
    pub(super) marker: bool,
    pub(super) frame_start: bool,
    pub(super) pacing_bps: u32,
    pub(super) keyframe_bps: u32,
    pub(super) keyframe_admission: Option<KeyframeAdmissionSettlement>,
}

impl KeyframeAssemblyFragment<'_> {
    fn rtp_len(&self) -> usize {
        self.header
            .as_slice()
            .len()
            .checked_add(self.payload.len())
            .expect("bounded keyframe RTP length fits usize")
    }
}

struct RejectedKeyframeGroup {
    publisher: SessionKey,
    source: TrackSource,
    group_id: u32,
    rejected_at: Instant,
}

pub(super) struct KeyframeGroupRejection {
    pub(super) publisher: SessionKey,
    pub(super) source: TrackSource,
    pub(super) ssrc: u32,
    pub(super) group_id: u32,
}

fn fragment_is_current(
    generations: &SinkGenerations,
    fragment: &KeyframeAssemblyFragment<'_>,
) -> bool {
    if !fragment.publisher_epoch.is_current() {
        return false;
    }
    if !fragment.sink_media_epoch.is_current() {
        return false;
    }
    if !fragment.receive_epoch.is_current() {
        return false;
    }
    generations.is_current(fragment.sink_generation)
}

fn release_fragment_generation(
    ring: &std::sync::Mutex<EgressRing>,
    fragment: &KeyframeAssemblyFragment<'_>,
) {
    lock_egress_ring(ring).sink_generations.release(
        fragment.publisher,
        fragment.source,
        fragment.sink_generation,
    );
}

fn settle_dropped_fragment(
    ring: &std::sync::Mutex<EgressRing>,
    fragment: &KeyframeAssemblyFragment<'_>,
    release_generation: bool,
) {
    if !release_generation {
        return;
    }
    release_fragment_generation(ring, fragment);
}

fn settle_dropped_accumulator(
    ring: &std::sync::Mutex<EgressRing>,
    accumulator: &KeyframeAccumulator,
) {
    let mut ring = lock_egress_ring(ring);
    ring.sink_generations.release(
        &accumulator.publisher,
        accumulator.source,
        accumulator.sink_generation,
    );
}

fn stream_matches_fragment(
    accumulator: &KeyframeAccumulator,
    fragment: &KeyframeAssemblyFragment<'_>,
) -> bool {
    if accumulator.group_id != fragment.group_id {
        return false;
    }
    if &accumulator.publisher != fragment.publisher {
        return false;
    }
    if accumulator.publisher_epoch != *fragment.publisher_epoch {
        return false;
    }
    if accumulator.sink_media_epoch != *fragment.sink_media_epoch {
        return false;
    }
    if accumulator.receive_epoch != *fragment.receive_epoch {
        return false;
    }
    accumulator.source == fragment.source
}

fn new_keyframe_accumulator(
    capacity: &ReliableKeyframeCapacity,
    fragment: &KeyframeAssemblyFragment<'_>,
    now: Instant,
) -> Result<KeyframeAccumulator, KeyframeBufferExtendError> {
    assert!(fragment.pacing_bps > 0);
    assert!(fragment.keyframe_bps > 0);
    assert!(fragment.keyframe_bps <= fragment.pacing_bps);
    assert!(fragment.ssrc != 0);
    assert!(fragment.frame_start);
    let mut stream = capacity
        .try_acquire_egress()
        .ok_or(KeyframeBufferExtendError::ProcessCapacity)?;
    let header_len = 5usize
        .checked_add(varint_len(u64::from(fragment.group_id)))
        .expect("bounded keyframe header length fits usize");
    stream.try_reserve(header_len)?;
    encode_keyframe_header(
        stream.encoded_mut(),
        &KeyframeStreamHeader {
            ssrc: fragment.ssrc,
            group_id: fragment.group_id,
        },
    );
    assert_eq!(stream.encoded_len(), header_len);
    Ok(KeyframeAccumulator {
        publisher: fragment.publisher.clone(),
        publisher_epoch: fragment.publisher_epoch.clone(),
        sink_media_epoch: fragment.sink_media_epoch.clone(),
        receive_epoch: fragment.receive_epoch.clone(),
        source: fragment.source,
        group_id: fragment.group_id,
        payload_type: fragment.payload_type,
        next_sequence: None,
        packets: 0,
        bytes: 0,
        pacing_bps: fragment.pacing_bps,
        keyframe_bps: fragment.keyframe_bps,
        sink_generation: fragment.sink_generation,
        stream,
        keyframe_admission: None,
        updated_at: now,
    })
}

pub(super) struct KeyframeAssembly {
    capacity: Arc<ReliableKeyframeCapacity>,
    streams: HashMap<u32, KeyframeAccumulator>,
    rejected_groups: HashMap<u32, Vec<RejectedKeyframeGroup>>,
    rejected_group_count: usize,
    total_bytes: usize,
}

pub(super) struct KeyframeSinkRelease<'a> {
    generations: &'a mut SinkGenerations,
    pub(super) publisher: &'a SessionKey,
    pub(super) source: TrackSource,
}

struct AppendKeyframeFragment<'state, 'fragment> {
    ring: &'state std::sync::Mutex<EgressRing>,
    fragment: KeyframeAssemblyFragment<'fragment>,
    inserted: bool,
    outcome: KeyframePushOutcome,
    now: Instant,
}

struct RejectKeyframeStream<'state, 'fragment> {
    ring: &'state std::sync::Mutex<EgressRing>,
    fragment: &'state KeyframeAssemblyFragment<'fragment>,
    inserted: bool,
    reason: QuicMediaDropReason,
    outcome: &'state mut KeyframePushOutcome,
}

impl<'a> KeyframeSinkRelease<'a> {
    pub(super) fn new(
        generations: &'a mut SinkGenerations,
        publisher: &'a SessionKey,
        source: TrackSource,
    ) -> Self {
        Self {
            generations,
            publisher,
            source,
        }
    }
}

impl KeyframeAssembly {
    pub(super) fn new(capacity: Arc<ReliableKeyframeCapacity>) -> Self {
        Self {
            capacity,
            streams: HashMap::with_capacity(KEYFRAME_EGRESS_STREAMS_MAX),
            rejected_groups: HashMap::new(),
            rejected_group_count: 0,
            total_bytes: 0,
        }
    }

    pub(super) fn push(
        &mut self,
        ring: &std::sync::Mutex<EgressRing>,
        fragment: KeyframeAssemblyFragment<'_>,
    ) -> KeyframePushOutcome {
        assert!(fragment.pacing_bps > 0);
        assert!(fragment.keyframe_bps > 0);
        assert!(fragment.ssrc != 0);
        let now = crate::clock::now();
        let mut outcome = KeyframePushOutcome::empty();
        let fragment_current = {
            let ring = lock_egress_ring(ring);
            fragment_is_current(&ring.sink_generations, &fragment)
        };
        if !fragment_current {
            outcome.record_drop(QuicMediaDropReason::EgressStale, 1, fragment.rtp_len());
            settle_dropped_fragment(ring, &fragment, true);
            return outcome;
        }
        if self.rejecting_fragment_group(&fragment) {
            let matching_stream = self
                .streams
                .get(&fragment.ssrc)
                .is_some_and(|accumulator| stream_matches_fragment(accumulator, &fragment));
            if matching_stream {
                let stale = self
                    .remove(fragment.ssrc)
                    .expect("rejected keyframe accumulator remains present");
                outcome.record_accumulator(QuicMediaDropReason::KeyframeGroupRejected, &stale);
                settle_dropped_accumulator(ring, &stale);
            }
            outcome.record_drop(
                QuicMediaDropReason::KeyframeGroupRejected,
                1,
                fragment.rtp_len(),
            );
            settle_dropped_fragment(ring, &fragment, true);
            return outcome;
        }
        self.remove_conflicting_stream(ring, &fragment, &mut outcome);
        if outcome.close_for_overload {
            outcome.record_drop(QuicMediaDropReason::KeyframeOverload, 1, fragment.rtp_len());
            settle_dropped_fragment(ring, &fragment, true);
            return outcome;
        }
        let Some(inserted) = self.ensure_stream(ring, &fragment, &mut outcome, now) else {
            return outcome;
        };
        let total_bytes_next = self
            .total_bytes
            .checked_add(fragment.rtp_len())
            .expect("bounded keyframe assembly bytes fit usize");
        if total_bytes_next > KEYFRAME_EGRESS_TOTAL_BYTES_MAX {
            outcome.record_overload(KeyframeOverloadReason::AssemblyBytes);
            self.reject_stream(RejectKeyframeStream {
                ring,
                fragment: &fragment,
                inserted,
                reason: QuicMediaDropReason::KeyframeOverload,
                outcome: &mut outcome,
            });
            return outcome;
        }
        self.append_fragment(AppendKeyframeFragment {
            ring,
            fragment,
            inserted,
            outcome,
            now,
        })
    }

    fn rejecting_fragment_group(&mut self, fragment: &KeyframeAssemblyFragment<'_>) -> bool {
        let rejected = self
            .rejected_groups
            .get(&fragment.ssrc)
            .is_some_and(|groups| {
                groups.iter().any(|group| {
                    group.group_id == fragment.group_id
                        && &group.publisher == fragment.publisher
                        && group.source == fragment.source
                })
            });
        if rejected && fragment.marker {
            assert!(self.remove_rejected_group(
                fragment.ssrc,
                fragment.publisher,
                fragment.source,
                fragment.group_id,
            ));
        }
        rejected
    }

    fn reject_fragment_group(
        &mut self,
        fragment: &KeyframeAssemblyFragment<'_>,
        outcome: &mut KeyframePushOutcome,
    ) {
        let tracked = self.track_rejected_group(KeyframeGroupRejection {
            publisher: fragment.publisher.clone(),
            source: fragment.source,
            ssrc: fragment.ssrc,
            group_id: fragment.group_id,
        });
        if !tracked {
            outcome.close_for_overload = true;
        }
    }

    pub(super) fn reject_unqueued_group(&mut self, rejection: KeyframeGroupRejection) -> bool {
        self.track_rejected_group(rejection)
    }

    fn track_rejected_group(&mut self, rejection: KeyframeGroupRejection) -> bool {
        let KeyframeGroupRejection {
            publisher,
            source,
            ssrc,
            group_id,
        } = rejection;
        assert!(ssrc != 0);
        let tracked = self.rejected_groups.get(&ssrc).is_some_and(|groups| {
            groups.iter().any(|group| {
                group.group_id == group_id && group.publisher == publisher && group.source == source
            })
        });
        if tracked {
            return true;
        }
        if self.rejected_group_count >= KEYFRAME_REJECTED_GROUPS_MAX {
            return false;
        }
        let group = RejectedKeyframeGroup {
            publisher,
            source,
            group_id,
            rejected_at: crate::clock::now(),
        };
        if let Some(groups) = self.rejected_groups.get_mut(&ssrc) {
            if groups.try_reserve(1).is_err() {
                return false;
            }
            groups.push(group);
        } else {
            if self.rejected_groups.try_reserve(1).is_err() {
                return false;
            }
            let mut groups = Vec::new();
            if groups.try_reserve_exact(1).is_err() {
                return false;
            }
            groups.push(group);
            assert!(self.rejected_groups.insert(ssrc, groups).is_none());
        }
        self.rejected_group_count = self
            .rejected_group_count
            .checked_add(1)
            .expect("bounded rejected keyframe group count fits usize");
        self.assert_rejected_group_count();
        true
    }

    fn remove_rejected_group(
        &mut self,
        ssrc: u32,
        publisher: &SessionKey,
        source: TrackSource,
        group_id: u32,
    ) -> bool {
        let mut empty = false;
        let removed = if let Some(groups) = self.rejected_groups.get_mut(&ssrc) {
            let index = groups.iter().position(|group| {
                group.group_id == group_id
                    && &group.publisher == publisher
                    && group.source == source
            });
            if let Some(index) = index {
                groups.swap_remove(index);
                empty = groups.is_empty();
                true
            } else {
                false
            }
        } else {
            false
        };
        if empty {
            assert!(self.rejected_groups.remove(&ssrc).is_some());
        }
        if removed {
            self.rejected_group_count = self
                .rejected_group_count
                .checked_sub(1)
                .expect("rejected keyframe group count underflow");
            self.assert_rejected_group_count();
        }
        removed
    }

    fn assert_rejected_group_count(&self) {
        assert!(self.rejected_group_count <= KEYFRAME_REJECTED_GROUPS_MAX);
        assert_eq!(
            self.rejected_group_count == 0,
            self.rejected_groups.is_empty()
        );
    }

    fn expire_rejected_groups(&mut self, now: Instant) {
        let mut expired = 0usize;
        self.rejected_groups.retain(|_, groups| {
            groups.retain(|group| {
                let stale = now
                    .checked_duration_since(group.rejected_at)
                    .is_some_and(|age| age >= KEYFRAME_EGRESS_ASSEMBLY_MAX_AGE);
                if stale {
                    expired = expired
                        .checked_add(1)
                        .expect("bounded expired keyframe rejection count fits usize");
                }
                !stale
            });
            !groups.is_empty()
        });
        self.rejected_group_count = self
            .rejected_group_count
            .checked_sub(expired)
            .expect("expired keyframe rejection count underflow");
        self.assert_rejected_group_count();
    }

    pub(super) fn expire(
        &mut self,
        now: Instant,
        generations: &mut SinkGenerations,
    ) -> KeyframePushOutcome {
        self.expire_rejected_groups(now);
        let mut outcome = KeyframePushOutcome::empty();
        loop {
            let stale_ssrc = self
                .streams
                .iter()
                .find(|(_, accumulator)| {
                    now.duration_since(accumulator.updated_at) >= KEYFRAME_EGRESS_ASSEMBLY_MAX_AGE
                })
                .map(|(ssrc, _)| *ssrc);
            let Some(ssrc) = stale_ssrc else {
                break;
            };
            let stale = self
                .remove(ssrc)
                .expect("expired keyframe accumulator remains present");
            outcome.record_accumulator(QuicMediaDropReason::KeyframeExpired, &stale);
            outcome.record_stream_drop(KeyframeStreamDropReason::EgressExpired);
            generations.release(&stale.publisher, stale.source, stale.sink_generation);
            let tracked = self.track_rejected_group(KeyframeGroupRejection {
                publisher: stale.publisher,
                source: stale.source,
                ssrc,
                group_id: stale.group_id,
            });
            if !tracked {
                outcome.close_for_overload = true;
            }
        }
        outcome
    }

    fn remove_conflicting_stream(
        &mut self,
        ring: &std::sync::Mutex<EgressRing>,
        fragment: &KeyframeAssemblyFragment<'_>,
        outcome: &mut KeyframePushOutcome,
    ) {
        let Some(accumulator) = self.streams.get(&fragment.ssrc) else {
            return;
        };
        if stream_matches_fragment(accumulator, fragment) {
            return;
        }
        let stale = self
            .remove(fragment.ssrc)
            .expect("conflicting keyframe accumulator remains present");
        outcome.record_accumulator(QuicMediaDropReason::KeyframeSuperseded, &stale);
        settle_dropped_accumulator(ring, &stale);
        let tracked = self.track_rejected_group(KeyframeGroupRejection {
            publisher: stale.publisher,
            source: stale.source,
            ssrc: fragment.ssrc,
            group_id: stale.group_id,
        });
        if !tracked {
            outcome.close_for_overload = true;
        }
    }

    fn ensure_stream(
        &mut self,
        ring: &std::sync::Mutex<EgressRing>,
        fragment: &KeyframeAssemblyFragment<'_>,
        outcome: &mut KeyframePushOutcome,
        now: Instant,
    ) -> Option<bool> {
        if self.streams.contains_key(&fragment.ssrc) {
            return Some(false);
        }
        if !fragment.frame_start {
            outcome.record_drop(
                QuicMediaDropReason::KeyframeMissingStart,
                1,
                fragment.rtp_len(),
            );
            settle_dropped_fragment(ring, fragment, true);
            outcome.record_stream_drop(KeyframeStreamDropReason::EgressMissingStart);
            self.reject_fragment_group(fragment, outcome);
            return None;
        }
        if self.streams.len() >= KEYFRAME_EGRESS_STREAMS_MAX {
            outcome.record_drop(QuicMediaDropReason::KeyframeOverload, 1, fragment.rtp_len());
            settle_dropped_fragment(ring, fragment, true);
            outcome.record_overload(KeyframeOverloadReason::AssemblyStreams);
            self.reject_fragment_group(fragment, outcome);
            return None;
        }
        let accumulator = match new_keyframe_accumulator(&self.capacity, fragment, now) {
            Ok(accumulator) => accumulator,
            Err(_) => {
                outcome.record_drop(QuicMediaDropReason::KeyframeOverload, 1, fragment.rtp_len());
                settle_dropped_fragment(ring, fragment, true);
                outcome.record_overload(KeyframeOverloadReason::AssemblyBuffer);
                self.reject_fragment_group(fragment, outcome);
                return None;
            }
        };
        assert!(self.streams.insert(fragment.ssrc, accumulator).is_none());
        assert!(self.streams.len() <= KEYFRAME_EGRESS_STREAMS_MAX);
        Some(true)
    }

    fn append_fragment(&mut self, request: AppendKeyframeFragment<'_, '_>) -> KeyframePushOutcome {
        let AppendKeyframeFragment {
            ring,
            mut fragment,
            inserted,
            mut outcome,
            now,
        } = request;
        let rtp_len = fragment.rtp_len();
        let accepts_fragment = self.streams.get(&fragment.ssrc).is_some_and(|accumulator| {
            if fragment.frame_start != (accumulator.packets == 0) {
                return false;
            }
            if accumulator.payload_type != fragment.payload_type {
                return false;
            }
            match accumulator.next_sequence {
                Some(next_sequence) => next_sequence == fragment.sequence,
                None => true,
            }
        });
        if !accepts_fragment {
            outcome.record_stream_drop(KeyframeStreamDropReason::EgressOutOfOrder);
            self.reject_stream(RejectKeyframeStream {
                ring,
                fragment: &fragment,
                inserted,
                reason: QuicMediaDropReason::KeyframeOutOfOrder,
                outcome: &mut outcome,
            });
            return outcome;
        }
        if self.stream_is_full(fragment.ssrc, rtp_len) {
            outcome.record_overload(KeyframeOverloadReason::StreamTooLong);
            self.reject_stream(RejectKeyframeStream {
                ring,
                fragment: &fragment,
                inserted,
                reason: QuicMediaDropReason::KeyframeOverload,
                outcome: &mut outcome,
            });
            return outcome;
        }
        let encoded_len =
            varint_len(u64::try_from(rtp_len).expect("bounded keyframe RTP length fits u64"))
                .checked_add(rtp_len)
                .expect("bounded encoded keyframe packet length fits usize");
        let reserve = self
            .streams
            .get_mut(&fragment.ssrc)
            .expect("keyframe accumulator present before append")
            .stream
            .try_reserve(encoded_len);
        if let Err(error) = reserve {
            outcome.record_overload(match error {
                KeyframeBufferExtendError::StreamTooLong => KeyframeOverloadReason::StreamTooLong,
                KeyframeBufferExtendError::ProcessCapacity
                | KeyframeBufferExtendError::Allocation => KeyframeOverloadReason::AssemblyBuffer,
            });
            self.reject_stream(RejectKeyframeStream {
                ring,
                fragment: &fragment,
                inserted,
                reason: QuicMediaDropReason::KeyframeOverload,
                outcome: &mut outcome,
            });
            return outcome;
        }
        let accumulator = self
            .streams
            .get_mut(&fragment.ssrc)
            .expect("keyframe accumulator present after capacity reservation");
        assert_eq!(accumulator.sink_generation, fragment.sink_generation);
        accumulator.pacing_bps = accumulator.pacing_bps.min(fragment.pacing_bps);
        accumulator.keyframe_bps = accumulator.keyframe_bps.min(fragment.keyframe_bps);
        accumulator.updated_at = now;
        accumulator.next_sequence = Some(fragment.sequence.wrapping_add(1));
        accumulator.bytes = accumulator
            .bytes
            .checked_add(rtp_len)
            .expect("bounded keyframe stream bytes fit usize");
        accumulator.packets = accumulator
            .packets
            .checked_add(1)
            .expect("bounded keyframe stream packet count fits usize");
        self.total_bytes = self
            .total_bytes
            .checked_add(rtp_len)
            .expect("bounded keyframe assembly bytes fit usize");
        let encoded = accumulator.stream.encoded_mut();
        write_varint(
            encoded,
            u64::try_from(rtp_len).expect("bounded keyframe RTP length fits u64"),
        );
        encoded.put_slice(fragment.header.as_slice());
        encoded.put_slice(fragment.payload.as_slice());
        if fragment.keyframe_admission.is_some() {
            assert!(fragment.marker);
        }
        if fragment.marker {
            assert!(accumulator.keyframe_admission.is_none());
            accumulator.keyframe_admission = fragment.keyframe_admission.take();
        }
        if !inserted {
            release_fragment_generation(ring, &fragment);
        }
        if fragment.marker {
            outcome.ready = self.remove(fragment.ssrc);
        }
        outcome
    }

    fn stream_is_full(&self, ssrc: u32, next_packet_bytes: usize) -> bool {
        let accumulator = self
            .streams
            .get(&ssrc)
            .expect("keyframe accumulator present before capacity check");
        if accumulator.packets >= VOICE_KEYFRAME_STREAM_PACKETS_MAX {
            return true;
        }
        let bytes_next = accumulator
            .bytes
            .checked_add(next_packet_bytes)
            .expect("bounded keyframe stream bytes fit usize");
        bytes_next > KEYFRAME_EGRESS_BYTES_MAX
    }

    fn reject_stream(&mut self, request: RejectKeyframeStream<'_, '_>) {
        let RejectKeyframeStream {
            ring,
            fragment,
            inserted,
            reason,
            outcome,
        } = request;
        let stale = self
            .remove(fragment.ssrc)
            .expect("rejected keyframe accumulator remains present");
        outcome.record_accumulator(reason, &stale);
        settle_dropped_accumulator(ring, &stale);
        outcome.record_drop(reason, 1, fragment.rtp_len());
        settle_dropped_fragment(ring, fragment, !inserted);
        self.reject_fragment_group(fragment, outcome);
    }

    fn remove(&mut self, ssrc: u32) -> Option<KeyframeAccumulator> {
        let removed = self.streams.remove(&ssrc)?;
        self.total_bytes = self
            .total_bytes
            .checked_sub(removed.bytes)
            .expect("keyframe assembly byte accounting underflow");
        Some(removed)
    }

    pub(super) fn clear(&mut self, generations: &mut SinkGenerations) -> (usize, usize) {
        let packets = self
            .streams
            .values()
            .map(|accumulator| accumulator.packets)
            .sum();
        let bytes = self.total_bytes;
        for accumulator in self.streams.values() {
            generations.release(
                &accumulator.publisher,
                accumulator.source,
                accumulator.sink_generation,
            );
        }
        self.streams.clear();
        self.rejected_groups.clear();
        self.rejected_group_count = 0;
        self.total_bytes = 0;
        (packets, bytes)
    }

    pub(super) fn release_sink(&mut self, release: KeyframeSinkRelease<'_>) -> (usize, usize) {
        let KeyframeSinkRelease {
            generations,
            publisher,
            source,
        } = release;
        let mut dropped_packets = 0usize;
        let mut dropped_bytes = 0usize;
        self.streams.retain(|_, accumulator| {
            if !sink_matches_release(
                &accumulator.publisher,
                accumulator.source,
                publisher,
                source,
            ) {
                return true;
            }
            dropped_packets = dropped_packets
                .checked_add(accumulator.packets)
                .expect("bounded released keyframe count fits usize");
            dropped_bytes = dropped_bytes
                .checked_add(accumulator.bytes)
                .expect("bounded released keyframe bytes fit usize");
            generations.release(
                &accumulator.publisher,
                accumulator.source,
                accumulator.sink_generation,
            );
            false
        });
        let mut released_rejected_groups = 0usize;
        self.rejected_groups.retain(|_, groups| {
            groups.retain(|rejected| {
                if !sink_matches_release(&rejected.publisher, rejected.source, publisher, source) {
                    return true;
                }
                released_rejected_groups = released_rejected_groups
                    .checked_add(1)
                    .expect("bounded released rejected keyframe groups fit usize");
                false
            });
            !groups.is_empty()
        });
        self.rejected_group_count = self
            .rejected_group_count
            .checked_sub(released_rejected_groups)
            .expect("released rejected keyframe group count underflow");
        self.assert_rejected_group_count();
        self.total_bytes = self
            .total_bytes
            .checked_sub(dropped_bytes)
            .expect("released keyframe byte accounting underflow");
        (dropped_packets, dropped_bytes)
    }
}
