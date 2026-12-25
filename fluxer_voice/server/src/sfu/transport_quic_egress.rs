// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::time::{Duration, Instant};

use bytes::Bytes;

use fluxer_voice_protocol::rtp::RTP_VIDEO_CLOCK_RATE_HZ;

use crate::sfu::media_write_epoch::{PublisherSinkEpoch, SinkMediaEpoch};
use crate::sfu::metrics::QuicMediaDropReason;
use crate::sfu::session::{SessionKey, TrackSource};

use super::transport_quic_egress_generation::{SinkGeneration, SinkGenerations};
use super::transport_quic_fec::{FEC_STREAMS_MAX, NodeFec};
use super::transport_quic_keyframe_assembly::{
    KeyframeAssembly, KeyframeGroupRejection, KeyframePackets,
};
use super::transport_quic_keyframe_tasks::KeyframeWriteTasks;
use super::transport_quic_pacing::{EgressPacer, PacingRates};
use super::{
    QUIC_EGRESS_DRAIN_BYTES_MAX, QUIC_EGRESS_DRAIN_PACKETS_MAX, QUIC_EGRESS_MEDIA_DEPTH_MAX,
    QUIC_EGRESS_MEDIA_MAX_AGE, QUIC_EGRESS_QUEUE_DEPTH_MAX, QUIC_EGRESS_REALTIME_DEPTH_MAX,
    QUIC_EGRESS_REALTIME_MAX_AGE, QUIC_EGRESS_RECOVERY_DEPTH_MAX, QUIC_EGRESS_RECOVERY_MAX_AGE,
    QuicEgress,
};

pub(super) enum EgressItem {
    Media(QuicEgress),
    Keyframe(QuicEgress),
    Rtcp(Bytes),
    SinkRtcp(SinkRtcpEgress),
}

pub(super) enum EgressPushRejection {
    Stale,
    Overloaded(Option<KeyframeGroupRejection>),
}

pub(super) struct SinkRtcpEgress {
    pub(super) publisher: SessionKey,
    pub(super) publisher_epoch: PublisherSinkEpoch,
    pub(super) source: TrackSource,
    pub(super) datagram: Bytes,
}

impl EgressItem {
    pub(super) fn rtcp_datagram_is_framable(&self) -> bool {
        match self {
            Self::Rtcp(bytes) => bytes.len() <= super::RTCP_DATAGRAM_PAYLOAD_LEN_MAX,
            Self::SinkRtcp(egress) => egress.datagram.len() <= super::RTCP_DATAGRAM_PAYLOAD_LEN_MAX,
            Self::Media(_) | Self::Keyframe(_) => true,
        }
    }

    pub(super) fn publisher_epoch_is_current(&self) -> bool {
        match self {
            Self::Media(egress) | Self::Keyframe(egress) => {
                if !egress.publisher_epoch.is_current() {
                    return false;
                }
                egress.sink_media_epoch.is_current()
            }
            Self::SinkRtcp(egress) => egress.publisher_epoch.is_current(),
            Self::Rtcp(_) => true,
        }
    }

    pub(super) fn byte_len(&self) -> usize {
        match self {
            EgressItem::Media(egress) | EgressItem::Keyframe(egress) => egress.payload_len(),
            EgressItem::Rtcp(bytes) => bytes.len(),
            EgressItem::SinkRtcp(egress) => egress.datagram.len(),
        }
    }

    pub(super) fn paced_wire_len(&self) -> usize {
        match self {
            EgressItem::Media(egress) | EgressItem::Keyframe(egress) => egress.paced_wire_len(),
            EgressItem::Rtcp(bytes) => bytes
                .len()
                .checked_add(1)
                .expect("bounded RTCP wire length fits usize"),
            EgressItem::SinkRtcp(egress) => egress
                .datagram
                .len()
                .checked_add(1)
                .expect("bounded sink RTCP wire length fits usize"),
        }
    }

    pub(super) fn record_downlink_loss(&self, now: Instant) {
        let EgressItem::Media(egress) = self else {
            return;
        };
        if !self.publisher_epoch_is_current() {
            return;
        }
        egress.record_downlink_loss(now);
    }

    pub(super) fn pacing(&self) -> Option<PacingRates> {
        match self {
            EgressItem::Media(egress) if !egress.source.is_audio() => Some(egress.pacing_rates()),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum EgressLane {
    Realtime,
    Recovery,
    Media,
}

pub(super) struct QueuedEgress {
    pub(super) queued_at: Instant,
    pub(super) sink_generation: Option<SinkGeneration>,
    pub(super) rtcp_generation: Option<u64>,
    pub(super) send_due_at: Option<Instant>,
    pub(super) item: EgressItem,
}

pub(super) enum PacedEgressReservation {
    Ready,
    Requeued { due: Instant },
    Rejected(PacedEgressRejection),
}

pub(super) enum EgressPopDecision {
    Ready,
    Pending { due: Instant },
    NeedsLaneRoom,
    LaneFull,
    DrainBudgetReached,
    Empty,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum ReservedEgressReadiness {
    Ready,
    Pending { due: Instant },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum EgressDrainDisposition {
    Continue,
    Stop,
}

pub(super) struct PacedEgressRejection {
    pub(super) bytes: usize,
    pub(super) reason: QuicMediaDropReason,
}

impl PacedEgressRejection {
    pub(super) fn is_stale(&self) -> bool {
        self.reason != QuicMediaDropReason::PacingBacklog
    }
}

pub(super) struct EgressRing {
    pub(super) realtime: VecDeque<QueuedEgress>,
    pub(super) recovery: VecDeque<QueuedEgress>,
    pub(super) media: VecDeque<QueuedEgress>,
    pub(super) sink_generations: SinkGenerations,
    pub(super) rtcp_generation: u64,
    pub(super) receive_enabled: bool,
    pub(super) open: bool,
    pub(super) dropped: u64,
    pub(super) released_video_sinks: ReleasedVideoSinks,
}

#[derive(Default)]
pub(super) struct ReleasedVideoSinks {
    sinks: Vec<(SessionKey, TrackSource)>,
    all: bool,
}

impl ReleasedVideoSinks {
    pub(super) fn note(&mut self, publisher: &SessionKey, source: TrackSource) {
        if self.all || !source.is_video() {
            return;
        }
        if self
            .sinks
            .iter()
            .any(|(known, known_source)| *known_source == source && known == publisher)
        {
            return;
        }
        if self.sinks.len() >= FEC_STREAMS_MAX {
            self.note_all();
            return;
        }
        self.sinks.push((publisher.clone(), source));
    }

    pub(super) fn note_all(&mut self) {
        self.all = true;
        self.sinks.clear();
    }

    pub(super) fn forget_in(&mut self, fec: &mut NodeFec) {
        if self.all {
            fec.forget_sinks();
        }
        for (publisher, source) in &self.sinks {
            fec.forget_sink(publisher, *source);
        }
        self.all = false;
        self.sinks.clear();
    }
}

impl EgressRing {
    pub(super) fn new(receive_enabled: bool) -> Self {
        Self {
            realtime: VecDeque::with_capacity(QUIC_EGRESS_REALTIME_DEPTH_MAX),
            recovery: VecDeque::with_capacity(QUIC_EGRESS_RECOVERY_DEPTH_MAX),
            media: VecDeque::with_capacity(QUIC_EGRESS_MEDIA_DEPTH_MAX),
            sink_generations: SinkGenerations::new(),
            rtcp_generation: 1,
            receive_enabled,
            open: true,
            dropped: 0,
            released_video_sinks: ReleasedVideoSinks::default(),
        }
    }

    pub(super) fn push(
        &mut self,
        item: EgressItem,
        now: Instant,
    ) -> Result<Option<EgressItem>, EgressPushRejection> {
        if !self.can_accept_new_egress(&item) {
            return Err(EgressPushRejection::Stale);
        }
        let lane = egress_lane(&item);
        if lane == EgressLane::Media
            && let EgressItem::Media(video) = &item
            && video.recovery_only
            && self.has_pending_video(video, now)
        {
            return Ok(None);
        }
        let capacity = egress_lane_capacity(lane);
        let pending_len = self.lane(lane).len();
        assert!(pending_len <= capacity);
        let reserved_front = if let Some(queued) = self.lane(lane).front() {
            queued.send_due_at.is_some()
        } else {
            false
        };
        if should_reject_egress_overflow(pending_len, capacity, lane, reserved_front) {
            self.dropped = self
                .dropped
                .checked_add(1)
                .expect("QUIC egress drop counter exhausted");
            item.record_downlink_loss(now);
            return Err(EgressPushRejection::Overloaded(
                egress_item_keyframe_rejection(&item),
            ));
        }
        let evicted = if pending_len >= capacity {
            self.dropped = self
                .dropped
                .checked_add(1)
                .expect("QUIC egress drop counter exhausted");
            self.lane_mut(lane).pop_front()
        } else {
            None
        };
        let dropped = if let Some(evicted) = evicted {
            if self.queued_is_current(&evicted) {
                evicted.item.record_downlink_loss(now);
            }
            self.release_queued_generation(&evicted);
            Some(evicted.item)
        } else {
            None
        };
        let sink_generation = self.acquire_item_generation(&item);
        let rtcp_generation = matches!(item, EgressItem::Rtcp(_) | EgressItem::SinkRtcp(_))
            .then_some(self.rtcp_generation);
        self.lane_mut(lane).push_back(QueuedEgress {
            queued_at: now,
            sink_generation,
            rtcp_generation,
            send_due_at: None,
            item,
        });
        assert!(self.lane(lane).len() <= capacity);
        assert!(self.depth() <= QUIC_EGRESS_QUEUE_DEPTH_MAX);
        Ok(dropped)
    }

    pub(super) fn retire_camera_deltas(
        &mut self,
        packets: &KeyframePackets,
        publisher: &SessionKey,
        generation: SinkGeneration,
        publisher_epoch: &PublisherSinkEpoch,
        sink_epoch: &SinkMediaEpoch,
    ) -> (usize, usize) {
        if packets.count < 8
            || !self.open
            || !self.sink_generation_is_sendable(Some(generation))
            || !publisher_epoch.is_current()
            || !sink_epoch.is_current()
        {
            return (0, 0);
        }
        let mut bytes = 0usize;
        let before = self.media.len();
        self.media.retain(|queued| {
            let EgressItem::Media(video) = &queued.item else {
                return true;
            };
            let distance = usize::from(packets.next_sequence.wrapping_sub(video.sequence));
            if video.source != TrackSource::Camera
                || video.keyframe
                || video.egress_ssrc != packets.ssrc
                || queued.sink_generation != Some(generation)
                || &video.publisher != publisher
                || &video.publisher_epoch != publisher_epoch
                || &video.sink_media_epoch != sink_epoch
                || distance <= packets.count
                || distance >= 0x8000
                || !(1..=3 * RTP_VIDEO_CLOCK_RATE_HZ)
                    .contains(&packets.timestamp.wrapping_sub(video.timestamp))
            {
                return true;
            }
            bytes = bytes
                .checked_add(queued.item.byte_len())
                .expect("bounded retired camera bytes fit usize");
            self.sink_generations
                .release(publisher, TrackSource::Camera, generation);
            false
        });
        (before - self.media.len(), bytes)
    }

    fn has_pending_video(&self, video: &super::QuicEgress, now: Instant) -> bool {
        self.media
            .iter()
            .rev()
            .take_while(|queued| !queued_egress_is_stale(queued, now))
            .any(|queued| {
                let EgressItem::Media(pending) = &queued.item else {
                    return false;
                };
                pending.sequence == video.sequence
                    && pending.egress_ssrc == video.egress_ssrc
                    && pending.timestamp == video.timestamp
                    && pending.source == video.source
                    && pending.publisher == video.publisher
                    && pending.publisher_epoch == video.publisher_epoch
                    && pending.sink_media_epoch == video.sink_media_epoch
                    && self.queued_is_current(queued)
            })
    }

    pub(super) fn can_accept_new_egress(&self, item: &EgressItem) -> bool {
        self.admits(item) && item.publisher_epoch_is_current()
    }

    pub(super) fn admits(&self, item: &EgressItem) -> bool {
        if !self.open {
            return false;
        }
        match item {
            EgressItem::Rtcp(_) => true,
            EgressItem::Media(_) | EgressItem::Keyframe(_) | EgressItem::SinkRtcp(_) => {
                self.receive_enabled
            }
        }
    }

    pub(super) fn depth(&self) -> usize {
        self.realtime
            .len()
            .checked_add(self.recovery.len())
            .and_then(|depth| depth.checked_add(self.media.len()))
            .expect("bounded QUIC egress depth fits usize")
    }

    pub(super) fn pop_priority_queued(
        &mut self,
        now: Instant,
        drained_bytes: usize,
        lane_room: Option<usize>,
        ready: &mut Option<QueuedEgress>,
    ) -> EgressPopDecision {
        assert!(ready.is_none());
        let lane = if !self.realtime.is_empty() {
            EgressLane::Realtime
        } else if !self.recovery.is_empty() {
            EgressLane::Recovery
        } else if !self.media.is_empty() {
            EgressLane::Media
        } else {
            return EgressPopDecision::Empty;
        };
        let queued = self
            .lane(lane)
            .front()
            .expect("selected egress lane contains a queue entry");
        match reserved_egress_readiness(queued, now) {
            ReservedEgressReadiness::Ready => {}
            ReservedEgressReadiness::Pending { due } => {
                return EgressPopDecision::Pending { due };
            }
        }
        if lane != EgressLane::Realtime && matches!(queued.item, EgressItem::Media(_)) {
            match lane_room {
                None => return EgressPopDecision::NeedsLaneRoom,
                Some(0) => return EgressPopDecision::LaneFull,
                Some(_) => {}
            }
        }
        let wire_len = queued.item.paced_wire_len();
        assert!(wire_len > 0);
        assert!(wire_len <= QUIC_EGRESS_DRAIN_BYTES_MAX);
        if !egress_fits_drain_budget(drained_bytes, wire_len) {
            return EgressPopDecision::DrainBudgetReached;
        }
        *ready = Some(
            self.lane_mut(lane)
                .pop_front()
                .expect("selected egress lane remains populated"),
        );
        EgressPopDecision::Ready
    }

    pub(super) fn push_front_if_current(&mut self, queued: QueuedEgress) -> Result<(), usize> {
        if !self.queued_is_current(&queued) {
            let rejected_bytes = queued.item.byte_len();
            self.release_queued_generation(&queued);
            return Err(rejected_bytes);
        }
        let lane = egress_lane(&queued.item);
        let capacity = egress_lane_capacity(lane);
        if self.lane(lane).len() >= capacity {
            let rejected_bytes = queued.item.byte_len();
            self.release_queued_generation(&queued);
            return Err(rejected_bytes);
        }
        self.lane_mut(lane).push_front(queued);
        assert!(self.depth() <= QUIC_EGRESS_QUEUE_DEPTH_MAX);
        Ok(())
    }

    pub(super) fn lane(&self, lane: EgressLane) -> &VecDeque<QueuedEgress> {
        match lane {
            EgressLane::Realtime => &self.realtime,
            EgressLane::Recovery => &self.recovery,
            EgressLane::Media => &self.media,
        }
    }

    pub(super) fn lane_mut(&mut self, lane: EgressLane) -> &mut VecDeque<QueuedEgress> {
        match lane {
            EgressLane::Realtime => &mut self.realtime,
            EgressLane::Recovery => &mut self.recovery,
            EgressLane::Media => &mut self.media,
        }
    }
}

pub(super) fn egress_lane_capacity(lane: EgressLane) -> usize {
    match lane {
        EgressLane::Realtime => QUIC_EGRESS_REALTIME_DEPTH_MAX,
        EgressLane::Recovery => QUIC_EGRESS_RECOVERY_DEPTH_MAX,
        EgressLane::Media => QUIC_EGRESS_MEDIA_DEPTH_MAX,
    }
}

pub(super) fn should_reject_egress_overflow(
    pending_len: usize,
    capacity: usize,
    lane: EgressLane,
    reserved_front: bool,
) -> bool {
    assert!(capacity > 0);
    assert!(pending_len <= capacity);
    if pending_len < capacity {
        return false;
    }
    if lane == EgressLane::Recovery {
        return true;
    }
    reserved_front
}

pub(super) fn egress_fits_drain_budget(drained_bytes: usize, next_wire_len: usize) -> bool {
    assert!(drained_bytes <= QUIC_EGRESS_DRAIN_BYTES_MAX);
    assert!(next_wire_len > 0);
    assert!(next_wire_len <= QUIC_EGRESS_DRAIN_BYTES_MAX);
    if drained_bytes == 0 {
        return true;
    }
    drained_bytes
        .checked_add(next_wire_len)
        .expect("bounded QUIC egress drain bytes fit usize")
        <= QUIC_EGRESS_DRAIN_BYTES_MAX
}

pub(super) fn egress_item_keyframe_rejection(item: &EgressItem) -> Option<KeyframeGroupRejection> {
    let EgressItem::Keyframe(egress) = item else {
        return None;
    };
    Some(KeyframeGroupRejection {
        publisher: egress.publisher.clone(),
        source: egress.source,
        ssrc: egress.egress_ssrc,
        group_id: egress.timestamp,
    })
}

pub(super) fn egress_lane(item: &EgressItem) -> EgressLane {
    match item {
        EgressItem::Rtcp(_) | EgressItem::SinkRtcp(_) => EgressLane::Realtime,
        EgressItem::Keyframe(_) => EgressLane::Recovery,
        EgressItem::Media(egress) if egress.source.is_audio() => EgressLane::Realtime,
        EgressItem::Media(egress) if egress.source == TrackSource::Rtx => EgressLane::Recovery,
        EgressItem::Media(_) => EgressLane::Media,
    }
}

pub(super) fn queued_egress_is_stale(queued: &QueuedEgress, now: Instant) -> bool {
    now.duration_since(queued.queued_at) > queued_egress_max_age(queued)
}

pub(super) fn egress_drain_budget_remaining(drained_packets: usize, drained_bytes: usize) -> bool {
    assert!(drained_packets <= QUIC_EGRESS_DRAIN_PACKETS_MAX);
    assert!(drained_bytes <= QUIC_EGRESS_DRAIN_BYTES_MAX);
    if drained_packets >= QUIC_EGRESS_DRAIN_PACKETS_MAX {
        return false;
    }
    drained_bytes < QUIC_EGRESS_DRAIN_BYTES_MAX
}

pub(super) fn reserved_egress_readiness(
    queued: &QueuedEgress,
    now: Instant,
) -> ReservedEgressReadiness {
    match queued.send_due_at {
        Some(due) => {
            if due > now {
                return ReservedEgressReadiness::Pending { due };
            }
            ReservedEgressReadiness::Ready
        }
        None => ReservedEgressReadiness::Ready,
    }
}

pub(super) fn queued_egress_max_age(queued: &QueuedEgress) -> Duration {
    match egress_lane(&queued.item) {
        EgressLane::Realtime => QUIC_EGRESS_REALTIME_MAX_AGE,
        EgressLane::Recovery => QUIC_EGRESS_RECOVERY_MAX_AGE,
        EgressLane::Media => QUIC_EGRESS_MEDIA_MAX_AGE,
    }
}

pub(super) fn pop_egress_ring(
    ring: &std::sync::Mutex<EgressRing>,
    now: Instant,
    drained_bytes: usize,
    lane_room: Option<usize>,
    ready: &mut Option<QueuedEgress>,
) -> EgressPopDecision {
    lock_egress_ring(ring).pop_priority_queued(now, drained_bytes, lane_room, ready)
}

pub(super) fn forget_released_video_sinks(ring: &std::sync::Mutex<EgressRing>, fec: &mut NodeFec) {
    lock_egress_ring(ring).released_video_sinks.forget_in(fec);
}

pub(super) fn take_egress_overflow_count(ring: &std::sync::Mutex<EgressRing>) -> u64 {
    let mut guard = lock_egress_ring(ring);
    let dropped = guard.dropped;
    guard.dropped = 0;
    dropped
}

pub(super) fn lock_egress_ring(
    ring: &std::sync::Mutex<EgressRing>,
) -> std::sync::MutexGuard<'_, EgressRing> {
    ring.lock().expect("QUIC egress ring lock poisoned")
}

pub(super) fn lock_keyframe_assembly(
    assembly: &std::sync::Mutex<KeyframeAssembly>,
) -> std::sync::MutexGuard<'_, KeyframeAssembly> {
    assembly
        .lock()
        .expect("QUIC keyframe assembly lock poisoned")
}

pub(super) fn lock_keyframe_writes(
    writes: &std::sync::Mutex<KeyframeWriteTasks>,
) -> std::sync::MutexGuard<'_, KeyframeWriteTasks> {
    writes.lock().expect("QUIC keyframe write lock poisoned")
}

pub(super) fn lock_egress_pacer(
    pacer: &std::sync::Mutex<EgressPacer>,
) -> std::sync::MutexGuard<'_, EgressPacer> {
    pacer.lock().expect("QUIC egress pacer lock poisoned")
}
