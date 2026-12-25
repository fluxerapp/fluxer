// SPDX-License-Identifier: AGPL-3.0-or-later

use super::transport_quic_egress::{
    EgressDrainDisposition, EgressItem, EgressLane, EgressPopDecision, EgressRing,
    PacedEgressRejection, PacedEgressReservation, QueuedEgress, SinkRtcpEgress,
    egress_drain_budget_remaining, egress_lane, forget_released_video_sinks, lock_egress_pacer,
    lock_egress_ring, pop_egress_ring, queued_egress_is_stale, queued_egress_max_age,
    take_egress_overflow_count,
};
use super::transport_quic_egress_fencing::{
    discard_expired_queued_egress, release_sink_generation,
};
use super::transport_quic_egress_generation::SinkGeneration;
use super::transport_quic_framing::{
    write_egress_media_datagram, write_egress_probe_datagram, write_egress_rtcp_datagram,
};
use super::transport_quic_pacing::EgressPacer;
use super::transport_quic_session::QuicSession;
use super::{QUIC_EGRESS_DRAIN_BYTES_MAX, QUIC_EGRESS_DRAIN_PACKETS_MAX, QuicEgress};
use crate::sfu::forward::DownlinkTransportCcSender;
use crate::sfu::forward::bwe_probe::{
    DOWNLINK_PROBE_BURST_PACKETS_MAX, DownlinkProbeDecision, DownlinkProbePacket,
    DownlinkProbeSource, rtx_payload_type_for,
};
use crate::sfu::media_write_epoch::MediaWritePermit;
use crate::sfu::metrics::QuicMediaDropReason;
use bytes::Bytes;
use fluxer_voice_protocol::media_contract::{MEDIA_DATAGRAM_KIND_LEN, MEDIA_DATAGRAM_LEN_MAX};
use fluxer_voice_protocol::quic::media_window::{
    MEDIA_QUINN_QUEUE_TIME, MediaWindowLink, lane_datagram_room,
};
use std::time::{Duration, Instant};

const QUIC_EGRESS_LANE_RETRY: std::time::Duration = match MEDIA_QUINN_QUEUE_TIME.checked_div(2) {
    Some(retry) => retry,
    None => MEDIA_QUINN_QUEUE_TIME,
};

#[derive(Debug, Clone, Copy)]
pub(super) struct DatagramRoom {
    len_max: Option<usize>,
    buffer_space: Option<usize>,
}

fn datagram_fits(len_max: Option<usize>, encoded_len: usize) -> bool {
    let Some(len_max) = len_max else {
        return false;
    };
    let transport_ceiling = len_max.min(MEDIA_DATAGRAM_LEN_MAX);
    transport_ceiling > 0 && encoded_len <= transport_ceiling
}

type MediaEgressWritePermits = (MediaWritePermit, MediaWritePermit, MediaWritePermit);
type RtcpEgressWritePermits = (MediaWritePermit, MediaWritePermit);
type SinkRtcpEgressWritePermits = (MediaWritePermit, MediaWritePermit, MediaWritePermit);

fn keyframe_egress_is_current(egress: &QuicEgress) -> bool {
    if !egress.publisher_epoch.is_current() {
        return false;
    }
    egress.sink_media_epoch.is_current()
}

fn media_egress_is_sendable(
    ring: &EgressRing,
    egress: &QuicEgress,
    sink_generation: SinkGeneration,
) -> bool {
    if !keyframe_egress_is_current(egress) {
        return false;
    }
    ring.sink_generation_is_sendable(Some(sink_generation))
}

fn sink_rtcp_egress_is_sendable(
    ring: &EgressRing,
    egress: &SinkRtcpEgress,
    sink_generation: SinkGeneration,
    rtcp_generation: u64,
) -> bool {
    if !egress.publisher_epoch.is_current() {
        return false;
    }
    if !ring.sink_generation_is_sendable(Some(sink_generation)) {
        return false;
    }
    ring.rtcp_generation_is_sendable(rtcp_generation)
}

#[derive(Default)]
pub(super) struct AudioBatchPath {
    checked_at: Option<Instant>,
    queued: bool,
}

impl AudioBatchPath {
    fn observe(&mut self, now: Instant, read: impl FnOnce() -> (Duration, Duration)) {
        if self
            .checked_at
            .is_some_and(|at| now.saturating_duration_since(at) < Duration::from_millis(50))
        {
            return;
        }
        let (rtt, minimum) = read();
        let threshold = if self.queued { 30 } else { 250 };
        self.queued = rtt.saturating_sub(minimum) >= Duration::from_millis(threshold);
        self.checked_at = Some(now);
    }

    fn due(&self, ring: &EgressRing, now: Instant, prioritizing: bool) -> Option<Instant> {
        let (wait, limit) = if prioritizing {
            (Duration::from_millis(11), 6)
        } else if self.queued {
            (Duration::from_millis(18), 7)
        } else {
            return None;
        };
        let first = ring.realtime.front()?;
        if ring.realtime.len() >= limit {
            return None;
        }
        let mut allow_feedback = !prioritizing;
        for queued in &ring.realtime {
            match &queued.item {
                EgressItem::Media(packet) if packet.source.is_audio() => {}
                EgressItem::Rtcp(packet) if allow_feedback && single_transport_report(packet) => {
                    allow_feedback = false;
                }
                _ => return None,
            }
        }
        let due = first.queued_at + wait;
        (now < due).then_some(due)
    }
}

fn single_transport_report(packet: &[u8]) -> bool {
    use fluxer_voice_protocol::rtp::rtcp::RtcpPacketKind;
    let kind = RtcpPacketKind::TransportCc;
    packet.len() >= 20
        && packet[0] >> 6 == 2
        && packet[1] == kind.packet_type()
        && Some(packet[0] & 31) == kind.format()
        && (usize::from(u16::from_be_bytes([packet[2], packet[3]])) + 1) * 4 == packet.len()
}

impl QuicSession {
    fn audio_batch_due(&mut self, now: Instant) -> Option<Instant> {
        self.audio_batch.observe(now, || {
            let path = self.connection.stats().path;
            (path.rtt, path.min_rtt)
        });
        let prioritizing = lock_egress_pacer(&self.egress_pacer).prioritizing_keyframes(now);
        self.audio_batch
            .due(&lock_egress_ring(&self.media_ring), now, prioritizing)
    }

    pub(super) fn drain_media(&mut self) {
        if self
            .fatal_keyframe_overload
            .load(std::sync::atomic::Ordering::Acquire)
        {
            self.connection.close(
                fluxer_voice_protocol::quic::protocol::MEDIA_OVERLOAD_CLOSE_CODE,
                fluxer_voice_protocol::quic::protocol::MEDIA_OVERLOAD_REASON,
            );
            return;
        }
        self.media_due_at = None;
        self.datagram_buffers.borrow_mut().reclaim();
        forget_released_video_sinks(&self.media_ring, &mut self.fec);
        let dropped = take_egress_overflow_count(&self.media_ring);
        if dropped > 0 {
            tracing::trace!(dropped, quic_session_id = self.id, "quic egress overflow");
        }
        if let Some(due) = self.audio_batch_due(crate::clock::now()) {
            self.media_due_at = Some(due);
            return;
        }
        let mut drained_packets = 0usize;
        let mut drained_bytes = 0usize;
        let len_max = self.connection.max_datagram_size();
        while egress_drain_budget_remaining(drained_packets, drained_bytes) {
            let now = crate::clock::now();
            let mut ready = None;
            let mut room = DatagramRoom {
                len_max,
                buffer_space: None,
            };
            let mut decision =
                pop_egress_ring(&self.media_ring, now, drained_bytes, None, &mut ready);
            if matches!(decision, EgressPopDecision::NeedsLaneRoom) {
                let buffer_space = self.connection.datagram_send_buffer_space();
                room.buffer_space = Some(buffer_space);
                let window = self.media_window.as_deref();
                let lane_room = lane_datagram_room(
                    buffer_space,
                    len_max.unwrap_or(0),
                    window.and_then(MediaWindowLink::pacing_bps),
                    window.and_then(|window| window.media_room_bytes(now)),
                );
                decision = pop_egress_ring(
                    &self.media_ring,
                    now,
                    drained_bytes,
                    Some(lane_room),
                    &mut ready,
                );
            }
            match decision {
                EgressPopDecision::Ready => {}
                EgressPopDecision::NeedsLaneRoom => {
                    unreachable!("a pop given the lane room never asks for it again")
                }
                EgressPopDecision::Pending { due } => {
                    self.media_due_at = Some(due);
                    return;
                }
                EgressPopDecision::LaneFull => {
                    self.media_due_at = Some(now + QUIC_EGRESS_LANE_RETRY);
                    return;
                }
                EgressPopDecision::DrainBudgetReached => {
                    self.schedule_immediate_media_drain(now);
                    return;
                }
                EgressPopDecision::Empty => return,
            }
            let queued = ready.expect("ready egress decision returns the owned queue entry");
            let wire_len = queued.item.paced_wire_len();
            assert!(wire_len > 0);
            assert!(wire_len <= QUIC_EGRESS_DRAIN_BYTES_MAX);
            drained_packets = drained_packets
                .checked_add(1)
                .expect("bounded QUIC drain packet count fits usize");
            drained_bytes = drained_bytes
                .checked_add(wire_len)
                .expect("bounded QUIC drain bytes fit usize");
            if self.drain_queued_egress(queued, now, room) == EgressDrainDisposition::Stop {
                return;
            }
        }
        self.schedule_immediate_media_drain(crate::clock::now());
        assert!(drained_packets <= QUIC_EGRESS_DRAIN_PACKETS_MAX);
        assert!(drained_bytes <= QUIC_EGRESS_DRAIN_BYTES_MAX);
    }

    pub(super) fn drain_queued_egress(
        &mut self,
        queued: QueuedEgress,
        now: Instant,
        room: DatagramRoom,
    ) -> EgressDrainDisposition {
        assert!(queued.item.byte_len() > 0);
        if queued_egress_is_stale(&queued, now)
            && (egress_lane(&queued.item) != EgressLane::Media
                || now.duration_since(queued.queued_at)
                    > lock_egress_pacer(&self.egress_pacer).video_age_limit(queued.queued_at))
        {
            self.metrics
                .record_media_drop(QuicMediaDropReason::EgressExpired, queued.item.byte_len());
            self.metrics.record_stale_egress();
            discard_expired_queued_egress(&self.media_ring, &queued, now);
            return EgressDrainDisposition::Continue;
        }
        let mut queued = Some(queued);
        match self.reserve_paced_egress(&mut queued, now) {
            PacedEgressReservation::Ready => {
                self.send_queued_egress(
                    queued
                        .take()
                        .expect("ready paced egress remains owned by drain"),
                    room,
                );
                EgressDrainDisposition::Continue
            }
            PacedEgressReservation::Requeued { due } => {
                assert!(queued.is_none());
                self.media_due_at = Some(due);
                EgressDrainDisposition::Stop
            }
            PacedEgressReservation::Rejected(rejection) => {
                assert!(queued.is_none());
                self.metrics
                    .record_media_drop(rejection.reason, rejection.bytes);
                if rejection.is_stale() {
                    self.metrics.record_stale_egress();
                }
                EgressDrainDisposition::Continue
            }
        }
    }

    pub(super) fn schedule_immediate_media_drain(&mut self, now: Instant) {
        if lock_egress_ring(&self.media_ring).depth() > 0 {
            self.media_due_at = Some(now);
        }
    }

    pub(super) fn reserve_paced_egress(
        &self,
        queued: &mut Option<QueuedEgress>,
        now: Instant,
    ) -> PacedEgressReservation {
        let queued_egress = queued
            .as_mut()
            .expect("paced egress reservation requires owned queue entry");
        let Some(pacing) = queued_egress.item.pacing() else {
            return PacedEgressReservation::Ready;
        };
        if let Some(due) = queued_egress.send_due_at {
            assert!(due <= now);
            return PacedEgressReservation::Ready;
        }

        let lane = egress_lane(&queued_egress.item);
        let video = lane == EgressLane::Media;
        let rtt = (video
            && now.saturating_duration_since(queued_egress.queued_at)
                > std::time::Duration::from_millis(20))
        .then(|| self.connection.rtt());
        let mut pacer = lock_egress_pacer(&self.egress_pacer);
        let age_limit = if video {
            pacer.video_age_limit(queued_egress.queued_at)
        } else {
            queued_egress_max_age(queued_egress)
        };
        let expires = queued_egress
            .queued_at
            .checked_add(age_limit)
            .expect("bounded egress age fits Instant");
        let rejected_bytes = queued_egress.item.byte_len();
        let mut ring = lock_egress_ring(&self.media_ring);
        let deferred = if video {
            pacer.video_not_before(queued_egress.queued_at, now, ring.media.len() + 1)
        } else {
            None
        };
        let due = deferred.unwrap_or_else(|| pacer.due_at(now));
        if due > expires {
            drop(ring);
            return self.reject_expired_paced_egress(queued, pacer, rejected_bytes, now);
        }

        let send_now = due <= now;
        let current = ring.queued_is_current(queued_egress);
        let has_capacity = send_now || ring.has_front_capacity_for(queued_egress);
        if !current || !has_capacity {
            if current {
                queued_egress.item.record_downlink_loss(now);
            }
            ring.release_queued_generation(queued_egress);
            queued.take();
            let reason = if current {
                QuicMediaDropReason::PacingBacklog
            } else {
                QuicMediaDropReason::EgressStale
            };
            return PacedEgressReservation::Rejected(PacedEgressRejection {
                bytes: rejected_bytes,
                reason,
            });
        }
        if video
            && now.saturating_duration_since(queued_egress.queued_at)
                > super::QUIC_EGRESS_MEDIA_MAX_AGE
            && let Some(until) = pacer.camera_backlog_until()
            && let EgressItem::Media(packet) = &queued_egress.item
            && let Some(sender) = packet.transport_cc.as_ref()
        {
            sender.note_camera_backlog(until);
        }
        if let Some(due) = deferred {
            ring.push_front_if_current(queued.take().expect("delayed video still owns its entry"))
                .expect("validated video requeue retains its place");
            return PacedEgressReservation::Requeued { due };
        }
        let committed_due = pacer
            .reserve_before(
                lane,
                queued_egress.item.paced_wire_len(),
                pacing,
                now,
                expires,
            )
            .expect("validated paced egress deadline remains reservable while locked");
        assert_eq!(committed_due, due);
        if let Some(rtt) = rtt {
            pacer.pace_camera_backlog(now, due, queued_egress.item.paced_wire_len(), rtt);
        }
        queued_egress.send_due_at = Some(committed_due);
        if send_now {
            drop(ring);
            drop(pacer);
            return PacedEgressReservation::Ready;
        }
        ring.push_front_if_current(
            queued
                .take()
                .expect("requeued paced egress remains owned by reservation"),
        )
        .expect("validated paced egress requeue must succeed");
        PacedEgressReservation::Requeued { due: committed_due }
    }

    fn reject_expired_paced_egress(
        &self,
        queued: &mut Option<QueuedEgress>,
        pacer: std::sync::MutexGuard<'_, EgressPacer>,
        bytes: usize,
        now: Instant,
    ) -> PacedEgressReservation {
        drop(pacer);
        let queued_egress = queued
            .as_ref()
            .expect("expired paced egress remains owned by reservation");
        discard_expired_queued_egress(&self.media_ring, queued_egress, now);
        queued.take();
        PacedEgressReservation::Rejected(PacedEgressRejection {
            bytes,
            reason: QuicMediaDropReason::PacingExpired,
        })
    }

    pub(super) fn send_queued_egress(&mut self, queued: QueuedEgress, room: DatagramRoom) {
        let sink_generation = queued.sink_generation;
        let rtcp_generation = queued.rtcp_generation;
        match queued.item {
            EgressItem::Media(egress) => {
                self.send_media_egress(egress, sink_generation, rtcp_generation, room)
            }
            EgressItem::Keyframe(egress) => {
                self.send_keyframe_egress(egress, sink_generation, rtcp_generation)
            }
            EgressItem::Rtcp(datagram) => {
                self.send_rtcp_egress(datagram, sink_generation, rtcp_generation, room)
            }
            EgressItem::SinkRtcp(egress) => {
                self.send_sink_rtcp_egress(egress, sink_generation, rtcp_generation, room)
            }
        }
    }

    fn send_media_egress(
        &mut self,
        egress: QuicEgress,
        sink_generation: Option<SinkGeneration>,
        rtcp_generation: Option<u64>,
        room: DatagramRoom,
    ) {
        assert!(rtcp_generation.is_none());
        let sink_generation = sink_generation.expect("media egress has a sink generation");
        let write_permits = {
            let ring = lock_egress_ring(&self.media_ring);
            self.acquire_media_write_permits(&ring, &egress, sink_generation)
        };
        match write_permits {
            Some(write_permits) => {
                self.write_media(&egress, room);
                drop(write_permits);
            }
            None => {
                self.metrics
                    .record_media_drop(QuicMediaDropReason::WriteRevoked, egress.payload_len());
            }
        }
        let mut ring = lock_egress_ring(&self.media_ring);
        ring.sink_generations
            .release(&egress.publisher, egress.source, sink_generation);
    }

    fn send_keyframe_egress(
        &mut self,
        egress: QuicEgress,
        sink_generation: Option<SinkGeneration>,
        rtcp_generation: Option<u64>,
    ) {
        assert!(rtcp_generation.is_none());
        let sink_generation = sink_generation.expect("keyframe egress has a sink generation");
        assert!(egress.transport_cc.is_none());
        let reason = if !keyframe_egress_is_current(&egress) {
            QuicMediaDropReason::WriteRevoked
        } else if !self.reliable_keyframe_stream_negotiated() {
            QuicMediaDropReason::NoKeyframeStream
        } else {
            self.assemble_keyframe(egress, sink_generation);
            return;
        };
        self.metrics.record_media_drop(reason, egress.payload_len());
        release_sink_generation(
            &self.media_ring,
            &egress.publisher,
            egress.source,
            sink_generation,
        );
    }

    fn send_rtcp_egress(
        &self,
        datagram: Bytes,
        sink_generation: Option<SinkGeneration>,
        rtcp_generation: Option<u64>,
        room: DatagramRoom,
    ) {
        assert!(sink_generation.is_none());
        let rtcp_generation = rtcp_generation.expect("RTCP egress has an RTCP generation");
        let write_permits = {
            let ring = lock_egress_ring(&self.media_ring);
            self.acquire_rtcp_write_permits(&ring, rtcp_generation)
        };
        let Some(write_permits) = write_permits else {
            self.metrics
                .record_media_drop(QuicMediaDropReason::WriteRevoked, datagram.len());
            return;
        };
        self.write_rtcp(datagram, room);
        drop(write_permits);
    }

    fn send_sink_rtcp_egress(
        &self,
        egress: SinkRtcpEgress,
        sink_generation: Option<SinkGeneration>,
        rtcp_generation: Option<u64>,
        room: DatagramRoom,
    ) {
        let sink_generation = sink_generation.expect("sink RTCP egress has a sink generation");
        let rtcp_generation = rtcp_generation.expect("sink RTCP egress has an RTCP generation");
        let write_permits = {
            let ring = lock_egress_ring(&self.media_ring);
            self.acquire_sink_rtcp_write_permits(&ring, &egress, sink_generation, rtcp_generation)
        };
        if let Some(write_permits) = write_permits {
            self.write_rtcp(egress.datagram, room);
            drop(write_permits);
        } else {
            self.metrics
                .record_media_drop(QuicMediaDropReason::WriteRevoked, egress.datagram.len());
        }
        let mut ring = lock_egress_ring(&self.media_ring);
        ring.sink_generations
            .release(&egress.publisher, egress.source, sink_generation);
    }

    fn acquire_media_write_permits(
        &self,
        ring: &EgressRing,
        egress: &QuicEgress,
        sink_generation: SinkGeneration,
    ) -> Option<MediaEgressWritePermits> {
        if !media_egress_is_sendable(ring, egress, sink_generation) {
            return None;
        }
        let publisher_write = egress.publisher_epoch.try_enter_write()?;
        let sink_write = egress.sink_media_epoch.try_enter_write()?;
        let receive_write = self.receive_epoch.snapshot().try_enter_write()?;
        Some((publisher_write, sink_write, receive_write))
    }

    fn acquire_rtcp_write_permits(
        &self,
        ring: &EgressRing,
        rtcp_generation: u64,
    ) -> Option<RtcpEgressWritePermits> {
        if !ring.rtcp_generation_is_sendable(rtcp_generation) {
            return None;
        }
        let receive_write = self.receive_epoch.snapshot().try_enter_write()?;
        let rtcp_write = self.rtcp_epoch.snapshot().try_enter_write()?;
        Some((receive_write, rtcp_write))
    }

    fn acquire_sink_rtcp_write_permits(
        &self,
        ring: &EgressRing,
        egress: &SinkRtcpEgress,
        sink_generation: SinkGeneration,
        rtcp_generation: u64,
    ) -> Option<SinkRtcpEgressWritePermits> {
        if !sink_rtcp_egress_is_sendable(ring, egress, sink_generation, rtcp_generation) {
            return None;
        }
        let publisher_write = egress.publisher_epoch.try_enter_write()?;
        let receive_write = self.receive_epoch.snapshot().try_enter_write()?;
        let rtcp_write = self.rtcp_epoch.snapshot().try_enter_write()?;
        Some((publisher_write, receive_write, rtcp_write))
    }

    pub(super) fn write_media(&mut self, egress: &QuicEgress, room: DatagramRoom) {
        let payload_len = egress.payload_len();
        let Some(mut buffer) = self.datagram_buffers.borrow_mut().acquire() else {
            egress.record_downlink_loss(crate::clock::now());
            self.metrics
                .record_media_drop(QuicMediaDropReason::DatagramPoolExhausted, payload_len);
            return;
        };
        let sender = egress
            .transport_cc
            .as_ref()
            .expect("datagram egress has a transport-cc sender");
        if sender.circuit_broken() {
            self.datagram_buffers.borrow_mut().release_unencoded(buffer);
            self.metrics
                .record_media_drop(QuicMediaDropReason::CircuitBreaker, payload_len);
            self.connection.close(
                fluxer_voice_protocol::quic::protocol::MEDIA_CIRCUIT_BREAKER_CLOSE_CODE,
                fluxer_voice_protocol::quic::protocol::MEDIA_CIRCUIT_BREAKER_REASON,
            );
            return;
        }
        self.follow_media_window(egress.window_bps, sender);
        let transport_cc = sender.begin_send();
        if write_egress_media_datagram(egress, transport_cc.extension(), &mut buffer).is_none() {
            self.datagram_buffers.borrow_mut().release_unencoded(buffer);
            self.metrics
                .record_media_drop(QuicMediaDropReason::EncodeFailed, payload_len);
            transport_cc.abort();
            self.metrics.record_transport_cc_unsent(1);
            return;
        }
        let encoded = self.datagram_buffers.borrow_mut().retain_encoded(buffer);
        let rtp_len = encoded
            .len()
            .checked_sub(1)
            .expect("encoded media datagram includes its kind byte");
        if !datagram_fits(room.len_max, encoded.len()) {
            self.metrics
                .record_media_drop(QuicMediaDropReason::DatagramTooLarge, rtp_len);
            transport_cc.abort();
            self.metrics.record_transport_cc_unsent(1);
            return;
        }
        self.count_datagram_eviction(encoded.len(), room);
        let protected = self.video_fec_negotiated().then(|| encoded.clone());
        let encoded_len = encoded.len();
        match self.connection.send_datagram(encoded) {
            Ok(()) => {
                let now = crate::clock::now();
                if egress.source.is_audio() {
                    lock_egress_pacer(&self.egress_pacer).charge(
                        encoded_len,
                        egress.pacing_rates(),
                        now,
                    );
                }
                let probes = self.downlink_probes_negotiated();
                let source = probes.then(|| downlink_probe_source(egress)).flatten();
                let probing = transport_cc.commit_with_probe_source(now, rtp_len, source);
                self.metrics.record_media_egress(rtp_len);
                if probes && probing {
                    let learned = self.learn_downlink_probe(sender);
                    if learned || self.probe_due_at.is_none() {
                        self.probe_due_at = Some(now);
                    }
                }
                if let Some(sent) = protected {
                    self.protect_egress(egress, &sent, sender, room.len_max, now);
                }
            }
            Err(_) => {
                self.metrics
                    .record_media_drop(QuicMediaDropReason::DatagramSendFailed, rtp_len);
                transport_cc.abort();
                self.metrics.record_transport_cc_unsent(1);
            }
        }
    }

    pub(super) fn write_rtcp(&self, datagram: Bytes, room: DatagramRoom) {
        let datagram_len = datagram.len();
        let Some(mut buffer) = self.datagram_buffers.borrow_mut().acquire() else {
            self.metrics
                .record_media_drop(QuicMediaDropReason::DatagramPoolExhausted, datagram_len);
            return;
        };
        write_egress_rtcp_datagram(&datagram, &mut buffer);
        let encoded = self.datagram_buffers.borrow_mut().retain_encoded(buffer);
        if !datagram_fits(room.len_max, encoded.len()) {
            self.metrics.record_rtcp_oversize();
            self.metrics
                .record_media_drop(QuicMediaDropReason::RtcpOversize, datagram_len);
            return;
        }
        self.count_datagram_eviction(encoded.len(), room);
        match self.connection.send_datagram(encoded) {
            Ok(()) => self.metrics.record_media_egress(datagram_len),
            Err(_) => {
                self.metrics
                    .record_media_drop(QuicMediaDropReason::DatagramSendFailed, datagram_len);
            }
        }
    }

    fn follow_media_window(&mut self, window_bps: u32, sender: &DownlinkTransportCcSender) {
        let Some(window) = self.media_window.as_deref() else {
            return;
        };
        window.slave(window_bps);
        if let Some(rtt) = window.smoothed_rtt() {
            sender.note_rtt(rtt);
        }
        let signals = window.signals();
        let since = signals.since(self.media_window_seen);
        if since.acked_packets == 0 && since.ce_marks == 0 {
            return;
        }
        self.media_window_seen = signals;
        sender.note_ecn(since.ce_marks, since.acked_packets);
    }

    fn count_datagram_eviction(&self, len: usize, room: DatagramRoom) {
        if room.buffer_space.is_some_and(|space| space >= len) {
            return;
        }
        if self.connection.datagram_send_buffer_space() < len {
            self.metrics
                .record_media_drop(QuicMediaDropReason::DatagramEvicted, len);
        }
    }

    fn learn_downlink_probe(&mut self, sender: &DownlinkTransportCcSender) -> bool {
        if self
            .downlink_probes
            .iter()
            .any(|known| known.same_downlink(sender))
        {
            return false;
        }
        self.downlink_probes.push(sender.clone());
        true
    }

    fn probe_rtp_len_max(&self) -> Option<usize> {
        let max_datagram_size = self.connection.max_datagram_size()?;
        max_datagram_size
            .min(MEDIA_DATAGRAM_LEN_MAX)
            .checked_sub(MEDIA_DATAGRAM_KIND_LEN)
            .filter(|len| *len > 0)
    }

    pub(super) fn drive_downlink_probes(&mut self, now: Instant) {
        self.probe_due_at = None;
        if let Some(retry) = lock_egress_pacer(&self.egress_pacer).probe_retry(now) {
            self.probe_due_at = Some(retry);
            return;
        }
        let Some(rtp_len_max) = self.probe_rtp_len_max() else {
            return;
        };
        let mut due_at: Option<Instant> = None;
        let mut index = 0;
        while let Some(sender) = self.downlink_probes.get(index).cloned() {
            match self.drive_downlink_probe(&sender, now, rtp_len_max) {
                ProbeDrive::Idle => {
                    self.downlink_probes.swap_remove(index);
                    continue;
                }
                ProbeDrive::Due(due) => {
                    due_at = Some(due_at.map_or(due, |known| known.min(due)));
                }
                ProbeDrive::Blocked => return,
            }
            index += 1;
        }
        self.probe_due_at = due_at;
    }

    fn drive_downlink_probe(
        &self,
        sender: &DownlinkTransportCcSender,
        now: Instant,
        rtp_len_max: usize,
    ) -> ProbeDrive {
        for _ in 0..DOWNLINK_PROBE_BURST_PACKETS_MAX {
            match sender.next_probe(now, rtp_len_max) {
                DownlinkProbeDecision::Idle => return ProbeDrive::Idle,
                DownlinkProbeDecision::Wait(due) => return ProbeDrive::Due(due),
                DownlinkProbeDecision::Send(probe) => {
                    if !self.write_probe(sender, &probe, now) {
                        return ProbeDrive::Blocked;
                    }
                }
            }
        }
        ProbeDrive::Due(now)
    }

    fn write_probe(
        &self,
        sender: &DownlinkTransportCcSender,
        probe: &DownlinkProbePacket,
        now: Instant,
    ) -> bool {
        let Some(receive_write) = self.receive_epoch.snapshot().try_enter_write() else {
            return false;
        };
        let Some(media_writes) = probe.try_enter_write() else {
            return true;
        };
        let Some(mut buffer) = self.datagram_buffers.borrow_mut().acquire() else {
            return false;
        };
        let transport_cc = sender.begin_send();
        if write_egress_probe_datagram(probe, transport_cc.extension(), &mut buffer).is_none() {
            self.datagram_buffers.borrow_mut().release_unencoded(buffer);
            transport_cc.abort();
            self.metrics.record_transport_cc_unsent(1);
            return true;
        }
        let encoded = self.datagram_buffers.borrow_mut().retain_encoded(buffer);
        let rtp_len = encoded
            .len()
            .checked_sub(MEDIA_DATAGRAM_KIND_LEN)
            .expect("encoded probe datagram includes its kind byte");
        if !datagram_fits(self.connection.max_datagram_size(), encoded.len()) {
            transport_cc.abort();
            self.metrics.record_transport_cc_unsent(1);
            return true;
        }
        let sent = match self.connection.send_datagram(encoded) {
            Ok(()) => {
                transport_cc.commit(now, rtp_len);
                self.metrics.record_downlink_probe(rtp_len);
                true
            }
            Err(_) => {
                transport_cc.abort();
                self.metrics.record_transport_cc_unsent(1);
                false
            }
        };
        drop(media_writes);
        drop(receive_write);
        sent
    }
}

enum ProbeDrive {
    Idle,
    Due(Instant),
    Blocked,
}

fn downlink_probe_source(egress: &QuicEgress) -> Option<DownlinkProbeSource> {
    if !egress.source.is_video() || egress.rtx_ssrc == 0 {
        return None;
    }
    Some(DownlinkProbeSource {
        rtx_ssrc: egress.rtx_ssrc,
        rtx_payload_type: rtx_payload_type_for(egress.payload_type)?,
        original_sequence: egress.sequence,
        timestamp: egress.timestamp,
        marker: egress.marker,
        payload: egress.payload.clone(),
        publisher_epoch: egress.publisher_epoch.clone(),
        sink_media_epoch: egress.sink_media_epoch.clone(),
    })
}
