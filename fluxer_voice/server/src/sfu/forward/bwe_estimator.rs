// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU16, AtomicU64, Ordering};
use std::time::{Duration, Instant};

use fluxer_voice_protocol::media_contract::MEDIA_DATAGRAM_KIND_LEN;
use fluxer_voice_protocol::rtp::congestion::{
    ALLOCATION_PROBE_TIMEOUT, BITRATE_BPS_FLOOR, CongestionEstimator, MEDIA_BURST_CAPACITY_PERCENT,
    TransportCcDelayObservation, TransportCcSendHistory,
};
use fluxer_voice_protocol::rtp::fec::{FEC_LOSS_HOLD, PROTECTION_WINDOW};
use fluxer_voice_protocol::rtp::feedback_guard::{FeedbackGuard, FeedbackVerdict};
use fluxer_voice_protocol::rtp::packet::RtpOneByteHeaderExtension;
use fluxer_voice_protocol::rtp::rtcp_transport_cc::{
    TransportCcFeedbackRef, TransportCcPacketStatus,
};
use fluxer_voice_protocol::rtp::rtp_header_extension::transport_cc_extension;
use fluxer_voice_protocol::time::Micros;

use super::bwe::elapsed_since;
use super::bwe_probe::{
    DOWNLINK_PROBE_CLUSTER_PACKETS, DownlinkProbeCluster, DownlinkProbeDecision,
    DownlinkProbeSource, probe_cluster_duration, probe_cluster_reached,
};
use super::egress_audio_red::AudioRedPolicy;
use super::qos_balance::DownlinkPlausibility;
use super::{
    DOWNLINK_TRANSPORT_CC_HISTORY, VIDEO_ALLOCATION_RECOMPUTE_INTERVAL, channel_ceiling_bps,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct DownlinkPacing {
    pub(super) pacing_bps: u32,
    pub(super) window_bps: u32,
    pub(super) keyframe_bps: u32,
}

fn keyframe_pacing_bps(pacing_bps: u32, link_capacity_bps: Option<u32>) -> u32 {
    assert!(pacing_bps > 0);
    let Some(capacity_bps) = link_capacity_bps else {
        return pacing_bps;
    };
    let proven_bps = u64::from(capacity_bps) * MEDIA_BURST_CAPACITY_PERCENT / 100;
    let keyframe_bps = u32::try_from(proven_bps.clamp(1, u64::from(pacing_bps)))
        .expect("keyframe pacing at or below the media pacing fits u32");
    assert!(keyframe_bps > 0);
    assert!(keyframe_bps <= pacing_bps);
    keyframe_bps
}

const IPV4_UDP_HEADER_LEN: usize = 28;
const QUIC_SHORT_HEADER_LEN: usize = 1 + 8 + 2;
const QUIC_DATAGRAM_FRAME_HEADER_LEN: usize = 1 + 2;
const QUIC_AEAD_TAG_LEN: usize = 16;
pub(crate) const DOWNLINK_DATAGRAM_OVERHEAD_BYTES: usize = IPV4_UDP_HEADER_LEN
    + QUIC_SHORT_HEADER_LEN
    + QUIC_DATAGRAM_FRAME_HEADER_LEN
    + QUIC_AEAD_TAG_LEN
    + MEDIA_DATAGRAM_KIND_LEN;
const TRANSPORT_CC_FEEDBACK_SERIAL_FORWARD_MAX: u8 = 127;
const DOWNLINK_PROBE_QUIET_AFTER_LOSS: Duration = Duration::from_millis(150);
const PADDING_RETRY_MAX_AGE: Duration = Duration::from_secs(10);
const PADDING_RETRY_SETTLE: Duration = Duration::from_millis(200);
const DOWNLINK_ALLOCATION_PROBE_WINDOW: Duration = Duration::from_millis(500);
const PROTECTION_SHARE_MAX: f64 = 0.5;
const PROTECTION_PERMILLE_SPAN: u64 = 1_024;
pub(super) const COMMITTED_CAPACITY_SUSTAIN: Duration = Duration::from_secs(1);
pub(super) const DOWNLINK_ALLOCATION_PROBE_DEADLINE: Duration = ALLOCATION_PROBE_TIMEOUT;
const DOWNLINK_PROBE_SUSTAINED_PADDING: Duration = Duration::from_millis(2_500);
const UPGRADE_PROOF_RETRY: Duration = Duration::from_secs(5);
const PROVEN_KEYFRAME_CAPACITY_HOLD: Duration = DOWNLINK_ALLOCATION_PROBE_DEADLINE;

const _: () = assert!(
    DOWNLINK_ALLOCATION_PROBE_WINDOW.as_millis() < DOWNLINK_ALLOCATION_PROBE_DEADLINE.as_millis()
);

const _: () = assert!(TRANSPORT_CC_FEEDBACK_SERIAL_FORWARD_MAX > 0);
const _: () = assert!(TRANSPORT_CC_FEEDBACK_SERIAL_FORWARD_MAX < 128);

#[derive(Clone, Copy, Debug, Default, PartialEq)]
pub(super) struct VideoProtection {
    pub(super) running: f64,
    pub(super) resuming: f64,
}

#[derive(Default)]
struct TransportCcFeedbackFence {
    last_accepted: Option<u8>,
}

impl TransportCcFeedbackFence {
    fn accept(&mut self, feedback_count: u8) -> bool {
        let Some(last_accepted) = self.last_accepted else {
            self.last_accepted = Some(feedback_count);
            return true;
        };
        let forward_distance = feedback_count.wrapping_sub(last_accepted);
        if forward_distance == 0 {
            return false;
        }
        if forward_distance > TRANSPORT_CC_FEEDBACK_SERIAL_FORWARD_MAX {
            return false;
        }
        assert!(forward_distance > 0);
        assert!(forward_distance <= TRANSPORT_CC_FEEDBACK_SERIAL_FORWARD_MAX);
        self.last_accepted = Some(feedback_count);
        true
    }
}

enum PaddingWindow {
    Full(Duration),
    Compact,
}

struct DownlinkSendState {
    history: TransportCcSendHistory<DOWNLINK_TRANSPORT_CC_HISTORY>,
    probe: DownlinkProbeCluster,
    unmeasured_cluster: Option<(u32, Duration)>,
}

struct DownlinkTransportCcTracker {
    epoch: Instant,
    state: std::sync::Mutex<DownlinkSendState>,
    next_sequence: AtomicU16,
    awaiting_feedback_since: AtomicU64,
    circuit_broken: AtomicBool,
    ecn_ce_marks: AtomicU64,
    ecn_acked_packets: AtomicU64,
    rtt_us: AtomicU64,
    feedback_received: AtomicU64,
    feedback_lost: AtomicU64,
    protection: AtomicU64,
    protection_held: AtomicU64,
    camera_backlog_until_us: AtomicU64,
}

impl DownlinkTransportCcTracker {
    fn new(epoch: Instant) -> Arc<Self> {
        Arc::new(Self {
            epoch,
            state: std::sync::Mutex::new(DownlinkSendState {
                history: TransportCcSendHistory::new(),
                probe: DownlinkProbeCluster::default(),
                unmeasured_cluster: None,
            }),
            next_sequence: AtomicU16::new(0),
            awaiting_feedback_since: AtomicU64::new(0),
            circuit_broken: AtomicBool::new(false),
            ecn_ce_marks: AtomicU64::new(0),
            ecn_acked_packets: AtomicU64::new(0),
            rtt_us: AtomicU64::new(0),
            feedback_received: AtomicU64::new(0),
            feedback_lost: AtomicU64::new(0),
            protection: AtomicU64::new(0),
            protection_held: AtomicU64::new(0),
            camera_backlog_until_us: AtomicU64::new(0),
        })
    }

    fn begin_send(self: &Arc<Self>) -> DownlinkTransportCcSendAttempt {
        let sequence = self.next_sequence.fetch_add(1, Ordering::Relaxed);
        DownlinkTransportCcSendAttempt {
            tracker: Arc::clone(self),
            sequence,
            settled: false,
        }
    }

    fn micros(&self, instant: Instant) -> Micros {
        let elapsed = instant.saturating_duration_since(self.epoch);
        Micros(u64::try_from(elapsed.as_micros()).expect("downlink clock fits u64 micros"))
    }

    fn record_send(
        &self,
        sequence: u16,
        now: Instant,
        packet_bytes: usize,
        source: Option<DownlinkProbeSource>,
    ) -> bool {
        let sent = self.micros(now);
        let wire_bytes = packet_bytes
            .checked_add(DOWNLINK_DATAGRAM_OVERHEAD_BYTES)
            .expect("bounded downlink datagram wire length fits usize");
        let mut state = self.lock_state();
        state
            .history
            .record_send_with_size(sequence, sent, wire_bytes);
        state.probe.charge(wire_bytes, now);
        if let Some(source) = source {
            state.probe.remember(source, now);
        }
        let probing = state.probe.target_bps().is_some();
        let _ = self.awaiting_feedback_since.compare_exchange(
            0,
            sent.0.saturating_add(1),
            Ordering::Relaxed,
            Ordering::Relaxed,
        );
        drop(state);
        probing
    }

    fn record_lost(&self, now: Instant, packet_bytes: usize) {
        let sequence = self.next_sequence.fetch_add(1, Ordering::Relaxed);
        self.record_send(sequence, now, packet_bytes, None);
    }

    fn record_unsent(&self, sequence: u16) {
        self.lock_state().history.record_unsent(sequence);
    }

    fn start_probe_cluster(&self, id: u32, target_bps: u32, window: PaddingWindow) {
        let mut state = self.lock_state();
        let duration = match window {
            PaddingWindow::Full(duration) => {
                state.probe.start(target_bps, duration);
                duration
            }
            PaddingWindow::Compact => state.probe.start_compact(target_bps),
        };
        state.unmeasured_cluster = Some((id, duration));
    }

    fn take_probe_cluster_result(&self, id: u32) -> Option<Option<u32>> {
        let mut state = self.lock_state();
        while let Some(result) = state.history.take_probe_cluster_result() {
            if result.id == id {
                return Some(result.measured_bps);
            }
        }
        None
    }

    fn stop_probing(&self) {
        let mut state = self
            .state
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        state.probe.stop();
        state.unmeasured_cluster = None;
    }

    fn next_probe(&self, now: Instant, datagram_rtp_len_max: usize) -> DownlinkProbeDecision {
        let mut state = self.lock_state();
        if state.probe.awaiting_first_drive()
            && let Some((id, window)) = state.unmeasured_cluster.take()
        {
            state.history.begin_probe_cluster(
                id,
                self.micros(now),
                window,
                DOWNLINK_PROBE_CLUSTER_PACKETS,
            );
        }
        state.probe.next_probe(now, datagram_rtp_len_max)
    }

    fn observe_feedback(
        &self,
        feedback: &TransportCcFeedbackRef<'_>,
    ) -> (TransportCcDelayObservation, FeedbackThroughput) {
        let mut state = self.lock_state();
        let observation = state.history.observe_feedback(feedback);
        let throughput = FeedbackThroughput {
            measured_bps: state.history.measured_throughput_bps(),
            capacity_sample_bps: state.history.take_capacity_sample_bps(),
        };
        self.feedback_received
            .fetch_add(u64::from(observation.received), Ordering::Relaxed);
        self.feedback_lost
            .fetch_add(u64::from(observation.not_received), Ordering::Relaxed);
        self.awaiting_feedback_since.store(0, Ordering::Relaxed);
        (observation, throughput)
    }

    fn begin_probe_measurement(&self, start: Micros) {
        self.lock_state()
            .history
            .begin_probe_measurement(start, DOWNLINK_ALLOCATION_PROBE_WINDOW);
    }

    fn probe_measurement_complete(&self) -> bool {
        self.lock_state().history.probe_measurement_complete()
    }

    fn take_probe_measurement(&self) -> Option<u32> {
        self.lock_state().history.take_probe_measurement()
    }

    fn awaiting_feedback_since(&self) -> Option<Micros> {
        let since = self.awaiting_feedback_since.load(Ordering::Relaxed);
        (since > 0).then(|| Micros(since - 1))
    }

    fn rtt(&self) -> Option<Duration> {
        let rtt_us = self.rtt_us.load(Ordering::Relaxed);
        (rtt_us > 0).then(|| Duration::from_micros(rtt_us))
    }

    fn take_ecn(&self) -> (u64, u64) {
        (
            self.ecn_ce_marks.swap(0, Ordering::Relaxed),
            self.ecn_acked_packets.swap(0, Ordering::Relaxed),
        )
    }

    fn protection_share(&self, now: Instant) -> f64 {
        self.packed_protection_share(
            self.protection.load(Ordering::Relaxed),
            PROTECTION_WINDOW,
            now,
        )
    }

    fn held_protection_share(&self, now: Instant) -> f64 {
        self.packed_protection_share(
            self.protection_held.load(Ordering::Relaxed),
            FEC_LOSS_HOLD,
            now,
        )
    }

    fn packed_protection_share(&self, packed: u64, window: Duration, now: Instant) -> f64 {
        let measured = Micros(packed / PROTECTION_PERMILLE_SPAN);
        let fresh = self
            .micros(now)
            .checked_duration_since(measured)
            .is_none_or(|age| age < window);
        if !fresh {
            return 0.0;
        }
        (packed % PROTECTION_PERMILLE_SPAN) as f64 / 1_000.0
    }

    fn lock_state(&self) -> std::sync::MutexGuard<'_, DownlinkSendState> {
        self.state
            .lock()
            .expect("downlink transport-cc history lock poisoned")
    }
}

#[derive(Clone)]
pub(crate) struct DownlinkTransportCcSender {
    tracker: Arc<DownlinkTransportCcTracker>,
}

impl DownlinkTransportCcSender {
    pub(crate) fn begin_send(&self) -> DownlinkTransportCcSendAttempt {
        self.tracker.begin_send()
    }

    pub(crate) fn record_dropped(&self, now: Instant, packet_bytes: usize) {
        self.tracker.record_lost(now, packet_bytes);
    }

    pub(crate) fn note_camera_backlog(&self, until: Instant) {
        self.tracker
            .camera_backlog_until_us
            .fetch_max(self.tracker.micros(until).0, Ordering::Relaxed);
    }

    pub(crate) fn circuit_broken(&self) -> bool {
        self.tracker.circuit_broken.load(Ordering::Relaxed)
    }

    pub(crate) fn note_ecn(&self, ce_marks: u64, acked_packets: u64) {
        self.tracker
            .ecn_ce_marks
            .fetch_add(ce_marks, Ordering::Relaxed);
        self.tracker
            .ecn_acked_packets
            .fetch_add(acked_packets, Ordering::Relaxed);
    }

    pub(crate) fn note_rtt(&self, rtt: Duration) {
        self.tracker.rtt_us.store(
            u64::try_from(rtt.as_micros()).unwrap_or(u64::MAX),
            Ordering::Relaxed,
        );
    }

    pub(crate) fn next_probe(
        &self,
        now: Instant,
        datagram_rtp_len_max: usize,
    ) -> DownlinkProbeDecision {
        self.tracker.next_probe(now, datagram_rtp_len_max)
    }

    pub(crate) fn rtt(&self) -> Option<Duration> {
        self.tracker.rtt()
    }

    pub(crate) fn set_protection_share(&self, share: f64, now: Instant) {
        let permille = (share.clamp(0.0, PROTECTION_SHARE_MAX) * 1_000.0).round() as u64;
        let measured = self.tracker.micros(now).0;
        assert!(permille < PROTECTION_PERMILLE_SPAN);
        assert!(measured < u64::MAX / PROTECTION_PERMILLE_SPAN);
        let packed = measured * PROTECTION_PERMILLE_SPAN + permille;
        self.tracker.protection.store(packed, Ordering::Relaxed);
        self.tracker
            .protection_held
            .store(packed, Ordering::Relaxed);
    }

    pub(crate) fn clear_protection_share(&self) {
        self.tracker.protection.store(0, Ordering::Relaxed);
    }

    pub(crate) fn take_feedback_loss(&self) -> (u64, u64) {
        (
            self.tracker.feedback_lost.swap(0, Ordering::Relaxed),
            self.tracker.feedback_received.swap(0, Ordering::Relaxed),
        )
    }

    pub(crate) fn same_downlink(&self, other: &Self) -> bool {
        Arc::ptr_eq(&self.tracker, &other.tracker)
    }
}

impl std::fmt::Debug for DownlinkTransportCcSender {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter.write_str("DownlinkTransportCcSender")
    }
}

pub(crate) struct DownlinkTransportCcSendAttempt {
    tracker: Arc<DownlinkTransportCcTracker>,
    sequence: u16,
    settled: bool,
}

impl DownlinkTransportCcSendAttempt {
    pub(crate) fn extension(&self) -> RtpOneByteHeaderExtension {
        transport_cc_extension(self.sequence).expect("transport-cc extension for valid sequence")
    }

    pub(crate) fn commit(self, now: Instant, packet_bytes: usize) -> bool {
        self.commit_with_probe_source(now, packet_bytes, None)
    }

    pub(crate) fn commit_with_probe_source(
        mut self,
        now: Instant,
        packet_bytes: usize,
        source: Option<DownlinkProbeSource>,
    ) -> bool {
        let probing = self
            .tracker
            .record_send(self.sequence, now, packet_bytes, source);
        self.settled = true;
        probing
    }

    pub(crate) fn abort(mut self) {
        self.tracker.record_unsent(self.sequence);
        self.settled = true;
    }
}

impl Drop for DownlinkTransportCcSendAttempt {
    fn drop(&mut self) {
        if self.settled {
            return;
        }
        self.tracker.record_unsent(self.sequence);
        self.settled = true;
    }
}

impl std::fmt::Debug for DownlinkTransportCcSendAttempt {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("DownlinkTransportCcSendAttempt")
            .field("sequence", &self.sequence)
            .finish()
    }
}

#[derive(Debug, Clone, Copy)]
struct FeedbackThroughput {
    measured_bps: Option<u32>,
    capacity_sample_bps: Option<u32>,
}

struct FeedbackRecovery {
    timeout: Instant,
    last_loss: Option<Instant>,
}

impl FeedbackRecovery {
    fn active(&self, now: Instant) -> bool {
        now.saturating_duration_since(self.timeout) <= DOWNLINK_ALLOCATION_PROBE_DEADLINE
    }

    fn defers_probe(&self, now: Instant) -> bool {
        self.active(now)
            && self.last_loss.is_some_and(|at| {
                now.saturating_duration_since(at) < DOWNLINK_PROBE_QUIET_AFTER_LOSS
            })
    }

    fn can_revalidate(&self, started_at: Instant, now: Instant) -> bool {
        self.active(now)
            && self.timeout <= started_at
            && self.last_loss.is_some_and(|at| at < started_at)
    }
}

const CAMERA_KEYFRAME_OVERLAP: Duration = Duration::from_millis(200);
const CAMERA_BURST_FEEDBACK_LIMIT: Duration = Duration::from_secs(1);
const CAMERA_BURST_RED_LIMIT: Duration = Duration::from_millis(1_800);
const CAMERA_BURST_COOLDOWN: Duration = Duration::from_secs(2);
const QUEUED_FEEDBACK_AGE_MAX_US: u64 = 120_000;
const CAMERA_BURST_MIN_BYTES: u64 = 8_000;

#[derive(Default)]
struct CameraKeyframes {
    collecting: Option<CameraPair>,
    last_burst: Option<Instant>,
    congested: bool,
}

struct CameraPair {
    start: Instant,
    first_ssrc: u32,
    second_ssrc: Option<u32>,
    first_bytes: u64,
    second_bytes: u64,
}

impl CameraKeyframes {
    fn observe(&mut self, ssrc: u32, bytes: usize, capacity_bps: u32, now: Instant) {
        if self
            .last_burst
            .is_some_and(|at| now.saturating_duration_since(at) < CAMERA_BURST_COOLDOWN)
        {
            return;
        }
        if self
            .collecting
            .as_ref()
            .is_none_or(|pair| now.saturating_duration_since(pair.start) > CAMERA_KEYFRAME_OVERLAP)
        {
            self.collecting = Some(CameraPair {
                start: now,
                first_ssrc: ssrc,
                second_ssrc: None,
                first_bytes: 0,
                second_bytes: 0,
            });
        }
        let pair = self
            .collecting
            .as_mut()
            .expect("the current keyframe opened a collection");
        let bytes = u64::try_from(bytes).expect("a bounded media packet fits u64");
        if ssrc == pair.first_ssrc {
            pair.first_bytes = pair.first_bytes.saturating_add(bytes);
        } else if ssrc == *pair.second_ssrc.get_or_insert(ssrc) {
            pair.second_bytes = pair.second_bytes.saturating_add(bytes);
        }
        let total_bits = pair
            .first_bytes
            .saturating_add(pair.second_bytes)
            .saturating_mul(8);
        if pair.first_bytes.min(pair.second_bytes) >= CAMERA_BURST_MIN_BYTES
            && total_bits >= u64::from(capacity_bps).div_ceil(4)
        {
            self.last_burst = Some(now);
            self.collecting = None;
            self.congested = false;
        }
    }

    fn send_primary_only(&self, now: Instant) -> bool {
        self.last_burst
            .is_some_and(|at| now.saturating_duration_since(at) < CAMERA_BURST_RED_LIMIT)
    }

    fn account_for_streams(
        &mut self,
        observation: &mut TransportCcDelayObservation,
        ce_marks: u64,
        now: Instant,
        micros: Micros,
    ) {
        let Some(started) = self.last_burst else {
            return;
        };
        let elapsed = now.saturating_duration_since(started);
        if self.congested || elapsed >= CAMERA_BURST_FEEDBACK_LIMIT + CAMERA_KEYFRAME_OVERLAP {
            return;
        }
        let age = observation
            .propagation_sent_us
            .and_then(|sent| u64::try_from(sent).ok())
            .and_then(|sent| micros.0.checked_sub(sent));
        if observation.not_received > 0
            || ce_marks > 0
            || age.is_some_and(|age| age > QUEUED_FEEDBACK_AGE_MAX_US)
        {
            self.congested = true;
        } else if observation.overuse
            && (elapsed < CAMERA_BURST_FEEDBACK_LIMIT
                || !observation.reordering
                    && observation.rates.is_some_and(|rate| {
                        rate.sent_bps > 0
                            && u64::from(rate.received_bps) * 10 >= u64::from(rate.sent_bps) * 9
                    }))
            && age.is_some_and(|age| Duration::from_micros(age) <= elapsed)
            && observation.received > 0
        {
            observation.overuse = false;
            observation.held = true;
        }
    }
}

const DOWNLINK_DELAY_CONFIRMATION: Duration = Duration::from_millis(200);
const LIGHT_DOWNLINK_MAX_AGE_US: u64 = 50_000;

#[derive(Default)]
struct DownlinkDelayStep {
    last_delivery: Option<Instant>,
    last_age: Option<(Instant, u64)>,
    after_pause: bool,
    last_light_delivery: Option<Instant>,
    last_pressure: Option<Instant>,
    started: Option<Instant>,
}

impl DownlinkDelayStep {
    fn observe(
        &mut self,
        observation: &mut TransportCcDelayObservation,
        target_bps: u32,
        ce_marks: u64,
        now: Instant,
        micros: Micros,
    ) {
        let age = observation
            .propagation_sent_us
            .and_then(|sent| u64::try_from(sent).ok())
            .and_then(|sent| micros.0.checked_sub(sent));
        self.hold_short_delay(observation, target_bps, ce_marks, now, age);
        self.confirm_delivery(observation, target_bps, now, age);
    }

    fn confirm_delivery(
        &mut self,
        observation: &mut TransportCcDelayObservation,
        target_bps: u32,
        now: Instant,
        age: Option<u64>,
    ) {
        let previous = self.last_delivery.take();
        if observation.received < 5
            || age.is_none_or(|us| us > LIGHT_DOWNLINK_MAX_AGE_US)
            || self
                .last_pressure
                .is_some_and(|at| now.saturating_duration_since(at) < PROTECTION_WINDOW)
        {
            return;
        }
        let Some(rate) = observation.rates else {
            return;
        };
        if matches!(rate.sent_bps, 0 | u32::MAX) {
            return;
        }
        if u64::from(rate.received_bps) * 10 < u64::from(rate.sent_bps) * 7 {
            if age.is_some_and(|us| us <= LIGHT_DOWNLINK_MAX_AGE_US / 2)
                && u64::from(rate.received_bps) * 10 >= u64::from(target_bps) * 9
                && u64::from(rate.sent_bps) <= u64::from(target_bps) * 2
            {
                self.last_delivery = previous;
            }
            return;
        }
        self.last_delivery = Some(now);
        let delivered = rate.received_bps.min(rate.sent_bps).min(target_bps);
        if observation.overuse
            && previous.is_some_and(|at| {
                now > at && now.duration_since(at) <= super::TRANSPORT_CC_FEEDBACK_INTERVAL * 2
            })
            && u64::from(delivered) * 10 >= u64::from(target_bps) * 7
            && let Some(ack) = observation.acknowledged_bps
            && ack > 0
            && ack < delivered
        {
            observation.acknowledged_bps = Some(delivered);
        }
    }

    fn hold_short_delay(
        &mut self,
        observation: &mut TransportCcDelayObservation,
        target_bps: u32,
        ce_marks: u64,
        now: Instant,
        age: Option<u64>,
    ) {
        let previous = self.last_age;
        self.last_age = age.map(|age| (now, age));
        let spacing = previous.map(|(at, _)| now.saturating_duration_since(at));
        let interval = super::TRANSPORT_CC_FEEDBACK_INTERVAL;
        let resumed =
            spacing.is_some_and(|gap| gap >= interval * 2 && gap <= DOWNLINK_DELAY_CONFIRMATION);
        let follow_up =
            self.after_pause && spacing.is_some_and(|gap| gap <= interval + interval / 2);
        self.after_pause = resumed;
        if ce_marks != 0 || observation.not_received != 0 || observation.reordering {
            self.last_pressure = Some(now);
        }
        let last_delivery = self.last_light_delivery;
        let recent_delivery = last_delivery
            .is_some_and(|at| now.saturating_duration_since(at) <= DOWNLINK_DELAY_CONFIRMATION);
        if observation.received >= 2
            && age.is_some_and(|age| age <= LIGHT_DOWNLINK_MAX_AGE_US)
            && let (Some(rate), Some(ack)) = (observation.rates, observation.acknowledged_bps)
            && ack > 0
            && rate.sent_bps > 0
            && ack.max(rate.sent_bps) <= target_bps / 8
            && u64::from(rate.received_bps) * 10 >= u64::from(rate.sent_bps) * 9
        {
            self.last_light_delivery = Some(now);
        }
        if !observation.overuse {
            if !observation.held
                && self.started.is_some_and(|start| {
                    now.saturating_duration_since(start) >= DOWNLINK_DELAY_CONFIRMATION
                })
            {
                self.started = None;
            }
            return;
        }
        let started = *self.started.get_or_insert(now);
        if now.saturating_duration_since(started) >= DOWNLINK_DELAY_CONFIRMATION
            || self
                .last_pressure
                .is_some_and(|at| now.saturating_duration_since(at) < PROTECTION_WINDOW)
        {
            return;
        }
        let (Some(age), Some(ack)) = (age, observation.acknowledged_bps) else {
            return;
        };
        let light_path = recent_delivery && ack > 0 && ack <= target_bps / 8;
        if observation.received < 2 {
            if light_path
                && observation.received == 1
                && observation.rates.is_none()
                && age <= LIGHT_DOWNLINK_MAX_AGE_US
            {
                observation.overuse = false;
                observation.held = true;
            }
            return;
        }
        let Some(rate) = observation.rates else {
            return;
        };
        let resumed_light = light_path
            && resumed
            && rate.sent_bps <= target_bps / 8
            && Duration::from_micros(age) <= interval + interval / 2
            && spacing.is_some_and(|gap| Duration::from_micros(age) <= gap / 2)
            && u64::from(rate.received_bps) * 3 >= u64::from(rate.sent_bps) * 2;
        let follows_delivery = light_path
            && started == now
            && rate.sent_bps <= target_bps / 8
            && spacing.is_some_and(|gap| gap >= interval && gap <= interval * 2)
            && previous.is_some_and(|(at, previous_age)| {
                last_delivery == Some(at) && previous_age <= 20_000
            });
        let batched = (resumed || follow_up || follows_delivery)
            && age <= 20_000
            && u64::from(rate.received_bps) * 5 >= u64::from(rate.sent_bps) * 4;
        let light = age <= LIGHT_DOWNLINK_MAX_AGE_US
            && ack.max(rate.sent_bps) <= target_bps / 4
            && (batched || u64::from(rate.received_bps) * 10 >= u64::from(rate.sent_bps) * 9);
        let initial_batch = previous.is_none()
            && started == now
            && Duration::from_micros(age) <= DOWNLINK_DELAY_CONFIRMATION + interval * 2
            && observation.received >= 64
            && observation.sent_bytes.saturating_mul(8) >= u64::from(rate.sent_bps)
            && ack < rate.sent_bps
            && rate.sent_bps <= target_bps / 8
            && rate.received_bps > rate.sent_bps
            && rate.received_bps <= rate.sent_bps * 2;
        let draining = age <= QUEUED_FEEDBACK_AGE_MAX_US
            && rate.received_bps > rate.sent_bps
            && u64::from(rate.received_bps) * 10 >= u64::from(target_bps) * 9
            && previous.is_some_and(|(at, previous_age)| {
                now > at
                    && now.duration_since(at) <= DOWNLINK_DELAY_CONFIRMATION / 2
                    && previous_age.saturating_sub(age) >= 1_000
            });
        if ack > 0 && rate.sent_bps > 0 && (light || resumed_light || draining || initial_batch) {
            if follows_delivery && batched {
                self.last_light_delivery = Some(now);
            }
            observation.overuse = false;
            observation.held = true;
        }
    }
}

pub(super) struct DownlinkEstimate {
    pub(super) estimator: CongestionEstimator,
    transport_cc: Arc<DownlinkTransportCcTracker>,
    transport_cc_feedback_fence: TransportCcFeedbackFence,
    feedback_guard: FeedbackGuard,
    feedback_recovery: Option<FeedbackRecovery>,
    last_allocation_at: Option<Instant>,
    allocation_probe_measured_bps: Option<u32>,
    allocation_probe: Option<DownlinkAllocationProbe>,
    padding_retry: Option<PaddingRetry>,
    probe_cluster_bps: Option<u32>,
    probe_cluster_id: u32,
    committed_bps: u32,
    probe_committed_bps: u32,
    committed_rise: Option<CommittedRise>,
    ceiling_unproven: bool,
    proven_bps: u32,
    proven_at: Option<Instant>,
    upgrade_proof: Option<UpgradeProof>,
    upgrade_proof_not_before: Option<Instant>,
    upgrade_proof_limited: bool,
    verified_demand_bps: u32,
    unverified_deadline: Option<Instant>,
    pub(super) plausibility: DownlinkPlausibility,
    pub(super) audio_red: AudioRedPolicy,
    pub(super) last_seen: Instant,
    fed: bool,
    delay_step: DownlinkDelayStep,
    camera_keyframes: CameraKeyframes,
}

impl Drop for DownlinkEstimate {
    fn drop(&mut self) {
        self.transport_cc.stop_probing();
    }
}

#[derive(Debug, Clone, Copy)]
pub(super) struct AllocationDemand {
    pub(super) demand_bps: u32,
    pub(super) video: bool,
    pub(super) observed: bool,
}

#[derive(Debug, Clone, Copy)]
pub(super) struct AllocationProbeDemand {
    pub(super) probe_bps: u32,
    pub(super) fundable_bps: u32,
    pub(super) padding: bool,
    pub(super) multiple_cameras: bool,
}

#[derive(Debug, Clone, Copy)]
struct CommittedRise {
    since: Instant,
    low_bps: u32,
}

#[derive(Debug, Clone, Copy)]
struct UpgradeProof {
    id: u32,
    bps: u32,
    started_at: Instant,
}

#[derive(Debug, Clone, Copy)]
struct DownlinkAllocationProbe {
    demand_bps: u32,
    cluster: Option<PaddingCluster>,
    started_at: Instant,
    delivered_bps: Option<u32>,
    passed_bps: Option<u32>,
}

#[derive(Debug, Clone, Copy)]
struct PaddingCluster {
    id: u32,
    bps: u32,
    retry: bool,
}

#[derive(Debug, Clone, Copy)]
enum PaddingRetry {
    Measured { at: Instant, passed_bps: u32 },
    Confirmed { at: Instant },
}

impl PaddingRetry {
    fn request(self, target: u32, demand: AllocationProbeDemand, now: Instant) -> Option<u32> {
        match self {
            Self::Measured { at, passed_bps }
                if target < demand.fundable_bps
                    && passed_bps > target
                    && passed_bps
                        <= demand.fundable_bps.saturating_add(demand.fundable_bps / 5)
                    && now.saturating_duration_since(at) < PADDING_RETRY_MAX_AGE =>
            {
                Some(
                    demand
                        .probe_bps
                        .min(passed_bps.max(target.saturating_add(target / 10))),
                )
            }
            Self::Confirmed { at } if now.saturating_duration_since(at) < PADDING_RETRY_SETTLE => {
                None
            }
            Self::Measured { .. } | Self::Confirmed { .. } => Some(demand.probe_bps),
        }
    }
}

impl DownlinkEstimate {
    pub(super) fn new(ceiling_bps: u32, now: Instant) -> Self {
        let mut estimate = Self::seeded(ceiling_bps, ceiling_bps, now);
        estimate.ceiling_unproven = true;
        estimate
    }

    pub(super) fn seeded(ceiling_bps: u32, initial_bps: u32, now: Instant) -> Self {
        let ceiling = channel_ceiling_bps(ceiling_bps);
        let initial = initial_bps.clamp(BITRATE_BPS_FLOOR, ceiling);
        let estimator = CongestionEstimator::new(initial, BITRATE_BPS_FLOOR, ceiling)
            .expect("the channel ceiling is at or above the estimator floor");
        Self {
            estimator,
            transport_cc: DownlinkTransportCcTracker::new(now),
            transport_cc_feedback_fence: TransportCcFeedbackFence::default(),
            feedback_guard: FeedbackGuard::new(),
            feedback_recovery: None,
            last_allocation_at: None,
            allocation_probe_measured_bps: None,
            allocation_probe: None,
            padding_retry: None,
            probe_cluster_bps: None,
            probe_cluster_id: 0,
            committed_bps: initial,
            probe_committed_bps: initial,
            committed_rise: None,
            ceiling_unproven: false,
            proven_bps: 0,
            proven_at: None,
            upgrade_proof: None,
            upgrade_proof_not_before: None,
            upgrade_proof_limited: false,
            verified_demand_bps: 0,
            unverified_deadline: None,
            plausibility: DownlinkPlausibility::default(),
            audio_red: AudioRedPolicy::new(),
            last_seen: now,
            fed: false,
            delay_step: DownlinkDelayStep::default(),
            camera_keyframes: CameraKeyframes::default(),
        }
    }

    pub(super) fn reseed(&mut self, ceiling_bps: u32, initial_bps: u32) -> bool {
        if self.fed {
            return false;
        }
        let ceiling = channel_ceiling_bps(ceiling_bps);
        let initial = initial_bps.clamp(BITRATE_BPS_FLOOR, ceiling);
        self.estimator = CongestionEstimator::new(initial, BITRATE_BPS_FLOOR, ceiling)
            .expect("the channel ceiling is at or above the estimator floor");
        self.committed_bps = initial;
        self.probe_committed_bps = initial;
        self.committed_rise = None;
        self.ceiling_unproven = false;
        self.feedback_recovery = None;
        true
    }

    pub(super) fn rtt(&self) -> Option<Duration> {
        self.transport_cc.rtt()
    }

    pub(super) fn allocation_recompute_due(&mut self, now: Instant) -> bool {
        if self.last_allocation_at.is_some_and(|last| {
            elapsed_since(now, last, "video allocation clock moved backwards")
                < VIDEO_ALLOCATION_RECOMPUTE_INTERVAL
        }) {
            return false;
        }
        self.last_allocation_at = Some(now);
        true
    }

    pub(super) fn note_camera_keyframe(&mut self, ssrc: u32, bytes: usize, now: Instant) {
        if now.saturating_duration_since(self.transport_cc.epoch) < CAMERA_BURST_FEEDBACK_LIMIT {
            return;
        }
        let allocated = self.allocation_bps();
        let capacity_bps = self
            .estimator
            .measured_throughput_bps()
            .map_or(allocated, |bps| bps.min(allocated));
        self.camera_keyframes
            .observe(ssrc, bytes, capacity_bps, now);
    }

    pub(super) fn needs_primary_audio(&self, conserve_audio: bool, now: Instant) -> bool {
        self.burst_needs_primary_audio(now) || (conserve_audio && self.audio_red.clean(now))
    }

    fn burst_needs_primary_audio(&self, now: Instant) -> bool {
        self.camera_keyframes.send_primary_only(now)
            || self.camera_keyframes.last_burst.is_some_and(|start| {
                now.saturating_duration_since(start) < CAMERA_BURST_RED_LIMIT * 2
                    && self.transport_cc.micros(now).0
                        < self
                            .transport_cc
                            .camera_backlog_until_us
                            .load(Ordering::Relaxed)
            })
    }

    pub(super) fn transport_cc_for_egress(
        &mut self,
        keyframe: bool,
        now: Instant,
    ) -> Option<DownlinkTransportCcSender> {
        self.last_seen = now;
        if keyframe {
            return None;
        }
        Some(DownlinkTransportCcSender {
            tracker: Arc::clone(&self.transport_cc),
        })
    }

    fn committed_target_bps(&self) -> u32 {
        self.committed_bps.min(self.estimator.target_bps())
    }

    pub(super) fn audio_reserve_budget_bps(&self, estimate_bps: u32, need_bps: u64) -> u32 {
        let estimate_bps = match self.estimator.overuse_capacity_bps() {
            Some(capacity_bps) if self.allocation_probe.is_none() => {
                estimate_bps.min(capacity_bps.max(self.probe_committed_bps))
            }
            _ => estimate_bps,
        };
        let confirmed = self.committed_target_bps();
        if self.audio_red.strips()
            && u64::from(confirmed) < need_bps
            && self
                .allocation_probe
                .is_some_and(|probe| probe.cluster.is_some())
        {
            estimate_bps.min(confirmed)
        } else {
            estimate_bps
        }
    }

    pub(super) fn allocation_bps(&self) -> u32 {
        let target_bps = self.committed_target_bps();
        let Some(probe_bps) = self.estimator.allocation_probe_bps() else {
            return target_bps;
        };
        let funded_bps = self.allocation_probe.map_or(probe_bps, |probe| {
            probe_bps
                .min(probe.demand_bps)
                .min(probe.passed_bps.unwrap_or(u32::MAX))
        });
        funded_bps.max(target_bps)
    }

    pub(super) fn upgrade_bps(&self, padding: bool) -> u32 {
        let allocation_bps = self.allocation_bps();
        if !padding || !self.ceiling_unproven {
            return allocation_bps;
        }
        self.proven_bps
            .max(self.estimator.link_capacity_bps().unwrap_or(0))
            .min(allocation_bps)
    }

    pub(super) fn request_upgrade_proof(&mut self, demand_bps: u32, now: Instant) {
        self.settle_upgrade_proof(now);
        if !self.ceiling_unproven
            || self.upgrade_proof.is_some()
            || self.allocation_probe.is_some()
            || self.estimator.allocation_probe_active()
            || self
                .upgrade_proof_not_before
                .is_some_and(|not_before| now < not_before)
            || self
                .feedback_recovery
                .as_ref()
                .is_some_and(|recovery| recovery.defers_probe(now))
        {
            return;
        }
        let proven_bps = self.upgrade_bps(true);
        let probe_bps = if self.upgrade_proof_limited {
            demand_bps.min(proven_bps.saturating_mul(2))
        } else {
            demand_bps
        }
        .min(self.estimator.target_bps());
        if probe_bps <= proven_bps {
            return;
        }
        self.probe_cluster_id = self.probe_cluster_id.wrapping_add(1);
        self.transport_cc.start_probe_cluster(
            self.probe_cluster_id,
            probe_bps,
            PaddingWindow::Full(probe_cluster_duration(probe_bps)),
        );
        self.upgrade_proof = Some(UpgradeProof {
            id: self.probe_cluster_id,
            bps: probe_bps,
            started_at: now,
        });
    }

    fn settle_upgrade_proof(&mut self, now: Instant) {
        let Some(proof) = self.upgrade_proof else {
            return;
        };
        let reached = match self.transport_cc.take_probe_cluster_result(proof.id) {
            Some(passed_bps) => {
                passed_bps.is_some_and(|passed_bps| probe_cluster_reached(passed_bps, proof.bps))
            }
            None if elapsed_since(now, proof.started_at, "upgrade proof clock moved backwards")
                < DOWNLINK_ALLOCATION_PROBE_DEADLINE =>
            {
                return;
            }
            None => false,
        };
        self.upgrade_proof = None;
        if reached {
            self.prove(proof.bps, now);
            self.upgrade_proof_limited = false;
            self.upgrade_proof_not_before = None;
            return;
        }
        self.upgrade_proof_limited = true;
        self.upgrade_proof_not_before = proof.started_at.checked_add(UPGRADE_PROOF_RETRY);
    }

    pub(super) fn video_protection_share(&self, now: Instant) -> f64 {
        self.transport_cc.protection_share(now)
    }

    pub(super) fn video_protection(&self, now: Instant) -> VideoProtection {
        let running = self.video_protection_share(now);
        VideoProtection {
            running,
            resuming: self.transport_cc.held_protection_share(now).max(running),
        }
    }

    pub(super) fn request_allocation_probe(
        &mut self,
        demand: AllocationProbeDemand,
        now: Instant,
    ) -> u32 {
        let AllocationProbeDemand {
            probe_bps,
            fundable_bps,
            padding,
            multiple_cameras,
        } = demand;
        assert!(padding || probe_bps == fundable_bps);
        self.settle_allocation_probe(now);
        let micros = self.transport_cc.micros(now);
        if self
            .feedback_recovery
            .as_ref()
            .is_some_and(|recovery| recovery.defers_probe(now))
        {
            return self.allocation_bps();
        }
        let limited = self.estimator.allocation_probe_limited();
        let requested = match self.padding_retry {
            Some(retry) if limited && padding => {
                let Some(rate) = retry.request(self.estimator.target_bps(), demand, now) else {
                    return self.allocation_bps();
                };
                rate
            }
            _ => probe_bps,
        };
        let target = self.estimator.target_bps();
        let funded = u64::from(target) * 100 >= u64::from(fundable_bps) * 105;
        let compact = limited
            && padding
            && fundable_bps > 0
            && (funded || (multiple_cameras && target.saturating_mul(2) >= fundable_bps));
        let probe_bps = if compact {
            let step = if funded { target / 2 } else { target / 4 };
            probe_bps.min(target.saturating_add(step))
        } else {
            probe_bps
        };
        let requested = requested.min(probe_bps);
        let Some(started_bps) = self
            .estimator
            .start_allocation_probe_with_retry(probe_bps, requested, micros)
        else {
            return self.allocation_bps();
        };
        let retry = requested < probe_bps && started_bps == requested;
        self.upgrade_proof = None;
        self.padding_retry = None;
        self.allocation_probe_measured_bps = None;
        self.probe_cluster_id = self.probe_cluster_id.wrapping_add(u32::from(padding));
        let cluster = (padding && limited).then_some(PaddingCluster {
            id: self.probe_cluster_id,
            bps: started_bps,
            retry,
        });
        self.allocation_probe = Some(DownlinkAllocationProbe {
            demand_bps: if retry {
                fundable_bps.min(started_bps)
            } else {
                fundable_bps
            },
            cluster,
            started_at: now,
            delivered_bps: None,
            passed_bps: None,
        });
        self.transport_cc.begin_probe_measurement(micros);
        if padding {
            let window = if compact {
                PaddingWindow::Compact
            } else if limited {
                PaddingWindow::Full(probe_cluster_duration(started_bps))
            } else {
                PaddingWindow::Full(DOWNLINK_PROBE_SUSTAINED_PADDING)
            };
            self.transport_cc
                .start_probe_cluster(self.probe_cluster_id, started_bps, window);
            self.probe_cluster_bps = Some(started_bps);
        }
        self.allocation_bps()
    }

    fn sync_probe_cluster(&mut self) {
        if self.probe_cluster_bps.is_none() {
            return;
        }
        if self.estimator.allocation_probe_bps().is_some() && self.allocation_probe.is_some() {
            return;
        }
        self.probe_cluster_bps = None;
        self.transport_cc.stop_probing();
    }

    pub(super) fn verify_allocation_demand(
        &mut self,
        demand: AllocationDemand,
        now: Instant,
    ) -> bool {
        let AllocationDemand {
            demand_bps,
            video,
            observed,
        } = demand;
        self.settle_allocation_probe(now);
        if !video {
            self.unverified_deadline = None;
            return true;
        }
        if demand_bps <= self.verified_demand_bps || (observed && self.can_deliver(demand_bps)) {
            self.verify_demand(demand_bps);
            return true;
        }
        let deadline = match self.unverified_deadline {
            Some(deadline) => deadline,
            None => {
                if self.verified_demand_bps == 0 {
                    self.estimator.reset_allocation_probe_backoff();
                }
                let deadline = now
                    .checked_add(DOWNLINK_ALLOCATION_PROBE_DEADLINE)
                    .expect("unverified downlink deadline fits the monotonic clock");
                self.unverified_deadline = Some(deadline);
                deadline
            }
        };
        if now < deadline {
            return false;
        }
        self.verify_demand(demand_bps);
        true
    }

    fn can_deliver(&self, demand_bps: u32) -> bool {
        self.estimator.target_bps() >= demand_bps
            || self
                .estimator
                .link_capacity_bps()
                .is_some_and(|capacity_bps| capacity_bps >= demand_bps)
    }

    fn verify_demand(&mut self, demand_bps: u32) {
        self.verified_demand_bps = self.verified_demand_bps.max(demand_bps);
        self.unverified_deadline = None;
    }

    fn settle_allocation_probe(&mut self, now: Instant) {
        if !self.settle_padding_cluster(now) {
            self.settle_allocation_probe_window(now);
        }
        self.sync_probe_cluster();
    }

    fn settle_padding_cluster(&mut self, now: Instant) -> bool {
        let Some(cluster) = self.allocation_probe.and_then(|probe| probe.cluster) else {
            return false;
        };
        let Some(passed_bps) = self
            .transport_cc
            .take_probe_cluster_result(cluster.id)
            .flatten()
        else {
            return false;
        };
        let probed = self.estimator.allocation_probe_bps().is_some()
            && probe_cluster_reached(passed_bps, cluster.bps);
        if !probed {
            if let Some(probe) = self.allocation_probe.as_mut() {
                probe.passed_bps = Some(passed_bps);
            }
            return false;
        }
        let micros = self.transport_cc.micros(now);
        self.allocation_probe_measured_bps = None;
        if cluster.retry {
            self.padding_retry = Some(PaddingRetry::Confirmed { at: now });
        }
        self.estimator
            .finish_allocation_probe_cluster(passed_bps, micros);
        self.finish_allocation_probe_verdict(true);
        true
    }

    fn probe_overlaps_clean_camera_streams(&self, now: Instant) -> bool {
        let (Some(probe), Some(burst)) = (self.allocation_probe, self.camera_keyframes.last_burst)
        else {
            return false;
        };
        !self.camera_keyframes.congested
            && probe.started_at <= burst
            && now
                .checked_duration_since(burst)
                .is_some_and(|age| age < CAMERA_BURST_FEEDBACK_LIMIT)
            && self
                .delay_step
                .last_pressure
                .is_none_or(|pressure| pressure < burst)
    }

    fn settle_allocation_probe_window(&mut self, now: Instant) {
        if !self.estimator.allocation_probe_active() {
            return;
        }
        let micros = self.transport_cc.micros(now);
        let padded = self
            .allocation_probe
            .is_some_and(|probe| probe.cluster.is_some());
        if let Some(probe) = self.allocation_probe
            && self
                .feedback_recovery
                .as_ref()
                .is_some_and(|recovery| recovery.can_revalidate(probe.started_at, now))
            && self.transport_cc.probe_measurement_complete()
        {
            self.feedback_recovery = None;
            let state = self.transport_cc.lock_state();
            self.estimator
                .revalidate_stalled_loss(&state.history, probe.demand_bps);
        }
        if self.estimator.allocation_probe_settle_due(micros) {
            let congested = self.estimator.allocation_probe_bps().is_none();
            let window_open = !self.transport_cc.probe_measurement_complete()
                && self.allocation_probe.is_some_and(|probe| {
                    elapsed_since(
                        now,
                        probe.started_at,
                        "allocation probe clock moved backwards",
                    ) < DOWNLINK_ALLOCATION_PROBE_DEADLINE
                });
            if congested && window_open {
                return;
            }
            let window_bps = self
                .transport_cc
                .take_probe_measurement()
                .max(self.allocation_probe_measured_bps.take());
            if padded && !congested {
                let raised_bps = window_bps.filter(|window| *window > self.estimator.target_bps());
                self.estimator.ground_allocation_probe(raised_bps, micros);
                self.finish_allocation_probe_verdict(window_bps.is_some());
                return;
            }
            let delivered_bps = self.allocation_probe.and_then(|probe| probe.delivered_bps);
            let measured_bps = match (congested, padded) {
                (true, true) => {
                    let probed = self.allocation_probe.and_then(|probe| probe.passed_bps);
                    let ceiling = probed.map(|rate| rate.max(self.estimator.target_bps()));
                    window_bps
                        .max(delivered_bps)
                        .map(|rate| rate.min(ceiling.unwrap_or(rate)))
                }
                (true, false) => window_bps.or(delivered_bps),
                (false, _) => window_bps,
            };
            let measured_bps = measured_bps.filter(|rate| {
                !(congested
                    && padded
                    && *rate < self.estimator.target_bps()
                    && self.probe_overlaps_clean_camera_streams(now))
            });
            self.estimator.finish_allocation_probe(measured_bps, micros);
            self.finish_allocation_probe_verdict(!congested || measured_bps.is_some());
            return;
        }
        if !self.transport_cc.probe_measurement_complete() {
            return;
        }
        let measured_bps = self.transport_cc.take_probe_measurement();
        if measured_bps.is_some_and(|measured| self.estimator.allocation_probe_reached(measured)) {
            self.allocation_probe_measured_bps = None;
            self.estimator.finish_allocation_probe(measured_bps, micros);
            self.finish_allocation_probe_verdict(true);
            return;
        }
        self.allocation_probe_measured_bps = self.allocation_probe_measured_bps.max(measured_bps);
        self.transport_cc.begin_probe_measurement(micros);
    }

    fn commit_capacity(&mut self, now: Instant) {
        let target_bps = self.estimator.target_bps();
        self.probe_committed_bps = self.probe_committed_bps.min(target_bps);
        if target_bps < self.committed_bps {
            self.ceiling_unproven = false;
        }
        self.proven_bps = self.proven_bps.min(target_bps);
        self.settle_upgrade_proof(now);
        if target_bps <= self.committed_bps {
            self.committed_bps = target_bps;
            self.committed_rise = None;
            return;
        }
        let rise = self.committed_rise.get_or_insert(CommittedRise {
            since: now,
            low_bps: target_bps,
        });
        rise.low_bps = rise.low_bps.min(target_bps);
        if elapsed_since(now, rise.since, "committed capacity clock moved backwards")
            < COMMITTED_CAPACITY_SUSTAIN
        {
            return;
        }
        self.committed_bps = rise.low_bps;
        self.committed_rise = Some(CommittedRise {
            since: now,
            low_bps: target_bps,
        });
    }

    fn prove(&mut self, bps: u32, now: Instant) {
        if bps > self.proven_bps {
            self.proven_bps = bps;
            self.proven_at = Some(now);
        }
    }

    fn keyframe_capacity_bps(&self, link_capacity_bps: Option<u32>, now: Instant) -> Option<u32> {
        let fresh = self.proven_at.is_some_and(|at| {
            elapsed_since(now, at, "proven capacity clock moved backwards")
                < PROVEN_KEYFRAME_CAPACITY_HOLD
        });
        link_capacity_bps.max(fresh.then_some(self.proven_bps))
    }

    fn finish_allocation_probe_verdict(&mut self, verdict: bool) {
        self.ceiling_unproven = false;
        if verdict {
            self.committed_bps = self.committed_bps.max(self.estimator.target_bps());
            self.probe_committed_bps = self.probe_committed_bps.max(self.estimator.target_bps());
            self.committed_rise = None;
        }
        let Some(probe) = self.allocation_probe.take() else {
            return;
        };
        if let Some(probed) = probe.passed_bps {
            self.padding_retry = Some(PaddingRetry::Measured {
                at: probe.started_at,
                passed_bps: probed,
            });
        }
        if verdict && self.unverified_deadline.is_some() {
            self.verify_demand(probe.demand_bps);
        }
    }

    pub(super) fn pacing(&mut self, now: Instant) -> DownlinkPacing {
        self.poll_feedback_guard(now);
        self.settle_allocation_probe(now);
        let allocation_bps = self.allocation_bps();
        let micros = self.transport_cc.micros(now);
        let cadence = self.estimator.poll_cadence(micros);
        let media = cadence.media_pacing(allocation_bps);
        DownlinkPacing {
            pacing_bps: media.pacing_bps,
            window_bps: media.window_bps,
            keyframe_bps: keyframe_pacing_bps(
                media.pacing_bps,
                self.keyframe_capacity_bps(cadence.link_capacity_bps, now),
            ),
        }
    }

    pub(super) fn observe_delay_feedback(
        &mut self,
        base_sequence: u16,
        reference_time_64ms: u32,
        feedback_count: u8,
        statuses: &[TransportCcPacketStatus],
        now: Instant,
    ) -> Option<u32> {
        if !self.transport_cc_feedback_fence.accept(feedback_count) {
            return None;
        }
        let feedback = TransportCcFeedbackRef {
            sender_ssrc: 0,
            base_sequence,
            packet_status_count: u16::try_from(statuses.len())
                .expect("transport-cc feedback status count exceeds wire width"),
            reference_time_64ms,
            feedback_count,
            statuses,
        };
        let (observation, throughput) = self.transport_cc.observe_feedback(&feedback);
        let measured_throughput_bps = throughput.measured_bps;
        let micros = self.transport_cc.micros(now);
        if let Some(rtt) = self.transport_cc.rtt() {
            self.estimator.set_rtt(rtt);
        }
        self.feedback_guard
            .on_feedback(micros, observation.received, observation.not_received);
        let (ce_marks, acked_packets) = self.transport_cc.take_ecn();
        if ce_marks > 0
            || self
                .feedback_recovery
                .as_ref()
                .is_some_and(|recovery| !recovery.active(now))
        {
            self.feedback_recovery = None;
        } else if observation.not_received > 0
            && let Some(recovery) = self.feedback_recovery.as_mut()
        {
            recovery.last_loss = Some(now);
        }
        if ce_marks > 0 || acked_packets > 0 {
            self.estimator.observe_ecn(ce_marks, acked_packets, micros);
        }
        self.audio_red
            .observe_loss(observation.received, observation.not_received, now);
        self.estimator
            .observe_feedback_throughput(measured_throughput_bps, throughput.capacity_sample_bps);
        if let Some(measured_bps) = measured_throughput_bps
            && let Some(probe) = self.allocation_probe.as_mut()
        {
            probe.delivered_bps = Some(measured_bps);
        }
        let mut observation = observation;
        self.camera_keyframes
            .account_for_streams(&mut observation, ce_marks, now, micros);
        self.delay_step.observe(
            &mut observation,
            self.estimator.target_bps(),
            ce_marks,
            now,
            micros,
        );
        self.estimator
            .observe_transport_cc_delay(observation, micros);
        self.mark_feedback(now);
        self.settle_allocation_probe(now);
        self.commit_capacity(now);
        self.estimator.poll_cadence(self.transport_cc.micros(now));
        Some(self.allocation_bps())
    }

    pub(super) fn observe_remb_feedback(&mut self, bitrate_bps: u32, now: Instant) -> u32 {
        self.estimator
            .observe_receiver_estimate_bitrate(bitrate_bps);
        self.mark_feedback(now);
        self.settle_allocation_probe(now);
        self.commit_capacity(now);
        self.allocation_bps()
    }

    pub(super) fn observe_loss_feedback(&mut self, fraction_lost: u8, now: Instant) -> u32 {
        if fraction_lost > 0 {
            match self.feedback_recovery.as_mut() {
                Some(recovery) if recovery.active(now) => recovery.last_loss = Some(now),
                _ => self.feedback_recovery = None,
            }
            self.delay_step.last_pressure = Some(now);
        }
        self.plausibility.observe_loss(fraction_lost, now);
        self.estimator.observe_loss_fraction(fraction_lost);
        self.mark_feedback(now);
        self.settle_allocation_probe(now);
        self.commit_capacity(now);
        self.allocation_bps()
    }

    fn mark_feedback(&mut self, now: Instant) {
        self.last_seen = now;
        self.fed = true;
    }

    fn poll_feedback_guard(&mut self, now: Instant) {
        if self.transport_cc.circuit_broken.load(Ordering::Relaxed) {
            return;
        }
        if let Some(sent) = self.transport_cc.awaiting_feedback_since() {
            self.feedback_guard.on_sent(sent);
        }
        let micros = self.transport_cc.micros(now);
        loop {
            match self.feedback_guard.poll(micros) {
                FeedbackVerdict::Steady => return,
                FeedbackVerdict::Halve => {
                    self.feedback_recovery = Some(FeedbackRecovery {
                        timeout: now,
                        last_loss: None,
                    });
                    self.estimator.halve_for_feedback_timeout(micros);
                }
                FeedbackVerdict::Break(_) => {
                    self.transport_cc
                        .circuit_broken
                        .store(true, Ordering::Relaxed);
                    return;
                }
            }
        }
    }
}
