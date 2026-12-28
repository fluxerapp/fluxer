// SPDX-License-Identifier: AGPL-3.0-or-later

mod allocation;

use std::collections::VecDeque;
use std::time::Duration;

pub use allocation::{
    AUDIO_PACKETS_PER_SECOND, AUDIO_TARGET_FLOOR_BPS, AUDIO_TARGET_MAX_BPS, Allocation,
    AudioDemand, CAMERA_LAYER_PLANNED_BPS, DATAGRAM_OVERHEAD_DEFAULT_BYTES,
    DATAGRAM_OVERHEAD_MAX_BYTES, LayerDemand, PROTECTION_PERMILLE_MAX, STREAM_BITRATE_MAX_BPS,
    TRACK_TARGETS_MAX, TrackTarget, VIDEO_FLOOR_PACKETS_PER_SECOND, VIDEO_FLOOR_WIRE_MAX_BPS,
    VIDEO_LAYER_FLOOR_BPS, VIDEO_RESUME_HYSTERESIS_BPS, VideoUplink, allocate, allocation_order,
    audio_floor_wire_bps, demand_bps, floor_need_bps, layer_wanted, video_floor_wire_bps,
};
use fluxer_voice_protocol::rtp::congestion::{
    BITRATE_BPS_FLOOR, CongestionCadence, CongestionEstimator, DEFAULT_CEILING_BPS,
    MEDIA_PACING_PERCENT, TransportCcDelayObservation, TransportCcSendHistory,
};
use fluxer_voice_protocol::rtp::feedback_guard::{
    CIRCUIT_BREAKER_SILENCE, CircuitBreak, FeedbackGuard, FeedbackVerdict,
};
use fluxer_voice_protocol::rtp::probe_controller::{
    PROBE_PACKET_BYTES_MIN, ProbeBudget, ProbeSend,
};
use fluxer_voice_protocol::rtp::rtcp_transport_cc::{
    CAMERA_FEEDBACK_INTERVAL_US, CAMERA_FEEDBACK_PACKETS, TransportCcFeedbackRef,
};

use crate::ClientConfig;
use crate::clock::Micros;
use crate::clock::deadline_after;
use crate::migrate::{LINK_SLOTS, PathRole};
use crate::send::FeedbackLoss;
use crate::send::ladder::{CAMERA_BACKUP_LAYER, is_camera_backup_layer};
use crate::session::{
    AudioSource, LayerLimit, MediaTrack, SinkWant, SourceLimit, SsrcKind, VideoTrack,
};

pub const DEFAULT_UPLINK_CEILING_BPS: u32 = DEFAULT_CEILING_BPS;

pub const UPLINK_CEILING_BPS_MIN: u32 = BITRATE_BPS_FLOOR;

const FEEDBACK_RTT_SAMPLES: usize = 32;

pub const UPLINK_INITIAL_BPS: u32 = 2_500_000;

pub const UPLINK_LINK_RESET_BPS: u32 = 300_000;

pub const TARGET_REPORT_INTERVAL: Duration = Duration::from_millis(500);

pub const TARGET_CHANGE_PERMILLE_MIN: u64 = 80;

pub const SOURCE_SENDING_WINDOW: Duration = Duration::from_secs(1);

pub const REMB_ADVICE_STALE: Duration = Duration::from_secs(5);

pub const UPLINK_TRANSPORT_CC_HISTORY: usize = 4_096;

pub const UPLINK_PROBE_DATAGRAM_LEN: usize = UPLINK_PROBE_HEADER_LEN + 255;

pub const UPLINK_PROBE_HEADER_LEN: usize = 1 + 12 + 8;

const _: () = assert!(UPLINK_PROBE_HEADER_LEN < PROBE_PACKET_BYTES_MIN);

pub const SUSPENDED_PADDING_PERCENT: u64 = 100;

const LAYER_PADDING_PERCENT: u64 = 90;

pub const RESUME_DELIVERED_PERCENT: u64 = 90;

pub const RESUME_PROBATION: Duration = Duration::from_secs(10);

pub const RESUME_BACKOFF_INITIAL: Duration = Duration::from_micros(RESUME_BACKOFF_INITIAL_US);

pub const RESUME_BACKOFF_MAX: Duration = Duration::from_micros(RESUME_BACKOFF_MAX_US);

const RTT_BACKOFF_LIMIT: Duration = Duration::from_secs(1);

const RTT_BACKOFF_INTERVAL: Duration = Duration::from_secs(1);

const RTT_BACKOFF_PERMILLE: u32 = 800;

const CAPACITY_DROP_MIN_BPS: u32 = 1_000_000;
const CAPACITY_DROP_KEEP_PERMILLE: u64 = 550;
const CAPACITY_DROP_RECOVERY_BPS: u32 = 500_000;
const CAPACITY_DROP_QUEUE_WINDOW: Duration = Duration::from_secs(2);
const CAPACITY_DROP_FAST_QUEUE: Duration = Duration::from_millis(70);
const CAPACITY_DROP_LOSS_RECOVERY: Duration = Duration::from_secs(30);
const CAPACITY_DROP_DRAIN_MAX: Duration = Duration::from_secs(6);
const CAPACITY_DROP_HEADROOM_BPS: u64 = 40_000;

const RESUME_BACKOFF_INITIAL_US: u64 = 5_000_000;
const RESUME_BACKOFF_MAX_US: u64 = 40_000_000;

const RESUME_CLEAR_WINDOW_US: u64 = 1_000_000;

const RESUME_CLEAR_TARGET_FACTOR: u64 = 2;

const CLEAR_LOSS_PACKETS_MIN: u64 = 100;

const IMPAIRMENT_LOSS_WINDOW_PACKETS: u64 = 300;

const CLEAR_LOSS_PERMILLE: u64 = 20;

pub const PADDING_DEBT_WINDOW: Duration = Duration::from_millis(500);

struct CapacityDrop {
    at: Micros,
    single_report: Option<(Micros, u64)>,
    queued: bool,
    shortfall_since: Option<Micros>,
    delivered: VecDeque<(Micros, u64)>,
}

impl CapacityDrop {
    fn new(at: Micros) -> Self {
        Self {
            at,
            single_report: None,
            queued: false,
            shortfall_since: None,
            delivered: VecDeque::new(),
        }
    }

    fn observe(&mut self, feedback: &TransportCcDelayObservation, now: Micros) {
        const REPORT_LIMIT: usize = 64;
        if feedback.not_received > 0 || feedback.reordering {
            self.delivered.clear();
        } else if feedback.received > 0 && feedback.sent_bytes > 0 {
            if self.delivered.len() == REPORT_LIMIT {
                self.delivered.pop_front();
            }
            self.delivered.push_back((now, feedback.sent_bytes));
        }
    }

    fn delivered_bits(&self, now: Micros, window: Duration) -> u64 {
        self.delivered
            .iter()
            .rev()
            .take_while(|(at, _)| {
                now.checked_duration_since(*at)
                    .is_some_and(|age| age < window)
            })
            .map(|&(_, bytes)| bytes)
            .fold(0_u64, u64::saturating_add)
            .saturating_mul(8)
    }
}

#[derive(Clone, Copy)]
struct CameraDelivery {
    at: Micros,
    base_rtt_us: u64,
    delivered_bps: u32,
}

impl CameraDelivery {
    fn window_bytes(self, bps: u32) -> u64 {
        u64::from(bps) * self.base_rtt_us / 8_000_000
    }

    fn recent(self, now: Micros, interval: Duration) -> bool {
        now.checked_duration_since(self.at)
            .is_some_and(|age| age < interval)
    }
}

struct PathCongestion {
    history: Box<TransportCcSendHistory<UPLINK_TRANSPORT_CC_HISTORY>>,
    estimator: CongestionEstimator,
    measured: bool,
    feedback_rtts: VecDeque<Duration>,
    guard: FeedbackGuard,
    probe_budget: ProbeBudget,
    probe_cluster_id: Option<u32>,
    probe_due: Option<Micros>,
    probe_len: usize,
    clear_since: Option<Micros>,
    clear_probe_due: bool,
    move_probe_bps: Option<u32>,
    clear_lost: u64,
    clear_packets: u64,
    impairment_window: LossWindow,
    reordering: bool,
    capacity_drop: Option<CapacityDrop>,
    pending_camera_drop: Option<Micros>,
    camera_delivery: Option<CameraDelivery>,
    rtt_backoff: RttBackoff,
    overuse_at: Option<Micros>,
    quiet_since: Micros,
}

#[derive(Debug, Default)]
struct RttBackoff {
    min_rtt: Option<(Micros, Duration)>,
    propagation_rtt: Duration,
    updated_at: Option<Micros>,
    last_sent: Option<Micros>,
    dropped_at: Option<Micros>,
}

impl RttBackoff {
    fn on_sent(&mut self, now: Micros) {
        self.last_sent = Some(self.last_sent.map_or(now, |last| last.max(now)));
    }

    fn on_propagation_rtt(&mut self, rtt: Duration, now: Micros) {
        if self.min_rtt.is_none_or(|(at, best)| {
            rtt <= best || now >= deadline_after(at, Duration::from_secs(90))
        }) {
            self.min_rtt = Some((now, rtt));
        }
        self.propagation_rtt = rtt;
        self.updated_at = Some(now);
    }

    fn queued(&self, now: Micros) -> bool {
        self.min_rtt.is_some_and(|(_, best)| {
            self.propagation_rtt.saturating_sub(best) >= Duration::from_millis(150)
        }) && self
            .updated_at
            .and_then(|at| now.checked_duration_since(at))
            .is_some_and(|age| age < Duration::from_millis(500))
    }

    fn corrected_rtt(&self) -> Option<Duration> {
        let updated_at = self.updated_at?;
        let sent_since = self
            .last_sent
            .and_then(|sent| sent.checked_duration_since(updated_at))
            .unwrap_or(Duration::ZERO);
        Some(self.propagation_rtt + sent_since)
    }

    fn over_limit(&self) -> bool {
        self.corrected_rtt()
            .is_some_and(|rtt| rtt > RTT_BACKOFF_LIMIT)
    }

    fn poll(&mut self, now: Micros) -> bool {
        let due = self.next_deadline().is_some_and(|due| now >= due);
        if due {
            self.dropped_at = Some(now);
        }
        due
    }

    fn next_deadline(&self) -> Option<Micros> {
        if !self.over_limit() {
            return None;
        }
        self.dropped_at
            .and_then(|at| at.checked_add(RTT_BACKOFF_INTERVAL))
            .or(self.last_sent)
    }
}

struct LossWindow {
    span_packets: u64,
    reports: VecDeque<(u64, u64)>,
    lost: u64,
    packets: u64,
}

impl LossWindow {
    fn new(span_packets: u64) -> Self {
        assert!(span_packets > 0);
        Self {
            span_packets,
            reports: VecDeque::new(),
            lost: 0,
            packets: 0,
        }
    }

    fn observe(&mut self, lost: u64, packets: u64) -> (u64, u64) {
        assert!(lost <= packets);
        if packets > 0 {
            self.reports.push_back((lost, packets));
            self.lost += lost;
            self.packets += packets;
        }
        while let Some(&(front_lost, front_packets)) = self.reports.front()
            && self.packets - front_packets >= self.span_packets
        {
            self.reports.pop_front();
            self.lost -= front_lost;
            self.packets -= front_packets;
        }
        assert!(self.reports.len() as u64 <= self.span_packets);
        assert!(self.lost <= self.packets);
        (self.lost, self.packets)
    }

    fn lossy(&self) -> bool {
        loss_above_background(self.lost, self.packets)
    }
}

impl PathCongestion {
    fn pause_padding(&self, now: Micros) -> bool {
        !self.reordering && self.impairment_window.lost == 0 && self.rtt_backoff.queued(now)
    }

    fn new(initial_bps: u32, ceiling_bps: u32) -> Self {
        let estimator = CongestionEstimator::new(
            initial_bps.clamp(BITRATE_BPS_FLOOR, ceiling_bps),
            BITRATE_BPS_FLOOR,
            ceiling_bps,
        )
        .expect("the uplink ceiling is at least the estimator floor");
        Self {
            history: Box::new(TransportCcSendHistory::new()),
            estimator,
            measured: false,
            feedback_rtts: VecDeque::with_capacity(FEEDBACK_RTT_SAMPLES),
            guard: FeedbackGuard::new(),
            probe_budget: ProbeBudget::default(),
            probe_cluster_id: None,
            probe_due: None,
            probe_len: UPLINK_PROBE_DATAGRAM_LEN,
            clear_since: None,
            clear_probe_due: true,
            move_probe_bps: None,
            clear_lost: 0,
            clear_packets: 0,
            impairment_window: LossWindow::new(IMPAIRMENT_LOSS_WINDOW_PACKETS),
            reordering: false,
            capacity_drop: None,
            pending_camera_drop: None,
            camera_delivery: None,
            rtt_backoff: RttBackoff::default(),
            overuse_at: None,
            quiet_since: Micros::ZERO,
        }
    }

    fn observe_camera_delivery(
        &mut self,
        feedback: &TransportCcDelayObservation,
        previous: Option<Micros>,
        now: Micros,
    ) {
        const FAST: Duration = Duration::from_millis(20);
        let Some(ack) = feedback.acknowledged_bps else {
            return;
        };
        if ack < 600_000
            || self.estimator.target_bps() < CAPACITY_DROP_MIN_BPS
            || feedback.reordering
            || feedback.not_received != 0
            || feedback.received == 0
            || self.rtt_backoff.updated_at != Some(now)
            || feedback.propagation_sent_us.is_none()
            || previous
                .and_then(|at| now.checked_duration_since(at))
                .is_none_or(|gap| gap > FAST)
            || self.feedback_rtts.len() < 8
        {
            return;
        }
        let Some(base) = self.feedback_rtts.iter().min().filter(|rtt| **rtt <= FAST) else {
            return;
        };
        self.camera_delivery = Some(CameraDelivery {
            at: now,
            base_rtt_us: u64::try_from(base.as_micros()).expect("fast path RTT fits microseconds"),
            delivered_bps: ack,
        });
    }

    fn waiting_for_camera_feedback(&self, now: Micros) -> bool {
        let Some(recent) = self
            .camera_delivery
            .filter(|r| r.recent(now, CAPACITY_DROP_DRAIN_MAX))
        else {
            return false;
        };
        let draining = self
            .capacity_drop
            .as_ref()
            .is_some_and(|d| now < deadline_after(d.at, CAPACITY_DROP_DRAIN_MAX));
        if !draining
            && recent.recent(
                now,
                Duration::from_micros(u64::from(CAMERA_FEEDBACK_INTERVAL_US)),
            )
        {
            return false;
        }
        let (packets, bytes) = self
            .history
            .pending_send_tail(Micros(now.0.saturating_sub(250_000)));
        if !draining && packets <= CAMERA_FEEDBACK_PACKETS {
            return false;
        }
        let budget = 3_600 + recent.window_bytes(recent.delivered_bps);
        bytes >= budget
            || (draining && bytes >= 1_000 + recent.window_bytes(self.estimator.target_bps()))
    }

    fn camera_sender_idle(
        &self,
        feedback: &TransportCcDelayObservation,
        previous: Micros,
        measured: Option<u32>,
        ack: u32,
        now: Micros,
    ) -> bool {
        if feedback.received != 1
            || feedback.rates.is_some()
            || feedback.overuse
            || feedback.held
            || self.impairment_window.lost != 0
            || self.capacity_drop.is_some()
        {
            return false;
        }
        let (Some(delivery), Some(last), Some(&prior_rtt), Some(sent)) = (
            self.camera_delivery,
            self.rtt_backoff.last_sent,
            self.feedback_rtts.iter().rev().nth(1),
            feedback
                .propagation_sent_us
                .and_then(|us| u64::try_from(us).ok()),
        ) else {
            return false;
        };
        let interval = u64::from(CAMERA_FEEDBACK_INTERVAL_US);
        if last.0 < sent || last > now {
            return false;
        }
        let (pending, bytes) = self.history.pending_send_tail(Micros(previous.0.min(sent)));
        let offered = bytes
            .saturating_add(feedback.sent_bytes)
            .saturating_mul(8_000_000);
        if pending >= CAMERA_FEEDBACK_PACKETS
            || offered >= u64::from(delivery.delivered_bps.min(ack)) * interval
        {
            return false;
        }
        if sent <= previous.0 {
            return last.0 == sent
                && pending == 0
                && previous.0 - sent < interval
                && measured.is_some_and(|bps| bps >= 600_000)
                && prior_rtt <= Duration::from_millis(20)
                && delivery.recent(previous, Duration::from_millis(100));
        }
        sent - previous.0 >= interval
            && prior_rtt <= Duration::from_micros(interval)
            && delivery.recent(previous, Duration::from_micros(2 * interval))
    }

    fn reduced_capacity_bps(
        &self,
        feedback: &TransportCcDelayObservation,
        previous: Option<Micros>,
        measured: Option<u32>,
        now: Micros,
    ) -> Option<u32> {
        let target = self.estimator.target_bps();
        if target < CAPACITY_DROP_MIN_BPS
            || feedback.reordering
            || feedback.received == 0
            || feedback.not_received != 0
            || self.feedback_rtts.len() < 8
            || self.rtt_backoff.updated_at != Some(now)
            || feedback.propagation_sent_us.is_none()
        {
            return None;
        }
        let ack = feedback.acknowledged_bps?;
        let previous = previous?;
        let elapsed_us = now.0.checked_sub(previous.0)?;
        let reference = self
            .camera_delivery
            .filter(|r| r.recent(now, Duration::from_millis(500)))
            .map_or(target, |r| target.min(r.delivered_bps.saturating_mul(2)));
        if ack < reference / 4 || !(20_000..=100_000).contains(&elapsed_us) {
            return None;
        }
        if self.camera_sender_idle(feedback, previous, measured, ack, now) {
            return None;
        }
        let baseline = *self.feedback_rtts.iter().min()?;
        let peak = *self.feedback_rtts.iter().rev().skip(2).max()?;
        let rise = self.rtt_backoff.propagation_rtt.saturating_sub(baseline);
        if rise < Duration::from_millis(20).max((peak - baseline).saturating_mul(2)) {
            return None;
        }
        let delivered = feedback.sent_bytes.saturating_mul(8_000_000) / elapsed_us;
        let capacity = feedback
            .rates
            .map_or(delivered, |rate| u64::from(rate.received_bps));
        if capacity == 0
            || capacity >= u64::from(target) / 5
            || delivered >= u64::from(target) / 3
            || feedback
                .rates
                .is_some_and(|rate| rate.sent_bps < rate.received_bps)
        {
            return None;
        }
        let sustained = ack >= target / 2 && measured.is_some_and(|bps| bps > target / 4);
        let abrupt = capacity.max(delivered) * 3 < u64::from(ack)
            && feedback
                .rates
                .map_or(rise >= Duration::from_millis(55), |rate| {
                    u64::from(rate.sent_bps) >= capacity * 2
                });
        (sustained || abrupt)
            .then(|| u32::try_from(capacity).expect("capacity below the target fits u32"))
    }

    fn draining_delivery_bps(
        &self,
        feedback: &TransportCcDelayObservation,
        previous: Option<Micros>,
        now: Micros,
    ) -> Option<u32> {
        let rates = feedback.rates?;
        let elapsed_us = now.0.checked_sub(previous?.0)?;
        let prior = *self.feedback_rtts.iter().rev().nth(1)?;
        let current = self.rtt_backoff.propagation_rtt;
        if self.rtt_backoff.updated_at != Some(now)
            || feedback.propagation_sent_us.is_none()
            || !(20_000..=100_000).contains(&elapsed_us)
            || self.impairment_window.lost != 0
            || self.capacity_drop.is_some()
            || feedback.received < 4
            || current > prior / 2
            || prior.saturating_sub(current) < Duration::from_micros(elapsed_us * 2)
            || rates.sent_bps == 0
            || rates.sent_bps > rates.received_bps / 2
        {
            return None;
        }
        let delivered = feedback.sent_bytes.saturating_mul(8_000_000) / elapsed_us;
        let ceiling = rates.received_bps.min(self.estimator.target_bps() / 2);
        Some(ceiling.min(u32::try_from(delivered).unwrap_or(u32::MAX)))
    }

    fn sparse_drop_probe(
        &mut self,
        feedback: &TransportCcDelayObservation,
        previous: Option<Micros>,
        now: Micros,
    ) -> Option<u32> {
        let drop = self.capacity_drop.as_mut()?;
        let (start, bytes) = drop.single_report.take()?;
        if !self.camera_delivery?.recent(now, TARGET_REPORT_INTERVAL) {
            return None;
        }
        let rates = feedback.rates?;
        let delivered = rates
            .received_bps
            .min(rates.sent_bps)
            .min(feedback.acknowledged_bps?);
        if drop.queued
            || previous != Some(drop.at)
            || now > deadline_after(drop.at, Duration::from_millis(50))
            || self.rtt_backoff.updated_at != Some(now)
            || self.rtt_backoff.propagation_rtt > Duration::from_millis(20)
            || u64::try_from(feedback.propagation_sent_us?).ok()? < drop.at.0
            || feedback.received < 4
            || feedback.not_received != 0
            || feedback.reordering
            || feedback.held
            || feedback.overuse
            || self.impairment_window.lost != 0
            || self.probe_budget.cluster().is_some()
            || delivered < 600_000
        {
            return None;
        }
        let span_us = now.0.checked_sub(start.0)?;
        let combined = bytes
            .saturating_add(feedback.sent_bytes)
            .saturating_mul(8_000_000)
            .checked_div(span_us)?;
        let goal = u64::from(delivered).min(combined) * CAPACITY_DROP_KEEP_PERMILLE / 1_000;
        u32::try_from(goal).ok()
    }

    fn observe_delay(
        &mut self,
        mut feedback: TransportCcDelayObservation,
        previous: Option<Micros>,
        measured: Option<u32>,
        now: Micros,
    ) {
        self.reordering = feedback.reordering;
        if let Some(drop) = &mut self.capacity_drop {
            drop.observe(&feedback, now);
        }
        if feedback.overuse
            && !self.impairment_window.lossy()
            && !feedback.reordering
            && feedback.not_received == 0
            && feedback.received >= 2
            && self
                .feedback_rtts
                .iter()
                .any(|&rtt| rtt <= Duration::from_millis(100))
            && let Some(rate) = feedback.rates
            && rate.sent_bps != u32::MAX
            && let Some(ack) = feedback.acknowledged_bps
        {
            let delivered = rate.received_bps.min(rate.sent_bps);
            let draining = self
                .draining_delivery_bps(&feedback, previous, now)
                .unwrap_or(0);
            feedback.acknowledged_bps = Some(ack.max(delivered).max(draining));
        }
        let capacity = self.reduced_capacity_bps(&feedback, previous, measured, now);
        let recheck = self.sparse_drop_probe(&feedback, previous, now);
        self.estimator.observe_transport_cc_delay(feedback, now);
        let target = self.estimator.target_bps();
        if let Some(capacity) = capacity
            && capacity < target
        {
            let keep = u64::from(capacity) * CAPACITY_DROP_KEEP_PERMILLE / u64::from(target);
            self.estimator.back_off_for_rtt(
                u32::try_from(keep).expect("a fraction in permille fits u32"),
                now,
            );
            let mut drop = CapacityDrop::new(now);
            if feedback.received == 1
                && feedback.rates.is_none()
                && self
                    .camera_delivery
                    .is_some_and(|r| r.recent(now, TARGET_REPORT_INTERVAL))
            {
                drop.single_report = previous.map(|start| (start, feedback.sent_bytes));
            }
            self.capacity_drop = Some(drop);
        } else if let Some(goal) = recheck
            && goal > target.saturating_mul(2)
            && self.estimator.probe_clear_link(goal, now)
        {
            self.clear_probe_due = false;
        }
    }

    fn camera_budget(&mut self, target: u32, floor_bps: u64, running: bool, now: Micros) -> u32 {
        let Some(drop) = &mut self.capacity_drop else {
            return target;
        };
        if !drop.queued || !running || u64::from(target) >= floor_bps {
            drop.shortfall_since = None;
            return target;
        }
        let since = *drop.shortfall_since.get_or_insert(now);
        let shortfall = floor_bps - u64::from(target);
        let close = shortfall <= (floor_bps / 5).min(u64::from(VIDEO_RESUME_HYSTERESIS_BPS));
        let small = close && now < deadline_after(since, TARGET_REPORT_INTERVAL * 2);
        let supported = now < deadline_after(since, TARGET_REPORT_INTERVAL * 6)
            && u64::from(target) * 10 >= floor_bps * 3
            && {
                let recent = drop.delivered_bits(now, Duration::from_secs(1));
                recent.saturating_mul(10) >= floor_bps * 7
                    || (close
                        && !small
                        && recent.saturating_mul(2) >= floor_bps
                        && drop
                            .delivered_bits(now, Duration::from_secs(2))
                            .saturating_mul(5)
                            >= floor_bps * 9)
            };
        let max_rtt = if supported && now < deadline_after(since, TARGET_REPORT_INTERVAL) {
            Duration::from_millis(180)
        } else {
            Duration::from_millis(120)
        };
        if (small || supported)
            && self
                .rtt_backoff
                .updated_at
                .is_some_and(|at| now >= at && now < deadline_after(at, Duration::from_millis(150)))
            && self.rtt_backoff.propagation_rtt <= max_rtt
        {
            u32::try_from(floor_bps).unwrap_or(target)
        } else {
            target
        }
    }

    fn queue_after_drop(&mut self, target: u32, now: Micros) -> bool {
        if self.reordering || target > CAPACITY_DROP_RECOVERY_BPS || self.impairment_window.lossy()
        {
            self.pending_camera_drop = None;
            self.capacity_drop = None;
            return false;
        }
        if self.impairment_window.lost != 0 {
            if self.pending_camera_drop.is_none()
                && self.rtt_backoff.propagation_rtt > CAPACITY_DROP_FAST_QUEUE
                && self.rtt_backoff.updated_at.is_some_and(|at| {
                    now >= at && now < deadline_after(at, Duration::from_millis(150))
                })
                && let Some(delivered) = self
                    .camera_delivery
                    .filter(|d| d.recent(now, CAPACITY_DROP_QUEUE_WINDOW))
            {
                self.pending_camera_drop = Some(delivered.at);
            }
            self.capacity_drop = None;
            return false;
        }
        if let Some(at) = self.pending_camera_drop.take()
            && self.capacity_drop.is_none()
            && now >= at
            && now < deadline_after(at, CAPACITY_DROP_LOSS_RECOVERY)
        {
            self.capacity_drop = Some(CapacityDrop {
                queued: true,
                ..CapacityDrop::new(at)
            });
        }
        let Some(drop) = &mut self.capacity_drop else {
            return false;
        };
        let rtt = self.rtt_backoff.propagation_rtt;
        let queue_threshold = if self
            .camera_delivery
            .is_some_and(|r| r.recent(now, CAPACITY_DROP_DRAIN_MAX))
        {
            CAPACITY_DROP_FAST_QUEUE
        } else {
            Duration::from_millis(180)
        };
        if now < deadline_after(drop.at, CAPACITY_DROP_QUEUE_WINDOW) && rtt > queue_threshold {
            drop.queued = true;
        }
        drop.queued
            && now < deadline_after(drop.at, CAPACITY_DROP_DRAIN_MAX)
            && rtt > Duration::from_millis(300)
    }

    fn poll_cadence(&mut self, now: Micros) -> CongestionCadence {
        let cadence = self.estimator.poll_cadence(now);
        match cadence.probe {
            Some(cluster) if self.probe_cluster_id != Some(cluster.id) => {
                self.probe_cluster_id = Some(cluster.id);
                self.history.begin_probe_cluster(
                    cluster.id,
                    cluster.start,
                    cluster.window(),
                    cluster.packets,
                );
                self.probe_budget.start(cluster);
            }
            Some(_) => {}
            None => self.probe_budget.stop(),
        }
        cadence
    }

    fn poll_guard(&mut self, now: Micros) -> Option<CircuitBreak> {
        if self.rtt_backoff.poll(now) {
            self.estimator.back_off_for_rtt(RTT_BACKOFF_PERMILLE, now);
            self.on_congested();
        }
        let min_rtt = if self.rtt_backoff.propagation_rtt >= CIRCUIT_BREAKER_SILENCE
            && self.feedback_rtts.len() == FEEDBACK_RTT_SAMPLES
            && self.rtt_backoff.updated_at.is_some_and(|at| {
                now.checked_duration_since(at)
                    .is_some_and(|age| age <= CIRCUIT_BREAKER_SILENCE)
            }) {
            self.feedback_rtts.iter().min().copied().unwrap_or_default()
        } else {
            Duration::ZERO
        };
        loop {
            match self.guard.poll_with_min_rtt(now, min_rtt) {
                FeedbackVerdict::Steady => return None,
                FeedbackVerdict::Halve => {
                    self.estimator.halve_for_feedback_timeout(now);
                    self.on_congested();
                }
                FeedbackVerdict::Break(reason) => {
                    self.on_congested();
                    return Some(reason);
                }
            }
        }
    }

    fn on_congested(&mut self) {
        self.clear_since = None;
        self.clear_probe_due = true;
        self.move_probe_bps = None;
        self.clear_lost = 0;
        self.clear_packets = 0;
    }

    fn clear_for_move(&self, now: Micros) -> bool {
        let fresh = Duration::from_millis(80);
        self.clear_since
            .is_some_and(|since| now >= deadline_after(since, fresh))
            && self
                .rtt_backoff
                .updated_at
                .is_some_and(|at| now <= deadline_after(at, fresh))
            && self.rtt_backoff.propagation_rtt <= fresh
            && self.feedback_rtts.len() >= 2
            && self.impairment_window.lost == 0
            && !self.reordering
            && self.capacity_drop.is_none()
            && self.probe_budget.cluster().is_none()
    }

    fn on_clear_feedback(&mut self, now: Micros) {
        if self.clear_since.is_none() {
            self.clear_since = Some(now);
        }
    }
}

pub(crate) struct UplinkBwe {
    primary: PathCongestion,
    moving: Option<PathCongestion>,
    links: [Option<PathCongestion>; LINK_SLOTS],
    media: PathRole,
    ceiling_bps: u32,
    audio: Vec<AudioDemand>,
    audio_host_ceilings: [u32; 2],
    audio_limits: [Option<u32>; 2],
    layers: Vec<LayerDemand>,
    allocated_layers: Vec<LayerDemand>,
    inactive: Vec<(VideoTrack, u8)>,
    video_ssrcs: Vec<(u32, VideoTrack)>,
    last_frame: [Option<Micros>; 2],
    framed: [Option<Micros>; 2],
    started: [bool; 2],
    published: [Option<bool>; 2],
    published_changed: bool,
    qualities: [Option<u8>; 2],
    link_layer_caps: [Option<u8>; 2],
    camera_backup: Option<u8>,
    camera_backup_grant_bps: u32,
    advice: [Option<RembAdvice>; 2],
    reported: Option<Allocation>,
    trimmed_for_move: Option<MediaTrack>,
    suspended: [bool; 2],
    resumes: [ResumeBackoff; 2],
    video_overhead_bytes: u32,
    padding: Padding,
    last_report: Option<Micros>,
    report_due: Option<Micros>,
    changed: Vec<TrackTarget>,
    protection_share: f64,
    resume_protection_permille: u32,
    primary_packets: (u64, u64),
    audio_overhead_bytes: [u32; 2],
    red_yielded: bool,
}

impl UplinkBwe {
    pub(crate) fn new(config: &ClientConfig) -> Self {
        let mut primary = PathCongestion::new(UPLINK_INITIAL_BPS, config.uplink_ceiling_bps);
        primary.estimator.enable_probing(UPLINK_PROBE_DATAGRAM_LEN);
        let mut audio = Vec::with_capacity(2);
        let mut video_ssrcs = Vec::with_capacity(config.local_grants.len());
        for assignment in &config.local_ssrcs {
            match assignment.kind {
                SsrcKind::Audio(source) => audio.push(AudioDemand::new(source)),
                SsrcKind::Video { track, .. } => video_ssrcs.push((assignment.ssrc, track)),
                SsrcKind::Rtx { .. } => {}
            }
        }
        let layers: Vec<LayerDemand> = config
            .local_grants
            .iter()
            .map(|grant| LayerDemand {
                track: grant.track,
                layer: grant.layer,
                ceiling_bps: grant.max_bitrate_bps.min(STREAM_BITRATE_MAX_BPS),
                advised_bps: STREAM_BITRATE_MAX_BPS,
                wanted: !is_camera_backup_layer(grant.track, grant.layer),
            })
            .collect();
        primary
            .estimator
            .set_demand_ceiling_bps(demand_bps(&audio, &layers, &[]).max(UPLINK_INITIAL_BPS));
        let camera_backup_grant_bps = layers
            .iter()
            .find(|layer| is_camera_backup_layer(layer.track, layer.layer))
            .map_or(0, |layer| layer.ceiling_bps);
        Self {
            primary,
            moving: None,
            links: [const { None }; LINK_SLOTS],
            media: PathRole::Primary,
            ceiling_bps: config.uplink_ceiling_bps,
            audio,
            audio_host_ceilings: [AUDIO_TARGET_MAX_BPS; 2],
            audio_limits: [None; 2],
            allocated_layers: Vec::with_capacity(layers.len()),
            layers,
            inactive: Vec::with_capacity(TRACK_TARGETS_MAX),
            video_ssrcs,
            last_frame: [None; 2],
            framed: [None; 2],
            started: [false; 2],
            published: [None; 2],
            published_changed: false,
            qualities: [None; 2],
            link_layer_caps: [None; 2],
            camera_backup: None,
            camera_backup_grant_bps,
            advice: [None; 2],
            reported: None,
            trimmed_for_move: None,
            suspended: [false; 2],
            resumes: [ResumeBackoff::default(); 2],
            video_overhead_bytes: DATAGRAM_OVERHEAD_DEFAULT_BYTES,
            padding: Padding::default(),
            last_report: None,
            report_due: None,
            changed: Vec::with_capacity(TRACK_TARGETS_MAX),
            protection_share: 0.0,
            resume_protection_permille: 0,
            primary_packets: (0, 0),
            audio_overhead_bytes: [DATAGRAM_OVERHEAD_DEFAULT_BYTES; 2],
            red_yielded: false,
        }
    }

    pub(crate) fn waiting_for_camera_feedback(&self, role: PathRole, now: Micros) -> bool {
        let path = match role {
            PathRole::Primary => &self.primary,
            PathRole::Moving => match &self.moving {
                Some(path) => path,
                None => return false,
            },
            PathRole::Link(slot) => match self.link(slot) {
                Some(path) => path,
                None => return false,
            },
        };
        path.waiting_for_camera_feedback(now) && self.sending_camera(now)
    }

    fn sending_camera(&self, now: Micros) -> bool {
        let index = track_index(VideoTrack::Camera);
        self.framed[index].is_some_and(|last| sending_at(last, now))
            && self.layer_wanted_any(VideoTrack::Camera)
    }

    fn link(&self, slot: u8) -> Option<&PathCongestion> {
        self.links.get(usize::from(slot)).and_then(Option::as_ref)
    }

    fn link_mut(&mut self, slot: u8) -> Option<&mut PathCongestion> {
        self.links
            .get_mut(usize::from(slot))
            .and_then(Option::as_mut)
    }

    fn path(&mut self, role: PathRole) -> Option<&mut PathCongestion> {
        match role {
            PathRole::Primary => Some(&mut self.primary),
            PathRole::Moving => self.moving.as_mut(),
            PathRole::Link(slot) => self.link_mut(slot),
        }
    }

    fn path_ref(&self, role: PathRole) -> Option<&PathCongestion> {
        match role {
            PathRole::Primary => Some(&self.primary),
            PathRole::Moving => self.moving.as_ref(),
            PathRole::Link(slot) => self.link(slot),
        }
    }

    fn media(&self) -> &PathCongestion {
        match self.media {
            PathRole::Link(slot) => self.link(slot).unwrap_or(&self.primary),
            PathRole::Primary | PathRole::Moving => &self.primary,
        }
    }

    fn media_mut(&mut self) -> &mut PathCongestion {
        match self.media {
            PathRole::Link(slot) if self.link(slot).is_some() => self
                .link_mut(slot)
                .expect("the media link was just checked"),
            PathRole::Link(_) | PathRole::Primary | PathRole::Moving => &mut self.primary,
        }
    }

    pub(crate) fn media_role(&self) -> PathRole {
        self.media
    }

    pub(crate) fn open_link(&mut self, slot: u8, ceiling_bps: u32, now: Micros) {
        let seeded = self
            .primary
            .estimator
            .target_bps()
            .min(ceiling_bps.max(UPLINK_LINK_RESET_BPS));
        if self.media == PathRole::Link(slot) {
            self.media = PathRole::Primary;
        }
        let fresh = self.fresh_path(seeded, now);
        if let Some(entry) = self.links.get_mut(usize::from(slot)) {
            *entry = Some(fresh);
        }
    }

    pub(crate) fn restart_link(&mut self, slot: u8, now: Micros) {
        let Some(link) = self.link(slot) else {
            return;
        };
        let seeded = link.estimator.target_bps().min(UPLINK_LINK_RESET_BPS);
        let fresh = self.fresh_path(seeded, now);
        if let Some(entry) = self.links.get_mut(usize::from(slot)) {
            *entry = Some(fresh);
        }
    }

    pub(crate) fn close_link(&mut self, slot: u8, now: Micros) {
        if self.media == PathRole::Link(slot) {
            self.set_media(PathRole::Primary, now);
        }
        if let Some(entry) = self.links.get_mut(usize::from(slot)) {
            *entry = None;
        }
    }

    pub(crate) fn close_links(&mut self, now: Micros) {
        for slot in 0..LINK_SLOTS {
            self.close_link(u8::try_from(slot).expect("link slots fit u8"), now);
        }
    }

    pub(crate) fn set_media(&mut self, role: PathRole, now: Micros) {
        match role {
            PathRole::Link(slot) if self.link(slot).is_some() => self.media = role,
            PathRole::Link(_) | PathRole::Moving => {}
            PathRole::Primary => {
                if let PathRole::Link(slot) = self.media {
                    let link_bps = self
                        .link(slot)
                        .map_or(u32::MAX, |link| link.estimator.target_bps());
                    let seeded = link_bps.min(self.primary.estimator.target_bps());
                    self.primary = self.fresh_path(seeded, now);
                }
                self.media = PathRole::Primary;
            }
        }
    }

    pub(crate) fn link_overusing(&self, slot: u8, window: Duration, now: Micros) -> bool {
        self.link(slot)
            .and_then(|link| link.overuse_at)
            .is_some_and(|at| now < deadline_after(at, window))
    }

    pub(crate) fn link_quiet_for(&self, slot: u8, now: Micros) -> Option<Duration> {
        self.link(slot).map(|link| {
            now.checked_duration_since(link.quiet_since)
                .unwrap_or_default()
        })
    }

    fn fresh_path(&self, seeded: u32, now: Micros) -> PathCongestion {
        let mut fresh = PathCongestion::new(seeded, self.ceiling_bps);
        fresh.estimator.enable_probing(UPLINK_PROBE_DATAGRAM_LEN);
        fresh
            .estimator
            .set_demand_ceiling_bps(self.demand_ceiling_bps(now));
        fresh.quiet_since = now;
        fresh
    }

    pub(crate) fn on_sent(&mut self, role: PathRole, sequence: u16, now: Micros, len: usize) {
        if let Some(path) = self.path(role) {
            path.history.record_send_with_size(sequence, now, len);
            path.guard.on_sent(now);
            path.rtt_backoff.on_sent(now);
            path.probe_budget.charge(len, now);
        }
        if role == self.media {
            self.padding.charge(len, now);
        }
    }

    pub(crate) fn next_probe(&mut self, role: PathRole, now: Micros) -> ProbeSend {
        let video = self.track_sending(VideoTrack::Camera, now)
            || self.track_sending(VideoTrack::Screen, now)
            || self.waits_to_resume();
        if role == PathRole::Primary && self.media.is_link() {
            self.primary.probe_due = None;
            return ProbeSend::Idle;
        }
        let media = self.media;
        let padding = &mut self.padding;
        let Some(path) = (match role {
            PathRole::Primary => Some(&mut self.primary),
            PathRole::Moving => self.moving.as_mut(),
            PathRole::Link(slot) => self
                .links
                .get_mut(usize::from(slot))
                .and_then(Option::as_mut),
        }) else {
            return ProbeSend::Idle;
        };
        path.poll_cadence(now);
        let cluster_len = path
            .probe_budget
            .cluster()
            .map_or(UPLINK_PROBE_DATAGRAM_LEN, |cluster| cluster.packet_bytes);
        let delayed_primary = role == media && path.pause_padding(now);
        let (decision, len) = if video && !delayed_primary {
            match path.probe_budget.next(cluster_len, now) {
                ProbeSend::Idle if role == media => (padding.next(now), UPLINK_PROBE_DATAGRAM_LEN),
                decision => (decision, cluster_len),
            }
        } else {
            (ProbeSend::Idle, UPLINK_PROBE_DATAGRAM_LEN)
        };
        path.probe_len = len;
        path.probe_due = match decision {
            ProbeSend::Idle => None,
            ProbeSend::Wait(due) => Some(due),
            ProbeSend::Send => Some(now),
        };
        decision
    }

    pub(crate) fn probe_len(&self, role: PathRole) -> usize {
        match role {
            PathRole::Primary => self.primary.probe_len,
            PathRole::Moving => self
                .moving
                .as_ref()
                .map_or(UPLINK_PROBE_DATAGRAM_LEN, |moving| moving.probe_len),
            PathRole::Link(slot) => self
                .link(slot)
                .map_or(UPLINK_PROBE_DATAGRAM_LEN, |link| link.probe_len),
        }
    }

    pub(crate) fn clear_probe_due(&mut self, role: PathRole) {
        if let Some(path) = self.path(role) {
            path.probe_due = None;
        }
    }

    pub(crate) fn probe_due(&self, role: PathRole) -> Option<Micros> {
        match role {
            PathRole::Primary => self.primary.probe_due,
            PathRole::Moving => self.moving.as_ref().and_then(|moving| moving.probe_due),
            PathRole::Link(slot) => self.link(slot).and_then(|link| link.probe_due),
        }
    }

    pub(crate) fn set_rtt(&mut self, role: PathRole, rtt: Duration) {
        if let Some(path) = self.path(role) {
            path.estimator.set_rtt(rtt);
        }
    }

    pub(crate) fn on_transport_cc(
        &mut self,
        role: PathRole,
        feedback: &TransportCcFeedbackRef<'_>,
        now: Micros,
    ) -> FeedbackLoss {
        let camera = self.sending_camera(now);
        let Some(path) = self.path(role) else {
            return FeedbackLoss::default();
        };
        let target_before = path.estimator.target_bps();
        let previous = path.rtt_backoff.updated_at;
        let measured = path.history.measured_throughput_bps();
        let observation = path.history.observe_feedback(feedback);
        let packets = (
            u64::from(observation.not_received),
            u64::from(observation.received),
        );
        path.guard
            .on_feedback(now, observation.received, observation.not_received);
        if let Some(sent_us) = observation.propagation_sent_us
            && let Some(rtt_us) = i64::try_from(now.0)
                .ok()
                .and_then(|now_us| now_us.checked_sub(sent_us))
                .and_then(|rtt_us| u64::try_from(rtt_us).ok())
        {
            if path.feedback_rtts.len() == FEEDBACK_RTT_SAMPLES {
                path.feedback_rtts.pop_front();
            }
            path.feedback_rtts.push_back(Duration::from_micros(rtt_us));
            path.rtt_backoff
                .on_propagation_rtt(Duration::from_micros(rtt_us), now);
        }
        if let Some(throughput) = path.history.measured_throughput_bps() {
            path.estimator.observe_measured_throughput(throughput);
        }
        path.impairment_window
            .observe(packets.0, packets.0 + packets.1);
        let impaired = path.impairment_window.lossy();
        path.estimator.set_link_impaired(impaired);
        if camera {
            path.observe_camera_delivery(&observation, previous, now);
        } else {
            path.camera_delivery = None;
        }
        if observation.overuse {
            path.overuse_at = Some(now);
            path.quiet_since = now;
        }
        path.observe_delay(observation, previous, measured, now);
        while let Some(result) = path.history.take_probe_cluster_result() {
            if role == PathRole::Moving && !path.clear_probe_due {
                path.move_probe_bps = result.measured_bps;
            }
            path.estimator.observe_probe_result(result, now);
        }
        path.measured = true;
        path.clear_lost += packets.0;
        path.clear_packets += packets.0 + packets.1;
        if loss_restarts(packets.0, impaired, path.clear_lost, path.clear_packets)
            || path.estimator.target_bps() < target_before
        {
            path.on_congested();
        } else {
            path.on_clear_feedback(now);
        }
        if role == PathRole::Primary {
            self.primary_packets.0 += packets.0;
            self.primary_packets.1 += packets.1;
        }
        FeedbackLoss {
            received: observation.received,
            lost: observation.not_received,
            last_sent: observation
                .last_sent_us
                .and_then(|sent_us| u64::try_from(sent_us).ok())
                .map(Micros),
        }
    }

    pub(crate) fn target_bps(&self, role: PathRole) -> u32 {
        match role {
            PathRole::Primary => self.primary.estimator.target_bps(),
            PathRole::Moving => self
                .moving
                .as_ref()
                .map_or(0, |moving| moving.estimator.target_bps()),
            PathRole::Link(slot) => self
                .link(slot)
                .map_or(0, |link| link.estimator.target_bps()),
        }
    }

    pub(crate) fn feedback_rtt(&self, role: PathRole) -> Option<Duration> {
        let path = self.path_ref(role)?;
        path.feedback_rtts.iter().min().copied()
    }

    pub(crate) fn on_loss(&mut self, role: PathRole, fraction_lost: u8) {
        let Some(path) = self.path(role) else {
            return;
        };
        let target_before = path.estimator.target_bps();
        path.estimator.observe_loss_fraction(fraction_lost);
        if (fraction_lost > 0 && path.estimator.reported_loss_drives())
            || path.estimator.target_bps() < target_before
        {
            path.on_congested();
        }
    }

    pub(crate) fn open_moving(&mut self, now: Micros) {
        let seeded = self.primary.estimator.target_bps();
        let mut moving = PathCongestion::new(seeded, self.ceiling_bps);
        moving
            .estimator
            .set_demand_ceiling_bps(self.demand_ceiling_bps(now));
        self.moving = Some(moving);
    }

    pub(crate) fn start_moving_probes(&mut self) {
        self.moving
            .as_mut()
            .expect("a bound move has an open moving path")
            .estimator
            .enable_probing(UPLINK_PROBE_DATAGRAM_LEN);
    }

    pub(crate) fn probe_pending_track(&mut self, now: Micros, demand_bps: u32) {
        let Some(moving) = self.moving.as_mut() else {
            return;
        };
        let estimate = moving.estimator.target_bps();
        if moving.clear_probe_due
            && estimate < demand_bps
            && moving.rtt_backoff.updated_at == Some(now)
            && moving.clear_for_move(now)
            && moving
                .estimator
                .probe_clear_link(demand_bps.min(estimate.saturating_mul(2)), now)
        {
            moving.clear_probe_due = false;
        }
    }

    pub(crate) fn close_moving(&mut self) {
        self.moving = None;
    }

    pub(crate) fn promote_moving(&mut self) {
        self.primary = self
            .moving
            .take()
            .expect("a cut promotes an open moving path");
    }

    pub(crate) fn reset_primary(&mut self, now: Micros) {
        let seeded = self.primary.estimator.target_bps();
        let mut fresh = PathCongestion::new(seeded, self.ceiling_bps);
        fresh.estimator.enable_probing(UPLINK_PROBE_DATAGRAM_LEN);
        fresh
            .estimator
            .set_demand_ceiling_bps(self.demand_ceiling_bps(now));
        self.primary = fresh;
    }

    pub(crate) fn encoder_bps(&self, track: VideoTrack) -> u32 {
        Self::reported_video_bps(self.reported.as_ref(), &[track])
    }

    fn reported_video_bps(reported: Option<&Allocation>, tracks: &[VideoTrack]) -> u32 {
        let Some(reported) = reported else {
            return 0;
        };
        let sum: u64 = reported
            .targets()
            .iter()
            .filter(|target| {
                matches!(target.track, MediaTrack::Video { track: sent, .. } if tracks.contains(&sent))
            })
            .map(|target| u64::from(target.bps))
            .sum();
        u32::try_from(sum).unwrap_or(u32::MAX)
    }

    pub(crate) fn moving_covers(&self, bps: u32) -> bool {
        self.moving
            .as_ref()
            .is_some_and(|moving| moving.measured && moving.estimator.target_bps() >= bps)
    }

    fn measured_move_rate(&self, now: Micros) -> Option<u32> {
        let moving = self.moving.as_ref()?;
        let probe = moving.move_probe_bps?;
        let estimate = moving.estimator.target_bps();
        let rate = probe.min(estimate);
        let camera = self.encoder_bps(VideoTrack::Camera);
        (moving.measured
            && rate > UPLINK_INITIAL_BPS
            && estimate < camera
            && u64::from(rate) * 5 >= u64::from(camera) * 4
            && moving.clear_for_move(now))
        .then_some(rate)
    }

    pub(crate) fn track_sending(&self, track: VideoTrack, now: Micros) -> bool {
        self.last_frame[track_index(track)].is_some_and(|last| sending_at(last, now))
    }

    fn demand_ceiling_bps(&self, now: Micros) -> u32 {
        let sending: Vec<VideoTrack> = [VideoTrack::Camera, VideoTrack::Screen]
            .into_iter()
            .filter(|&track| self.track_sending(track, now))
            .collect();
        demand_bps(&self.audio, &self.layers, &sending).max(UPLINK_INITIAL_BPS)
    }

    pub(crate) fn on_remb(&mut self, media_ssrc: u32, bitrate_bps: u32, now: Micros) {
        let Some(track) = self
            .video_ssrcs
            .iter()
            .find(|(ssrc, _)| *ssrc == media_ssrc)
            .map(|(_, track)| *track)
        else {
            return;
        };
        self.advice[track_index(track)] =
            (bitrate_bps < STREAM_BITRATE_MAX_BPS).then(|| RembAdvice {
                bps: bitrate_bps.max(VIDEO_LAYER_FLOOR_BPS),
                expires_at: deadline_after(now, REMB_ADVICE_STALE),
            });
        self.apply_advice();
        self.update_demand(now);
    }

    fn expire_advice(&mut self, now: Micros) {
        let mut expired = false;
        for slot in &mut self.advice {
            if slot.is_some_and(|advice| advice.expires_at <= now) {
                *slot = None;
                expired = true;
            }
        }
        if expired {
            self.apply_advice();
        }
    }

    fn apply_advice(&mut self) {
        for layer in &mut self.layers {
            layer.advised_bps = self.advice[track_index(layer.track)]
                .map_or(STREAM_BITRATE_MAX_BPS, |advice| advice.bps);
        }
    }

    pub(crate) fn set_sink_wants(&mut self, wants: &[SinkWant], now: Micros) {
        let mut named: [Option<u8>; 2] = [None; 2];
        for want in wants {
            let track = self
                .track_of(want.ssrc)
                .expect("the session lists only local primary video ssrcs");
            let slot = &mut named[track_index(track)];
            *slot = Some(slot.map_or(want.quality, |quality| quality.max(want.quality)));
        }
        for (slot, named) in self.qualities.iter_mut().zip(named) {
            if named.is_some() {
                *slot = named;
            }
        }
        self.rewant(now);
    }

    pub(crate) fn set_link_layer_caps(&mut self, caps: [Option<u8>; 2], now: Micros) {
        if self.link_layer_caps == caps {
            return;
        }
        self.link_layer_caps = caps;
        self.rewant(now);
    }

    pub(crate) fn layer_ceiling_bps(&self, track: VideoTrack, layer: u8) -> Option<u32> {
        self.layers
            .iter()
            .find(|demand| demand.track == track && demand.layer == layer)
            .map(|demand| demand.ceiling_bps)
    }

    pub(crate) fn viewer_wants_layer(&self, track: VideoTrack, layer: u8) -> bool {
        self.qualities[track_index(track)].is_some()
            && self
                .layers
                .iter()
                .any(|demand| demand.track == track && demand.layer == layer && demand.wanted)
    }

    pub(crate) fn track_of(&self, ssrc: u32) -> Option<VideoTrack> {
        self.video_ssrcs
            .iter()
            .find(|(video_ssrc, _)| *video_ssrc == ssrc)
            .map(|(_, track)| *track)
    }

    pub(crate) fn replace_grants(
        &mut self,
        limits: &[LayerLimit],
        sources: &[SourceLimit],
        now: Micros,
    ) {
        assert!(limits.len() == self.layers.len());
        let source_active = |track: VideoTrack| {
            sources
                .iter()
                .find(|source| source.track == track)
                .is_none_or(|source| source.active)
        };
        self.inactive.clear();
        for layer in &mut self.layers {
            let limit = limits
                .iter()
                .find(|limit| (limit.grant.track, limit.grant.layer) == (layer.track, layer.layer))
                .expect("a valid limit set covers every local video layer");
            layer.ceiling_bps = limit.grant.max_bitrate_bps.min(STREAM_BITRATE_MAX_BPS);
            if is_camera_backup_layer(layer.track, layer.layer) {
                self.camera_backup_grant_bps = layer.ceiling_bps;
            }
            if !limit.active || !source_active(layer.track) {
                self.inactive.push((layer.track, layer.layer));
            }
        }
        assert!(self.inactive.len() <= self.layers.len());
        self.apply_camera_backup_ceiling();
        self.rewant(now);
    }

    pub(crate) fn on_audio_sent(&mut self, source: AudioSource, overhead_bytes: usize, red: bool) {
        let overhead = u32::try_from(overhead_bytes)
            .unwrap_or(u32::MAX)
            .min(DATAGRAM_OVERHEAD_MAX_BYTES);
        self.audio_overhead_bytes[audio_index(source)] = overhead;
        let wire_bps = audio_floor_wire_bps(overhead, red);
        if let Some(demand) = self.audio.iter_mut().find(|demand| demand.source == source) {
            demand.floor_wire_bps = wire_bps;
            demand.red = red;
        }
    }

    pub(crate) fn end_suspensions(&mut self, now: Micros) {
        for track in [VideoTrack::Camera, VideoTrack::Screen] {
            self.video_published(track, false, now);
        }
        self.published = [None; 2];
    }

    pub(crate) fn video_published(&mut self, track: VideoTrack, published: bool, now: Micros) {
        let index = track_index(track);
        self.published[index] = Some(published);
        self.published_changed = true;
        if published {
            self.framed[index] = Some(now);
            self.started[index] = true;
        } else {
            self.framed[index] = None;
            self.last_frame[index] = None;
            self.suspended[index] = false;
            self.resumes[index] = ResumeBackoff::default();
        }
        let sending = self.update_demand(now);
        let target = self.media().estimator.target_bps();
        self.padding
            .set_rate(self.padding_bps(target, sending.as_slice(), false), now);
    }

    pub(crate) fn on_video_overhead(&mut self, overhead_bytes: usize) {
        self.video_overhead_bytes = u32::try_from(overhead_bytes)
            .unwrap_or(u32::MAX)
            .min(DATAGRAM_OVERHEAD_MAX_BYTES);
    }

    pub(crate) fn set_audio_ceiling(&mut self, source: AudioSource, bps: u32, now: Micros) {
        assert!(bps >= AUDIO_TARGET_FLOOR_BPS);
        self.audio_host_ceilings[audio_index(source)] = bps;
        self.apply_audio_ceilings(now);
    }

    pub(crate) fn set_audio_limits(&mut self, limits: [Option<u32>; 2], now: Micros) {
        self.audio_limits = limits;
        self.apply_audio_ceilings(now);
    }

    fn apply_audio_ceilings(&mut self, now: Micros) {
        for demand in &mut self.audio {
            let index = audio_index(demand.source);
            let host = self.audio_host_ceilings[index];
            demand.ceiling_bps = self.audio_limits[index].map_or(host, |limit| limit.min(host));
            assert!(demand.ceiling_bps >= AUDIO_TARGET_FLOOR_BPS);
        }
        self.update_demand(now);
    }

    pub(crate) fn set_camera_backup(&mut self, rung: Option<u8>, now: Micros) {
        if self.camera_backup == rung {
            return;
        }
        self.camera_backup = rung;
        self.apply_camera_backup_ceiling();
        self.rewant(now);
    }

    fn apply_camera_backup_ceiling(&mut self) {
        let copied_bps = self.camera_backup.and_then(|rung| {
            self.layers
                .iter()
                .find(|layer| layer.track == VideoTrack::Camera && layer.layer == rung)
                .map(|layer| layer.ceiling_bps)
        });
        let grant_bps = self.camera_backup_grant_bps;
        if let Some(backup) = self
            .layers
            .iter_mut()
            .find(|layer| is_camera_backup_layer(layer.track, layer.layer))
        {
            backup.ceiling_bps = copied_bps.map_or(grant_bps, |copied| copied.min(grant_bps));
        }
    }

    fn rewant(&mut self, now: Micros) {
        let mut rewanted = [false; 2];
        for layer in &mut self.layers {
            let index = track_index(layer.track);
            let active = !self.inactive.contains(&(layer.track, layer.layer));
            let capped = is_camera_backup_layer(layer.track, layer.layer)
                || self.link_layer_caps[index].is_none_or(|cap| layer.layer <= cap);
            let wanted = capped
                && self.qualities[index]
                    .is_none_or(|quality| layer_wanted(layer.track, layer.layer, quality))
                && (self.camera_backup.is_some()
                    || !is_camera_backup_layer(layer.track, layer.layer))
                && active;
            rewanted[index] |= wanted && !layer.wanted;
            layer.wanted = wanted;
        }
        for (index, last) in self.last_frame.iter_mut().enumerate() {
            if rewanted[index] && last.is_some() {
                *last = Some(now);
            }
        }
        self.update_demand(now);
    }

    pub(crate) fn on_video_frame(&mut self, track: VideoTrack, now: Micros) {
        if !frame_counts(self.published[track_index(track)]) {
            return;
        }
        self.framed[track_index(track)] = Some(now);
        let last = &mut self.last_frame[track_index(track)];
        let was_sending = last.is_some_and(|last| sending_at(last, now));
        *last = Some(now);
        if !was_sending {
            self.started[track_index(track)] = true;
            self.update_demand(now);
        }
    }

    fn update_demand(&mut self, now: Micros) -> SendingSources {
        let mut sending = SendingSources {
            tracks: [VideoTrack::Camera; 2],
            len: 0,
        };
        for track in [VideoTrack::Camera, VideoTrack::Screen] {
            let index = track_index(track);
            if self.last_frame[index]
                .into_iter()
                .chain(self.framed[index])
                .any(|last| sending_at(last, now))
            {
                sending.tracks[sending.len] = track;
                sending.len += 1;
            }
        }
        let demand = demand_bps(&self.audio, &self.layers, sending.as_slice());
        self.primary
            .estimator
            .set_demand_ceiling_bps(demand.max(UPLINK_INITIAL_BPS));
        if let Some(moving) = &mut self.moving {
            let committed = Self::reported_video_bps(self.reported.as_ref(), sending.as_slice());
            moving
                .estimator
                .set_demand_ceiling_bps(demand.max(committed).max(UPLINK_INITIAL_BPS));
        }
        for link in self.links.iter_mut().flatten() {
            link.estimator
                .set_demand_ceiling_bps(demand.max(UPLINK_INITIAL_BPS));
        }
        sending
    }

    pub(crate) fn pacing_bps(&mut self, role: PathRole, now: Micros) -> Option<u32> {
        let path = self.path(role)?;
        let cadence = path.poll_cadence(now);
        Some(cadence.pacing_bps.max(paced_target_bps(cadence.target_bps)))
    }

    pub(crate) fn poll_feedback(&mut self, now: Micros) -> Option<PathRole> {
        if self.primary.poll_guard(now).is_some() {
            return Some(PathRole::Primary);
        }
        for (slot, link) in self.links.iter_mut().enumerate() {
            if let Some(link) = link.as_mut()
                && link.poll_guard(now).is_some()
            {
                return Some(PathRole::Link(
                    u8::try_from(slot).expect("link slots fit u8"),
                ));
            }
        }
        let moving = self.moving.as_mut()?;
        moving.poll_guard(now).map(|_| PathRole::Moving)
    }

    pub(crate) fn on_ecn(
        &mut self,
        role: PathRole,
        ce_marks: u64,
        acked_packets: u64,
        now: Micros,
    ) {
        let Some(path) = self.path(role) else {
            return;
        };
        let target_before = path.estimator.target_bps();
        path.estimator.observe_ecn(ce_marks, acked_packets, now);
        if ce_marks > 0 || path.estimator.target_bps() < target_before {
            path.capacity_drop = None;
            path.pending_camera_drop = None;
            path.on_congested();
        }
    }

    pub(crate) fn take_primary_packets(&mut self) -> (u64, u64) {
        std::mem::take(&mut self.primary_packets)
    }

    pub(crate) fn set_protection_share(&mut self, share: f64) {
        self.protection_share = share.clamp(0.0, 1.0);
    }

    pub(crate) fn initial_pacing_bps(&self) -> u32 {
        paced_target_bps(self.primary.estimator.target_bps())
    }

    pub(crate) fn next_deadline(&self) -> Option<Micros> {
        self.advice
            .iter()
            .flatten()
            .map(|advice| advice.expires_at)
            .chain(self.report_due)
            .chain(
                std::iter::once(&self.primary)
                    .chain(self.moving.as_ref())
                    .chain(self.links.iter().flatten())
                    .flat_map(|path| {
                        path.probe_budget
                            .cluster()
                            .map(|cluster| cluster.planned_end)
                            .into_iter()
                            .chain(path.guard.next_deadline())
                            .chain(path.rtt_backoff.next_deadline())
                    }),
            )
            .min()
    }

    pub(crate) fn refresh(&mut self, now: Micros) {
        let published_changed = std::mem::take(&mut self.published_changed);
        self.expire_advice(now);
        let sending = self.update_demand(now);
        let target = self.media_mut().poll_cadence(now).target_bps;
        if sending
            .as_slice()
            .iter()
            .any(|track| !self.suspended[track_index(*track)])
        {
            self.resume_protection_permille = self.protection_permille();
        }
        let suspended = self.suspended_sources();
        let delivered = self.resume_delivered(sending.as_slice());
        let resume_bps = self.resume_rate_bps(sending.as_slice());
        let draining = self.media_mut().queue_after_drop(target, now);
        let running = sending.as_slice() == [VideoTrack::Camera]
            && self.layer_wanted_any(VideoTrack::Camera)
            && !self.suspended[track_index(VideoTrack::Camera)]
            && !self.layer_wanted_any(VideoTrack::Screen);
        let estimate = target;
        let target = self
            .media_mut()
            .camera_budget(target, resume_bps, running, now);
        let holding_camera_floor = target > estimate;
        let target = if self
            .media()
            .capacity_drop
            .as_ref()
            .is_some_and(|drop| drop.queued)
            && self.layers.iter().any(|layer| layer.wanted)
            && !self.waits_to_resume()
        {
            let surplus = u64::from(target).saturating_sub(resume_bps);
            let reserve = u32::try_from((surplus / 2).min(CAPACITY_DROP_HEADROOM_BPS))
                .expect("bounded reserve fits u32");
            target - reserve
        } else {
            target
        };
        let clear = link_clear(self.media().clear_since.map(|since| since.0), now.0);
        let backed_off = [VideoTrack::Camera, VideoTrack::Screen]
            .into_iter()
            .any(|track| {
                backoff_holds(
                    self.suspended[track_index(track)],
                    self.layer_wanted_any(track),
                    self.resumes[track_index(track)].waits(now),
                )
            });
        if self.media().clear_probe_due
            && ((clear && backed_off)
                || self.camera_probe_after_delay(target, resume_bps, clear, now))
        {
            let goal_bps = u32::try_from(clear_target_bps(resume_bps)).unwrap_or(u32::MAX);
            let path = self.media_mut();
            path.clear_probe_due = !path.estimator.probe_clear_link(goal_bps, now);
        }
        let waiting = [VideoTrack::Camera, VideoTrack::Screen].map(|track| {
            backoff_holds(
                self.suspended[track_index(track)],
                self.layer_wanted_any(track),
                backoff_waits(
                    self.resumes[track_index(track)].waits(now),
                    clear,
                    u64::from(target),
                    resume_bps,
                ) || !delivered
                    || draining,
            )
        });
        self.allocated_layers.clear();
        self.allocated_layers
            .extend(self.layers.iter().map(|layer| LayerDemand {
                wanted: layer.wanted && !waiting[track_index(layer.track)],
                ..*layer
            }));
        let budget = |bps, costs: &[AudioDemand]| {
            allocate(
                bps,
                costs,
                &self.allocated_layers,
                sending.as_slice(),
                self.camera_backup_rung(),
                suspended.as_slice(),
                self.video_uplink(),
            )
        };
        let (plain, audio_count) = self.audio_costs(false);
        let plain = &plain[..audio_count];
        let lean = budget(target, plain);
        let (red, count) = self.audio_costs(true);
        let red = &red[..count];
        let yield_red =
            self.red_yields(target, &lean, red, sending.as_slice(), suspended.as_slice());
        let mut allocation = if yield_red { lean } else { budget(target, red) };
        let mut trim_camera = None;
        if running
            && let Some(rate) = self.measured_move_rate(now)
            && rate < target
        {
            let adjusted = budget(rate, if yield_red { plain } else { red });
            if allocation.targets().iter().all(|target| {
                adjusted
                    .get(target.track)
                    .is_some_and(|next| match target.track {
                        MediaTrack::Video {
                            track: VideoTrack::Camera,
                            ..
                        } if target.bps > 0 => (1..=target.bps).contains(&next),
                        _ => next == target.bps,
                    })
            }) {
                trim_camera = adjusted.targets().iter().find_map(|next| {
                    let old = self.reported?.get(next.track)?;
                    (next.bps < old
                        && next.bps < allocation.get(next.track)?
                        && !target_moved(old, next.bps))
                    .then_some(next.track)
                });
                allocation = adjusted;
            }
        }
        let restoring_red = self.red_yielded && !yield_red;
        self.red_yielded = yield_red;
        for track in [VideoTrack::Camera, VideoTrack::Screen] {
            let index = track_index(track);
            let was_suspended = self.suspended[index];
            let framed = self.framed[index].is_some_and(|last| sending_at(last, now));
            let suspended_now = suspends(
                self.layer_wanted_any(track),
                waiting[index],
                allocation.suspended(track),
                was_suspended,
                framed,
            );
            if !was_suspended
                && suspended_now
                && !published_changed
                && self.media().capacity_drop.is_some()
                && self.media().impairment_window.lost == 0
                && !self.media().reordering
                && self
                    .last_report
                    .is_some_and(|last| now < deadline_after(last, TARGET_REPORT_INTERVAL))
                && !allocation
                    .targets()
                    .iter()
                    .any(|target| self.resumes(target))
            {
                self.red_yielded |= restoring_red;
                continue;
            }
            if !was_suspended && suspended_now {
                self.resumes[index].on_suspended(now);
            } else if was_suspended && !suspended_now {
                self.resumes[index].on_resumed(now);
                self.last_frame[index] = Some(now);
                self.framed[index] = Some(now);
            }
            self.suspended[index] = suspended_now;
        }
        let padding_paused = draining || self.media_mut().pause_padding(now);
        self.padding.set_rate(
            if padding_paused {
                0
            } else {
                let check_floor = holding_camera_floor
                    && !self.suspended[track_index(VideoTrack::Camera)]
                    && !self.media().reordering
                    && self.media().impairment_window.lost == 0;
                self.padding_bps(
                    target,
                    sending.as_slice(),
                    allocation.between_layers() || check_floor,
                )
            },
            now,
        );
        let idle = [VideoTrack::Camera, VideoTrack::Screen].map(|track| {
            self.last_frame[track_index(track)].is_some() && !sending.as_slice().contains(&track)
        });
        let changed = allocation
            .targets()
            .iter()
            .any(|target| self.needs_report(target, idle, trim_camera));
        if !changed {
            if self.moving.is_none() {
                self.trimmed_for_move = None;
            }
            self.report_due = None;
            return;
        }
        let resumed = allocation
            .targets()
            .iter()
            .any(|target| self.resumes(target));
        if !resumed
            && !published_changed
            && let Some(last) = self.last_report
        {
            let due = deadline_after(last, TARGET_REPORT_INTERVAL);
            if now < due {
                self.red_yielded |= restoring_red;
                self.report_due = Some(due);
                return;
            }
        }
        let mut reported = self.reported.unwrap_or(allocation);
        for target in allocation.targets() {
            if self.needs_report(target, idle, trim_camera) {
                self.changed.push(*target);
                reported.set(target.track, target.bps);
            }
        }
        self.trimmed_for_move =
            trim_camera.or(self.trimmed_for_move.filter(|_| self.moving.is_some()));
        self.reported = Some(reported);
        if self.moving.is_some() {
            self.update_demand(now);
        }
        self.started = [false; 2];
        self.last_report = Some(now);
        self.report_due = None;
    }

    pub(crate) fn take_targets(&mut self) -> impl Iterator<Item = TrackTarget> + '_ {
        self.changed.drain(..)
    }

    pub(crate) fn red_yielded(&self) -> bool {
        self.red_yielded
    }

    fn red_yields(
        &self,
        target_bps: u32,
        lean: &Allocation,
        red: &[AudioDemand],
        sending: &[VideoTrack],
        suspended: &[VideoTrack],
    ) -> bool {
        let video_wire_bps = video_floor_wire_bps(self.video_overhead_bytes);
        let video_need_bps: u64 = [VideoTrack::Camera, VideoTrack::Screen]
            .into_iter()
            .filter(|&track| {
                self.allocated_layers
                    .iter()
                    .any(|layer| layer.track == track && layer.wanted)
                    && (sending.contains(&track) || suspended.contains(&track))
                    && !lean.suspended(track)
            })
            .map(|track| {
                if suspended.contains(&track) {
                    u64::from(floor_need_bps(
                        video_wire_bps,
                        self.resume_protection_permille,
                        true,
                    ))
                } else {
                    let protected = u64::from(video_wire_bps)
                        * u64::from(PROTECTION_PERMILLE_MAX + self.protection_permille());
                    protected / u64::from(PROTECTION_PERMILLE_MAX)
                }
            })
            .sum();
        let hysteresis_bps = if self.red_yielded {
            u64::from(VIDEO_RESUME_HYSTERESIS_BPS)
        } else {
            0
        };
        let red_floors_bps: u64 = red
            .iter()
            .map(|demand| u64::from(demand.floor_wire_bps))
            .sum();
        if self.media().impairment_window.lossy() {
            return u64::from(target_bps) < red_floors_bps;
        }
        let need_bps = red_floors_bps + video_need_bps;
        let delivered_bps = self
            .media()
            .estimator
            .measured_throughput_bps()
            .map_or(0, u64::from);
        let undelivered = self.red_yielded && video_need_bps > 0 && delivered_bps < need_bps;
        u64::from(target_bps) < need_bps + hysteresis_bps || undelivered
    }

    fn audio_costs(&self, red: bool) -> ([AudioDemand; 2], usize) {
        let mut costs = [AudioDemand::new(AudioSource::Microphone); 2];
        for (cost, demand) in costs.iter_mut().zip(&self.audio) {
            *cost = AudioDemand {
                floor_wire_bps: audio_floor_wire_bps(
                    self.audio_overhead_bytes[audio_index(demand.source)],
                    red,
                ),
                red,
                ..*demand
            };
        }
        (costs, self.audio.len())
    }

    fn audio_floors(&self) -> ([AudioDemand; 2], usize) {
        if !self.media().impairment_window.lossy() {
            return self.audio_costs(false);
        }
        let mut floors = [AudioDemand::new(AudioSource::Microphone); 2];
        floors[..self.audio.len()].copy_from_slice(&self.audio);
        (floors, self.audio.len())
    }

    fn camera_backup_rung(&self) -> u8 {
        self.camera_backup.unwrap_or(CAMERA_BACKUP_LAYER - 1)
    }

    fn video_uplink(&self) -> VideoUplink {
        VideoUplink {
            floor_wire_bps: video_floor_wire_bps(self.video_overhead_bytes),
            protection_permille: self.protection_permille(),
            resume_protection_permille: self.resume_protection_permille,
        }
    }

    fn protection_permille(&self) -> u32 {
        let permille = (self.protection_share * f64::from(PROTECTION_PERMILLE_MAX)).round();
        (permille as u32).min(PROTECTION_PERMILLE_MAX)
    }

    fn camera_probe_after_delay(
        &self,
        target: u32,
        resume_bps: u64,
        clear: bool,
        now: Micros,
    ) -> bool {
        let path = self.media();
        let camera = track_index(VideoTrack::Camera);
        let samples = &path.feedback_rtts;
        if !(self.suspended[camera]
            && self.resumes[camera].failures == 0
            && self.layer_wanted_any(VideoTrack::Camera)
            && !self.layer_wanted_any(VideoTrack::Screen)
            && u64::from(target) < resume_bps
            && path.rtt_backoff.updated_at == Some(now)
            && path.clear_lost == 0
            && !path.impairment_window.lossy()
            && !path.reordering
            && path.probe_budget.cluster().is_none()
            && samples.len() >= 3
            && samples
                .iter()
                .rev()
                .take(3)
                .all(|rtt| *rtt <= Duration::from_millis(50)))
        {
            return false;
        }
        if let Some(drop) = &path.capacity_drop {
            let Some((suspended, recovered)) =
                self.resumes[camera].suspended_at.zip(path.clear_since)
            else {
                return false;
            };
            return drop.queued
                && path.impairment_window.lost == 0
                && suspended >= drop.at
                && suspended < deadline_after(drop.at, TARGET_REPORT_INTERVAL)
                && u64::from(target) * 100 < resume_bps * RESUME_DELIVERED_PERCENT
                && recovered >= deadline_after(suspended, RESUME_BACKOFF_INITIAL)
                && now >= deadline_after(recovered, TARGET_REPORT_INTERVAL)
                && now
                    >= deadline_after(
                        suspended,
                        CAPACITY_DROP_DRAIN_MAX + Duration::from_micros(RESUME_CLEAR_WINDOW_US),
                    )
                && drop
                    .delivered_bits(now, Duration::from_secs(1))
                    .saturating_mul(10)
                    >= u64::from(target) * 7;
        }
        clear
            && samples.len() >= 4
            && samples
                .iter()
                .rev()
                .take(3)
                .any(|rtt| *rtt <= Duration::from_millis(20))
            && samples.iter().any(|rtt| *rtt >= Duration::from_millis(150))
    }

    fn waits_to_resume(&self) -> bool {
        [VideoTrack::Camera, VideoTrack::Screen]
            .into_iter()
            .any(|track| self.suspended[track_index(track)] && self.layer_wanted_any(track))
    }

    fn layer_wanted_any(&self, track: VideoTrack) -> bool {
        self.layers
            .iter()
            .any(|layer| layer.track == track && layer.wanted)
    }

    fn padding_bps(&self, target_bps: u32, sending: &[VideoTrack], between_layers: bool) -> u32 {
        if !self.waits_to_resume() {
            if between_layers && !self.media().impairment_window.lossy() {
                return u32::try_from(u64::from(target_bps) * LAYER_PADDING_PERCENT / 100)
                    .expect("below the estimate");
            }
            return 0;
        }
        let padded_bps = (self.resume_rate_bps(sending) * SUSPENDED_PADDING_PERCENT / 100)
            .min(u64::from(target_bps));
        u32::try_from(padded_bps).expect("a padding rate below the estimate fits u32")
    }

    fn resume_rate_bps(&self, sending: &[VideoTrack]) -> u64 {
        let video_wire_bps = video_floor_wire_bps(self.video_overhead_bytes);
        let video_need_bps: u64 = [VideoTrack::Camera, VideoTrack::Screen]
            .into_iter()
            .filter(|&track| self.layer_wanted_any(track))
            .map(|track| {
                let suspended = self.suspended[track_index(track)];
                if suspended || sending.contains(&track) {
                    floor_need_bps(video_wire_bps, self.resume_protection_permille, suspended)
                } else {
                    0
                }
            })
            .map(u64::from)
            .sum();
        let (audio, audio_count) = self.audio_floors();
        audio[..audio_count]
            .iter()
            .map(|demand| u64::from(demand.floor_wire_bps))
            .sum::<u64>()
            + video_need_bps
    }

    fn resume_delivered(&self, sending: &[VideoTrack]) -> bool {
        let delivered_bps = self
            .primary
            .estimator
            .measured_throughput_bps()
            .map_or(0, u64::from);
        delivered_bps * 100 >= self.resume_rate_bps(sending) * RESUME_DELIVERED_PERCENT
    }

    fn suspended_sources(&self) -> SendingSources {
        let mut suspended = SendingSources {
            tracks: [VideoTrack::Camera; 2],
            len: 0,
        };
        for track in [VideoTrack::Camera, VideoTrack::Screen] {
            if self.suspended[track_index(track)] {
                suspended.tracks[suspended.len] = track;
                suspended.len += 1;
            }
        }
        suspended
    }

    fn needs_report(
        &self,
        target: &TrackTarget,
        idle: [bool; 2],
        trim_camera: Option<MediaTrack>,
    ) -> bool {
        let reported = self
            .reported
            .and_then(|reported| reported.get(target.track));
        if let MediaTrack::Video { track, layer } = target.track {
            if self.started[track_index(track)] {
                return true;
            }
            if idle[track_index(track)]
                && self.layer_wanted(track, layer)
                && reported.is_some_and(|reported| target.bps < reported)
            {
                return false;
            }
            if trim_camera == Some(target.track)
                || (self.moving.is_none()
                    && self.trimmed_for_move == Some(target.track)
                    && reported.is_some_and(|old| target.bps > old))
            {
                return true;
            }
        }
        reported.is_none_or(|reported| target_moved(reported, target.bps))
    }

    fn resumes(&self, target: &TrackTarget) -> bool {
        target.bps > 0
            && self
                .reported
                .and_then(|reported| reported.get(target.track))
                == Some(0)
    }

    fn layer_wanted(&self, track: VideoTrack, layer: u8) -> bool {
        self.layers
            .iter()
            .any(|demand| demand.track == track && demand.layer == layer && demand.wanted)
    }
}

#[derive(Clone, Copy)]
struct RembAdvice {
    bps: u32,
    expires_at: Micros,
}

#[derive(Debug, Default, Clone, Copy)]
struct ResumeBackoff {
    failures: u32,
    resumed_at: Option<Micros>,
    suspended_at: Option<Micros>,
}

impl ResumeBackoff {
    fn on_suspended(&mut self, now: Micros) {
        let failed = self
            .resumed_at
            .is_some_and(|resumed| now < deadline_after(resumed, RESUME_PROBATION));
        self.failures = if failed {
            self.failures.saturating_add(1)
        } else {
            0
        };
        self.resumed_at = None;
        self.suspended_at = Some(now);
    }

    fn on_resumed(&mut self, now: Micros) {
        self.resumed_at = Some(now);
        self.suspended_at = None;
    }

    fn waits(&self, now: Micros) -> bool {
        let Some(suspended_at) = self.suspended_at else {
            return false;
        };
        let wait = Duration::from_micros(resume_wait_us(self.failures));
        now < deadline_after(suspended_at, wait)
    }
}

fn frame_counts(published: Option<bool>) -> bool {
    !matches!(published, Some(false))
}

fn backoff_holds(suspended: bool, wanted: bool, waits: bool) -> bool {
    suspended && wanted && waits
}

fn link_clear(clear_since_us: Option<u64>, now_us: u64) -> bool {
    match clear_since_us {
        Some(since_us) => now_us >= since_us.saturating_add(RESUME_CLEAR_WINDOW_US),
        None => false,
    }
}

fn loss_above_background(lost: u64, packets: u64) -> bool {
    lost * 1_000 > packets * CLEAR_LOSS_PERMILLE
}

fn clear_lossy(lost: u64, packets: u64) -> bool {
    loss_above_background(lost, packets.max(CLEAR_LOSS_PACKETS_MIN))
}

fn loss_restarts(lost: u64, impaired: bool, clear_lost: u64, clear_packets: u64) -> bool {
    lost > 0 && (impaired || clear_lossy(clear_lost, clear_packets))
}

fn clear_target_bps(resume_bps: u64) -> u64 {
    resume_bps * RESUME_CLEAR_TARGET_FACTOR
}

fn backoff_waits(waits: bool, clear: bool, target_bps: u64, resume_bps: u64) -> bool {
    waits && !(clear && target_bps >= clear_target_bps(resume_bps))
}

fn suspends(
    wanted: bool,
    waiting: bool,
    allocated: bool,
    was_suspended: bool,
    framed: bool,
) -> bool {
    if !wanted {
        return was_suspended;
    }
    waiting || allocated && (was_suspended || framed)
}

fn resume_wait_us(failures: u32) -> u64 {
    if failures == 0 {
        return 0;
    }
    let doublings = if failures - 1 < RESUME_BACKOFF_DOUBLINGS_MAX {
        failures - 1
    } else {
        RESUME_BACKOFF_DOUBLINGS_MAX
    };
    let wait = RESUME_BACKOFF_INITIAL_US << doublings;
    if wait < RESUME_BACKOFF_MAX_US {
        wait
    } else {
        RESUME_BACKOFF_MAX_US
    }
}

const RESUME_BACKOFF_DOUBLINGS_MAX: u32 = 8;

#[derive(Debug, Default)]
struct Padding {
    bps: u32,
    credit_bits: i64,
    refilled_at: Option<Micros>,
}

impl Padding {
    fn set_rate(&mut self, bps: u32, now: Micros) {
        self.refill(now);
        self.bps = bps;
        self.credit_bits = if bps == 0 {
            0
        } else {
            self.credit_bits
                .max(-debt_max_bits(i64::from(bps)))
                .min(PADDING_CREDIT_MAX_BITS)
        };
    }

    fn refill(&mut self, now: Micros) {
        if let Some(at) = self.refilled_at {
            let elapsed = now
                .checked_duration_since(at)
                .unwrap_or(Duration::ZERO)
                .min(PADDING_REFILL_MAX);
            let elapsed_us =
                i64::try_from(elapsed.as_micros()).expect("a bounded refill fits i64 micros");
            self.credit_bits = refill_credit(
                self.credit_bits,
                i64::from(self.bps),
                elapsed_us,
                PADDING_CREDIT_MAX_BITS,
            );
        }
        self.refilled_at = Some(now);
    }

    fn charge(&mut self, len: usize, now: Micros) {
        if self.bps == 0 {
            return;
        }
        self.refill(now);
        self.credit_bits = charge_credit(
            self.credit_bits,
            datagram_bits(len),
            debt_max_bits(i64::from(self.bps)),
        );
    }

    fn next(&mut self, now: Micros) -> ProbeSend {
        if self.bps == 0 {
            return ProbeSend::Idle;
        }
        self.refill(now);
        let bits = PADDING_CREDIT_MAX_BITS;
        if padding_due(self.credit_bits, bits) {
            return ProbeSend::Send;
        }
        let missing = u64::try_from(bits - self.credit_bits).expect("a shortfall is positive");
        let wait_us = (missing * 1_000_000).div_ceil(u64::from(self.bps));
        ProbeSend::Wait(Micros(now.0.saturating_add(wait_us.max(1))))
    }
}

fn datagram_bits(len: usize) -> i64 {
    i64::try_from(len).expect("a datagram length fits i64") * 8
}

const PADDING_REFILL_MAX_US: i64 = 1_000_000;
const PADDING_REFILL_MAX: Duration = Duration::from_secs(1);
const PADDING_DEBT_WINDOW_US: i64 = 500_000;
const PADDING_CREDIT_MAX_BITS: i64 = 2_208;
const PADDING_RATE_MAX_BPS: i64 = 4_294_967_295;

const _: () = assert!(PADDING_REFILL_MAX.as_micros() == PADDING_REFILL_MAX_US as u128);
const _: () = assert!(PADDING_DEBT_WINDOW.as_micros() == PADDING_DEBT_WINDOW_US as u128);
const _: () = assert!(PADDING_CREDIT_MAX_BITS == 8 * UPLINK_PROBE_DATAGRAM_LEN as i64);
const _: () = assert!(PADDING_RATE_MAX_BPS == u32::MAX as i64);

fn debt_max_bits(bps: i64) -> i64 {
    assert!(bps >= 0);
    assert!(bps <= PADDING_RATE_MAX_BPS);
    bps * PADDING_DEBT_WINDOW_US / 1_000_000
}

fn refill_credit(credit_bits: i64, bps: i64, elapsed_us: i64, cap_bits: i64) -> i64 {
    assert!(elapsed_us >= 0);
    assert!(elapsed_us <= PADDING_REFILL_MAX_US);
    assert!(cap_bits >= 0);
    assert!(cap_bits <= PADDING_CREDIT_MAX_BITS);
    assert!(credit_bits <= cap_bits);
    assert!(credit_bits >= -debt_max_bits(bps));
    let credit = credit_bits + bps * elapsed_us / 1_000_000;
    if credit < cap_bits { credit } else { cap_bits }
}

fn charge_credit(credit_bits: i64, bits: i64, debt_bits: i64) -> i64 {
    assert!(bits >= 0);
    assert!(debt_bits >= 0);
    assert!(credit_bits <= PADDING_CREDIT_MAX_BITS);
    assert!(credit_bits >= -debt_bits);
    let credit = credit_bits - bits;
    if credit > -debt_bits {
        credit
    } else {
        -debt_bits
    }
}

fn padding_due(credit_bits: i64, bits: i64) -> bool {
    credit_bits >= bits
}

#[derive(Clone, Copy)]
struct SendingSources {
    tracks: [VideoTrack; 2],
    len: usize,
}

impl SendingSources {
    fn as_slice(&self) -> &[VideoTrack] {
        &self.tracks[..self.len]
    }
}

fn audio_index(source: AudioSource) -> usize {
    match source {
        AudioSource::Microphone => 0,
        AudioSource::ScreenAudio => 1,
    }
}

fn track_index(track: VideoTrack) -> usize {
    match track {
        VideoTrack::Camera => 0,
        VideoTrack::Screen => 1,
    }
}

fn sending_at(last_frame: Micros, now: Micros) -> bool {
    now < deadline_after(last_frame, SOURCE_SENDING_WINDOW)
}

fn paced_target_bps(target_bps: u32) -> u32 {
    let paced = u64::from(target_bps) * MEDIA_PACING_PERCENT / 100;
    u32::try_from(paced).unwrap_or(u32::MAX)
}

fn target_moved(reported: u32, bps: u32) -> bool {
    if (reported == 0) != (bps == 0) {
        return true;
    }
    let delta = u64::from(reported.abs_diff(bps));
    delta * 1_000 >= u64::from(reported) * TARGET_CHANGE_PERMILLE_MIN && delta > 0
}
