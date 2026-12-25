// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::time::Duration;

use crate::media_contract::RTCP_TRANSPORT_CC_STATUS_MAX;

use crate::rtp::VoiceRtpError;
use crate::rtp::allocation_probe::{
    ALLOCATION_PROBE_INTERVAL_US, ALLOCATION_PROBE_SPACING_US, ProbeOutcome,
    allocation_probe_outcome, allocation_probe_rate_bps, next_allocation_probe_at_us,
};
use crate::rtp::loss_based_bwe::{LossBasedBweV2, LossBasedFeedback, LossBasedState};
use crate::rtp::probe_controller::{ProbeCluster, ProbeContext, ProbeController, ProbeLimit};
use crate::rtp::rate_control::{
    DELAY_DECREASE_THROUGHPUT_PERMILLE, FloorReactor, FloorRise, LossBand, OveruseCapacity,
    StandingVerdict, additive_bps, app_limited_bps, delivered_bps, floor_overflowing,
    grown_limit_bps, growth_throughput_bps, loss_band, loss_fell, queue_standing,
    reported_loss_limit_bps, risen_since_us, run_losses_after, scaled_bps, standing_verdict,
};
use crate::rtp::rtcp_feedback::RtcpFeedbackRef;
use crate::rtp::rtcp_transport_cc::{
    TRANSPORT_CC_REORDER_WINDOW_HOLD_US, TRANSPORT_CC_REORDER_WINDOW_MAX_US,
    TRANSPORT_CC_REREPORT_WINDOW_US, TransportCcFeedbackRef,
};
use crate::time::Micros;

pub const BITRATE_BPS_FLOOR: u32 = 8_000;

pub const DEFAULT_CEILING_BPS: u32 = 70_000_000;

const DELAY_DECREASE_INTERVAL: Duration = Duration::from_millis(200);

const STARVED_DELIVERY_PERCENT: u64 = 50;

const ADDITIVE_DETECTOR_DELAY: Duration = Duration::from_millis(100);

const MULTIPLICATIVE_FACTOR_PER_SECOND: f64 = 1.08;

const MULTIPLICATIVE_INCREASE_BPS_MIN: u32 = 1_000;

#[doc = "The round-trip time the estimator assumes until the transport reports one, libwebrtc's"]
#[doc = "`kDefaultRtt`."]
pub const DEFAULT_RTT: Duration = Duration::from_millis(200);

const ALR_START_PERCENT: u64 = 65;

const ALR_STOP_PERCENT: u64 = 80;

const INCREASE_ELAPSED_MAX: Duration = Duration::from_secs(1);

const START_RAMP_FACTOR_PER_SECOND: f64 = 2.0;

const LARGE_DROP_PERCENT: u64 = 66;

const CAPACITY_RESET_HOLD: Duration = Duration::from_millis(300);

const DELAY_DECREASE_NUM: u64 = 90;

const DELAY_DECREASE_DEN: u64 = 100;

pub const TRANSPORT_CC_SEND_HISTORY_MAX: usize = 32_768;

pub const TRANSPORT_CC_SEND_HISTORY_WINDOW: Duration = Duration::from_secs(60);

const TRANSPORT_CC_SEND_HISTORY_RESERVED: usize = 1_024;

const TRANSPORT_CC_DELAY_SAMPLE_US_MAX: i64 = 5_000_000;

const ARRIVAL_REORDER_WINDOW_MAX_US: i64 =
    TRANSPORT_CC_REORDER_WINDOW_MAX_US + TRANSPORT_CC_REORDER_WINDOW_MAX_US / 4;

const ARRIVAL_REORDER_HELD_MAX: usize = 4 * RTCP_TRANSPORT_CC_STATUS_MAX;

const LATE_LOSS_HELD_MAX: usize = 4 * RTCP_TRANSPORT_CC_STATUS_MAX;

const QUEUE_FLOOR_BLOCK_PACKETS: u32 = 64;

const QUEUE_FLOOR_BLOCK_PACKETS_MIN: u32 = 8;

const QUEUE_FLOOR_BLOCK_SPAN_US: i64 = 150_000;

const QUEUE_FLOOR_BASE_PERCENTILE: usize = 10;

const QUEUE_FLOOR_BLOCKS_MAX: usize = 1_024;

const QUEUE_FLOOR_BASE_US: i64 = 10_000_000;

const QUEUE_FLOOR_RISE_MIN_US: i64 = 25_000;

const QUEUE_FLOOR_STANDING_US: i64 = 2_000_000;

const QUEUE_FLOOR_DELIVERY_SPAN_MIN_US: i64 = 250_000;

const RECENT_LOSS_BUCKETS: usize = 10;

const RECENT_LOSS_BUCKET_US: i64 = 50_000;

const TRENDLINE_BURST_US: i64 = 5_000;

const TRENDLINE_ARRIVAL_BURST_US: i64 = 5_000;

const TRENDLINE_ARRIVAL_BURST_DURATION_US_MAX: i64 = 100_000;

const TRENDLINE_REORDERED_RESET_GROUPS: u32 = 3;

const TRENDLINE_WINDOW: usize = 20;

const TRENDLINE_SMOOTHING: f64 = 0.9;

const TRENDLINE_GAIN: f64 = 4.0;

const TRENDLINE_DELTAS_MAX: u32 = 1_000;

const TRENDLINE_DELTAS_GAIN_MAX: u32 = 60;

const OVERUSE_TIME_MS: f64 = 10.0;

const OVERUSE_THRESHOLD_INITIAL_MS: f64 = 12.5;

const OVERUSE_THRESHOLD_MIN_MS: f64 = 6.0;

const OVERUSE_THRESHOLD_MAX_MS: f64 = 600.0;

const OVERUSE_THRESHOLD_UP: f64 = 0.0087;

const OVERUSE_THRESHOLD_DOWN: f64 = 0.039;

const OVERUSE_THRESHOLD_OUTLIER_MS: f64 = 15.0;

const OVERUSE_THRESHOLD_STEP_MS_MAX: f64 = 100.0;

const THROUGHPUT_WINDOW: usize = 8;

#[derive(Debug, Clone, Copy)]
struct RecentRates {
    rates_bps: [u32; THROUGHPUT_WINDOW],
    len: usize,
    next: usize,
}

impl RecentRates {
    const fn new() -> Self {
        Self {
            rates_bps: [0; THROUGHPUT_WINDOW],
            len: 0,
            next: 0,
        }
    }

    fn push(&mut self, rate_bps: u32) {
        if rate_bps == 0 {
            return;
        }
        self.rates_bps[self.next] = rate_bps;
        self.next = (self.next + 1) % THROUGHPUT_WINDOW;
        self.len = (self.len + 1).min(THROUGHPUT_WINDOW);
    }

    fn capacity_bps(&self) -> Option<u32> {
        if self.len == 0 {
            return None;
        }
        let mut ordered = self.rates_bps;
        ordered[..self.len].sort_unstable();
        let index = if self.len >= 4 {
            self.len - 2
        } else {
            self.len - 1
        };
        Some(ordered[index])
    }
}

const ACKED_RATE_WINDOW_INITIAL_US: i64 = 500_000;

const ACKED_RATE_WINDOW_US: i64 = 150_000;

const ACKED_RATE_UNCERTAINTY_SCALE: f64 = 10.0;

const ACKED_RATE_VARIANCE_INITIAL: f64 = 50.0;

const ACKED_RATE_PREDICTION_VARIANCE: f64 = 5.0;

pub const ALLOCATION_PROBE_TIMEOUT: Duration = Duration::from_secs(2);

const SMALLER_PROBE_LEAD: Duration = Duration::from_millis(300);

const PROBE_MEASUREMENT_PACKETS_MIN: u32 = 20;

const PROBE_MEASUREMENT_RECEIVED_PERCENT_MIN: u64 = 80;

const PROBE_MEASUREMENT_SEND_INTERVAL_US_MAX: i64 = 1_000_000;

const PROBE_MEASUREMENT_RECEIVE_INTERVAL_US_MAX: i64 = 2_000_000;

const PROBE_MEASUREMENT_RECEIVE_RATIO_MAX: f64 = 2.0;

const PROBE_MEASUREMENT_UNSATURATED_RATIO: f64 = 0.9;

const PROBE_MEASUREMENT_SATURATED_SCALE: f64 = 0.95;

const PROBE_GRADIENT_ERRORS: f64 = 3.0;

const PROBE_GRADIENT_SAMPLES_MIN: u32 = 3;

const PROBE_GRADIENT_SPAN_US_MIN: i64 = 50_000;

const ACKED_RATE_FAST_CHANGE_VARIANCE: f64 = 200.0;

pub const ECN_WINDOW: Duration = Duration::from_millis(100);

pub const ECN_CE_PERMILLE_MIN: u64 = 10;

const PROBE_CLUSTERS_MEASURED_MAX: usize = 2;

const _: () = assert!(ALLOCATION_PROBE_SPACING_US < ALLOCATION_PROBE_INTERVAL_US);
const _: () = assert!(ALLOCATION_PROBE_TIMEOUT.as_micros() < ALLOCATION_PROBE_INTERVAL_US as u128);
const _: () = assert!(TRANSPORT_CC_SEND_HISTORY_MAX <= 1 << 15);
const _: () = assert!(ARRIVAL_REORDER_HELD_MAX >= RTCP_TRANSPORT_CC_STATUS_MAX);
const _: () = assert!(TRANSPORT_CC_SEND_HISTORY_RESERVED <= TRANSPORT_CC_SEND_HISTORY_MAX);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum TransportCcSendState {
    Empty,
    Sent,
    Unsent,
    ReportedLost,
}

#[derive(Debug, Clone, Copy)]
struct TransportCcSendEntry {
    recorded_us: i64,
    size_bytes: u32,
    state: TransportCcSendState,
}

#[derive(Debug, Clone, Copy)]
struct MatchedTransportCcSend {
    sent_us: i64,
    size_bytes: u32,
}

#[derive(Debug, Clone, Copy)]
enum TransportCcSendMatch {
    Missing,
    Unsent,
    Sent(MatchedTransportCcSend),
    Recovered(MatchedTransportCcSend),
}

fn assert_transport_cc_feedback_bounded(feedback: &TransportCcFeedbackRef<'_>) {
    assert!(!feedback.statuses.is_empty());
    assert_eq!(
        feedback.statuses.len(),
        usize::from(feedback.packet_status_count)
    );
    assert!(feedback.statuses.len() <= RTCP_TRANSPORT_CC_STATUS_MAX);
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct TransportCcDelayObservation {
    pub received: u32,
    pub not_received: u32,
    pub delay_trend_us: i64,
    pub overuse: bool,
    #[doc = "The trendline reads overuse while feedback arrives out of order and the queue floor shows"]
    #[doc = "no queue: the estimate holds, neither growing into a delay that may be rising nor falling,"]
    #[doc = "since reordering alone biases the trendline."]
    pub held: bool,
    pub acknowledged_bps: Option<u32>,
    pub rates: Option<FeedbackRates>,
    pub propagation_sent_us: Option<i64>,
    pub sent_bytes: u64,
    pub last_sent_us: Option<i64>,
    pub reordering: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FeedbackRates {
    pub received_bps: u32,
    pub sent_bps: u32,
}

impl FeedbackRates {
    fn link_slowed(self) -> bool {
        u64::from(self.received_bps) * 100 < u64::from(self.sent_bps) * STARVED_DELIVERY_PERCENT
    }
}

#[derive(Debug, Clone, Copy)]
struct PacketGroup {
    first_send_us: i64,
    last_send_us: i64,
    first_arrival_us: i64,
    last_send_arrival_us: i64,
    last_arrival_us: i64,
    reordered: bool,
}

impl PacketGroup {
    fn starting(sent_us: i64, arrival_us: i64) -> Self {
        Self {
            first_send_us: sent_us,
            last_send_us: sent_us,
            first_arrival_us: arrival_us,
            last_send_arrival_us: arrival_us,
            last_arrival_us: arrival_us,
            reordered: false,
        }
    }

    fn holds(&self, sent_us: i64, arrival_us: i64) -> bool {
        self.belongs_to_burst(sent_us, arrival_us)
            || sent_us - self.first_send_us <= TRENDLINE_BURST_US
    }

    fn belongs_to_burst(&self, sent_us: i64, arrival_us: i64) -> bool {
        let send_delta_us = sent_us - self.last_send_us;
        if send_delta_us == 0 {
            return true;
        }
        if self.reordered {
            return false;
        }
        let propagation_delta_us = arrival_us - self.last_send_arrival_us - send_delta_us;
        propagation_delta_us < 0
            && arrival_us - self.last_arrival_us <= TRENDLINE_ARRIVAL_BURST_US
            && arrival_us - self.first_arrival_us < TRENDLINE_ARRIVAL_BURST_DURATION_US_MAX
    }

    fn absorb(&mut self, sent_us: i64, arrival_us: i64) {
        self.reordered |= sent_us < self.last_send_us;
        if sent_us > self.last_send_us {
            self.last_send_us = sent_us;
            self.last_send_arrival_us = arrival_us;
        }
        self.last_arrival_us = self.last_arrival_us.max(arrival_us);
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct GroupDelta {
    send_delta_us: i64,
    arrival_delta_us: i64,
    arrival_us: i64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum BandwidthUsage {
    Normal,
    Overusing,
    Underusing,
}

#[derive(Debug, Clone)]
struct TrendlineDetector {
    group: Option<PacketGroup>,
    previous_group: Option<PacketGroup>,
    reordered_groups: u32,
    first_arrival_us: Option<i64>,
    deltas: u32,
    accumulated_delay_ms: f64,
    smoothed_delay_ms: f64,
    window: [(f64, f64); TRENDLINE_WINDOW],
    window_len: usize,
    window_next: usize,
    trend: f64,
    previous_trend: f64,
    modified_trend_ms: f64,
    threshold_ms: f64,
    last_threshold_update_ms: Option<f64>,
    time_over_using_ms: Option<f64>,
    overuse_count: u32,
    usage: BandwidthUsage,
}

impl TrendlineDetector {
    fn new() -> Self {
        Self {
            group: None,
            previous_group: None,
            reordered_groups: 0,
            first_arrival_us: None,
            deltas: 0,
            accumulated_delay_ms: 0.0,
            smoothed_delay_ms: 0.0,
            window: [(0.0, 0.0); TRENDLINE_WINDOW],
            window_len: 0,
            window_next: 0,
            trend: 0.0,
            previous_trend: 0.0,
            modified_trend_ms: 0.0,
            threshold_ms: OVERUSE_THRESHOLD_INITIAL_MS,
            last_threshold_update_ms: None,
            time_over_using_ms: None,
            overuse_count: 0,
            usage: BandwidthUsage::Normal,
        }
    }

    fn overusing(&self) -> bool {
        self.usage == BandwidthUsage::Overusing
    }

    fn modified_trend_us(&self) -> i64 {
        (self.modified_trend_ms * 1_000.0).round() as i64
    }

    fn on_packet(&mut self, sent_us: i64, arrival_us: i64) -> bool {
        let Some(delta) = self.group_delta(sent_us, arrival_us) else {
            return false;
        };
        self.update(
            (delta.arrival_delta_us - delta.send_delta_us) as f64 / 1_000.0,
            delta.send_delta_us as f64 / 1_000.0,
            delta.arrival_us,
        );
        true
    }

    fn group_delta(&mut self, sent_us: i64, arrival_us: i64) -> Option<GroupDelta> {
        let Some(group) = self.group.as_mut() else {
            self.group = Some(PacketGroup::starting(sent_us, arrival_us));
            return None;
        };
        if sent_us < group.first_send_us {
            return None;
        }
        if group.holds(sent_us, arrival_us) {
            group.absorb(sent_us, arrival_us);
            return None;
        }
        let completed = *group;
        self.group = Some(PacketGroup::starting(sent_us, arrival_us));
        let Some(previous) = self.previous_group else {
            self.previous_group = Some(completed);
            return None;
        };
        let send_delta_us = completed.last_send_us - previous.last_send_us;
        let arrival_delta_us = completed.last_arrival_us - previous.last_arrival_us;
        if send_delta_us > 0 && arrival_delta_us < 0 {
            self.reordered_groups += 1;
            if self.reordered_groups >= TRENDLINE_REORDERED_RESET_GROUPS {
                self.previous_group = None;
                self.reordered_groups = 0;
            }
            return None;
        }
        self.reordered_groups = 0;
        self.previous_group = Some(completed);
        if send_delta_us <= 0
            || send_delta_us > TRANSPORT_CC_DELAY_SAMPLE_US_MAX
            || arrival_delta_us > TRANSPORT_CC_DELAY_SAMPLE_US_MAX
        {
            return None;
        }
        Some(GroupDelta {
            send_delta_us,
            arrival_delta_us,
            arrival_us: completed.last_arrival_us,
        })
    }

    fn update(&mut self, delay_delta_ms: f64, send_delta_ms: f64, arrival_us: i64) {
        self.deltas = (self.deltas + 1).min(TRENDLINE_DELTAS_MAX);
        let first_arrival_us = *self.first_arrival_us.get_or_insert(arrival_us);
        let arrival_ms = (arrival_us - first_arrival_us) as f64 / 1_000.0;
        self.accumulated_delay_ms += delay_delta_ms;
        self.smoothed_delay_ms = TRENDLINE_SMOOTHING * self.smoothed_delay_ms
            + (1.0 - TRENDLINE_SMOOTHING) * self.accumulated_delay_ms;
        self.window[self.window_next] = (arrival_ms, self.smoothed_delay_ms);
        self.window_next = (self.window_next + 1) % TRENDLINE_WINDOW;
        self.window_len = (self.window_len + 1).min(TRENDLINE_WINDOW);
        if self.window_len == TRENDLINE_WINDOW
            && let Some(slope) = self.window_slope()
        {
            self.trend = slope;
        }
        self.detect(send_delta_ms, arrival_ms);
    }

    fn window_slope(&self) -> Option<f64> {
        let count = self.window_len as f64;
        let points = &self.window[..self.window_len];
        let mean_x = points.iter().map(|point| point.0).sum::<f64>() / count;
        let mean_y = points.iter().map(|point| point.1).sum::<f64>() / count;
        let mut numerator = 0.0;
        let mut denominator = 0.0;
        for (x, y) in points {
            numerator += (x - mean_x) * (y - mean_y);
            denominator += (x - mean_x) * (x - mean_x);
        }
        (denominator > 0.0).then(|| numerator / denominator)
    }

    fn detect(&mut self, send_delta_ms: f64, arrival_ms: f64) {
        if self.deltas < 2 {
            self.usage = BandwidthUsage::Normal;
            return;
        }
        let gain = f64::from(self.deltas.min(TRENDLINE_DELTAS_GAIN_MAX)) * TRENDLINE_GAIN;
        let modified = gain * self.trend;
        self.modified_trend_ms = modified;
        if modified > self.threshold_ms {
            let over = match self.time_over_using_ms {
                None => send_delta_ms / 2.0,
                Some(over) => over + send_delta_ms,
            };
            self.time_over_using_ms = Some(over);
            self.overuse_count = self.overuse_count.saturating_add(1);
            if over > OVERUSE_TIME_MS && self.overuse_count > 1 && self.trend >= self.previous_trend
            {
                self.time_over_using_ms = Some(0.0);
                self.overuse_count = 0;
                self.usage = BandwidthUsage::Overusing;
            }
        } else if modified < -self.threshold_ms {
            self.time_over_using_ms = None;
            self.overuse_count = 0;
            self.usage = BandwidthUsage::Underusing;
        } else {
            self.time_over_using_ms = None;
            self.overuse_count = 0;
            self.usage = BandwidthUsage::Normal;
        }
        self.previous_trend = self.trend;
        self.adapt_threshold(modified, arrival_ms);
    }

    fn adapt_threshold(&mut self, modified_ms: f64, arrival_ms: f64) {
        let last = *self.last_threshold_update_ms.get_or_insert(arrival_ms);
        let magnitude = modified_ms.abs();
        if magnitude > self.threshold_ms + OVERUSE_THRESHOLD_OUTLIER_MS {
            self.last_threshold_update_ms = Some(arrival_ms);
            return;
        }
        let rate = if magnitude < self.threshold_ms {
            OVERUSE_THRESHOLD_DOWN
        } else {
            OVERUSE_THRESHOLD_UP
        };
        let step_ms = (arrival_ms - last).clamp(0.0, OVERUSE_THRESHOLD_STEP_MS_MAX);
        self.threshold_ms = (self.threshold_ms + rate * (magnitude - self.threshold_ms) * step_ms)
            .clamp(OVERUSE_THRESHOLD_MIN_MS, OVERUSE_THRESHOLD_MAX_MS);
        self.last_threshold_update_ms = Some(arrival_ms);
    }
}

#[derive(Debug, Clone, Copy, Default)]
struct AckedPacket {
    arrival_us: i64,
    sent_us: i64,
    size_bytes: u32,
}

#[derive(Debug, Clone)]
struct QueueFloor {
    blocks: VecDeque<(i64, i64)>,
    block_delays_us: [i64; QUEUE_FLOOR_BLOCK_PACKETS as usize],
    block_packets: u32,
    block_first_sent_us: i64,
    medians_us: Box<[i64; QUEUE_FLOOR_BLOCKS_MAX]>,
    rising: Option<FloorRise>,
    reactor: FloorReactor,
    risen_since_sent_us: Option<i64>,
    run_losses: u32,
    run_packets: u32,
    cut_loss: Option<(u32, u32)>,
    delivered_bytes: u64,
    delivered_since_us: Option<i64>,
    delivered_until_us: i64,
    cut_delivered_bps: Option<u64>,
}

impl QueueFloor {
    fn new() -> Self {
        Self {
            blocks: VecDeque::with_capacity(QUEUE_FLOOR_BLOCKS_MAX),
            block_delays_us: [0; QUEUE_FLOOR_BLOCK_PACKETS as usize],
            block_packets: 0,
            block_first_sent_us: i64::MAX,
            medians_us: Box::new([0; QUEUE_FLOOR_BLOCKS_MAX]),
            rising: None,
            reactor: FloorReactor::new(),
            risen_since_sent_us: None,
            run_losses: 0,
            run_packets: 0,
            cut_loss: None,
            delivered_bytes: 0,
            delivered_since_us: None,
            delivered_until_us: 0,
            cut_delivered_bps: None,
        }
    }

    fn restart(&mut self) {
        self.blocks.clear();
        self.block_packets = 0;
        self.block_first_sent_us = i64::MAX;
        self.rising = None;
        self.reactor.restart();
        self.risen_since_sent_us = None;
        self.run_losses = 0;
        self.run_packets = 0;
        self.cut_delivered_bps = None;
        self.cut_loss = None;
        self.restart_delivery();
    }

    fn restart_delivery(&mut self) {
        self.delivered_bytes = 0;
        self.delivered_since_us = None;
        self.delivered_until_us = 0;
    }

    fn on_delivered(&mut self, arrival_us: i64, size_bytes: u32) {
        let since_us = *self.delivered_since_us.get_or_insert(arrival_us);
        if arrival_us > since_us {
            self.delivered_bytes = self.delivered_bytes.saturating_add(u64::from(size_bytes));
        }
        self.delivered_until_us = self.delivered_until_us.max(arrival_us);
    }

    fn delivered_bps(&self) -> Option<u64> {
        let since_us = self.delivered_since_us?;
        delivered_bps(
            self.delivered_bytes,
            self.delivered_until_us - since_us,
            QUEUE_FLOOR_DELIVERY_SPAN_MIN_US,
        )
    }

    fn standing(&self, latest_sent_us: i64) -> bool {
        queue_standing(
            self.risen_since_sent_us,
            latest_sent_us,
            QUEUE_FLOOR_STANDING_US,
        )
    }

    fn note_losses(&mut self, lost: u32, packets: u32) {
        let running = self.risen_since_sent_us.is_some();
        self.run_losses = run_losses_after(self.run_losses, running, lost);
        self.run_packets = run_losses_after(self.run_packets, running, packets);
    }

    fn take_standing_cut(&mut self, latest_sent_us: i64) -> bool {
        let Some(rise) = self.rising.take() else {
            return false;
        };
        let delivered_bps = self.delivered_bps();
        let verdict = standing_verdict(
            true,
            self.standing(latest_sent_us),
            self.run_losses,
            self.cut_delivered_bps,
            delivered_bps,
            self.cut_loss.and_then(|(lost, packets)| {
                loss_fell(lost, packets, self.run_losses, self.run_packets)
            }),
        );
        self.reactor
            .take(rise, latest_sent_us, true, verdict == StandingVerdict::Cut);
        match verdict {
            StandingVerdict::Hold => false,
            StandingVerdict::Cut => {
                self.cut_loss = self.cut_loss.or(Some((self.run_losses, self.run_packets)));
                self.run_losses = 0;
                self.run_packets = 0;
                self.cut_delivered_bps = self.cut_delivered_bps.or(delivered_bps);
                self.restart_delivery();
                true
            }
            StandingVerdict::Rebase => {
                self.restart();
                false
            }
        }
    }

    fn take_rise(&mut self, latest_sent_us: i64, overflowing: bool) -> bool {
        self.rising
            .take()
            .is_some_and(|rise| self.reactor.take(rise, latest_sent_us, overflowing, true))
    }

    fn on_packet(&mut self, packet: AckedPacket, rise_us: i64) {
        let AckedPacket {
            arrival_us,
            sent_us,
            size_bytes,
        } = packet;
        assert!(rise_us > 0);
        self.on_delivered(arrival_us, size_bytes);
        assert!(self.block_packets < QUEUE_FLOOR_BLOCK_PACKETS);
        self.block_delays_us[self.block_packets as usize] = arrival_us - sent_us;
        self.block_packets += 1;
        self.block_first_sent_us = self.block_first_sent_us.min(sent_us);
        let spanned = self.block_packets >= QUEUE_FLOOR_BLOCK_PACKETS_MIN
            && sent_us - self.block_first_sent_us >= QUEUE_FLOOR_BLOCK_SPAN_US;
        if self.block_packets < QUEUE_FLOOR_BLOCK_PACKETS && !spanned {
            return;
        }
        while self
            .blocks
            .front()
            .is_some_and(|(end_us, _)| arrival_us - end_us > QUEUE_FLOOR_BASE_US)
            || self.blocks.len() == QUEUE_FLOOR_BLOCKS_MAX
        {
            self.blocks.pop_front();
        }
        let packets = self.block_packets as usize;
        let median_us = *self.block_delays_us[..packets]
            .select_nth_unstable(packets / 2)
            .1;
        let base_us = self.base_us().unwrap_or(median_us);
        let risen = median_us - base_us > rise_us;
        self.risen_since_sent_us =
            risen_since_us(self.risen_since_sent_us, risen, self.block_first_sent_us);
        self.run_losses = run_losses_after(self.run_losses, risen, 0);
        self.run_packets = run_losses_after(self.run_packets, risen, 0);
        if !risen {
            self.cut_delivered_bps = None;
            self.cut_loss = None;
            self.restart_delivery();
        }
        self.rising = self
            .reactor
            .on_block(median_us, base_us, rise_us, self.block_first_sent_us);
        self.blocks.push_back((arrival_us, median_us));
        self.block_packets = 0;
        self.block_first_sent_us = i64::MAX;
        assert!(self.blocks.len() <= QUEUE_FLOOR_BLOCKS_MAX);
    }

    fn base_us(&mut self) -> Option<i64> {
        let len = self.blocks.len();
        if len == 0 {
            return None;
        }
        for (slot, (_, median_us)) in self.medians_us.iter_mut().zip(&self.blocks) {
            *slot = *median_us;
        }
        Some(
            *self.medians_us[..len]
                .select_nth_unstable(len * QUEUE_FLOOR_BASE_PERCENTILE / 100)
                .1,
        )
    }
}

#[derive(Debug, Clone)]
struct RecentLoss {
    buckets: [(u64, u64); RECENT_LOSS_BUCKETS],
    newest_start_us: Option<i64>,
    newest: usize,
}

impl RecentLoss {
    fn new() -> Self {
        Self {
            buckets: [(0, 0); RECENT_LOSS_BUCKETS],
            newest_start_us: None,
            newest: 0,
        }
    }

    fn add(&mut self, newest_us: i64, received: u32, lost: u32) {
        let start_us = *self.newest_start_us.get_or_insert(newest_us);
        if newest_us >= start_us {
            let steps = (newest_us - start_us) / RECENT_LOSS_BUCKET_US;
            let cleared = usize::try_from(steps.min(RECENT_LOSS_BUCKETS as i64))
                .expect("bounded loss window steps fit usize");
            for _ in 0..cleared {
                self.newest = (self.newest + 1) % RECENT_LOSS_BUCKETS;
                self.buckets[self.newest] = (0, 0);
            }
            self.newest_start_us = Some(start_us + steps * RECENT_LOSS_BUCKET_US);
        }
        let (packets, lost_packets) = &mut self.buckets[self.newest];
        *packets = packets.saturating_add(u64::from(received) + u64::from(lost));
        *lost_packets = lost_packets.saturating_add(u64::from(lost));
        assert!(*lost_packets <= *packets);
    }

    fn overflowing(&self) -> bool {
        let (packets, lost) = self
            .buckets
            .iter()
            .fold((0u64, 0u64), |(packets, lost), bucket| {
                (
                    packets.saturating_add(bucket.0),
                    lost.saturating_add(bucket.1),
                )
            });
        floor_overflowing(lost.min(packets), packets)
    }
}

#[derive(Debug, Clone)]
struct ArrivalOrder {
    held: VecDeque<AckedPacket>,
    window_us: i64,
    period_peak_us: i64,
    period_start_us: Option<i64>,
    newest_arrival_us: Option<i64>,
}

impl ArrivalOrder {
    fn new() -> Self {
        Self {
            held: VecDeque::with_capacity(ARRIVAL_REORDER_HELD_MAX),
            window_us: 0,
            period_peak_us: 0,
            period_start_us: None,
            newest_arrival_us: None,
        }
    }

    fn observe_batch(&mut self, first_arrival_us: i64, last_arrival_us: i64) {
        assert!(first_arrival_us <= last_arrival_us);
        let newest_us = self
            .newest_arrival_us
            .map_or(last_arrival_us, |newest_us| newest_us.max(last_arrival_us));
        if let Some(previous_newest_us) = self.newest_arrival_us
            && first_arrival_us < previous_newest_us
        {
            let overlap_us = previous_newest_us - first_arrival_us;
            let wanted_us = overlap_us
                .saturating_add(overlap_us / 4)
                .min(ARRIVAL_REORDER_WINDOW_MAX_US);
            self.window_us = self.window_us.max(wanted_us);
            self.period_peak_us = self.period_peak_us.max(wanted_us);
        }
        let period_start_us = *self.period_start_us.get_or_insert(newest_us);
        if newest_us - period_start_us >= TRANSPORT_CC_REORDER_WINDOW_HOLD_US {
            self.window_us = self.period_peak_us;
            self.period_peak_us = 0;
            self.period_start_us = Some(newest_us);
        }
        assert!(self.window_us <= ARRIVAL_REORDER_WINDOW_MAX_US);
        assert!(self.period_peak_us <= self.window_us);
        self.newest_arrival_us = Some(newest_us);
    }

    fn reordering(&self) -> bool {
        self.window_us > 0
    }

    fn rise_us(&self) -> i64 {
        QUEUE_FLOOR_RISE_MIN_US.max(self.window_us / 2)
    }

    fn insert(&mut self, packet: AckedPacket) -> Option<AckedPacket> {
        let evicted = if self.held.len() == ARRIVAL_REORDER_HELD_MAX {
            self.held.pop_front()
        } else {
            None
        };
        let key = (packet.arrival_us, packet.sent_us);
        let at = self
            .held
            .partition_point(|held| (held.arrival_us, held.sent_us) <= key);
        self.held.insert(at, packet);
        assert!(self.held.len() <= ARRIVAL_REORDER_HELD_MAX);
        evicted
    }

    fn pop_due(&mut self) -> Option<AckedPacket> {
        let newest_us = self.newest_arrival_us?;
        let horizon_us = newest_us - self.window_us;
        if self.held.front()?.arrival_us > horizon_us {
            return None;
        }
        self.held.pop_front()
    }
}

#[derive(Debug, Clone, Copy)]
struct DeclaredLoss {
    sequence: i64,
    declared_us: i64,
    recovered: bool,
    counted: bool,
}

#[derive(Debug, Clone)]
struct LateLosses {
    declared: VecDeque<DeclaredLoss>,
    capacity: usize,
    uncounted_from: usize,
    released: u32,
    clock_us: i64,
    hold_us: i64,
    period_peak_us: i64,
    period_start_us: Option<i64>,
}

impl LateLosses {
    fn new(capacity: usize) -> Self {
        assert!(capacity > 0 && capacity <= LATE_LOSS_HELD_MAX);
        Self {
            declared: VecDeque::with_capacity(capacity),
            capacity,
            uncounted_from: 0,
            released: 0,
            clock_us: i64::MIN,
            hold_us: 0,
            period_peak_us: 0,
            period_start_us: None,
        }
    }

    fn advance(&mut self, newest_us: i64) {
        self.clock_us = self.clock_us.max(newest_us);
    }

    fn declare(&mut self, sequence: i64, declared_us: i64) {
        assert!(declared_us <= self.clock_us);
        let at = self
            .declared
            .partition_point(|loss| loss.sequence < sequence);
        if self
            .declared
            .get(at)
            .is_some_and(|loss| loss.sequence == sequence)
        {
            return;
        }
        let mut at = at;
        if self.declared.len() == self.capacity {
            if at == 0 {
                self.release(DeclaredLoss {
                    sequence,
                    declared_us,
                    recovered: false,
                    counted: false,
                });
                return;
            }
            let oldest = self
                .declared
                .pop_front()
                .expect("a full declared loss queue");
            self.release(oldest);
            self.uncounted_from = self.uncounted_from.saturating_sub(1);
            self.skip_counted();
            at -= 1;
        }
        self.declared.insert(
            at,
            DeclaredLoss {
                sequence,
                declared_us,
                recovered: false,
                counted: false,
            },
        );
        self.uncounted_from = self.uncounted_from.min(at);
        assert!(at == 0 || self.declared[at - 1].sequence < sequence);
        assert!(
            self.declared
                .get(at + 1)
                .is_none_or(|next| sequence < next.sequence)
        );
        self.assert_ordered();
    }

    fn release(&mut self, loss: DeclaredLoss) {
        if !loss.counted && !loss.recovered {
            self.released = self
                .released
                .checked_add(1)
                .expect("released declared losses fit u32");
        }
    }

    fn restart(&mut self) {
        while let Some(loss) = self.declared.pop_front() {
            self.release(loss);
        }
        self.uncounted_from = 0;
        self.clock_us = i64::MIN;
        self.period_peak_us = 0;
        self.period_start_us = None;
    }

    fn recover(&mut self, sequence: i64) -> bool {
        let at = self
            .declared
            .partition_point(|loss| loss.sequence < sequence);
        let Some(loss) = self
            .declared
            .get_mut(at)
            .filter(|loss| loss.sequence == sequence && !loss.recovered)
        else {
            return false;
        };
        loss.recovered = true;
        let late_us = self.clock_us - loss.declared_us;
        assert!(late_us >= 0);
        let wanted_us = late_us
            .saturating_add(late_us / 4)
            .min(TRANSPORT_CC_REREPORT_WINDOW_US);
        self.hold_us = self.hold_us.max(wanted_us);
        self.period_peak_us = self.period_peak_us.max(wanted_us);
        !loss.counted
    }

    fn expire(&mut self) {
        let newest_us = self.clock_us;
        let period_start_us = *self.period_start_us.get_or_insert(newest_us);
        if newest_us - period_start_us >= TRANSPORT_CC_REORDER_WINDOW_HOLD_US {
            self.hold_us = self.period_peak_us;
            self.period_peak_us = 0;
            self.period_start_us = Some(newest_us);
        }
        while self.declared.front().is_some_and(|loss| {
            loss.counted && newest_us - loss.declared_us > TRANSPORT_CC_REREPORT_WINDOW_US
        }) {
            self.declared.pop_front();
            self.uncounted_from -= 1;
        }
        assert!(self.period_peak_us <= self.hold_us);
        assert!(self.hold_us <= TRANSPORT_CC_REREPORT_WINDOW_US);
        assert!(self.uncounted_from <= self.declared.len());
    }

    fn count_matured(&mut self) -> u32 {
        let newest_us = self.clock_us;
        let mut lost = std::mem::take(&mut self.released);
        while let Some(loss) = self.declared.get_mut(self.uncounted_from) {
            assert!(!loss.counted);
            if loss.declared_us.saturating_add(self.hold_us) > newest_us {
                break;
            }
            loss.counted = true;
            lost += u32::from(!loss.recovered);
            self.uncounted_from += 1;
            self.skip_counted();
        }
        self.assert_ordered();
        lost
    }

    fn skip_counted(&mut self) {
        while self
            .declared
            .get(self.uncounted_from)
            .is_some_and(|loss| loss.counted)
        {
            self.uncounted_from += 1;
        }
    }

    fn assert_ordered(&self) {
        assert!(self.declared.len() <= self.capacity);
        assert!(self.uncounted_from <= self.declared.len());
        debug_assert!(
            self.declared
                .iter()
                .zip(self.declared.iter().skip(1))
                .all(|(earlier, later)| earlier.sequence < later.sequence)
        );
        debug_assert!(
            self.declared
                .iter()
                .take(self.uncounted_from)
                .all(|loss| loss.counted)
        );
        debug_assert!(
            self.declared
                .get(self.uncounted_from)
                .is_none_or(|loss| !loss.counted)
        );
    }
}

#[derive(Debug, Clone, Copy)]
struct AcknowledgedBitrate {
    estimate_kbps: Option<f64>,
    variance: f64,
    window_bytes: u64,
    window_elapsed_us: i64,
    previous_arrival_us: Option<i64>,
}

impl AcknowledgedBitrate {
    fn new() -> Self {
        Self {
            estimate_kbps: None,
            variance: ACKED_RATE_VARIANCE_INITIAL,
            window_bytes: 0,
            window_elapsed_us: 0,
            previous_arrival_us: None,
        }
    }

    fn expect_fast_rate_change(&mut self) {
        self.variance += ACKED_RATE_FAST_CHANGE_VARIANCE;
    }

    fn estimate_bps(&self) -> Option<u32> {
        let estimate_kbps = self.estimate_kbps?;
        let bps = (estimate_kbps * 1_000.0)
            .round()
            .clamp(0.0, f64::from(u32::MAX));
        Some(bps as u32)
    }

    fn on_packet(&mut self, arrival_us: i64, size_bytes: u32) {
        let window_us = if self.estimate_kbps.is_some() {
            ACKED_RATE_WINDOW_US
        } else {
            ACKED_RATE_WINDOW_INITIAL_US
        };
        let Some(sample_kbps) = self.sample_kbps(arrival_us, size_bytes, window_us) else {
            return;
        };
        self.update(sample_kbps);
    }

    fn update(&mut self, sample_kbps: f64) {
        let Some(estimate_kbps) = self.estimate_kbps else {
            self.estimate_kbps = Some(sample_kbps);
            return;
        };
        let uncertainty = if estimate_kbps > 0.0 {
            ACKED_RATE_UNCERTAINTY_SCALE * (estimate_kbps - sample_kbps).abs() / estimate_kbps
        } else {
            0.0
        };
        let sample_variance = uncertainty * uncertainty;
        let predicted_variance = self.variance + ACKED_RATE_PREDICTION_VARIANCE;
        let weight = sample_variance + predicted_variance;
        self.estimate_kbps =
            Some((sample_variance * estimate_kbps + predicted_variance * sample_kbps) / weight);
        self.variance = sample_variance * predicted_variance / weight;
    }

    fn sample_kbps(&mut self, arrival_us: i64, size_bytes: u32, window_us: i64) -> Option<f64> {
        assert!(window_us > 0);
        let mut arrival_us = arrival_us;
        if let Some(previous) = self.previous_arrival_us
            && arrival_us < previous
        {
            if previous - arrival_us > window_us {
                self.previous_arrival_us = None;
                self.window_bytes = 0;
                self.window_elapsed_us = 0;
            } else {
                arrival_us = previous;
            }
        }
        if let Some(previous) = self.previous_arrival_us {
            let gap_us = arrival_us - previous;
            self.window_elapsed_us += gap_us;
            if gap_us > window_us {
                self.window_bytes = 0;
                self.window_elapsed_us %= window_us;
            }
        }
        self.previous_arrival_us = Some(arrival_us);
        let mut sample_kbps = None;
        if self.window_elapsed_us >= window_us {
            sample_kbps = Some(self.window_bytes as f64 * 8_000.0 / window_us as f64);
            self.window_elapsed_us -= window_us;
            self.window_bytes = 0;
        }
        self.window_bytes = self.window_bytes.saturating_add(u64::from(size_bytes));
        sample_kbps
    }
}

#[doc = "The least-squares slope of the one-way delay of a probe cluster's packets over their send"]
#[doc = "times: how fast the bottleneck queue grew while the cluster ran. Reordering spreads the arrivals"]
#[doc = "of a cluster wider than the link did, but leaves the mean delay of each send time where the"]
#[doc = "queue put it, so the slope finds the rate the link sent where the arrival span does not."]
#[doc = "The noise reordering adds to every delay makes the slope of a short cluster uncertain, so the"]
#[doc = "cluster counts the growth [`PROBE_GRADIENT_ERRORS`] standard errors above the slope: a rate it"]
#[doc = "reports is one the link sent with about 98 % confidence."]
#[derive(Debug, Clone, Copy, Default)]
struct DelayGradient {
    origin: Option<(i64, i64)>,
    samples: u32,
    sum_t: f64,
    sum_d: f64,
    sum_tt: f64,
    sum_td: f64,
    sum_dd: f64,
}

impl DelayGradient {
    fn add(&mut self, sent_us: i64, arrival_us: i64) {
        let delay_us = arrival_us - sent_us;
        let (origin_sent_us, origin_delay_us) = *self.origin.get_or_insert((sent_us, delay_us));
        let t = (sent_us - origin_sent_us) as f64;
        let d = (delay_us - origin_delay_us) as f64;
        self.samples = self.samples.saturating_add(1);
        self.sum_t += t;
        self.sum_d += d;
        self.sum_tt += t * t;
        self.sum_td += t * d;
        self.sum_dd += d * d;
    }

    #[doc = "The queue growth the cluster's delays allow at most: the slope plus"]
    #[doc = "[`PROBE_GRADIENT_ERRORS`] standard errors, at least zero."]
    fn growth_upper(&self) -> Option<f64> {
        if self.samples < PROBE_GRADIENT_SAMPLES_MIN {
            return None;
        }
        let n = f64::from(self.samples);
        let t_spread = self.sum_tt - self.sum_t * self.sum_t / n;
        if t_spread <= 0.0 {
            return None;
        }
        let d_spread = self.sum_dd - self.sum_d * self.sum_d / n;
        let slope = (self.sum_td - self.sum_t * self.sum_d / n) / t_spread;
        let residual = (d_spread - slope * slope * t_spread).max(0.0);
        let error = (residual / (n - 2.0) / t_spread).sqrt();
        let upper = slope + PROBE_GRADIENT_ERRORS * error;
        upper.is_finite().then_some(upper.max(0.0))
    }
}

#[doc = "What one probe cluster measured once its feedback passed its window."]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ProbeClusterResult {
    pub id: u32,
    #[doc = "The rate its arrival span shows, if its arrivals allow one."]
    pub measured_bps: Option<u32>,
    #[doc = "For a cluster whose arrivals came out of send order, the rate its delay gradient shows"]
    #[doc = "the link sent."]
    pub reordered_passed_bps: Option<u32>,
}

#[derive(Debug, Clone, Copy)]
struct ProbeMeasurement {
    start_us: i64,
    window_us: i64,
    received_min: u32,
    reorder_robust: bool,
    window_first_send_us: Option<i64>,
    reported: u32,
    received: u32,
    received_bytes: u64,
    first_send: Option<(i64, u32)>,
    last_send: Option<(i64, u32)>,
    first_arrival: Option<(i64, u32)>,
    last_arrival_us: Option<i64>,
    reordered: bool,
    gradient: DelayGradient,
    passed: bool,
}

impl ProbeMeasurement {
    fn new(start_us: i64, window_us: i64, received_min: u32, reorder_robust: bool) -> Self {
        assert!(window_us > 0);
        assert!(received_min > 0);
        Self {
            start_us,
            window_us,
            received_min,
            reorder_robust,
            window_first_send_us: None,
            reported: 0,
            received: 0,
            received_bytes: 0,
            first_send: None,
            last_send: None,
            first_arrival: None,
            last_arrival_us: None,
            reordered: false,
            gradient: DelayGradient::default(),
            passed: false,
        }
    }

    fn observe(&mut self, sent_us: i64, arrival: Option<(i64, u32)>) {
        if sent_us < self.start_us {
            return;
        }
        let window_first_send_us = *self.window_first_send_us.get_or_insert(sent_us);
        if sent_us - window_first_send_us > self.window_us {
            self.passed = true;
            return;
        }
        self.reported = self
            .reported
            .checked_add(1)
            .expect("bounded probe measurement packet count fits u32");
        let Some((arrival_us, size_bytes)) = arrival else {
            return;
        };
        self.receive(sent_us, arrival_us, size_bytes);
    }

    #[doc = "A packet of the window reported lost earlier whose arrival a later feedback reported before"]
    #[doc = "the measurement passed."]
    fn recover(&mut self, sent_us: i64, arrival_us: i64, size_bytes: u32) {
        let in_window = self
            .window_first_send_us
            .is_some_and(|first_us| sent_us >= first_us && sent_us - first_us <= self.window_us);
        if self.passed || !in_window {
            return;
        }
        self.reordered = true;
        self.receive(sent_us, arrival_us, size_bytes);
    }

    fn receive(&mut self, sent_us: i64, arrival_us: i64, size_bytes: u32) {
        self.received = self
            .received
            .checked_add(1)
            .expect("bounded probe measurement packet count fits u32");
        self.received_bytes = self.received_bytes.saturating_add(u64::from(size_bytes));
        if self
            .first_send
            .is_none_or(|(first_us, _)| sent_us < first_us)
        {
            self.first_send = Some((sent_us, size_bytes));
        }
        if self.last_send.is_none_or(|(last_us, _)| sent_us >= last_us) {
            self.last_send = Some((sent_us, size_bytes));
        }
        if self
            .first_arrival
            .is_none_or(|(first_us, _)| arrival_us < first_us)
        {
            self.first_arrival = Some((arrival_us, size_bytes));
        }
        if self
            .last_arrival_us
            .is_some_and(|last_us| arrival_us < last_us)
        {
            self.reordered = true;
        }
        if self
            .last_arrival_us
            .is_none_or(|last_us| arrival_us > last_us)
        {
            self.last_arrival_us = Some(arrival_us);
        }
        self.gradient.add(sent_us, arrival_us);
    }

    fn sustained_delivery(&self, demand_bps: u32) -> bool {
        if !self.passed
            || self.received != self.reported
            || self.reordered
            || self.bitrate_bps().is_none_or(|bps| bps < demand_bps)
        {
            return false;
        }
        let (Some((first_sent, _)), Some((last_sent, _)), Some((first_at, _)), Some(last_at)) = (
            self.first_send,
            self.last_send,
            self.first_arrival,
            self.last_arrival_us,
        ) else {
            return false;
        };
        let sent = last_sent - first_sent;
        let received = last_at - first_at;
        sent >= self.window_us / 2
            && sent as f64 >= received as f64 * PROBE_MEASUREMENT_UNSATURATED_RATIO
    }

    fn bitrate_bps(&self) -> Option<u32> {
        if self.received < self.received_min {
            return None;
        }
        let saturated = u64::from(self.received) * 100
            < u64::from(self.reported) * PROBE_MEASUREMENT_RECEIVED_PERCENT_MIN;
        let (first_send_us, _) = self.first_send?;
        let (last_send_us, last_send_bytes) = self.last_send?;
        let (first_arrival_us, first_arrival_bytes) = self.first_arrival?;
        let last_arrival_us = self.last_arrival_us?;
        let receive_interval_us = last_arrival_us - first_arrival_us;
        if receive_interval_us <= 0
            || receive_interval_us > PROBE_MEASUREMENT_RECEIVE_INTERVAL_US_MAX
        {
            return None;
        }
        let receive_bits = self
            .received_bytes
            .saturating_sub(u64::from(first_arrival_bytes))
            * 8;
        let receive_bps = receive_bits as f64 * 1_000_000.0 / receive_interval_us as f64;
        if saturated {
            return rounded_probe_bps(PROBE_MEASUREMENT_SATURATED_SCALE * receive_bps);
        }
        let send_interval_us = last_send_us - first_send_us;
        if send_interval_us <= 0 || send_interval_us > PROBE_MEASUREMENT_SEND_INTERVAL_US_MAX {
            return None;
        }
        let send_bits = self
            .received_bytes
            .saturating_sub(u64::from(last_send_bytes))
            * 8;
        let send_bps = send_bits as f64 * 1_000_000.0 / send_interval_us as f64;
        if receive_bps > PROBE_MEASUREMENT_RECEIVE_RATIO_MAX * send_bps {
            return None;
        }
        let measured_bps = if receive_bps < PROBE_MEASUREMENT_UNSATURATED_RATIO * send_bps {
            PROBE_MEASUREMENT_SATURATED_SCALE * receive_bps
        } else {
            send_bps.min(receive_bps)
        };
        rounded_probe_bps(measured_bps)
    }

    #[doc = "The rate a cluster whose arrivals came out of send order shows the link sent: the bytes"]
    #[doc = "that arrived over the send span, slowed by the queue the cluster built,"]
    #[doc = "`send / (1 + growth)`, since a link at rate C with a cluster sent at R grows its queue"]
    #[doc = "by `R / C - 1` seconds a second. None for a cluster that arrived in order, whose arrival"]
    #[doc = "span measures the link."]
    fn reordered_passed_bps(&self) -> Option<u32> {
        if !self.reorder_robust || !self.reordered || self.received < self.received_min {
            return None;
        }
        let saturated = u64::from(self.received) * 100
            < u64::from(self.reported) * PROBE_MEASUREMENT_RECEIVED_PERCENT_MIN;
        let (first_send_us, _) = self.first_send?;
        let (last_send_us, last_send_bytes) = self.last_send?;
        let send_interval_us = last_send_us - first_send_us;
        if !(PROBE_GRADIENT_SPAN_US_MIN..=PROBE_MEASUREMENT_SEND_INTERVAL_US_MAX)
            .contains(&send_interval_us)
        {
            return None;
        }
        let send_bits = self
            .received_bytes
            .saturating_sub(u64::from(last_send_bytes))
            * 8;
        let send_bps = send_bits as f64 * 1_000_000.0 / send_interval_us as f64;
        let growth = self.gradient.growth_upper()?;
        let passed_bps = send_bps / (1.0 + growth);
        if saturated {
            return rounded_probe_bps(PROBE_MEASUREMENT_SATURATED_SCALE * passed_bps);
        }
        rounded_probe_bps(passed_bps)
    }
}

#[derive(Debug, Clone, Copy, Default)]
struct OfferedRate {
    first_sent_us: Option<i64>,
    last_sent: Option<(i64, u32)>,
    bytes: u64,
}

impl OfferedRate {
    fn observe(&mut self, sent_us: i64, size_bytes: u32) {
        self.bytes = self.bytes.saturating_add(u64::from(size_bytes));
        if self.first_sent_us.is_none_or(|first_us| sent_us < first_us) {
            self.first_sent_us = Some(sent_us);
        }
        if self.last_sent.is_none_or(|(last_us, _)| sent_us >= last_us) {
            self.last_sent = Some((sent_us, size_bytes));
        }
    }

    fn bitrate_bps(&self) -> u32 {
        let (Some(first_us), Some((last_us, last_bytes))) = (self.first_sent_us, self.last_sent)
        else {
            return u32::MAX;
        };
        let elapsed_us = last_us - first_us;
        if elapsed_us <= 0 {
            return u32::MAX;
        }
        let bits = self.bytes.saturating_sub(u64::from(last_bytes)) * 8;
        let bitrate = bits.saturating_mul(1_000_000)
            / u64::try_from(elapsed_us).expect("positive transport send interval fits u64");
        u32::try_from(bitrate.min(u64::from(u32::MAX))).expect("clamped offered rate fits u32")
    }
}

const DELIVERY_WINDOW_US: i64 = 200_000;
const _: () = assert!(DELIVERY_WINDOW_US % 20_000 == 0);
const _: () = assert!(DELIVERY_WINDOW_US >= 100_000);

#[derive(Debug, Clone, Copy)]
struct DeliveryWindow {
    start_us: Option<i64>,
    bytes: u64,
    sample_bps: Option<u32>,
}

impl DeliveryWindow {
    const fn new() -> Self {
        Self {
            start_us: None,
            bytes: 0,
            sample_bps: None,
        }
    }

    fn observe(&mut self, acked: &[AckedPacket]) {
        for packet in acked {
            let Some(start_us) = self.start_us else {
                self.start_us = Some(packet.arrival_us);
                continue;
            };
            self.bytes = self
                .bytes
                .checked_add(u64::from(packet.size_bytes))
                .expect("bounded delivery window byte count fits u64");
            let elapsed_us = packet.arrival_us.saturating_sub(start_us);
            if elapsed_us < DELIVERY_WINDOW_US {
                continue;
            }
            let bitrate = self
                .bytes
                .checked_mul(8_000_000)
                .expect("bounded delivery window numerator fits u64")
                / u64::try_from(elapsed_us).expect("positive delivery window fits u64");
            self.sample_bps = Some(
                u32::try_from(bitrate.min(u64::from(u32::MAX)))
                    .expect("clamped delivery window rate fits u32"),
            );
            self.start_us = Some(packet.arrival_us);
            self.bytes = 0;
        }
    }
}

fn acked_throughput_bps(acked: &[AckedPacket]) -> Option<u32> {
    let [first, rest @ ..] = acked else {
        return None;
    };
    let last = rest.last()?;
    let interval_bytes = rest
        .iter()
        .map(|packet| u64::from(packet.size_bytes))
        .sum::<u64>();
    let elapsed_us = last
        .arrival_us
        .checked_sub(first.arrival_us)
        .expect("transport feedback arrival interval fits i64");
    if elapsed_us <= 0 || interval_bytes == 0 {
        return None;
    }
    let bitrate = interval_bytes
        .checked_mul(8_000_000)
        .expect("bounded transport throughput numerator fits u64")
        .checked_div(
            u64::try_from(elapsed_us).expect("positive transport feedback interval must fit u64"),
        )
        .expect("positive transport feedback interval must be nonzero")
        .min(u64::from(u32::MAX));
    Some(u32::try_from(bitrate).expect("clamped transport throughput must fit u32"))
}

fn feedback_newest_arrival_us(feedback: &TransportCcFeedbackRef<'_>, reference_us: i64) -> i64 {
    let mut arrival_us = reference_us;
    let mut newest_us = reference_us;
    for status in feedback.statuses.iter().filter(|status| status.received) {
        arrival_us = arrival_us
            .checked_add(i64::from(status.delta_us))
            .expect("transport feedback arrival timestamp fits i64");
        newest_us = newest_us.max(arrival_us);
    }
    newest_us
}

fn rounded_probe_bps(measured_bps: f64) -> Option<u32> {
    let measured_bps = measured_bps.round().clamp(0.0, f64::from(u32::MAX));
    (measured_bps >= 1.0).then_some(measured_bps as u32)
}

#[derive(Debug, Clone)]
pub struct TransportCcSendHistory<const N: usize = TRANSPORT_CC_SEND_HISTORY_MAX> {
    entries: VecDeque<TransportCcSendEntry>,
    front_sequence: i64,
    latest_us: i64,
    last_arrival_us: Option<i64>,
    trendline: TrendlineDetector,
    arrival_order: ArrivalOrder,
    late_losses: LateLosses,
    queue_floor: QueueFloor,
    acknowledged: AcknowledgedBitrate,
    recent_loss: RecentLoss,
    measured_throughput_bps: Option<u32>,
    capacity_window: DeliveryWindow,
    probe: Option<ProbeMeasurement>,
    clusters: [Option<(u32, ProbeMeasurement)>; PROBE_CLUSTERS_MEASURED_MAX],
}

impl<const N: usize> TransportCcSendHistory<N> {
    pub fn new() -> Self {
        const { assert!(N > 0) };
        const { assert!(N <= 1 << 15) };
        Self {
            entries: VecDeque::with_capacity(N.min(TRANSPORT_CC_SEND_HISTORY_RESERVED)),
            front_sequence: 0,
            latest_us: 0,
            last_arrival_us: None,
            trendline: TrendlineDetector::new(),
            arrival_order: ArrivalOrder::new(),
            late_losses: LateLosses::new(N.min(LATE_LOSS_HELD_MAX)),
            queue_floor: QueueFloor::new(),
            acknowledged: AcknowledgedBitrate::new(),
            recent_loss: RecentLoss::new(),
            measured_throughput_bps: None,
            capacity_window: DeliveryWindow::new(),
            probe: None,
            clusters: [None; PROBE_CLUSTERS_MEASURED_MAX],
        }
    }

    pub fn len(&self) -> usize {
        self.entries.len()
    }

    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    pub fn begin_probe_measurement(&mut self, start: Micros, window: Duration) {
        let start_us = i64::try_from(start.0).expect("probe start time fits i64 microseconds");
        let window_us = i64::try_from(window.as_micros()).expect("probe window fits i64");
        self.probe = Some(ProbeMeasurement::new(
            start_us,
            window_us,
            PROBE_MEASUREMENT_PACKETS_MIN,
            false,
        ));
        self.acknowledged.expect_fast_rate_change();
    }

    pub fn probe_measurement_complete(&self) -> bool {
        self.probe.is_some_and(|probe| probe.passed)
    }

    pub fn take_probe_measurement(&mut self) -> Option<u32> {
        self.probe.take()?.bitrate_bps()
    }

    #[doc = "Measures the packets sent from `start` for `window` as probe cluster `id` of `packets`"]
    #[doc = "probe packets, next to at most one earlier cluster still waiting for its feedback. The"]
    #[doc = "cluster measures once [`PROBE_MEASUREMENT_RECEIVED_PERCENT_MIN`] of its packets arrived,"]
    #[doc = "as libwebrtc's `ProbeBitrateEstimator` needs 80 % of the cluster's packets."]
    pub fn begin_probe_cluster(&mut self, id: u32, start: Micros, window: Duration, packets: u32) {
        let start_us = i64::try_from(start.0).expect("probe start time fits i64 microseconds");
        let window_us = i64::try_from(window.as_micros()).expect("probe window fits i64");
        let slot = self
            .clusters
            .iter()
            .position(Option::is_none)
            .unwrap_or_else(|| {
                self.clusters
                    .iter()
                    .enumerate()
                    .min_by_key(|(_, slot)| slot.map(|(_, probe)| probe.start_us))
                    .map(|(index, _)| index)
                    .expect("the cluster slots are non-empty")
            });
        let received_min = u32::try_from(
            (u64::from(packets) * PROBE_MEASUREMENT_RECEIVED_PERCENT_MIN)
                .div_ceil(100)
                .max(1),
        )
        .expect("a cluster's packet count fits u32");
        self.clusters[slot] = Some((
            id,
            ProbeMeasurement::new(start_us, window_us, received_min, true),
        ));
    }

    #[doc = "The result of a probe cluster whose window feedback has passed."]
    pub fn take_probe_cluster_result(&mut self) -> Option<ProbeClusterResult> {
        let slot = self
            .clusters
            .iter_mut()
            .find(|slot| slot.is_some_and(|(_, probe)| probe.passed))?;
        let (id, probe) = slot.take().expect("a passed cluster slot is filled");
        Some(ProbeClusterResult {
            id,
            measured_bps: probe.bitrate_bps(),
            reordered_passed_bps: probe.reordered_passed_bps(),
        })
    }

    pub fn pending_send_tail(&self, since: Micros) -> (usize, u64) {
        let since = i64::try_from(since.0).unwrap_or(i64::MAX);
        let mut packets = 0;
        let mut bytes = 0;
        for entry in self.entries.iter().rev().take(64) {
            if entry.recorded_us < since {
                break;
            }
            match entry.state {
                TransportCcSendState::Sent => {
                    packets += 1;
                    bytes += u64::from(entry.size_bytes);
                }
                TransportCcSendState::Unsent => {}
                TransportCcSendState::Empty | TransportCcSendState::ReportedLost => break,
            }
        }
        (packets, bytes)
    }

    pub fn record_send_with_size(&mut self, sequence: u16, now: Micros, size_bytes: usize) {
        let sent_us = i64::try_from(now.0).expect("transport send time fits i64 microseconds");
        self.latest_us = self.latest_us.max(sent_us);
        self.record(
            sequence,
            TransportCcSendEntry {
                recorded_us: sent_us,
                size_bytes: u32::try_from(size_bytes).expect("transport packet length fits u32"),
                state: TransportCcSendState::Sent,
            },
        );
    }

    pub fn record_unsent(&mut self, sequence: u16) {
        self.record(
            sequence,
            TransportCcSendEntry {
                recorded_us: self.latest_us,
                size_bytes: 0,
                state: TransportCcSendState::Unsent,
            },
        );
    }

    fn back_sequence(&self) -> Option<i64> {
        let len = i64::try_from(self.entries.len()).expect("bounded send history length fits i64");
        (len > 0).then(|| self.front_sequence + len - 1)
    }

    fn unwrap_sequence(&self, sequence: u16) -> Option<i64> {
        let back = self.back_sequence()?;
        let back_wire = u16::try_from(back.rem_euclid(1 << 16)).expect("wire sequence fits u16");
        let delta = sequence.wrapping_sub(back_wire) as i16;
        Some(back + i64::from(delta))
    }

    fn record(&mut self, sequence: u16, entry: TransportCcSendEntry) {
        let Some(unwrapped) = self.unwrap_sequence(sequence) else {
            self.late_losses.restart();
            self.front_sequence = i64::from(sequence);
            self.entries.push_back(entry);
            return;
        };
        let back = self
            .back_sequence()
            .expect("a non-empty send history has a back sequence");
        if unwrapped < self.front_sequence {
            return;
        }
        if unwrapped <= back {
            let offset = usize::try_from(unwrapped - self.front_sequence)
                .expect("an in-window sequence offset fits usize");
            self.entries[offset] = entry;
            return;
        }
        let gap = unwrapped - back - 1;
        if gap >= i64::try_from(N).expect("history capacity fits i64") {
            self.entries.clear();
            self.front_sequence = unwrapped;
            self.entries.push_back(entry);
            return;
        }
        for _ in 0..gap {
            self.entries.push_back(TransportCcSendEntry {
                recorded_us: entry.recorded_us,
                size_bytes: 0,
                state: TransportCcSendState::Empty,
            });
        }
        self.entries.push_back(entry);
        self.prune();
    }

    fn prune(&mut self) {
        let window_us = i64::try_from(TRANSPORT_CC_SEND_HISTORY_WINDOW.as_micros())
            .expect("send history window fits i64");
        let oldest_us = self.latest_us.saturating_sub(window_us);
        while self.entries.len() > N
            || self
                .entries
                .front()
                .is_some_and(|front| front.recorded_us < oldest_us)
        {
            self.entries.pop_front();
            self.front_sequence += 1;
        }
        assert!(self.entries.len() <= N);
    }

    pub fn measured_throughput_bps(&self) -> Option<u32> {
        self.measured_throughput_bps
    }

    pub fn take_capacity_sample_bps(&mut self) -> Option<u32> {
        self.capacity_window.sample_bps.take()
    }

    pub fn observe_feedback(
        &mut self,
        feedback: &TransportCcFeedbackRef<'_>,
    ) -> TransportCcDelayObservation {
        assert_transport_cc_feedback_bounded(feedback);
        let mut observation = TransportCcDelayObservation::default();
        self.measured_throughput_bps = None;
        let was_reordering = self.arrival_order.reordering();
        let reference_us = self.unwrap_reference_time(feedback.reference_time_64ms);
        let newest_us = feedback_newest_arrival_us(feedback, reference_us);
        self.late_losses.advance(newest_us);
        let mut arrival_us = reference_us;
        let mut acked = [AckedPacket::default(); RTCP_TRANSPORT_CC_STATUS_MAX];
        let mut acked_len = 0usize;
        let mut offered = OfferedRate::default();
        for status in feedback.statuses {
            if status.received {
                arrival_us = arrival_us
                    .checked_add(i64::from(status.delta_us))
                    .expect("transport feedback arrival timestamp fits i64");
            }
            let entry = match self.take_send(status.sequence, status.received) {
                TransportCcSendMatch::Missing | TransportCcSendMatch::Unsent => continue,
                TransportCcSendMatch::Recovered(entry) => {
                    observation.received = observation
                        .received
                        .checked_add(self.recover_late(status.sequence))
                        .expect("bounded transport feedback status count fits u32");
                    self.recover_in_clusters(entry.sent_us, arrival_us, entry.size_bytes);
                    acked[acked_len] = AckedPacket {
                        arrival_us,
                        sent_us: entry.sent_us,
                        size_bytes: entry.size_bytes,
                    };
                    acked_len += 1;
                    continue;
                }
                TransportCcSendMatch::Sent(entry) => entry,
            };
            offered.observe(entry.sent_us, entry.size_bytes);
            observation.sent_bytes = observation
                .sent_bytes
                .saturating_add(u64::from(entry.size_bytes));
            observation.last_sent_us = Some(
                observation
                    .last_sent_us
                    .map_or(entry.sent_us, |last| last.max(entry.sent_us)),
            );
            let arrival = status.received.then_some((arrival_us, entry.size_bytes));
            if let Some(probe) = self.probe.as_mut() {
                probe.observe(entry.sent_us, arrival);
            }
            for (_, probe) in self.clusters.iter_mut().flatten() {
                probe.observe(entry.sent_us, arrival);
            }
            if !status.received {
                self.declare_lost(status.sequence, newest_us);
                continue;
            }
            observation.received = observation
                .received
                .checked_add(1)
                .expect("bounded transport feedback status count fits u32");
            acked[acked_len] = AckedPacket {
                arrival_us,
                sent_us: entry.sent_us,
                size_bytes: entry.size_bytes,
            };
            acked_len += 1;
            self.queue_floor
                .on_packet(acked[acked_len - 1], self.arrival_order.rise_us());
        }
        observation.not_received = observation
            .not_received
            .checked_add(self.count_matured_losses())
            .expect("bounded declared loss count fits u32");
        let acked = &mut acked[..acked_len];
        acked.sort_unstable_by_key(|packet| (packet.arrival_us, packet.sent_us));
        if let Some(last_arrival_us) = acked.last().map(|packet| packet.arrival_us) {
            observation.propagation_sent_us = acked
                .iter()
                .map(|packet| packet.sent_us + (last_arrival_us - packet.arrival_us))
                .max();
        }
        let observed_delay_sample = self.observe_arrivals(acked);
        self.capacity_window.observe(acked);
        if let Some(bitrate) = acked_throughput_bps(acked) {
            self.measured_throughput_bps = Some(bitrate);
            observation.rates = Some(FeedbackRates {
                received_bps: bitrate,
                sent_bps: offered.bitrate_bps(),
            });
        }
        observation.delay_trend_us = self.trendline.modified_trend_us();
        observation.acknowledged_bps = self.acknowledged.estimate_bps();
        observation.reordering = self.arrival_order.reordering();
        if observation.reordering && !was_reordering {
            self.queue_floor.restart();
        }
        (observation.overuse, observation.held) =
            self.delay_verdict(observed_delay_sample, newest_us, &observation);
        observation
    }

    #[doc = "Whether the delay shows overuse, and whether it only holds the estimate. In order the"]
    #[doc = "trendline decides, and a queue floor that stood risen for [`QUEUE_FLOOR_STANDING_US`] shows"]
    #[doc = "overuse too on a rise after packets were lost in its run: a full drop-tail queue holds"]
    #[doc = "the delay flat, so the trendline reads no growth while it drops. After a cut it cuts again"]
    #[doc = "only while the link still delivers what it delivered before that cut: a full queue keeps the"]
    #[doc = "link busy until it drains, so a floor that stands with loss while delivery fell short is"]
    #[doc = "path delay with random loss, and it becomes the floor. While feedback arrives out of order"]
    #[doc = "the trendline keeps only the packets that arrive behind no later-sent one, and a group of"]
    #[doc = "more packets keeps a later one, so a send rate that rises reads as delay growth: only the"]
    #[doc = "queue floor, which compares block medians of the delay, shows overuse then, and a trendline"]
    #[doc = "overuse it does not confirm holds the estimate. A reordered floor that stays at the level a"]
    #[doc = "cut was made for once that cut had the time to drain it is a path delay step, not a queue,"]
    #[doc = "and no longer counts unless a tenth of the recent packets are lost ([`FloorReactor`]). In"]
    #[doc = "order the trendline reads a path delay step as one spike, and a standing floor still counts"]
    #[doc = "on every rise, so a drop-tail queue that loses less than a tenth is drained too."]
    fn delay_verdict(
        &mut self,
        observed_delay_sample: bool,
        newest_us: i64,
        observation: &TransportCcDelayObservation,
    ) -> (bool, bool) {
        self.queue_floor.note_losses(
            observation.not_received,
            observation
                .received
                .saturating_add(observation.not_received),
        );
        self.recent_loss
            .add(newest_us, observation.received, observation.not_received);
        let trend = observed_delay_sample && self.trendline.overusing();
        if observation.reordering {
            let overflowing = self.recent_loss.overflowing();
            let floor_rose = self.queue_floor.take_rise(self.latest_us, overflowing);
            (floor_rose, trend && !floor_rose)
        } else {
            let standing = self.queue_floor.take_standing_cut(self.latest_us);
            (trend || standing, false)
        }
    }

    fn recover_in_clusters(&mut self, sent_us: i64, arrival_us: i64, size_bytes: u32) {
        for (_, probe) in self.clusters.iter_mut().flatten() {
            probe.recover(sent_us, arrival_us, size_bytes);
        }
    }

    fn recover_late(&mut self, sequence: u16) -> u32 {
        let sequence = self
            .unwrap_sequence(sequence)
            .expect("a recovered send is in the history");
        u32::from(self.late_losses.recover(sequence))
    }

    fn count_matured_losses(&mut self) -> u32 {
        self.late_losses.expire();
        self.late_losses.count_matured()
    }

    fn declare_lost(&mut self, sequence: u16, newest_us: i64) {
        let sequence = self
            .unwrap_sequence(sequence)
            .expect("a reported lost send is in the history");
        self.late_losses.declare(sequence, newest_us);
    }

    fn observe_arrivals(&mut self, acked: &[AckedPacket]) -> bool {
        let (Some(first), Some(last)) = (acked.first(), acked.last()) else {
            return false;
        };
        self.arrival_order
            .observe_batch(first.arrival_us, last.arrival_us);
        self.last_arrival_us = Some(last.arrival_us);
        let mut observed_delay_sample = false;
        for packet in acked {
            if let Some(evicted) = self.arrival_order.insert(*packet) {
                observed_delay_sample |= self.observe_acked(evicted);
            }
        }
        while let Some(packet) = self.arrival_order.pop_due() {
            observed_delay_sample |= self.observe_acked(packet);
        }
        observed_delay_sample
    }

    fn observe_acked(&mut self, packet: AckedPacket) -> bool {
        self.acknowledged
            .on_packet(packet.arrival_us, packet.size_bytes);
        self.trendline.on_packet(packet.sent_us, packet.arrival_us)
    }

    fn unwrap_reference_time(&self, reference_time_64ms: u32) -> i64 {
        const REFERENCE_WRAP_US: i64 = (1i64 << 24) * 64_000;
        let raw_us = i64::from(reference_time_64ms & 0x00ff_ffff) * 64_000;
        let Some(last_arrival_us) = self.last_arrival_us else {
            return raw_us;
        };
        let cycle = last_arrival_us.div_euclid(REFERENCE_WRAP_US);
        let cycle_offset = cycle
            .checked_mul(REFERENCE_WRAP_US)
            .expect("transport reference-time cycle fits i64");
        let center = raw_us
            .checked_add(cycle_offset)
            .expect("transport reference-time centre fits i64");
        let before = center
            .checked_sub(REFERENCE_WRAP_US)
            .expect("transport reference-time prior cycle fits i64");
        let after = center
            .checked_add(REFERENCE_WRAP_US)
            .expect("transport reference-time next cycle fits i64");
        [before, center, after]
            .into_iter()
            .min_by_key(|candidate| candidate.abs_diff(last_arrival_us))
            .expect("reference time candidates are non-empty")
    }

    fn take_send(&mut self, sequence: u16, received: bool) -> TransportCcSendMatch {
        let Some(unwrapped) = self.unwrap_sequence(sequence) else {
            return TransportCcSendMatch::Missing;
        };
        let Some(offset) = unwrapped
            .checked_sub(self.front_sequence)
            .and_then(|offset| usize::try_from(offset).ok())
        else {
            return TransportCcSendMatch::Missing;
        };
        let Some(entry) = self.entries.get_mut(offset) else {
            return TransportCcSendMatch::Missing;
        };
        let taken = *entry;
        let matched = MatchedTransportCcSend {
            sent_us: taken.recorded_us,
            size_bytes: taken.size_bytes,
        };
        match (taken.state, received) {
            (TransportCcSendState::Sent, true) => {
                entry.state = TransportCcSendState::Empty;
                TransportCcSendMatch::Sent(matched)
            }
            (TransportCcSendState::Sent, false) => {
                entry.state = TransportCcSendState::ReportedLost;
                TransportCcSendMatch::Sent(matched)
            }
            (TransportCcSendState::ReportedLost, true) => {
                entry.state = TransportCcSendState::Empty;
                TransportCcSendMatch::Recovered(matched)
            }
            (TransportCcSendState::Unsent, _) => {
                entry.state = TransportCcSendState::Empty;
                TransportCcSendMatch::Unsent
            }
            (TransportCcSendState::ReportedLost, false) | (TransportCcSendState::Empty, _) => {
                TransportCcSendMatch::Missing
            }
        }
    }
}

impl<const N: usize> Default for TransportCcSendHistory<N> {
    fn default() -> Self {
        Self::new()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CongestionCadence {
    pub target_bps: u32,
    pub pacing_bps: u32,
    pub probe: Option<ProbeCluster>,
    pub measured_throughput_bps: Option<u32>,
    pub link_capacity_bps: Option<u32>,
}

pub const MEDIA_PACING_PERCENT: u64 = 110;

pub const MEDIA_BURST_PACING_PERCENT_MAX: u64 = 250;

pub const MEDIA_BURST_CAPACITY_PERCENT: u64 = 90;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MediaPacing {
    pub pacing_bps: u32,
    pub window_bps: u32,
}

impl CongestionCadence {
    #[must_use]
    pub fn media_pacing(&self, allocation_bps: u32) -> MediaPacing {
        let window_bps = self.pacing_bps.max(scaled_bps(
            allocation_bps,
            MEDIA_PACING_PERCENT,
            100,
            u32::MAX,
        ));
        let burst_bps = scaled_bps(
            allocation_bps,
            MEDIA_BURST_PACING_PERCENT_MAX,
            100,
            u32::MAX,
        );
        let proven_bps = self.link_capacity_bps.map_or(0, |capacity_bps| {
            scaled_bps(capacity_bps, MEDIA_BURST_CAPACITY_PERCENT, 100, u32::MAX)
        });
        MediaPacing {
            pacing_bps: window_bps.max(burst_bps.min(proven_bps)),
            window_bps,
        }
    }
}

#[derive(Debug, Clone, Copy)]
struct AllocationProbe {
    bps: u32,
    started_at: Micros,
    deadline: Micros,
    congested: bool,
}

#[derive(Debug, Clone)]
struct Probing {
    controller: ProbeController,
    packet_bytes: usize,
    cluster: Option<ProbeCluster>,
    allocated_changed: bool,
}

pub struct CongestionEstimator {
    target_bps: u32,
    floor_bps: u32,
    ceiling_bps: u32,
    receiver_estimate_ceiling_bps: u32,
    demand_ceiling_bps: u32,
    loss_limit_bps: u32,
    delay_limit_bps: u32,
    has_loss_signal: bool,
    has_delay_signal: bool,
    loss_based: LossBasedBweV2,
    last_delay_signal_at: Option<Micros>,
    last_delay_overuse: bool,
    last_loss_decrease: bool,
    above_capacity_since: Option<Micros>,
    last_delay_decrease_at: Option<Micros>,
    start_ramp: bool,
    overuse_capacity: OveruseCapacity,
    rtt: Option<Duration>,
    measured_throughput_bps: Option<u32>,
    acknowledged_bps: Option<u32>,
    feedback_rates: Option<FeedbackRates>,
    alr_since: Option<Micros>,
    reordering: bool,
    reordered_probe_bps: Option<u32>,
    link_capacity_bps: Option<u32>,
    throughput_window: RecentRates,
    probing: Option<Probing>,
    allocation_probe: Option<AllocationProbe>,
    allocation_probe_not_before: Option<Micros>,
    allocation_probe_limited: bool,
    ecn_window_start: Option<Micros>,
    ecn_window_ce: u64,
    ecn_window_acked: u64,
    last_ecn_decrease_at: Option<Micros>,
}

impl CongestionEstimator {
    pub fn new(initial_bps: u32, floor_bps: u32, ceiling_bps: u32) -> Result<Self, VoiceRtpError> {
        if floor_bps < BITRATE_BPS_FLOOR {
            return Err(VoiceRtpError::BitrateBounds {
                floor_bps,
                ceiling_bps,
            });
        }
        if floor_bps > ceiling_bps {
            return Err(VoiceRtpError::BitrateBounds {
                floor_bps,
                ceiling_bps,
            });
        }
        assert!(floor_bps >= BITRATE_BPS_FLOOR);
        assert!(floor_bps <= ceiling_bps);
        let target_bps = initial_bps.clamp(floor_bps, ceiling_bps);
        assert!(target_bps >= floor_bps);
        assert!(target_bps <= ceiling_bps);
        Ok(Self {
            target_bps,
            floor_bps,
            ceiling_bps,
            receiver_estimate_ceiling_bps: ceiling_bps,
            demand_ceiling_bps: ceiling_bps,
            loss_limit_bps: target_bps,
            delay_limit_bps: target_bps,
            has_loss_signal: false,
            has_delay_signal: false,
            loss_based: LossBasedBweV2::new(floor_bps, ceiling_bps),
            last_delay_signal_at: None,
            last_delay_overuse: false,
            last_loss_decrease: false,
            above_capacity_since: None,
            last_delay_decrease_at: None,
            start_ramp: true,
            overuse_capacity: OveruseCapacity::new(),
            rtt: None,
            measured_throughput_bps: None,
            acknowledged_bps: None,
            feedback_rates: None,
            alr_since: None,
            reordering: false,
            reordered_probe_bps: None,
            link_capacity_bps: None,
            throughput_window: RecentRates::new(),
            probing: None,
            allocation_probe: None,
            allocation_probe_not_before: None,
            allocation_probe_limited: false,
            ecn_window_start: None,
            ecn_window_ce: 0,
            ecn_window_acked: 0,
            last_ecn_decrease_at: None,
        })
    }

    #[doc = "Turns on start, allocation and ALR probe clusters for a sender whose padding packets are"]
    #[doc = "`packet_bytes` long on the wire."]
    pub fn enable_probing(&mut self, packet_bytes: usize) {
        assert!(packet_bytes > 0);
        self.probing = Some(Probing {
            controller: ProbeController::new(packet_bytes),
            packet_bytes,
            cluster: None,
            allocated_changed: false,
        });
    }

    pub fn set_rtt(&mut self, rtt: Duration) {
        if rtt > Duration::ZERO {
            self.rtt = Some(rtt);
        }
    }

    #[must_use]
    pub fn rtt(&self) -> Duration {
        self.rtt.unwrap_or(DEFAULT_RTT)
    }

    #[must_use]
    pub fn in_alr(&self) -> bool {
        self.alr_since.is_some()
    }

    #[must_use]
    pub fn probe_limit(&self) -> ProbeLimit {
        if let Some(result) = self.loss_based.result()
            && result.state != LossBasedState::DelayBased
        {
            return if result.state == LossBasedState::Increasing {
                ProbeLimit::LossLimitedIncreasing
            } else {
                ProbeLimit::LossLimitedDecreasing
            };
        }
        if self.last_delay_overuse {
            return ProbeLimit::DelayIncreased;
        }
        ProbeLimit::DelayBased
    }

    #[doc = "Whether receiver-report loss fractions move the estimate: only until the loss-based"]
    #[doc = "estimator has enough transport feedback, as libwebrtc's send-side estimation."]
    #[must_use]
    pub fn reported_loss_drives(&self) -> bool {
        !self.loss_based.ready()
    }

    fn probe_context(&self) -> ProbeContext {
        ProbeContext {
            estimate_bps: self.target_bps,
            max_bps: self.effective_upper_bps(),
            limit: self.probe_limit(),
            last_decrease: self.last_delay_decrease_at,
        }
    }

    #[doc = "What a probe cluster measured."]
    pub fn observe_probe_result(&mut self, result: ProbeClusterResult, now: Micros) {
        let before_bps = self.target_bps;
        if let Some(measured_bps) = result.measured_bps {
            self.raise_to_probe_result(measured_bps);
        }
        if let Some(passed_bps) = result.reordered_passed_bps {
            self.admit_reordered_probe(passed_bps);
        }
        let raised = self.target_bps > before_bps;
        let context = self.probe_context();
        if let Some(probing) = self.probing.as_mut() {
            probing
                .controller
                .on_probe_result(result.id, raised, context.estimate_bps);
            probing.controller.on_estimate(context, now);
        }
    }

    pub fn set_link_impaired(&mut self, impaired: bool) {
        if let Some(probing) = self.probing.as_mut() {
            probing.controller.set_link_impaired(impaired);
        }
    }

    pub fn probe_clear_link(&mut self, goal_bps: u32, now: Micros) -> bool {
        let context = self.probe_context();
        self.probing
            .as_mut()
            .is_some_and(|probing| probing.controller.on_link_clear(context, goal_bps, now))
    }

    pub fn start_allocation_probe_with_retry(
        &mut self,
        demand_bps: u32,
        retry_bps: u32,
        now: Micros,
    ) -> Option<u32> {
        if self.allocation_probe.is_some() {
            return None;
        }
        let full_bps = allocation_probe_rate_bps(
            demand_bps,
            self.effective_upper_bps(),
            self.target_bps,
            self.allocation_probe_limited,
        );
        let probe_bps = if self.allocation_probe_limited {
            full_bps.min(retry_bps)
        } else {
            full_bps
        };
        if probe_bps <= self.target_bps {
            return None;
        }
        if let Some(wait) = self
            .allocation_probe_not_before
            .and_then(|due| due.checked_duration_since(now))
            && !wait.is_zero()
            && (probe_bps == full_bps || wait > SMALLER_PROBE_LEAD)
        {
            return None;
        }
        self.allocation_probe = Some(AllocationProbe {
            bps: probe_bps,
            started_at: now,
            deadline: now
                .checked_add(ALLOCATION_PROBE_TIMEOUT)
                .expect("bounded allocation probe deadline fits Micros"),
            congested: false,
        });
        Some(probe_bps)
    }

    pub fn allocation_probe_limited(&self) -> bool {
        self.allocation_probe_limited
    }

    pub fn reset_allocation_probe_backoff(&mut self) {
        self.allocation_probe_not_before = None;
        self.allocation_probe_limited = false;
    }

    pub fn allocation_probe_bps(&self) -> Option<u32> {
        self.allocation_probe
            .filter(|probe| !probe.congested)
            .map(|probe| probe.bps.min(self.effective_upper_bps()))
    }

    pub fn allocation_probe_settle_due(&self, now: Micros) -> bool {
        self.allocation_probe
            .is_some_and(|probe| probe.congested || now >= probe.deadline)
    }

    pub fn allocation_probe_active(&self) -> bool {
        self.allocation_probe.is_some()
    }

    pub fn allocation_probe_reached(&self, measured_bps: u32) -> bool {
        self.allocation_probe
            .is_some_and(|probe| !probe.congested && app_limited_bps(measured_bps) >= probe.bps)
    }

    pub fn revalidate_stalled_loss<const N: usize>(
        &mut self,
        history: &TransportCcSendHistory<N>,
        demand_bps: u32,
    ) {
        let Some(probe) = self.allocation_probe else {
            return;
        };
        if !history.probe.is_some_and(|window| {
            u64::try_from(window.start_us).ok() == Some(probe.started_at.0)
                && window.sustained_delivery(demand_bps)
        }) {
            return;
        }
        self.loss_based = LossBasedBweV2::new(self.floor_bps, self.ceiling_bps);
        self.loss_based.set_estimate_bps(self.target_bps);
    }

    pub fn finish_allocation_probe(&mut self, measured_bps: Option<u32>, now: Micros) {
        self.settle_allocation_probe(measured_bps, app_limited_bps, now);
    }

    pub fn finish_allocation_probe_cluster(&mut self, passed_bps: u32, now: Micros) {
        self.settle_allocation_probe(Some(passed_bps), |passed_bps| passed_bps, now);
    }

    fn settle_allocation_probe(
        &mut self,
        measured_bps: Option<u32>,
        reachable_bps: fn(u32) -> u32,
        now: Micros,
    ) {
        let Some(probe) = self.allocation_probe.take() else {
            return;
        };
        match measured_bps {
            Some(measured_bps) if probe.congested => self.ground_to_delivered_rate(measured_bps),
            Some(measured_bps) => {
                self.raise_to_probe_result(probe.bps.min(reachable_bps(measured_bps)));
            }
            None => {}
        }
        let outcome = allocation_probe_outcome(
            probe.congested,
            measured_bps.is_some(),
            probe.bps,
            self.target_bps,
        );
        if outcome == ProbeOutcome::Failed {
            self.allocation_probe_limited = true;
        }
        assert!(now >= probe.started_at);
        let next = Micros(next_allocation_probe_at_us(
            probe.started_at.0,
            now.0,
            outcome,
        ));
        self.allocation_probe_not_before = self.allocation_probe_not_before.max(Some(next));
        assert!(self.target_bps >= self.floor_bps);
        assert!(self.target_bps <= self.ceiling_bps);
    }

    fn ground_to_delivered_rate(&mut self, delivered_bps: u32) {
        let delivered_bps = delivered_bps.clamp(self.floor_bps, self.effective_upper_bps());
        self.delay_limit_bps = delivered_bps;
        self.has_delay_signal = true;
        if self.has_loss_signal {
            self.loss_limit_bps = delivered_bps;
        }
        self.loss_based.set_estimate_bps(delivered_bps);
        self.target_bps = delivered_bps;
        self.start_ramp = false;
        self.resolve_target();
        assert!(self.target_bps == delivered_bps);
    }

    #[doc = "The rate a reordered cluster's delay gradient shows the link sent. It is too noisy to"]
    #[doc = "jump the target to, so while feedback arrives out of order it only lets the delay-based"]
    #[doc = "growth reach past what the sender sends, as the capacity samples of an in-order link do,"]
    #[doc = "until the estimate is lowered again."]
    fn admit_reordered_probe(&mut self, passed_bps: u32) {
        if !self.reordering || self.last_delay_overuse || self.last_loss_decrease {
            return;
        }
        self.reordered_probe_bps = Some(passed_bps);
    }

    fn raise_to_probe_result(&mut self, reached_bps: u32) {
        let reached_bps = reached_bps.clamp(self.floor_bps, self.effective_upper_bps());
        if reached_bps <= self.target_bps || self.last_delay_overuse || self.last_loss_decrease {
            return;
        }
        if self.has_loss_signal {
            self.loss_limit_bps = self.loss_limit_bps.max(reached_bps);
        }
        if self.has_delay_signal {
            self.delay_limit_bps = self.delay_limit_bps.max(reached_bps);
        }
        self.loss_based.set_estimate_bps(reached_bps);
        self.target_bps = reached_bps;
        self.start_ramp = false;
        self.resolve_target();
    }

    pub fn back_off_for_rtt(&mut self, keep_permille: u32, now: Micros) {
        assert!(keep_permille <= 1_000);
        let lowered = scaled_bps(
            self.target_bps,
            u64::from(keep_permille),
            1_000,
            self.ceiling_bps,
        );
        self.lower_limits_to(lowered.max(self.floor_bps), now);
    }

    pub fn halve_for_feedback_timeout(&mut self, now: Micros) {
        let halved = (self.target_bps / 2).max(self.floor_bps);
        self.lower_limits_to(halved, now);
    }

    pub fn observe_ecn(&mut self, ce_marks: u64, acked_packets: u64, now: Micros) {
        let start = *self.ecn_window_start.get_or_insert(now);
        self.ecn_window_ce = self.ecn_window_ce.saturating_add(ce_marks);
        self.ecn_window_acked = self.ecn_window_acked.saturating_add(acked_packets);
        if now
            .checked_duration_since(start)
            .is_none_or(|elapsed| elapsed < ECN_WINDOW)
        {
            return;
        }
        let ce = std::mem::take(&mut self.ecn_window_ce);
        let acked = std::mem::take(&mut self.ecn_window_acked);
        self.ecn_window_start = Some(now);
        if acked == 0 || ce * 1_000 <= acked * ECN_CE_PERMILLE_MIN {
            return;
        }
        let reaction = self.rtt.map_or(ECN_WINDOW, |rtt| rtt.max(ECN_WINDOW));
        if self
            .last_ecn_decrease_at
            .and_then(|last| now.checked_duration_since(last))
            .is_some_and(|since| since < reaction)
        {
            return;
        }
        let ce_permille = (ce * 1_000 / acked).min(1_000);
        let base = if self.has_delay_signal {
            self.delay_limit_bps.min(self.target_bps)
        } else {
            self.target_bps
        };
        let lowered = scaled_bps(base, 2_000 - ce_permille, 2_000, self.ceiling_bps);
        self.last_ecn_decrease_at = Some(now);
        self.lower_limits_to(lowered.max(self.floor_bps), now);
    }

    fn lower_limits_to(&mut self, bps: u32, now: Micros) {
        assert!(bps >= self.floor_bps);
        self.reordered_probe_bps = None;
        self.end_probe_cluster();
        self.mark_allocation_probe_congested();
        self.delay_limit_bps = if self.has_delay_signal {
            self.delay_limit_bps.min(bps)
        } else {
            bps
        };
        self.has_delay_signal = true;
        if self.has_loss_signal {
            self.loss_limit_bps = self.loss_limit_bps.min(bps);
        }
        self.last_delay_decrease_at = Some(now);
        self.start_ramp = false;
        self.resolve_target();
        assert!(self.target_bps <= bps.max(self.floor_bps));
    }

    pub fn ground_allocation_probe(&mut self, delivered_bps: Option<u32>, now: Micros) {
        self.mark_allocation_probe_congested();
        self.finish_allocation_probe(delivered_bps, now);
    }

    fn mark_allocation_probe_congested(&mut self) {
        if let Some(probe) = self.allocation_probe.as_mut() {
            probe.congested = true;
        }
    }

    pub fn target_bps(&self) -> u32 {
        assert!(self.target_bps >= self.floor_bps);
        assert!(self.target_bps <= self.ceiling_bps);
        self.target_bps
    }

    pub fn measured_throughput_bps(&self) -> Option<u32> {
        self.measured_throughput_bps
    }

    pub fn link_capacity_bps(&self) -> Option<u32> {
        self.overuse_capacity_bps().or(self.link_capacity_bps)
    }

    pub fn overuse_capacity_bps(&self) -> Option<u32> {
        self.overuse_capacity.estimate_bps().map(|estimate_bps| {
            u32::try_from(estimate_bps.min(u64::from(u32::MAX)))
                .expect("clamped link capacity fits u32")
        })
    }

    pub fn poll_cadence(&mut self, now: Micros) -> CongestionCadence {
        let probe = self.poll_probing(now);
        let pacing_bps = probe.map_or(self.target_bps, |cluster| cluster.bps.max(self.target_bps));
        CongestionCadence {
            target_bps: self.target_bps,
            pacing_bps,
            probe,
            measured_throughput_bps: self.measured_throughput_bps,
            link_capacity_bps: self.link_capacity_bps(),
        }
    }

    fn poll_probing(&mut self, now: Micros) -> Option<ProbeCluster> {
        let context = self.probe_context();
        let demand_bps = self.demand_ceiling_bps;
        let alr_since = self.alr_since;
        let reordering = self.reordering;
        let probing = self.probing.as_mut()?;
        probing.controller.set_alr_start(alr_since);
        if std::mem::take(&mut probing.allocated_changed) {
            probing
                .controller
                .on_max_allocated(demand_bps, context, now);
        }
        probing.controller.process(context, now);
        if probing
            .cluster
            .is_some_and(|cluster| now >= cluster.planned_end)
        {
            probing.cluster = None;
        }
        if probing.cluster.is_none()
            && let Some(mut request) = probing.controller.take_cluster()
        {
            request.bps = request.bps.min(context.max_bps);
            if request.bps > context.estimate_bps {
                probing.cluster = Some(ProbeCluster::new(
                    request,
                    probing.packet_bytes,
                    reordering,
                    now,
                ));
            }
        }
        probing.cluster
    }

    fn end_probe_cluster(&mut self) {
        if let Some(probing) = self.probing.as_mut() {
            probing.cluster = None;
            probing.controller.cancel_pending();
        }
    }

    pub fn observe(&mut self, feedback: RtcpFeedbackRef<'_>) {
        assert!(self.target_bps >= self.floor_bps);
        match feedback {
            RtcpFeedbackRef::ReceiverReport { reports, .. } => {
                let worst = reports.iter().map(|r| r.fraction_lost).max();
                if let Some(fraction_lost) = worst {
                    self.observe_loss_fraction(fraction_lost);
                    return;
                }
            }
            RtcpFeedbackRef::Remb { bitrate_bps, .. } => {
                self.observe_receiver_estimate_bitrate(bitrate_bps);
                return;
            }
            RtcpFeedbackRef::SenderReport(_) => {}
            RtcpFeedbackRef::TransportCc { .. } => {}
            RtcpFeedbackRef::Pli { .. } => {}
            RtcpFeedbackRef::Fir { .. } => {}
            RtcpFeedbackRef::Nack { .. } => {}
            RtcpFeedbackRef::LtrAck { .. } => {}
        }
        self.resolve_target();
        assert!(self.target_bps <= self.ceiling_bps);
    }

    #[doc = "The loss a receiver report has. It moves the estimate only until transport-cc"]
    #[doc = "feedback has filled the loss-based estimator, which then owns the loss signal."]
    pub fn observe_loss_fraction(&mut self, fraction_lost: u8) {
        assert!(self.target_bps >= self.floor_bps);
        if !self.loss_based.ready() {
            self.apply_reported_loss(fraction_lost);
        }
        self.resolve_target();
        assert!(self.target_bps <= self.ceiling_bps);
    }

    pub fn observe_receiver_estimate_bitrate(&mut self, bitrate_bps: u32) {
        assert!(self.target_bps >= self.floor_bps);
        self.receiver_estimate_ceiling_bps = bitrate_bps.clamp(self.floor_bps, self.ceiling_bps);
        self.end_probe_cluster_above_upper();
        self.resolve_target();
        assert!(self.target_bps <= self.ceiling_bps);
    }

    pub fn set_demand_ceiling_bps(&mut self, demand_bps: u32) {
        assert!(self.target_bps >= self.floor_bps);
        let demand_bps = demand_bps.clamp(self.floor_bps, self.ceiling_bps);
        if demand_bps != self.demand_ceiling_bps
            && let Some(probing) = self.probing.as_mut()
        {
            probing.allocated_changed = true;
        }
        self.demand_ceiling_bps = demand_bps;
        self.end_probe_cluster_above_upper();
        self.resolve_target();
        assert!(self.target_bps <= self.demand_ceiling_bps);
    }

    fn end_probe_cluster_above_upper(&mut self) {
        let upper_bps = self.effective_upper_bps();
        if let Some(probing) = self.probing.as_mut()
            && probing
                .cluster
                .is_some_and(|cluster| cluster.bps > upper_bps)
        {
            probing.cluster = None;
            probing.controller.cancel_pending();
        }
    }

    pub fn observe_measured_throughput(&mut self, bitrate_bps: u32) {
        if bitrate_bps == 0 {
            return;
        }
        self.measured_throughput_bps = Some(bitrate_bps);
        self.observe_capacity_sample(bitrate_bps);
    }

    pub fn observe_feedback_throughput(
        &mut self,
        measured_bps: Option<u32>,
        capacity_sample_bps: Option<u32>,
    ) {
        if let Some(measured_bps) = measured_bps.filter(|bps| *bps > 0) {
            self.measured_throughput_bps = Some(measured_bps);
        }
        if let Some(sample_bps) = capacity_sample_bps.filter(|bps| *bps > 0) {
            self.observe_capacity_sample(sample_bps);
        }
    }

    fn observe_capacity_sample(&mut self, bitrate_bps: u32) {
        self.throughput_window.push(bitrate_bps);
        self.link_capacity_bps = self.throughput_window.capacity_bps();
    }

    pub fn observe_transport_cc_delay(
        &mut self,
        observation: TransportCcDelayObservation,
        now: Micros,
    ) {
        let total = observation
            .received
            .checked_add(observation.not_received)
            .expect("bounded transport feedback status count fits u32");
        if total == 0 {
            return;
        }
        self.acknowledged_bps = observation.acknowledged_bps.or(self.acknowledged_bps);
        self.reordering = observation.reordering;
        if !self.reordering {
            self.reordered_probe_bps = None;
        }
        self.feedback_rates = observation.rates;
        self.observe_alr(observation.rates, now);
        if observation.received > 0 {
            self.apply_delay_signal(observation.overuse, observation.held, now);
        }
        self.apply_loss_based(observation);
        self.resolve_target();
        let context = self.probe_context();
        if let Some(probing) = self.probing.as_mut() {
            probing.controller.on_estimate(context, now);
        }
        assert!(self.target_bps <= self.ceiling_bps);
    }

    fn observe_alr(&mut self, rates: Option<FeedbackRates>, now: Micros) {
        let Some(rates) = rates.filter(|rates| rates.sent_bps != u32::MAX) else {
            return;
        };
        let sent = u64::from(rates.sent_bps) * 100;
        let target = u64::from(self.target_bps);
        if sent < target * ALR_START_PERCENT {
            self.alr_since.get_or_insert(now);
        } else if sent > target * ALR_STOP_PERCENT {
            self.alr_since = None;
        }
    }

    fn apply_loss_based(&mut self, observation: TransportCcDelayObservation) {
        let delay_based_bps = if self.has_delay_signal {
            self.delay_limit_bps
        } else {
            self.target_bps
        };
        let previous = self.loss_based.result();
        self.loss_based
            .set_min_max_bps(self.floor_bps, self.ceiling_bps);
        self.loss_based.set_acknowledged_bps(self.acknowledged_bps);
        self.loss_based.update(
            LossBasedFeedback {
                packets: observation
                    .received
                    .saturating_add(observation.not_received),
                lost_packets: observation.not_received,
                bytes: observation.sent_bytes,
                last_sent_us: observation.last_sent_us,
            },
            delay_based_bps,
            self.alr_since.is_some(),
        );
        let Some(result) = self.loss_based.result() else {
            self.last_loss_decrease = false;
            return;
        };
        let decreased = result.state == LossBasedState::Decreasing
            && previous.is_none_or(|previous| result.bps < previous.bps);
        self.last_loss_decrease = decreased;
        if decreased {
            self.reordered_probe_bps = None;
            self.end_probe_cluster();
            self.mark_allocation_probe_congested();
        }
        self.has_loss_signal = true;
        self.loss_limit_bps = result.bps.max(self.floor_bps);
    }

    fn apply_reported_loss(&mut self, fraction_lost: u8) {
        let current = self.current_loss_limit_bps();
        self.has_loss_signal = true;
        self.loss_limit_bps = reported_loss_limit_bps(
            fraction_lost,
            current,
            self.target_bps,
            self.growth_ceiling_bps(),
            self.ceiling_bps,
        );
        if loss_band(fraction_lost) == LossBand::High {
            self.end_probe_cluster();
            self.mark_allocation_probe_congested();
        }
    }

    fn current_loss_limit_bps(&self) -> u32 {
        if self.has_loss_signal {
            self.loss_limit_bps
        } else {
            self.target_bps
        }
    }

    fn increased_bps(&self, base_bps: u32, elapsed: Duration) -> u32 {
        let dropped_far_below = self
            .overuse_capacity
            .estimate_bps()
            .is_some_and(|estimate_bps| {
                u64::from(base_bps) * 100 < estimate_bps * LARGE_DROP_PERCENT
            });
        if dropped_far_below || self.start_ramp {
            multiplied_bps(base_bps, START_RAMP_FACTOR_PER_SECOND, elapsed)
        } else if self.overuse_capacity.consistent() {
            additive_bps(
                base_bps,
                additive_response_us(self.rtt()),
                u64::try_from(elapsed.as_micros()).expect("bounded elapsed fits u64"),
            )
        } else {
            multiplicative_bps(base_bps, elapsed)
        }
    }

    fn apply_delay_signal(&mut self, overuse: bool, held: bool, now: Micros) {
        let current = if self.has_delay_signal {
            self.delay_limit_bps
        } else {
            self.target_bps
        };
        self.has_delay_signal = true;
        self.last_delay_overuse = overuse;
        let elapsed = elapsed_since(self.last_delay_signal_at, now);
        self.last_delay_signal_at = Some(now);
        let above_capacity = match (
            self.overuse_capacity.upper_bound_bps(),
            self.acknowledged_bps,
        ) {
            (Some(upper_bps), Some(acknowledged_bps)) => u64::from(acknowledged_bps) > upper_bps,
            _ => false,
        };
        if !above_capacity {
            self.above_capacity_since = None;
        } else if elapsed_since(Some(*self.above_capacity_since.get_or_insert(now)), now)
            >= CAPACITY_RESET_HOLD
        {
            self.above_capacity_since = None;
            self.overuse_capacity.reset();
        }
        if overuse {
            self.lower_delay_limit(current, now);
            return;
        }
        if held {
            self.last_delay_overuse = true;
            self.delay_limit_bps = current;
            return;
        }
        let base = current.max(self.target_bps);
        let grown = self.increased_bps(base, elapsed);
        let throughput_bps = growth_throughput_bps(
            self.reordering,
            self.alr_since.is_some(),
            self.acknowledged_bps,
            self.reordered_probe_bps,
            self.link_capacity_bps,
        );
        self.delay_limit_bps =
            grown_limit_bps(current, grown, self.growth_ceiling_bps(), throughput_bps);
    }

    fn lower_delay_limit(&mut self, current: u32, now: Micros) {
        self.reordered_probe_bps = None;
        self.end_probe_cluster();
        self.mark_allocation_probe_congested();
        let base = current.min(self.target_bps);
        let below_half = |bps: u32| u64::from(bps) * 2 < u64::from(self.target_bps);
        let starved_bps = self.delivery_rates().and_then(|rates| {
            (rates.link_slowed() && below_half(rates.received_bps)).then_some(rates.received_bps)
        });
        let ungrounded = self
            .link_capacity_bps
            .is_some_and(|capacity_bps| self.target_bps > app_limited_bps(capacity_bps));
        let acknowledged_bps = self
            .acknowledged_bps
            .or(self.measured_throughput_bps)
            .filter(|acknowledged_bps| ungrounded || !below_half(*acknowledged_bps));
        let decrease_due = starved_bps.is_some()
            || acknowledged_bps.is_some_and(below_half)
            || self.last_delay_decrease_at.is_none_or(|last| {
                now.checked_duration_since(last)
                    .is_none_or(|elapsed| elapsed >= DELAY_DECREASE_INTERVAL)
            });
        if !decrease_due {
            self.delay_limit_bps = base;
            return;
        }
        let scaled = scaled_bps(
            base,
            DELAY_DECREASE_NUM,
            DELAY_DECREASE_DEN,
            self.ceiling_bps,
        );
        let throughput = starved_bps.or(acknowledged_bps);
        self.delay_limit_bps = throughput
            .map(|throughput| {
                let grounded = scaled_bps(
                    throughput,
                    DELAY_DECREASE_THROUGHPUT_PERMILLE,
                    1_000,
                    self.ceiling_bps,
                );
                if self.reordering {
                    grounded.min(base)
                } else {
                    scaled.min(grounded)
                }
            })
            .unwrap_or(scaled);
        if let Some(throughput) = throughput {
            if self
                .overuse_capacity
                .lower_bound_bps()
                .is_some_and(|lower_bps| u64::from(throughput) < lower_bps)
            {
                self.overuse_capacity.reset();
            }
            self.overuse_capacity.observe(throughput);
        }
        self.last_delay_decrease_at = Some(now);
        self.start_ramp = false;
    }

    fn delivery_rates(&self) -> Option<FeedbackRates> {
        let rates = self.feedback_rates?;
        if !self.reordering {
            return Some(rates);
        }
        Some(FeedbackRates {
            received_bps: self.acknowledged_bps?,
            sent_bps: rates.sent_bps,
        })
    }

    fn growth_ceiling_bps(&self) -> u32 {
        self.ceiling_bps.min(self.demand_ceiling_bps)
    }

    fn effective_upper_bps(&self) -> u32 {
        self.ceiling_bps
            .min(self.receiver_estimate_ceiling_bps)
            .min(self.demand_ceiling_bps)
            .max(self.floor_bps)
    }

    fn resolve_target(&mut self) {
        let loss_limit = self.has_loss_signal.then_some(self.loss_limit_bps);
        let delay_limit = self.has_delay_signal.then_some(self.delay_limit_bps);
        let fused = loss_limit
            .into_iter()
            .chain(delay_limit)
            .min()
            .unwrap_or(self.target_bps);
        self.target_bps = fused.clamp(self.floor_bps, self.effective_upper_bps());
        assert!(self.target_bps >= self.floor_bps);
        assert!(self.target_bps <= self.ceiling_bps);
    }
}

fn additive_response_us(rtt: Duration) -> u64 {
    u64::try_from(
        (rtt + ADDITIVE_DETECTOR_DELAY)
            .saturating_mul(2)
            .as_micros(),
    )
    .unwrap_or(u64::MAX)
}

fn multiplicative_bps(base_bps: u32, elapsed: Duration) -> u32 {
    if elapsed.is_zero() {
        return base_bps;
    }
    let grown = multiplied_bps(base_bps, MULTIPLICATIVE_FACTOR_PER_SECOND, elapsed);
    grown.max(base_bps.saturating_add(MULTIPLICATIVE_INCREASE_BPS_MIN))
}

fn elapsed_since(last: Option<Micros>, now: Micros) -> Duration {
    last.and_then(|last| now.checked_duration_since(last))
        .unwrap_or(Duration::ZERO)
        .min(INCREASE_ELAPSED_MAX)
}

fn multiplied_bps(base_bps: u32, factor_per_second: f64, elapsed: Duration) -> u32 {
    assert!(factor_per_second >= 1.0);
    let grown = f64::from(base_bps) * factor_per_second.powf(elapsed.as_secs_f64());
    let grown = grown.ceil().min(f64::from(u32::MAX));
    (grown as u32).max(base_bps)
}
