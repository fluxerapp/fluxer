// SPDX-License-Identifier: AGPL-3.0-or-later

#![doc = "The integer rate rules of the congestion estimator: the reported-loss bands after libwebrtc"]
#![doc = "`SendSideBandwidthEstimation`, the near-capacity additive increase after libwebrtc"]
#![doc = "`AimdRateControl`, the application-limited growth cap, the standing queue the queue floor"]
#![doc = "reads, the link capacity the estimator learns from its overuse decreases, and when a raised"]
#![doc = "queue floor counts as overuse."]

const FRACTION_LOST_LOW: u8 = 5;

const FRACTION_LOST_HIGH: u8 = 26;

const LOSS_INCREASE_NUM: u64 = 103;

const LOSS_INCREASE_DEN: u64 = 100;

const LOSS_DECREASE_PERMILLE_MIN: u64 = 50;

const LOSS_DECREASE_PERMILLE_MAX: u64 = 120;

const ADDITIVE_INCREASE_BPS_PER_SECOND_MIN: u64 = 4_000;

const ADDITIVE_FRAMES_PER_SECOND: u64 = 30;

const ADDITIVE_PACKET_BYTES: u64 = 1_200;

const APP_LIMITED_GROWTH_PERCENT: u64 = 150;

const APP_LIMITED_GROWTH_HEADROOM_BPS: u64 = 10_000;

const CAPACITY_RECENT_DECREASES: usize = 4;

const CAPACITY_CONSISTENT_DECREASES_MIN: usize = 2;

const CAPACITY_CONSISTENT_SPREAD_PERCENT: u64 = 125;

const CAPACITY_SMOOTHING_PERMILLE: u64 = 50;

const CAPACITY_DEVIATION_MILLI_MIN: u64 = 400;

const CAPACITY_DEVIATION_MILLI_MAX: u64 = 2_500;

pub(crate) const DELAY_DECREASE_THROUGHPUT_PERMILLE: u64 = 850;

const FLOOR_OVERFLOW_LOSS_PERCENT: u64 = 10;

const FLOOR_OVERFLOW_PACKETS_MIN: u64 = 16;

const FLOOR_DRAIN_ABOVE_MAX_US: i64 = 10_000_000;

const FLOOR_DRAIN_CUT_PERMILLE: i64 = 1_000 - DELAY_DECREASE_THROUGHPUT_PERMILLE as i64;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum LossBand {
    Low,
    Hold,
    High,
}

pub(crate) fn loss_band(fraction_lost: u8) -> LossBand {
    if fraction_lost > FRACTION_LOST_HIGH {
        LossBand::High
    } else if fraction_lost > FRACTION_LOST_LOW {
        LossBand::Hold
    } else {
        LossBand::Low
    }
}

pub(crate) fn reported_loss_limit_bps(
    fraction_lost: u8,
    current_bps: u32,
    target_bps: u32,
    growth_ceiling_bps: u32,
    ceiling_bps: u32,
) -> u32 {
    match loss_band(fraction_lost) {
        LossBand::Low => {
            let base = current_bps.max(target_bps);
            let grown = scaled_bps(base, LOSS_INCREASE_NUM, LOSS_INCREASE_DEN, u32::MAX);
            grown.min(growth_ceiling_bps).max(current_bps)
        }
        LossBand::Hold => current_bps,
        LossBand::High => {
            let fraction_permille = u64::from(fraction_lost) * 1_000 / 255;
            let decrease_permille = (fraction_permille / 2)
                .clamp(LOSS_DECREASE_PERMILLE_MIN, LOSS_DECREASE_PERMILLE_MAX);
            let base = current_bps.min(target_bps);
            scaled_bps(base, 1_000 - decrease_permille, 1_000, ceiling_bps)
        }
    }
}

pub(crate) fn app_limited_bps(throughput_bps: u32) -> u32 {
    let limit = u64::from(throughput_bps) * APP_LIMITED_GROWTH_PERCENT / 100
        + APP_LIMITED_GROWTH_HEADROOM_BPS;
    u32::try_from(limit.min(u64::from(u32::MAX))).expect("clamped growth limit fits u32")
}

pub(crate) fn growth_throughput_bps(
    reordering: bool,
    application_limited: bool,
    acknowledged_bps: Option<u32>,
    reordered_probe_bps: Option<u32>,
    link_capacity_bps: Option<u32>,
) -> Option<u32> {
    let acknowledged_basis_bps = if reordering {
        match (acknowledged_bps, reordered_probe_bps) {
            (Some(acknowledged), Some(probed)) => Some(acknowledged.max(probed)),
            (Some(acknowledged), None) => Some(acknowledged),
            (None, probed) => probed,
        }
    } else if application_limited {
        acknowledged_bps
    } else {
        None
    };
    match acknowledged_basis_bps {
        Some(bps) => Some(bps),
        None => link_capacity_bps,
    }
}

pub(crate) fn grown_limit_bps(
    current_bps: u32,
    grown_bps: u32,
    growth_ceiling_bps: u32,
    throughput_bps: Option<u32>,
) -> u32 {
    let app_limited = match throughput_bps {
        Some(throughput) => app_limited_bps(throughput),
        None => u32::MAX,
    };
    grown_bps
        .min(growth_ceiling_bps)
        .min(app_limited)
        .max(current_bps)
}

pub(crate) fn risen_since_us(
    risen_since_us: Option<i64>,
    risen: bool,
    block_first_sent_us: i64,
) -> Option<i64> {
    if !risen {
        return None;
    }
    match risen_since_us {
        Some(since_us) => Some(since_us),
        None => Some(block_first_sent_us),
    }
}

pub(crate) fn queue_standing(
    risen_since_us: Option<i64>,
    latest_sent_us: i64,
    standing_us: i64,
) -> bool {
    match risen_since_us {
        Some(since_us) => latest_sent_us.saturating_sub(since_us) >= standing_us,
        None => false,
    }
}

pub(crate) fn run_losses_after(run_losses: u32, running: bool, lost: u32) -> u32 {
    if running {
        run_losses.saturating_add(lost)
    } else {
        0
    }
}

pub(crate) fn standing_cut(rose: bool, standing: bool, run_losses: u32) -> bool {
    rose && standing && run_losses > 0
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum StandingVerdict {
    Hold,
    Cut,
    Rebase,
}

const STANDING_UNDERFED_PERCENT: u64 = 90;

const STANDING_LOSS_FALL_FACTOR: u128 = 2;

const STANDING_LOSS_PACKETS_MIN: u32 = 100;

const STANDING_LOSS_EXPECTED_MIN: u128 = 8;
const STANDING_LOSS_PACKETS_MAX: u32 = STANDING_LOSS_PACKETS_MIN * 4;

pub(crate) fn delivered_bps(bytes: u64, span_us: i64, span_min_us: i64) -> Option<u64> {
    if span_us <= 0 || span_us < span_min_us {
        return None;
    }
    let bps = u128::from(bytes) * 8_000_000 / (span_us as u128);
    Some(bps.min(u128::from(u64::MAX)) as u64)
}

pub(crate) fn loss_fell(
    before_lost: u32,
    before_packets: u32,
    lost: u32,
    packets: u32,
) -> Option<bool> {
    if packets < STANDING_LOSS_PACKETS_MIN {
        return None;
    }
    let expected = u128::from(before_lost) * u128::from(packets);
    let observed = u128::from(lost) * u128::from(before_packets);
    let fell = observed * STANDING_LOSS_FALL_FACTOR < expected;
    if fell
        && packets < STANDING_LOSS_PACKETS_MAX
        && expected < STANDING_LOSS_EXPECTED_MIN * u128::from(before_packets)
    {
        return None;
    }
    Some(fell)
}

pub(crate) fn standing_verdict(
    rose: bool,
    standing: bool,
    run_losses: u32,
    cut_delivered_bps: Option<u64>,
    since_cut_delivered_bps: Option<u64>,
    since_cut_loss_fell: Option<bool>,
) -> StandingVerdict {
    if !standing_cut(rose, standing, run_losses) {
        return StandingVerdict::Hold;
    }
    let Some(before_bps) = cut_delivered_bps else {
        return StandingVerdict::Cut;
    };
    let Some(after_bps) = since_cut_delivered_bps else {
        return StandingVerdict::Hold;
    };
    if u128::from(after_bps) * 100 >= u128::from(before_bps) * u128::from(STANDING_UNDERFED_PERCENT)
    {
        return StandingVerdict::Cut;
    }
    match since_cut_loss_fell {
        None => StandingVerdict::Hold,
        Some(true) => StandingVerdict::Cut,
        Some(false) => StandingVerdict::Rebase,
    }
}

pub(crate) fn additive_increase_bps_per_second(bitrate_bps: u32, response_us: u64) -> u64 {
    let frame_bits = u64::from(bitrate_bps) / ADDITIVE_FRAMES_PER_SECOND;
    let packets = (frame_bits / 8).div_ceil(ADDITIVE_PACKET_BYTES).max(1);
    let packet_bits = frame_bits / packets;
    (packet_bits * 1_000_000 / response_us.max(1)).max(ADDITIVE_INCREASE_BPS_PER_SECOND_MIN)
}

pub(crate) fn additive_bps(base_bps: u32, response_us: u64, elapsed_us: u64) -> u32 {
    let increase = additive_increase_bps_per_second(base_bps, response_us) * elapsed_us / 1_000_000;
    let grown = u64::from(base_bps) + increase;
    u32::try_from(grown.min(u64::from(u32::MAX))).expect("clamped additive bitrate fits u32")
}

pub(crate) fn scaled_bps(
    value_bps: u32,
    numerator: u64,
    denominator: u64,
    ceiling_bps: u32,
) -> u32 {
    assert!(denominator > 0);
    let scaled = u128::from(value_bps) * u128::from(numerator) / u128::from(denominator);
    u32::try_from(scaled.min(u128::from(ceiling_bps))).expect("bounded congestion bitrate fits u32")
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct OveruseCapacity {
    estimate_kbps: Option<u64>,
    deviation_milli: u64,
    recent_kbps: [u64; CAPACITY_RECENT_DECREASES],
    recent_len: usize,
    recent_next: usize,
}

impl OveruseCapacity {
    pub(crate) fn new() -> Self {
        Self {
            estimate_kbps: None,
            deviation_milli: CAPACITY_DEVIATION_MILLI_MIN,
            recent_kbps: [0; CAPACITY_RECENT_DECREASES],
            recent_len: 0,
            recent_next: 0,
        }
    }

    pub(crate) fn consistent(&self) -> bool {
        if self.recent_len < CAPACITY_CONSISTENT_DECREASES_MIN {
            return false;
        }
        let mut low = self.recent_kbps[0];
        let mut high = self.recent_kbps[0];
        let mut index = 1;
        while index < self.recent_len {
            low = low.min(self.recent_kbps[index]);
            high = high.max(self.recent_kbps[index]);
            index += 1;
        }
        high * 100 <= low * CAPACITY_CONSISTENT_SPREAD_PERCENT
    }

    pub(crate) fn reset(&mut self) {
        *self = Self::new();
    }

    pub(crate) fn observe(&mut self, throughput_bps: u32) {
        let sample_kbps = u64::from(throughput_bps) / 1_000;
        let estimate_kbps = match self.estimate_kbps {
            None => sample_kbps,
            Some(previous) => {
                (previous * (1_000 - CAPACITY_SMOOTHING_PERMILLE)
                    + sample_kbps * CAPACITY_SMOOTHING_PERMILLE)
                    / 1_000
            }
        };
        let norm_kbps = estimate_kbps.max(1);
        let error_kbps = estimate_kbps.abs_diff(sample_kbps);
        let error_milli =
            u128::from(error_kbps) * u128::from(error_kbps) * 1_000 / u128::from(norm_kbps);
        let deviation_milli = (u128::from(self.deviation_milli)
            * u128::from(1_000 - CAPACITY_SMOOTHING_PERMILLE)
            + error_milli * u128::from(CAPACITY_SMOOTHING_PERMILLE))
            / 1_000;
        let deviation_milli = u64::try_from(deviation_milli.clamp(
            u128::from(CAPACITY_DEVIATION_MILLI_MIN),
            u128::from(CAPACITY_DEVIATION_MILLI_MAX),
        ))
        .expect("clamped capacity deviation fits u64");
        self.estimate_kbps = Some(estimate_kbps);
        self.deviation_milli = deviation_milli;
        self.recent_kbps[self.recent_next] = sample_kbps;
        self.recent_next = (self.recent_next + 1) % CAPACITY_RECENT_DECREASES;
        self.recent_len = (self.recent_len + 1).min(CAPACITY_RECENT_DECREASES);
    }

    pub(crate) fn spread_kbps(&self, estimate_kbps: u64) -> u64 {
        (self.deviation_milli * estimate_kbps / 1_000).isqrt() * 3
    }

    pub(crate) fn estimate_bps(&self) -> Option<u64> {
        self.estimate_kbps
            .map(|estimate_kbps| estimate_kbps * 1_000)
    }

    pub(crate) fn upper_bound_bps(&self) -> Option<u64> {
        self.estimate_kbps
            .map(|estimate_kbps| (estimate_kbps + self.spread_kbps(estimate_kbps)) * 1_000)
    }

    pub(crate) fn lower_bound_bps(&self) -> Option<u64> {
        self.estimate_kbps.map(|estimate_kbps| {
            estimate_kbps.saturating_sub(self.spread_kbps(estimate_kbps)) * 1_000
        })
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct FloorRise {
    pub(crate) median_us: i64,
    pub(crate) above_us: i64,
    pub(crate) grown: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct FloorReaction {
    pub(crate) median_us: i64,
    pub(crate) above_us: i64,
    pub(crate) sent_us: i64,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct FloorReactor {
    pub(crate) armed_after_sent_us: i64,
    pub(crate) reaction: Option<FloorReaction>,
    pub(crate) steady: bool,
}

impl FloorReactor {
    pub(crate) fn new() -> Self {
        Self {
            armed_after_sent_us: i64::MIN,
            reaction: None,
            steady: false,
        }
    }

    pub(crate) fn restart(&mut self) {
        self.reaction = None;
        self.steady = false;
    }

    pub(crate) fn on_block(
        &mut self,
        median_us: i64,
        base_us: i64,
        rise_us: i64,
        first_sent_us: i64,
    ) -> Option<FloorRise> {
        assert!(rise_us > 0);
        let above_us = median_us - base_us;
        if above_us <= rise_us / 2 {
            self.reaction = None;
            self.steady = false;
        }
        let grown = match self.reaction {
            None => true,
            Some(reaction) => median_us - reaction.median_us > rise_us / 4,
        };
        if let Some(reaction) = self.reaction
            && !grown
            && first_sent_us - reaction.sent_us >= drain_us(reaction.above_us)
        {
            self.steady = true;
        }
        if above_us > rise_us && first_sent_us > self.armed_after_sent_us {
            Some(FloorRise {
                median_us,
                above_us,
                grown,
            })
        } else {
            None
        }
    }

    pub(crate) fn take(
        &mut self,
        rise: FloorRise,
        latest_sent_us: i64,
        overflowing: bool,
        cuts: bool,
    ) -> bool {
        if !rise.grown && self.steady && !overflowing {
            return false;
        }
        self.armed_after_sent_us = latest_sent_us;
        if !cuts {
            return false;
        }
        if rise.grown {
            self.reaction = Some(FloorReaction {
                median_us: rise.median_us,
                above_us: rise.above_us,
                sent_us: latest_sent_us,
            });
            self.steady = false;
        }
        true
    }
}

pub(crate) fn drain_us(above_us: i64) -> i64 {
    above_us.clamp(0, FLOOR_DRAIN_ABOVE_MAX_US) * 1_000 / FLOOR_DRAIN_CUT_PERMILLE
}

pub(crate) fn floor_overflowing(lost: u64, packets: u64) -> bool {
    assert!(lost <= packets);
    packets >= FLOOR_OVERFLOW_PACKETS_MIN
        && u128::from(lost) * 100 >= u128::from(packets) * u128::from(FLOOR_OVERFLOW_LOSS_PERCENT)
}
