// SPDX-License-Identifier: AGPL-3.0-or-later

#![doc = "A port of libwebrtc's `LossBasedBweV2` (goog_cc `loss_based_bwe_v2.cc`) with its default"]
#![doc = "configuration. Every observation window of transport feedback is fitted to an inherent loss"]
#![doc = "and a loss-limited bandwidth by maximum likelihood, so loss that does not grow with the send"]
#![doc = "rate leaves the estimate alone and loss caused by sending too much lowers it."]

pub const LOSS_BASED_OBSERVATION_WINDOW: usize = 15;

const CANDIDATE_FACTORS: [f64; 3] = [1.02, 1.0, 0.95];
const CANDIDATES_MAX: usize = CANDIDATE_FACTORS.len() + 2;
const HIGHER_BANDWIDTH_BIAS_FACTOR: f64 = 0.0002;
const HIGHER_LOG_BANDWIDTH_BIAS_FACTOR: f64 = 0.02;
const INHERENT_LOSS_LOWER_BOUND: f64 = 1.0e-3;
const LOSS_THRESHOLD_OF_HIGH_BANDWIDTH_PREFERENCE: f64 = 0.15;
const BANDWIDTH_PREFERENCE_SMOOTHING_FACTOR: f64 = 0.002;
const INHERENT_LOSS_UPPER_BOUND_BANDWIDTH_BALANCE_BPS: f64 = 75_000.0;
const INHERENT_LOSS_UPPER_BOUND_OFFSET: f64 = 0.05;
const INITIAL_INHERENT_LOSS_ESTIMATE: f64 = 0.01;
const NEWTON_ITERATIONS: usize = 1;
const NEWTON_STEP_SIZE: f64 = 0.75;
const OBSERVATION_DURATION_LOWER_BOUND_US: i64 = 250_000;
const INSTANT_UPPER_BOUND_TEMPORAL_WEIGHT_FACTOR: f64 = 0.9;
const INSTANT_UPPER_BOUND_BANDWIDTH_BALANCE_BPS: f64 = 75_000.0;
const INSTANT_UPPER_BOUND_LOSS_OFFSET: f64 = 0.05;
const TEMPORAL_WEIGHT_FACTOR: f64 = 0.9;
const MAX_INCREASE_FACTOR: f64 = 1.3;
const DELAYED_INCREASE_WINDOW_US: i64 = 300_000;
const MIN_NUM_OBSERVATIONS: u64 = 3;
const LOSS_PROBABILITY_MARGIN: f64 = 1.0e-6;
const CONGESTION_CONTROLLER_MIN_BPS: f64 = 5_000.0;
const SECOND_DERIVATIVE_MAX: f64 = -1.0e-6;

const _: () = assert!(LOSS_BASED_OBSERVATION_WINDOW > 0);
const _: () = assert!(MIN_NUM_OBSERVATIONS as usize <= LOSS_BASED_OBSERVATION_WINDOW);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LossBasedState {
    DelayBased,
    Increasing,
    Decreasing,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct LossBasedResult {
    pub bps: u32,
    pub state: LossBasedState,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct LossBasedFeedback {
    pub packets: u32,
    pub lost_packets: u32,
    pub bytes: u64,
    pub last_sent_us: Option<i64>,
}

#[derive(Debug, Clone, Copy, PartialEq)]
struct ChannelParameters {
    inherent_loss: f64,
    loss_limited_bps: f64,
}

#[derive(Debug, Clone, Copy, Default)]
struct Observation {
    id: u64,
    packets: f64,
    lost_packets: f64,
    sending_bps: f64,
}

#[derive(Debug, Clone, Copy, Default)]
struct PartialObservation {
    packets: u64,
    lost_packets: u64,
    bytes: u64,
}

#[derive(Debug, Clone)]
pub struct LossBasedBweV2 {
    min_bps: f64,
    max_bps: f64,
    acknowledged_bps: Option<f64>,
    delay_based_bps: Option<f64>,
    current: Option<ChannelParameters>,
    result: LossBasedResult,
    observations: [Option<Observation>; LOSS_BASED_OBSERVATION_WINDOW],
    observation_count: u64,
    partial: PartialObservation,
    last_observation_sent_us: Option<i64>,
    instant_upper_bound_bps: f64,
    window_limit_bps: Option<f64>,
    recovering_after_loss_us: Option<i64>,
}

impl LossBasedBweV2 {
    #[must_use]
    pub fn new(min_bps: u32, max_bps: u32) -> Self {
        assert!(min_bps <= max_bps);
        Self {
            min_bps: f64::from(min_bps),
            max_bps: f64::from(max_bps),
            acknowledged_bps: None,
            delay_based_bps: None,
            current: None,
            result: LossBasedResult {
                bps: max_bps,
                state: LossBasedState::DelayBased,
            },
            observations: [None; LOSS_BASED_OBSERVATION_WINDOW],
            observation_count: 0,
            partial: PartialObservation::default(),
            last_observation_sent_us: None,
            instant_upper_bound_bps: f64::from(max_bps),
            window_limit_bps: None,
            recovering_after_loss_us: None,
        }
    }

    pub fn set_min_max_bps(&mut self, min_bps: u32, max_bps: u32) {
        assert!(min_bps <= max_bps);
        self.min_bps = f64::from(min_bps);
        self.max_bps = f64::from(max_bps);
        self.calculate_instant_upper_bound();
    }

    pub fn set_acknowledged_bps(&mut self, acknowledged_bps: Option<u32>) {
        if let Some(acknowledged_bps) = acknowledged_bps {
            self.acknowledged_bps = Some(f64::from(acknowledged_bps));
        }
    }

    pub fn set_estimate_bps(&mut self, bps: u32) {
        let bps = f64::from(bps);
        let inherent_loss = self
            .current
            .map_or(INITIAL_INHERENT_LOSS_ESTIMATE, |current| {
                current.inherent_loss
            });
        self.current = Some(ChannelParameters {
            inherent_loss,
            loss_limited_bps: bps,
        });
        self.result = LossBasedResult {
            bps: rounded_bps(bps),
            state: LossBasedState::DelayBased,
        };
    }

    #[must_use]
    pub fn ready(&self) -> bool {
        self.current.is_some() && self.observation_count >= MIN_NUM_OBSERVATIONS
    }

    #[must_use]
    pub fn result(&self) -> Option<LossBasedResult> {
        self.ready().then_some(self.result)
    }

    #[must_use]
    pub fn average_reported_loss(&self) -> f64 {
        let mut packets = 0.0;
        let mut lost_packets = 0.0;
        for observation in self.observations.iter().flatten() {
            let weight = self.instant_weight(observation.id);
            packets += weight * observation.packets;
            lost_packets += weight * observation.lost_packets;
        }
        if packets <= 0.0 {
            return 0.0;
        }
        lost_packets / packets
    }

    pub fn update(&mut self, feedback: LossBasedFeedback, delay_based_bps: u32, in_alr: bool) {
        self.delay_based_bps = Some(f64::from(delay_based_bps));
        if feedback.packets == 0 {
            return;
        }
        if !self.push_observation(feedback) {
            return;
        }
        let current = *self.current.get_or_insert_with(|| ChannelParameters {
            inherent_loss: INITIAL_INHERENT_LOSS_ESTIMATE,
            loss_limited_bps: f64::from(delay_based_bps),
        });
        let mut best = current;
        let mut objective_max = f64::NEG_INFINITY;
        let mut candidates = [current; CANDIDATES_MAX];
        let count = self.candidates(current, in_alr, &mut candidates);
        for candidate in &mut candidates[..count] {
            self.newton_update(candidate);
            let objective = self.objective(*candidate);
            if objective > objective_max {
                objective_max = objective;
                best = *candidate;
            }
        }
        if self.average_reported_loss() > best.inherent_loss
            && current.loss_limited_bps < best.loss_limited_bps
        {
            best.loss_limited_bps = current.loss_limited_bps;
        }
        let last_sent_us = self
            .last_observation_sent_us
            .expect("a pushed observation has a send time");
        if self.loss_limited() {
            if let (Some(recovering_us), Some(window_limit_bps)) =
                (self.recovering_after_loss_us, self.window_limit_bps)
                && recovering_us + DELAYED_INCREASE_WINDOW_US > last_sent_us
                && best.loss_limited_bps > window_limit_bps
            {
                best.loss_limited_bps = window_limit_bps;
            }
            let increasing =
                self.increasing_when_loss_limited(current.loss_limited_bps, best.loss_limited_bps);
            if increasing
                && self.result.state == LossBasedState::Decreasing
                && best.loss_limited_bps == current.loss_limited_bps
            {
                best.loss_limited_bps = current.loss_limited_bps + 1.0;
            }
        }
        self.current = Some(best);
        self.update_result();
        if self.loss_limited()
            && self.recovering_after_loss_us.is_none_or(|recovering_us| {
                recovering_us + DELAYED_INCREASE_WINDOW_US < last_sent_us
            })
        {
            let current = self.current.expect("an updated estimate exists");
            self.window_limit_bps = Some(
                CONGESTION_CONTROLLER_MIN_BPS.max(current.loss_limited_bps * MAX_INCREASE_FACTOR),
            );
            self.recovering_after_loss_us = Some(last_sent_us);
        }
    }

    fn push_observation(&mut self, feedback: LossBasedFeedback) -> bool {
        self.partial.packets += u64::from(feedback.packets);
        self.partial.lost_packets += u64::from(feedback.lost_packets);
        self.partial.bytes = self.partial.bytes.saturating_add(feedback.bytes);
        let Some(last_sent_us) = feedback.last_sent_us else {
            return false;
        };
        let since_us = *self.last_observation_sent_us.get_or_insert(last_sent_us);
        let duration_us = last_sent_us - since_us;
        if duration_us <= 0 || duration_us < OBSERVATION_DURATION_LOWER_BOUND_US {
            return false;
        }
        self.last_observation_sent_us = Some(last_sent_us);
        let partial = std::mem::take(&mut self.partial);
        let id = self.observation_count;
        self.observation_count += 1;
        let slot = usize::try_from(id % LOSS_BASED_OBSERVATION_WINDOW as u64)
            .expect("an observation slot fits usize");
        self.observations[slot] = Some(Observation {
            id,
            packets: partial.packets as f64,
            lost_packets: partial.lost_packets.min(partial.packets) as f64,
            sending_bps: partial.bytes as f64 * 8_000_000.0 / duration_us as f64,
        });
        self.calculate_instant_upper_bound();
        true
    }

    fn candidates(
        &self,
        current: ChannelParameters,
        in_alr: bool,
        out: &mut [ChannelParameters; CANDIDATES_MAX],
    ) -> usize {
        let mut bandwidths = [0.0; CANDIDATES_MAX];
        let mut count = 0;
        for factor in CANDIDATE_FACTORS {
            bandwidths[count] = factor * current.loss_limited_bps;
            count += 1;
        }
        if let Some(acknowledged_bps) = self.acknowledged_bps
            && !in_alr
        {
            bandwidths[count] = acknowledged_bps;
            count += 1;
        }
        if let Some(delay_based_bps) = self.delay_based_bps
            && delay_based_bps > current.loss_limited_bps
        {
            bandwidths[count] = delay_based_bps;
            count += 1;
        }
        let upper_bps = self.candidate_upper_bps();
        for (slot, bandwidth) in out.iter_mut().zip(&bandwidths[..count]) {
            let mut candidate = current;
            candidate.loss_limited_bps = bandwidth.min(current.loss_limited_bps.max(upper_bps));
            candidate.inherent_loss = feasible_inherent_loss(candidate);
            *slot = candidate;
        }
        count
    }

    fn candidate_upper_bps(&self) -> f64 {
        match self.window_limit_bps {
            Some(window_limit_bps) if self.loss_limited() => window_limit_bps,
            _ => self.max_bps,
        }
    }

    fn newton_update(&self, candidate: &mut ChannelParameters) {
        if self.observation_count == 0 {
            return;
        }
        for _ in 0..NEWTON_ITERATIONS {
            let (first, second) = self.derivatives(*candidate);
            candidate.inherent_loss -= NEWTON_STEP_SIZE * first / second;
            candidate.inherent_loss = feasible_inherent_loss(*candidate);
        }
    }

    fn derivatives(&self, candidate: ChannelParameters) -> (f64, f64) {
        let mut first = 0.0;
        let mut second = 0.0;
        for observation in self.observations.iter().flatten() {
            let loss = loss_probability(
                candidate.inherent_loss,
                candidate.loss_limited_bps,
                observation.sending_bps,
            );
            let weight = self.temporal_weight(observation.id);
            let received = observation.packets - observation.lost_packets;
            first += weight * (observation.lost_packets / loss - received / (1.0 - loss));
            second -= weight
                * (observation.lost_packets / (loss * loss)
                    + received / ((1.0 - loss) * (1.0 - loss)));
        }
        (first, second.min(SECOND_DERIVATIVE_MAX))
    }

    fn objective(&self, candidate: ChannelParameters) -> f64 {
        let bias = self.high_bandwidth_bias(candidate.loss_limited_bps);
        let mut objective = 0.0;
        for observation in self.observations.iter().flatten() {
            let loss = loss_probability(
                candidate.inherent_loss,
                candidate.loss_limited_bps,
                observation.sending_bps,
            );
            let weight = self.temporal_weight(observation.id);
            let received = observation.packets - observation.lost_packets;
            objective +=
                weight * (observation.lost_packets * loss.ln() + received * (1.0 - loss).ln());
            objective += weight * bias * observation.packets;
        }
        objective
    }

    fn high_bandwidth_bias(&self, bandwidth_bps: f64) -> f64 {
        let loss = self.average_reported_loss();
        let kbps = bandwidth_bps / 1_000.0;
        adjusted_bias(loss, HIGHER_BANDWIDTH_BIAS_FACTOR) * kbps
            + adjusted_bias(loss, HIGHER_LOG_BANDWIDTH_BIAS_FACTOR) * (1.0 + kbps).ln()
    }

    fn temporal_weight(&self, id: u64) -> f64 {
        TEMPORAL_WEIGHT_FACTOR.powi(self.age(id))
    }

    fn instant_weight(&self, id: u64) -> f64 {
        INSTANT_UPPER_BOUND_TEMPORAL_WEIGHT_FACTOR.powi(self.age(id))
    }

    fn age(&self, id: u64) -> i32 {
        assert!(id < self.observation_count);
        i32::try_from(self.observation_count - 1 - id).expect("an observation age fits i32")
    }

    fn calculate_instant_upper_bound(&mut self) {
        let loss = self.average_reported_loss();
        self.instant_upper_bound_bps = if loss > INSTANT_UPPER_BOUND_LOSS_OFFSET {
            INSTANT_UPPER_BOUND_BANDWIDTH_BALANCE_BPS / (loss - INSTANT_UPPER_BOUND_LOSS_OFFSET)
        } else {
            self.max_bps
        };
    }

    fn loss_limited(&self) -> bool {
        self.result.state != LossBasedState::DelayBased
    }

    fn increasing_when_loss_limited(&self, old_bps: f64, new_bps: f64) -> bool {
        (old_bps < new_bps
            || (old_bps == new_bps && self.result.state == LossBasedState::Increasing))
            && self.loss_limited()
    }

    fn update_result(&mut self) {
        let current = self.current.expect("an updated estimate exists");
        let delay_based_bps = self.delay_based_bps.unwrap_or(f64::INFINITY);
        let bounded_bps = self.min_bps.max(
            current
                .loss_limited_bps
                .min(self.instant_upper_bound_bps)
                .min(delay_based_bps),
        );
        let previous_bps = f64::from(self.result.bps);
        let below_limits = bounded_bps < delay_based_bps && bounded_bps < self.max_bps;
        let state = if below_limits && self.increasing_when_loss_limited(previous_bps, bounded_bps)
        {
            LossBasedState::Increasing
        } else if below_limits {
            LossBasedState::Decreasing
        } else {
            LossBasedState::DelayBased
        };
        self.result = LossBasedResult {
            bps: rounded_bps(bounded_bps),
            state,
        };
    }
}

fn adjusted_bias(loss: f64, bias: f64) -> f64 {
    let distance = LOSS_THRESHOLD_OF_HIGH_BANDWIDTH_PREFERENCE - loss;
    bias * distance / (BANDWIDTH_PREFERENCE_SMOOTHING_FACTOR + distance.abs())
}

fn inherent_loss_upper_bound(bandwidth_bps: f64) -> f64 {
    if bandwidth_bps <= 0.0 {
        return 1.0;
    }
    (INHERENT_LOSS_UPPER_BOUND_OFFSET
        + INHERENT_LOSS_UPPER_BOUND_BANDWIDTH_BALANCE_BPS / bandwidth_bps)
        .min(1.0)
}

fn feasible_inherent_loss(candidate: ChannelParameters) -> f64 {
    candidate
        .inherent_loss
        .max(INHERENT_LOSS_LOWER_BOUND)
        .min(inherent_loss_upper_bound(candidate.loss_limited_bps))
}

fn loss_probability(inherent_loss: f64, loss_limited_bps: f64, sending_bps: f64) -> f64 {
    let inherent_loss = inherent_loss.clamp(0.0, 1.0);
    let mut loss = inherent_loss;
    if sending_bps > loss_limited_bps && sending_bps > 0.0 {
        loss += (1.0 - inherent_loss) * (sending_bps - loss_limited_bps) / sending_bps;
    }
    loss.clamp(LOSS_PROBABILITY_MARGIN, 1.0 - LOSS_PROBABILITY_MARGIN)
}

fn rounded_bps(bps: f64) -> u32 {
    let bps = bps.round();
    if bps >= f64::from(u32::MAX) {
        return u32::MAX;
    }
    bps.max(0.0) as u32
}
