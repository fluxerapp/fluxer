// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::time::Duration;

use super::buffer::extend_timestamp;
use crate::clock::Micros;

const MICROS_PER_SECOND: i128 = 1_000_000;
const HISTORY_WINDOW: Duration = Duration::from_secs(2);
const HISTORY_PACKETS_MAX: usize = 1_024;
const DELAY_BUCKET_US: u64 = 20_000;
const PATH_CHANGE_MIN_PACKETS: usize = 20;
const PATH_CHANGE_THRESHOLD_US: i64 = 2 * DELAY_BUCKET_US as i64;
const HISTOGRAM_BUCKETS: usize = 100;
const START_TARGET: Duration = Duration::from_millis(80);
const UNDERRUN_INTERVAL_US: u64 = 500_000;
const UNDERRUN_INTERVAL: Duration = Duration::from_micros(UNDERRUN_INTERVAL_US);
const UNDERRUN_HELD_INTERVALS_MAX: u64 = 400;
const UNDERRUN_QUANTILE: f64 = 0.95;
const UNDERRUN_FORGET_FACTOR: f64 = 0.983;
const RECENT_TALK_FORGET_FACTOR: f64 = 0.95;
const REORDER_FORGET_FACTOR: f64 = 0.9993;
const HISTOGRAM_START_FORGET_WEIGHT: f64 = 2.0;
const REORDER_MS_PER_LOSS_PERCENT: f64 = 20.0;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct DelayManagerConfig {
    pub(crate) clock_rate_hz: u32,
    pub(crate) target_min: Duration,
    pub(crate) target_max: Duration,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ArrivalKind {
    Obsolete,
    Covered,
    Reordered,
    Newest,
}

pub(crate) fn arrival_kind(
    newest: Option<i64>,
    window: i64,
    timestamp: i64,
    length: i64,
    covering: Option<(i64, i64)>,
) -> ArrivalKind {
    if let Some(newest) = newest
        && timestamp + window < newest
    {
        return ArrivalKind::Obsolete;
    }
    if let Some((start, held)) = covering
        && start <= timestamp
        && timestamp + length <= start + held
    {
        return ArrivalKind::Covered;
    }
    match newest {
        Some(newest) if timestamp <= newest => ArrivalKind::Reordered,
        _ => ArrivalKind::Newest,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct PacketArrival {
    timestamp: i64,
    length: i64,
    transit_us: i64,
}

#[derive(Debug, Clone)]
struct ArrivalHistory {
    window_samples: i64,
    packets: VecDeque<PacketArrival>,
    minima: VecDeque<PacketArrival>,
    maxima: VecDeque<PacketArrival>,
}

impl ArrivalHistory {
    fn new(window_samples: i64) -> Self {
        assert!(window_samples > 0);
        Self {
            window_samples,
            packets: VecDeque::with_capacity(HISTORY_PACKETS_MAX),
            minima: VecDeque::with_capacity(HISTORY_PACKETS_MAX),
            maxima: VecDeque::with_capacity(HISTORY_PACKETS_MAX),
        }
    }

    fn len(&self) -> usize {
        self.packets.len()
    }

    fn newest(&self) -> Option<i64> {
        self.packets.back().map(|packet| packet.timestamp)
    }

    fn covering(&self, timestamp: i64) -> Option<(i64, i64)> {
        let after = self
            .packets
            .partition_point(|held| held.timestamp <= timestamp);
        let held = self.packets.get(after.checked_sub(1)?)?;
        Some((held.timestamp, held.length))
    }

    fn pop_oldest(&mut self) {
        let oldest = self.packets.pop_front().expect("a packet to pop");
        if self.minima.front() == Some(&oldest) {
            self.minima.pop_front();
        }
        if self.maxima.front() == Some(&oldest) {
            self.maxima.pop_front();
        }
    }

    fn insert(&mut self, packet: PacketArrival) -> ArrivalKind {
        let kind = arrival_kind(
            self.newest(),
            self.window_samples,
            packet.timestamp,
            packet.length,
            self.covering(packet.timestamp),
        );
        match kind {
            ArrivalKind::Obsolete | ArrivalKind::Covered => return kind,
            ArrivalKind::Reordered => {
                if self.packets.len() == HISTORY_PACKETS_MAX {
                    self.pop_oldest();
                }
                let index = self
                    .packets
                    .partition_point(|held| held.timestamp < packet.timestamp);
                self.packets.insert(index, packet);
            }
            ArrivalKind::Newest => {
                if self.packets.len() == HISTORY_PACKETS_MAX {
                    self.pop_oldest();
                }
                self.packets.push_back(packet);
                while self
                    .packets
                    .front()
                    .is_some_and(|oldest| oldest.timestamp + self.window_samples < packet.timestamp)
                {
                    self.pop_oldest();
                }
                while self
                    .minima
                    .back()
                    .is_some_and(|held| packet.transit_us <= held.transit_us)
                {
                    self.minima.pop_back();
                }
                while self
                    .maxima
                    .back()
                    .is_some_and(|held| packet.transit_us >= held.transit_us)
                {
                    self.maxima.pop_back();
                }
                self.minima.push_back(packet);
                self.maxima.push_back(packet);
            }
        }
        assert!(self.packets.len() <= HISTORY_PACKETS_MAX);
        assert!(self.minima.len() <= self.packets.len());
        kind
    }

    fn base_transit_us(&self) -> Option<i64> {
        self.minima.front().map(|packet| packet.transit_us)
    }

    fn relative_us(&self, transit_us: i64) -> u64 {
        self.base_transit_us()
            .map_or(0, |base| u64::try_from(transit_us - base).unwrap_or(0))
    }

    fn max_relative_us(&self) -> u64 {
        self.maxima
            .front()
            .map_or(0, |packet| self.relative_us(packet.transit_us))
    }
}

#[derive(Debug, Clone)]
struct Histogram {
    buckets: Vec<f64>,
    base_forget_factor: f64,
    forget_factor: f64,
    added: u32,
}

impl Histogram {
    fn new(buckets: usize, base_forget_factor: f64) -> Self {
        assert!(buckets > 0);
        assert!((0.0..1.0).contains(&base_forget_factor));
        Self {
            buckets: vec![0.0; buckets],
            base_forget_factor,
            forget_factor: 0.0,
            added: 0,
        }
    }

    fn clear(&mut self) {
        self.buckets.fill(0.0);
        self.forget_factor = 0.0;
        self.added = 0;
    }

    fn add(&mut self, bucket: usize) {
        assert!(bucket < self.buckets.len());
        let share = self.forget(1);
        self.buckets[bucket] += share;
    }

    fn add_repeated(&mut self, weights: &[f64], total: f64, adds: u64) {
        assert_eq!(weights.len(), self.buckets.len());
        assert!(total > 0.0);
        assert!(adds > 0);
        let share = self.forget(adds);
        for (bucket, weight) in self.buckets.iter_mut().zip(weights) {
            *bucket += share * weight / total;
        }
    }

    fn forget(&mut self, adds: u64) -> f64 {
        let mut kept = 1.0;
        let mut remaining = adds;
        while remaining > 0 && self.forget_factor < self.base_forget_factor {
            kept *= self.forget_factor;
            remaining -= 1;
            self.added = self.added.saturating_add(1);
            let progressive = 1.0 - HISTOGRAM_START_FORGET_WEIGHT / f64::from(self.added + 1);
            self.forget_factor = progressive.clamp(0.0, self.base_forget_factor);
        }
        if remaining > 0 {
            let steady = i32::try_from(remaining).expect("repeated adds fit i32");
            kept *= self.base_forget_factor.powi(steady);
            self.added = self
                .added
                .saturating_add(u32::try_from(remaining).expect("repeated adds fit u32"));
        }
        for weight in &mut self.buckets {
            *weight *= kept;
        }
        1.0 - kept
    }

    fn quantile(&self, quantile: f64) -> Option<usize> {
        if self.added == 0 {
            return None;
        }
        let mut remaining = 1.0;
        for (index, weight) in self.buckets.iter().enumerate() {
            remaining -= weight;
            if remaining <= 1.0 - quantile {
                return Some(index);
            }
        }
        Some(self.buckets.len() - 1)
    }

    fn least_cost(&self, base_us: u64) -> Option<usize> {
        if self.added == 0 {
            return None;
        }
        let mut late = 1.0;
        let mut best = (f64::INFINITY, 0);
        for (index, weight) in self.buckets.iter().enumerate() {
            late -= weight;
            let delay_us = bucket_lower_us(index).saturating_sub(base_us);
            let cost =
                delay_us as f64 / 1_000.0 + 100.0 * REORDER_MS_PER_LOSS_PERCENT * late.max(0.0);
            if cost < best.0 {
                best = (cost, index);
            }
            if late <= 0.0 {
                break;
            }
        }
        Some(best.1)
    }
}

fn bucket_of(relative_us: u64) -> Option<usize> {
    usize::try_from(relative_us / DELAY_BUCKET_US)
        .ok()
        .filter(|bucket| *bucket < HISTOGRAM_BUCKETS)
}

fn bucket_lower_us(index: usize) -> u64 {
    u64::try_from(index).expect("a bucket index fits u64") * DELAY_BUCKET_US
}

fn bucket_upper_us(index: usize) -> u64 {
    bucket_lower_us(index) + DELAY_BUCKET_US
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct UnderrunInterval {
    started: Micros,
    started_media_us: i64,
    max_relative_us: u64,
}

pub(crate) fn held_intervals(arrival_elapsed_us: u64, media_elapsed_us: u64) -> u64 {
    let sent_elapsed_us = if arrival_elapsed_us < media_elapsed_us {
        arrival_elapsed_us
    } else {
        media_elapsed_us
    };
    (sent_elapsed_us / UNDERRUN_INTERVAL_US).clamp(1, UNDERRUN_HELD_INTERVALS_MAX)
}

#[derive(Debug, Clone, Copy)]
struct FasterPath {
    started: Micros,
    timestamp: i64,
    previous_base_us: i64,
    measured: usize,
}

#[derive(Debug, Clone, Copy)]
struct StallRecovery {
    interrupted: bool,
    started: Micros,
    last_measured: Micros,
    through: i64,
    low: i64,
    high: i64,
}

impl StallRecovery {
    fn dropped_backlog(&self, arrival: Micros, transit_us: i64) -> bool {
        self.low > transit_us
            && self.low.abs_diff(transit_us) >= UNDERRUN_INTERVAL_US
            && arrival
                .checked_duration_since(self.last_measured)
                .is_some_and(|t| t <= HISTORY_WINDOW)
    }
}

#[derive(Debug, Clone)]
pub(crate) struct DelayManager {
    stall_recovery: Option<StallRecovery>,
    config: DelayManagerConfig,
    newest_timestamp: Option<i64>,
    history: ArrivalHistory,
    interval: Option<UnderrunInterval>,
    faster: Option<FasterPath>,
    recent_talk: Vec<f64>,
    underrun: Histogram,
    reorder: Histogram,
}

impl DelayManager {
    pub(crate) fn new(config: DelayManagerConfig) -> Self {
        assert!(config.clock_rate_hz > 0);
        assert!(!config.target_min.is_zero());
        assert!(config.target_min <= config.target_max);
        Self {
            config,
            newest_timestamp: None,
            history: ArrivalHistory::new(
                i64::try_from(
                    HISTORY_WINDOW.as_micros() * u128::from(config.clock_rate_hz)
                        / u128::try_from(MICROS_PER_SECOND).expect("positive"),
                )
                .expect("the history window fits i64 samples"),
            ),
            interval: None,
            faster: None,
            stall_recovery: None,
            recent_talk: vec![0.0; HISTOGRAM_BUCKETS],
            underrun: Histogram::new(HISTOGRAM_BUCKETS, UNDERRUN_FORGET_FACTOR),
            reorder: Histogram::new(HISTOGRAM_BUCKETS, REORDER_FORGET_FACTOR),
        }
    }

    pub(crate) fn extend(&self, timestamp: u32) -> i64 {
        extend_timestamp(self.newest_timestamp, timestamp)
    }

    pub(crate) fn media_us(&self, extended: i64) -> i64 {
        let us = i128::from(extended) * MICROS_PER_SECOND / i128::from(self.config.clock_rate_hz);
        i64::try_from(us).expect("an extended RTP time fits i64 microseconds")
    }

    pub(crate) fn observe_extended(
        &mut self,
        extended: i64,
        length: usize,
        arrival: Micros,
        statistics: bool,
    ) {
        if self.newest_timestamp.is_none_or(|newest| extended > newest) {
            self.newest_timestamp = Some(extended);
        }
        let arrival_us = i64::try_from(arrival.0).expect("an arrival fits i64");
        let media_us = self.media_us(extended);
        let transit_us = arrival_us - media_us;
        let previous = self.history.base_transit_us();
        let length = i64::try_from(length).expect("a packet length fits i64");
        let kind = self.history.insert(PacketArrival {
            timestamp: extended,
            length,
            transit_us,
        });
        if kind == ArrivalKind::Newest
            && let Some(base) = previous
        {
            self.check_path_change(extended, arrival, transit_us, base, statistics);
        }
        if kind == ArrivalKind::Newest && statistics {
            self.observe_stall_recovery(extended, length, arrival, transit_us);
        } else if let Some(window) = &mut self.stall_recovery {
            window.interrupted = true;
        }
        if matches!(kind, ArrivalKind::Obsolete | ArrivalKind::Covered)
            || !statistics
            || self.history.len() < 2
        {
            return;
        }
        let relative_us = self.history.relative_us(transit_us);
        if kind == ArrivalKind::Reordered {
            if let Some(bucket) = bucket_of(relative_us) {
                self.reorder.add(bucket);
            }
            return;
        }
        self.observe_underrun(relative_us, arrival, media_us);
        self.reorder.add(0);
    }

    fn observe_stall_recovery(
        &mut self,
        timestamp: i64,
        length: i64,
        arrival: Micros,
        transit_us: i64,
    ) {
        let through = timestamp + length;
        let previous = self.stall_recovery.take();
        if let Some(mut window) = previous.filter(|w| !w.interrupted && w.through == timestamp) {
            window.low = window.low.min(transit_us);
            window.high = window.high.max(transit_us);
            if window.low.abs_diff(window.high) <= 2 * DELAY_BUCKET_US {
                window.through = through;
                window.last_measured = arrival;
                if arrival
                    .checked_duration_since(window.started)
                    .is_none_or(|t| t < 2 * HISTORY_WINDOW)
                {
                    self.stall_recovery = Some(window);
                } else if self
                    .underrun
                    .quantile(UNDERRUN_QUANTILE)
                    .is_some_and(|bucket| bucket_upper_us(bucket) >= UNDERRUN_INTERVAL_US)
                {
                    self.underrun.clear();
                    self.recent_talk.fill(0.0);
                    self.interval = None;
                }
                return;
            }
        } else if self.history.relative_us(transit_us) < UNDERRUN_INTERVAL_US
            && previous.is_none_or(|w| {
                timestamp.saturating_sub(w.through) > self.history.window_samples
                    && !w.dropped_backlog(arrival, transit_us)
            })
        {
            return;
        }
        self.stall_recovery = Some(StallRecovery {
            interrupted: false,
            started: arrival,
            last_measured: arrival,
            through,
            low: transit_us,
            high: transit_us,
        });
    }

    fn check_path_change(
        &mut self,
        timestamp: i64,
        arrival: Micros,
        transit_us: i64,
        base: i64,
        measured: bool,
    ) {
        if base.saturating_sub(transit_us) >= PATH_CHANGE_THRESHOLD_US
            && self.history.len() >= PATH_CHANGE_MIN_PACKETS
        {
            self.faster = Some(FasterPath {
                started: arrival,
                timestamp,
                previous_base_us: base,
                measured: 0,
            });
        }
        let Some(change) = self.faster.as_mut() else {
            return;
        };
        if change.previous_base_us.saturating_sub(transit_us) < PATH_CHANGE_THRESHOLD_US / 2 {
            self.faster = None;
            return;
        }
        change.measured += usize::from(measured);
        if timestamp - change.timestamp < self.history.window_samples
            || arrival
                .checked_duration_since(change.started)
                .is_none_or(|elapsed| elapsed < HISTORY_WINDOW)
        {
            return;
        }
        let enough = change.measured >= PATH_CHANGE_MIN_PACKETS
            && self.history.len() >= PATH_CHANGE_MIN_PACKETS;
        self.faster = None;
        let Some(minimum) = self.history.base_transit_us() else {
            return;
        };
        if !enough
            || self
                .history
                .packets
                .iter()
                .any(|packet| packet.transit_us.abs_diff(minimum) > 2 * DELAY_BUCKET_US)
        {
            return;
        }
        self.underrun.clear();
        self.reorder.clear();
        self.recent_talk.fill(0.0);
        self.interval = None;
    }

    fn observe_underrun(&mut self, relative_us: u64, arrival: Micros, media_us: i64) {
        let Some(interval) = self.interval.as_mut() else {
            self.interval = Some(UnderrunInterval {
                started: arrival,
                started_media_us: media_us,
                max_relative_us: relative_us,
            });
            return;
        };
        let elapsed = arrival
            .checked_duration_since(interval.started)
            .unwrap_or_default();
        if elapsed <= UNDERRUN_INTERVAL {
            interval.max_relative_us = interval.max_relative_us.max(relative_us);
            return;
        }
        let media_elapsed_us = u64::try_from(media_us - interval.started_media_us)
            .expect("the newest packet is not older than its interval");
        let held = held_intervals(
            u64::try_from(elapsed.as_micros()).unwrap_or(u64::MAX),
            media_elapsed_us,
        );
        let closed = bucket_of(interval.max_relative_us);
        *interval = UnderrunInterval {
            started: arrival,
            started_media_us: media_us,
            max_relative_us: relative_us,
        };
        if let Some(bucket) = closed {
            self.underrun.add(bucket);
        }
        let talk_total: f64 = self.recent_talk.iter().sum();
        if held > 1 && talk_total > 0.0 {
            self.underrun
                .add_repeated(&self.recent_talk, talk_total, held - 1);
        }
        if let Some(bucket) = closed {
            for weight in &mut self.recent_talk {
                *weight *= RECENT_TALK_FORGET_FACTOR;
            }
            self.recent_talk[bucket] += 1.0;
        }
    }

    pub(crate) fn base_transit_us(&self) -> Option<i64> {
        self.history.base_transit_us()
    }

    pub(crate) fn max_relative_us(&self) -> u64 {
        self.history.max_relative_us()
    }

    pub(crate) fn target(&self) -> Duration {
        let underrun_us = self.underrun.quantile(UNDERRUN_QUANTILE).map_or(
            u64::try_from(START_TARGET.as_micros()).expect("the start target fits u64"),
            bucket_upper_us,
        );
        let reorder_us = self
            .reorder
            .least_cost(underrun_us)
            .map_or(0, bucket_upper_us);
        Duration::from_micros(underrun_us.max(reorder_us))
            .clamp(self.config.target_min, self.config.target_max)
    }
}
