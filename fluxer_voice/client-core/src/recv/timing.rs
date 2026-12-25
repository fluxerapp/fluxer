// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use crate::clock::Micros;

pub const RENDER_JITTER_WINDOW: Duration = Duration::from_secs(2);

pub const RENDER_JITTER_SAMPLES: usize = 256;

pub const RENDER_JITTER_QUANTILE: f64 = 0.95;

pub const RENDER_JITTER_DELAY_MAX: Duration = Duration::from_millis(100);

pub const RELEASE_DELAY_DECAY_PER_SECOND: Duration = Duration::from_millis(100);

pub const RELEASE_LATE_SLACK: Duration = Duration::from_millis(10);

pub const RECOVERY_DELAY_WINDOW: Duration = Duration::from_secs(60);

pub const RECOVERY_DELAY_SAMPLES: usize = 128;

pub const RECOVERY_DELAY_QUANTILE: f64 = 0.98;

pub const RECOVERY_DELAY_MAX: Duration = Duration::from_secs(1);

const VIDEO_CLOCK_HZ: i64 = 90_000;

#[derive(Debug, Clone, Copy, Default)]
struct Sample {
    at: Micros,
    offset: i64,
}

#[derive(Debug, Clone, Copy)]
struct SampleRing<const N: usize> {
    samples: [Sample; N],
    len: usize,
    next: usize,
}

impl<const N: usize> Default for SampleRing<N> {
    fn default() -> Self {
        Self {
            samples: [Sample::default(); N],
            len: 0,
            next: 0,
        }
    }
}

impl<const N: usize> SampleRing<N> {
    fn push(&mut self, sample: Sample) {
        self.samples[self.next] = sample;
        self.next = (self.next + 1) % N;
        self.len = (self.len + 1).min(N);
    }

    fn recent(&self, now: Micros, window: Duration) -> impl Iterator<Item = &Sample> {
        let window = u64::try_from(window.as_micros()).unwrap_or(u64::MAX);
        self.samples[..self.len]
            .iter()
            .filter(move |sample| now.0.saturating_sub(sample.at.0) <= window)
    }

    fn quantile(&self, now: Micros, window: Duration, base: i64, quantile: f64) -> Option<i64> {
        let mut lateness = [0i64; N];
        let mut count = 0;
        for sample in self.recent(now, window) {
            lateness[count] = sample.offset.saturating_sub(base).max(0);
            count += 1;
        }
        if count == 0 {
            return None;
        }
        let rank = ((count as f64 * quantile).ceil() as usize).clamp(1, count) - 1;
        let (_, value, _) = lateness[..count].select_nth_unstable(rank);
        Some(*value)
    }
}

#[derive(Debug, Clone, Default)]
pub(crate) struct RenderTiming {
    on_time: SampleRing<RENDER_JITTER_SAMPLES>,
    recovered: SampleRing<RECOVERY_DELAY_SAMPLES>,
    held: i64,
    last_released: Option<i64>,
}

fn timestamp_us(extended_timestamp: i64) -> i64 {
    extended_timestamp.saturating_mul(1_000_000) / VIDEO_CLOCK_HZ
}

fn duration_us(duration: Duration) -> i64 {
    i64::try_from(duration.as_micros()).unwrap_or(i64::MAX)
}

impl RenderTiming {
    pub(crate) fn record(&mut self, now: Micros, extended_timestamp: i64, recovered: bool) {
        let at_us = i64::try_from(now.0).unwrap_or(i64::MAX);
        let sample = Sample {
            at: now,
            offset: at_us.saturating_sub(timestamp_us(extended_timestamp)),
        };
        if recovered {
            self.recovered.push(sample);
        } else {
            self.on_time.push(sample);
        }
    }

    fn base(&self, now: Micros) -> Option<i64> {
        self.on_time
            .recent(now, RENDER_JITTER_WINDOW)
            .map(|sample| sample.offset)
            .min()
    }

    fn jitter_delay(&self, now: Micros, base: i64) -> i64 {
        self.on_time
            .quantile(now, RENDER_JITTER_WINDOW, base, RENDER_JITTER_QUANTILE)
            .unwrap_or(0)
            .min(duration_us(RENDER_JITTER_DELAY_MAX))
    }

    fn recovery_delay(&self, now: Micros) -> Duration {
        let Some(base) = self.base(now) else {
            return Duration::ZERO;
        };
        let delay = self
            .recovered
            .quantile(now, RECOVERY_DELAY_WINDOW, base, RECOVERY_DELAY_QUANTILE)
            .unwrap_or(0)
            .min(duration_us(RECOVERY_DELAY_MAX));
        Duration::from_micros(u64::try_from(delay).unwrap_or(0))
    }

    fn target_delay(&self, now: Micros, base: i64) -> i64 {
        let recovery = duration_us(self.recovery_delay(now));
        if recovery == 0 {
            return 0;
        }
        self.jitter_delay(now, base).max(recovery)
    }

    pub(crate) fn release_at(&self, now: Micros, extended_timestamp: i64) -> Option<Micros> {
        let base = self.base(now)?;
        let delay = self.target_delay(now, base).max(self.held);
        if delay == 0 {
            return None;
        }
        let at = timestamp_us(extended_timestamp)
            .saturating_add(base)
            .saturating_add(delay);
        Some(Micros(u64::try_from(at).unwrap_or(0)))
    }

    pub(crate) fn render_at(&self, now: Micros, extended_timestamp: i64) -> Option<Micros> {
        let base = self.base(now)?;
        let delay = self
            .jitter_delay(now, base)
            .max(self.target_delay(now, base))
            .max(self.held);
        let at = timestamp_us(extended_timestamp)
            .saturating_add(base)
            .saturating_add(delay);
        Some(Micros(u64::try_from(at).unwrap_or(0)))
    }

    pub(crate) fn released(&mut self, now: Micros, extended_timestamp: i64) {
        let Some(base) = self.base(now) else {
            return;
        };
        let target = self.target_delay(now, base);
        let elapsed = self.last_released.map_or(0, |last| {
            timestamp_us(extended_timestamp.saturating_sub(last))
                .clamp(0, duration_us(RENDER_JITTER_WINDOW))
        });
        self.last_released = Some(extended_timestamp);
        let decay = elapsed.saturating_mul(duration_us(RELEASE_DELAY_DECAY_PER_SECOND)) / 1_000_000;
        let decayed = target.max(self.held.saturating_sub(decay));
        let late = if decayed > 0 {
            i64::try_from(now.0)
                .unwrap_or(i64::MAX)
                .saturating_sub(timestamp_us(extended_timestamp))
                .saturating_sub(base)
                .min(duration_us(RECOVERY_DELAY_MAX))
        } else {
            0
        };
        self.held = if late > decayed.saturating_add(duration_us(RELEASE_LATE_SLACK)) {
            late
        } else {
            decayed
        };
    }
}
