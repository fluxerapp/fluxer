// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicU32, Ordering};

use crate::audio::io::convert::CHANNELS_MAX;

pub(crate) const DOWNMIX_ACTIVITY_FLOOR_DBFS: f32 = -60.0;
pub(crate) const DOWNMIX_ACTIVITY_WINDOW_MS: u32 = 500;
pub(crate) const DOWNMIX_GAIN_RAMP_MS: u32 = 100;

const DOWNMIX_ACTIVITY_HYSTERESIS_DB: f32 = 6.0;
const DOWNMIX_NORMALISE_UNITY_Q12: u32 = 4_096;

const _: () = assert!(DOWNMIX_ACTIVITY_FLOOR_DBFS < 0.0);
const _: () = assert!(DOWNMIX_ACTIVITY_WINDOW_MS > 0);
const _: () = assert!(DOWNMIX_GAIN_RAMP_MS > 0);
const _: () = assert!(DOWNMIX_ACTIVITY_HYSTERESIS_DB > 0.0);

pub(crate) struct DownmixPolicy {
    channels: usize,
    activity_window_frames: f64,
    gain_ramp_frames: f64,
    enter_threshold: f64,
    leave_threshold: f64,
    energy: [f64; CHANNELS_MAX as usize],
    active: [bool; CHANNELS_MAX as usize],
    normalise_q12: f32,
    metrics: Arc<DownmixMetrics>,
}

pub(crate) struct DownmixMetrics {
    active_channels: AtomicU32,
    normalise_q12: AtomicU32,
}

impl DownmixMetrics {
    pub(crate) fn new(channels: u16) -> Arc<Self> {
        assert!((1..=CHANNELS_MAX).contains(&channels));
        Arc::new(Self {
            active_channels: AtomicU32::new(u32::from(channels)),
            normalise_q12: AtomicU32::new(DOWNMIX_NORMALISE_UNITY_Q12 / u32::from(channels)),
        })
    }

    pub(crate) fn active_channels(&self) -> u32 {
        self.active_channels.load(Ordering::Relaxed)
    }

    pub(crate) fn normalise_q12(&self) -> u32 {
        self.normalise_q12.load(Ordering::Relaxed)
    }
}

impl DownmixPolicy {
    pub(crate) fn new(channels: u16, sample_rate_hz: u32, metrics: Arc<DownmixMetrics>) -> Self {
        assert!((1..=CHANNELS_MAX).contains(&channels));
        assert!(sample_rate_hz > 0);
        let activity_window_frames =
            f64::from(sample_rate_hz) * f64::from(DOWNMIX_ACTIVITY_WINDOW_MS) / 1_000.0;
        let gain_ramp_frames =
            f64::from(sample_rate_hz) * f64::from(DOWNMIX_GAIN_RAMP_MS) / 1_000.0;
        let enter_threshold = 10.0f64.powf(f64::from(DOWNMIX_ACTIVITY_FLOOR_DBFS) / 10.0);
        let leave_threshold = 10.0f64
            .powf(f64::from(DOWNMIX_ACTIVITY_FLOOR_DBFS - DOWNMIX_ACTIVITY_HYSTERESIS_DB) / 10.0);
        assert!(activity_window_frames > 0.0);
        assert!(gain_ramp_frames > 0.0);
        assert!(enter_threshold > 0.0);
        assert!(leave_threshold > 0.0);
        assert!(leave_threshold < enter_threshold);
        Self {
            channels: usize::from(channels),
            activity_window_frames,
            gain_ramp_frames,
            enter_threshold,
            leave_threshold,
            energy: [0.0; CHANNELS_MAX as usize],
            active: [false; CHANNELS_MAX as usize],
            normalise_q12: DOWNMIX_NORMALISE_UNITY_Q12 as f32 / f32::from(channels),
            metrics,
        }
    }

    pub(crate) fn observe_i16(&mut self, interleaved: &[i16]) -> u32 {
        assert!(interleaved.len().is_multiple_of(self.channels));
        let mut energy_sums = [0.0; CHANNELS_MAX as usize];
        for frame in interleaved.chunks_exact(self.channels) {
            for (channel, sample) in frame.iter().enumerate() {
                let normalised = f64::from(*sample) / 32_768.0;
                energy_sums[channel] += normalised * normalised;
            }
        }
        self.finish_observation(energy_sums, interleaved.len() / self.channels)
    }

    pub(crate) fn observe_f32(&mut self, interleaved: &[f32]) -> u32 {
        assert!(interleaved.len().is_multiple_of(self.channels));
        let mut energy_sums = [0.0; CHANNELS_MAX as usize];
        for frame in interleaved.chunks_exact(self.channels) {
            for (channel, sample) in frame.iter().enumerate() {
                let finite = if sample.is_finite() { *sample } else { 0.0 };
                let normalised = f64::from(finite.clamp(-1.0, 1.0));
                energy_sums[channel] += normalised * normalised;
            }
        }
        self.finish_observation(energy_sums, interleaved.len() / self.channels)
    }

    fn finish_observation(
        &mut self,
        energy_sums: [f64; CHANNELS_MAX as usize],
        frames: usize,
    ) -> u32 {
        if frames == 0 {
            return self.metrics.normalise_q12();
        }
        let history_weight = (-(frames as f64) / self.activity_window_frames).exp();
        let mut active_channels = 0u32;
        for (channel, energy_sum) in energy_sums.iter().enumerate().take(self.channels) {
            let observed = *energy_sum / frames as f64;
            self.energy[channel] =
                self.energy[channel] * history_weight + observed * (1.0 - history_weight);
            self.active[channel] = if self.active[channel] {
                self.energy[channel] >= self.leave_threshold
            } else {
                self.energy[channel] >= self.enter_threshold
            };
            active_channels = active_channels.saturating_add(u32::from(self.active[channel]));
        }
        active_channels = active_channels.max(1);
        let target_q12 = DOWNMIX_NORMALISE_UNITY_Q12 as f32 / active_channels as f32;
        let ramp = ((frames as f64) / self.gain_ramp_frames).clamp(0.0, 1.0) as f32;
        self.normalise_q12 += (target_q12 - self.normalise_q12) * ramp;
        let normalise_q12 = self
            .normalise_q12
            .round()
            .clamp(1.0, DOWNMIX_NORMALISE_UNITY_Q12 as f32) as u32;
        self.metrics
            .active_channels
            .store(active_channels, Ordering::Relaxed);
        self.metrics
            .normalise_q12
            .store(normalise_q12, Ordering::Relaxed);
        normalise_q12
    }
}
