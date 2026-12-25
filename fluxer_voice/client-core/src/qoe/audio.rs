// SPDX-License-Identifier: AGPL-3.0-or-later

pub const INTERRUPTION_MIN_MICROS: u64 = 150_000;

const MICROS_PER_SECOND: u64 = 1_000_000;

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct AudioPlayoutStats {
    pub emitted_samples: u64,
    pub concealed_samples: u64,
    pub silent_concealed_samples: u64,
    pub concealment_events: u64,
    pub inserted_samples_for_deceleration: u64,
    pub removed_samples_for_acceleration: u64,
    pub interruptions: u64,
    pub interruption_micros: u64,
    pub jitter_buffer_emitted_samples: u64,
    pub jitter_buffer_delay_micros: u64,
    pub jitter_buffer_target_micros: u64,
    pub jitter_buffer_minimum_micros: u64,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct PlayoutDelay {
    pub buffered_micros: u64,
    pub target_micros: u64,
    pub minimum_micros: u64,
}

#[derive(Debug, Clone)]
pub struct AudioPlayoutMeter {
    sample_rate_hz: u64,
    stats: AudioPlayoutStats,
    played_since_start: bool,
    concealing: bool,
    run_voiced: bool,
    run_samples: u64,
}

impl AudioPlayoutMeter {
    #[must_use]
    pub fn new(sample_rate_hz: u32) -> Self {
        assert!(sample_rate_hz > 0);
        Self {
            sample_rate_hz: u64::from(sample_rate_hz),
            stats: AudioPlayoutStats::default(),
            played_since_start: false,
            concealing: false,
            run_voiced: false,
            run_samples: 0,
        }
    }

    #[must_use]
    pub fn stats(&self) -> AudioPlayoutStats {
        self.stats
    }

    pub fn played(&mut self, samples: u32, delay: PlayoutDelay) {
        if samples == 0 {
            return;
        }
        if self.concealing {
            self.end_run();
        }
        self.played_since_start = true;
        self.emit(samples, delay);
    }

    pub fn concealed(&mut self, samples: u32, silent: bool, delay: PlayoutDelay) {
        if samples == 0 {
            return;
        }
        if !self.concealing {
            self.concealing = true;
            self.run_voiced = false;
            self.run_samples = 0;
        }
        if !silent && !self.run_voiced {
            self.run_voiced = true;
            if self.played_since_start {
                self.stats.concealment_events += 1;
            }
        }
        let samples_u64 = u64::from(samples);
        self.run_samples += samples_u64;
        self.stats.concealed_samples += samples_u64;
        if silent {
            self.stats.silent_concealed_samples += samples_u64;
        }
        self.emit(samples, delay);
    }

    pub fn comfort_noise(&mut self, samples: u32, delay: PlayoutDelay) {
        if samples == 0 {
            return;
        }
        if self.concealing {
            self.end_run();
        }
        let samples_u64 = u64::from(samples);
        self.stats.concealed_samples += samples_u64;
        self.stats.silent_concealed_samples += samples_u64;
        self.emit(samples, delay);
    }

    pub fn filled(&mut self, samples: u64) {
        self.stats.emitted_samples += samples;
        self.stats.concealed_samples += samples;
    }

    pub fn accelerated(&mut self, samples: u32) {
        self.stats.removed_samples_for_acceleration += u64::from(samples);
    }

    pub fn decelerated(&mut self, samples: u32) {
        self.stats.inserted_samples_for_deceleration += u64::from(samples);
    }

    pub fn stopped(&mut self) {
        self.concealing = false;
        self.run_voiced = false;
        self.run_samples = 0;
        self.played_since_start = false;
    }

    fn end_run(&mut self) {
        self.concealing = false;
        let voiced = core::mem::replace(&mut self.run_voiced, false);
        let micros = self.run_samples * MICROS_PER_SECOND / self.sample_rate_hz;
        self.run_samples = 0;
        if voiced && self.played_since_start && micros >= INTERRUPTION_MIN_MICROS {
            self.stats.interruptions += 1;
            self.stats.interruption_micros += micros;
        }
    }

    fn emit(&mut self, samples: u32, delay: PlayoutDelay) {
        let samples = u64::from(samples);
        let stats = &mut self.stats;
        stats.emitted_samples += samples;
        stats.jitter_buffer_emitted_samples += samples;
        stats.jitter_buffer_delay_micros = stats
            .jitter_buffer_delay_micros
            .saturating_add(delay.buffered_micros.saturating_mul(samples));
        stats.jitter_buffer_target_micros = stats
            .jitter_buffer_target_micros
            .saturating_add(delay.target_micros.saturating_mul(samples));
        stats.jitter_buffer_minimum_micros = stats
            .jitter_buffer_minimum_micros
            .saturating_add(delay.minimum_micros.saturating_mul(samples));
    }
}
