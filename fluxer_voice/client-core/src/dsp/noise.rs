// SPDX-License-Identifier: AGPL-3.0-or-later

use super::FRAME_SAMPLES;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum NsMode {
    #[default]
    Off,
    Rnnoise,
    DeepFilter,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
#[non_exhaustive]
pub enum NoiseStageError {
    #[error("noise stage returned a non-finite sample")]
    NonFiniteOutput,
    #[error("noise stage returned a non-finite voice probability")]
    NonFiniteVad,
    #[error("noise stage high-pass filter initialization failed")]
    HighPassInitialization,
    #[error("noise stage failed")]
    Failed,
}

pub trait NoiseStage: Send {
    fn process(&mut self, frame: &mut [f32; FRAME_SAMPLES]) -> Result<(), NoiseStageError>;

    fn reset(&mut self);
}

pub const DEEP_FILTER_LOAD_WINDOW_FRAMES: u32 = 300;
pub const DEEP_FILTER_RETRY_FRAMES: u64 = 3_000;
pub const DEEP_FILTER_RETRY_MAX_FRAMES: u64 = 90_000;
pub const DEEP_FILTER_FRAME_BUDGET_US: u64 = 6_000;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum LoadChange {
    Suspended,
    Resumed,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DeepFilterLoad {
    budget_us: u64,
    window_frames: u32,
    window_us: u64,
    clock_frames: u64,
    resume_at: Option<u64>,
    strikes: u32,
}

impl DeepFilterLoad {
    #[must_use]
    pub fn new(budget_us: u64) -> Self {
        assert!(budget_us > 0);
        Self {
            budget_us,
            window_frames: 0,
            window_us: 0,
            clock_frames: 0,
            resume_at: None,
            strikes: 0,
        }
    }

    #[must_use]
    pub fn suspended(&self) -> bool {
        self.resume_at.is_some()
    }

    pub fn observe(&mut self, frames: u32, elapsed_us: u64) -> Option<LoadChange> {
        if self.suspended() || frames == 0 {
            return None;
        }
        self.window_frames = self.window_frames.saturating_add(frames);
        self.window_us = self.window_us.saturating_add(elapsed_us);
        if self.window_frames < DEEP_FILTER_LOAD_WINDOW_FRAMES {
            return None;
        }
        let over = self.window_us > self.budget_us * u64::from(self.window_frames);
        self.window_frames = 0;
        self.window_us = 0;
        if !over {
            self.strikes = 0;
            return None;
        }
        self.trip()
    }

    pub fn trip(&mut self) -> Option<LoadChange> {
        if self.suspended() {
            return None;
        }
        let wait = DEEP_FILTER_RETRY_FRAMES
            .saturating_mul(1 << self.strikes.min(16))
            .min(DEEP_FILTER_RETRY_MAX_FRAMES);
        self.strikes = self.strikes.saturating_add(1);
        self.resume_at = Some(self.clock_frames.saturating_add(wait));
        self.window_frames = 0;
        self.window_us = 0;
        Some(LoadChange::Suspended)
    }

    pub fn tick(&mut self, frames: u32) -> Option<LoadChange> {
        self.clock_frames = self.clock_frames.saturating_add(u64::from(frames));
        match self.resume_at {
            Some(at) if self.clock_frames >= at => {
                self.resume_at = None;
                Some(LoadChange::Resumed)
            }
            _ => None,
        }
    }

    pub fn reset(&mut self) {
        self.window_frames = 0;
        self.window_us = 0;
        self.resume_at = None;
        self.strikes = 0;
    }
}

impl Default for DeepFilterLoad {
    fn default() -> Self {
        Self::new(DEEP_FILTER_FRAME_BUDGET_US)
    }
}
