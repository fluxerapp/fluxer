// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::capture::events::CaptureCondition;
use std::time::Duration;

pub const FRAME_STALL_AFTER: Duration = Duration::from_secs(2);
pub const FRAME_STALL_POLL: Duration = Duration::from_millis(250);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct StallProbe {
    pub fullscreen_exclusive: bool,
    pub window_minimized: bool,
}

impl StallProbe {
    const fn condition(self) -> Option<CaptureCondition> {
        if self.window_minimized {
            return Some(CaptureCondition::WindowMinimized);
        }
        if self.fullscreen_exclusive {
            return Some(CaptureCondition::FullscreenExclusiveStall);
        }
        None
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ForegroundMode {
    D3dFullScreen,
    FullScreen,
    Presentation,
    Windowed,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ForegroundProbe {
    pub mode: ForegroundMode,
    pub on_target_monitor: bool,
}

impl ForegroundProbe {
    pub const fn fullscreen_exclusive(self) -> bool {
        matches!(self.mode, ForegroundMode::D3dFullScreen) && self.on_target_monitor
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StallTransition {
    Entered(CaptureCondition),
    Cleared,
}

#[derive(Debug)]
pub struct FrameStallDetector {
    threshold_us: u64,
    sequence: u64,
    progress_us: u64,
    reported: Option<CaptureCondition>,
}

impl FrameStallDetector {
    pub fn new(now_us: u64, sequence: u64) -> Self {
        let threshold_us = u64::try_from(FRAME_STALL_AFTER.as_micros()).unwrap_or(u64::MAX);
        assert!(threshold_us > 0);
        Self {
            threshold_us,
            sequence,
            progress_us: now_us,
            reported: None,
        }
    }

    pub fn reported(&self) -> Option<CaptureCondition> {
        self.reported
    }

    pub fn report_at_start(&mut self, condition: CaptureCondition) -> StallTransition {
        assert!(self.reported.is_none());
        self.reported = Some(condition);
        StallTransition::Entered(condition)
    }

    pub fn observe(
        &mut self,
        now_us: u64,
        sequence: u64,
        probe: impl FnOnce() -> StallProbe,
    ) -> Option<StallTransition> {
        if sequence != self.sequence {
            assert!(sequence > self.sequence);
            self.sequence = sequence;
            self.progress_us = now_us;
            return self.reported.take().map(|_| StallTransition::Cleared);
        }
        if now_us.saturating_sub(self.progress_us) < self.threshold_us {
            return None;
        }
        let condition = probe().condition();
        if condition == self.reported {
            return None;
        }
        self.reported = condition;
        Some(condition.map_or(StallTransition::Cleared, StallTransition::Entered))
    }
}
