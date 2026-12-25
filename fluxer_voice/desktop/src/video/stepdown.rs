// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_client_core::DegradationPreference;
use fluxer_voice_client_core::limits::{
    DEGRADE_BITS_PER_PIXEL_MILLI, RESTORE_BITS_PER_PIXEL_MILLI, VideoFormat, bits_per_pixel_fits,
};

use super::codec::{next_frame_rate_step, next_resolution_tier};

pub const STEP_DOWN_WINDOW_US: u64 = 2_000_000;
pub const STEP_DOWN_PERCENTILE: usize = 95;
pub const STEP_DOWN_SAMPLES_MAX: usize = 512;
pub const STEP_DOWN_OVERUSED_WINDOWS_MIN: u32 = 5;
pub const STEP_UP_QUICK_DELAY_US: u64 = 10_000_000;
pub const STEP_UP_DELAY_US: u64 = 40_000_000;
pub const STEP_UP_DELAY_MAX_US: u64 = 240_000_000;
pub const BANDWIDTH_WINDOW_US: u64 = 2_000_000;
pub const BANDWIDTH_LIMITED_WINDOWS_MIN: u32 = 2;
const STEP_UP_BACKOFF_FACTOR: u64 = 2;
const STEP_DOWNS_BEFORE_BACKOFF: u32 = 4;
const STEP_UP_HEADROOM_NUMERATOR: u128 = 4;
const STEP_UP_HEADROOM_DENOMINATOR: u128 = 5;
const LOWERINGS_MAX: usize = 16;
const JUDGED_SHARE_NUMERATOR: u64 = 1;
const JUDGED_SHARE_DENOMINATOR: u64 = 2;
const MICROS_PER_SECOND: u64 = 1_000_000;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct EncodeFormat {
    pub width: u32,
    pub height: u32,
    pub frame_rate: u32,
}

impl EncodeFormat {
    pub fn frame_interval_us(self) -> u64 {
        assert!(self.frame_rate > 0);
        MICROS_PER_SECOND / u64::from(self.frame_rate)
    }

    fn pixels(self) -> u128 {
        u128::from(self.width) * u128::from(self.height)
    }

    fn fits(self, bps: u32, milli: u64) -> bool {
        bits_per_pixel_fits(
            VideoFormat {
                width: self.width,
                height: self.height,
                framerate: self.frame_rate,
            },
            bps,
            milli,
        )
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StepDownAction {
    FrameRate(u32),
    Resolution { width: u32, height: u32 },
}

impl StepDownAction {
    pub fn apply(self, format: EncodeFormat) -> EncodeFormat {
        match self {
            Self::FrameRate(frame_rate) => EncodeFormat {
                frame_rate,
                ..format
            },
            Self::Resolution { width, height } => EncodeFormat {
                width,
                height,
                ..format
            },
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Adaptation {
    Lowered(EncodeFormat),
    Raised {
        format: EncodeFormat,
        restored: bool,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Next {
    FrameRate,
    Resolution,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Cause {
    EncodeLoad,
    Bandwidth,
}

#[derive(Debug, Clone, Copy)]
struct Lowering {
    from: EncodeFormat,
    action: StepDownAction,
    cause: Cause,
}

#[derive(Debug, Clone, Copy, Default)]
struct BandwidthWindow {
    start_us: Option<u64>,
    target_max_bps: u32,
    target_bps: Option<u32>,
    limited_windows: u32,
    steady_since_us: Option<u64>,
}

#[derive(Debug, Clone, Copy)]
struct RampUp {
    last_lowered_us: Option<u64>,
    last_raised_us: Option<u64>,
    delay_us: u64,
    quick: bool,
    lowerings: u32,
    steady_since_us: Option<u64>,
}

impl RampUp {
    const fn new() -> Self {
        Self {
            last_lowered_us: None,
            last_raised_us: None,
            delay_us: STEP_UP_DELAY_US,
            quick: false,
            lowerings: 0,
            steady_since_us: None,
        }
    }

    fn delay_us(&self) -> u64 {
        if self.quick || self.last_raised_us.is_none() {
            STEP_UP_QUICK_DELAY_US
        } else {
            self.delay_us
        }
    }

    fn lowered(&mut self, now_us: u64) {
        if let Some(raised) = self.last_raised_us
            && self.last_lowered_us.is_none_or(|lowered| raised > lowered)
        {
            self.delay_us = if now_us.saturating_sub(raised) < STEP_UP_DELAY_US
                || self.lowerings > STEP_DOWNS_BEFORE_BACKOFF
            {
                (self.delay_us * STEP_UP_BACKOFF_FACTOR).min(STEP_UP_DELAY_MAX_US)
            } else {
                STEP_UP_DELAY_US
            };
        }
        self.last_lowered_us = Some(now_us);
        self.quick = false;
        self.lowerings += 1;
        self.steady_since_us = None;
    }

    fn raised(&mut self, now_us: u64) {
        self.last_raised_us = Some(now_us);
        self.quick = true;
        self.steady_since_us = None;
    }
}

pub const PRESSURE_STEP_UP_HOLD_US: u64 = 10_000_000;
pub const PRESSURE_STEPS_MAX: u8 = 2;
const PRESSURE_FRAME_RATES: [u32; 3] = [120, 60, 30];

pub fn pressure_frame_rate(frame_rate: u32, steps: u8) -> u32 {
    let mut capped = frame_rate;
    for _ in 0..steps {
        let Some(lower) = PRESSURE_FRAME_RATES
            .iter()
            .copied()
            .find(|candidate| *candidate < capped)
        else {
            break;
        };
        capped = lower;
    }
    capped
}

#[derive(Debug, Default)]
pub struct PressureStepDown {
    target: u8,
    steps: u8,
    lower_since_us: Option<u64>,
}

impl PressureStepDown {
    pub fn steps(&self) -> u8 {
        self.steps
    }

    pub fn observe(&mut self, target: u8, now_us: u64) -> bool {
        self.target = target.min(PRESSURE_STEPS_MAX);
        if self.target > self.steps {
            self.steps = self.target;
            self.lower_since_us = None;
            return true;
        }
        if self.target == self.steps {
            self.lower_since_us = None;
            return false;
        }
        let Some(since) = self.lower_since_us else {
            self.lower_since_us = Some(now_us);
            return false;
        };
        if now_us.saturating_sub(since) < PRESSURE_STEP_UP_HOLD_US {
            return false;
        }
        self.steps -= 1;
        self.lower_since_us = (self.steps > self.target).then_some(now_us);
        true
    }
}

pub struct StepDown {
    window_start_us: Option<u64>,
    samples: Vec<u64>,
    overused_windows: u32,
    next: Next,
    lowerings: Vec<Lowering>,
    ramp: RampUp,
    preference: DegradationPreference,
    bandwidth: BandwidthWindow,
}

impl Default for StepDown {
    fn default() -> Self {
        Self::new()
    }
}

impl StepDown {
    pub fn new() -> Self {
        Self {
            window_start_us: None,
            samples: Vec::with_capacity(STEP_DOWN_SAMPLES_MAX),
            overused_windows: 0,
            next: Next::FrameRate,
            lowerings: Vec::with_capacity(LOWERINGS_MAX),
            ramp: RampUp::new(),
            preference: DegradationPreference::Balanced,
            bandwidth: BandwidthWindow::default(),
        }
    }

    pub fn reset(&mut self) {
        self.window_start_us = None;
        self.samples.clear();
        self.overused_windows = 0;
        self.next = Next::FrameRate;
        self.lowerings.clear();
        self.ramp = RampUp::new();
        self.bandwidth = BandwidthWindow::default();
    }

    pub fn set_preference(&mut self, preference: DegradationPreference) {
        self.preference = preference;
    }

    pub fn preference(&self) -> DegradationPreference {
        self.preference
    }

    pub fn record_bandwidth(
        &mut self,
        now_us: u64,
        target_bps: u32,
        format: EncodeFormat,
    ) -> Option<Adaptation> {
        assert!(format.frame_rate > 0);
        let window = &mut self.bandwidth;
        window.target_bps = Some(target_bps);
        let start = *window.start_us.get_or_insert(now_us);
        window.target_max_bps = window.target_max_bps.max(target_bps);
        if now_us.saturating_sub(start) < BANDWIDTH_WINDOW_US {
            return None;
        }
        let passed_bps = std::mem::take(&mut window.target_max_bps);
        window.start_us = Some(now_us);
        if !format.fits(passed_bps, DEGRADE_BITS_PER_PIXEL_MILLI) {
            window.steady_since_us = None;
            window.limited_windows += 1;
            if window.limited_windows < BANDWIDTH_LIMITED_WINDOWS_MIN {
                return None;
            }
            window.limited_windows = 0;
            return self.lower(now_us, format, Cause::Bandwidth);
        }
        window.limited_windows = 0;
        let lowering = self.lowerings.last()?;
        if lowering.cause != Cause::Bandwidth
            || !lowering.from.fits(passed_bps, RESTORE_BITS_PER_PIXEL_MILLI)
        {
            self.bandwidth.steady_since_us = None;
            return None;
        }
        let steady_since = *self.bandwidth.steady_since_us.get_or_insert(start);
        if now_us.saturating_sub(steady_since) < self.ramp.delay_us() {
            return None;
        }
        self.bandwidth.steady_since_us = None;
        Some(self.raise(now_us))
    }

    fn bandwidth_fits(&self, format: EncodeFormat) -> bool {
        self.bandwidth
            .target_bps
            .is_none_or(|bps| format.fits(bps, RESTORE_BITS_PER_PIXEL_MILLI))
    }

    pub fn frame_rate_cap(&self) -> Option<u32> {
        self.lowerings
            .iter()
            .rev()
            .find_map(|lowering| match lowering.action {
                StepDownAction::FrameRate(frame_rate) => Some(frame_rate),
                StepDownAction::Resolution { .. } => None,
            })
    }

    pub fn short_edge_cap(&self) -> Option<u32> {
        self.lowerings
            .iter()
            .rev()
            .find_map(|lowering| match lowering.action {
                StepDownAction::Resolution { width, height } => Some(width.min(height)),
                StepDownAction::FrameRate(_) => None,
            })
    }

    pub fn record(
        &mut self,
        now_us: u64,
        encode_us: u64,
        format: EncodeFormat,
    ) -> Option<Adaptation> {
        let start = *self.window_start_us.get_or_insert(now_us);
        if self.samples.len() < STEP_DOWN_SAMPLES_MAX {
            self.samples.push(encode_us);
        }
        if now_us.saturating_sub(start) < STEP_DOWN_WINDOW_US {
            return None;
        }
        let p95 = self.judged_p95(format);
        self.window_start_us = Some(now_us);
        self.samples.clear();
        let p95 = p95?;
        if p95 > format.frame_interval_us() {
            self.ramp.steady_since_us = None;
            self.overused_windows += 1;
            if self.overused_windows < STEP_DOWN_OVERUSED_WINDOWS_MIN {
                return None;
            }
            return self.lower(now_us, format, Cause::EncodeLoad);
        }
        self.overused_windows = 0;
        let from = self.lowerings.last()?.from;
        if !fits_after_raise(p95, format, from) || !self.bandwidth_fits(from) {
            self.ramp.steady_since_us = None;
            return None;
        }
        let steady_since = *self.ramp.steady_since_us.get_or_insert(start);
        if now_us.saturating_sub(steady_since) < self.ramp.delay_us() {
            return None;
        }
        Some(self.raise(now_us))
    }

    fn judged_p95(&mut self, format: EncodeFormat) -> Option<u64> {
        let judged_min =
            u64::from(format.frame_rate) * STEP_DOWN_WINDOW_US * JUDGED_SHARE_NUMERATOR
                / (MICROS_PER_SECOND * JUDGED_SHARE_DENOMINATOR);
        if (self.samples.len() as u64) < judged_min.max(1) {
            return None;
        }
        let rank = (self.samples.len() * STEP_DOWN_PERCENTILE).div_ceil(100) - 1;
        let (_, p95, _) = self.samples.select_nth_unstable(rank);
        Some(*p95)
    }

    fn lower(&mut self, now_us: u64, format: EncodeFormat, cause: Cause) -> Option<Adaptation> {
        let action = self.choose(format)?;
        assert!(self.lowerings.len() < LOWERINGS_MAX);
        self.overused_windows = 0;
        self.ramp.lowered(now_us);
        self.lowerings.push(Lowering {
            from: format,
            action,
            cause,
        });
        self.next = match action {
            StepDownAction::FrameRate(_) => Next::Resolution,
            StepDownAction::Resolution { .. } => Next::FrameRate,
        };
        Some(Adaptation::Lowered(action.apply(format)))
    }

    fn raise(&mut self, now_us: u64) -> Adaptation {
        let lowering = self.lowerings.pop().expect("a lowering is raised");
        self.ramp.raised(now_us);
        self.next = match lowering.action {
            StepDownAction::FrameRate(_) => Next::FrameRate,
            StepDownAction::Resolution { .. } => Next::Resolution,
        };
        Adaptation::Raised {
            format: lowering.from,
            restored: self.lowerings.is_empty(),
        }
    }

    fn choose(&self, format: EncodeFormat) -> Option<StepDownAction> {
        let frame_rate = next_frame_rate_step(format.frame_rate).map(StepDownAction::FrameRate);
        let resolution = next_resolution_tier(format.width, format.height)
            .map(|(width, height)| StepDownAction::Resolution { width, height });
        let frame_rate_first = match self.preference {
            DegradationPreference::MaintainResolution => true,
            DegradationPreference::MaintainFramerate => false,
            DegradationPreference::Balanced => self.next == Next::FrameRate,
        };
        if frame_rate_first {
            frame_rate.or(resolution)
        } else {
            resolution.or(frame_rate)
        }
    }
}

fn fits_after_raise(p95_us: u64, format: EncodeFormat, raised: EncodeFormat) -> bool {
    let predicted = u128::from(p95_us) * raised.pixels() * STEP_UP_HEADROOM_DENOMINATOR;
    let budget = u128::from(raised.frame_interval_us())
        * format.pixels().max(1)
        * STEP_UP_HEADROOM_NUMERATOR;
    predicted <= budget
}
