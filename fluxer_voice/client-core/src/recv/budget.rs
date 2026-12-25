// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use fluxer_voice_protocol::media_contract::ACTIVE_VIDEO_DECODERS_MAX;
use fluxer_voice_protocol::qos::VOICE_MEDIA_RECEIVE_BUDGET_PIXELS_PER_VIDEO_MIN;
pub use fluxer_voice_protocol::qos::{CpuPressure, MediaReceiveBudget};

use crate::clock::Micros;

pub const RECEIVE_BUDGET_WINDOW: Duration = Duration::from_secs(1);

pub const RECEIVE_BUDGET_RAMP_UP_DELAY: Duration = Duration::from_secs(10);

pub const RECEIVE_BUDGET_RAMP_UP_DELAY_MAX: Duration = Duration::from_secs(240);

pub const RECEIVE_BUDGET_LIVE_VIDEOS_MAX: u32 = ACTIVE_VIDEO_DECODERS_MAX as u32;

pub const RECEIVE_BUDGET_LIVE_VIDEOS_START: u32 = 25;

pub const RECEIVE_BUDGET_PIXELS_PER_VIDEO_START: u64 = 1_280 * 720 * 30;

pub const RECEIVE_BUDGET_PIXELS_PER_VIDEO_MIN: u64 =
    VOICE_MEDIA_RECEIVE_BUDGET_PIXELS_PER_VIDEO_MIN;

pub const RECEIVE_BUDGET_PIXELS_PER_SECOND_MAX: u64 =
    RECEIVE_BUDGET_LIVE_VIDEOS_MAX as u64 * 3_840 * 2_160 * 60;

pub const RECEIVE_BUDGET_LOWEST_LAYER_BPS: u64 = 150_000;

pub const RECEIVE_BUDGET_DROPS_PER_MILLE_MAX: u64 = 20;

pub const RECEIVE_BUDGET_DECREASE_PERCENT: u64 = 75;

pub const RECEIVE_BUDGET_PIXELS_BOUND_PERCENT: u64 = 75;

pub const RECEIVE_BUDGET_PIXELS_UNSPENT_MAX: u64 = RECEIVE_BUDGET_PIXELS_PER_VIDEO_START;

pub const RECEIVE_BUDGET_PIXELS_STEP_MIN: u64 = 3 * RECEIVE_BUDGET_PIXELS_PER_VIDEO_MIN;

pub const RECEIVE_BUDGET_PRESSURED_RAMP_UP_FACTOR: u32 = 2;

const SOFTWARE_USAGE_HIGH_PERCENT: u64 = 85;
const SOFTWARE_USAGE_LOW_PERCENT: u64 = 42;
const HARDWARE_USAGE_HIGH_PERCENT: u64 = 200;
const HARDWARE_USAGE_LOW_PERCENT: u64 = 150;

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct DecodeSample {
    pub frames: u64,
    pub pixels: u64,
    pub dropped: u64,
    pub decode_time: Duration,
    pub timed_frames: u64,
    pub hardware: bool,
}

impl DecodeSample {
    pub(crate) fn decoded(&mut self, width: u32, height: u32, timing: DecodeTiming) {
        self.frames = self.frames.saturating_add(1);
        self.pixels = self
            .pixels
            .saturating_add(u64::from(width) * u64::from(height));
        if !timing.decode_time.is_zero() {
            self.decode_time = self.decode_time.saturating_add(timing.decode_time);
            self.timed_frames = self.timed_frames.saturating_add(1);
        }
        self.hardware = timing.hardware;
    }

    pub(crate) fn dropped(&mut self, frames: u32) {
        self.dropped = self.dropped.saturating_add(u64::from(frames));
    }

    fn usage_percent(&self, window: Duration) -> Option<u64> {
        if self.timed_frames == 0 || self.frames == 0 || window.is_zero() {
            return None;
        }
        let mean = self.decode_time.as_micros() / u128::from(self.timed_frames);
        let interval = window.as_micros() / u128::from(self.frames);
        (interval > 0).then(|| u64::try_from(mean * 100 / interval).unwrap_or(u64::MAX))
    }

    fn overused(&self, window: Duration) -> bool {
        let high = if self.hardware {
            HARDWARE_USAGE_HIGH_PERCENT
        } else {
            SOFTWARE_USAGE_HIGH_PERCENT
        };
        self.usage_percent(window).is_some_and(|usage| usage > high)
    }

    fn underused(&self, window: Duration) -> bool {
        let low = if self.hardware {
            HARDWARE_USAGE_LOW_PERCENT
        } else {
            SOFTWARE_USAGE_LOW_PERCENT
        };
        self.usage_percent(window).is_none_or(|usage| usage < low)
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct DecodeTiming {
    pub decode_time: Duration,
    pub hardware: bool,
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct BudgetWindow {
    pub streams: Vec<DecodeSample>,
    pub length: Duration,
    pub limited: bool,
    pub published: u32,
}

impl BudgetWindow {
    fn live(&self) -> u32 {
        let live = self
            .streams
            .iter()
            .filter(|stream| stream.frames > 0)
            .count();
        u32::try_from(live).unwrap_or(u32::MAX)
    }

    fn pixels_per_second(&self) -> u64 {
        if self.length.is_zero() {
            return 0;
        }
        let pixels: u128 = self
            .streams
            .iter()
            .map(|stream| u128::from(stream.pixels))
            .sum();
        u64::try_from(pixels * 1_000_000 / self.length.as_micros()).unwrap_or(u64::MAX)
    }

    fn kept_up_at_floor(&self, held: u32, measured: u64) -> bool {
        let floor = floor_pixels(held);
        let percent = RECEIVE_BUDGET_DECREASE_PERCENT;
        let required = self
            .length
            .as_micros()
            .saturating_mul(u128::from(30 * percent));
        self.live() == held
            && held > 1
            && !self.length.is_zero()
            && measured.saturating_mul(percent) <= floor.saturating_mul(100)
            && self.streams.iter().all(|stream| {
                (stream.frames == 0 && stream.dropped == 0)
                    || (stream.pixels > 0
                        && u128::from(stream.frames) * 100_000_000 >= required
                        && stream.usage_percent(self.length).is_some()
                        && !stream.overused(self.length)
                        && stream.frames.saturating_mul(100)
                            >= stream
                                .frames
                                .saturating_add(stream.dropped)
                                .saturating_mul(percent))
            })
    }

    fn drops_overused(&self) -> bool {
        let frames: u64 = self.streams.iter().map(|stream| stream.frames).sum();
        let dropped: u64 = self.streams.iter().map(|stream| stream.dropped).sum();
        dropped > 1
            && dropped.saturating_mul(1_000)
                > frames
                    .saturating_add(dropped)
                    .saturating_mul(RECEIVE_BUDGET_DROPS_PER_MILLE_MAX)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Load {
    Overused,
    Normal,
    Underused,
}

#[derive(Debug, Clone, Copy)]
struct FloorWindow {
    at: Micros,
    held: u32,
    steady: u8,
}

impl FloorWindow {
    fn recent(self, now: Micros, held: u32) -> bool {
        self.held == held
            && now
                .checked_duration_since(self.at)
                .is_some_and(|elapsed| elapsed < RECEIVE_BUDGET_WINDOW * 2)
    }

    fn can_settle(self) -> bool {
        self.steady == 0 || self.steady >= 3
    }
}

#[derive(Debug, Clone)]
pub struct ReceiveBudgetEstimator {
    live_videos: u32,
    pixels_per_second: u64,
    pressure: CpuPressure,
    downlink_bps: Option<u64>,
    stable_since: Option<Micros>,
    ramp_up_delay: Duration,
    last_increase: Option<Micros>,
    last_pixels_per_second: u64,
    floor_window: Option<FloorWindow>,
}

impl Default for ReceiveBudgetEstimator {
    fn default() -> Self {
        Self::new()
    }
}

impl ReceiveBudgetEstimator {
    pub fn new() -> Self {
        Self {
            live_videos: RECEIVE_BUDGET_LIVE_VIDEOS_START,
            pixels_per_second: u64::from(RECEIVE_BUDGET_LIVE_VIDEOS_START)
                * RECEIVE_BUDGET_PIXELS_PER_VIDEO_START,
            pressure: CpuPressure::Nominal,
            downlink_bps: None,
            stable_since: None,
            ramp_up_delay: RECEIVE_BUDGET_RAMP_UP_DELAY,
            last_increase: None,
            last_pixels_per_second: 0,
            floor_window: None,
        }
    }

    pub fn budget(&self) -> MediaReceiveBudget {
        let funded = self.downlink_bps.map_or(u32::MAX, |bps| {
            u32::try_from(bps / RECEIVE_BUDGET_LOWEST_LAYER_BPS)
                .unwrap_or(u32::MAX)
                .max(1)
        });
        let max_live_videos = self.live_videos.min(funded);
        assert!((1..=RECEIVE_BUDGET_LIVE_VIDEOS_MAX).contains(&max_live_videos));
        MediaReceiveBudget {
            max_live_videos,
            max_decoded_pixels_per_second: self.pixels_per_second,
            cpu_pressure: self.pressure,
        }
    }

    pub fn set_downlink_estimate(&mut self, bps: Option<u64>) {
        self.downlink_bps = bps;
    }

    pub fn set_cpu_pressure(&mut self, pressure: CpuPressure, now: Micros) {
        let rising = pressure > self.pressure;
        self.pressure = pressure;
        if pressure < CpuPressure::Serious || !rising {
            return;
        }
        self.floor_window = None;
        if self.last_pixels_per_second > 0 {
            self.pixels_per_second = self
                .pixels_per_second
                .min(self.last_pixels_per_second)
                .max(floor_pixels(self.live_videos));
        }
        self.back_off(now);
    }

    pub fn set_published(&mut self, published: u32) {
        self.fund(published);
    }

    pub fn sample(&mut self, window: &BudgetWindow, now: Micros) -> bool {
        let before = self.budget();
        let live = window.live();
        let measured = window.pixels_per_second();
        self.fund(live.max(window.published));
        let held = self.live_videos.min(live.max(window.published).max(1));
        let floor = floor_pixels(held);
        let above = self.layer_pixels() > floor;
        let previous = self
            .floor_window
            .take()
            .filter(|last| last.recent(now, held));
        let load = self.load(window);
        let kept_up = !above && window.kept_up_at_floor(held, measured);
        if kept_up && load == Load::Underused && window.streams.iter().all(|s| s.dropped == 0) {
            self.floor_window = Some(FloorWindow {
                at: now,
                held,
                steady: previous.map_or(1, |last| last.steady.saturating_add(1)),
            });
        }
        match load {
            Load::Overused => {
                if kept_up && previous.is_some_and(FloorWindow::can_settle) {
                    self.pixels_per_second = floor;
                    self.back_off(now);
                } else {
                    self.decrease(held, measured, now);
                    if above && self.layer_pixels() <= floor {
                        self.floor_window = Some(FloorWindow {
                            at: now,
                            held,
                            steady: 0,
                        });
                    }
                }
            }
            Load::Normal => self.stable_since = None,
            Load::Underused => {
                let since = *self.stable_since.get_or_insert(now);
                let stable = now
                    .checked_duration_since(since)
                    .is_some_and(|stable| stable >= self.stable_delay());
                let applied = self.applied_pixels(held);
                let layers_held = measured.saturating_mul(100)
                    >= applied.saturating_mul(RECEIVE_BUDGET_PIXELS_BOUND_PERCENT)
                    || applied.saturating_sub(measured) < RECEIVE_BUDGET_PIXELS_UNSPENT_MAX;
                if stable && window.limited {
                    self.increase(now);
                } else if stable && layers_held {
                    self.increase_pixels(held, now);
                }
            }
        }
        self.last_pixels_per_second = measured;
        before != self.budget()
    }

    fn load(&self, window: &BudgetWindow) -> Load {
        if window.drops_overused()
            || window
                .streams
                .iter()
                .any(|stream| stream.overused(window.length))
        {
            return Load::Overused;
        }
        let quiet = window
            .streams
            .iter()
            .all(|stream| stream.underused(window.length));
        if quiet { Load::Underused } else { Load::Normal }
    }

    fn fund(&mut self, published: u32) {
        let funded = self.live_videos.min(published);
        self.pixels_per_second = self.pixels_per_second.max(floor_pixels(funded));
    }

    fn layer_pixels(&self) -> u64 {
        self.budget().layer_pixels_per_second()
    }

    fn applied_pixels(&self, held: u32) -> u64 {
        self.layer_pixels().max(floor_pixels(held))
    }

    fn set_layer_pixels(&mut self, layer_pixels: u64) {
        self.pixels_per_second =
            MediaReceiveBudget::decoded_pixels_for_layers(layer_pixels, self.pressure)
                .min(RECEIVE_BUDGET_PIXELS_PER_SECOND_MAX);
    }

    fn decrease(&mut self, held: u32, measured: u64, now: Micros) {
        let floor = floor_pixels(held);
        if self.layer_pixels() > floor || held == 1 {
            let applied = self.applied_pixels(held);
            let decoded = if measured > 0 {
                applied.min(measured)
            } else {
                applied
            };
            let before = self.pixels_per_second;
            self.set_layer_pixels(decoded * RECEIVE_BUDGET_DECREASE_PERCENT / 100);
            self.pixels_per_second = self.pixels_per_second.max(floor).min(before);
            self.back_off(now);
            return;
        }
        let stepped = u64::from(held) * RECEIVE_BUDGET_DECREASE_PERCENT / 100;
        self.live_videos = u32::try_from(stepped).unwrap_or(u32::MAX).max(1);
        self.pixels_per_second = floor_pixels(self.live_videos);
        self.back_off(now);
    }

    fn stable_delay(&self) -> Duration {
        if self.pressure >= CpuPressure::Serious {
            self.ramp_up_delay * RECEIVE_BUDGET_PRESSURED_RAMP_UP_FACTOR
        } else {
            self.ramp_up_delay
        }
    }

    fn back_off(&mut self, now: Micros) {
        let after_increase = self.last_increase.is_some_and(|at| {
            now.checked_duration_since(at)
                .is_none_or(|since| since < self.stable_delay())
        });
        self.ramp_up_delay = if after_increase {
            (self.ramp_up_delay * 2).min(RECEIVE_BUDGET_RAMP_UP_DELAY_MAX)
        } else {
            RECEIVE_BUDGET_RAMP_UP_DELAY
        };
        self.last_increase = None;
        self.stable_since = None;
    }

    fn increase(&mut self, now: Micros) {
        let per_video = (self.pixels_per_second / u64::from(self.live_videos))
            .max(RECEIVE_BUDGET_PIXELS_PER_VIDEO_MIN);
        self.live_videos = (self.live_videos + 1).min(RECEIVE_BUDGET_LIVE_VIDEOS_MAX);
        self.pixels_per_second = self
            .pixels_per_second
            .saturating_add(per_video)
            .min(RECEIVE_BUDGET_PIXELS_PER_SECOND_MAX);
        self.last_increase = Some(now);
        self.stable_since = Some(now);
    }

    fn increase_pixels(&mut self, held: u32, now: Micros) {
        let before = self.pixels_per_second;
        let applied = self.applied_pixels(held);
        self.set_layer_pixels(
            (applied.saturating_mul(100) / RECEIVE_BUDGET_DECREASE_PERCENT)
                .max(applied.saturating_add(RECEIVE_BUDGET_PIXELS_STEP_MIN)),
        );
        self.pixels_per_second = self.pixels_per_second.max(before);
        self.last_increase = Some(now);
        self.stable_since = Some(now);
    }
}

fn floor_pixels(live_videos: u32) -> u64 {
    u64::from(live_videos) * RECEIVE_BUDGET_PIXELS_PER_VIDEO_MIN
}
