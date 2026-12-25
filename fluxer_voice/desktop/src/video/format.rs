// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

pub const MAX_SCREEN_FRAME_RATE: u32 = fluxer_voice_client_core::send::SCREEN_FRAMERATE_MAX;
pub const MAX_CAMERA_FRAME_RATE: u32 = fluxer_voice_client_core::send::CAMERA_FRAMERATE_MAX;
pub const SCREEN_FRAME_RATE_DEFAULT: u32 = 30;
pub const SCREEN_SHARE_MAX_PIXELS: u32 = 3840 * 2160;
pub const SCREEN_SHARE_MAX_EDGE: u32 = 5120;
pub const SCREEN_SHARE_PRESET_MAX_WIDTH: u32 = 3840;
pub const SCREEN_SHARE_PRESET_MAX_HEIGHT: u32 = 2160;
pub const MAX_FRAME_WIDTH: u32 = SCREEN_SHARE_MAX_EDGE;
pub const MAX_FRAME_HEIGHT: u32 = SCREEN_SHARE_MAX_EDGE;
pub const MAX_ENCODED_ACCESS_UNIT_BYTES: usize = 16 * 1024 * 1024;

pub mod core_video {
    const fn fourcc(bytes: [u8; 4]) -> u32 {
        u32::from_be_bytes(bytes)
    }

    pub const CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE: u32 = fourcc(*b"420v");
    pub const CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE: u32 = fourcc(*b"420f");
}

const NANOSECONDS_PER_SECOND: u64 = 1_000_000_000;
const SOURCE_UPDATE_INTERVAL_DIVISOR: u32 = 4;
const PACER_RESYNC_INTERVALS: u64 = 2;
const PACER_SOURCE_SMOOTHING: u64 = 8;
const MIN_EVEN_DIMENSION: u32 = 2;

pub const fn clamp_screen_frame_rate(frame_rate: u32) -> u32 {
    if frame_rate == 0 {
        return SCREEN_FRAME_RATE_DEFAULT;
    }
    if frame_rate > MAX_SCREEN_FRAME_RATE {
        return MAX_SCREEN_FRAME_RATE;
    }
    frame_rate
}

pub const fn screen_frame_interval(frame_rate: u32) -> Duration {
    let frame_rate = clamp_screen_frame_rate(frame_rate) as u64;
    Duration::from_nanos(NANOSECONDS_PER_SECOND / frame_rate)
}

pub fn screen_source_update_interval(frame_interval: Duration) -> Duration {
    assert!(!frame_interval.is_zero());
    frame_interval / SOURCE_UPDATE_INTERVAL_DIVISOR
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FramePacer {
    interval_ns: u64,
    next_frame_ns: Option<u64>,
    last_timestamp_ns: Option<u64>,
    source_interval_ns: u64,
    source_samples: u64,
}

impl FramePacer {
    pub fn new(frame_interval: Duration) -> Self {
        let interval_ns = u64::try_from(frame_interval.as_nanos()).unwrap_or(u64::MAX);
        assert!(interval_ns > 0);
        Self {
            interval_ns,
            next_frame_ns: None,
            last_timestamp_ns: None,
            source_interval_ns: interval_ns,
            source_samples: 0,
        }
    }

    pub fn keep(&mut self, timestamp_ns: u64) -> bool {
        self.observe_source(timestamp_ns);
        if let Some(next_frame_ns) = self.next_frame_ns {
            let resync_window_ns = self.interval_ns.saturating_mul(PACER_RESYNC_INTERVALS);
            if next_frame_ns.abs_diff(timestamp_ns) < resync_window_ns {
                let tolerance_ns = self.interval_ns.min(self.source_interval_ns) / 2;
                if next_frame_ns.saturating_sub(timestamp_ns) > tolerance_ns {
                    return false;
                }
                self.next_frame_ns = Some(next_frame_ns.saturating_add(self.interval_ns));
                return true;
            }
        }
        self.next_frame_ns = Some(timestamp_ns.saturating_add(self.interval_ns));
        true
    }

    fn observe_source(&mut self, timestamp_ns: u64) {
        let last = self.last_timestamp_ns.replace(timestamp_ns);
        let Some(last) = last.filter(|last| *last < timestamp_ns) else {
            return;
        };
        let delta_ns =
            (timestamp_ns - last).min(self.interval_ns.saturating_mul(PACER_RESYNC_INTERVALS));
        self.source_samples = (self.source_samples + 1).min(PACER_SOURCE_SMOOTHING);
        let estimate = i128::from(self.source_interval_ns)
            + (i128::from(delta_ns) - i128::from(self.source_interval_ns))
                / i128::from(self.source_samples);
        self.source_interval_ns =
            u64::try_from(estimate.max(0)).expect("a smoothed source interval fits u64");
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VideoRect {
    pub left: u32,
    pub top: u32,
    pub right: u32,
    pub bottom: u32,
}

impl VideoRect {
    pub const fn full(width: u32, height: u32) -> Self {
        Self {
            left: 0,
            top: 0,
            right: width,
            bottom: height,
        }
    }

    pub const fn width(self) -> u32 {
        self.right - self.left
    }

    pub const fn height(self) -> u32 {
        self.bottom - self.top
    }
}

pub fn aspect_fit_rect(
    source_width: u32,
    source_height: u32,
    output_width: u32,
    output_height: u32,
) -> VideoRect {
    assert!(source_width > 0 && source_height > 0);
    assert!(output_width >= MIN_EVEN_DIMENSION && output_height >= MIN_EVEN_DIMENSION);
    assert!(output_width.is_multiple_of(2) && output_height.is_multiple_of(2));
    let source_wide = u64::from(source_width) * u64::from(output_height);
    let output_wide = u64::from(output_width) * u64::from(source_height);
    let (width, height) = if source_wide >= output_wide {
        let height = rounded_ratio(source_height, output_width, source_width);
        (output_width, even_within(height, output_height))
    } else {
        let width = rounded_ratio(source_width, output_height, source_height);
        (even_within(width, output_width), output_height)
    };
    let left = ((output_width - width) / 2) & !1;
    let top = ((output_height - height) / 2) & !1;
    let rect = VideoRect {
        left,
        top,
        right: left + width,
        bottom: top + height,
    };
    assert!(rect.right <= output_width && rect.bottom <= output_height);
    rect
}

fn rounded_ratio(value: u32, numerator: u32, denominator: u32) -> u64 {
    assert!(denominator > 0);
    let denominator = u64::from(denominator);
    (u64::from(value) * u64::from(numerator) + denominator / 2) / denominator
}

fn even_within(value: u64, limit: u32) -> u32 {
    let rounded = (value.saturating_add(1) & !1).min(u64::from(limit));
    u32::try_from(rounded)
        .unwrap_or(limit)
        .max(MIN_EVEN_DIMENSION)
}

fn to_even_dimension(value: f64) -> u32 {
    if !value.is_finite() || value <= 0.0 {
        return MIN_EVEN_DIMENSION;
    }
    let floored = value.floor().min(f64::from(u32::MAX)) as u32;
    (floored / 2 * 2).max(MIN_EVEN_DIMENSION)
}

pub fn fit_within_pixel_budget(width: u32, height: u32) -> (u32, u32) {
    if width == 0 || height == 0 {
        return (
            SCREEN_SHARE_PRESET_MAX_WIDTH,
            SCREEN_SHARE_PRESET_MAX_HEIGHT,
        );
    }
    let w = f64::from(width);
    let h = f64::from(height);
    let area_scale = (f64::from(SCREEN_SHARE_MAX_PIXELS) / (w * h)).sqrt();
    let edge = f64::from(SCREEN_SHARE_MAX_EDGE);
    let edge_scale = (edge / w).min(edge / h);
    let scale = 1.0_f64.min(area_scale).min(edge_scale);
    (to_even_dimension(w * scale), to_even_dimension(h * scale))
}

pub fn fit_requested_output_size(
    source_width: u32,
    source_height: u32,
    requested_width: Option<u32>,
    requested_height: Option<u32>,
) -> (u32, u32) {
    let max_width = requested_width
        .unwrap_or(source_width)
        .clamp(1, SCREEN_SHARE_MAX_EDGE);
    let max_height = requested_height
        .unwrap_or(source_height)
        .clamp(1, SCREEN_SHARE_MAX_EDGE);
    let scale = (f64::from(max_width) / f64::from(source_width.max(1)))
        .min(f64::from(max_height) / f64::from(source_height.max(1)))
        .min(1.0);
    let (boxed_width, boxed_height) = if scale >= 1.0 {
        (source_width.max(1), source_height.max(1))
    } else {
        (
            ((f64::from(source_width) * scale).floor() as u32).max(1),
            ((f64::from(source_height) * scale).floor() as u32).max(1),
        )
    };
    let (fitted_width, fitted_height) = fit_within_pixel_budget(boxed_width, boxed_height);
    (
        align_nv12_dimension(fitted_width),
        align_nv12_dimension(fitted_height),
    )
}

fn align_nv12_dimension(dimension: u32) -> u32 {
    assert!(dimension > 0, "NV12 output dimension is positive");
    (dimension & !1).max(2)
}
