// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::video::format::MAX_SCREEN_FRAME_RATE;

pub const SCREEN_FRAME_RATE_DEFAULT: u32 = 30;
pub const SCREEN_SHARE_MAX_PIXELS: u64 = 3840 * 2160;
pub const SCREEN_SHARE_PRESET_WIDTH: u32 = 3840;
pub const SCREEN_SHARE_PRESET_HEIGHT: u32 = 2160;
pub const FRAME_DIMENSION_MIN: u32 = 16;
pub const FRAME_DIMENSION_MAX: u32 = 8192;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FrameSize {
    pub width: u32,
    pub height: u32,
}

impl FrameSize {
    pub const fn new(width: u32, height: u32) -> Self {
        Self { width, height }
    }

    pub fn is_capturable(self) -> bool {
        (FRAME_DIMENSION_MIN..=FRAME_DIMENSION_MAX).contains(&self.width)
            && (FRAME_DIMENSION_MIN..=FRAME_DIMENSION_MAX).contains(&self.height)
    }

    pub fn is_even(self) -> bool {
        self.width.is_multiple_of(2) && self.height.is_multiple_of(2)
    }

    pub fn pixels(self) -> u64 {
        u64::from(self.width) * u64::from(self.height)
    }

    pub fn fits_within(self, bound: Self) -> bool {
        self.width <= bound.width && self.height <= bound.height
    }

    pub fn nv12_bytes(self) -> Option<usize> {
        if self.width == 0 || self.height == 0 || !self.is_even() {
            return None;
        }
        let luma = usize::try_from(self.pixels()).ok()?;
        luma.checked_add(luma / 2)
    }

    pub fn rgba_bytes(self) -> Option<usize> {
        usize::try_from(self.pixels()).ok()?.checked_mul(4)
    }
}

pub const fn clamp_screen_frame_rate(requested: u32) -> u32 {
    if requested == 0 {
        return SCREEN_FRAME_RATE_DEFAULT;
    }
    if requested > MAX_SCREEN_FRAME_RATE {
        return MAX_SCREEN_FRAME_RATE;
    }
    requested
}

fn even_floor(value: f64) -> u32 {
    if !value.is_finite() || value < 2.0 {
        return 2;
    }
    let floored = value.floor().min(f64::from(FRAME_DIMENSION_MAX)) as u32;
    (floored & !1).max(2)
}

pub fn fit_preserving_aspect(source: FrameSize, bound: FrameSize) -> FrameSize {
    assert!(bound.width >= 2 && bound.height >= 2);
    if source.width == 0 || source.height == 0 {
        return FrameSize::new(bound.width & !1, bound.height & !1);
    }
    let width = f64::from(source.width);
    let height = f64::from(source.height);
    let box_scale = (f64::from(bound.width) / width).min(f64::from(bound.height) / height);
    let area_scale = (SCREEN_SHARE_MAX_PIXELS as f64 / (width * height)).sqrt();
    let scale = 1.0_f64.min(box_scale).min(area_scale);
    FrameSize::new(even_floor(width * scale), even_floor(height * scale))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SizeRange {
    pub default: FrameSize,
    pub min: FrameSize,
    pub max: FrameSize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct CaptureGeometry {
    pub hint: FrameSize,
    pub bound: FrameSize,
}

impl CaptureGeometry {
    pub fn plan(source: Option<FrameSize>, requested_max: Option<FrameSize>) -> Self {
        let preset = FrameSize::new(SCREEN_SHARE_PRESET_WIDTH, SCREEN_SHARE_PRESET_HEIGHT);
        let bound = requested_max
            .map(|size| {
                FrameSize::new(
                    size.width.clamp(FRAME_DIMENSION_MIN, FRAME_DIMENSION_MAX),
                    size.height.clamp(FRAME_DIMENSION_MIN, FRAME_DIMENSION_MAX),
                )
            })
            .unwrap_or(FrameSize::new(FRAME_DIMENSION_MAX, FRAME_DIMENSION_MAX));
        let source = source
            .filter(|size| size.width > 0 && size.height > 0)
            .unwrap_or(preset);
        let fitted = fit_preserving_aspect(source, bound);
        let hint = FrameSize::new(
            fitted.width.max(FRAME_DIMENSION_MIN),
            fitted.height.max(FRAME_DIMENSION_MIN),
        );
        assert!(hint.is_even());
        assert!(hint.is_capturable());
        assert!(hint.pixels() <= SCREEN_SHARE_MAX_PIXELS);
        Self { hint, bound }
    }

    pub const fn offered_sizes(&self) -> SizeRange {
        SizeRange {
            default: self.hint,
            min: FrameSize::new(FRAME_DIMENSION_MIN, FRAME_DIMENSION_MIN),
            max: FrameSize::new(FRAME_DIMENSION_MAX, FRAME_DIMENSION_MAX),
        }
    }

    pub fn accepts(&self, negotiated: FrameSize) -> bool {
        negotiated.is_capturable()
    }

    pub fn delivered(&self, negotiated: FrameSize) -> FrameSize {
        let delivered = fit_preserving_aspect(negotiated, self.bound);
        assert!(delivered.is_even());
        assert!(delivered.fits_within(self.bound));
        assert!(delivered.pixels() <= self.delivered_pixels_max());
        delivered
    }

    pub fn delivered_pixels_max(&self) -> u64 {
        self.bound.pixels().min(SCREEN_SHARE_MAX_PIXELS)
    }

    pub fn delivered_nv12_bytes_max(&self) -> Option<usize> {
        let luma = usize::try_from(self.delivered_pixels_max()).ok()?;
        luma.checked_add(luma / 2)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Fraction {
    pub num: u32,
    pub denom: u32,
}

fn rounded_rate(rate: Fraction) -> Option<u32> {
    if rate.num == 0 || rate.denom == 0 {
        return None;
    }
    let numerator = u64::from(rate.num);
    let denominator = u64::from(rate.denom);
    let rounded = (numerator + denominator / 2) / denominator;
    u32::try_from(rounded).ok().filter(|rate| *rate > 0)
}

pub fn negotiated_frame_rate(framerate: Fraction, max_framerate: Fraction, requested: u32) -> u32 {
    let requested = clamp_screen_frame_rate(requested);
    let offered = rounded_rate(framerate).or_else(|| rounded_rate(max_framerate));
    match offered {
        Some(rate) => rate.min(requested),
        None => requested,
    }
}
