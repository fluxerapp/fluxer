// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::capture::mac::config::OUTPUT_DIMENSION_MIN;
use crate::capture::source_id::{DesktopSourceId, ScreenIdentity};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MacSource {
    Display(u32),
    Window(u32),
}

impl MacSource {
    pub fn parse(source_id: &str) -> Result<Self, String> {
        let parsed = DesktopSourceId::parse(source_id).map_err(|error| error.to_string())?;
        match parsed {
            DesktopSourceId::Screen(ScreenIdentity::Ordinal(display_id)) => {
                let display_id = u32::try_from(display_id)
                    .ok()
                    .filter(|id| *id != 0)
                    .ok_or_else(|| {
                        format!("screen source {source_id:?} is not a CGDirectDisplayID")
                    })?;
                Ok(Self::Display(display_id))
            }
            DesktopSourceId::Screen(ScreenIdentity::NativeHandle(_)) => Err(format!(
                "screen source {source_id:?} has a Windows monitor handle"
            )),
            DesktopSourceId::Window(window_id) => {
                let window_id = u32::try_from(window_id)
                    .map_err(|_| format!("window source {source_id:?} is not a CGWindowID"))?;
                Ok(Self::Window(window_id))
            }
        }
    }

    pub const fn kind(self) -> &'static str {
        match self {
            Self::Display(_) => "screen",
            Self::Window(_) => "window",
        }
    }

    pub const fn id(self) -> u32 {
        match self {
            Self::Display(id) | Self::Window(id) => id,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ContentGeometry {
    pub width_points: f64,
    pub height_points: f64,
    pub point_pixel_scale: f64,
}

pub fn checked_positive_rounded_dimension(value: f64) -> Option<u32> {
    if !value.is_finite() {
        return None;
    }
    if value <= 0.0 {
        return None;
    }
    if value > f64::from(u32::MAX) {
        return None;
    }
    let rounded = value.round();
    if rounded < 1.0 {
        return None;
    }
    Some(rounded as u32)
}

fn resolve_scaled_source_dimension(points: f64, scale: f64, name: &str) -> Result<u32, String> {
    if !points.is_finite() || points <= 0.0 {
        return Err(format!(
            "ScreenCaptureKit source {name} is not a positive finite value"
        ));
    }
    let pixels = points * scale;
    checked_positive_rounded_dimension(pixels).ok_or_else(|| {
        format!("ScreenCaptureKit scaled source {name} is outside the supported range")
    })
}

fn normalize_source_dimension(value: u32) -> u32 {
    value.max(OUTPUT_DIMENSION_MIN) & !1
}

pub fn resolve_source_pixels(geometry: ContentGeometry) -> Result<(u32, u32), String> {
    let ContentGeometry {
        width_points,
        height_points,
        point_pixel_scale,
    } = geometry;
    if !point_pixel_scale.is_finite() || point_pixel_scale <= 0.0 {
        return Err("ScreenCaptureKit point pixel scale is not a positive finite value".to_owned());
    }
    let width = resolve_scaled_source_dimension(width_points, point_pixel_scale, "width")?;
    let height = resolve_scaled_source_dimension(height_points, point_pixel_scale, "height")?;
    Ok((
        normalize_source_dimension(width),
        normalize_source_dimension(height),
    ))
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct PointRect {
    pub x: f64,
    pub y: f64,
    pub width: f64,
    pub height: f64,
}

impl PointRect {
    fn intersection_area(self, other: Self) -> f64 {
        let width = (self.x + self.width).min(other.x + other.width) - self.x.max(other.x);
        let height = (self.y + self.height).min(other.y + other.height) - self.y.max(other.y);
        if width <= 0.0 || height <= 0.0 {
            return 0.0;
        }
        width * height
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct DisplayScale {
    pub frame: PointRect,
    pub point_pixel_scale: f64,
}

pub fn window_point_pixel_scale(window: PointRect, displays: &[DisplayScale]) -> Option<f64> {
    let mut best: Option<(f64, f64)> = None;
    for display in displays {
        let area = window.intersection_area(display.frame);
        if area <= 0.0 || !display.point_pixel_scale.is_finite() {
            continue;
        }
        if best.is_none_or(|(best_area, _)| area > best_area) {
            best = Some((area, display.point_pixel_scale));
        }
    }
    best.map(|(_, scale)| scale)
}
