// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::video::format::core_video::{
    CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE, CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE,
};
use crate::video::format::{MAX_SCREEN_FRAME_RATE, SCREEN_FRAME_RATE_DEFAULT};
use crate::video::lease::ColorRange;
use std::fmt;

pub const FPS_MIN: u32 = 1;
pub const FPS_MAX: u32 = MAX_SCREEN_FRAME_RATE;
pub const FPS_DEFAULT: u32 = SCREEN_FRAME_RATE_DEFAULT;
pub const OUTPUT_DIMENSION_MIN: u32 = 2;
pub const QUEUE_DEPTH_MIN: u32 = 1;
pub const QUEUE_DEPTH_MAX: u32 = 16;
pub const QUEUE_DEPTH_DEFAULT: u32 = 8;

const _: () = assert!(FPS_MIN <= FPS_DEFAULT && FPS_DEFAULT <= FPS_MAX);
const _: () =
    assert!(QUEUE_DEPTH_MIN <= QUEUE_DEPTH_DEFAULT && QUEUE_DEPTH_DEFAULT <= QUEUE_DEPTH_MAX);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SckPixelFormat {
    Nv12VideoRange,
    Nv12FullRange,
}

impl SckPixelFormat {
    pub const fn for_range(range: ColorRange) -> Self {
        match range {
            ColorRange::Limited => Self::Nv12VideoRange,
            ColorRange::Full => Self::Nv12FullRange,
        }
    }

    pub fn as_fourcc(self) -> u32 {
        let value = match self {
            SckPixelFormat::Nv12VideoRange => CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE,
            SckPixelFormat::Nv12FullRange => CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE,
        };
        assert!(value != 0);
        value
    }

    pub const fn range(self) -> ColorRange {
        match self {
            Self::Nv12VideoRange => ColorRange::Limited,
            Self::Nv12FullRange => ColorRange::Full,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SckError {
    InvalidFps(u32),
    InvalidQueueDepth(u32),
}

impl fmt::Display for SckError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            SckError::InvalidFps(v) => write!(
                f,
                "SckCaptureConfig: target_fps={v} out of range [{FPS_MIN}..={FPS_MAX}]"
            ),
            SckError::InvalidQueueDepth(v) => write!(
                f,
                "SckCaptureConfig: queue_depth={v} out of range [{QUEUE_DEPTH_MIN}..={QUEUE_DEPTH_MAX}]"
            ),
        }
    }
}

impl std::error::Error for SckError {}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SckCaptureConfig {
    target_fps: u32,
    queue_depth: u32,
    pixel_format: SckPixelFormat,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SckCaptureSettings {
    pub target_fps: u32,
    pub queue_depth: u32,
    pub pixel_format: SckPixelFormat,
}

impl Default for SckCaptureSettings {
    fn default() -> Self {
        Self {
            target_fps: FPS_DEFAULT,
            queue_depth: QUEUE_DEPTH_DEFAULT,
            pixel_format: SckPixelFormat::Nv12VideoRange,
        }
    }
}

impl SckCaptureConfig {
    pub fn new(settings: SckCaptureSettings) -> Result<Self, SckError> {
        let SckCaptureSettings {
            target_fps,
            queue_depth,
            pixel_format,
        } = settings;
        if !(FPS_MIN..=FPS_MAX).contains(&target_fps) {
            return Err(SckError::InvalidFps(target_fps));
        }
        if !(QUEUE_DEPTH_MIN..=QUEUE_DEPTH_MAX).contains(&queue_depth) {
            return Err(SckError::InvalidQueueDepth(queue_depth));
        }
        let cfg = Self {
            target_fps,
            queue_depth,
            pixel_format,
        };
        assert!(cfg.target_fps >= FPS_MIN);
        assert!(cfg.target_fps <= FPS_MAX);
        assert!(cfg.queue_depth >= QUEUE_DEPTH_MIN);
        assert!(cfg.queue_depth <= QUEUE_DEPTH_MAX);
        Ok(cfg)
    }

    pub fn target_fps(&self) -> u32 {
        assert!(self.target_fps >= FPS_MIN);
        assert!(self.target_fps <= FPS_MAX);
        self.target_fps
    }

    pub fn queue_depth(&self) -> u32 {
        assert!(self.queue_depth >= QUEUE_DEPTH_MIN);
        assert!(self.queue_depth <= QUEUE_DEPTH_MAX);
        self.queue_depth
    }

    pub fn pixel_format(&self) -> SckPixelFormat {
        let pf = self.pixel_format;
        assert!(pf.as_fourcc() != 0);
        pf
    }
}

impl Default for SckCaptureConfig {
    fn default() -> Self {
        match Self::new(SckCaptureSettings::default()) {
            Ok(c) => c,
            Err(_) => unreachable!("default SckCaptureConfig must validate"),
        }
    }
}
