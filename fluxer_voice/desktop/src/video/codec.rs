// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_client_core::VideoRtpCodec;

use super::format::{MAX_CAMERA_FRAME_RATE, MAX_SCREEN_FRAME_RATE};

pub const FRAME_RATE_STEPS: [u32; 4] = [120, 60, 30, 15];
pub const RESOLUTION_TIER_HEIGHTS: [u32; 7] = [2160, 1440, 1080, 720, 540, 360, 180];

const MACROBLOCK_EDGE: u64 = 16;
pub const H264_LEVEL_5_2_MAX_MBPS: u64 = 2_073_600;
pub const H264_LEVEL_5_2_MAX_FS: u64 = 36_864;
pub const H264_LEVEL_6_MAX_MBPS: u64 = 4_177_920;
pub const H264_LEVEL_6_MAX_FS: u64 = 139_264;
pub const LEVEL_5_2_MAX_LUMA_SAMPLE_RATE: u64 = 1_069_547_520;
pub const LEVEL_5_2_MAX_LUMA_PICTURE_SIZE: u64 = 8_912_896;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VideoSource {
    Camera,
    Screen,
}

impl VideoSource {
    pub const fn frame_rate_max(self) -> u32 {
        match self {
            Self::Camera => MAX_CAMERA_FRAME_RATE,
            Self::Screen => MAX_SCREEN_FRAME_RATE,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum EncodePath {
    Hardware,
    Software,
}

impl EncodePath {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Hardware => "hardware",
            Self::Software => "software",
        }
    }
}

pub const fn encoder_name_candidates(codec: VideoRtpCodec) -> &'static [&'static str] {
    match codec {
        VideoRtpCodec::H264 => &["libx264"],
        VideoRtpCodec::H265 => &[],
        VideoRtpCodec::Vp8 => &["libvpx"],
        VideoRtpCodec::Vp9 => &["libvpx-vp9"],
        VideoRtpCodec::Av1 => &["libsvtav1"],
    }
}

fn macroblocks(width: u32, height: u32) -> u64 {
    u64::from(width).div_ceil(MACROBLOCK_EDGE) * u64::from(height).div_ceil(MACROBLOCK_EDGE)
}

fn luma_samples(width: u32, height: u32) -> u64 {
    u64::from(width) * u64::from(height)
}

fn level_frame_rate(codec: VideoRtpCodec, width: u32, height: u32) -> Option<u64> {
    match codec {
        VideoRtpCodec::H264 | VideoRtpCodec::Vp8 => {
            let frame = macroblocks(width, height);
            (frame <= H264_LEVEL_5_2_MAX_FS).then(|| H264_LEVEL_5_2_MAX_MBPS / frame)
        }
        VideoRtpCodec::H265 | VideoRtpCodec::Vp9 | VideoRtpCodec::Av1 => {
            let picture = luma_samples(width, height);
            (picture <= LEVEL_5_2_MAX_LUMA_PICTURE_SIZE)
                .then(|| LEVEL_5_2_MAX_LUMA_SAMPLE_RATE / picture)
        }
    }
}

pub fn frame_rate_step_at_most(frame_rate: u32) -> Option<u32> {
    FRAME_RATE_STEPS
        .iter()
        .copied()
        .find(|&step| step <= frame_rate)
}

pub fn frame_rate_cap(
    source: VideoSource,
    codec: VideoRtpCodec,
    path: EncodePath,
    width: u32,
    height: u32,
) -> Option<u32> {
    if width == 0 || height == 0 {
        return None;
    }
    if codec == VideoRtpCodec::H265 && path == EncodePath::Software {
        return None;
    }
    let level = level_frame_rate(codec, width, height)?;
    let level = u32::try_from(level).unwrap_or(u32::MAX);
    frame_rate_step_at_most(level.min(source.frame_rate_max()))
}

pub fn next_frame_rate_step(frame_rate: u32) -> Option<u32> {
    FRAME_RATE_STEPS
        .iter()
        .copied()
        .find(|&step| step < frame_rate)
}

pub fn next_resolution_tier(width: u32, height: u32) -> Option<(u32, u32)> {
    let short_edge = width.min(height);
    let tier = RESOLUTION_TIER_HEIGHTS
        .iter()
        .copied()
        .find(|&tier| tier < short_edge)?;
    let scale = f64::from(tier) / f64::from(short_edge);
    let even = |edge: u32| -> u32 {
        let scaled = (f64::from(edge) * scale).round() as u32;
        (scaled & !1).max(2)
    };
    Some((even(width), even(height)))
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SoftwarePreset {
    X264(&'static str),
    Vpx(u32),
    SvtAv1(u32),
}

pub const PIXEL_RATE_1080P60: u64 = 1920 * 1080 * 60;
pub const PIXEL_RATE_1440P60: u64 = 2560 * 1440 * 60;
pub const PIXEL_RATE_2160P60: u64 = 3840 * 2160 * 60;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum PixelRateBand {
    UpTo1080p60,
    UpTo1440p60,
    UpTo2160p60,
    Above2160p60,
}

pub fn pixel_rate_band(width: u32, height: u32, frame_rate: u32) -> PixelRateBand {
    let rate = luma_samples(width, height) * u64::from(frame_rate);
    if rate <= PIXEL_RATE_1080P60 {
        PixelRateBand::UpTo1080p60
    } else if rate <= PIXEL_RATE_1440P60 {
        PixelRateBand::UpTo1440p60
    } else if rate <= PIXEL_RATE_2160P60 {
        PixelRateBand::UpTo2160p60
    } else {
        PixelRateBand::Above2160p60
    }
}

pub fn software_preset(
    encoder: &str,
    width: u32,
    height: u32,
    frame_rate: u32,
) -> Option<SoftwarePreset> {
    let band = pixel_rate_band(width, height, frame_rate);
    match encoder {
        "libx264" => Some(SoftwarePreset::X264(match band {
            PixelRateBand::UpTo1080p60 => "veryfast",
            PixelRateBand::UpTo1440p60 => "superfast",
            PixelRateBand::UpTo2160p60 | PixelRateBand::Above2160p60 => "ultrafast",
        })),
        "libvpx" => Some(SoftwarePreset::Vpx(match band {
            PixelRateBand::UpTo1080p60 => 8,
            PixelRateBand::UpTo1440p60 => 9,
            PixelRateBand::UpTo2160p60 | PixelRateBand::Above2160p60 => 10,
        })),
        "libvpx-vp9" => Some(SoftwarePreset::Vpx(match band {
            PixelRateBand::UpTo1080p60 => 8,
            PixelRateBand::UpTo1440p60
            | PixelRateBand::UpTo2160p60
            | PixelRateBand::Above2160p60 => 9,
        })),
        "libsvtav1" => Some(SoftwarePreset::SvtAv1(match band {
            PixelRateBand::UpTo1080p60 => 10,
            PixelRateBand::UpTo1440p60 => 11,
            PixelRateBand::UpTo2160p60 => 12,
            PixelRateBand::Above2160p60 => 13,
        })),
        _ => None,
    }
}
