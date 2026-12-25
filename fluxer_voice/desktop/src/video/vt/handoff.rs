// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::video::format::MAX_ENCODED_ACCESS_UNIT_BYTES;
use bytes::Bytes;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum HardwareEncodeCodec {
    H264,
    H265,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct EncoderDims {
    pub width: u32,
    pub height: u32,
}

impl EncoderDims {
    pub fn new(width: u32, height: u32) -> Self {
        assert!(width > 0, "width must be positive");
        assert!(height > 0, "height must be positive");
        Self { width, height }
    }
}

pub const ENCODER_FRAME_RATE_MIN: u32 = 1;
pub const ENCODER_FRAME_RATE_MAX: u32 = 240;
pub const ENCODER_FRAME_RATE_DEFAULT: u32 = 60;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct EncoderFrameRate {
    pub numerator: u32,
    pub denominator: u32,
}

impl EncoderFrameRate {
    pub fn new(numerator: u32, denominator: u32) -> Self {
        assert!(
            numerator >= ENCODER_FRAME_RATE_MIN,
            "fps numerator positive"
        );
        assert!(denominator > 0, "fps denominator positive");
        let maximum_scaled_numerator = u64::from(ENCODER_FRAME_RATE_MAX) * u64::from(denominator);
        assert!(
            u64::from(numerator) <= maximum_scaled_numerator,
            "fps does not exceed maximum"
        );
        let frame_rate = Self {
            numerator,
            denominator,
        };
        assert!(frame_rate.numerator >= ENCODER_FRAME_RATE_MIN);
        assert!(frame_rate.denominator > 0);
        assert!(
            u64::from(frame_rate.numerator)
                <= u64::from(ENCODER_FRAME_RATE_MAX) * u64::from(frame_rate.denominator)
        );
        frame_rate
    }

    pub fn from_fps(fps: u32) -> Self {
        assert!(fps >= ENCODER_FRAME_RATE_MIN, "fps at least minimum");
        assert!(fps <= ENCODER_FRAME_RATE_MAX, "fps at most maximum");
        Self::new(fps, 1)
    }

    pub fn frame_interval_us(self) -> u64 {
        let numerator = u64::from(self.numerator);
        let denominator = u64::from(self.denominator);
        assert!(numerator > 0, "fps numerator positive");
        assert!(denominator > 0, "fps denominator positive");
        (1_000_000u64 * denominator).div_ceil(numerator)
    }

    pub fn gop_pic_size(self) -> u16 {
        let rounded = u64::from(self.numerator).div_ceil(u64::from(self.denominator));
        let bounded = rounded.clamp(1, u64::from(ENCODER_FRAME_RATE_MAX));
        bounded as u16
    }
}

impl Default for EncoderFrameRate {
    fn default() -> Self {
        Self::from_fps(ENCODER_FRAME_RATE_DEFAULT)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PicParams {
    pub pts_us: u64,
    pub force_keyframe: bool,
}

impl PicParams {
    pub fn new(pts_us: u64, force_keyframe: bool) -> Self {
        let p = Self {
            pts_us,
            force_keyframe,
        };
        assert!(p.pts_us == pts_us, "pts_us intact");
        assert!(p.force_keyframe == force_keyframe, "force_keyframe intact");
        p
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct HandoffSlot {
    pub(crate) slot_index: u32,
    pub(crate) surface_address: u64,
}

impl HandoffSlot {
    pub(crate) fn new(slot_index: u32, surface_address: u64) -> Self {
        assert!(slot_index < 64, "slot_index within plausible bound");
        assert!(surface_address != 0, "IOSurface address non-zero");
        Self {
            slot_index,
            surface_address,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EncodedBitstream {
    pub data: Bytes,
    pub pts_us: u64,
    pub dts_us: u64,
    pub is_keyframe: bool,
    pub ltr_token: Option<i64>,
    pub temporal_id: Option<u8>,
}

impl EncodedBitstream {
    pub fn new(data: Bytes, pts_us: u64, dts_us: u64, is_keyframe: bool) -> Self {
        assert!(!data.is_empty(), "encoded bitstream must be non-empty");
        assert!(
            data.len() <= MAX_ENCODED_ACCESS_UNIT_BYTES,
            "bitstream within cap"
        );
        Self {
            data,
            pts_us,
            dts_us,
            is_keyframe,
            ltr_token: None,
            temporal_id: None,
        }
    }

    pub fn with_ltr_token(mut self, ltr_token: Option<i64>) -> Self {
        self.ltr_token = ltr_token;
        self
    }

    pub fn with_temporal_id(mut self, temporal_id: Option<u8>) -> Self {
        self.temporal_id = temporal_id;
        self
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum EncoderError {
    SessionInitFailed { vendor: &'static str, status: i64 },
    RegisterFailed { vendor: &'static str, status: i64 },
    EncodeFailed { vendor: &'static str, status: i64 },
    ResourceLost { vendor: &'static str, status: i64 },
    WouldBlock { vendor: &'static str, status: i64 },
    SlotUnknown { slot_index: u32 },
    BitrateOutOfRange { bitrate_bps: u32 },
    DimensionsOutOfRange { width: u32, height: u32 },
    FrameRateOutOfRange { numerator: u32, denominator: u32 },
    TimestampOutOfRange { pts_us: u64 },
    TimestampNotMonotonic { previous_pts_us: u64, pts_us: u64 },
    FrameDropped { pts_us: u64 },
    OutputLimitExceeded { pts_us: u64, limit: usize },
    PlatformUnsupported { reason: &'static str },
}

impl std::fmt::Display for EncoderError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::SessionInitFailed { vendor, status } => {
                write!(f, "{vendor} session init failed: status={status}")
            }
            Self::RegisterFailed { vendor, status } => {
                write!(f, "{vendor} register failed: status={status}")
            }
            Self::EncodeFailed { vendor, status } => {
                write!(f, "{vendor} encode failed: status={status}")
            }
            Self::ResourceLost { vendor, status } => {
                write!(f, "{vendor} encoder resource lost: status={status}")
            }
            Self::WouldBlock { vendor, status } => {
                write!(f, "{vendor} encode would block: status={status}")
            }
            Self::SlotUnknown { slot_index } => write!(f, "slot {slot_index} unknown"),
            Self::BitrateOutOfRange { bitrate_bps } => {
                write!(f, "encoder bitrate {bitrate_bps} is out of range")
            }
            Self::DimensionsOutOfRange { width, height } => {
                write!(f, "encoder dims out of range: {width}x{height}")
            }
            Self::FrameRateOutOfRange {
                numerator,
                denominator,
            } => write!(
                f,
                "encoder frame rate {numerator}/{denominator} is out of range"
            ),
            Self::TimestampOutOfRange { pts_us } => {
                write!(f, "encoder timestamp {pts_us} is out of range")
            }
            Self::TimestampNotMonotonic {
                previous_pts_us,
                pts_us,
            } => {
                write!(
                    f,
                    "encoder timestamp {pts_us} does not follow {previous_pts_us}"
                )
            }
            Self::FrameDropped { pts_us } => {
                write!(f, "encoder dropped frame at timestamp {pts_us}")
            }
            Self::OutputLimitExceeded { pts_us, limit } => {
                write!(
                    f,
                    "encoder output at timestamp {pts_us} exceeded {limit} bytes"
                )
            }
            Self::PlatformUnsupported { reason } => write!(f, "platform unsupported: {reason}"),
        }
    }
}
