// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ptr::{self, NonNull};

use fluxer_voice_client_core::VideoRtpCodec;
use objc2_core_foundation::{CFDictionary, CFNumber, CFRetained, CFString, CFType};
use objc2_core_video::{
    CVPixelBuffer, CVPixelBufferGetHeight, CVPixelBufferGetWidth, CVPixelBufferPool,
    kCVPixelBufferHeightKey, kCVPixelBufferIOSurfacePropertiesKey,
    kCVPixelBufferPixelFormatTypeKey, kCVPixelBufferWidthKey, kCVReturnSuccess,
};

use super::{EncodeError, EncodeInput, EncodeSettings, EncodedUnit, ScreenEncoder, UnitTemporal};
use crate::video::format::core_video::CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE;
use crate::video::hw_probe::Backend;
use crate::video::vt::{
    EncodedBitstream, EncoderDims, EncoderError, EncoderFrameRate, HardwareEncodeCodec, PicParams,
    VT_BITRATE_BPS_MAX, VT_BITRATE_BPS_MIN, VT_TEMPORAL_LAYERS, VtCompressionHandoff,
    VtCompressionSettings, VtPixelTransfer,
};

const NAME_H264: &str = "h264_videotoolbox";
const NAME_H265: &str = "hevc_videotoolbox";
const COMPLETED_PER_CALL_MAX: usize = 64;

struct ScaledPool {
    width: u32,
    height: u32,
    pool: CFRetained<CVPixelBufferPool>,
}

unsafe impl Send for ScaledPool {}

pub struct VtScreenEncoder {
    handoff: VtCompressionHandoff,
    settings: EncodeSettings,
    name: &'static str,
    transfer: Option<VtPixelTransfer>,
    scaled: Option<ScaledPool>,
    dropped: u64,
}

fn vt_error(name: &'static str, error: EncoderError) -> EncodeError {
    EncodeError::Encode {
        name,
        reason: error.to_string(),
    }
}

fn scaled_pool(width: u32, height: u32) -> Result<ScaledPool, EncodeError> {
    let failed = |reason: &str| EncodeError::Encode {
        name: "vt-pixel-transfer",
        reason: reason.to_owned(),
    };
    let width_value = CFNumber::new_i32(i32::try_from(width).map_err(|_| failed("width"))?);
    let height_value = CFNumber::new_i32(i32::try_from(height).map_err(|_| failed("height"))?);
    let format_value =
        CFNumber::new_i64(i64::from(CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE));
    let surface_properties = CFDictionary::<CFString, CFType>::from_slices(&[], &[]);
    let keys: [&CFString; 4] = unsafe {
        [
            kCVPixelBufferWidthKey,
            kCVPixelBufferHeightKey,
            kCVPixelBufferPixelFormatTypeKey,
            kCVPixelBufferIOSurfacePropertiesKey,
        ]
    };
    let values: [&CFType; 4] = [
        &width_value,
        &height_value,
        &format_value,
        &surface_properties,
    ];
    let attributes = CFDictionary::<CFString, CFType>::from_slices(&keys, &values);
    let mut raw: *mut CVPixelBufferPool = ptr::null_mut();
    let status = unsafe {
        CVPixelBufferPool::create(
            None,
            None,
            Some(attributes.as_ref()),
            NonNull::from(&mut raw),
        )
    };
    let pool = NonNull::new(raw).map(|pool| unsafe { CFRetained::from_raw(pool) });
    match pool {
        Some(pool) if status == kCVReturnSuccess => Ok(ScaledPool {
            width,
            height,
            pool,
        }),
        _ => Err(failed("CVPixelBufferPoolCreate failed")),
    }
}

impl VtScreenEncoder {
    pub fn open(settings: EncodeSettings) -> Result<Self, EncodeError> {
        settings.validate()?;
        let (codec, name) = match settings.codec {
            VideoRtpCodec::H264 => (HardwareEncodeCodec::H264, NAME_H264),
            VideoRtpCodec::H265 => (HardwareEncodeCodec::H265, NAME_H265),
            other => return Err(EncodeError::NoEncoder(other)),
        };
        let handoff = VtCompressionHandoff::try_new(VtCompressionSettings {
            dims: EncoderDims::new(settings.width, settings.height),
            frame_rate: EncoderFrameRate::from_fps(settings.frame_rate),
            bitrate_bps: settings
                .bitrate_bps
                .clamp(VT_BITRATE_BPS_MIN, VT_BITRATE_BPS_MAX),
            codec,
            keyframe_gop_frames: None,
            color: settings.color,
            temporal_layers: codec == HardwareEncodeCodec::H264,
        })
        .map_err(|error| EncodeError::Open {
            name,
            reason: error.to_string(),
        })?;
        Ok(Self {
            handoff,
            settings,
            name,
            transfer: None,
            scaled: None,
            dropped: 0,
        })
    }

    fn scale(&mut self, source: &CVPixelBuffer) -> Result<CFRetained<CVPixelBuffer>, EncodeError> {
        let EncodeSettings { width, height, .. } = self.settings;
        if self.transfer.is_none() {
            self.transfer =
                Some(VtPixelTransfer::new().map_err(|error| vt_error(self.name, error))?);
        }
        if self
            .scaled
            .as_ref()
            .is_none_or(|pool| pool.width != width || pool.height != height)
        {
            self.scaled = Some(scaled_pool(width, height)?);
        }
        let pool = &self
            .scaled
            .as_ref()
            .expect("the pool was just prepared")
            .pool;
        let mut raw: *mut CVPixelBuffer = ptr::null_mut();
        let status =
            unsafe { CVPixelBufferPool::create_pixel_buffer(None, pool, NonNull::from(&mut raw)) };
        let Some(raw) = NonNull::new(raw) else {
            return Err(EncodeError::Input);
        };
        let destination = unsafe { CFRetained::from_raw(raw) };
        if status != kCVReturnSuccess {
            return Err(EncodeError::Input);
        }
        self.transfer
            .as_ref()
            .expect("the transfer session was just prepared")
            .transfer(source, &destination)
            .map_err(|error| vt_error(self.name, error))?;
        Ok(destination)
    }

    fn collect(&mut self, out: &mut Vec<EncodedUnit>) -> Result<(), EncodeError> {
        for _ in 0..COMPLETED_PER_CALL_MAX {
            let result = self.handoff.take_completed_result();
            if !self.completed(result, out)? {
                return Ok(());
            }
        }
        Ok(())
    }

    fn completed(
        &mut self,
        result: Result<Option<EncodedBitstream>, EncoderError>,
        out: &mut Vec<EncodedUnit>,
    ) -> Result<bool, EncodeError> {
        match result {
            Ok(Some(bitstream)) => {
                out.push(EncodedUnit {
                    data: bitstream.data.to_vec(),
                    keyframe: bitstream.is_keyframe,
                    pts_us: bitstream.pts_us,
                    temporal: bitstream.temporal_id.map(|id| UnitTemporal {
                        id,
                        layers: VT_TEMPORAL_LAYERS,
                    }),
                });
                Ok(true)
            }
            Ok(None) | Err(EncoderError::WouldBlock { .. }) => Ok(false),
            Err(EncoderError::FrameDropped { .. }) => {
                self.dropped += 1;
                Ok(true)
            }
            Err(error) => Err(vt_error(self.name, error)),
        }
    }
}

impl ScreenEncoder for VtScreenEncoder {
    fn name(&self) -> &'static str {
        self.name
    }

    fn backend(&self) -> Backend {
        Backend::VideoToolbox
    }

    fn settings(&self) -> EncodeSettings {
        self.settings
    }

    fn accepts_pixel_buffer(&self) -> bool {
        true
    }

    fn encode(
        &mut self,
        input: EncodeInput<'_>,
        pts_us: u64,
        keyframe: bool,
        out: &mut Vec<EncodedUnit>,
    ) -> Result<(), EncodeError> {
        let EncodeInput::PixelBuffer(source) = input else {
            return Err(EncodeError::Input);
        };
        let same_size = CVPixelBufferGetWidth(source) == self.settings.width as usize
            && CVPixelBufferGetHeight(source) == self.settings.height as usize;
        let scaled = if same_size {
            None
        } else {
            Some(self.scale(source)?)
        };
        let buffer = scaled.as_deref().unwrap_or(source);
        if keyframe {
            self.handoff.request_keyframe();
        }
        match self
            .handoff
            .encode_pixel_buffer(buffer, PicParams::new(pts_us, keyframe))
        {
            Ok(submitted) => self
                .handoff
                .complete_until(submitted)
                .map_err(|error| vt_error(self.name, error))?,
            Err(EncoderError::WouldBlock { .. } | EncoderError::FrameDropped { .. }) => {
                self.dropped += 1;
            }
            Err(error) => return Err(vt_error(self.name, error)),
        }
        self.collect(out)
    }

    fn drain(&mut self, out: &mut Vec<EncodedUnit>) -> Result<(), EncodeError> {
        self.collect(out)
    }

    fn take_dropped(&mut self) -> u64 {
        std::mem::take(&mut self.dropped)
    }

    fn set_bitrate(&mut self, bitrate_bps: u32, _now_us: u64) -> Result<(), EncodeError> {
        let bitrate_bps = bitrate_bps.clamp(VT_BITRATE_BPS_MIN, VT_BITRATE_BPS_MAX);
        if bitrate_bps == self.handoff.bitrate_bps() {
            return Ok(());
        }
        self.handoff
            .set_bitrate_bps(bitrate_bps)
            .map_err(|error| vt_error(self.name, error))?;
        self.settings.bitrate_bps = bitrate_bps;
        Ok(())
    }
}
