// SPDX-License-Identifier: AGPL-3.0-or-later

#[cfg(target_os = "windows")]
pub mod amf;
pub mod annexb;
#[cfg(target_os = "linux")]
pub mod cuda;
#[cfg(target_os = "windows")]
pub mod d3d11;
#[cfg(target_os = "linux")]
pub mod drm;
pub mod ffmpeg;
pub mod gpu;
#[cfg(target_os = "windows")]
pub mod mf;
pub mod svt;
#[cfg(target_os = "linux")]
pub mod vaapi;
#[cfg(target_os = "macos")]
pub mod vt;

use fluxer_voice_client_core::VideoRtpCodec;

#[cfg(any(target_os = "linux", target_os = "windows"))]
use self::gpu::takes_gpu_input;
use self::gpu::{GpuFrameSource, Residency};
use super::codec::{EncodePath, VideoSource, encoder_name_candidates, frame_rate_cap};
use super::hw_probe::{Backend, HardwareEncoders};
use super::lease::ColorMetadata;

pub const ENCODER_BITRATE_BPS_MIN: u32 = 8_000;
pub const ENCODER_BITRATE_BPS_MAX: u32 = 100_000_000;
pub const ENCODER_REOPEN_INTERVAL_MIN_US: u64 = 3_000_000;
pub const ENCODED_UNITS_PER_FRAME_MAX: usize = 256;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct EncodeSettings {
    pub codec: VideoRtpCodec,
    pub width: u32,
    pub height: u32,
    pub frame_rate: u32,
    pub bitrate_bps: u32,
    pub color: ColorMetadata,
}

impl EncodeSettings {
    pub fn validate(&self) -> Result<(), EncodeError> {
        if self.width < 2
            || self.height < 2
            || !self.width.is_multiple_of(2)
            || !self.height.is_multiple_of(2)
        {
            return Err(EncodeError::Dimensions {
                width: self.width,
                height: self.height,
            });
        }
        if !(1..=VideoSource::Screen.frame_rate_max()).contains(&self.frame_rate) {
            return Err(EncodeError::FrameRate(self.frame_rate));
        }
        if !(ENCODER_BITRATE_BPS_MIN..=ENCODER_BITRATE_BPS_MAX).contains(&self.bitrate_bps) {
            return Err(EncodeError::Bitrate(self.bitrate_bps));
        }
        Ok(())
    }
}

pub fn clamp_bitrate(bitrate_bps: u32) -> u32 {
    bitrate_bps.clamp(ENCODER_BITRATE_BPS_MIN, ENCODER_BITRATE_BPS_MAX)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Nv12Frame<'a> {
    pub width: u32,
    pub height: u32,
    pub y: &'a [u8],
    pub y_stride: usize,
    pub uv: &'a [u8],
    pub uv_stride: usize,
    pub color: ColorMetadata,
}

impl Nv12Frame<'_> {
    pub fn validate(&self) -> Result<(), EncodeError> {
        let width = self.width as usize;
        let height = self.height as usize;
        if width < 2 || height < 2 || !width.is_multiple_of(2) || !height.is_multiple_of(2) {
            return Err(EncodeError::Dimensions {
                width: self.width,
                height: self.height,
            });
        }
        let plane = |data: &[u8], stride: usize, rows: usize| {
            stride >= width && data.len() >= (rows - 1) * stride + width
        };
        if !plane(self.y, self.y_stride, height) || !plane(self.uv, self.uv_stride, height / 2) {
            return Err(EncodeError::Input);
        }
        Ok(())
    }
}

pub enum EncodeInput<'a> {
    Nv12(&'a Nv12Frame<'a>),
    #[cfg(target_os = "macos")]
    PixelBuffer(&'a objc2_core_video::CVPixelBuffer),
    #[cfg(target_os = "windows")]
    D3d11(&'a d3d11::D3d11Frame<'a>),
    #[cfg(target_os = "linux")]
    Dmabuf(&'a drm::DmabufInput<'a>),
}

impl<'a> EncodeInput<'a> {
    pub fn nv12(&self) -> Option<&'a Nv12Frame<'a>> {
        match *self {
            Self::Nv12(frame) => Some(frame),
            #[cfg(target_os = "macos")]
            Self::PixelBuffer(_) => None,
            #[cfg(target_os = "windows")]
            Self::D3d11(_) => None,
            #[cfg(target_os = "linux")]
            Self::Dmabuf(_) => None,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct EncodedUnit {
    pub data: Vec<u8>,
    pub keyframe: bool,
    pub pts_us: u64,
    pub temporal: Option<UnitTemporal>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct UnitTemporal {
    pub id: u8,
    pub layers: u8,
}

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
pub enum EncodeError {
    #[error("no encoder can encode {0:?}")]
    NoEncoder(VideoRtpCodec),
    #[error("encoder {name} failed to open: {reason}")]
    Open { name: &'static str, reason: String },
    #[error("encode dimensions {width}x{height} are out of range")]
    Dimensions { width: u32, height: u32 },
    #[error("encode frame rate {0} is out of range")]
    FrameRate(u32),
    #[error("encode bitrate {0} is out of range")]
    Bitrate(u32),
    #[error("the frame cannot be read for encoding")]
    Input,
    #[error("encoder {name} failed: {reason}")]
    Encode { name: &'static str, reason: String },
    #[error("encoder {name} produced a malformed access unit")]
    Malformed { name: &'static str },
    #[error("an encoded access unit exceeds {0} bytes")]
    AccessUnitTooLarge(usize),
    #[error("encoder {name} could not import the GPU frame: {reason}")]
    Import { name: &'static str, reason: String },
    #[error("encoder {name} skipped a GPU frame its producer still held")]
    Busy { name: &'static str },
    #[error("encoder {name} skipped a GPU frame it could not open or lock")]
    InteropBusy { name: &'static str },
    #[error(
        "the encoder cannot read this GPU frame ({reason}), the capture must deliver host memory"
    )]
    HostMemoryRequired { reason: String },
}

impl EncodeError {
    pub const fn is_frame_skip(&self) -> bool {
        matches!(
            self,
            Self::Import { .. }
                | Self::Busy { .. }
                | Self::InteropBusy { .. }
                | Self::HostMemoryRequired { .. }
        )
    }
}

pub trait ScreenEncoder: Send {
    fn name(&self) -> &'static str;

    fn backend(&self) -> Backend;

    fn settings(&self) -> EncodeSettings;

    fn accepts_pixel_buffer(&self) -> bool {
        false
    }

    fn gpu_input(&self) -> Residency {
        Residency::Host
    }

    fn encode(
        &mut self,
        input: EncodeInput<'_>,
        pts_us: u64,
        keyframe: bool,
        out: &mut Vec<EncodedUnit>,
    ) -> Result<(), EncodeError>;

    fn drain(&mut self, _out: &mut Vec<EncodedUnit>) -> Result<(), EncodeError> {
        Ok(())
    }

    fn take_dropped(&mut self) -> u64 {
        0
    }

    fn take_gpu_fallback(&mut self) -> Option<String> {
        None
    }

    fn set_bitrate(&mut self, bitrate_bps: u32, now_us: u64) -> Result<(), EncodeError>;

    fn path(&self) -> EncodePath {
        self.backend().path()
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum EncoderMode {
    #[default]
    Auto,
    Hardware,
    Software,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct OpenRequest {
    pub codec: VideoRtpCodec,
    pub mode: EncoderMode,
    pub width: u32,
    pub height: u32,
    pub frame_rate: u32,
    pub bitrate_bps: u32,
    pub color: ColorMetadata,
    pub gpu: GpuFrameSource,
}

pub fn settings_for(request: OpenRequest, path: EncodePath) -> Option<EncodeSettings> {
    let cap = frame_rate_cap(
        VideoSource::Screen,
        request.codec,
        path,
        request.width,
        request.height,
    )?;
    Some(EncodeSettings {
        codec: request.codec,
        width: request.width,
        height: request.height,
        frame_rate: request.frame_rate.clamp(1, cap),
        bitrate_bps: clamp_bitrate(request.bitrate_bps),
        color: request.color,
    })
}

pub struct Candidate {
    pub encoder: &'static str,
    pub backend: Backend,
}

pub fn candidates(
    codec: VideoRtpCodec,
    hardware: &HardwareEncoders,
    mode: EncoderMode,
    failed: &[(Backend, VideoRtpCodec)],
) -> Vec<Candidate> {
    let hardware_rows = if mode == EncoderMode::Software {
        Vec::new()
    } else {
        hardware.confirmed(codec)
    };
    hardware_rows
        .into_iter()
        .map(|row| Candidate {
            encoder: row.encoder,
            backend: row.backend,
        })
        .chain(
            encoder_name_candidates(codec)
                .iter()
                .map(|&encoder| Candidate {
                    encoder,
                    backend: Backend::Software,
                }),
        )
        .filter(|candidate| !failed.contains(&(candidate.backend, codec)))
        .collect()
}

pub fn open_candidate(
    candidate: &Candidate,
    request: OpenRequest,
) -> Result<Box<dyn ScreenEncoder>, EncodeError> {
    let settings = settings_for(request, candidate.backend.path()).ok_or(EncodeError::Open {
        name: candidate.encoder,
        reason: "the level rule refuses this codec on this path".to_owned(),
    })?;
    #[cfg(target_os = "macos")]
    if candidate.backend == Backend::VideoToolbox {
        return vt::VtScreenEncoder::open(settings).map(|encoder| Box::new(encoder) as Box<_>);
    }
    if candidate.backend == Backend::Software {
        return open_software(candidate.encoder, settings);
    }
    let gpu_refusal = {
        #[cfg(any(target_os = "linux", target_os = "windows"))]
        {
            if takes_gpu_input(candidate.backend, request.gpu.residency()) {
                match ffmpeg::FfmpegEncoder::open_gpu(
                    candidate.encoder,
                    candidate.backend,
                    settings,
                    request.gpu,
                ) {
                    Ok(encoder) => return Ok(Box::new(encoder)),
                    Err(error) => Some(error),
                }
            } else {
                None
            }
        }
        #[cfg(not(any(target_os = "linux", target_os = "windows")))]
        {
            None
        }
    };
    ffmpeg::FfmpegEncoder::open(candidate.encoder, candidate.backend, settings)
        .map(|encoder| Box::new(encoder.with_gpu_refusal(gpu_refusal)) as Box<_>)
}

pub fn open_software(
    encoder: &'static str,
    settings: EncodeSettings,
) -> Result<Box<dyn ScreenEncoder>, EncodeError> {
    if encoder == svt::NAME {
        return svt::SvtAv1Encoder::open(settings).map(|encoder| Box::new(encoder) as Box<_>);
    }
    ffmpeg::FfmpegEncoder::open(encoder, Backend::Software, settings)
        .map(|encoder| Box::new(encoder) as Box<_>)
}

pub fn software_parameters(
    encoder: &str,
    settings: &EncodeSettings,
) -> Vec<(&'static str, String)> {
    if encoder == svt::NAME {
        return svt::parameters(settings);
    }
    ffmpeg::encoder_options(encoder, settings)
}

pub fn open_screen_encoder(
    request: OpenRequest,
    hardware: &HardwareEncoders,
    failed: &[(Backend, VideoRtpCodec)],
) -> Result<Box<dyn ScreenEncoder>, EncodeError> {
    let mut last = EncodeError::NoEncoder(request.codec);
    for candidate in candidates(request.codec, hardware, request.mode, failed) {
        match open_candidate(&candidate, request) {
            Ok(encoder) => return Ok(encoder),
            Err(error) => last = error,
        }
    }
    Err(last)
}
