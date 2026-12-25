// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::sync::{Mutex, Once, OnceLock, PoisonError};
use std::thread;

use ffmpeg_sys_next as ff;
use fluxer_voice_client_core::VideoRtpCodec;

use super::codec::{EncodePath, encoder_name_candidates};
use super::encode::ffmpeg::{
    FfmpegEncoder, create_device, encode_synthetic_keyframe, encoder_present,
};
use super::encode::{EncodeSettings, ScreenEncoder};
use super::lease::ColorMetadata;

const PROBE_WIDTH: u32 = 1280;
const PROBE_HEIGHT: u32 = 720;
const PROBE_FRAME_RATE: u32 = 30;
const PROBE_BITRATE_BPS: u32 = 2_000_000;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Backend {
    VideoToolbox,
    Nvenc,
    Amf,
    Qsv,
    D3d12,
    MediaFoundation,
    Vaapi,
    Software,
}

impl Backend {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::VideoToolbox => "videotoolbox",
            Self::Nvenc => "nvenc",
            Self::Amf => "amf",
            Self::Qsv => "qsv",
            Self::D3d12 => "d3d12va",
            Self::MediaFoundation => "mediafoundation",
            Self::Vaapi => "vaapi",
            Self::Software => "software",
        }
    }

    pub const fn path(self) -> EncodePath {
        match self {
            Self::Software => EncodePath::Software,
            _ => EncodePath::Hardware,
        }
    }

    pub const fn device_type(self) -> Option<ff::AVHWDeviceType> {
        match self {
            Self::Nvenc => Some(ff::AVHWDeviceType::AV_HWDEVICE_TYPE_CUDA),
            Self::Amf | Self::MediaFoundation => Some(ff::AVHWDeviceType::AV_HWDEVICE_TYPE_D3D11VA),
            Self::Qsv => Some(ff::AVHWDeviceType::AV_HWDEVICE_TYPE_QSV),
            Self::D3d12 => Some(ff::AVHWDeviceType::AV_HWDEVICE_TYPE_D3D12VA),
            Self::Vaapi => Some(ff::AVHWDeviceType::AV_HWDEVICE_TYPE_VAAPI),
            Self::VideoToolbox | Self::Software => None,
        }
    }

    pub const fn hw_pixel_format(self) -> Option<ff::AVPixelFormat> {
        match self {
            Self::Nvenc => Some(ff::AVPixelFormat::AV_PIX_FMT_CUDA),
            Self::Amf | Self::MediaFoundation => Some(ff::AVPixelFormat::AV_PIX_FMT_D3D11),
            Self::Qsv => Some(ff::AVPixelFormat::AV_PIX_FMT_QSV),
            Self::D3d12 => Some(ff::AVPixelFormat::AV_PIX_FMT_D3D12),
            Self::Vaapi => Some(ff::AVPixelFormat::AV_PIX_FMT_VAAPI),
            Self::VideoToolbox | Self::Software => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct ProbeRow {
    pub backend: Backend,
    pub codec: VideoRtpCodec,
    pub encoder: &'static str,
}

const fn row(backend: Backend, codec: VideoRtpCodec, encoder: &'static str) -> ProbeRow {
    ProbeRow {
        backend,
        codec,
        encoder,
    }
}

const MACOS: &[ProbeRow] = &[
    row(
        Backend::VideoToolbox,
        VideoRtpCodec::H264,
        "h264_videotoolbox",
    ),
    row(
        Backend::VideoToolbox,
        VideoRtpCodec::H265,
        "hevc_videotoolbox",
    ),
];

const NVENC: [ProbeRow; 3] = [
    row(Backend::Nvenc, VideoRtpCodec::H264, "h264_nvenc"),
    row(Backend::Nvenc, VideoRtpCodec::H265, "hevc_nvenc"),
    row(Backend::Nvenc, VideoRtpCodec::Av1, "av1_nvenc"),
];

const QSV: [ProbeRow; 4] = [
    row(Backend::Qsv, VideoRtpCodec::H264, "h264_qsv"),
    row(Backend::Qsv, VideoRtpCodec::H265, "hevc_qsv"),
    row(Backend::Qsv, VideoRtpCodec::Av1, "av1_qsv"),
    row(Backend::Qsv, VideoRtpCodec::Vp9, "vp9_qsv"),
];

const VAAPI: [ProbeRow; 4] = [
    row(Backend::Vaapi, VideoRtpCodec::H264, "h264_vaapi"),
    row(Backend::Vaapi, VideoRtpCodec::H265, "hevc_vaapi"),
    row(Backend::Vaapi, VideoRtpCodec::Av1, "av1_vaapi"),
    row(Backend::Vaapi, VideoRtpCodec::Vp9, "vp9_vaapi"),
];

const AMF: [ProbeRow; 3] = [
    row(Backend::Amf, VideoRtpCodec::H264, "h264_amf"),
    row(Backend::Amf, VideoRtpCodec::H265, "hevc_amf"),
    row(Backend::Amf, VideoRtpCodec::Av1, "av1_amf"),
];

const D3D12: [ProbeRow; 3] = [
    row(Backend::D3d12, VideoRtpCodec::H264, "h264_d3d12va"),
    row(Backend::D3d12, VideoRtpCodec::H265, "hevc_d3d12va"),
    row(Backend::D3d12, VideoRtpCodec::Av1, "av1_d3d12va"),
];

const MEDIA_FOUNDATION: [ProbeRow; 3] = [
    row(Backend::MediaFoundation, VideoRtpCodec::H264, "h264_mf"),
    row(Backend::MediaFoundation, VideoRtpCodec::H265, "hevc_mf"),
    row(Backend::MediaFoundation, VideoRtpCodec::Av1, "av1_mf"),
];

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TargetOs {
    MacOs,
    Linux,
    Windows,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TargetArch {
    X86_64,
    Aarch64,
}

pub fn probe_plan(os: TargetOs, arch: TargetArch) -> Vec<ProbeRow> {
    let groups: &[&[ProbeRow]] = match (os, arch) {
        (TargetOs::MacOs, _) => &[MACOS],
        (TargetOs::Linux, TargetArch::X86_64) => &[&NVENC, &VAAPI, &QSV],
        (TargetOs::Linux, TargetArch::Aarch64) => &[&VAAPI],
        (TargetOs::Windows, TargetArch::X86_64) => &[&NVENC, &AMF, &QSV, &D3D12, &MEDIA_FOUNDATION],
        (TargetOs::Windows, TargetArch::Aarch64) => &[&D3D12, &MEDIA_FOUNDATION],
    };
    groups
        .iter()
        .flat_map(|group| group.iter().copied())
        .collect()
}

pub fn current_plan() -> Vec<ProbeRow> {
    let os = if cfg!(target_os = "macos") {
        TargetOs::MacOs
    } else if cfg!(target_os = "windows") {
        TargetOs::Windows
    } else {
        TargetOs::Linux
    };
    let arch = if cfg!(target_arch = "aarch64") {
        TargetArch::Aarch64
    } else {
        TargetArch::X86_64
    };
    probe_plan(os, arch)
}

pub const SCREEN_CODEC_ORDER: [VideoRtpCodec; 5] = [
    VideoRtpCodec::Av1,
    VideoRtpCodec::H265,
    VideoRtpCodec::H264,
    VideoRtpCodec::Vp9,
    VideoRtpCodec::Vp8,
];

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ScreenCodecSupport {
    pub codec: VideoRtpCodec,
    pub hardware: bool,
    pub software: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RowStatus {
    pub row: ProbeRow,
    pub compiled: bool,
    pub device: bool,
}

pub struct HardwareEncoders {
    rows: Vec<RowStatus>,
    confirmed: Mutex<HashMap<ProbeRow, bool>>,
}

impl HardwareEncoders {
    pub fn detect() -> Self {
        let mut devices: HashMap<Backend, bool> = HashMap::new();
        let rows = current_plan()
            .into_iter()
            .map(|row| {
                let compiled = row.backend == Backend::VideoToolbox || encoder_present(row.encoder);
                let device = compiled
                    && *devices
                        .entry(row.backend)
                        .or_insert_with(|| device_ready(row.backend));
                RowStatus {
                    row,
                    compiled,
                    device,
                }
            })
            .collect();
        Self {
            rows,
            confirmed: Mutex::new(HashMap::new()),
        }
    }

    pub fn none() -> Self {
        Self {
            rows: Vec::new(),
            confirmed: Mutex::new(HashMap::new()),
        }
    }

    pub fn rows(&self) -> &[RowStatus] {
        &self.rows
    }

    pub fn available(&self) -> impl Iterator<Item = ProbeRow> + '_ {
        self.rows
            .iter()
            .filter(|status| status.device)
            .map(|status| status.row)
    }

    pub fn probed(&self, row: ProbeRow) -> Option<bool> {
        self.confirmed
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .get(&row)
            .copied()
    }

    pub fn is_confirmed(&self, row: ProbeRow) -> bool {
        if let Some(known) = self.probed(row) {
            return known;
        }
        let confirmed = confirm(row);
        self.confirmed
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .insert(row, confirmed);
        confirmed
    }

    pub fn screen_codecs(&self) -> Vec<ScreenCodecSupport> {
        self.screen_codecs_with(encoder_present)
    }

    pub fn screen_codecs_with(&self, software: impl Fn(&str) -> bool) -> Vec<ScreenCodecSupport> {
        SCREEN_CODEC_ORDER
            .iter()
            .filter_map(|&codec| {
                let software = encoder_name_candidates(codec)
                    .iter()
                    .any(|&name| software(name));
                let hardware = if software {
                    self.available().any(|row| row.codec == codec)
                } else {
                    self.available()
                        .filter(|row| row.codec == codec)
                        .any(|row| self.is_confirmed(row))
                };
                (software || hardware).then_some(ScreenCodecSupport {
                    codec,
                    hardware,
                    software,
                })
            })
            .collect()
    }

    pub fn confirmed(&self, codec: VideoRtpCodec) -> Vec<ProbeRow> {
        self.available()
            .filter(|row| row.codec == codec)
            .filter(|row| self.is_confirmed(*row))
            .collect()
    }
}

pub struct HardwareProbe {
    encoders: OnceLock<HardwareEncoders>,
    screen: OnceLock<Vec<ScreenCodecSupport>>,
}

pub struct SettledHardware<'a> {
    pub encoders: &'a HardwareEncoders,
    pub screen: &'a [ScreenCodecSupport],
}

impl HardwareProbe {
    #[must_use]
    pub const fn new() -> Self {
        Self {
            encoders: OnceLock::new(),
            screen: OnceLock::new(),
        }
    }

    pub fn encoders_with(&self, detect: impl FnOnce() -> HardwareEncoders) -> &HardwareEncoders {
        self.encoders.get_or_init(detect)
    }

    pub fn settle_with(&self, detect: impl FnOnce() -> HardwareEncoders) -> SettledHardware<'_> {
        let encoders = self.encoders_with(detect);
        let screen = self.screen.get_or_init(|| encoders.screen_codecs());
        SettledHardware { encoders, screen }
    }

    pub fn settled(&self) -> Option<SettledHardware<'_>> {
        Some(SettledHardware {
            encoders: self.encoders.get()?,
            screen: self.screen.get()?,
        })
    }
}

impl Default for HardwareProbe {
    fn default() -> Self {
        Self::new()
    }
}

static HARDWARE_PROBE: HardwareProbe = HardwareProbe::new();

pub fn hardware_encoders() -> &'static HardwareEncoders {
    HARDWARE_PROBE.encoders_with(HardwareEncoders::detect)
}

pub fn settle_hardware_probe() -> SettledHardware<'static> {
    HARDWARE_PROBE.settle_with(HardwareEncoders::detect)
}

pub fn settled_hardware_probe() -> Option<SettledHardware<'static>> {
    HARDWARE_PROBE.settled()
}

pub fn start_hardware_probe() {
    static STARTED: Once = Once::new();
    STARTED.call_once(|| {
        let spawned = thread::Builder::new()
            .name("fluxer-voice-hw-probe".to_owned())
            .spawn(|| {
                settle_hardware_probe();
            });
        if spawned.is_err() {
            settle_hardware_probe();
        }
    });
}

fn device_ready(backend: Backend) -> bool {
    match backend.device_type() {
        Some(device_type) => create_device(device_type).is_ok(),
        None => backend == Backend::VideoToolbox,
    }
}

fn probe_settings(codec: VideoRtpCodec) -> EncodeSettings {
    EncodeSettings {
        codec,
        width: PROBE_WIDTH,
        height: PROBE_HEIGHT,
        frame_rate: PROBE_FRAME_RATE,
        bitrate_bps: PROBE_BITRATE_BPS,
        color: ColorMetadata::bt709_limited(),
    }
}

fn confirm(row: ProbeRow) -> bool {
    #[cfg(target_os = "macos")]
    if row.backend == Backend::VideoToolbox {
        let probe = super::vt::videotoolbox_bitstream_probe();
        return match row.codec {
            VideoRtpCodec::H264 => probe.h264,
            VideoRtpCodec::H265 => probe.h265,
            _ => false,
        };
    }
    let Ok(mut encoder) = FfmpegEncoder::open(row.encoder, row.backend, probe_settings(row.codec))
    else {
        return false;
    };
    let encoder: &mut dyn ScreenEncoder = &mut encoder;
    encode_synthetic_keyframe(encoder).unwrap_or(false)
}
