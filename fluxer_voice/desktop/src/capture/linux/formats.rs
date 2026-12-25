// SPDX-License-Identifier: AGPL-3.0-or-later

const fn fourcc(bytes: [u8; 4]) -> u32 {
    u32::from_le_bytes(bytes)
}

pub const DRM_FORMAT_NV12: u32 = fourcc(*b"NV12");
pub const DRM_FORMAT_XRGB8888: u32 = fourcc(*b"XR24");
pub const DRM_FORMAT_ARGB8888: u32 = fourcc(*b"AR24");
pub const DRM_FORMAT_XBGR8888: u32 = fourcc(*b"XB24");
pub const DRM_FORMAT_ABGR8888: u32 = fourcc(*b"AB24");
pub const DRM_FORMAT_MOD_LINEAR: u64 = 0;
pub const DRM_FORMAT_MOD_INVALID: u64 = (1_u64 << 56) - 1;
pub const DRM_MODIFIERS_BASELINE: [u64; 2] = [DRM_FORMAT_MOD_LINEAR, DRM_FORMAT_MOD_INVALID];
pub const DMABUF_MODIFIERS_PER_FORMAT_MAX: usize = 16;
pub const DMABUF_PLANES_MAX: usize = 4;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CaptureFormat {
    Nv12,
    Bgrx,
    Bgra,
    Rgbx,
    Rgba,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RgbLayout {
    pub red: usize,
    pub green: usize,
    pub blue: usize,
}

impl CaptureFormat {
    pub const ALL: [Self; 5] = [Self::Nv12, Self::Bgrx, Self::Bgra, Self::Rgbx, Self::Rgba];

    pub const fn drm_fourcc(self) -> u32 {
        match self {
            Self::Nv12 => DRM_FORMAT_NV12,
            Self::Bgrx => DRM_FORMAT_XRGB8888,
            Self::Bgra => DRM_FORMAT_ARGB8888,
            Self::Rgbx => DRM_FORMAT_XBGR8888,
            Self::Rgba => DRM_FORMAT_ABGR8888,
        }
    }

    pub const fn label(self) -> &'static str {
        match self {
            Self::Nv12 => "nv12",
            Self::Bgrx => "bgrx",
            Self::Bgra => "bgra",
            Self::Rgbx => "rgbx",
            Self::Rgba => "rgba",
        }
    }

    pub const fn plane_count(self) -> usize {
        match self {
            Self::Nv12 => 2,
            Self::Bgrx | Self::Bgra | Self::Rgbx | Self::Rgba => 1,
        }
    }

    pub const fn rgb_layout(self) -> Option<RgbLayout> {
        match self {
            Self::Nv12 => None,
            Self::Bgrx | Self::Bgra => Some(RgbLayout {
                red: 2,
                green: 1,
                blue: 0,
            }),
            Self::Rgbx | Self::Rgba => Some(RgbLayout {
                red: 0,
                green: 1,
                blue: 2,
            }),
        }
    }

    pub const fn plane_min_stride(self, plane: usize, width: u32) -> Option<u32> {
        match (self, plane) {
            (Self::Nv12, 0 | 1) => Some(width),
            (Self::Bgrx | Self::Bgra | Self::Rgbx | Self::Rgba, 0) => width.checked_mul(4),
            _ => None,
        }
    }

    pub const fn plane_rows(self, plane: usize, height: u32) -> Option<u32> {
        match (self, plane) {
            (Self::Nv12, 0) => Some(height),
            (Self::Nv12, 1) => Some(height / 2),
            (Self::Bgrx | Self::Bgra | Self::Rgbx | Self::Rgba, 0) => Some(height),
            _ => None,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct DmabufFormat {
    pub format: CaptureFormat,
    pub modifiers: Vec<u64>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DmabufPolicy {
    Disabled,
    Formats(Vec<DmabufFormat>),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct InvalidDmabufPolicy(pub &'static str);

impl std::fmt::Display for InvalidDmabufPolicy {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "invalid DMA-BUF policy: {}", self.0)
    }
}

impl std::error::Error for InvalidDmabufPolicy {}

impl DmabufPolicy {
    pub fn baseline() -> Self {
        Self::Formats(
            CaptureFormat::ALL
                .iter()
                .map(|format| DmabufFormat {
                    format: *format,
                    modifiers: DRM_MODIFIERS_BASELINE.to_vec(),
                })
                .collect(),
        )
    }

    pub fn validate(&self) -> Result<(), InvalidDmabufPolicy> {
        let Self::Formats(formats) = self else {
            return Ok(());
        };
        if formats.is_empty() {
            return Err(InvalidDmabufPolicy("no format"));
        }
        for (index, entry) in formats.iter().enumerate() {
            if formats[..index]
                .iter()
                .any(|prior| prior.format == entry.format)
            {
                return Err(InvalidDmabufPolicy("duplicate format"));
            }
            if entry.modifiers.is_empty() {
                return Err(InvalidDmabufPolicy("a format has no modifier"));
            }
            if entry.modifiers.len() > DMABUF_MODIFIERS_PER_FORMAT_MAX {
                return Err(InvalidDmabufPolicy("a format has too many modifiers"));
            }
            for (position, modifier) in entry.modifiers.iter().enumerate() {
                if entry.modifiers[..position].contains(modifier) {
                    return Err(InvalidDmabufPolicy("duplicate modifier"));
                }
            }
        }
        Ok(())
    }

    pub fn modifiers_for(&self, format: CaptureFormat) -> Option<&[u64]> {
        let Self::Formats(formats) = self else {
            return None;
        };
        formats
            .iter()
            .find(|entry| entry.format == format)
            .map(|entry| entry.modifiers.as_slice())
    }

    pub fn offers(&self) -> Vec<FormatOffer> {
        let mut offers = Vec::with_capacity(CaptureFormat::ALL.len() * 2);
        for format in CaptureFormat::ALL {
            if self.modifiers_for(format).is_some() {
                offers.push(FormatOffer {
                    format,
                    dmabuf: true,
                });
            }
        }
        for format in CaptureFormat::ALL {
            offers.push(FormatOffer {
                format,
                dmabuf: false,
            });
        }
        offers
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FormatOffer {
    pub format: CaptureFormat,
    pub dmabuf: bool,
}

pub fn modifier_to_spa(modifier: u64) -> i64 {
    i64::from_ne_bytes(modifier.to_ne_bytes())
}

pub fn modifier_from_spa(value: i64) -> u64 {
    u64::from_ne_bytes(value.to_ne_bytes())
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BufferTransport {
    MappedMemory,
    Dmabuf,
}

impl BufferTransport {
    pub const fn label(self) -> &'static str {
        match self {
            Self::MappedMemory => "mapped-memory",
            Self::Dmabuf => "dmabuf",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DataKind {
    MemPtr,
    MemFd,
    DmaBuf,
    Other,
}

pub fn resolve_transport(kinds: &[DataKind]) -> Option<BufferTransport> {
    let first = kinds.first()?;
    if *first == DataKind::DmaBuf {
        if kinds.iter().all(|kind| *kind == DataKind::DmaBuf) && kinds.len() <= DMABUF_PLANES_MAX {
            return Some(BufferTransport::Dmabuf);
        }
        return None;
    }
    if kinds.len() != 1 {
        return None;
    }
    match first {
        DataKind::MemPtr | DataKind::MemFd => Some(BufferTransport::MappedMemory),
        DataKind::DmaBuf | DataKind::Other => None,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColorPrimaries {
    Unspecified,
    Bt709,
    Bt601,
    Bt2020,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColorTransfer {
    Unspecified,
    Bt709,
    Srgb,
    Pq,
    Hlg,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColorMatrix {
    Unspecified,
    Bt709,
    Bt601,
    Bt2020Ncl,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ColorRange {
    Unspecified,
    Limited,
    Full,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FrameColor {
    pub primaries: ColorPrimaries,
    pub transfer: ColorTransfer,
    pub matrix: ColorMatrix,
    pub range: ColorRange,
}

impl FrameColor {
    pub const fn srgb() -> Self {
        Self {
            primaries: ColorPrimaries::Bt709,
            transfer: ColorTransfer::Srgb,
            matrix: ColorMatrix::Unspecified,
            range: ColorRange::Full,
        }
    }

    pub const fn bt709_limited() -> Self {
        Self {
            primaries: ColorPrimaries::Bt709,
            transfer: ColorTransfer::Bt709,
            matrix: ColorMatrix::Bt709,
            range: ColorRange::Limited,
        }
    }

    pub const fn is_hdr(self) -> bool {
        matches!(self.transfer, ColorTransfer::Pq | ColorTransfer::Hlg)
    }

    pub const fn is_wide_gamut(self) -> bool {
        matches!(self.primaries, ColorPrimaries::Bt2020)
    }
}

const SPA_TRANSFER_BT709: u32 = 5;
const SPA_TRANSFER_SRGB: u32 = 7;
const SPA_TRANSFER_BT2020_12: u32 = 11;
const SPA_TRANSFER_BT2020_10: u32 = 13;
const SPA_TRANSFER_SMPTE2084: u32 = 14;
const SPA_TRANSFER_ARIB_STD_B67: u32 = 15;
const SPA_PRIMARIES_BT709: u32 = 1;
const SPA_PRIMARIES_BT470BG: u32 = 3;
const SPA_PRIMARIES_SMPTE170M: u32 = 4;
const SPA_PRIMARIES_BT2020: u32 = 7;
const SPA_MATRIX_BT709: u32 = 3;
const SPA_MATRIX_BT601: u32 = 4;
const SPA_MATRIX_BT2020: u32 = 6;
const SPA_RANGE_FULL: u32 = 1;
const SPA_RANGE_LIMITED: u32 = 2;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SpaColorimetry {
    pub primaries: u32,
    pub transfer: u32,
    pub matrix: u32,
    pub range: u32,
}

pub const fn frame_color_from_spa(colorimetry: SpaColorimetry) -> FrameColor {
    FrameColor {
        primaries: match colorimetry.primaries {
            SPA_PRIMARIES_BT2020 => ColorPrimaries::Bt2020,
            SPA_PRIMARIES_BT709 => ColorPrimaries::Bt709,
            SPA_PRIMARIES_BT470BG | SPA_PRIMARIES_SMPTE170M => ColorPrimaries::Bt601,
            _ => ColorPrimaries::Unspecified,
        },
        transfer: match colorimetry.transfer {
            SPA_TRANSFER_SMPTE2084 => ColorTransfer::Pq,
            SPA_TRANSFER_ARIB_STD_B67 => ColorTransfer::Hlg,
            SPA_TRANSFER_BT709 | SPA_TRANSFER_BT2020_10 | SPA_TRANSFER_BT2020_12 => {
                ColorTransfer::Bt709
            }
            SPA_TRANSFER_SRGB => ColorTransfer::Srgb,
            _ => ColorTransfer::Unspecified,
        },
        matrix: match colorimetry.matrix {
            SPA_MATRIX_BT2020 => ColorMatrix::Bt2020Ncl,
            SPA_MATRIX_BT709 => ColorMatrix::Bt709,
            SPA_MATRIX_BT601 => ColorMatrix::Bt601,
            _ => ColorMatrix::Unspecified,
        },
        range: match colorimetry.range {
            SPA_RANGE_FULL => ColorRange::Full,
            SPA_RANGE_LIMITED => ColorRange::Limited,
            _ => ColorRange::Unspecified,
        },
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SourceColor {
    Sdr(FrameColor),
    ToneMapped(FrameColor),
}

impl SourceColor {
    pub const fn encoded(self) -> FrameColor {
        match self {
            Self::Sdr(color) => color,
            Self::ToneMapped(_) => FrameColor::bt709_limited(),
        }
    }

    pub const fn tone_map(self) -> Option<FrameColor> {
        match self {
            Self::Sdr(_) => None,
            Self::ToneMapped(source) => Some(source),
        }
    }
}

pub fn source_color(format: CaptureFormat, spa: FrameColor) -> SourceColor {
    if spa.is_hdr() || spa.is_wide_gamut() {
        return SourceColor::ToneMapped(spa);
    }
    match format {
        CaptureFormat::Nv12 => SourceColor::Sdr(spa),
        CaptureFormat::Bgrx | CaptureFormat::Bgra | CaptureFormat::Rgbx | CaptureFormat::Rgba => {
            SourceColor::Sdr(FrameColor::srgb())
        }
    }
}
