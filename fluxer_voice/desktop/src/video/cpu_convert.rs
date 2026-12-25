// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ffi::c_int;
use std::ptr::{self, NonNull};

use ffmpeg_sys_next as ff;

use crate::video::format::{VideoRect, aspect_fit_rect};
use crate::video::lease::{ColorMatrix, ColorMetadata, ColorRange};

pub const CPU_CONVERT_DIMENSION_MAX: u32 = 16_384;

const BGRA_BYTES_PER_PIXEL: usize = 4;
const SWS_COLOR_SHIFT: c_int = 1 << 16;
const SWS_RANGE_FULL: c_int = 1;
const SWS_RANGE_LIMITED: c_int = 0;
const AREA_DOWNSCALE_FACTOR: u32 = 2;
const CHROMA_NEUTRAL: u8 = 128;
const LUMA_BLACK_LIMITED: u8 = 16;
const LUMA_BLACK_FULL: u8 = 0;
const BGRA_OPAQUE_BLACK: [u8; 4] = [0, 0, 0, 255];

#[derive(Debug, Clone, Copy)]
pub struct BgraSource<'a> {
    pub pixels: &'a [u8],
    pub stride: usize,
    pub width: u32,
    pub height: u32,
}

pub struct Nv12Output<'a> {
    pub y: &'a mut [u8],
    pub y_stride: usize,
    pub uv: &'a mut [u8],
    pub uv_stride: usize,
    pub color: ColorMetadata,
}

pub enum CpuOutput<'a> {
    Nv12(Nv12Output<'a>),
    Bgra { pixels: &'a mut [u8], stride: usize },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CpuConvertError {
    Dimensions {
        width: u32,
        height: u32,
    },
    StrideTooSmall {
        plane: usize,
        stride: usize,
        row_bytes: usize,
    },
    PlaneTooSmall {
        plane: usize,
        len: usize,
        need: usize,
    },
    Scaler,
    Scale {
        rows: i32,
    },
}

impl std::fmt::Display for CpuConvertError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Dimensions { width, height } => {
                write!(formatter, "CPU conversion size {width}x{height} is invalid")
            }
            Self::StrideTooSmall {
                plane,
                stride,
                row_bytes,
            } => write!(
                formatter,
                "CPU conversion plane {plane} stride {stride} is below its row of {row_bytes} bytes"
            ),
            Self::PlaneTooSmall { plane, len, need } => write!(
                formatter,
                "CPU conversion plane {plane} holds {len} bytes, {need} needed"
            ),
            Self::Scaler => write!(formatter, "libswscale refused the CPU conversion scaler"),
            Self::Scale { rows } => {
                write!(formatter, "libswscale wrote {rows} CPU conversion rows")
            }
        }
    }
}

impl std::error::Error for CpuConvertError {}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum OutputKind {
    Nv12(ColorMetadata),
    Bgra,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct ScalerKey {
    source_width: u32,
    source_height: u32,
    target_width: u32,
    target_height: u32,
    output: OutputKind,
}

struct Scaler {
    context: NonNull<ff::SwsContext>,
    key: ScalerKey,
}

impl Drop for Scaler {
    fn drop(&mut self) {
        unsafe { ff::sws_freeContext(self.context.as_ptr()) };
    }
}

#[derive(Default)]
pub struct CpuFrameConverter {
    scaler: Option<Scaler>,
}

unsafe impl Send for CpuFrameConverter {}

impl CpuFrameConverter {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn convert(
        &mut self,
        source: BgraSource<'_>,
        output_width: u32,
        output_height: u32,
        output: CpuOutput<'_>,
    ) -> Result<(), CpuConvertError> {
        check_source(source)?;
        check_output_size(output_width, output_height)?;
        let rect = aspect_fit_rect(source.width, source.height, output_width, output_height);
        let kind = match &output {
            CpuOutput::Nv12(nv12) => OutputKind::Nv12(nv12.color),
            CpuOutput::Bgra { .. } => OutputKind::Bgra,
        };
        let key = ScalerKey {
            source_width: source.width,
            source_height: source.height,
            target_width: rect.width(),
            target_height: rect.height(),
            output: kind,
        };
        let (planes, strides) = match output {
            CpuOutput::Nv12(nv12) => nv12_target(nv12, output_width, output_height, rect)?,
            CpuOutput::Bgra { pixels, stride } => {
                bgra_target(pixels, stride, output_width, output_height, rect)?
            }
        };
        let context = self.prepare(key)?;
        let source_planes: [*const u8; 4] = [
            source.pixels.as_ptr(),
            ptr::null(),
            ptr::null(),
            ptr::null(),
        ];
        let source_strides: [c_int; 4] = [c_stride(source.stride)?, 0, 0, 0];
        let source_height = c_int::try_from(source.height).map_err(|_| dimensions(source))?;
        let rows = unsafe {
            ff::sws_scale(
                context.as_ptr(),
                source_planes.as_ptr(),
                source_strides.as_ptr(),
                0,
                source_height,
                planes.as_ptr(),
                strides.as_ptr(),
            )
        };
        let expected = c_int::try_from(rect.height()).map_err(|_| CpuConvertError::Scaler)?;
        if rows != expected {
            return Err(CpuConvertError::Scale { rows });
        }
        Ok(())
    }

    fn prepare(&mut self, key: ScalerKey) -> Result<NonNull<ff::SwsContext>, CpuConvertError> {
        if let Some(scaler) = &self.scaler
            && scaler.key == key
        {
            return Ok(scaler.context);
        }
        self.scaler = None;
        let dimension = |value: u32| c_int::try_from(value).map_err(|_| CpuConvertError::Scaler);
        let output_format = match key.output {
            OutputKind::Nv12(_) => ff::AVPixelFormat::AV_PIX_FMT_NV12,
            OutputKind::Bgra => ff::AVPixelFormat::AV_PIX_FMT_BGRA,
        };
        let context = unsafe {
            ff::sws_getContext(
                dimension(key.source_width)?,
                dimension(key.source_height)?,
                ff::AVPixelFormat::AV_PIX_FMT_BGRA,
                dimension(key.target_width)?,
                dimension(key.target_height)?,
                output_format,
                scaler_flags(key),
                ptr::null_mut(),
                ptr::null_mut(),
                ptr::null(),
            )
        };
        let context = NonNull::new(context).ok_or(CpuConvertError::Scaler)?;
        let scaler = Scaler { context, key };
        if let OutputKind::Nv12(color) = key.output {
            apply_colorspace(&scaler, color)?;
        }
        let prepared = scaler.context;
        self.scaler = Some(scaler);
        Ok(prepared)
    }
}

fn dimensions(source: BgraSource<'_>) -> CpuConvertError {
    CpuConvertError::Dimensions {
        width: source.width,
        height: source.height,
    }
}

fn check_source(source: BgraSource<'_>) -> Result<(), CpuConvertError> {
    if source.width == 0
        || source.height == 0
        || source.width > CPU_CONVERT_DIMENSION_MAX
        || source.height > CPU_CONVERT_DIMENSION_MAX
    {
        return Err(dimensions(source));
    }
    let row_bytes = source.width as usize * BGRA_BYTES_PER_PIXEL;
    check_plane(
        0,
        source.pixels.len(),
        source.stride,
        row_bytes,
        source.height as usize,
    )
}

fn check_output_size(width: u32, height: u32) -> Result<(), CpuConvertError> {
    if width < 2
        || height < 2
        || !width.is_multiple_of(2)
        || !height.is_multiple_of(2)
        || width > CPU_CONVERT_DIMENSION_MAX
        || height > CPU_CONVERT_DIMENSION_MAX
    {
        return Err(CpuConvertError::Dimensions { width, height });
    }
    Ok(())
}

fn check_plane(
    plane: usize,
    len: usize,
    stride: usize,
    row_bytes: usize,
    rows: usize,
) -> Result<(), CpuConvertError> {
    assert!(rows > 0);
    if stride < row_bytes {
        return Err(CpuConvertError::StrideTooSmall {
            plane,
            stride,
            row_bytes,
        });
    }
    let need = (rows - 1) * stride + row_bytes;
    if len < need {
        return Err(CpuConvertError::PlaneTooSmall { plane, len, need });
    }
    Ok(())
}

fn c_stride(stride: usize) -> Result<c_int, CpuConvertError> {
    c_int::try_from(stride).map_err(|_| CpuConvertError::Scaler)
}

fn fill_rows(plane: &mut [u8], stride: usize, row_bytes: usize, rows: usize, pattern: &[u8]) {
    assert!(!pattern.is_empty() && row_bytes.is_multiple_of(pattern.len()));
    for row in 0..rows {
        let start = row * stride;
        for chunk in plane[start..start + row_bytes].chunks_exact_mut(pattern.len()) {
            chunk.copy_from_slice(pattern);
        }
    }
}

fn nv12_target(
    output: Nv12Output<'_>,
    width: u32,
    height: u32,
    rect: VideoRect,
) -> Result<([*mut u8; 4], [c_int; 4]), CpuConvertError> {
    let Nv12Output {
        y,
        y_stride,
        uv,
        uv_stride,
        color,
    } = output;
    let width = width as usize;
    let height = height as usize;
    check_plane(0, y.len(), y_stride, width, height)?;
    check_plane(1, uv.len(), uv_stride, width, height / 2)?;
    let black = match color.range {
        ColorRange::Limited => LUMA_BLACK_LIMITED,
        ColorRange::Full => LUMA_BLACK_FULL,
    };
    fill_rows(y, y_stride, width, height, &[black]);
    fill_rows(uv, uv_stride, width, height / 2, &[CHROMA_NEUTRAL]);
    assert!(rect.left.is_multiple_of(2) && rect.top.is_multiple_of(2));
    let left = rect.left as usize;
    let top = rect.top as usize;
    let y_offset = top * y_stride + left;
    let uv_offset = (top / 2) * uv_stride + left;
    let planes = [
        y[y_offset..].as_mut_ptr(),
        uv[uv_offset..].as_mut_ptr(),
        ptr::null_mut(),
        ptr::null_mut(),
    ];
    Ok((planes, [c_stride(y_stride)?, c_stride(uv_stride)?, 0, 0]))
}

fn bgra_target(
    pixels: &mut [u8],
    stride: usize,
    width: u32,
    height: u32,
    rect: VideoRect,
) -> Result<([*mut u8; 4], [c_int; 4]), CpuConvertError> {
    let row_bytes = width as usize * BGRA_BYTES_PER_PIXEL;
    check_plane(0, pixels.len(), stride, row_bytes, height as usize)?;
    fill_rows(
        pixels,
        stride,
        row_bytes,
        height as usize,
        &BGRA_OPAQUE_BLACK,
    );
    let offset = rect.top as usize * stride + rect.left as usize * BGRA_BYTES_PER_PIXEL;
    let planes = [
        pixels[offset..].as_mut_ptr(),
        ptr::null_mut(),
        ptr::null_mut(),
        ptr::null_mut(),
    ];
    Ok((planes, [c_stride(stride)?, 0, 0, 0]))
}

fn scaler_flags(key: ScalerKey) -> c_int {
    let base = if key.source_width >= key.target_width * AREA_DOWNSCALE_FACTOR
        || key.source_height >= key.target_height * AREA_DOWNSCALE_FACTOR
    {
        ff::SwsFlags::SWS_AREA as c_int
    } else {
        ff::SwsFlags::SWS_BICUBIC as c_int
    };
    base | ff::SwsFlags::SWS_FULL_CHR_H_INP as c_int | ff::SwsFlags::SWS_ACCURATE_RND as c_int
}

fn apply_colorspace(scaler: &Scaler, color: ColorMetadata) -> Result<(), CpuConvertError> {
    let colorspace = match color.matrix {
        ColorMatrix::Bt709 => ff::SWS_CS_ITU709,
        ColorMatrix::Bt601 => ff::SWS_CS_ITU601,
        ColorMatrix::Bt2020Ncl => ff::SWS_CS_BT2020,
    };
    let output_range = match color.range {
        ColorRange::Limited => SWS_RANGE_LIMITED,
        ColorRange::Full => SWS_RANGE_FULL,
    };
    let applied = unsafe {
        let coefficients = ff::sws_getCoefficients(colorspace as c_int);
        ff::sws_setColorspaceDetails(
            scaler.context.as_ptr(),
            coefficients,
            SWS_RANGE_FULL,
            coefficients,
            output_range,
            0,
            SWS_COLOR_SHIFT,
            SWS_COLOR_SHIFT,
        )
    };
    if applied < 0 {
        return Err(CpuConvertError::Scaler);
    }
    Ok(())
}
