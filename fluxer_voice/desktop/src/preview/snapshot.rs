// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ffi::c_int;
use std::ptr::{self, NonNull};
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::{Duration, Instant};

use ffmpeg_sys_next as ff;
use parking_lot::Mutex;

use crate::video::lease::{ColorMatrix, ColorRange};

pub const SNAPSHOT_MAX_EDGE: u32 = 640;
pub const SNAPSHOT_SOURCE_DIMENSION_MAX: u32 = 8192;
pub const SNAPSHOT_INTERVAL_MIN: Duration = Duration::from_millis(200);

const RGBA_BYTES_PER_PIXEL: usize = 4;
const PACKED_BYTES_PER_PIXEL: usize = 4;
const SWS_COLOR_SHIFT: c_int = 1 << 16;
const SWS_RANGE_FULL: c_int = 1;
const SWS_RANGE_LIMITED: c_int = 0;
const AREA_DOWNSCALE_FACTOR: u32 = 2;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SnapshotPixels<'a> {
    Nv12 {
        y: &'a [u8],
        y_stride: usize,
        uv: &'a [u8],
        uv_stride: usize,
    },
    Bgrx {
        data: &'a [u8],
        stride: usize,
    },
    Rgbx {
        data: &'a [u8],
        stride: usize,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SnapshotSource<'a> {
    pub width: u32,
    pub height: u32,
    pub pixels: SnapshotPixels<'a>,
    pub matrix: ColorMatrix,
    pub range: ColorRange,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RgbaSnapshot {
    pub width: u32,
    pub height: u32,
    pub rgba: Vec<u8>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SnapshotError {
    MaxEdge(u32),
    Dimensions {
        width: u32,
        height: u32,
    },
    PlaneTooSmall {
        plane: usize,
        len: usize,
        need: usize,
    },
    StrideTooSmall {
        plane: usize,
        stride: usize,
        row_bytes: usize,
    },
    Scaler,
    Scale {
        rows: i32,
    },
    Superseded,
    NoFrame,
    GpuOnly,
    UnsupportedFormat(u32),
    Readback(i32),
}

impl std::fmt::Display for SnapshotError {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::MaxEdge(edge) => write!(
                formatter,
                "snapshot edge {edge} is outside 1 to {SNAPSHOT_MAX_EDGE}"
            ),
            Self::Dimensions { width, height } => {
                write!(
                    formatter,
                    "snapshot source {width}x{height} is out of range"
                )
            }
            Self::PlaneTooSmall { plane, len, need } => write!(
                formatter,
                "snapshot plane {plane} holds {len} bytes, {need} needed"
            ),
            Self::StrideTooSmall {
                plane,
                stride,
                row_bytes,
            } => write!(
                formatter,
                "snapshot plane {plane} stride {stride} is below its row of {row_bytes} bytes"
            ),
            Self::Scaler => write!(formatter, "libswscale refused the snapshot scaler"),
            Self::Scale { rows } => write!(formatter, "libswscale wrote {rows} snapshot rows"),
            Self::Superseded => write!(formatter, "a newer snapshot request replaced this one"),
            Self::NoFrame => write!(formatter, "no captured frame is available"),
            Self::GpuOnly => write!(formatter, "the frame lives in a tiled GPU buffer"),
            Self::UnsupportedFormat(format) => {
                write!(formatter, "pixel format {format:#x} cannot be snapshotted")
            }
            Self::Readback(status) => write!(formatter, "frame readback failed with {status}"),
        }
    }
}

impl std::error::Error for SnapshotError {}

pub fn snapshot_size(width: u32, height: u32, max_edge: u32) -> Result<(u32, u32), SnapshotError> {
    if max_edge == 0 || max_edge > SNAPSHOT_MAX_EDGE {
        return Err(SnapshotError::MaxEdge(max_edge));
    }
    if width == 0
        || height == 0
        || width > SNAPSHOT_SOURCE_DIMENSION_MAX
        || height > SNAPSHOT_SOURCE_DIMENSION_MAX
    {
        return Err(SnapshotError::Dimensions { width, height });
    }
    let long_edge = width.max(height);
    if long_edge <= max_edge {
        return Ok((width, height));
    }
    let scale = |edge: u32| -> u32 {
        let scaled = (u64::from(edge) * u64::from(max_edge) + u64::from(long_edge) / 2)
            / u64::from(long_edge);
        u32::try_from(scaled)
            .expect("a scaled edge fits the source edge")
            .max(1)
    };
    let fitted = (scale(width), scale(height));
    assert!(fitted.0.max(fitted.1) <= max_edge);
    Ok(fitted)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct ScalerKey {
    source_format: ff::AVPixelFormat,
    width: u32,
    height: u32,
    output_width: u32,
    output_height: u32,
    matrix: ColorMatrix,
    range: ColorRange,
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
pub struct ScreenSnapshotter {
    scaler: Option<Scaler>,
}

unsafe impl Send for ScreenSnapshotter {}

struct SourcePlanes {
    format: ff::AVPixelFormat,
    data: [*const u8; 4],
    strides: [c_int; 4],
}

impl ScreenSnapshotter {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn snapshot(
        &mut self,
        source: &SnapshotSource<'_>,
        max_edge: u32,
    ) -> Result<RgbaSnapshot, SnapshotError> {
        let (output_width, output_height) = snapshot_size(source.width, source.height, max_edge)?;
        let planes = source_planes(source)?;
        let key = ScalerKey {
            source_format: planes.format,
            width: source.width,
            height: source.height,
            output_width,
            output_height,
            matrix: source.matrix,
            range: source.range,
        };
        let context = self.prepare(key)?;
        let output_stride = output_width as usize * RGBA_BYTES_PER_PIXEL;
        let mut rgba = vec![0_u8; output_stride * output_height as usize];
        let output_planes: [*mut u8; 4] = [
            rgba.as_mut_ptr(),
            ptr::null_mut(),
            ptr::null_mut(),
            ptr::null_mut(),
        ];
        let output_strides: [c_int; 4] = [
            c_int::try_from(output_stride).expect("a snapshot row fits c_int"),
            0,
            0,
            0,
        ];
        let source_height = c_int::try_from(source.height).expect("a checked height fits c_int");
        let rows = unsafe {
            ff::sws_scale(
                context.as_ptr(),
                planes.data.as_ptr(),
                planes.strides.as_ptr(),
                0,
                source_height,
                output_planes.as_ptr(),
                output_strides.as_ptr(),
            )
        };
        if rows != c_int::try_from(output_height).expect("a snapshot height fits c_int") {
            return Err(SnapshotError::Scale { rows });
        }
        Ok(RgbaSnapshot {
            width: output_width,
            height: output_height,
            rgba,
        })
    }

    fn prepare(&mut self, key: ScalerKey) -> Result<NonNull<ff::SwsContext>, SnapshotError> {
        if let Some(scaler) = &self.scaler
            && scaler.key == key
        {
            return Ok(scaler.context);
        }
        self.scaler = None;
        let dimension = |value: u32| c_int::try_from(value).expect("a checked edge fits c_int");
        let flags = scaler_flags(key);
        let context = unsafe {
            ff::sws_getContext(
                dimension(key.width),
                dimension(key.height),
                key.source_format,
                dimension(key.output_width),
                dimension(key.output_height),
                ff::AVPixelFormat::AV_PIX_FMT_RGBA,
                flags,
                ptr::null_mut(),
                ptr::null_mut(),
                ptr::null(),
            )
        };
        let context = NonNull::new(context).ok_or(SnapshotError::Scaler)?;
        let scaler = Scaler { context, key };
        apply_colorspace(&scaler)?;
        let prepared = scaler.context;
        self.scaler = Some(scaler);
        Ok(prepared)
    }
}

fn scaler_flags(key: ScalerKey) -> c_int {
    let base = if key.width >= key.output_width * AREA_DOWNSCALE_FACTOR
        || key.height >= key.output_height * AREA_DOWNSCALE_FACTOR
    {
        ff::SwsFlags::SWS_AREA as c_int
    } else {
        ff::SwsFlags::SWS_BICUBIC as c_int
    };
    base | ff::SwsFlags::SWS_FULL_CHR_H_INT as c_int | ff::SwsFlags::SWS_FULL_CHR_H_INP as c_int
}

fn apply_colorspace(scaler: &Scaler) -> Result<(), SnapshotError> {
    let key = scaler.key;
    let packed_rgb = matches!(
        key.source_format,
        ff::AVPixelFormat::AV_PIX_FMT_BGR0 | ff::AVPixelFormat::AV_PIX_FMT_RGB0
    );
    let colorspace = match key.matrix {
        ColorMatrix::Bt709 => ff::SWS_CS_ITU709,
        ColorMatrix::Bt601 => ff::SWS_CS_ITU601,
        ColorMatrix::Bt2020Ncl => ff::SWS_CS_BT2020,
    };
    let source_range = if packed_rgb || key.range == ColorRange::Full {
        SWS_RANGE_FULL
    } else {
        SWS_RANGE_LIMITED
    };
    let applied = unsafe {
        let coefficients = ff::sws_getCoefficients(colorspace as c_int);
        ff::sws_setColorspaceDetails(
            scaler.context.as_ptr(),
            coefficients,
            source_range,
            coefficients,
            SWS_RANGE_FULL,
            0,
            SWS_COLOR_SHIFT,
            SWS_COLOR_SHIFT,
        )
    };
    if applied < 0 {
        return Err(SnapshotError::Scaler);
    }
    Ok(())
}

fn source_planes(source: &SnapshotSource<'_>) -> Result<SourcePlanes, SnapshotError> {
    let width = source.width as usize;
    let height = source.height as usize;
    match source.pixels {
        SnapshotPixels::Nv12 {
            y,
            y_stride,
            uv,
            uv_stride,
        } => {
            if !source.width.is_multiple_of(2) || !source.height.is_multiple_of(2) {
                return Err(SnapshotError::Dimensions {
                    width: source.width,
                    height: source.height,
                });
            }
            check_plane(0, y, y_stride, width, height)?;
            check_plane(1, uv, uv_stride, width, height / 2)?;
            Ok(SourcePlanes {
                format: ff::AVPixelFormat::AV_PIX_FMT_NV12,
                data: [y.as_ptr(), uv.as_ptr(), ptr::null(), ptr::null()],
                strides: [
                    stride_c_int(0, y_stride, width)?,
                    stride_c_int(1, uv_stride, width)?,
                    0,
                    0,
                ],
            })
        }
        SnapshotPixels::Bgrx { data, stride } | SnapshotPixels::Rgbx { data, stride } => {
            let row_bytes = width * PACKED_BYTES_PER_PIXEL;
            check_plane(0, data, stride, row_bytes, height)?;
            let format = if matches!(source.pixels, SnapshotPixels::Bgrx { .. }) {
                ff::AVPixelFormat::AV_PIX_FMT_BGR0
            } else {
                ff::AVPixelFormat::AV_PIX_FMT_RGB0
            };
            Ok(SourcePlanes {
                format,
                data: [data.as_ptr(), ptr::null(), ptr::null(), ptr::null()],
                strides: [stride_c_int(0, stride, row_bytes)?, 0, 0, 0],
            })
        }
    }
}

fn check_plane(
    plane: usize,
    data: &[u8],
    stride: usize,
    row_bytes: usize,
    rows: usize,
) -> Result<(), SnapshotError> {
    if stride < row_bytes {
        return Err(SnapshotError::StrideTooSmall {
            plane,
            stride,
            row_bytes,
        });
    }
    let need = stride
        .checked_mul(rows - 1)
        .and_then(|bytes| bytes.checked_add(row_bytes))
        .ok_or(SnapshotError::PlaneTooSmall {
            plane,
            len: data.len(),
            need: usize::MAX,
        })?;
    if data.len() < need {
        return Err(SnapshotError::PlaneTooSmall {
            plane,
            len: data.len(),
            need,
        });
    }
    Ok(())
}

fn stride_c_int(plane: usize, stride: usize, row_bytes: usize) -> Result<c_int, SnapshotError> {
    c_int::try_from(stride).map_err(|_| SnapshotError::StrideTooSmall {
        plane,
        stride,
        row_bytes,
    })
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SnapshotRequest {
    pub request_id: u64,
    pub max_edge: u32,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SnapshotOutcome {
    pub request_id: u64,
    pub result: Result<RgbaSnapshot, SnapshotError>,
}

struct TapState {
    pending: Option<SnapshotRequest>,
    served_at: Option<Instant>,
}

pub struct SnapshotTap {
    armed: AtomicBool,
    state: Mutex<TapState>,
}

impl Default for SnapshotTap {
    fn default() -> Self {
        Self::new()
    }
}

impl SnapshotTap {
    pub fn new() -> Self {
        Self {
            armed: AtomicBool::new(false),
            state: Mutex::new(TapState {
                pending: None,
                served_at: None,
            }),
        }
    }

    pub fn request(
        &self,
        request: SnapshotRequest,
    ) -> Result<Option<SnapshotOutcome>, SnapshotError> {
        if request.max_edge == 0 || request.max_edge > SNAPSHOT_MAX_EDGE {
            return Err(SnapshotError::MaxEdge(request.max_edge));
        }
        let mut state = self.state.lock();
        let superseded = state.pending.replace(request);
        self.armed.store(true, Ordering::Release);
        Ok(superseded.map(|replaced| SnapshotOutcome {
            request_id: replaced.request_id,
            result: Err(SnapshotError::Superseded),
        }))
    }

    pub fn is_armed(&self) -> bool {
        self.armed.load(Ordering::Acquire)
    }

    pub fn take(&self, now: Instant) -> Option<SnapshotRequest> {
        if !self.is_armed() {
            return None;
        }
        let mut state = self.state.lock();
        if let Some(served_at) = state.served_at
            && now.saturating_duration_since(served_at) < SNAPSHOT_INTERVAL_MIN
        {
            return None;
        }
        let request = state.pending.take()?;
        state.served_at = Some(now);
        self.armed.store(false, Ordering::Release);
        Some(request)
    }

    pub fn cancel(&self) -> Option<SnapshotOutcome> {
        let mut state = self.state.lock();
        self.armed.store(false, Ordering::Release);
        state.served_at = None;
        state.pending.take().map(|request| SnapshotOutcome {
            request_id: request.request_id,
            result: Err(SnapshotError::NoFrame),
        })
    }

    pub fn serve(
        &self,
        now: Instant,
        snapshotter: &mut ScreenSnapshotter,
        source: &SnapshotSource<'_>,
    ) -> Option<SnapshotOutcome> {
        let request = self.take(now)?;
        Some(SnapshotOutcome {
            request_id: request.request_id,
            result: snapshotter.snapshot(source, request.max_edge),
        })
    }
}
