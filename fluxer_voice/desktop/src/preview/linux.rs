// SPDX-License-Identifier: AGPL-3.0-or-later

use super::snapshot::{
    RgbaSnapshot, ScreenSnapshotter, SnapshotError, SnapshotPixels, SnapshotSource,
};
use super::surface::{SurfaceLayout, SurfacePixelFormat};
use crate::capture::linux::formats::{self, CaptureFormat, FrameColor};
use crate::capture::linux::geometry::FrameSize;
use crate::video::format::VideoRect;
use crate::video::lease::{ColorMatrix, ColorMetadata, ColorRange};

const RGB_BYTES_PER_PIXEL: usize = 4;

pub fn snapshot_color(color: FrameColor, height: u32) -> (ColorMatrix, ColorRange) {
    let fallback = ColorMetadata::sdr_for_output_height(height);
    let matrix = match color.matrix {
        formats::ColorMatrix::Bt709 => ColorMatrix::Bt709,
        formats::ColorMatrix::Bt601 => ColorMatrix::Bt601,
        formats::ColorMatrix::Bt2020Ncl => ColorMatrix::Bt2020Ncl,
        formats::ColorMatrix::Unspecified => fallback.matrix,
    };
    let range = match color.range {
        formats::ColorRange::Full => ColorRange::Full,
        formats::ColorRange::Limited => ColorRange::Limited,
        formats::ColorRange::Unspecified => fallback.range,
    };
    (matrix, range)
}

pub fn snapshot_packed_nv12(
    snapshotter: &mut ScreenSnapshotter,
    bytes: &[u8],
    size: FrameSize,
    color: FrameColor,
    max_edge: u32,
) -> Result<RgbaSnapshot, SnapshotError> {
    size.nv12_bytes().ok_or(SnapshotError::Dimensions {
        width: size.width,
        height: size.height,
    })?;
    let luma = size.width as usize * size.height as usize;
    if bytes.len() < luma {
        return Err(SnapshotError::PlaneTooSmall {
            plane: 0,
            len: bytes.len(),
            need: luma,
        });
    }
    let (y, uv) = bytes.split_at(luma);
    let (matrix, range) = snapshot_color(color, size.height);
    snapshotter.snapshot(
        &SnapshotSource {
            width: size.width,
            height: size.height,
            pixels: SnapshotPixels::Nv12 {
                y,
                y_stride: size.width as usize,
                uv,
                uv_stride: size.width as usize,
            },
            matrix,
            range,
        },
        max_edge,
    )
}

pub fn packed_rgb_pixels(format: CaptureFormat, data: &[u8], stride: usize) -> SnapshotPixels<'_> {
    match format.rgb_layout() {
        Some(layout) if layout.red == 0 => SnapshotPixels::Rgbx { data, stride },
        _ => SnapshotPixels::Bgrx { data, stride },
    }
}

pub fn surface_format(format: CaptureFormat) -> Option<SurfacePixelFormat> {
    match format {
        CaptureFormat::Nv12 => Some(SurfacePixelFormat::Nv12),
        CaptureFormat::Bgra => Some(SurfacePixelFormat::Bgra),
        CaptureFormat::Rgba => Some(SurfacePixelFormat::Rgba),
        CaptureFormat::Bgrx | CaptureFormat::Rgbx => None,
    }
}

pub fn dmabuf_surface_layout(
    format: CaptureFormat,
    extent: FrameSize,
    region: VideoRect,
) -> Option<SurfaceLayout> {
    SurfaceLayout::cropped(extent.width, extent.height, surface_format(format)?, region)
}

pub fn cpu_readable_modifier(modifier: u64) -> bool {
    modifier == formats::DRM_FORMAT_MOD_LINEAR
}

fn plane_rows(format: CaptureFormat, size: FrameSize, plane: usize) -> (usize, usize) {
    match (format, plane) {
        (CaptureFormat::Nv12, 0) => (size.width as usize, size.height as usize),
        (CaptureFormat::Nv12, _) => (size.width as usize, size.height as usize / 2),
        _ => (
            size.width as usize * RGB_BYTES_PER_PIXEL,
            size.height as usize,
        ),
    }
}

fn region_origin(format: CaptureFormat, plane: usize, region: VideoRect, stride: usize) -> usize {
    let (left, top) = (region.left as usize, region.top as usize);
    match (format, plane) {
        (CaptureFormat::Nv12, 0) => top * stride + left,
        (CaptureFormat::Nv12, _) => {
            assert!(left.is_multiple_of(2) && top.is_multiple_of(2));
            top / 2 * stride + left
        }
        _ => top * stride + left * RGB_BYTES_PER_PIXEL,
    }
}

fn plane_view(
    bytes: &[u8],
    format: CaptureFormat,
    plane: usize,
    region: VideoRect,
    stride: usize,
) -> Result<&[u8], SnapshotError> {
    let need = region_origin(format, plane, region, stride);
    bytes.get(need..).ok_or(SnapshotError::PlaneTooSmall {
        plane,
        len: bytes.len(),
        need,
    })
}

#[cfg(target_os = "linux")]
pub use self::dmabuf::snapshot_linux_frame;

#[cfg(target_os = "linux")]
mod dmabuf {
    use std::os::fd::{AsRawFd, BorrowedFd};
    use std::ptr::NonNull;
    use std::sync::Arc;

    use super::*;
    use crate::capture::linux::{DmabufFrame, LinuxFramePayload, LinuxScreenFrame};

    const DMA_BUF_SYNC_READ: u64 = 1;
    const DMA_BUF_SYNC_START: u64 = 0;
    const DMA_BUF_SYNC_END: u64 = 1 << 2;
    const DMA_BUF_IOCTL_SYNC: libc::c_ulong = 0x4008_6200;
    const NV12_PLANES: usize = 2;

    #[repr(C)]
    struct DmaBufSync {
        flags: u64,
    }

    fn sync(fd: BorrowedFd<'_>, flags: u64) -> Result<(), SnapshotError> {
        let request = DmaBufSync {
            flags: flags | DMA_BUF_SYNC_READ,
        };
        loop {
            let status = unsafe { libc::ioctl(fd.as_raw_fd(), DMA_BUF_IOCTL_SYNC as _, &request) };
            if status == 0 {
                return Ok(());
            }
            let error = std::io::Error::last_os_error();
            if error.kind() != std::io::ErrorKind::Interrupted {
                return Err(SnapshotError::Readback(error.raw_os_error().unwrap_or(-1)));
            }
        }
    }

    struct Mapping<'a> {
        fd: BorrowedFd<'a>,
        base: NonNull<libc::c_void>,
        len: usize,
    }

    impl<'a> Mapping<'a> {
        fn map(fd: BorrowedFd<'a>, len: usize) -> Result<Self, SnapshotError> {
            assert!(len > 0);
            let base = unsafe {
                libc::mmap(
                    std::ptr::null_mut(),
                    len,
                    libc::PROT_READ,
                    libc::MAP_SHARED,
                    fd.as_raw_fd(),
                    0,
                )
            };
            if base == libc::MAP_FAILED {
                let error = std::io::Error::last_os_error();
                return Err(SnapshotError::Readback(error.raw_os_error().unwrap_or(-1)));
            }
            let base = NonNull::new(base).ok_or(SnapshotError::Readback(-1))?;
            let mapping = Self { fd, base, len };
            sync(fd, DMA_BUF_SYNC_START)?;
            Ok(mapping)
        }

        fn bytes(&self, offset: usize, len: usize) -> Result<&[u8], SnapshotError> {
            let end = offset.checked_add(len).ok_or(SnapshotError::Readback(-1))?;
            if end > self.len {
                return Err(SnapshotError::PlaneTooSmall {
                    plane: 0,
                    len: self.len,
                    need: end,
                });
            }
            Ok(unsafe {
                std::slice::from_raw_parts(self.base.as_ptr().cast::<u8>().add(offset), len)
            })
        }
    }

    impl Drop for Mapping<'_> {
        fn drop(&mut self) {
            let _ = sync(self.fd, DMA_BUF_SYNC_END);
            let unmapped = unsafe { libc::munmap(self.base.as_ptr(), self.len) };
            assert_eq!(unmapped, 0, "a mapped DMA-BUF always unmaps");
        }
    }

    fn plane_extent(
        frame: &DmabufFrame,
        format: CaptureFormat,
        size: FrameSize,
        plane: usize,
    ) -> Result<usize, SnapshotError> {
        let layout = frame.planes()[plane];
        let (row_bytes, rows) = plane_rows(format, size, plane);
        (layout.stride as usize)
            .checked_mul(rows.saturating_sub(1))
            .and_then(|bytes| bytes.checked_add(row_bytes))
            .and_then(|bytes| bytes.checked_add(layout.offset as usize))
            .ok_or(SnapshotError::Readback(-1))
    }

    fn snapshot_downloaded(
        snapshotter: &mut ScreenSnapshotter,
        frame: &Arc<DmabufFrame>,
        format: CaptureFormat,
        size: FrameSize,
        color: FrameColor,
        max_edge: u32,
    ) -> Result<RgbaSnapshot, SnapshotError> {
        use crate::video::encode::vaapi::{Downloaded, download};
        let (matrix, range) = snapshot_color(color, size.height);
        let region = frame.region();
        let extent = frame.extent();
        let mut outcome = Err(SnapshotError::GpuOnly);
        download(frame, format, extent.width, extent.height, &mut |view| {
            let pixels = match view {
                Downloaded::Nv12 {
                    y,
                    y_stride,
                    uv,
                    uv_stride,
                } => plane_view(y, format, 0, region, y_stride).and_then(|y| {
                    Ok(SnapshotPixels::Nv12 {
                        y,
                        y_stride,
                        uv: plane_view(uv, format, 1, region, uv_stride)?,
                        uv_stride,
                    })
                }),
                Downloaded::Packed { data, stride } => plane_view(data, format, 0, region, stride)
                    .map(|data| packed_rgb_pixels(format, data, stride)),
            };
            let pixels = match pixels {
                Ok(pixels) => pixels,
                Err(error) => {
                    outcome = Err(error);
                    return;
                }
            };
            outcome = snapshotter.snapshot(
                &SnapshotSource {
                    width: size.width,
                    height: size.height,
                    pixels,
                    matrix,
                    range,
                },
                max_edge,
            );
        })
        .map_err(|_| SnapshotError::GpuOnly)?;
        outcome
    }

    fn snapshot_dmabuf(
        snapshotter: &mut ScreenSnapshotter,
        frame: &Arc<DmabufFrame>,
        format: CaptureFormat,
        size: FrameSize,
        color: FrameColor,
        max_edge: u32,
    ) -> Result<RgbaSnapshot, SnapshotError> {
        if !cpu_readable_modifier(frame.modifier) {
            return snapshot_downloaded(snapshotter, frame, format, size, color, max_edge);
        }
        let planes = frame.planes();
        let expected = if format == CaptureFormat::Nv12 {
            NV12_PLANES
        } else {
            1
        };
        if planes.len() != expected
            || planes
                .iter()
                .any(|plane| plane.fd_index != planes[0].fd_index)
        {
            return Err(SnapshotError::UnsupportedFormat(format.drm_fourcc()));
        }
        let region = frame.region();
        let extent = (0..planes.len())
            .map(|plane| plane_extent(frame, format, frame.extent(), plane))
            .try_fold(0_usize, |longest, extent| {
                extent.map(|extent| longest.max(extent))
            })?;
        let mapping = Mapping::map(frame.plane_fd(0), extent)?;
        let (matrix, range) = snapshot_color(color, size.height);
        let pixels = match format {
            CaptureFormat::Nv12 => {
                let (y_row, y_rows) = plane_rows(format, size, 0);
                let (uv_row, uv_rows) = plane_rows(format, size, 1);
                let y_stride = planes[0].stride as usize;
                let uv_stride = planes[1].stride as usize;
                let y_origin =
                    planes[0].offset as usize + region_origin(format, 0, region, y_stride);
                let uv_origin =
                    planes[1].offset as usize + region_origin(format, 1, region, uv_stride);
                SnapshotPixels::Nv12 {
                    y: mapping.bytes(y_origin, y_stride * (y_rows - 1) + y_row)?,
                    y_stride,
                    uv: mapping.bytes(uv_origin, uv_stride * (uv_rows - 1) + uv_row)?,
                    uv_stride,
                }
            }
            _ => {
                let (row, rows) = plane_rows(format, size, 0);
                let stride = planes[0].stride as usize;
                let origin = planes[0].offset as usize + region_origin(format, 0, region, stride);
                packed_rgb_pixels(
                    format,
                    mapping.bytes(origin, stride * (rows - 1) + row)?,
                    stride,
                )
            }
        };
        snapshotter.snapshot(
            &SnapshotSource {
                width: size.width,
                height: size.height,
                pixels,
                matrix,
                range,
            },
            max_edge,
        )
    }

    pub fn snapshot_linux_frame(
        snapshotter: &mut ScreenSnapshotter,
        frame: &LinuxScreenFrame,
        max_edge: u32,
    ) -> Result<RgbaSnapshot, SnapshotError> {
        let metadata = frame.metadata;
        match &frame.payload {
            LinuxFramePayload::Nv12(pooled) => snapshot_packed_nv12(
                snapshotter,
                pooled.as_slice(),
                metadata.size,
                metadata.color,
                max_edge,
            ),
            LinuxFramePayload::Dmabuf(dmabuf) => snapshot_dmabuf(
                snapshotter,
                dmabuf,
                metadata.format,
                metadata.size,
                metadata.color,
                max_edge,
            ),
        }
    }
}
