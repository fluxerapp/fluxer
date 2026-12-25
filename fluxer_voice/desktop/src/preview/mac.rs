// SPDX-License-Identifier: AGPL-3.0-or-later

use objc2_core_video::{
    CVPixelBuffer, CVPixelBufferGetBaseAddress, CVPixelBufferGetBaseAddressOfPlane,
    CVPixelBufferGetBytesPerRow, CVPixelBufferGetBytesPerRowOfPlane, CVPixelBufferGetHeight,
    CVPixelBufferGetHeightOfPlane, CVPixelBufferGetPixelFormatType, CVPixelBufferGetPlaneCount,
    CVPixelBufferGetWidth, CVPixelBufferLockBaseAddress, CVPixelBufferLockFlags,
    CVPixelBufferUnlockBaseAddress, kCVReturnSuccess,
};

use super::snapshot::{
    RgbaSnapshot, ScreenSnapshotter, SnapshotError, SnapshotPixels, SnapshotSource,
};
use crate::video::format::core_video::{
    CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE, CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE,
};
use crate::video::lease::{ColorMatrix, ColorRange};

pub const CV_PIXEL_FORMAT_32BGRA: u32 = u32::from_be_bytes(*b"BGRA");

const NV12_PLANES: usize = 2;

struct ReadLock<'a> {
    pixel_buffer: &'a CVPixelBuffer,
}

impl<'a> ReadLock<'a> {
    fn acquire(pixel_buffer: &'a CVPixelBuffer) -> Result<Self, SnapshotError> {
        let status =
            unsafe { CVPixelBufferLockBaseAddress(pixel_buffer, CVPixelBufferLockFlags::ReadOnly) };
        if status != kCVReturnSuccess {
            return Err(SnapshotError::Readback(status));
        }
        Ok(Self { pixel_buffer })
    }
}

impl Drop for ReadLock<'_> {
    fn drop(&mut self) {
        let status = unsafe {
            CVPixelBufferUnlockBaseAddress(self.pixel_buffer, CVPixelBufferLockFlags::ReadOnly)
        };
        assert_eq!(status, kCVReturnSuccess, "a held read lock always unlocks");
    }
}

fn locked_plane<'a>(
    _lock: &'a ReadLock<'_>,
    base: *mut std::ffi::c_void,
    stride: usize,
    rows: usize,
) -> Result<&'a [u8], SnapshotError> {
    if base.is_null() {
        return Err(SnapshotError::NoFrame);
    }
    let len = stride.checked_mul(rows).ok_or(SnapshotError::NoFrame)?;
    Ok(unsafe { std::slice::from_raw_parts(base.cast::<u8>(), len) })
}

pub struct Nv12Planes<'a> {
    pub width: u32,
    pub height: u32,
    pub y: &'a [u8],
    pub y_stride: usize,
    pub uv: &'a [u8],
    pub uv_stride: usize,
}

pub fn read_nv12(
    pixel_buffer: &CVPixelBuffer,
    read: &mut dyn FnMut(&Nv12Planes<'_>),
) -> Result<(), SnapshotError> {
    let format = CVPixelBufferGetPixelFormatType(pixel_buffer);
    if !matches!(
        format,
        CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE
            | CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE
    ) || CVPixelBufferGetPlaneCount(pixel_buffer) != NV12_PLANES
    {
        return Err(SnapshotError::UnsupportedFormat(format));
    }
    let width =
        u32::try_from(CVPixelBufferGetWidth(pixel_buffer)).map_err(|_| SnapshotError::NoFrame)?;
    let height =
        u32::try_from(CVPixelBufferGetHeight(pixel_buffer)).map_err(|_| SnapshotError::NoFrame)?;
    let lock = ReadLock::acquire(pixel_buffer)?;
    let y_stride = CVPixelBufferGetBytesPerRowOfPlane(pixel_buffer, 0);
    let uv_stride = CVPixelBufferGetBytesPerRowOfPlane(pixel_buffer, 1);
    let y = locked_plane(
        &lock,
        CVPixelBufferGetBaseAddressOfPlane(pixel_buffer, 0),
        y_stride,
        CVPixelBufferGetHeightOfPlane(pixel_buffer, 0),
    )?;
    let uv = locked_plane(
        &lock,
        CVPixelBufferGetBaseAddressOfPlane(pixel_buffer, 1),
        uv_stride,
        CVPixelBufferGetHeightOfPlane(pixel_buffer, 1),
    )?;
    read(&Nv12Planes {
        width,
        height,
        y,
        y_stride,
        uv,
        uv_stride,
    });
    Ok(())
}

pub fn snapshot_pixel_buffer(
    snapshotter: &mut ScreenSnapshotter,
    pixel_buffer: &CVPixelBuffer,
    matrix: ColorMatrix,
    max_edge: u32,
) -> Result<RgbaSnapshot, SnapshotError> {
    let format = CVPixelBufferGetPixelFormatType(pixel_buffer);
    let width =
        u32::try_from(CVPixelBufferGetWidth(pixel_buffer)).map_err(|_| SnapshotError::NoFrame)?;
    let height =
        u32::try_from(CVPixelBufferGetHeight(pixel_buffer)).map_err(|_| SnapshotError::NoFrame)?;
    let lock = ReadLock::acquire(pixel_buffer)?;
    let (pixels, range) = match format {
        CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE
        | CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE => {
            if CVPixelBufferGetPlaneCount(pixel_buffer) != NV12_PLANES {
                return Err(SnapshotError::UnsupportedFormat(format));
            }
            let y_stride = CVPixelBufferGetBytesPerRowOfPlane(pixel_buffer, 0);
            let uv_stride = CVPixelBufferGetBytesPerRowOfPlane(pixel_buffer, 1);
            let y = locked_plane(
                &lock,
                CVPixelBufferGetBaseAddressOfPlane(pixel_buffer, 0),
                y_stride,
                CVPixelBufferGetHeightOfPlane(pixel_buffer, 0),
            )?;
            let uv = locked_plane(
                &lock,
                CVPixelBufferGetBaseAddressOfPlane(pixel_buffer, 1),
                uv_stride,
                CVPixelBufferGetHeightOfPlane(pixel_buffer, 1),
            )?;
            let range = if format == CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE {
                ColorRange::Full
            } else {
                ColorRange::Limited
            };
            (
                SnapshotPixels::Nv12 {
                    y,
                    y_stride,
                    uv,
                    uv_stride,
                },
                range,
            )
        }
        CV_PIXEL_FORMAT_32BGRA => {
            let stride = CVPixelBufferGetBytesPerRow(pixel_buffer);
            let data = locked_plane(
                &lock,
                CVPixelBufferGetBaseAddress(pixel_buffer),
                stride,
                height as usize,
            )?;
            (SnapshotPixels::Bgrx { data, stride }, ColorRange::Full)
        }
        other => return Err(SnapshotError::UnsupportedFormat(other)),
    };
    snapshotter.snapshot(
        &SnapshotSource {
            width,
            height,
            pixels,
            matrix,
            range,
        },
        max_edge,
    )
}
