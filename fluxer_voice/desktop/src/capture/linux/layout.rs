// SPDX-License-Identifier: AGPL-3.0-or-later

use super::formats::{
    CaptureFormat, DMABUF_PLANES_MAX, DRM_FORMAT_MOD_INVALID, DRM_FORMAT_MOD_LINEAR,
};
use super::geometry::FrameSize;
use super::nv12::plane_required_bytes;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DmabufPlane {
    pub fd_index: usize,
    pub offset: u32,
    pub stride: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DmabufChunk {
    pub offset: u32,
    pub stride: i32,
    pub maxsize: u32,
    pub object_size: u64,
}

impl DmabufChunk {
    fn bound(&self) -> Option<u64> {
        [u64::from(self.maxsize), self.object_size]
            .into_iter()
            .filter(|bound| *bound > 0)
            .min()
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DmabufLayout {
    planes: [DmabufPlane; DMABUF_PLANES_MAX],
    count: usize,
}

impl DmabufLayout {
    const EMPTY: Self = Self {
        planes: [DmabufPlane {
            fd_index: 0,
            offset: 0,
            stride: 0,
        }; DMABUF_PLANES_MAX],
        count: 0,
    };

    pub fn planes(&self) -> &[DmabufPlane] {
        &self.planes[..self.count]
    }
}

fn chunk_stride(chunk: &DmabufChunk, default: u32) -> Option<u32> {
    match chunk.stride {
        0 => Some(default),
        stride if stride > 0 => u32::try_from(stride).ok(),
        _ => None,
    }
}

fn plane_fits(chunk: &DmabufChunk, offset: u64, stride: u32, row_bytes: u32, rows: u32) -> bool {
    let Some(required) = plane_required_bytes(row_bytes as usize, stride as usize, rows as usize)
    else {
        return false;
    };
    let Some(end) = offset.checked_add(required as u64) else {
        return false;
    };
    chunk.bound().is_none_or(|bound| end <= bound)
}

fn single_fd_nv12(chunk: &DmabufChunk, size: FrameSize, modifier: u64) -> Option<DmabufLayout> {
    if !size.is_even() {
        return None;
    }
    let stride = chunk_stride(chunk, size.width)?;
    if stride < size.width {
        return None;
    }
    let mut layout = DmabufLayout::EMPTY;
    layout.planes[0] = DmabufPlane {
        fd_index: 0,
        offset: chunk.offset,
        stride,
    };
    match modifier {
        DRM_FORMAT_MOD_LINEAR => {
            let uv_offset =
                u64::from(chunk.offset).checked_add(u64::from(stride) * u64::from(size.height))?;
            if !plane_fits(chunk, uv_offset, stride, size.width, size.height / 2) {
                return None;
            }
            layout.planes[1] = DmabufPlane {
                fd_index: 0,
                offset: u32::try_from(uv_offset).ok()?,
                stride,
            };
            layout.count = 2;
        }
        DRM_FORMAT_MOD_INVALID => layout.count = 1,
        _ => return None,
    }
    Some(layout)
}

pub fn plan_dmabuf_layout(
    chunks: &[DmabufChunk],
    format: CaptureFormat,
    size: FrameSize,
    modifier: u64,
) -> Option<DmabufLayout> {
    if chunks.is_empty() || chunks.len() > DMABUF_PLANES_MAX {
        return None;
    }
    if format == CaptureFormat::Nv12 && chunks.len() == 1 {
        return single_fd_nv12(&chunks[0], size, modifier);
    }
    if chunks.len() < format.plane_count() {
        return None;
    }
    let bounded = modifier == DRM_FORMAT_MOD_LINEAR || modifier == DRM_FORMAT_MOD_INVALID;
    let mut layout = DmabufLayout::EMPTY;
    for (index, chunk) in chunks.iter().enumerate() {
        let minimum = format.plane_min_stride(index, size.width);
        let stride = chunk_stride(chunk, minimum.unwrap_or(0))?;
        if stride == 0 {
            return None;
        }
        if bounded
            && let (Some(minimum), Some(rows)) = (minimum, format.plane_rows(index, size.height))
            && (stride < minimum
                || !plane_fits(chunk, u64::from(chunk.offset), stride, minimum, rows))
        {
            return None;
        }
        layout.planes[index] = DmabufPlane {
            fd_index: index,
            offset: chunk.offset,
            stride,
        };
    }
    layout.count = chunks.len();
    Some(layout)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DmabufFrameLayout {
    Fits(DmabufLayout),
    Unusable,
    Misfit,
}

pub fn plan_dmabuf_frame(
    planes: &[Option<DmabufChunk>],
    format: CaptureFormat,
    size: FrameSize,
    modifier: u64,
) -> DmabufFrameLayout {
    if planes.is_empty() || planes.len() > DMABUF_PLANES_MAX {
        return DmabufFrameLayout::Misfit;
    }
    let mut chunks = [DmabufChunk {
        offset: 0,
        stride: 0,
        maxsize: 0,
        object_size: 0,
    }; DMABUF_PLANES_MAX];
    for (chunk, plane) in chunks.iter_mut().zip(planes) {
        let Some(plane) = plane else {
            return DmabufFrameLayout::Unusable;
        };
        *chunk = *plane;
    }
    match plan_dmabuf_layout(&chunks[..planes.len()], format, size, modifier) {
        Some(layout) => DmabufFrameLayout::Fits(layout),
        None => DmabufFrameLayout::Misfit,
    }
}
