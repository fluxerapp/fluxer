// SPDX-License-Identifier: AGPL-3.0-or-later

use super::formats::CaptureFormat;
use super::geometry::{FRAME_DIMENSION_MIN, FrameSize};
use crate::video::format::VideoRect;

pub const SPA_META_HEADER: u32 = 1;
pub const SPA_META_VIDEO_CROP: u32 = 2;
pub const SPA_META_HEADER_BYTES: usize = 32;
pub const SPA_META_REGION_BYTES: usize = 16;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct BufferMeta {
    pub kind: u32,
    pub bytes: usize,
}

pub const BUFFER_METAS: [BufferMeta; 2] = [
    BufferMeta {
        kind: SPA_META_HEADER,
        bytes: SPA_META_HEADER_BYTES,
    },
    BufferMeta {
        kind: SPA_META_VIDEO_CROP,
        bytes: SPA_META_REGION_BYTES,
    },
];

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MetaRegion {
    pub x: i32,
    pub y: i32,
    pub width: u32,
    pub height: u32,
}

fn axis_offset(position: i32, length: u32, extent: u32) -> u32 {
    assert!(length <= extent);
    u32::try_from(position)
        .ok()
        .filter(|offset| offset.checked_add(length).is_some_and(|end| end <= extent))
        .unwrap_or(0)
}

fn axis_grown(start: u32, end: u32, extent: u32) -> (u32, u32) {
    assert!(start < end && end <= extent);
    let length = (end - start).max(FRAME_DIMENSION_MIN).min(extent);
    let start = start.min(extent - length);
    assert!(start + length >= end);
    (start, start + length)
}

fn grown_to_minimum(region: VideoRect, extent: FrameSize) -> VideoRect {
    let (left, right) = axis_grown(region.left, region.right, extent.width);
    let (top, bottom) = axis_grown(region.top, region.bottom, extent.height);
    VideoRect {
        left,
        top,
        right,
        bottom,
    }
}

fn chroma_aligned(region: VideoRect, extent: FrameSize) -> VideoRect {
    let aligned = VideoRect {
        left: region.left & !1,
        top: region.top & !1,
        right: region.right.next_multiple_of(2).min(extent.width),
        bottom: region.bottom.next_multiple_of(2).min(extent.height),
    };
    assert!(aligned.left <= region.left && aligned.top <= region.top);
    assert!(aligned.right >= region.right && aligned.bottom >= region.bottom);
    aligned
}

pub fn region_size(region: VideoRect) -> FrameSize {
    FrameSize::new(region.width(), region.height())
}

pub fn region_fits(region: VideoRect, extent: FrameSize) -> bool {
    region.left < region.right
        && region.top < region.bottom
        && region.right <= extent.width
        && region.bottom <= extent.height
}

pub fn visible_region(
    meta: Option<MetaRegion>,
    extent: FrameSize,
    format: CaptureFormat,
) -> Option<VideoRect> {
    let full = VideoRect::full(extent.width, extent.height);
    let Some(meta) = meta else {
        return Some(full);
    };
    if meta.width == 0 || meta.height == 0 {
        return Some(full);
    }
    if meta.width > extent.width || meta.height > extent.height {
        return None;
    }
    let left = axis_offset(meta.x, meta.width, extent.width);
    let top = axis_offset(meta.y, meta.height, extent.height);
    let mut region = grown_to_minimum(
        VideoRect {
            left,
            top,
            right: left + meta.width,
            bottom: top + meta.height,
        },
        extent,
    );
    if format == CaptureFormat::Nv12 {
        region = chroma_aligned(region, extent);
    }
    assert!(region_fits(region, extent));
    region_size(region).is_capturable().then_some(region)
}
