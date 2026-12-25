// SPDX-License-Identifier: AGPL-3.0-or-later

use super::crop::{region_fits, region_size};
use super::formats::{CaptureFormat, FrameColor};
use super::geometry::{CaptureGeometry, FrameSize};
use super::hdr::{BGRA_LAYOUT, HdrToneMapper};
use super::nv12::{
    BoxDownscaler, RgbSource, ScaleGeometry, StridedNv12, StridedPlane, pack_nv12,
    plane_required_bytes, rgb_to_nv12,
};
use crate::video::format::VideoRect;

const STAGED_BYTES_PER_PIXEL_MAX: usize = 4;

pub fn staging_bytes_max(geometry: &CaptureGeometry) -> Option<usize> {
    usize::try_from(geometry.delivered_pixels_max())
        .ok()?
        .checked_mul(STAGED_BYTES_PER_PIXEL_MAX)
}

#[derive(Debug, Clone, Copy)]
pub struct CpuFrameSpec {
    pub format: CaptureFormat,
    pub extent: FrameSize,
    pub region: VideoRect,
    pub delivered: FrameSize,
    pub timestamp_us: i64,
    pub color: FrameColor,
    pub tone_map: Option<FrameColor>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CopyOutcome {
    Copied,
    Oversized,
    Invalid,
}

pub struct StagingSlot {
    bytes: Box<[u8]>,
    len: usize,
    format: CaptureFormat,
    size: FrameSize,
    timestamp_us: i64,
    color: FrameColor,
    tone_map: Option<FrameColor>,
}

impl StagingSlot {
    pub fn new(capacity: usize) -> Self {
        assert!(capacity > 0);
        Self {
            bytes: vec![0; capacity].into_boxed_slice(),
            len: 0,
            format: CaptureFormat::Nv12,
            size: FrameSize::new(0, 0),
            timestamp_us: 0,
            color: FrameColor::bt709_limited(),
            tone_map: None,
        }
    }

    pub fn capacity(&self) -> usize {
        self.bytes.len()
    }

    pub fn size(&self) -> FrameSize {
        self.size
    }

    pub fn timestamp_us(&self) -> i64 {
        self.timestamp_us
    }

    pub fn color(&self) -> FrameColor {
        self.color
    }

    pub fn tone_map(&self) -> Option<FrameColor> {
        self.tone_map
    }

    pub fn to_nv12_tone_mapped(
        &mut self,
        mapper: &HdrToneMapper,
        scratch: &mut Vec<u8>,
        dst: &mut [u8],
    ) -> bool {
        if self.len == 0 || self.size.nv12_bytes() != Some(dst.len()) {
            return false;
        }
        let size = self.size;
        let stride = size.width as usize * 4;
        let staged = &mut self.bytes[..self.len];
        if let Some(layout) = self.format.rgb_layout() {
            mapper.map_rgb_in_place(staged, layout);
            return rgb_to_nv12(
                RgbSource {
                    pixels: staged,
                    stride,
                    size,
                    layout,
                },
                dst,
            );
        }
        let Some(rgba_bytes) = size.rgba_bytes() else {
            return false;
        };
        scratch.resize(rgba_bytes, 0);
        if !mapper.nv12_to_bgra(staged, size, &mut scratch[..rgba_bytes]) {
            return false;
        }
        rgb_to_nv12(
            RgbSource {
                pixels: &scratch[..rgba_bytes],
                stride,
                size,
                layout: BGRA_LAYOUT,
            },
            dst,
        )
    }

    pub fn to_nv12(&self, dst: &mut [u8]) -> bool {
        if self.len == 0 || self.size.nv12_bytes() != Some(dst.len()) {
            return false;
        }
        let staged = &self.bytes[..self.len];
        match self.format.rgb_layout() {
            Some(layout) => rgb_to_nv12(
                RgbSource {
                    pixels: staged,
                    stride: self.size.width as usize * 4,
                    size: self.size,
                    layout,
                },
                dst,
            ),
            None => {
                dst.copy_from_slice(staged);
                true
            }
        }
    }
}

#[derive(Default)]
pub struct StagingCopier {
    downscaler: BoxDownscaler,
}

impl StagingCopier {
    pub fn copy(
        &mut self,
        mapped: &[u8],
        stride: usize,
        spec: CpuFrameSpec,
        slot: &mut StagingSlot,
    ) -> CopyOutcome {
        if !region_fits(spec.region, spec.extent) {
            return CopyOutcome::Invalid;
        }
        let visible = region_size(spec.region);
        let source = FrameSize::new(visible.width & !1, visible.height & !1);
        let Some(geometry) = ScaleGeometry::new(source, spec.delivered) else {
            return CopyOutcome::Invalid;
        };
        let required = match spec.format.rgb_layout() {
            Some(_) => spec.delivered.rgba_bytes(),
            None => spec.delivered.nv12_bytes(),
        };
        let Some(required) = required else {
            return CopyOutcome::Invalid;
        };
        if required > slot.capacity() {
            return CopyOutcome::Oversized;
        }
        let dst = &mut slot.bytes[..required];
        let copied = match spec.format {
            CaptureFormat::Nv12 => self.copy_nv12(geometry, mapped, stride, spec, dst),
            CaptureFormat::Bgrx
            | CaptureFormat::Bgra
            | CaptureFormat::Rgbx
            | CaptureFormat::Rgba => self.copy_rgb(geometry, mapped, stride, spec, dst),
        };
        if !copied {
            slot.len = 0;
            return CopyOutcome::Invalid;
        }
        slot.len = required;
        slot.format = spec.format;
        slot.size = spec.delivered;
        slot.timestamp_us = spec.timestamp_us;
        slot.color = spec.color;
        slot.tone_map = spec.tone_map;
        CopyOutcome::Copied
    }

    fn copy_rgb(
        &mut self,
        geometry: ScaleGeometry,
        mapped: &[u8],
        stride: usize,
        spec: CpuFrameSpec,
        dst: &mut [u8],
    ) -> bool {
        let stride = if stride == 0 {
            spec.extent.width as usize * 4
        } else {
            stride
        };
        let origin = spec.region.top as usize * stride + spec.region.left as usize * 4;
        let Some(mapped) = mapped.get(origin..) else {
            return false;
        };
        let plane = StridedPlane {
            bytes: mapped,
            stride,
        };
        if geometry.source != geometry.destination {
            return self.downscaler.rgb(geometry, plane, dst);
        }
        let row_bytes = geometry.destination.width as usize * 4;
        let rows = geometry.destination.height as usize;
        let Some(required) = plane_required_bytes(row_bytes, stride, rows) else {
            return false;
        };
        if mapped.len() < required || dst.len() != row_bytes * rows {
            return false;
        }
        for (row, line) in dst.chunks_exact_mut(row_bytes).enumerate() {
            line.copy_from_slice(&mapped[row * stride..row * stride + row_bytes]);
        }
        true
    }

    fn copy_nv12(
        &mut self,
        geometry: ScaleGeometry,
        mapped: &[u8],
        stride: usize,
        spec: CpuFrameSpec,
        dst: &mut [u8],
    ) -> bool {
        assert!(spec.region.left.is_multiple_of(2));
        assert!(spec.region.top.is_multiple_of(2));
        let stride = if stride == 0 {
            spec.extent.width as usize
        } else {
            stride
        };
        let left = spec.region.left as usize;
        let top = spec.region.top as usize;
        let Some(chroma_offset) = stride.checked_mul(spec.extent.height as usize) else {
            return false;
        };
        let Some(luma) = mapped.get(top * stride + left..) else {
            return false;
        };
        let Some(chroma) = mapped.get(chroma_offset + top / 2 * stride + left..) else {
            return false;
        };
        if geometry.source != geometry.destination {
            return self.downscaler.nv12(
                geometry,
                StridedPlane {
                    bytes: luma,
                    stride,
                },
                StridedPlane {
                    bytes: chroma,
                    stride,
                },
                dst,
            );
        }
        pack_nv12(
            StridedNv12 {
                size: geometry.destination,
                y_plane: luma,
                y_stride: stride,
                uv_plane: chroma,
                uv_stride: stride,
            },
            dst,
        )
    }
}
