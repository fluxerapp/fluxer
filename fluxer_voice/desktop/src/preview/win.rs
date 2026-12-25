// SPDX-License-Identifier: AGPL-3.0-or-later

use windows::Win32::Graphics::Direct3D11::{
    D3D11_CPU_ACCESS_READ, D3D11_MAP_READ, D3D11_MAPPED_SUBRESOURCE, D3D11_TEXTURE2D_DESC,
    D3D11_USAGE_STAGING, ID3D11Device, ID3D11DeviceContext, ID3D11Texture2D,
};
use windows::Win32::Graphics::Dxgi::Common::{
    DXGI_FORMAT, DXGI_FORMAT_B8G8R8A8_UNORM, DXGI_FORMAT_NV12, DXGI_SAMPLE_DESC,
};
use windows::Win32::Graphics::Dxgi::IDXGIKeyedMutex;
use windows::core::Interface;

use super::keyed_hold::{KeyedMutexHold, KeyedSync};
use super::snapshot::{
    RgbaSnapshot, ScreenSnapshotter, SnapshotError, SnapshotPixels, SnapshotSource,
};
use crate::capture::linux::formats::CaptureFormat;
use crate::capture::linux::geometry::FrameSize;
use crate::capture::linux::nv12::{RgbSource, rgb_to_nv12};
use crate::video::lease::{ColorMatrix, ColorRange};

struct StagingTexture {
    device: ID3D11Device,
    texture: ID3D11Texture2D,
    width: u32,
    height: u32,
    format: DXGI_FORMAT,
}

pub struct Nv12Planes<'a> {
    pub width: u32,
    pub height: u32,
    pub y: &'a [u8],
    pub y_stride: usize,
    pub uv: &'a [u8],
    pub uv_stride: usize,
}

pub struct SharedNv12Frame<'a> {
    pub texture: &'a ID3D11Texture2D,
    pub keyed_mutex: &'a IDXGIKeyedMutex,
    pub matrix: ColorMatrix,
    pub range: ColorRange,
}

#[derive(Default)]
pub struct D3d11Readback {
    staging: Option<StagingTexture>,
    converted: Vec<u8>,
}

unsafe impl Send for D3d11Readback {}

impl KeyedSync for IDXGIKeyedMutex {
    fn acquire_sync(&self, key: u64, timeout_ms: u32) -> i32 {
        unsafe { (Interface::vtable(self).AcquireSync)(Interface::as_raw(self), key, timeout_ms).0 }
    }

    fn release_sync(&self, key: u64) -> i32 {
        unsafe { (Interface::vtable(self).ReleaseSync)(Interface::as_raw(self), key).0 }
    }
}

struct MappedStaging<'a> {
    context: &'a ID3D11DeviceContext,
    texture: &'a ID3D11Texture2D,
    mapped: D3D11_MAPPED_SUBRESOURCE,
}

impl<'a> MappedStaging<'a> {
    fn map(
        context: &'a ID3D11DeviceContext,
        texture: &'a ID3D11Texture2D,
    ) -> Result<Self, SnapshotError> {
        let mut mapped = D3D11_MAPPED_SUBRESOURCE::default();
        unsafe { context.Map(texture, 0, D3D11_MAP_READ, 0, Some(&mut mapped)) }
            .map_err(|error| SnapshotError::Readback(error.code().0))?;
        if mapped.pData.is_null() {
            unsafe { context.Unmap(texture, 0) };
            return Err(SnapshotError::NoFrame);
        }
        Ok(Self {
            context,
            texture,
            mapped,
        })
    }

    fn bytes(&self, len: usize) -> &[u8] {
        unsafe { std::slice::from_raw_parts(self.mapped.pData.cast::<u8>(), len) }
    }
}

impl Drop for MappedStaging<'_> {
    fn drop(&mut self) {
        unsafe { self.context.Unmap(self.texture, 0) };
    }
}

impl D3d11Readback {
    pub fn new() -> Self {
        Self::default()
    }

    fn staging(
        &mut self,
        device: &ID3D11Device,
        width: u32,
        height: u32,
        format: DXGI_FORMAT,
    ) -> Result<ID3D11Texture2D, SnapshotError> {
        if let Some(staging) = &self.staging
            && staging.device == *device
            && staging.width == width
            && staging.height == height
            && staging.format == format
        {
            return Ok(staging.texture.clone());
        }
        self.staging = None;
        let desc = D3D11_TEXTURE2D_DESC {
            Width: width,
            Height: height,
            MipLevels: 1,
            ArraySize: 1,
            Format: format,
            SampleDesc: DXGI_SAMPLE_DESC {
                Count: 1,
                Quality: 0,
            },
            Usage: D3D11_USAGE_STAGING,
            BindFlags: 0,
            CPUAccessFlags: D3D11_CPU_ACCESS_READ.0 as u32,
            MiscFlags: 0,
        };
        let mut texture = None;
        unsafe { device.CreateTexture2D(&desc, None, Some(&mut texture)) }
            .map_err(|error| SnapshotError::Readback(error.code().0))?;
        let texture = texture.ok_or(SnapshotError::NoFrame)?;
        self.staging = Some(StagingTexture {
            device: device.clone(),
            texture: texture.clone(),
            width,
            height,
            format,
        });
        Ok(texture)
    }

    pub fn read_nv12(
        &mut self,
        device: &ID3D11Device,
        context: &ID3D11DeviceContext,
        frame: &SharedNv12Frame<'_>,
        read: &mut dyn FnMut(&Nv12Planes<'_>),
    ) -> Result<(), SnapshotError> {
        let texture = frame.texture;
        let mut desc = D3D11_TEXTURE2D_DESC::default();
        unsafe { texture.GetDesc(&mut desc) };
        if desc.Format == DXGI_FORMAT_B8G8R8A8_UNORM {
            return self.read_bgra_as_nv12(device, context, frame, &desc, read);
        }
        if desc.Format != DXGI_FORMAT_NV12 {
            return Err(SnapshotError::UnsupportedFormat(desc.Format.0 as u32));
        }
        let staging = self.staging(device, desc.Width, desc.Height, DXGI_FORMAT_NV12)?;
        let hold = KeyedMutexHold::acquire(frame.keyed_mutex)?;
        unsafe { context.CopyResource(&staging, texture) };
        hold.release()?;
        let mapped = MappedStaging::map(context, &staging)?;
        let row_pitch = mapped.mapped.RowPitch as usize;
        let width = desc.Width as usize;
        let height = desc.Height as usize;
        if row_pitch < width {
            return Err(SnapshotError::StrideTooSmall {
                plane: 0,
                stride: row_pitch,
                row_bytes: width,
            });
        }
        let luma = row_pitch * height;
        let bytes = mapped.bytes(luma + row_pitch * (height / 2));
        let (y, uv) = bytes.split_at(luma);
        read(&Nv12Planes {
            width: desc.Width,
            height: desc.Height,
            y,
            y_stride: row_pitch,
            uv,
            uv_stride: row_pitch,
        });
        Ok(())
    }

    fn read_bgra_as_nv12(
        &mut self,
        device: &ID3D11Device,
        context: &ID3D11DeviceContext,
        frame: &SharedNv12Frame<'_>,
        desc: &D3D11_TEXTURE2D_DESC,
        read: &mut dyn FnMut(&Nv12Planes<'_>),
    ) -> Result<(), SnapshotError> {
        let size = FrameSize::new(desc.Width, desc.Height);
        let total = size.nv12_bytes().ok_or(SnapshotError::NoFrame)?;
        let staging = self.staging(device, desc.Width, desc.Height, DXGI_FORMAT_B8G8R8A8_UNORM)?;
        let hold = KeyedMutexHold::acquire(frame.keyed_mutex)?;
        unsafe { context.CopyResource(&staging, frame.texture) };
        hold.release()?;
        let mapped = MappedStaging::map(context, &staging)?;
        let row_pitch = mapped.mapped.RowPitch as usize;
        let row_bytes = desc.Width as usize * 4;
        if row_pitch < row_bytes {
            return Err(SnapshotError::StrideTooSmall {
                plane: 0,
                stride: row_pitch,
                row_bytes,
            });
        }
        let pixels = mapped.bytes(row_pitch * (desc.Height as usize - 1) + row_bytes);
        self.converted.resize(total, 0);
        let layout = CaptureFormat::Bgra
            .rgb_layout()
            .expect("BGRA has an RGB layout");
        if !rgb_to_nv12(
            RgbSource {
                pixels,
                stride: row_pitch,
                size,
                layout,
            },
            &mut self.converted,
        ) {
            return Err(SnapshotError::NoFrame);
        }
        drop(mapped);
        let luma = desc.Width as usize * desc.Height as usize;
        let (y, uv) = self.converted.split_at(luma);
        read(&Nv12Planes {
            width: desc.Width,
            height: desc.Height,
            y,
            y_stride: desc.Width as usize,
            uv,
            uv_stride: desc.Width as usize,
        });
        Ok(())
    }

    pub fn snapshot_nv12(
        &mut self,
        snapshotter: &mut ScreenSnapshotter,
        device: &ID3D11Device,
        context: &ID3D11DeviceContext,
        frame: &SharedNv12Frame<'_>,
        max_edge: u32,
    ) -> Result<RgbaSnapshot, SnapshotError> {
        let (matrix, range) = (frame.matrix, frame.range);
        let mut result = Err(SnapshotError::NoFrame);
        self.read_nv12(device, context, frame, &mut |planes| {
            result = snapshotter.snapshot(
                &SnapshotSource {
                    width: planes.width,
                    height: planes.height,
                    pixels: SnapshotPixels::Nv12 {
                        y: planes.y,
                        y_stride: planes.y_stride,
                        uv: planes.uv,
                        uv_stride: planes.uv_stride,
                    },
                    matrix,
                    range,
                },
                max_edge,
            );
        })?;
        result
    }
}
