// SPDX-License-Identifier: AGPL-3.0-or-later

use ffmpeg_sys_next as ff;

use super::EncodeError;
use crate::capture::linux::dmabuf::{
    DmabufFeedback, DmabufImporter, ImportableFormat, importer_policy,
};
use crate::capture::linux::formats::{CaptureFormat, ColorRange, DMABUF_PLANES_MAX, DmabufPolicy};
use crate::video::format::{VideoRect, aspect_fit_rect};
use crate::video::hw_probe::Backend;
use crate::video::lease::PixelFormat;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum GpuFrameSource {
    Host,
    D3d11 {
        adapter_luid: u64,
        format: PixelFormat,
    },
    Dmabuf {
        format: CaptureFormat,
        modifier: u64,
    },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Residency {
    Host,
    D3d11 { adapter_luid: u64 },
    Dmabuf,
}

impl GpuFrameSource {
    pub const fn encoder_key(self) -> Self {
        match self {
            Self::Dmabuf { format, .. } => Self::Dmabuf {
                format,
                modifier: 0,
            },
            other => other,
        }
    }

    pub const fn residency(self) -> Residency {
        match self {
            Self::Host => Residency::Host,
            Self::D3d11 { adapter_luid, .. } => Residency::D3d11 { adapter_luid },
            Self::Dmabuf { .. } => Residency::Dmabuf,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FrameRoute {
    Gpu,
    Host,
    HostMemoryRequired,
}

pub fn route(frame: GpuFrameSource, encoder: Residency) -> FrameRoute {
    match (frame.residency(), encoder) {
        (Residency::Host, _) => FrameRoute::Host,
        (
            Residency::D3d11 { adapter_luid },
            Residency::D3d11 {
                adapter_luid: opened,
            },
        ) if adapter_luid == opened => FrameRoute::Gpu,
        (Residency::D3d11 { .. }, _) => FrameRoute::Host,
        (Residency::Dmabuf, Residency::Dmabuf) => FrameRoute::Gpu,
        (Residency::Dmabuf, _) => FrameRoute::HostMemoryRequired,
    }
}

pub const fn takes_gpu_input(backend: Backend, frame: Residency) -> bool {
    match frame {
        Residency::Host => false,
        Residency::D3d11 { .. } => matches!(
            backend,
            Backend::Nvenc | Backend::Amf | Backend::Qsv | Backend::MediaFoundation
        ),
        Residency::Dmabuf => matches!(backend, Backend::Vaapi | Backend::Nvenc),
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum SurfacePath {
    Direct,
    Process,
}

pub fn vaapi_path(
    format: CaptureFormat,
    extent: (u32, u32),
    crop: VideoRect,
    target: (u32, u32),
) -> SurfacePath {
    if format == CaptureFormat::Nv12
        && crop == VideoRect::full(extent.0, extent.1)
        && extent == target
    {
        return SurfacePath::Direct;
    }
    SurfacePath::Process
}

pub fn cuda_path(crop: VideoRect, target: (u32, u32)) -> SurfacePath {
    if (crop.width(), crop.height()) == target {
        return SurfacePath::Direct;
    }
    SurfacePath::Process
}

pub const SCALE_PLANES_MAX: usize = 2;

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ScalePlane {
    pub source: (u32, u32),
    pub crop: VideoRect,
    pub output: (u32, u32),
    pub rect: VideoRect,
    pub channels: u32,
    pub hscale: f32,
    pub vscale: f32,
    pub dx: f32,
    pub dy: f32,
    pub black: u32,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ScaleGeometry {
    planes: [ScalePlane; SCALE_PLANES_MAX],
    count: usize,
}

impl ScaleGeometry {
    pub fn planes(&self) -> &[ScalePlane] {
        &self.planes[..self.count]
    }
}

fn subsample_offset(scale: f32) -> f32 {
    let weight = (0.5 * (scale - 1.0)).clamp(0.0, 1.0);
    weight / (0.5 + weight)
}

struct PlaneSpec {
    source: (u32, u32),
    crop: VideoRect,
    output: (u32, u32),
    rect: VideoRect,
    channels: u32,
    black: u32,
}

fn scale_plane(spec: PlaneSpec) -> ScalePlane {
    let PlaneSpec {
        source,
        crop,
        output,
        rect,
        channels,
        black,
    } = spec;
    assert!(source.0 > 0 && source.1 > 0);
    assert!(crop.width() > 0 && crop.height() > 0);
    assert!(crop.right <= source.0 && crop.bottom <= source.1);
    assert!(rect.width() > 0 && rect.height() > 0);
    assert!(rect.right <= output.0 && rect.bottom <= output.1);
    let hscale = crop.width() as f32 / rect.width() as f32;
    let vscale = crop.height() as f32 / rect.height() as f32;
    ScalePlane {
        source,
        crop,
        output,
        rect,
        channels,
        hscale,
        vscale,
        dx: subsample_offset(hscale),
        dy: subsample_offset(vscale),
        black,
    }
}

const fn half_rect(rect: VideoRect) -> VideoRect {
    VideoRect {
        left: rect.left / 2,
        top: rect.top / 2,
        right: rect.right.div_ceil(2),
        bottom: rect.bottom.div_ceil(2),
    }
}

pub fn scale_geometry(
    format: CaptureFormat,
    source: (u32, u32),
    crop: VideoRect,
    target: (u32, u32),
    range: ColorRange,
) -> ScaleGeometry {
    let rect = aspect_fit_rect(crop.width(), crop.height(), target.0, target.1);
    let plane = |channels, black| PlaneSpec {
        source,
        crop,
        output: target,
        rect,
        channels,
        black,
    };
    if format != CaptureFormat::Nv12 {
        let full = scale_plane(plane(4, 0xff00_0000));
        return ScaleGeometry {
            planes: [full; SCALE_PLANES_MAX],
            count: 1,
        };
    }
    assert!(crop.left.is_multiple_of(2) && crop.top.is_multiple_of(2));
    let luma_black = if range == ColorRange::Full { 0 } else { 16 };
    let luma = scale_plane(plane(1, luma_black));
    let chroma = scale_plane(PlaneSpec {
        source: (source.0.div_ceil(2), source.1.div_ceil(2)),
        crop: half_rect(crop),
        output: (target.0 / 2, target.1 / 2),
        rect: half_rect(rect),
        channels: 2,
        black: 0x8080,
    });
    ScaleGeometry {
        planes: [luma, chroma],
        count: 2,
    }
}

pub const fn d3d11_pool_format(backend: Backend, source: PixelFormat) -> PixelFormat {
    match (backend, source) {
        (Backend::Nvenc, PixelFormat::Bgra) => PixelFormat::Bgra,
        _ => PixelFormat::Nv12,
    }
}

pub fn d3d11_path(
    source: (u32, u32),
    target: (u32, u32),
    source_format: PixelFormat,
    pool_format: PixelFormat,
) -> SurfacePath {
    if source == target && source_format == pool_format {
        return SurfacePath::Direct;
    }
    SurfacePath::Process
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct DmabufImporters<'a> {
    pub vaapi: Option<&'a [ImportableFormat]>,
    pub cuda: Option<&'a [ImportableFormat]>,
}

pub fn capture_dmabuf_policy(
    first: Option<Backend>,
    importers: DmabufImporters<'_>,
) -> DmabufPolicy {
    let importable = match first {
        Some(Backend::Vaapi) => importers
            .vaapi
            .map(|formats| (DmabufImporter::Vaapi, formats)),
        Some(Backend::Nvenc) => importers
            .cuda
            .map(|formats| (DmabufImporter::Cuda, formats)),
        _ => None,
    };
    importable.map_or(DmabufPolicy::Disabled, |(importer, formats)| {
        importer_policy(importer, formats)
    })
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InputFault {
    Interop,
    Processor,
    Surface,
}

#[derive(Debug, Default)]
pub struct InteropFaults {
    run: u32,
}

impl InteropFaults {
    pub fn tolerate(&mut self, frame_rate: u32) -> bool {
        self.run = self.run.saturating_add(1);
        self.run < frame_rate.max(1)
    }

    pub fn clear(&mut self) {
        self.run = 0;
    }
}

pub fn input_fault(name: &'static str, fault: InputFault, reason: String) -> EncodeError {
    match fault {
        InputFault::Interop | InputFault::Processor => EncodeError::HostMemoryRequired { reason },
        InputFault::Surface => EncodeError::Import { name, reason },
    }
}

pub fn pool_fault(
    name: &'static str,
    pool_format: PixelFormat,
    fault: InputFault,
    reason: String,
) -> EncodeError {
    match pool_format {
        PixelFormat::Nv12 => input_fault(name, fault, reason),
        PixelFormat::Bgra => EncodeError::Encode { name, reason },
    }
}

pub fn device_removed(name: &'static str, error: &str, after: &str) -> EncodeError {
    EncodeError::Encode {
        name,
        reason: format!("the encoder device was removed ({error}) after {after}"),
    }
}

pub fn classify_copy(
    name: &'static str,
    pool_format: PixelFormat,
    copied: Result<(), String>,
    released: Result<(), String>,
    removed: Result<(), String>,
) -> Result<(), EncodeError> {
    if let Err(error) = removed {
        let after = copied.err().unwrap_or_else(|| "the copy".to_owned());
        return Err(device_removed(name, &error, &after));
    }
    copied.map_err(|reason| pool_fault(name, pool_format, InputFault::Processor, reason))?;
    released.map_err(|error| EncodeError::Encode {
        name,
        reason: format!("ReleaseSync: {error}"),
    })
}

pub fn feedback_for(error: &EncodeError, frame: GpuFrameSource) -> Option<DmabufFeedback> {
    match (error, frame) {
        (EncodeError::Import { .. }, GpuFrameSource::Dmabuf { format, modifier }) => {
            Some(DmabufFeedback::ImportFailed { format, modifier })
        }
        (EncodeError::HostMemoryRequired { .. }, GpuFrameSource::Dmabuf { .. }) => {
            Some(DmabufFeedback::HostMemoryRequired)
        }
        _ => None,
    }
}

pub fn group_objects<T: Copy + PartialEq>(
    identities: &[T],
    objects: &mut [T; DMABUF_PLANES_MAX],
) -> ([usize; DMABUF_PLANES_MAX], usize) {
    assert!(identities.len() <= DMABUF_PLANES_MAX);
    let mut indices = [0_usize; DMABUF_PLANES_MAX];
    let mut count = 0;
    for (plane, identity) in identities.iter().enumerate() {
        let existing = objects[..count]
            .iter()
            .position(|object| object == identity);
        indices[plane] = existing.unwrap_or_else(|| {
            objects[count] = *identity;
            count += 1;
            count - 1
        });
    }
    (indices, count)
}

pub fn sw_format(format: CaptureFormat) -> ff::AVPixelFormat {
    match format {
        CaptureFormat::Nv12 => ff::AVPixelFormat::AV_PIX_FMT_NV12,
        CaptureFormat::Bgrx => ff::AVPixelFormat::AV_PIX_FMT_BGR0,
        CaptureFormat::Bgra => ff::AVPixelFormat::AV_PIX_FMT_BGRA,
        CaptureFormat::Rgbx => ff::AVPixelFormat::AV_PIX_FMT_RGB0,
        CaptureFormat::Rgba => ff::AVPixelFormat::AV_PIX_FMT_RGBA,
    }
}

pub struct ImportCache<K, V> {
    capacity: usize,
    negotiated: Option<(CaptureFormat, u64)>,
    entries: Vec<(K, V)>,
}

impl<K: PartialEq, V> ImportCache<K, V> {
    pub fn with_capacity(capacity: usize) -> Self {
        assert!(capacity > 0);
        Self {
            capacity,
            negotiated: None,
            entries: Vec::with_capacity(capacity),
        }
    }

    pub fn len(&self) -> usize {
        self.entries.len()
    }

    pub fn is_empty(&self) -> bool {
        self.entries.is_empty()
    }

    pub fn renegotiate(
        &mut self,
        format: CaptureFormat,
        modifier: u64,
        mut release: impl FnMut(V),
    ) -> bool {
        let negotiated = Some((format, modifier));
        if self.negotiated == negotiated {
            return false;
        }
        let flushed = self.negotiated.is_some();
        self.negotiated = negotiated;
        for (_, value) in self.entries.drain(..) {
            release(value);
        }
        flushed
    }

    pub fn position(&self, key: &K) -> Option<usize> {
        self.entries.iter().position(|(cached, _)| cached == key)
    }

    pub fn get(&self, index: usize) -> &V {
        &self.entries[index].1
    }

    pub fn insert(&mut self, key: K, value: V, mut release: impl FnMut(V)) -> usize {
        if self.entries.len() == self.capacity {
            release(self.entries.remove(0).1);
        }
        self.entries.push((key, value));
        assert!(self.entries.len() <= self.capacity);
        self.entries.len() - 1
    }

    pub fn remove(&mut self, index: usize) -> V {
        self.entries.remove(index).1
    }

    pub fn drain(&mut self) -> impl Iterator<Item = V> + '_ {
        self.entries.drain(..).map(|(_, value)| value)
    }
}
