// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::video::cpu_convert::{BgraSource, CpuFrameConverter, CpuOutput, Nv12Output};
use crate::video::format::{VideoRect, aspect_fit_rect};
use crate::video::lease::{
    ColorMetadata, D3d11Nv12Texture, FrameLease, FrameMetadata, InvalidFrameMetadata, LeaseSlot,
    PixelFormat, SlotReservation,
};
use std::os::windows::io::{FromRawHandle, OwnedHandle};
use windows::Win32::Foundation::{E_UNEXPECTED, RECT};
use windows::Win32::Graphics::Direct3D11::D3D11_BOX;
use windows::Win32::Graphics::Direct3D11::{
    D3D11_BIND_RENDER_TARGET, D3D11_BIND_SHADER_RESOURCE, D3D11_CPU_ACCESS_READ,
    D3D11_CPU_ACCESS_WRITE, D3D11_FORMAT_SUPPORT_RENDER_TARGET,
    D3D11_FORMAT_SUPPORT_VIDEO_PROCESSOR_OUTPUT, D3D11_MAP_READ, D3D11_MAP_WRITE,
    D3D11_MAPPED_SUBRESOURCE, D3D11_RESOURCE_MISC_SHARED_KEYEDMUTEX,
    D3D11_RESOURCE_MISC_SHARED_NTHANDLE, D3D11_TEX2D_VPIV, D3D11_TEX2D_VPOV, D3D11_TEXTURE2D_DESC,
    D3D11_USAGE_DEFAULT, D3D11_USAGE_STAGING, D3D11_VIDEO_COLOR, D3D11_VIDEO_COLOR_0,
    D3D11_VIDEO_COLOR_RGBA, D3D11_VIDEO_FRAME_FORMAT_PROGRESSIVE,
    D3D11_VIDEO_PROCESSOR_CONTENT_DESC, D3D11_VIDEO_PROCESSOR_INPUT_VIEW_DESC,
    D3D11_VIDEO_PROCESSOR_INPUT_VIEW_DESC_0, D3D11_VIDEO_PROCESSOR_OUTPUT_VIEW_DESC,
    D3D11_VIDEO_PROCESSOR_OUTPUT_VIEW_DESC_0, D3D11_VIDEO_PROCESSOR_STREAM,
    D3D11_VIDEO_USAGE_PLAYBACK_NORMAL, D3D11_VPIV_DIMENSION_TEXTURE2D,
    D3D11_VPOV_DIMENSION_TEXTURE2D, ID3D11Device, ID3D11DeviceContext, ID3D11Texture2D,
    ID3D11VideoContext, ID3D11VideoContext1, ID3D11VideoDevice, ID3D11VideoProcessor,
    ID3D11VideoProcessorEnumerator, ID3D11VideoProcessorInputView, ID3D11VideoProcessorOutputView,
};
use windows::Win32::Graphics::Dxgi::Common::{
    DXGI_COLOR_SPACE_RGB_FULL_G10_NONE_P709, DXGI_COLOR_SPACE_RGB_FULL_G22_NONE_P709,
    DXGI_COLOR_SPACE_TYPE, DXGI_COLOR_SPACE_YCBCR_STUDIO_G22_LEFT_P601,
    DXGI_COLOR_SPACE_YCBCR_STUDIO_G22_LEFT_P709, DXGI_FORMAT, DXGI_FORMAT_B8G8R8A8_UNORM,
    DXGI_FORMAT_B8G8R8A8_UNORM_SRGB, DXGI_FORMAT_NV12, DXGI_RATIONAL, DXGI_SAMPLE_DESC,
};
use windows::Win32::Graphics::Dxgi::{
    DXGI_SHARED_RESOURCE_READ, DXGI_SHARED_RESOURCE_WRITE, IDXGIKeyedMutex, IDXGIResource1,
};
use windows::core::{BOOL, Interface};

pub(super) const NV12_OUTPUT_SLOT_COUNT: usize = 4;
const KEYED_MUTEX_KEY: u64 = 0;
const KEYED_MUTEX_ACQUIRE_TIMEOUT_MS: u32 = 0;
const KEYED_MUTEX_WAIT_TIMEOUT: i32 = 0x102;
const KEYED_MUTEX_WAIT_ABANDONED: i32 = 0x80;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum Nv12InputColour {
    SdrGamma22,
    LinearScRgb,
}

struct Nv12OutputSlot {
    view: Option<ID3D11VideoProcessorOutputView>,
    publication: LeaseSlot<D3d11Nv12Texture>,
}

struct VideoProcessorConversion {
    video_context: ID3D11VideoContext,
    processor: ID3D11VideoProcessor,
    input_view: ID3D11VideoProcessorInputView,
}

struct CpuConversion {
    input: ID3D11Texture2D,
    readback: ID3D11Texture2D,
    upload: ID3D11Texture2D,
    converter: CpuFrameConverter,
    in_width: u32,
    in_height: u32,
    reason: String,
}

enum Nv12Path {
    VideoProcessor(VideoProcessorConversion),
    Cpu(CpuConversion),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum Nv12SetupFailure {
    DeviceRemoved(String),
    VideoProcessorRefused(String),
    Failed(String),
}

impl std::fmt::Display for Nv12SetupFailure {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::DeviceRemoved(message) => {
                write!(formatter, "{message}; the D3D11 device was removed")
            }
            Self::VideoProcessorRefused(message) | Self::Failed(message) => {
                formatter.write_str(message)
            }
        }
    }
}

pub(super) struct Nv12GpuConverter {
    device: ID3D11Device,
    context: ID3D11DeviceContext,
    path: Nv12Path,
    output_slots: [Nv12OutputSlot; NV12_OUTPUT_SLOT_COUNT],
    output_quarantine: Option<Nv12OutputQuarantine>,
    slot_cursor: usize,
    adapter_luid: u64,
    out_width: u32,
    out_height: u32,
    output_format: PixelFormat,
}

pub(super) struct Nv12ConvertedFrame {
    pub adapter_luid: u64,
    pub width: u32,
    pub height: u32,
    pub format: PixelFormat,
    reservation: SlotReservation<D3d11Nv12Texture>,
}

impl Nv12ConvertedFrame {
    pub(super) fn publish(
        self,
        timestamp_us: i64,
    ) -> Result<FrameLease<D3d11Nv12Texture>, InvalidFrameMetadata> {
        self.reservation.publish(FrameMetadata {
            adapter_luid: self.adapter_luid,
            width: self.width,
            height: self.height,
            format: self.format,
            timestamp_us,
            color: output_color_metadata(self.format, self.height),
        })
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct Nv12VideoProcessorFailure {
    blt_hresult: i32,
    device_hresult: i32,
}

impl Nv12VideoProcessorFailure {
    pub(super) fn blt_hresult(self) -> i32 {
        self.blt_hresult
    }

    pub(super) fn device_hresult(self) -> i32 {
        self.device_hresult
    }

    pub(super) fn device_removed(self) -> bool {
        self.device_hresult != 0
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum Nv12OutputQuarantine {
    PoisonedPublication,
    KeyedMutexAbandoned,
    KeyedMutexAcquireFailed,
    KeyedMutexReleaseFailed,
}

impl Nv12OutputQuarantine {
    pub(super) const fn code(self) -> u32 {
        match self {
            Self::PoisonedPublication => 1,
            Self::KeyedMutexAbandoned => 2,
            Self::KeyedMutexAcquireFailed => 3,
            Self::KeyedMutexReleaseFailed => 4,
        }
    }

    pub(super) const fn from_code(code: u32) -> Option<Self> {
        match code {
            1 => Some(Self::PoisonedPublication),
            2 => Some(Self::KeyedMutexAbandoned),
            3 => Some(Self::KeyedMutexAcquireFailed),
            4 => Some(Self::KeyedMutexReleaseFailed),
            _ => None,
        }
    }

    pub(super) const fn detail(self) -> &'static str {
        match self {
            Self::PoisonedPublication => "a downstream consumer poisoned an output publication",
            Self::KeyedMutexAbandoned => "an output keyed mutex was abandoned",
            Self::KeyedMutexAcquireFailed => "output keyed-mutex acquisition failed",
            Self::KeyedMutexReleaseFailed => "output keyed-mutex release failed",
        }
    }
}

pub(super) enum Nv12Conversion {
    Frame(Nv12ConvertedFrame),
    Backpressured,
    OutputQuarantined(Nv12OutputQuarantine),
}

#[derive(Clone, Copy)]
pub(super) struct Nv12ConversionRequest<'a> {
    pub device: &'a ID3D11Device,
    pub context: &'a ID3D11DeviceContext,
    pub input: &'a ID3D11Texture2D,
    pub in_width: u32,
    pub in_height: u32,
    pub out_width: u32,
    pub out_height: u32,
    pub frame_rate: u32,
    pub input_colour: Nv12InputColour,
    pub output_format: PixelFormat,
    pub adapter_luid: u64,
}

struct Nv12ProcessorResources {
    video_device: ID3D11VideoDevice,
    video_context: ID3D11VideoContext,
    processor: ID3D11VideoProcessor,
    enumerator: ID3D11VideoProcessorEnumerator,
}

enum Nv12SlotAcquire {
    Acquired,
    Busy,
    OutputQuarantined(Nv12OutputQuarantine),
}

impl Nv12GpuConverter {
    pub(super) fn new(request: Nv12ConversionRequest<'_>) -> Result<Self, Nv12SetupFailure> {
        validate_request(request).map_err(Nv12SetupFailure::Failed)?;
        let refusal = match Self::with_video_processor(request) {
            Ok(converter) => return Ok(converter),
            Err(refusal) => refusal,
        };
        if device_removed(request.device) {
            return Err(Nv12SetupFailure::DeviceRemoved(refusal));
        }
        if request.input_colour != Nv12InputColour::SdrGamma22 {
            return Err(Nv12SetupFailure::VideoProcessorRefused(refusal));
        }
        Self::on_cpu(request, refusal)
    }

    pub(super) fn on_cpu(
        request: Nv12ConversionRequest<'_>,
        reason: String,
    ) -> Result<Self, Nv12SetupFailure> {
        assert!(!reason.is_empty());
        assert_eq!(request.input_colour, Nv12InputColour::SdrGamma22);
        validate_request(request).map_err(Nv12SetupFailure::Failed)?;
        let created = create_cpu_conversion(request, reason).and_then(|cpu| {
            let output_desc = output_texture_desc(request, cpu_output_bind_flags(request)?);
            let output_slots = create_output_slots(request.device, &output_desc, None)?;
            Ok((cpu, output_slots))
        });
        let (cpu, output_slots) = created.map_err(|message| {
            if device_removed(request.device) {
                Nv12SetupFailure::DeviceRemoved(message)
            } else {
                Nv12SetupFailure::Failed(message)
            }
        })?;
        Ok(Self::assemble(request, Nv12Path::Cpu(cpu), output_slots))
    }

    fn with_video_processor(request: Nv12ConversionRequest<'_>) -> Result<Self, String> {
        require_video_processor_output(request.device, output_dxgi_format(request.output_format))?;
        let resources = create_video_processor(request)?;
        configure_video_colour_spaces(
            &resources.video_context,
            &resources.processor,
            request.input_colour,
            output_colour_space(request.output_format, request.out_height),
        )?;
        configure_video_rects(
            &resources.video_context,
            &resources.processor,
            request.in_width,
            request.in_height,
            request.out_width,
            request.out_height,
        );
        let output_desc = output_texture_desc(
            request,
            (D3D11_BIND_RENDER_TARGET.0 | D3D11_BIND_SHADER_RESOURCE.0) as u32,
        );
        let output_slots = create_output_slots(
            request.device,
            &output_desc,
            Some((&resources.video_device, &resources.enumerator)),
        )?;
        let input_view = create_input_view(
            &resources.video_device,
            &resources.enumerator,
            request.input,
        )?;
        let path = Nv12Path::VideoProcessor(VideoProcessorConversion {
            video_context: resources.video_context,
            processor: resources.processor,
            input_view,
        });
        Ok(Self::assemble(request, path, output_slots))
    }

    fn assemble(
        request: Nv12ConversionRequest<'_>,
        path: Nv12Path,
        output_slots: [Nv12OutputSlot; NV12_OUTPUT_SLOT_COUNT],
    ) -> Self {
        Self {
            device: request.device.clone(),
            context: request.context.clone(),
            path,
            output_slots,
            output_quarantine: None,
            slot_cursor: 0,
            adapter_luid: request.adapter_luid,
            out_width: request.out_width,
            out_height: request.out_height,
            output_format: request.output_format,
        }
    }

    pub(super) fn cpu_reason(&self) -> Option<&str> {
        match &self.path {
            Nv12Path::VideoProcessor(_) => None,
            Nv12Path::Cpu(cpu) => Some(&cpu.reason),
        }
    }

    pub(super) fn copies_directly(&self, width: u32, height: u32) -> bool {
        self.output_format == PixelFormat::Bgra
            && width == self.out_width
            && height == self.out_height
    }

    pub(super) fn convert(&mut self) -> Result<Nv12Conversion, Nv12VideoProcessorFailure> {
        self.fill_slot(|converter, slot_index| match &mut converter.path {
            Nv12Path::VideoProcessor(processor) => {
                let view = converter.output_slots[slot_index]
                    .view
                    .as_ref()
                    .expect("a video processor output slot has an output view");
                processor.run(view)
            }
            Nv12Path::Cpu(cpu) => {
                let target = converter.output_slots[slot_index]
                    .publication
                    .resource()
                    .texture();
                let output = CpuTarget {
                    context: &converter.context,
                    width: converter.out_width,
                    height: converter.out_height,
                    format: converter.output_format,
                };
                cpu.run(output, target)
            }
        })
    }

    pub(super) fn copy_frame(
        &mut self,
        source: &ID3D11Texture2D,
    ) -> Result<Nv12Conversion, Nv12VideoProcessorFailure> {
        assert!(self.copies_directly(self.out_width, self.out_height));
        let copy_box = D3D11_BOX {
            left: 0,
            top: 0,
            front: 0,
            right: self.out_width,
            bottom: self.out_height,
            back: 1,
        };
        self.fill_slot(|converter, slot_index| {
            let target = converter.output_slots[slot_index]
                .publication
                .resource()
                .texture();
            unsafe {
                converter.context.CopySubresourceRegion(
                    target,
                    0,
                    0,
                    0,
                    0,
                    source,
                    0,
                    Some(&copy_box),
                );
            }
            Ok(())
        })
    }

    fn fill_slot(
        &mut self,
        write: impl FnOnce(&mut Self, usize) -> windows::core::Result<()>,
    ) -> Result<Nv12Conversion, Nv12VideoProcessorFailure> {
        assert!(self.slot_cursor < NV12_OUTPUT_SLOT_COUNT);
        if let Some(quarantine) = self.output_quarantine {
            return Ok(Nv12Conversion::OutputQuarantined(quarantine));
        }
        if self.output_is_poisoned() {
            return Ok(self.quarantine_output(Nv12OutputQuarantine::PoisonedPublication));
        }
        let Some((slot_index, reservation)) = self.reserve_output_slot() else {
            return Ok(Nv12Conversion::Backpressured);
        };
        match self.acquire_slot_for_write(slot_index) {
            Nv12SlotAcquire::Acquired => {}
            Nv12SlotAcquire::Busy => return Ok(Nv12Conversion::Backpressured),
            Nv12SlotAcquire::OutputQuarantined(quarantine) => {
                drop(reservation);
                return Ok(self.quarantine_output(quarantine));
            }
        }
        let blt = write(self, slot_index);
        unsafe { self.context.Flush() };
        if self.release_slot_to_consumer(slot_index).is_err() {
            drop(reservation);
            return Ok(self.quarantine_output(Nv12OutputQuarantine::KeyedMutexReleaseFailed));
        }
        let device = unsafe { self.device.GetDeviceRemovedReason() };
        finish_video_processor(blt, device)?;
        Ok(Nv12Conversion::Frame(Nv12ConvertedFrame {
            adapter_luid: self.adapter_luid,
            width: self.out_width,
            height: self.out_height,
            format: self.output_format,
            reservation,
        }))
    }

    fn output_is_poisoned(&self) -> bool {
        self.output_slots
            .iter()
            .any(|slot| slot.publication.is_poisoned())
    }

    fn quarantine_output(&mut self, quarantine: Nv12OutputQuarantine) -> Nv12Conversion {
        assert!(self.output_quarantine.is_none());
        self.output_quarantine = Some(quarantine);
        Nv12Conversion::OutputQuarantined(quarantine)
    }

    fn reserve_output_slot(&mut self) -> Option<(usize, SlotReservation<D3d11Nv12Texture>)> {
        for offset in 0..NV12_OUTPUT_SLOT_COUNT {
            let slot_index = (self.slot_cursor + offset) % NV12_OUTPUT_SLOT_COUNT;
            let Some(reservation) = self.output_slots[slot_index].publication.try_reserve() else {
                continue;
            };
            self.slot_cursor = (slot_index + 1) % NV12_OUTPUT_SLOT_COUNT;
            return Some((slot_index, reservation));
        }
        None
    }

    fn keyed_mutex(&self, slot_index: usize) -> &IDXGIKeyedMutex {
        assert!(slot_index < NV12_OUTPUT_SLOT_COUNT);
        self.output_slots[slot_index]
            .publication
            .resource()
            .keyed_mutex()
    }

    fn acquire_slot_for_write(&self, slot_index: usize) -> Nv12SlotAcquire {
        let keyed_mutex = self.keyed_mutex(slot_index);
        let hr = unsafe {
            (Interface::vtable(keyed_mutex).AcquireSync)(
                Interface::as_raw(keyed_mutex),
                KEYED_MUTEX_KEY,
                KEYED_MUTEX_ACQUIRE_TIMEOUT_MS,
            )
        };
        if hr.0 == KEYED_MUTEX_WAIT_TIMEOUT {
            return Nv12SlotAcquire::Busy;
        }
        if hr.0 == KEYED_MUTEX_WAIT_ABANDONED {
            return Nv12SlotAcquire::OutputQuarantined(Nv12OutputQuarantine::KeyedMutexAbandoned);
        }
        if hr.is_err() {
            return Nv12SlotAcquire::OutputQuarantined(
                Nv12OutputQuarantine::KeyedMutexAcquireFailed,
            );
        }
        Nv12SlotAcquire::Acquired
    }

    fn release_slot_to_consumer(&self, slot_index: usize) -> windows::core::Result<()> {
        unsafe { self.keyed_mutex(slot_index).ReleaseSync(KEYED_MUTEX_KEY) }
    }
}

impl VideoProcessorConversion {
    fn run(&self, output_view: &ID3D11VideoProcessorOutputView) -> windows::core::Result<()> {
        let mut stream = D3D11_VIDEO_PROCESSOR_STREAM {
            Enable: BOOL(1),
            OutputIndex: 0,
            InputFrameOrField: 0,
            PastFrames: 0,
            FutureFrames: 0,
            ppPastSurfaces: std::ptr::null_mut(),
            pInputSurface: std::mem::ManuallyDrop::new(Some(self.input_view.clone())),
            ppFutureSurfaces: std::ptr::null_mut(),
            ppPastSurfacesRight: std::ptr::null_mut(),
            pInputSurfaceRight: std::mem::ManuallyDrop::new(None),
            ppFutureSurfacesRight: std::ptr::null_mut(),
        };
        let blt = unsafe {
            self.video_context.VideoProcessorBlt(
                &self.processor,
                output_view,
                0,
                std::slice::from_ref(&stream),
            )
        };
        unsafe { std::mem::ManuallyDrop::drop(&mut stream.pInputSurface) };
        blt
    }
}

#[derive(Clone, Copy)]
struct CpuTarget<'a> {
    context: &'a ID3D11DeviceContext,
    width: u32,
    height: u32,
    format: PixelFormat,
}

struct MappedTexture<'a> {
    context: &'a ID3D11DeviceContext,
    texture: &'a ID3D11Texture2D,
    data: *mut u8,
    row_pitch: usize,
}

impl<'a> MappedTexture<'a> {
    fn map(
        context: &'a ID3D11DeviceContext,
        texture: &'a ID3D11Texture2D,
        mode: windows::Win32::Graphics::Direct3D11::D3D11_MAP,
    ) -> windows::core::Result<Self> {
        let mut mapped = D3D11_MAPPED_SUBRESOURCE::default();
        unsafe { context.Map(texture, 0, mode, 0, Some(&mut mapped)) }?;
        if mapped.pData.is_null() {
            unsafe { context.Unmap(texture, 0) };
            return Err(E_UNEXPECTED.into());
        }
        Ok(Self {
            context,
            texture,
            data: mapped.pData.cast::<u8>(),
            row_pitch: mapped.RowPitch as usize,
        })
    }

    fn bytes(&self, len: usize) -> &[u8] {
        unsafe { std::slice::from_raw_parts(self.data, len) }
    }

    fn bytes_mut(&mut self, len: usize) -> &mut [u8] {
        unsafe { std::slice::from_raw_parts_mut(self.data, len) }
    }
}

impl Drop for MappedTexture<'_> {
    fn drop(&mut self) {
        unsafe { self.context.Unmap(self.texture, 0) };
    }
}

impl CpuConversion {
    fn run(
        &mut self,
        output: CpuTarget<'_>,
        target: &ID3D11Texture2D,
    ) -> windows::core::Result<()> {
        let context = output.context;
        unsafe { context.CopyResource(&self.readback, &self.input) };
        let source = MappedTexture::map(context, &self.readback, D3D11_MAP_READ)?;
        let source_row_bytes = self.in_width as usize * 4;
        if source.row_pitch < source_row_bytes {
            return Err(E_UNEXPECTED.into());
        }
        let source_len = source.row_pitch * (self.in_height as usize - 1) + source_row_bytes;
        let mut upload = MappedTexture::map(context, &self.upload, D3D11_MAP_WRITE)?;
        let pitch = upload.row_pitch;
        let height = output.height as usize;
        let converted = match output.format {
            PixelFormat::Nv12 => {
                if pitch < output.width as usize {
                    return Err(E_UNEXPECTED.into());
                }
                let (y, uv) = upload
                    .bytes_mut(pitch * (height + height / 2))
                    .split_at_mut(pitch * height);
                self.converter.convert(
                    BgraSource {
                        pixels: source.bytes(source_len),
                        stride: source.row_pitch,
                        width: self.in_width,
                        height: self.in_height,
                    },
                    output.width,
                    output.height,
                    CpuOutput::Nv12(Nv12Output {
                        y,
                        y_stride: pitch,
                        uv,
                        uv_stride: pitch,
                        color: output_color_metadata(output.format, output.height),
                    }),
                )
            }
            PixelFormat::Bgra => {
                if pitch < output.width as usize * 4 {
                    return Err(E_UNEXPECTED.into());
                }
                self.converter.convert(
                    BgraSource {
                        pixels: source.bytes(source_len),
                        stride: source.row_pitch,
                        width: self.in_width,
                        height: self.in_height,
                    },
                    output.width,
                    output.height,
                    CpuOutput::Bgra {
                        pixels: upload.bytes_mut(pitch * height),
                        stride: pitch,
                    },
                )
            }
        };
        drop(upload);
        drop(source);
        if converted.is_err() {
            return Err(E_UNEXPECTED.into());
        }
        unsafe { context.CopyResource(target, &self.upload) };
        Ok(())
    }
}

fn validate_request(request: Nv12ConversionRequest<'_>) -> Result<(), String> {
    validate_conversion_dimensions(
        request.in_width,
        request.in_height,
        request.out_width,
        request.out_height,
    )?;
    if request.adapter_luid == 0 {
        return Err("NV12 converter D3D11 adapter identity is zero".to_owned());
    }
    Ok(())
}

fn device_removed(device: &ID3D11Device) -> bool {
    unsafe { device.GetDeviceRemovedReason() }.is_err()
}

fn output_texture_desc(
    request: Nv12ConversionRequest<'_>,
    bind_flags: u32,
) -> D3D11_TEXTURE2D_DESC {
    D3D11_TEXTURE2D_DESC {
        Width: request.out_width,
        Height: request.out_height,
        MipLevels: 1,
        ArraySize: 1,
        Format: output_dxgi_format(request.output_format),
        SampleDesc: DXGI_SAMPLE_DESC {
            Count: 1,
            Quality: 0,
        },
        Usage: D3D11_USAGE_DEFAULT,
        BindFlags: bind_flags,
        CPUAccessFlags: 0,
        MiscFlags: (D3D11_RESOURCE_MISC_SHARED_KEYEDMUTEX.0 | D3D11_RESOURCE_MISC_SHARED_NTHANDLE.0)
            as u32,
    }
}

fn cpu_output_bind_flags(request: Nv12ConversionRequest<'_>) -> Result<u32, String> {
    let format = output_dxgi_format(request.output_format);
    let support = unsafe { request.device.CheckFormatSupport(format) }
        .map_err(|error| format!("CheckFormatSupport for the CPU conversion output: {error}"))?;
    let render_target = D3D11_FORMAT_SUPPORT_RENDER_TARGET.0 as u32;
    let mut flags = D3D11_BIND_SHADER_RESOURCE.0 as u32;
    if support & render_target == render_target {
        flags |= D3D11_BIND_RENDER_TARGET.0 as u32;
    }
    Ok(flags)
}

fn staging_texture(
    device: &ID3D11Device,
    width: u32,
    height: u32,
    format: DXGI_FORMAT,
    cpu_access: u32,
    role: &str,
) -> Result<ID3D11Texture2D, String> {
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
        CPUAccessFlags: cpu_access,
        MiscFlags: 0,
    };
    let mut texture = None;
    unsafe { device.CreateTexture2D(&desc, None, Some(&mut texture)) }
        .map_err(|error| format!("CreateTexture2D CPU conversion {role} staging: {error}"))?;
    texture.ok_or_else(|| format!("the CPU conversion {role} staging texture was not returned"))
}

fn create_cpu_conversion(
    request: Nv12ConversionRequest<'_>,
    reason: String,
) -> Result<CpuConversion, String> {
    let mut input_desc = D3D11_TEXTURE2D_DESC::default();
    unsafe { request.input.GetDesc(&mut input_desc) };
    if input_desc.Width != request.in_width || input_desc.Height != request.in_height {
        return Err(format!(
            "the CPU conversion input is {}x{}, {}x{} expected",
            input_desc.Width, input_desc.Height, request.in_width, request.in_height
        ));
    }
    if !matches!(
        input_desc.Format,
        DXGI_FORMAT_B8G8R8A8_UNORM | DXGI_FORMAT_B8G8R8A8_UNORM_SRGB
    ) {
        return Err(format!(
            "the CPU conversion input format {} is not 8-bit BGRA",
            input_desc.Format.0
        ));
    }
    let readback = staging_texture(
        request.device,
        request.in_width,
        request.in_height,
        input_desc.Format,
        D3D11_CPU_ACCESS_READ.0 as u32,
        "input",
    )?;
    let upload = staging_texture(
        request.device,
        request.out_width,
        request.out_height,
        output_dxgi_format(request.output_format),
        D3D11_CPU_ACCESS_WRITE.0 as u32,
        "output",
    )?;
    Ok(CpuConversion {
        input: request.input.clone(),
        readback,
        upload,
        converter: CpuFrameConverter::new(),
        in_width: request.in_width,
        in_height: request.in_height,
        reason,
    })
}

fn validate_conversion_dimensions(
    in_width: u32,
    in_height: u32,
    out_width: u32,
    out_height: u32,
) -> Result<(), String> {
    if in_width == 0 || in_height == 0 {
        return Err(format!(
            "NV12 converter input must be positive: {in_width}x{in_height}"
        ));
    }
    if out_width < 2 || out_height < 2 {
        return Err(format!(
            "NV12 converter output must be at least 2x2: {out_width}x{out_height}"
        ));
    }
    if !out_width.is_multiple_of(2) || !out_height.is_multiple_of(2) {
        return Err(format!(
            "NV12 converter output must be even: {out_width}x{out_height}"
        ));
    }
    Ok(())
}

fn require_video_processor_output(
    device: &ID3D11Device,
    format: DXGI_FORMAT,
) -> Result<(), String> {
    let support = unsafe { device.CheckFormatSupport(format) }
        .map_err(|error| format!("CheckFormatSupport for video processor output: {error}"))?;
    let required = D3D11_FORMAT_SUPPORT_VIDEO_PROCESSOR_OUTPUT.0 as u32;
    if support & required != required {
        return Err(
            "the D3D11 device does not support this video processor output format".to_owned(),
        );
    }
    Ok(())
}

fn create_video_processor(
    request: Nv12ConversionRequest<'_>,
) -> Result<Nv12ProcessorResources, String> {
    let video_device = request
        .device
        .cast::<ID3D11VideoDevice>()
        .map_err(|error| format!("QueryInterface ID3D11VideoDevice: {error}"))?;
    let video_context = request
        .context
        .cast::<ID3D11VideoContext>()
        .map_err(|error| format!("QueryInterface ID3D11VideoContext: {error}"))?;
    let frame_rate = DXGI_RATIONAL {
        Numerator: request.frame_rate.max(1),
        Denominator: 1,
    };
    let content_desc = D3D11_VIDEO_PROCESSOR_CONTENT_DESC {
        InputFrameFormat: D3D11_VIDEO_FRAME_FORMAT_PROGRESSIVE,
        InputFrameRate: frame_rate,
        InputWidth: request.in_width,
        InputHeight: request.in_height,
        OutputFrameRate: frame_rate,
        OutputWidth: request.out_width,
        OutputHeight: request.out_height,
        Usage: D3D11_VIDEO_USAGE_PLAYBACK_NORMAL,
    };
    let enumerator = unsafe { video_device.CreateVideoProcessorEnumerator(&content_desc) }
        .map_err(|error| format!("CreateVideoProcessorEnumerator for RGB to NV12: {error}"))?;
    let processor = unsafe { video_device.CreateVideoProcessor(&enumerator, 0) }
        .map_err(|error| format!("CreateVideoProcessor for RGB to NV12: {error}"))?;
    Ok(Nv12ProcessorResources {
        video_device,
        video_context,
        processor,
        enumerator,
    })
}

fn configure_video_colour_spaces(
    video_context: &ID3D11VideoContext,
    processor: &ID3D11VideoProcessor,
    input_colour: Nv12InputColour,
    output_colour: DXGI_COLOR_SPACE_TYPE,
) -> Result<(), String> {
    let video_context1 = video_context
        .cast::<ID3D11VideoContext1>()
        .map_err(|error| format!("QueryInterface ID3D11VideoContext1: {error}"))?;
    unsafe {
        video_context1.VideoProcessorSetStreamColorSpace1(
            processor,
            0,
            input_colour_space(input_colour),
        );
        video_context1.VideoProcessorSetOutputColorSpace1(processor, output_colour);
    }
    Ok(())
}

fn configure_video_rects(
    video_context: &ID3D11VideoContext,
    processor: &ID3D11VideoProcessor,
    in_width: u32,
    in_height: u32,
    out_width: u32,
    out_height: u32,
) {
    let source = win32_rect(VideoRect::full(in_width, in_height));
    let destination = win32_rect(aspect_fit_rect(in_width, in_height, out_width, out_height));
    let target = win32_rect(VideoRect::full(out_width, out_height));
    let background = D3D11_VIDEO_COLOR {
        Anonymous: D3D11_VIDEO_COLOR_0 {
            RGBA: D3D11_VIDEO_COLOR_RGBA {
                R: 0.0,
                G: 0.0,
                B: 0.0,
                A: 1.0,
            },
        },
    };
    unsafe {
        video_context.VideoProcessorSetStreamSourceRect(processor, 0, true, Some(&source));
        video_context.VideoProcessorSetStreamDestRect(processor, 0, true, Some(&destination));
        video_context.VideoProcessorSetOutputTargetRect(processor, true, Some(&target));
        video_context.VideoProcessorSetOutputBackgroundColor(processor, false, &background);
    }
}

fn win32_rect(rect: VideoRect) -> RECT {
    let coordinate = |value: u32| i32::try_from(value).unwrap_or(i32::MAX);
    RECT {
        left: coordinate(rect.left),
        top: coordinate(rect.top),
        right: coordinate(rect.right),
        bottom: coordinate(rect.bottom),
    }
}

fn create_output_slots(
    device: &ID3D11Device,
    output_desc: &D3D11_TEXTURE2D_DESC,
    video_processor: Option<(&ID3D11VideoDevice, &ID3D11VideoProcessorEnumerator)>,
) -> Result<[Nv12OutputSlot; NV12_OUTPUT_SLOT_COUNT], String> {
    let mut output_slots = Vec::with_capacity(NV12_OUTPUT_SLOT_COUNT);
    for _ in 0..NV12_OUTPUT_SLOT_COUNT {
        output_slots.push(create_output_slot(device, output_desc, video_processor)?);
    }
    output_slots
        .try_into()
        .map_err(|_| "NV12 output slot count mismatch".to_owned())
}

fn create_input_view(
    video_device: &ID3D11VideoDevice,
    enumerator: &ID3D11VideoProcessorEnumerator,
    input: &ID3D11Texture2D,
) -> Result<ID3D11VideoProcessorInputView, String> {
    let input_view_desc = D3D11_VIDEO_PROCESSOR_INPUT_VIEW_DESC {
        FourCC: 0,
        ViewDimension: D3D11_VPIV_DIMENSION_TEXTURE2D,
        Anonymous: D3D11_VIDEO_PROCESSOR_INPUT_VIEW_DESC_0 {
            Texture2D: D3D11_TEX2D_VPIV {
                MipSlice: 0,
                ArraySlice: 0,
            },
        },
    };
    let mut input_view = None;
    unsafe {
        video_device.CreateVideoProcessorInputView(
            input,
            enumerator,
            &input_view_desc,
            Some(&mut input_view),
        )
    }
    .map_err(|error| format!("CreateVideoProcessorInputView for RGB input: {error}"))?;
    input_view.ok_or_else(|| "the RGB video processor input view was not returned".to_owned())
}

fn finish_video_processor(
    blt: windows::core::Result<()>,
    device: windows::core::Result<()>,
) -> Result<(), Nv12VideoProcessorFailure> {
    if blt.is_ok() && device.is_ok() {
        return Ok(());
    }
    let blt_hresult = blt.err().map_or(0, |error| error.code().0);
    let device_hresult = device.err().map_or(0, |error| error.code().0);
    assert!(blt_hresult != 0 || device_hresult != 0);
    Err(Nv12VideoProcessorFailure {
        blt_hresult,
        device_hresult,
    })
}

fn create_output_slot(
    device: &ID3D11Device,
    output_desc: &D3D11_TEXTURE2D_DESC,
    video_processor: Option<(&ID3D11VideoDevice, &ID3D11VideoProcessorEnumerator)>,
) -> Result<Nv12OutputSlot, String> {
    assert!(output_desc.Width >= 2 && output_desc.Height >= 2);
    let mut output_texture = None;
    unsafe { device.CreateTexture2D(output_desc, None, Some(&mut output_texture)) }
        .map_err(|error| format!("CreateTexture2D NV12 output: {error}"))?;
    let output_texture =
        output_texture.ok_or_else(|| "the NV12 output texture was not returned".to_owned())?;
    let keyed_mutex: IDXGIKeyedMutex = output_texture
        .cast()
        .map_err(|error| format!("QueryInterface IDXGIKeyedMutex for NV12 output: {error}"))?;
    let view = match video_processor {
        Some((video_device, enumerator)) => Some(create_output_view(
            video_device,
            enumerator,
            &output_texture,
        )?),
        None => None,
    };
    let resource: IDXGIResource1 = output_texture
        .cast()
        .map_err(|error| format!("QueryInterface IDXGIResource1 for NV12 output: {error}"))?;
    let access = DXGI_SHARED_RESOURCE_READ.0 | DXGI_SHARED_RESOURCE_WRITE.0;
    let shared_handle =
        unsafe { resource.CreateSharedHandle(None, access, windows::core::PCWSTR::null()) }
            .map_err(|error| format!("CreateSharedHandle NV12 output: {error}"))?;
    if shared_handle.is_invalid() || shared_handle.0.is_null() {
        return Err("CreateSharedHandle NV12 output returned an invalid handle".to_owned());
    }
    let shared_handle = unsafe { OwnedHandle::from_raw_handle(shared_handle.0) };
    Ok(Nv12OutputSlot {
        view,
        publication: LeaseSlot::new(D3d11Nv12Texture::new(
            output_texture,
            keyed_mutex,
            shared_handle,
        )),
    })
}

fn create_output_view(
    video_device: &ID3D11VideoDevice,
    enumerator: &ID3D11VideoProcessorEnumerator,
    output_texture: &ID3D11Texture2D,
) -> Result<ID3D11VideoProcessorOutputView, String> {
    let output_view_desc = D3D11_VIDEO_PROCESSOR_OUTPUT_VIEW_DESC {
        ViewDimension: D3D11_VPOV_DIMENSION_TEXTURE2D,
        Anonymous: D3D11_VIDEO_PROCESSOR_OUTPUT_VIEW_DESC_0 {
            Texture2D: D3D11_TEX2D_VPOV { MipSlice: 0 },
        },
    };
    let mut output_view = None;
    unsafe {
        video_device.CreateVideoProcessorOutputView(
            output_texture,
            enumerator,
            &output_view_desc,
            Some(&mut output_view),
        )
    }
    .map_err(|error| format!("CreateVideoProcessorOutputView for NV12 output: {error}"))?;
    output_view.ok_or_else(|| "the NV12 video processor output view was not returned".to_owned())
}

fn input_colour_space(input_colour: Nv12InputColour) -> DXGI_COLOR_SPACE_TYPE {
    match input_colour {
        Nv12InputColour::SdrGamma22 => DXGI_COLOR_SPACE_RGB_FULL_G22_NONE_P709,
        Nv12InputColour::LinearScRgb => DXGI_COLOR_SPACE_RGB_FULL_G10_NONE_P709,
    }
}

const fn output_dxgi_format(format: PixelFormat) -> DXGI_FORMAT {
    match format {
        PixelFormat::Nv12 => DXGI_FORMAT_NV12,
        PixelFormat::Bgra => DXGI_FORMAT_B8G8R8A8_UNORM,
    }
}

fn output_colour_space(format: PixelFormat, out_height: u32) -> DXGI_COLOR_SPACE_TYPE {
    if format == PixelFormat::Bgra {
        return DXGI_COLOR_SPACE_RGB_FULL_G22_NONE_P709;
    }
    if out_height >= ColorMetadata::HD_OUTPUT_HEIGHT_MIN {
        return DXGI_COLOR_SPACE_YCBCR_STUDIO_G22_LEFT_P709;
    }
    DXGI_COLOR_SPACE_YCBCR_STUDIO_G22_LEFT_P601
}

pub(super) fn output_color_metadata(format: PixelFormat, out_height: u32) -> ColorMetadata {
    match format {
        PixelFormat::Nv12 => ColorMetadata::sdr_for_output_height(out_height),
        PixelFormat::Bgra => ColorMetadata::bt709_limited(),
    }
}
