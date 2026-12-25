// SPDX-License-Identifier: AGPL-3.0-or-later

use super::{
    WGC_ADAPTER_LIMIT, WGC_MAX_DIMENSION, WGC_OUTPUT_LIMIT, WgcCaptureFormat, target_monitor,
};
use crate::capture::win::hdr::{SDR_WHITE_NITS_DEFAULT, ToneMapPass, sdr_white_nits};
use crate::capture::win::nv12_gpu::{
    Nv12Conversion, Nv12ConversionRequest, Nv12GpuConverter, Nv12InputColour, Nv12SetupFailure,
    Nv12VideoProcessorFailure,
};
use crate::capture::win::target::WgcTarget;
use crate::capture::win::thread::raise_gpu_thread_priority;
use crate::video::gpu_scheduling::{HardwareScheduling, query_hardware_scheduling};
use crate::video::lease::PixelFormat;
use windows::Graphics::DirectX::Direct3D11::IDirect3DDevice;
use windows::Win32::Foundation::HMODULE;
use windows::Win32::Graphics::Direct3D::D3D_DRIVER_TYPE_UNKNOWN;
use windows::Win32::Graphics::Direct3D11::{
    D3D11_BIND_RENDER_TARGET, D3D11_BIND_SHADER_RESOURCE, D3D11_BOX,
    D3D11_CREATE_DEVICE_BGRA_SUPPORT, D3D11_SDK_VERSION, D3D11_TEXTURE2D_DESC, D3D11_USAGE_DEFAULT,
    D3D11CreateDevice, ID3D11Device, ID3D11DeviceContext, ID3D11Multithread, ID3D11Texture2D,
};
use windows::Win32::Graphics::Dxgi::Common::{
    DXGI_FORMAT_B8G8R8A8_UNORM_SRGB, DXGI_FORMAT_R16G16B16A16_FLOAT, DXGI_SAMPLE_DESC,
};
use windows::Win32::Graphics::Dxgi::{
    CreateDXGIFactory1, DXGI_ERROR_NOT_FOUND, IDXGIAdapter, IDXGIDevice, IDXGIFactory1,
};
use windows::Win32::Graphics::Gdi::HMONITOR;
use windows::Win32::System::WinRT::Direct3D11::CreateDirect3D11DeviceFromDXGIDevice;
use windows::core::Interface;

pub(super) struct WgcDevice {
    d3d_device: ID3D11Device,
    context: ID3D11DeviceContext,
    winrt_device: IDirect3DDevice,
    adapter_luid: u64,
    hardware_scheduling: HardwareScheduling,
    sdr_white_nits: f32,
    warnings: Vec<String>,
}

fn luid_from_parts(high_part: i32, low_part: u32) -> u64 {
    (u64::from(high_part as u32) << 32) | u64::from(low_part)
}

fn adapter_luid(adapter: &IDXGIAdapter) -> Option<u64> {
    let desc = unsafe { adapter.GetDesc() }.ok()?;
    Some(luid_from_parts(
        desc.AdapterLuid.HighPart,
        desc.AdapterLuid.LowPart,
    ))
}

fn device_adapter_luid(device: &ID3D11Device) -> Option<u64> {
    let dxgi_device: IDXGIDevice = device.cast().ok()?;
    let adapter = unsafe { dxgi_device.GetAdapter() }.ok()?;
    adapter_luid(&adapter)
}

impl WgcDevice {
    pub(super) fn create(
        target: WgcTarget,
        capture_format: WgcCaptureFormat,
    ) -> Result<Self, String> {
        let monitor = target_monitor(target)?;
        let factory = unsafe { CreateDXGIFactory1::<IDXGIFactory1>() }
            .map_err(|error| format!("CreateDXGIFactory1 for WGC: {error}"))?;
        for adapter_index in 0..WGC_ADAPTER_LIMIT {
            let adapter = match unsafe { factory.EnumAdapters(adapter_index) } {
                Ok(adapter) => adapter,
                Err(error) if error.code() == DXGI_ERROR_NOT_FOUND => break,
                Err(error) => {
                    return Err(format!(
                        "WGC adapter enumeration failed at index {adapter_index}: {error}"
                    ));
                }
            };
            if adapter_drives_monitor(&adapter, monitor)? {
                return Self::create_on_adapter(&adapter, monitor, capture_format);
            }
        }
        Err("no D3D11 adapter owns the WGC target monitor".to_owned())
    }

    fn create_on_adapter(
        adapter: &IDXGIAdapter,
        monitor: HMONITOR,
        capture_format: WgcCaptureFormat,
    ) -> Result<Self, String> {
        let adapter_luid = adapter_luid(adapter)
            .ok_or_else(|| "WGC D3D11 adapter identity unavailable".to_owned())?;
        if adapter_luid == 0 {
            return Err("WGC D3D11 adapter identity was zero".to_owned());
        }
        let mut device = None;
        let mut context = None;
        unsafe {
            D3D11CreateDevice(
                adapter,
                D3D_DRIVER_TYPE_UNKNOWN,
                HMODULE::default(),
                D3D11_CREATE_DEVICE_BGRA_SUPPORT,
                None,
                D3D11_SDK_VERSION,
                Some(&mut device),
                None,
                Some(&mut context),
            )
        }
        .map_err(|error| format!("D3D11CreateDevice for WGC: {error}"))?;
        let d3d_device = device.ok_or("the WGC D3D11 device was not returned")?;
        let context = context.ok_or("the WGC D3D11 context was not returned")?;
        if device_adapter_luid(&d3d_device) != Some(adapter_luid) {
            return Err(
                "the WGC D3D11 device adapter differs from the selected adapter".to_owned(),
            );
        }
        let mut warnings = Vec::new();
        match d3d_device.cast::<ID3D11Multithread>() {
            Ok(multithread) => {
                let _was_protected = unsafe { multithread.SetMultithreadProtected(true) };
            }
            Err(error) => warnings.push(format!("ID3D11Multithread is unavailable: {error}")),
        }
        let dxgi_device = d3d_device
            .cast::<IDXGIDevice>()
            .map_err(|error| format!("cast WGC device to IDXGIDevice: {error}"))?;
        if let Err(error) = raise_gpu_thread_priority(&dxgi_device) {
            warnings.push(error);
        }
        let inspectable = unsafe { CreateDirect3D11DeviceFromDXGIDevice(&dxgi_device) }
            .map_err(|error| format!("CreateDirect3D11DeviceFromDXGIDevice for WGC: {error}"))?;
        let winrt_device = inspectable
            .cast::<IDirect3DDevice>()
            .map_err(|error| format!("cast WGC inspectable to IDirect3DDevice: {error}"))?;
        let sdr_white_nits = match capture_format {
            WgcCaptureFormat::SdrBgra8 => SDR_WHITE_NITS_DEFAULT,
            WgcCaptureFormat::HdrRgba16Float => match sdr_white_nits(monitor) {
                Ok(nits) => nits,
                Err(error) => {
                    warnings.push(format!(
                        "SDR white level unavailable, tone mapping at {SDR_WHITE_NITS_DEFAULT} nits: {error}"
                    ));
                    SDR_WHITE_NITS_DEFAULT
                }
            },
        };
        Ok(Self {
            d3d_device,
            context,
            winrt_device,
            adapter_luid,
            hardware_scheduling: query_hardware_scheduling(adapter_luid),
            sdr_white_nits,
            warnings,
        })
    }

    pub(super) fn take_warnings(&mut self) -> Vec<String> {
        std::mem::take(&mut self.warnings)
    }

    pub(super) fn winrt_device(&self) -> IDirect3DDevice {
        self.winrt_device.clone()
    }

    pub(super) fn adapter_luid(&self) -> u64 {
        assert_ne!(self.adapter_luid, 0);
        self.adapter_luid
    }

    pub(super) fn sdr_white_nits(&self) -> f32 {
        self.sdr_white_nits
    }

    pub(super) fn hardware_scheduling(&self) -> HardwareScheduling {
        self.hardware_scheduling
    }
}

fn adapter_drives_monitor(adapter: &IDXGIAdapter, monitor: HMONITOR) -> Result<bool, String> {
    for output_index in 0..WGC_OUTPUT_LIMIT {
        let output = match unsafe { adapter.EnumOutputs(output_index) } {
            Ok(output) => output,
            Err(error) if error.code() == DXGI_ERROR_NOT_FOUND => return Ok(false),
            Err(error) => {
                return Err(format!(
                    "WGC output enumeration failed at index {output_index}: {error}"
                ));
            }
        };
        let desc = unsafe { output.GetDesc() }
            .map_err(|error| format!("WGC output description failed: {error}"))?;
        if desc.Monitor == monitor {
            return Ok(true);
        }
    }
    Err("WGC output enumeration exceeded its bounded adapter output limit".to_owned())
}

struct StableInput {
    texture: ID3D11Texture2D,
    tone_map: Option<ToneMapPass>,
    nv12: Nv12GpuConverter,
    geometry: WgcStableGeometry,
}

impl StableInput {
    fn new(
        device: &WgcDevice,
        geometry: WgcStableGeometry,
        output_format: PixelFormat,
        cpu_reason: Option<&str>,
    ) -> Result<Self, String> {
        assert!(geometry.width >= 2 && geometry.height >= 2);
        assert!(geometry.width <= WGC_MAX_DIMENSION && geometry.height <= WGC_MAX_DIMENSION);
        let desc = stable_texture_desc(geometry);
        let mut texture = None;
        unsafe {
            device
                .d3d_device
                .CreateTexture2D(&desc, None, Some(&mut texture))
        }
        .map_err(|error| format!("CreateTexture2D for WGC stable input: {error}"))?;
        let texture = texture.ok_or("the WGC stable input texture was not returned")?;
        let output_format = match geometry.capture_format {
            WgcCaptureFormat::SdrBgra8 => output_format,
            WgcCaptureFormat::HdrRgba16Float => PixelFormat::Nv12,
        };
        let tone_map = |target_format| match geometry.capture_format {
            WgcCaptureFormat::SdrBgra8 => Ok(None),
            WgcCaptureFormat::HdrRgba16Float => ToneMapPass::new(
                &device.d3d_device,
                &texture,
                geometry.width,
                geometry.height,
                device.sdr_white_nits,
                target_format,
            )
            .map(Some),
        };
        let refusal = match cpu_reason {
            Some(reason) => reason.to_owned(),
            None => {
                let pass = tone_map(DXGI_FORMAT_R16G16B16A16_FLOAT)?;
                let (input, input_colour) = match pass.as_ref() {
                    Some(pass) => (pass.output(), Nv12InputColour::LinearScRgb),
                    None => (&texture, Nv12InputColour::SdrGamma22),
                };
                match Nv12GpuConverter::new(conversion_request(
                    device,
                    geometry,
                    output_format,
                    input,
                    input_colour,
                )) {
                    Ok(nv12) => {
                        return Ok(Self {
                            texture: texture.clone(),
                            tone_map: pass,
                            nv12,
                            geometry,
                        });
                    }
                    Err(Nv12SetupFailure::VideoProcessorRefused(reason)) => reason,
                    Err(failure) => {
                        return Err(format!("WGC GPU converter creation failed: {failure}"));
                    }
                }
            }
        };
        let pass = tone_map(DXGI_FORMAT_B8G8R8A8_UNORM_SRGB)?;
        let input = pass.as_ref().map_or(&texture, ToneMapPass::output);
        let nv12 = Nv12GpuConverter::on_cpu(
            conversion_request(
                device,
                geometry,
                output_format,
                input,
                Nv12InputColour::SdrGamma22,
            ),
            refusal,
        )
        .map_err(|failure| format!("WGC CPU converter creation failed: {failure}"))?;
        Ok(Self {
            texture: texture.clone(),
            tone_map: pass,
            nv12,
            geometry,
        })
    }
}

fn conversion_request<'a>(
    device: &'a WgcDevice,
    geometry: WgcStableGeometry,
    output_format: PixelFormat,
    input: &'a ID3D11Texture2D,
    input_colour: Nv12InputColour,
) -> Nv12ConversionRequest<'a> {
    Nv12ConversionRequest {
        device: &device.d3d_device,
        context: &device.context,
        input,
        in_width: geometry.width,
        in_height: geometry.height,
        out_width: geometry.output_width,
        out_height: geometry.output_height,
        frame_rate: geometry.frame_rate,
        input_colour,
        output_format,
        adapter_luid: device.adapter_luid,
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
struct WgcStableGeometry {
    width: u32,
    height: u32,
    output_width: u32,
    output_height: u32,
    frame_rate: u32,
    capture_format: WgcCaptureFormat,
}

fn stable_texture_desc(geometry: WgcStableGeometry) -> D3D11_TEXTURE2D_DESC {
    D3D11_TEXTURE2D_DESC {
        Width: geometry.width,
        Height: geometry.height,
        MipLevels: 1,
        ArraySize: 1,
        Format: geometry.capture_format.input_dxgi_format(),
        SampleDesc: DXGI_SAMPLE_DESC {
            Count: 1,
            Quality: 0,
        },
        Usage: D3D11_USAGE_DEFAULT,
        BindFlags: (D3D11_BIND_SHADER_RESOURCE.0 | D3D11_BIND_RENDER_TARGET.0) as u32,
        CPUAccessFlags: 0,
        MiscFlags: 0,
    }
}

#[derive(Clone, Copy)]
pub(super) struct WgcConversionRequest<'a> {
    pub source_texture: &'a ID3D11Texture2D,
    pub output_width: u32,
    pub output_height: u32,
    pub frame_rate: u32,
    pub capture_format: WgcCaptureFormat,
}

#[derive(Clone, Copy)]
pub(super) struct WgcGpuPreparation {
    pub descriptor_width: u32,
    pub descriptor_height: u32,
    pub output_width: u32,
    pub output_height: u32,
    pub frame_rate: u32,
    pub capture_format: WgcCaptureFormat,
}

#[derive(Clone, Copy)]
pub(super) enum WgcGpuRuntimeFailure {
    SourceTextureFormat {
        expected: i32,
        actual: i32,
    },
    SourceTextureSize {
        width: u32,
        height: u32,
    },
    SourceDescriptorTooSmall {
        width: u32,
        height: u32,
    },
    PreparedDescriptorGeometryChanged {
        width: u32,
        height: u32,
    },
    PreparedResourcesMissing {
        descriptor_width: u32,
        descriptor_height: u32,
    },
    Nv12VideoProcessor(Nv12VideoProcessorFailure),
}

impl WgcGpuRuntimeFailure {
    pub(super) fn device_removed(self) -> bool {
        match self {
            Self::Nv12VideoProcessor(failure) => failure.device_removed(),
            _ => false,
        }
    }

    pub(super) fn preparation_descriptor_geometry(self) -> Option<(u32, u32)> {
        match self {
            Self::PreparedDescriptorGeometryChanged { width, height } => Some((width, height)),
            Self::PreparedResourcesMissing {
                descriptor_width,
                descriptor_height,
            } => Some((descriptor_width, descriptor_height)),
            _ => None,
        }
    }
}

#[derive(Debug, PartialEq, Eq)]
pub(super) enum WgcGpuPrepared {
    Unchanged,
    CpuConversion(String),
}

pub(super) struct WgcGpu {
    device: WgcDevice,
    output_format: PixelFormat,
    stable: Option<StableInput>,
    cpu_reason: Option<String>,
}

unsafe impl Send for WgcGpu {}

impl WgcGpu {
    pub(super) fn new(device: WgcDevice, output_format: PixelFormat) -> Self {
        Self {
            device,
            output_format,
            stable: None,
            cpu_reason: None,
        }
    }

    pub(super) fn output_format(&self) -> PixelFormat {
        self.output_format
    }

    pub(super) fn hardware_scheduling(&self) -> HardwareScheduling {
        self.device.hardware_scheduling()
    }

    pub(super) fn is_removed(&self) -> bool {
        unsafe { self.device.d3d_device.GetDeviceRemovedReason() }.is_err()
    }

    pub(super) fn winrt_device(&self) -> IDirect3DDevice {
        self.device.winrt_device()
    }

    pub(super) fn adapter_luid(&self) -> u64 {
        self.device.adapter_luid()
    }

    pub(super) fn sdr_white_nits(&self) -> f32 {
        self.device.sdr_white_nits()
    }

    pub(super) fn replace_device(&mut self, device: WgcDevice) -> Result<(), String> {
        let current = self.device.adapter_luid();
        let replacement = device.adapter_luid();
        if replacement != current {
            return Err(format!(
                "WGC D3D11 adapter changed from {current:#018x} to {replacement:#018x}; capture restart is required"
            ));
        }
        self.device = device;
        self.stable = None;
        self.cpu_reason = None;
        Ok(())
    }

    pub(super) fn prepare(&mut self, request: WgcGpuPreparation) -> Result<WgcGpuPrepared, String> {
        assert!(request.output_width > 0 && request.output_height > 0);
        assert!(request.descriptor_width >= 2 && request.descriptor_height >= 2);
        assert!(request.descriptor_width <= WGC_MAX_DIMENSION);
        assert!(request.descriptor_height <= WGC_MAX_DIMENSION);
        assert!(request.descriptor_width.is_multiple_of(2));
        assert!(request.descriptor_height.is_multiple_of(2));
        let geometry = WgcStableGeometry {
            width: request.descriptor_width,
            height: request.descriptor_height,
            output_width: request.output_width,
            output_height: request.output_height,
            frame_rate: request.frame_rate,
            capture_format: request.capture_format,
        };
        if self
            .stable
            .as_ref()
            .is_some_and(|stable| stable.geometry == geometry)
        {
            return Ok(WgcGpuPrepared::Unchanged);
        }
        self.stable = None;
        let stable = StableInput::new(
            &self.device,
            geometry,
            self.output_format,
            self.cpu_reason.as_deref(),
        )?;
        let prepared = match (stable.nv12.cpu_reason(), self.cpu_reason.as_ref()) {
            (Some(reason), None) => {
                self.cpu_reason = Some(reason.to_owned());
                WgcGpuPrepared::CpuConversion(reason.to_owned())
            }
            _ => WgcGpuPrepared::Unchanged,
        };
        self.stable = Some(stable);
        Ok(prepared)
    }

    pub(super) fn convert(
        &mut self,
        request: WgcConversionRequest<'_>,
    ) -> Result<Nv12Conversion, WgcGpuRuntimeFailure> {
        let (width, height) =
            descriptor_copy_geometry(request.source_texture, request.capture_format)?;
        let geometry = WgcStableGeometry {
            width,
            height,
            output_width: request.output_width,
            output_height: request.output_height,
            frame_rate: request.frame_rate,
            capture_format: request.capture_format,
        };
        let Some(stable) = self.stable.as_mut() else {
            return Err(WgcGpuRuntimeFailure::PreparedResourcesMissing {
                descriptor_width: width,
                descriptor_height: height,
            });
        };
        if stable.geometry != geometry {
            return Err(WgcGpuRuntimeFailure::PreparedDescriptorGeometryChanged { width, height });
        }
        if stable.nv12.copies_directly(width, height) {
            return stable
                .nv12
                .copy_frame(request.source_texture)
                .map_err(WgcGpuRuntimeFailure::Nv12VideoProcessor);
        }
        copy_source_region(
            &self.device.context,
            request.source_texture,
            &stable.texture,
            width,
            height,
        );
        if let Some(pass) = stable.tone_map.as_ref() {
            pass.run(&self.device.context);
        }
        stable
            .nv12
            .convert()
            .map_err(WgcGpuRuntimeFailure::Nv12VideoProcessor)
    }
}

fn descriptor_copy_geometry(
    source_texture: &ID3D11Texture2D,
    capture_format: WgcCaptureFormat,
) -> Result<(u32, u32), WgcGpuRuntimeFailure> {
    let mut desc = D3D11_TEXTURE2D_DESC::default();
    unsafe { source_texture.GetDesc(&mut desc) };
    if desc.Format != capture_format.input_dxgi_format() {
        return Err(WgcGpuRuntimeFailure::SourceTextureFormat {
            expected: capture_format.input_dxgi_format().0,
            actual: desc.Format.0,
        });
    }
    if desc.Width == 0
        || desc.Height == 0
        || desc.Width > WGC_MAX_DIMENSION
        || desc.Height > WGC_MAX_DIMENSION
    {
        return Err(WgcGpuRuntimeFailure::SourceTextureSize {
            width: desc.Width,
            height: desc.Height,
        });
    }
    let width = desc.Width & !1;
    let height = desc.Height & !1;
    if width < 2 || height < 2 {
        return Err(WgcGpuRuntimeFailure::SourceDescriptorTooSmall { width, height });
    }
    Ok((width, height))
}

fn copy_source_region(
    context: &ID3D11DeviceContext,
    source_texture: &ID3D11Texture2D,
    stable_texture: &ID3D11Texture2D,
    width: u32,
    height: u32,
) {
    let copy_box = D3D11_BOX {
        left: 0,
        top: 0,
        front: 0,
        right: width,
        bottom: height,
        back: 1,
    };
    unsafe {
        context.CopySubresourceRegion(
            stable_texture,
            0,
            0,
            0,
            0,
            source_texture,
            0,
            Some(&copy_box),
        );
    }
}
