// SPDX-License-Identifier: AGPL-3.0-or-later

use std::os::windows::io::{AsRawHandle, OwnedHandle};

use ffmpeg_sys_next as ff;
use windows::Win32::Foundation::{HANDLE, HMODULE, RECT};
use windows::Win32::Graphics::Direct3D::D3D_DRIVER_TYPE_UNKNOWN;
use windows::Win32::Graphics::Direct3D11::{
    D3D11_BIND_RENDER_TARGET, D3D11_CREATE_DEVICE_BGRA_SUPPORT, D3D11_CREATE_DEVICE_VIDEO_SUPPORT,
    D3D11_SDK_VERSION, D3D11_TEX2D_ARRAY_VPOV, D3D11_TEX2D_VPIV, D3D11_TEXTURE2D_DESC,
    D3D11_VIDEO_COLOR, D3D11_VIDEO_COLOR_0, D3D11_VIDEO_COLOR_RGBA,
    D3D11_VIDEO_FRAME_FORMAT_PROGRESSIVE, D3D11_VIDEO_PROCESSOR_CONTENT_DESC,
    D3D11_VIDEO_PROCESSOR_INPUT_VIEW_DESC, D3D11_VIDEO_PROCESSOR_INPUT_VIEW_DESC_0,
    D3D11_VIDEO_PROCESSOR_OUTPUT_VIEW_DESC, D3D11_VIDEO_PROCESSOR_OUTPUT_VIEW_DESC_0,
    D3D11_VIDEO_PROCESSOR_STREAM, D3D11_VIDEO_USAGE_OPTIMAL_SPEED, D3D11_VPIV_DIMENSION_TEXTURE2D,
    D3D11_VPOV_DIMENSION_TEXTURE2DARRAY, D3D11CreateDevice, ID3D11Device, ID3D11Device1,
    ID3D11DeviceContext, ID3D11Multithread, ID3D11Texture2D, ID3D11VideoContext,
    ID3D11VideoContext1, ID3D11VideoDevice, ID3D11VideoProcessor, ID3D11VideoProcessorEnumerator,
    ID3D11VideoProcessorInputView, ID3D11VideoProcessorOutputView,
};
use windows::Win32::Graphics::Dxgi::Common::{
    DXGI_COLOR_SPACE_RGB_FULL_G22_NONE_P709, DXGI_COLOR_SPACE_TYPE,
    DXGI_COLOR_SPACE_YCBCR_FULL_G22_LEFT_P601, DXGI_COLOR_SPACE_YCBCR_FULL_G22_LEFT_P709,
    DXGI_COLOR_SPACE_YCBCR_FULL_G22_LEFT_P2020, DXGI_COLOR_SPACE_YCBCR_STUDIO_G22_LEFT_P601,
    DXGI_COLOR_SPACE_YCBCR_STUDIO_G22_LEFT_P709, DXGI_COLOR_SPACE_YCBCR_STUDIO_G22_LEFT_P2020,
    DXGI_FORMAT, DXGI_FORMAT_B8G8R8A8_UNORM, DXGI_FORMAT_NV12, DXGI_RATIONAL,
};
use windows::Win32::Graphics::Dxgi::{
    CreateDXGIFactory1, DXGI_ERROR_DEVICE_HUNG, DXGI_ERROR_DEVICE_REMOVED, DXGI_ERROR_DEVICE_RESET,
    DXGI_ERROR_NOT_FOUND, IDXGIAdapter, IDXGIFactory1, IDXGIKeyedMutex,
};
use windows::core::{BOOL, HRESULT, Interface};

use super::ffmpeg::{BufferRef, Frame, FramesSpec, GpuOpen, create_frames_ctx, error_string};
use super::gpu::{
    InputFault, InteropFaults, SurfacePath, classify_copy, d3d11_path, d3d11_pool_format,
    device_removed, pool_fault,
};
use super::{EncodeError, EncodeSettings};
use crate::video::format::{VideoRect, aspect_fit_rect};
use crate::video::hw_probe::Backend;
use crate::video::lease::{ColorMatrix, ColorMetadata, ColorRange, PixelFormat};

const POOL_TEXTURES: i32 = 8;
const OPENED_CACHE: usize = 4;
const ADAPTERS_MAX: u32 = 16;
const KEYED_MUTEX_KEY: u64 = 0;
const KEYED_MUTEX_TIMEOUT_MS: u32 = 16;
const KEYED_MUTEX_WAIT_TIMEOUT: i32 = 0x102;
const KEYED_MUTEX_WAIT_ABANDONED: i32 = 0x80;
const DEVICE_LOST: [HRESULT; 3] = [
    DXGI_ERROR_DEVICE_REMOVED,
    DXGI_ERROR_DEVICE_HUNG,
    DXGI_ERROR_DEVICE_RESET,
];
const MAP_DERIVED: i32 = ff::AV_HWFRAME_MAP_READ as i32 | ff::AV_HWFRAME_MAP_DIRECT as i32;

pub struct D3d11Frame<'a> {
    pub texture: &'a ID3D11Texture2D,
    pub shared_handle: &'a OwnedHandle,
    pub adapter_luid: u64,
    pub width: u32,
    pub height: u32,
    pub format: PixelFormat,
}

struct Opened {
    source: ID3D11Texture2D,
    texture: ID3D11Texture2D,
    keyed_mutex: IDXGIKeyedMutex,
    width: u32,
    height: u32,
    format: PixelFormat,
}

struct Scaler {
    video_context: ID3D11VideoContext,
    enumerator: ID3D11VideoProcessorEnumerator,
    processor: ID3D11VideoProcessor,
    source: (u32, u32),
    source_format: PixelFormat,
    inputs: Vec<(usize, ID3D11VideoProcessorInputView)>,
    outputs: Vec<Option<ID3D11VideoProcessorOutputView>>,
}

struct Locked<'a> {
    hwctx: &'a ff::AVD3D11VADeviceContext,
}

impl<'a> Locked<'a> {
    fn new(hwctx: &'a ff::AVD3D11VADeviceContext) -> Self {
        if let Some(lock) = hwctx.lock {
            unsafe { lock(hwctx.lock_ctx) };
        }
        Self { hwctx }
    }
}

impl Drop for Locked<'_> {
    fn drop(&mut self) {
        if let Some(unlock) = self.hwctx.unlock {
            unsafe { unlock(self.hwctx.lock_ctx) };
        }
    }
}

struct KeyedHold<'a> {
    keyed_mutex: &'a IDXGIKeyedMutex,
    released: bool,
}

impl<'a> KeyedHold<'a> {
    fn acquire(keyed_mutex: &'a IDXGIKeyedMutex) -> Result<Option<Self>, i32> {
        let result = unsafe {
            (Interface::vtable(keyed_mutex).AcquireSync)(
                Interface::as_raw(keyed_mutex),
                KEYED_MUTEX_KEY,
                KEYED_MUTEX_TIMEOUT_MS,
            )
        };
        if result.0 == KEYED_MUTEX_WAIT_TIMEOUT {
            return Ok(None);
        }
        if result.0 == KEYED_MUTEX_WAIT_ABANDONED || result.is_err() {
            return Err(result.0);
        }
        Ok(Some(Self {
            keyed_mutex,
            released: false,
        }))
    }

    fn release(mut self) -> windows::core::Result<()> {
        self.released = true;
        unsafe { self.keyed_mutex.ReleaseSync(KEYED_MUTEX_KEY) }
    }
}

impl Drop for KeyedHold<'_> {
    fn drop(&mut self) {
        if !self.released {
            let _ = unsafe { self.keyed_mutex.ReleaseSync(KEYED_MUTEX_KEY) };
        }
    }
}

fn adapter_for_luid(adapter_luid: u64) -> Result<IDXGIAdapter, String> {
    let factory = unsafe { CreateDXGIFactory1::<IDXGIFactory1>() }
        .map_err(|error| format!("CreateDXGIFactory1 for the encoder: {error}"))?;
    for index in 0..ADAPTERS_MAX {
        let adapter = match unsafe { factory.EnumAdapters(index) } {
            Ok(adapter) => adapter,
            Err(error) if error.code() == DXGI_ERROR_NOT_FOUND => break,
            Err(error) => return Err(format!("EnumAdapters {index}: {error}")),
        };
        let desc = unsafe { adapter.GetDesc() }.map_err(|error| error.to_string())?;
        let luid = (u64::from(desc.AdapterLuid.HighPart as u32) << 32)
            | u64::from(desc.AdapterLuid.LowPart);
        if luid == adapter_luid {
            return Ok(adapter);
        }
    }
    Err(format!(
        "no DXGI adapter has the capture LUID {adapter_luid:#x}"
    ))
}

fn create_d3d11va_device(adapter_luid: u64) -> Result<BufferRef, String> {
    let adapter = adapter_for_luid(adapter_luid)?;
    let mut device = None;
    unsafe {
        D3D11CreateDevice(
            &adapter,
            D3D_DRIVER_TYPE_UNKNOWN,
            HMODULE::default(),
            D3D11_CREATE_DEVICE_BGRA_SUPPORT | D3D11_CREATE_DEVICE_VIDEO_SUPPORT,
            None,
            D3D11_SDK_VERSION,
            Some(&mut device),
            None,
            None,
        )
    }
    .map_err(|error| format!("D3D11CreateDevice for the encoder: {error}"))?;
    let device: ID3D11Device = device.ok_or("the encoder D3D11 device was not returned")?;
    let multithread: ID3D11Multithread = device
        .cast()
        .map_err(|error| format!("QueryInterface ID3D11Multithread: {error}"))?;
    let _was_protected = unsafe { multithread.SetMultithreadProtected(true) };
    let reference = BufferRef::from_raw(unsafe {
        ff::av_hwdevice_ctx_alloc(ff::AVHWDeviceType::AV_HWDEVICE_TYPE_D3D11VA)
    })
    .ok_or("av_hwdevice_ctx_alloc for D3D11VA failed")?;
    unsafe {
        let context = (*reference.as_ptr()).data.cast::<ff::AVHWDeviceContext>();
        let hwctx = (*context).hwctx.cast::<ff::AVD3D11VADeviceContext>();
        (*hwctx).device = device.into_raw().cast();
    }
    let status = unsafe { ff::av_hwdevice_ctx_init(reference.as_ptr()) };
    if status < 0 {
        return Err(format!(
            "av_hwdevice_ctx_init for D3D11VA: {}",
            error_string(status)
        ));
    }
    Ok(reference)
}

fn derive(device: &BufferRef, frames: &BufferRef) -> Result<(BufferRef, BufferRef), String> {
    let mut qsv_device = std::ptr::null_mut();
    let status = unsafe {
        ff::av_hwdevice_ctx_create_derived(
            &mut qsv_device,
            ff::AVHWDeviceType::AV_HWDEVICE_TYPE_QSV,
            device.as_ptr(),
            0,
        )
    };
    let qsv_device = BufferRef::from_raw(qsv_device).ok_or("the QSV device was not derived")?;
    if status < 0 {
        return Err(format!(
            "deriving QSV from D3D11VA: {}",
            error_string(status)
        ));
    }
    let mut qsv_frames = std::ptr::null_mut();
    let status = unsafe {
        ff::av_hwframe_ctx_create_derived(
            &mut qsv_frames,
            ff::AVPixelFormat::AV_PIX_FMT_QSV,
            qsv_device.as_ptr(),
            frames.as_ptr(),
            MAP_DERIVED,
        )
    };
    let qsv_frames = BufferRef::from_raw(qsv_frames).ok_or("the QSV frames were not derived")?;
    if status < 0 {
        return Err(format!("deriving QSV frames: {}", error_string(status)));
    }
    Ok((qsv_device, qsv_frames))
}

const fn dxgi_format(format: PixelFormat) -> DXGI_FORMAT {
    match format {
        PixelFormat::Nv12 => DXGI_FORMAT_NV12,
        PixelFormat::Bgra => DXGI_FORMAT_B8G8R8A8_UNORM,
    }
}

const fn sw_format(format: PixelFormat) -> ff::AVPixelFormat {
    match format {
        PixelFormat::Nv12 => ff::AVPixelFormat::AV_PIX_FMT_NV12,
        PixelFormat::Bgra => ff::AVPixelFormat::AV_PIX_FMT_BGRA,
    }
}

fn surface_colour_space(format: PixelFormat, color: ColorMetadata) -> DXGI_COLOR_SPACE_TYPE {
    match format {
        PixelFormat::Nv12 => colour_space(color),
        PixelFormat::Bgra => DXGI_COLOR_SPACE_RGB_FULL_G22_NONE_P709,
    }
}

fn colour_space(color: ColorMetadata) -> DXGI_COLOR_SPACE_TYPE {
    match (color.matrix, color.range) {
        (ColorMatrix::Bt709, ColorRange::Limited) => DXGI_COLOR_SPACE_YCBCR_STUDIO_G22_LEFT_P709,
        (ColorMatrix::Bt709, ColorRange::Full) => DXGI_COLOR_SPACE_YCBCR_FULL_G22_LEFT_P709,
        (ColorMatrix::Bt601, ColorRange::Limited) => DXGI_COLOR_SPACE_YCBCR_STUDIO_G22_LEFT_P601,
        (ColorMatrix::Bt601, ColorRange::Full) => DXGI_COLOR_SPACE_YCBCR_FULL_G22_LEFT_P601,
        (ColorMatrix::Bt2020Ncl, ColorRange::Limited) => {
            DXGI_COLOR_SPACE_YCBCR_STUDIO_G22_LEFT_P2020
        }
        (ColorMatrix::Bt2020Ncl, ColorRange::Full) => DXGI_COLOR_SPACE_YCBCR_FULL_G22_LEFT_P2020,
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

impl Scaler {
    fn new(
        device: &ID3D11Device,
        context: &ID3D11DeviceContext,
        source: (u32, u32),
        target: (u32, u32),
        formats: (PixelFormat, PixelFormat),
        frame_rate: u32,
        color: ColorMetadata,
    ) -> Result<Self, String> {
        let video_device: ID3D11VideoDevice = device
            .cast()
            .map_err(|error| format!("QueryInterface ID3D11VideoDevice: {error}"))?;
        let video_context: ID3D11VideoContext = context
            .cast()
            .map_err(|error| format!("QueryInterface ID3D11VideoContext: {error}"))?;
        let rate = DXGI_RATIONAL {
            Numerator: frame_rate.max(1),
            Denominator: 1,
        };
        let content = D3D11_VIDEO_PROCESSOR_CONTENT_DESC {
            InputFrameFormat: D3D11_VIDEO_FRAME_FORMAT_PROGRESSIVE,
            InputFrameRate: rate,
            InputWidth: source.0,
            InputHeight: source.1,
            OutputFrameRate: rate,
            OutputWidth: target.0,
            OutputHeight: target.1,
            Usage: D3D11_VIDEO_USAGE_OPTIMAL_SPEED,
        };
        let enumerator = unsafe { video_device.CreateVideoProcessorEnumerator(&content) }
            .map_err(|error| format!("CreateVideoProcessorEnumerator NV12 scale: {error}"))?;
        let processor = unsafe { video_device.CreateVideoProcessor(&enumerator, 0) }
            .map_err(|error| format!("CreateVideoProcessor NV12 scale: {error}"))?;
        let video_context1: ID3D11VideoContext1 = video_context
            .cast()
            .map_err(|error| format!("QueryInterface ID3D11VideoContext1: {error}"))?;
        let (source_format, pool_format) = formats;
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
        let source_rect = win32_rect(VideoRect::full(source.0, source.1));
        let destination = win32_rect(aspect_fit_rect(source.0, source.1, target.0, target.1));
        let output_rect = win32_rect(VideoRect::full(target.0, target.1));
        unsafe {
            video_context1.VideoProcessorSetStreamColorSpace1(
                &processor,
                0,
                surface_colour_space(source_format, color),
            );
            video_context1.VideoProcessorSetOutputColorSpace1(
                &processor,
                surface_colour_space(pool_format, color),
            );
            video_context.VideoProcessorSetStreamAutoProcessingMode(&processor, 0, false);
            video_context.VideoProcessorSetStreamFrameFormat(
                &processor,
                0,
                D3D11_VIDEO_FRAME_FORMAT_PROGRESSIVE,
            );
            video_context.VideoProcessorSetStreamSourceRect(
                &processor,
                0,
                true,
                Some(&source_rect),
            );
            video_context.VideoProcessorSetStreamDestRect(&processor, 0, true, Some(&destination));
            video_context.VideoProcessorSetOutputTargetRect(&processor, true, Some(&output_rect));
            video_context.VideoProcessorSetOutputBackgroundColor(&processor, false, &background);
        }
        Ok(Self {
            video_context,
            enumerator,
            processor,
            source,
            source_format,
            inputs: Vec::with_capacity(OPENED_CACHE),
            outputs: Vec::new(),
        })
    }

    fn input(
        &mut self,
        video_device: &ID3D11VideoDevice,
        texture: &ID3D11Texture2D,
    ) -> Result<ID3D11VideoProcessorInputView, String> {
        let key = texture.as_raw() as usize;
        if let Some((_, view)) = self.inputs.iter().find(|(raw, _)| *raw == key) {
            return Ok(view.clone());
        }
        let desc = D3D11_VIDEO_PROCESSOR_INPUT_VIEW_DESC {
            FourCC: 0,
            ViewDimension: D3D11_VPIV_DIMENSION_TEXTURE2D,
            Anonymous: D3D11_VIDEO_PROCESSOR_INPUT_VIEW_DESC_0 {
                Texture2D: D3D11_TEX2D_VPIV {
                    MipSlice: 0,
                    ArraySlice: 0,
                },
            },
        };
        let mut view = None;
        unsafe {
            video_device.CreateVideoProcessorInputView(
                texture,
                &self.enumerator,
                &desc,
                Some(&mut view),
            )
        }
        .map_err(|error| format!("CreateVideoProcessorInputView NV12: {error}"))?;
        let view = view.ok_or("the NV12 input view was not returned")?;
        if self.inputs.len() == OPENED_CACHE {
            self.inputs.remove(0);
        }
        self.inputs.push((key, view.clone()));
        Ok(view)
    }

    fn output(
        &mut self,
        video_device: &ID3D11VideoDevice,
        pool: &ID3D11Texture2D,
        index: usize,
    ) -> Result<ID3D11VideoProcessorOutputView, String> {
        if self.outputs.len() <= index {
            self.outputs.resize(index + 1, None);
        }
        if let Some(view) = &self.outputs[index] {
            return Ok(view.clone());
        }
        let desc = D3D11_VIDEO_PROCESSOR_OUTPUT_VIEW_DESC {
            ViewDimension: D3D11_VPOV_DIMENSION_TEXTURE2DARRAY,
            Anonymous: D3D11_VIDEO_PROCESSOR_OUTPUT_VIEW_DESC_0 {
                Texture2DArray: D3D11_TEX2D_ARRAY_VPOV {
                    MipSlice: 0,
                    FirstArraySlice: u32::try_from(index).map_err(|_| "pool index")?,
                    ArraySize: 1,
                },
            },
        };
        let mut view = None;
        unsafe {
            video_device.CreateVideoProcessorOutputView(
                pool,
                &self.enumerator,
                &desc,
                Some(&mut view),
            )
        }
        .map_err(|error| format!("CreateVideoProcessorOutputView pool slice: {error}"))?;
        let view = view.ok_or("the pool output view was not returned")?;
        self.outputs[index] = Some(view.clone());
        Ok(view)
    }

    fn blt(
        &self,
        input: ID3D11VideoProcessorInputView,
        output: &ID3D11VideoProcessorOutputView,
    ) -> windows::core::Result<()> {
        let mut stream = D3D11_VIDEO_PROCESSOR_STREAM {
            Enable: BOOL(1),
            OutputIndex: 0,
            InputFrameOrField: 0,
            PastFrames: 0,
            FutureFrames: 0,
            ppPastSurfaces: std::ptr::null_mut(),
            pInputSurface: std::mem::ManuallyDrop::new(Some(input)),
            ppFutureSurfaces: std::ptr::null_mut(),
            ppPastSurfacesRight: std::ptr::null_mut(),
            pInputSurfaceRight: std::mem::ManuallyDrop::new(None),
            ppFutureSurfacesRight: std::ptr::null_mut(),
        };
        let blt = unsafe {
            self.video_context.VideoProcessorBlt(
                &self.processor,
                output,
                0,
                std::slice::from_ref(&stream),
            )
        };
        unsafe { std::mem::ManuallyDrop::drop(&mut stream.pInputSurface) };
        blt
    }
}

pub struct D3d11Import {
    name: &'static str,
    device_ref: BufferRef,
    frames: BufferRef,
    qsv_frames: Option<BufferRef>,
    device: ID3D11Device,
    device1: ID3D11Device1,
    context: ID3D11DeviceContext,
    adapter_luid: u64,
    target: (u32, u32),
    pool_format: PixelFormat,
    frame_rate: u32,
    color: ColorMetadata,
    interop_faults: InteropFaults,
    opened: Vec<Opened>,
    scaler: Option<Scaler>,
    mapped: Frame,
    pooled: Frame,
}

unsafe impl Send for D3d11Import {}

impl D3d11Import {
    pub(crate) fn open(
        name: &'static str,
        backend: Backend,
        settings: EncodeSettings,
        adapter_luid: u64,
        source_format: PixelFormat,
    ) -> Result<GpuOpen<Self>, String> {
        let pool_format = d3d11_pool_format(backend, source_format);
        let device_ref = create_d3d11va_device(adapter_luid)?;
        let frames = create_frames_ctx(
            &device_ref,
            FramesSpec {
                format: ff::AVPixelFormat::AV_PIX_FMT_D3D11,
                sw_format: sw_format(pool_format),
                width: settings.width,
                height: settings.height,
                pool: POOL_TEXTURES,
            },
            |context| unsafe {
                let hwctx = (*context).hwctx.cast::<ff::AVD3D11VAFramesContext>();
                (*hwctx).BindFlags = D3D11_BIND_RENDER_TARGET.0 as u32;
            },
        )?;
        let (device, context) = unsafe {
            let context = (*device_ref.as_ptr()).data.cast::<ff::AVHWDeviceContext>();
            let hwctx = &*(*context).hwctx.cast::<ff::AVD3D11VADeviceContext>();
            let device = ID3D11Device::from_raw_borrowed(&hwctx.device.cast())
                .ok_or("the D3D11VA device is empty")?
                .clone();
            let immediate = ID3D11DeviceContext::from_raw_borrowed(&hwctx.device_context.cast())
                .ok_or("the D3D11VA device context is empty")?
                .clone();
            (device, immediate)
        };
        let device1: ID3D11Device1 = device
            .cast()
            .map_err(|error| format!("QueryInterface ID3D11Device1: {error}"))?;
        let (encoder_device, encoder_frames, format, qsv_frames) = if backend == Backend::Qsv {
            let (qsv_device, qsv_frames) = derive(&device_ref, &frames)?;
            let encoder_frames = qsv_frames.try_clone().ok_or("av_buffer_ref QSV frames")?;
            (
                qsv_device,
                encoder_frames,
                ff::AVPixelFormat::AV_PIX_FMT_QSV,
                Some(qsv_frames),
            )
        } else {
            let encoder_device = device_ref
                .try_clone()
                .ok_or("av_buffer_ref D3D11VA device")?;
            let encoder_frames = frames.try_clone().ok_or("av_buffer_ref D3D11 frames")?;
            (
                encoder_device,
                encoder_frames,
                ff::AVPixelFormat::AV_PIX_FMT_D3D11,
                None,
            )
        };
        Ok(GpuOpen {
            import: Self {
                name,
                device_ref,
                frames,
                qsv_frames,
                device,
                device1,
                context,
                adapter_luid,
                target: (settings.width, settings.height),
                pool_format,
                frame_rate: settings.frame_rate,
                color: settings.color,
                interop_faults: InteropFaults::default(),
                opened: Vec::with_capacity(OPENED_CACHE),
                scaler: None,
                mapped: Frame::new()?,
                pooled: Frame::new()?,
            },
            device: encoder_device,
            frames: encoder_frames,
            format,
        })
    }

    fn encode_error(&self, reason: String) -> EncodeError {
        EncodeError::Encode {
            name: self.name,
            reason,
        }
    }

    fn interop_error(&self, reason: String) -> EncodeError {
        pool_fault(self.name, self.pool_format, InputFault::Interop, reason)
    }

    fn device_lost(&self, reason: &str) -> Option<EncodeError> {
        unsafe { self.device.GetDeviceRemovedReason() }
            .err()
            .map(|error| device_removed(self.name, &error.to_string(), reason))
    }

    fn input_path_fault(&self, fault: InputFault, reason: String) -> EncodeError {
        self.device_lost(&reason)
            .unwrap_or_else(|| pool_fault(self.name, self.pool_format, fault, reason))
    }

    fn transient_fault(&mut self, code: HRESULT, reason: String) -> EncodeError {
        if let Some(error) = self.device_lost(&reason) {
            return error;
        }
        if DEVICE_LOST.contains(&code) {
            return self.encode_error(format!("the encoder device was lost: {reason}"));
        }
        if self.interop_faults.tolerate(self.frame_rate) {
            EncodeError::InteropBusy { name: self.name }
        } else {
            self.interop_error(reason)
        }
    }

    fn hwctx(&self) -> &ff::AVD3D11VADeviceContext {
        unsafe {
            let context = (*self.device_ref.as_ptr())
                .data
                .cast::<ff::AVHWDeviceContext>();
            &*(*context).hwctx.cast::<ff::AVD3D11VADeviceContext>()
        }
    }

    fn open_shared(&mut self, frame: &D3d11Frame<'_>) -> Result<usize, EncodeError> {
        let key = frame.texture.as_raw();
        if let Some(index) = self
            .opened
            .iter()
            .position(|opened| opened.source.as_raw() == key)
        {
            let opened = &self.opened[index];
            if opened.width == frame.width
                && opened.height == frame.height
                && opened.format == frame.format
            {
                return Ok(index);
            }
            self.opened.remove(index);
        }
        let handle = HANDLE(frame.shared_handle.as_raw_handle());
        let texture: ID3D11Texture2D = match unsafe { self.device1.OpenSharedResource1(handle) } {
            Ok(texture) => texture,
            Err(error) => {
                return Err(
                    self.transient_fault(error.code(), format!("OpenSharedResource1: {error}"))
                );
            }
        };
        let mut desc = D3D11_TEXTURE2D_DESC::default();
        unsafe { texture.GetDesc(&mut desc) };
        let expected = dxgi_format(frame.format);
        if desc.Format != expected
            || desc.Width != frame.width
            || desc.Height != frame.height
            || desc.ArraySize != 1
            || desc.MipLevels != 1
            || desc.SampleDesc.Count != 1
        {
            return Err(self.interop_error(format!(
                "the shared capture texture is {}x{} format {}, expected format {} {}x{}",
                desc.Width, desc.Height, desc.Format.0, expected.0, frame.width, frame.height
            )));
        }
        let keyed_mutex: IDXGIKeyedMutex = texture
            .cast()
            .map_err(|error| self.interop_error(format!("IDXGIKeyedMutex: {error}")))?;
        if self.opened.len() == OPENED_CACHE {
            self.opened.remove(0);
        }
        self.opened.push(Opened {
            source: frame.texture.clone(),
            texture,
            keyed_mutex,
            width: frame.width,
            height: frame.height,
            format: frame.format,
        });
        Ok(self.opened.len() - 1)
    }

    pub fn prepare(&mut self, frame: &D3d11Frame<'_>) -> Result<*mut ff::AVFrame, EncodeError> {
        let prepared = self.prepare_frame(frame);
        if prepared.is_ok() {
            self.interop_faults.clear();
        }
        prepared
    }

    fn prepare_frame(&mut self, frame: &D3d11Frame<'_>) -> Result<*mut ff::AVFrame, EncodeError> {
        if frame.adapter_luid != self.adapter_luid {
            return Err(self.interop_error(format!(
                "the frame comes from adapter {:#x}, the encoder runs on {:#x}",
                frame.adapter_luid, self.adapter_luid
            )));
        }
        let source = (frame.width, frame.height);
        let path = d3d11_path(source, self.target, frame.format, self.pool_format);
        if path == SurfacePath::Process
            && self
                .scaler
                .as_ref()
                .is_none_or(|s| s.source != source || s.source_format != frame.format)
        {
            self.scaler = None;
            let scaler = Scaler::new(
                &self.device,
                &self.context,
                source,
                self.target,
                (frame.format, self.pool_format),
                self.frame_rate,
                self.color,
            )
            .map_err(|error| {
                self.input_path_fault(
                    InputFault::Processor,
                    format!("the D3D11 video processor scaler failed: {error}"),
                )
            })?;
            self.scaler = Some(scaler);
        }
        let index = self.open_shared(frame)?;
        self.pooled.clear();
        let status =
            unsafe { ff::av_hwframe_get_buffer(self.frames.as_ptr(), self.pooled.as_ptr(), 0) };
        if status < 0 {
            return Err(EncodeError::Busy { name: self.name });
        }
        let (pool, slice) = unsafe {
            let raw = (*self.pooled.as_ptr()).data[0].cast::<std::ffi::c_void>();
            let slice = (*self.pooled.as_ptr()).data[1] as usize;
            (
                ID3D11Texture2D::from_raw_borrowed(&raw)
                    .ok_or_else(|| self.encode_error("the pool frame has no texture".to_owned()))?
                    .clone(),
                slice,
            )
        };
        let copied = self.copy(index, &pool, slice, path);
        if let Err(error) = copied {
            self.pooled.clear();
            return Err(error);
        }
        if let Some(qsv_frames) = &self.qsv_frames {
            self.mapped.clear();
            let reference = qsv_frames
                .new_ref()
                .ok_or_else(|| self.encode_error("av_buffer_ref QSV frames".to_owned()))?;
            let status = unsafe {
                (*self.mapped.as_ptr()).format = ff::AVPixelFormat::AV_PIX_FMT_QSV as i32;
                (*self.mapped.as_ptr()).hw_frames_ctx = reference;
                ff::av_hwframe_map(self.mapped.as_ptr(), self.pooled.as_ptr(), MAP_DERIVED)
            };
            if status < 0 {
                self.mapped.clear();
                return Err(
                    self.interop_error(format!("mapping D3D11 to QSV: {}", error_string(status)))
                );
            }
            return Ok(self.mapped.as_ptr());
        }
        Ok(self.pooled.as_ptr())
    }

    fn copy(
        &mut self,
        index: usize,
        pool: &ID3D11Texture2D,
        slice: usize,
        path: SurfacePath,
    ) -> Result<(), EncodeError> {
        let name = self.name;
        let (keyed_mutex, texture) = {
            let opened = &self.opened[index];
            (opened.keyed_mutex.clone(), opened.texture.clone())
        };
        let views = match path {
            SurfacePath::Direct => None,
            SurfacePath::Process => Some(
                self.process_views(&texture, pool, slice)
                    .map_err(|reason| self.input_path_fault(InputFault::Interop, reason))?,
            ),
        };
        let hold = match KeyedHold::acquire(&keyed_mutex) {
            Ok(Some(hold)) => hold,
            Ok(None) => return Err(EncodeError::Busy { name }),
            Err(code) => {
                self.opened.remove(index);
                return Err(self
                    .transient_fault(HRESULT(code), format!("AcquireSync failed with {code:#x}")));
            }
        };
        let copied = {
            let _locked = Locked::new(self.hwctx());
            match views {
                None => {
                    let subresource = u32::try_from(slice).expect("a pool slice fits u32");
                    unsafe {
                        self.context.CopySubresourceRegion(
                            pool,
                            subresource,
                            0,
                            0,
                            0,
                            &texture,
                            0,
                            None,
                        );
                    }
                    Ok(())
                }
                Some((input, output)) => self
                    .scaler
                    .as_ref()
                    .expect("a scaler serves the process path")
                    .blt(input, &output)
                    .map_err(|error| format!("VideoProcessorBlt NV12 scale: {error}")),
            }
        };
        let released = hold.release().map_err(|error| error.to_string());
        let removed =
            unsafe { self.device.GetDeviceRemovedReason() }.map_err(|error| error.to_string());
        classify_copy(name, self.pool_format, copied, released, removed)
    }

    fn process_views(
        &mut self,
        texture: &ID3D11Texture2D,
        pool: &ID3D11Texture2D,
        slice: usize,
    ) -> Result<
        (
            ID3D11VideoProcessorInputView,
            ID3D11VideoProcessorOutputView,
        ),
        String,
    > {
        let video_device: ID3D11VideoDevice = self
            .device
            .cast()
            .map_err(|error| format!("ID3D11VideoDevice: {error}"))?;
        let scaler = self
            .scaler
            .as_mut()
            .ok_or_else(|| "no scaler for the process path".to_owned())?;
        let input = scaler.input(&video_device, texture)?;
        let output = scaler.output(&video_device, pool, slice)?;
        Ok((input, output))
    }

    pub fn finish(&mut self) {
        self.mapped.clear();
        self.pooled.clear();
    }
}

impl Drop for D3d11Import {
    fn drop(&mut self) {
        self.finish();
        self.scaler = None;
        self.opened.clear();
    }
}
