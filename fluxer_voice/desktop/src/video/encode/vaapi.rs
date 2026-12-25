// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ffi::{c_int, c_uint, c_void};
use std::sync::{Arc, OnceLock};

use ffmpeg_sys_next as ff;

use super::drm::{DmabufInput, DrmOwnerSlab};
use super::ffmpeg::{BufferRef, Frame, FramesSpec, GpuOpen, create_device, create_frames_ctx};
use super::gpu::{InputFault, SurfacePath, input_fault, sw_format, vaapi_path};
use super::{EncodeError, EncodeSettings};
use crate::capture::linux::DmabufFrame;
use crate::capture::linux::dmabuf::ImportableFormat;
use crate::capture::linux::formats::{self, CaptureFormat, FrameColor};
use crate::video::format::VideoRect;
use crate::video::lease::{ColorMatrix, ColorMetadata, ColorPrimaries, ColorRange, ColorTransfer};

type VaDisplay = *mut c_void;
type VaId = c_uint;
type VaStatus = c_int;

const VA_STATUS_SUCCESS: VaStatus = 0;
const VA_INVALID_ID: VaId = 0xffff_ffff;
const VA_PROFILE_NONE: c_int = -1;
const VA_ENTRYPOINT_VIDEO_PROC: c_int = 10;
const VA_PROC_PIPELINE_PARAMETER_BUFFER_TYPE: c_int = 41;
const VA_PROGRESSIVE: c_int = 0x1;
const VA_FRAME_PICTURE: u32 = 0;
const VA_PROC_COLOR_STANDARD_EXPLICIT: c_int = 13;
const VA_SOURCE_RANGE_REDUCED: u8 = 1;
const VA_SOURCE_RANGE_FULL: u8 = 2;
const VA_ENTRYPOINTS_MAX: usize = 64;
const VPP_BACKGROUND_BLACK: u32 = 0xff00_0000;
const ENCODE_POOL_SURFACES: c_int = 8;
const PROBE_EDGE: u32 = 64;
const MAP_IMPORT: c_int = ff::AV_HWFRAME_MAP_READ as c_int | ff::AV_HWFRAME_MAP_DIRECT as c_int;

#[repr(C)]
#[derive(Clone, Copy)]
struct VaRectangle {
    x: i16,
    y: i16,
    width: u16,
    height: u16,
}

#[repr(C)]
#[derive(Clone, Copy)]
struct VaProcColorProperties {
    chroma_sample_location: u8,
    color_range: u8,
    colour_primaries: u8,
    transfer_characteristics: u8,
    matrix_coefficients: u8,
    reserved: [u8; 3],
}

#[repr(C)]
struct VaProcPipelineParameterBuffer {
    surface: VaId,
    surface_region: *const VaRectangle,
    surface_color_standard: c_int,
    output_region: *const VaRectangle,
    output_background_color: u32,
    output_color_standard: c_int,
    pipeline_flags: u32,
    filter_flags: u32,
    filters: *mut VaId,
    num_filters: u32,
    forward_references: *mut VaId,
    num_forward_references: u32,
    backward_references: *mut VaId,
    num_backward_references: u32,
    rotation_state: u32,
    blend_state: *const c_void,
    mirror_state: u32,
    additional_outputs: *mut VaId,
    num_additional_outputs: u32,
    input_surface_flag: u32,
    output_surface_flag: u32,
    input_color_properties: VaProcColorProperties,
    output_color_properties: VaProcColorProperties,
    processing_mode: c_int,
    output_hdr_metadata: *mut c_void,
    va_reserved: [u32; 16],
}

unsafe extern "C" {
    fn vaCreateConfig(
        display: VaDisplay,
        profile: c_int,
        entrypoint: c_int,
        attributes: *mut c_void,
        count: c_int,
        config: *mut VaId,
    ) -> VaStatus;
    fn vaDestroyConfig(display: VaDisplay, config: VaId) -> VaStatus;
    fn vaCreateContext(
        display: VaDisplay,
        config: VaId,
        width: c_int,
        height: c_int,
        flag: c_int,
        targets: *mut VaId,
        target_count: c_int,
        context: *mut VaId,
    ) -> VaStatus;
    fn vaDestroyContext(display: VaDisplay, context: VaId) -> VaStatus;
    fn vaCreateBuffer(
        display: VaDisplay,
        context: VaId,
        kind: c_int,
        size: c_uint,
        count: c_uint,
        data: *mut c_void,
        buffer: *mut VaId,
    ) -> VaStatus;
    fn vaDestroyBuffer(display: VaDisplay, buffer: VaId) -> VaStatus;
    fn vaBeginPicture(display: VaDisplay, context: VaId, target: VaId) -> VaStatus;
    fn vaRenderPicture(
        display: VaDisplay,
        context: VaId,
        buffers: *mut VaId,
        count: c_int,
    ) -> VaStatus;
    fn vaEndPicture(display: VaDisplay, context: VaId) -> VaStatus;
    fn vaSyncSurface(display: VaDisplay, surface: VaId) -> VaStatus;
    fn vaMaxNumEntrypoints(display: VaDisplay) -> c_int;
    fn vaQueryConfigEntrypoints(
        display: VaDisplay,
        profile: c_int,
        entrypoints: *mut c_int,
        count: *mut c_int,
    ) -> VaStatus;
}

struct SharedDevice {
    device: BufferRef,
    display: VaDisplay,
    quirks: c_uint,
    video_proc: bool,
}

unsafe impl Send for SharedDevice {}
unsafe impl Sync for SharedDevice {}

fn shared_device() -> Option<&'static SharedDevice> {
    static DEVICE: OnceLock<Option<SharedDevice>> = OnceLock::new();
    DEVICE
        .get_or_init(|| {
            let device = create_device(ff::AVHWDeviceType::AV_HWDEVICE_TYPE_VAAPI).ok()?;
            let (display, quirks) = unsafe {
                let context = (*device.as_ptr()).data.cast::<ff::AVHWDeviceContext>();
                let hwctx = (*context).hwctx.cast::<ff::AVVAAPIDeviceContext>();
                ((*hwctx).display, (*hwctx).driver_quirks)
            };
            if display.is_null() {
                return None;
            }
            let video_proc = unsafe { supports_video_proc(display) };
            Some(SharedDevice {
                device,
                display,
                quirks,
                video_proc,
            })
        })
        .as_ref()
}

unsafe fn supports_video_proc(display: VaDisplay) -> bool {
    let max = unsafe { vaMaxNumEntrypoints(display) };
    let Ok(max) = usize::try_from(max) else {
        return false;
    };
    if max == 0 || max > VA_ENTRYPOINTS_MAX {
        return false;
    }
    let mut entrypoints = [0 as c_int; VA_ENTRYPOINTS_MAX];
    let mut count: c_int = 0;
    let status = unsafe {
        vaQueryConfigEntrypoints(
            display,
            VA_PROFILE_NONE,
            entrypoints.as_mut_ptr(),
            &mut count,
        )
    };
    let Ok(count) = usize::try_from(count) else {
        return false;
    };
    status == VA_STATUS_SUCCESS
        && count <= max
        && entrypoints[..count].contains(&VA_ENTRYPOINT_VIDEO_PROC)
}

fn exported_modifier(device: &BufferRef, format: CaptureFormat) -> Option<u64> {
    let frames = create_frames_ctx(
        device,
        FramesSpec {
            format: ff::AVPixelFormat::AV_PIX_FMT_VAAPI,
            sw_format: sw_format(format),
            width: PROBE_EDGE,
            height: PROBE_EDGE,
            pool: 1,
        },
        |_| {},
    )
    .ok()?;
    let surface = Frame::new().ok()?;
    let exported = Frame::new().ok()?;
    unsafe {
        if ff::av_hwframe_get_buffer(frames.as_ptr(), surface.as_ptr(), 0) < 0 {
            return None;
        }
        (*exported.as_ptr()).format = ff::AVPixelFormat::AV_PIX_FMT_DRM_PRIME as c_int;
        if ff::av_hwframe_map(
            exported.as_ptr(),
            surface.as_ptr(),
            ff::AV_HWFRAME_MAP_READ as c_int,
        ) < 0
        {
            return None;
        }
        let descriptor = (*exported.as_ptr()).data[0].cast::<ff::AVDRMFrameDescriptor>();
        if descriptor.is_null() || (*descriptor).nb_objects < 1 {
            return None;
        }
        Some((*descriptor).objects[0].format_modifier)
    }
}

pub fn importable_formats() -> Option<&'static Vec<ImportableFormat>> {
    static FORMATS: OnceLock<Option<Vec<ImportableFormat>>> = OnceLock::new();
    FORMATS
        .get_or_init(|| {
            super::ffmpeg::ensure_initialized();
            let shared = shared_device()?;
            let formats: Vec<ImportableFormat> = CaptureFormat::ALL
                .iter()
                .filter(|format| **format == CaptureFormat::Nv12 || shared.video_proc)
                .filter_map(|&format| {
                    let modifier = exported_modifier(&shared.device, format)?;
                    Some(ImportableFormat {
                        format,
                        native_modifiers: vec![modifier],
                    })
                })
                .collect();
            (!formats.is_empty()).then_some(formats)
        })
        .as_ref()
}

fn va_range(range: ColorRange) -> u8 {
    match range {
        ColorRange::Limited => VA_SOURCE_RANGE_REDUCED,
        ColorRange::Full => VA_SOURCE_RANGE_FULL,
    }
}

fn va_primaries(primaries: ColorPrimaries) -> u8 {
    match primaries {
        ColorPrimaries::Bt709 => 1,
        ColorPrimaries::Bt601 => 6,
        ColorPrimaries::Bt2020 => 9,
    }
}

fn va_transfer(transfer: ColorTransfer) -> u8 {
    match transfer {
        ColorTransfer::Bt709 => 1,
        ColorTransfer::Srgb => 13,
        ColorTransfer::Pq => 16,
        ColorTransfer::Hlg => 18,
    }
}

fn va_matrix(matrix: ColorMatrix) -> u8 {
    match matrix {
        ColorMatrix::Bt709 => 1,
        ColorMatrix::Bt601 => 6,
        ColorMatrix::Bt2020Ncl => 9,
    }
}

fn output_properties(color: ColorMetadata) -> VaProcColorProperties {
    VaProcColorProperties {
        chroma_sample_location: 0,
        color_range: va_range(color.range),
        colour_primaries: va_primaries(color.primaries),
        transfer_characteristics: va_transfer(color.transfer),
        matrix_coefficients: va_matrix(color.matrix),
        reserved: [0; 3],
    }
}

fn input_properties(
    format: CaptureFormat,
    source: FrameColor,
    height: u32,
) -> VaProcColorProperties {
    if format != CaptureFormat::Nv12 {
        return VaProcColorProperties {
            chroma_sample_location: 0,
            color_range: VA_SOURCE_RANGE_FULL,
            colour_primaries: 1,
            transfer_characteristics: 13,
            matrix_coefficients: 0,
            reserved: [0; 3],
        };
    }
    let fallback = ColorMetadata::sdr_for_output_height(height);
    let matrix = match source.matrix {
        formats::ColorMatrix::Bt709 => ColorMatrix::Bt709,
        formats::ColorMatrix::Bt601 => ColorMatrix::Bt601,
        formats::ColorMatrix::Bt2020Ncl => ColorMatrix::Bt2020Ncl,
        formats::ColorMatrix::Unspecified => fallback.matrix,
    };
    let range = match source.range {
        formats::ColorRange::Full => ColorRange::Full,
        formats::ColorRange::Limited => ColorRange::Limited,
        formats::ColorRange::Unspecified => fallback.range,
    };
    output_properties(ColorMetadata {
        matrix,
        range,
        ..fallback
    })
}

fn region(rect: VideoRect) -> Option<VaRectangle> {
    Some(VaRectangle {
        x: i16::try_from(rect.left).ok()?,
        y: i16::try_from(rect.top).ok()?,
        width: u16::try_from(rect.width()).ok()?,
        height: u16::try_from(rect.height()).ok()?,
    })
}

#[derive(Clone, Copy, PartialEq, Eq)]
struct VppKey {
    format: CaptureFormat,
    source: (u32, u32),
    source_color: FrameColor,
}

struct Vpp {
    display: VaDisplay,
    quirks: c_uint,
    config: VaId,
    context: VaId,
    key: VppKey,
    output_region: VaRectangle,
    input: VaProcColorProperties,
    output: VaProcColorProperties,
}

impl Vpp {
    fn new(
        shared: &SharedDevice,
        frames: &BufferRef,
        key: VppKey,
        target: (u32, u32),
        color: ColorMetadata,
    ) -> Result<Self, String> {
        let output_region =
            region(VideoRect::full(target.0, target.1)).ok_or("the VPP output is too large")?;
        let display = shared.display;
        let mut config = VA_INVALID_ID;
        let status = unsafe {
            vaCreateConfig(
                display,
                VA_PROFILE_NONE,
                VA_ENTRYPOINT_VIDEO_PROC,
                std::ptr::null_mut(),
                0,
                &mut config,
            )
        };
        if status != VA_STATUS_SUCCESS || config == VA_INVALID_ID {
            return Err(format!("vaCreateConfig for VPP failed with {status}"));
        }
        let (targets, target_count) = unsafe {
            let context = (*frames.as_ptr()).data.cast::<ff::AVHWFramesContext>();
            let hwctx = (*context).hwctx.cast::<ff::AVVAAPIFramesContext>();
            ((*hwctx).surface_ids, (*hwctx).nb_surfaces)
        };
        let mut context = VA_INVALID_ID;
        let status = unsafe {
            vaCreateContext(
                display,
                config,
                c_int::from(output_region.width),
                c_int::from(output_region.height),
                VA_PROGRESSIVE,
                targets,
                target_count,
                &mut context,
            )
        };
        if status != VA_STATUS_SUCCESS || context == VA_INVALID_ID {
            unsafe { vaDestroyConfig(display, config) };
            return Err(format!("vaCreateContext for VPP failed with {status}"));
        }
        Ok(Self {
            display,
            quirks: shared.quirks,
            config,
            context,
            key,
            output_region,
            input: input_properties(key.format, key.source_color, key.source.1),
            output: output_properties(color),
        })
    }

    fn render(&self, source: VaId, crop: VideoRect, output: VaId) -> Result<(), String> {
        assert_eq!((crop.width(), crop.height()), self.key.source);
        let source_region = region(crop).ok_or("the VPP source region is too large")?;
        let mut params: VaProcPipelineParameterBuffer = unsafe { std::mem::zeroed() };
        params.surface = source;
        params.surface_region = &source_region;
        params.surface_color_standard = VA_PROC_COLOR_STANDARD_EXPLICIT;
        params.output_region = &self.output_region;
        params.output_background_color = VPP_BACKGROUND_BLACK;
        params.output_color_standard = VA_PROC_COLOR_STANDARD_EXPLICIT;
        params.filter_flags = VA_FRAME_PICTURE;
        params.input_color_properties = self.input;
        params.output_color_properties = self.output;
        let mut buffer = VA_INVALID_ID;
        let status = unsafe {
            vaCreateBuffer(
                self.display,
                self.context,
                VA_PROC_PIPELINE_PARAMETER_BUFFER_TYPE,
                std::mem::size_of::<VaProcPipelineParameterBuffer>() as c_uint,
                1,
                std::ptr::from_mut(&mut params).cast(),
                &mut buffer,
            )
        };
        if status != VA_STATUS_SUCCESS {
            return Err(format!("vaCreateBuffer for VPP failed with {status}"));
        }
        let begin = unsafe { vaBeginPicture(self.display, self.context, output) };
        let render = if begin == VA_STATUS_SUCCESS {
            unsafe { vaRenderPicture(self.display, self.context, &mut buffer, 1) }
        } else {
            VA_STATUS_SUCCESS
        };
        let end = if begin == VA_STATUS_SUCCESS {
            unsafe { vaEndPicture(self.display, self.context) }
        } else {
            VA_STATUS_SUCCESS
        };
        let driver_frees =
            self.quirks & ff::AV_VAAPI_DRIVER_QUIRK_RENDER_PARAM_BUFFERS as c_uint != 0;
        if begin != VA_STATUS_SUCCESS || !driver_frees {
            unsafe { vaDestroyBuffer(self.display, buffer) };
        }
        if begin != VA_STATUS_SUCCESS || render != VA_STATUS_SUCCESS || end != VA_STATUS_SUCCESS {
            return Err(format!(
                "VPP submission failed: begin {begin}, render {render}, end {end}"
            ));
        }
        let sync = unsafe { vaSyncSurface(self.display, output) };
        if sync != VA_STATUS_SUCCESS {
            return Err(format!("vaSyncSurface after VPP failed with {sync}"));
        }
        Ok(())
    }
}

impl Drop for Vpp {
    fn drop(&mut self) {
        unsafe {
            vaDestroyContext(self.display, self.context);
            vaDestroyConfig(self.display, self.config);
        }
    }
}

struct ImportFrames {
    format: CaptureFormat,
    size: (u32, u32),
    frames: BufferRef,
}

fn import_frames(
    device: &BufferRef,
    format: CaptureFormat,
    size: (u32, u32),
) -> Result<ImportFrames, String> {
    let frames = create_frames_ctx(
        device,
        FramesSpec {
            format: ff::AVPixelFormat::AV_PIX_FMT_VAAPI,
            sw_format: sw_format(format),
            width: size.0,
            height: size.1,
            pool: 0,
        },
        |_| {},
    )?;
    Ok(ImportFrames {
        format,
        size,
        frames,
    })
}

unsafe fn map_into(frames: &BufferRef, drm: &Frame, mapped: &Frame) -> Result<(), String> {
    mapped.clear();
    let reference = frames
        .new_ref()
        .ok_or("av_buffer_ref for the import frames failed")?;
    unsafe {
        (*mapped.as_ptr()).format = ff::AVPixelFormat::AV_PIX_FMT_VAAPI as c_int;
        (*mapped.as_ptr()).hw_frames_ctx = reference;
        let status = ff::av_hwframe_map(mapped.as_ptr(), drm.as_ptr(), MAP_IMPORT);
        if status < 0 {
            mapped.clear();
            return Err(super::ffmpeg::error_string(status));
        }
    }
    Ok(())
}

fn surface_id(frame: &Frame) -> VaId {
    let raw = unsafe { (*frame.as_ptr()).data[3] } as usize;
    VaId::try_from(raw).expect("a VA surface id fits VASurfaceID")
}

pub struct VaapiImport {
    name: &'static str,
    shared: &'static SharedDevice,
    encode_frames: BufferRef,
    target: (u32, u32),
    color: ColorMetadata,
    vpp: Option<Vpp>,
    import: Option<ImportFrames>,
    output: Frame,
    mapped: Frame,
    drm: Frame,
    owners: Box<DrmOwnerSlab>,
}

impl VaapiImport {
    pub(crate) fn open(
        name: &'static str,
        settings: EncodeSettings,
    ) -> Result<GpuOpen<Self>, String> {
        let shared = shared_device().ok_or("no VA-API display opened")?;
        let encode_frames = create_frames_ctx(
            &shared.device,
            FramesSpec {
                format: ff::AVPixelFormat::AV_PIX_FMT_VAAPI,
                sw_format: ff::AVPixelFormat::AV_PIX_FMT_NV12,
                width: settings.width,
                height: settings.height,
                pool: ENCODE_POOL_SURFACES,
            },
            |_| {},
        )?;
        let device = shared
            .device
            .try_clone()
            .ok_or("av_buffer_ref for the VA-API device failed")?;
        let frames = encode_frames
            .try_clone()
            .ok_or("av_buffer_ref for the VA-API frames failed")?;
        Ok(GpuOpen {
            import: Self {
                name,
                shared,
                encode_frames,
                target: (settings.width, settings.height),
                color: settings.color,
                vpp: None,
                import: None,
                output: Frame::new()?,
                mapped: Frame::new()?,
                drm: Frame::new()?,
                owners: DrmOwnerSlab::new(),
            },
            device,
            frames,
            format: ff::AVPixelFormat::AV_PIX_FMT_VAAPI,
        })
    }

    fn import_error(&self, reason: String) -> EncodeError {
        EncodeError::Import {
            name: self.name,
            reason,
        }
    }

    fn encode_error(&self, reason: String) -> EncodeError {
        EncodeError::Encode {
            name: self.name,
            reason,
        }
    }

    fn wrap(&mut self, frame: &Arc<DmabufFrame>, size: (u32, u32)) -> Result<(), EncodeError> {
        let wrapped = self.owners.wrap(frame, size.0, size.1, &self.drm);
        match wrapped {
            Ok(true) => Ok(()),
            Ok(false) => Err(EncodeError::Busy { name: self.name }),
            Err(reason) => Err(self.import_error(reason)),
        }
    }

    pub fn prepare(&mut self, input: &DmabufInput<'_>) -> Result<*mut ff::AVFrame, EncodeError> {
        let extent = input.extent();
        let crop = input.frame.region();
        let path = vaapi_path(input.format, extent, crop, self.target);
        if path == SurfacePath::Process && !self.shared.video_proc {
            let visible = input.visible();
            return Err(EncodeError::HostMemoryRequired {
                reason: format!(
                    "the VA-API driver has no video processor to convert, crop or scale {}x{} to {}x{}",
                    visible.0, visible.1, self.target.0, self.target.1
                ),
            });
        }
        self.wrap(input.frame, extent)?;
        if path == SurfacePath::Direct {
            let mapped = unsafe { map_into(&self.encode_frames, &self.drm, &self.mapped) };
            self.drm.clear();
            mapped.map_err(|reason| self.import_error(reason))?;
            return Ok(self.mapped.as_ptr());
        }
        let processed = self.process(input, extent);
        self.mapped.clear();
        self.drm.clear();
        processed?;
        Ok(self.output.as_ptr())
    }

    fn process(&mut self, input: &DmabufInput<'_>, size: (u32, u32)) -> Result<(), EncodeError> {
        if self
            .import
            .as_ref()
            .is_none_or(|import| import.format != input.format || import.size != size)
        {
            self.import = None;
            let frames = import_frames(&self.shared.device, input.format, size)
                .map_err(|reason| self.import_error(reason))?;
            self.import = Some(frames);
        }
        let crop = input.frame.region();
        assert!(crop.right <= size.0 && crop.bottom <= size.1);
        let key = VppKey {
            format: input.format,
            source: input.visible(),
            source_color: input.source_color,
        };
        if self.vpp.as_ref().is_none_or(|vpp| vpp.key != key) {
            self.vpp = None;
            let vpp = Vpp::new(
                self.shared,
                &self.encode_frames,
                key,
                self.target,
                self.color,
            )
            .map_err(|reason| input_fault(self.name, InputFault::Processor, reason))?;
            self.vpp = Some(vpp);
        }
        let import = self
            .import
            .as_ref()
            .expect("the import frames were just prepared");
        unsafe { map_into(&import.frames, &self.drm, &self.mapped) }
            .map_err(|reason| self.import_error(reason))?;
        self.output.clear();
        let status = unsafe {
            ff::av_hwframe_get_buffer(self.encode_frames.as_ptr(), self.output.as_ptr(), 0)
        };
        if status == ff::AVERROR(ff::ENOMEM) {
            return Err(EncodeError::Busy { name: self.name });
        }
        if status < 0 {
            return Err(self.encode_error(super::ffmpeg::error_string(status)));
        }
        let vpp = self.vpp.as_ref().expect("the VPP was just prepared");
        vpp.render(surface_id(&self.mapped), crop, surface_id(&self.output))
            .map_err(|reason| input_fault(self.name, InputFault::Surface, reason))
    }

    pub fn finish(&mut self) {
        self.output.clear();
        self.mapped.clear();
        self.drm.clear();
    }
}

impl Drop for VaapiImport {
    fn drop(&mut self) {
        self.finish();
        self.vpp = None;
    }
}

pub enum Downloaded<'a> {
    Nv12 {
        y: &'a [u8],
        y_stride: usize,
        uv: &'a [u8],
        uv_stride: usize,
    },
    Packed {
        data: &'a [u8],
        stride: usize,
    },
}

fn plane(frame: &Frame, index: usize, rows: usize) -> Option<(&[u8], usize)> {
    unsafe {
        let data = (*frame.as_ptr()).data[index];
        let stride = usize::try_from((*frame.as_ptr()).linesize[index]).ok()?;
        if data.is_null() || stride == 0 || rows == 0 {
            return None;
        }
        Some((std::slice::from_raw_parts(data, stride * rows), stride))
    }
}

pub fn download(
    frame: &Arc<DmabufFrame>,
    format: CaptureFormat,
    width: u32,
    height: u32,
    read: &mut dyn FnMut(Downloaded<'_>),
) -> Result<(), String> {
    super::ffmpeg::ensure_initialized();
    let shared = shared_device().ok_or("no VA-API display opened")?;
    let import = import_frames(&shared.device, format, (width, height))?;
    let owners = DrmOwnerSlab::new();
    let drm = Frame::new()?;
    let mapped = Frame::new()?;
    let host = Frame::new()?;
    let downloaded = (|| {
        if !owners.wrap(frame, width, height, &drm)? {
            return Err("no DRM owner slot is free".to_owned());
        }
        unsafe { map_into(&import.frames, &drm, &mapped) }?;
        drm.clear();
        unsafe {
            (*host.as_ptr()).format = sw_format(format) as c_int;
            let status = ff::av_hwframe_transfer_data(host.as_ptr(), mapped.as_ptr(), 0);
            if status < 0 {
                return Err(super::ffmpeg::error_string(status));
            }
        }
        mapped.clear();
        let rows = height as usize;
        let view = if format == CaptureFormat::Nv12 {
            let (y, y_stride) = plane(&host, 0, rows).ok_or("the luma plane is missing")?;
            let (uv, uv_stride) = plane(&host, 1, rows / 2).ok_or("the chroma plane is missing")?;
            Downloaded::Nv12 {
                y,
                y_stride,
                uv,
                uv_stride,
            }
        } else {
            let (data, stride) = plane(&host, 0, rows).ok_or("the packed plane is missing")?;
            Downloaded::Packed { data, stride }
        };
        read(view);
        Ok(())
    })();
    host.clear();
    mapped.clear();
    drm.clear();
    downloaded
}
