// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ffi::{CStr, c_char, c_int, c_uint, c_void};
use std::os::fd::AsRawFd;
use std::sync::OnceLock;

use ffmpeg_sys_next as ff;

use super::drm::DmabufInput;
use super::ffmpeg::{BufferRef, Frame, FramesSpec, GpuOpen, create_device, create_frames_ctx};
use super::gpu::{
    ImportCache, InputFault, SCALE_PLANES_MAX, ScaleGeometry, ScalePlane, SurfacePath, cuda_path,
    input_fault, scale_geometry, sw_format,
};
use super::{EncodeError, EncodeSettings};
use crate::capture::linux::dmabuf::ImportableFormat;
use crate::capture::linux::formats::{
    CaptureFormat, ColorRange, DMABUF_MODIFIERS_PER_FORMAT_MAX, DRM_FORMAT_MOD_INVALID,
};
use crate::video::format::VideoRect;

type EglDisplay = *mut c_void;
type EglImage = *mut c_void;
type EglDevice = *mut c_void;
type EglInt = i32;
type CuResult = c_int;
type CuContext = *mut c_void;
type CuResource = *mut c_void;
type CuModule = *mut c_void;
type CuFunction = *mut c_void;
type CuTexObject = u64;

const EGL_NONE: EglInt = 0x3038;
const EGL_WIDTH: EglInt = 0x3057;
const EGL_HEIGHT: EglInt = 0x3056;
const EGL_EXTENSIONS: EglInt = 0x3055;
const EGL_PLATFORM_DEVICE_EXT: c_uint = 0x313f;
const EGL_CUDA_DEVICE_NV: EglInt = 0x323a;
const EGL_LINUX_DMA_BUF_EXT: c_uint = 0x3270;
const EGL_LINUX_DRM_FOURCC_EXT: EglInt = 0x3271;
const EGL_PLANE_FD: [EglInt; 2] = [0x3272, 0x3275];
const EGL_PLANE_OFFSET: [EglInt; 2] = [0x3273, 0x3276];
const EGL_PLANE_PITCH: [EglInt; 2] = [0x3274, 0x3277];
const EGL_PLANE_MODIFIER_LO: [EglInt; 2] = [0x3443, 0x3445];
const EGL_PLANE_MODIFIER_HI: [EglInt; 2] = [0x3444, 0x3446];
const EGL_DEVICES_MAX: usize = 16;
const CU_SUCCESS: CuResult = 0;
const CU_GRAPHICS_REGISTER_FLAGS_READ_ONLY: c_uint = 1;
const CU_EGL_FRAME_TYPE_ARRAY: c_int = 0;
const CU_MEMORYTYPE_DEVICE: c_uint = 2;
const CU_MEMORYTYPE_ARRAY: c_uint = 3;
const IMAGE_CACHE: usize = 8;
const EGL_ATTRIBUTES_MAX: usize = 32;
const CU_RESOURCE_TYPE_ARRAY: c_uint = 0;
const CU_RESOURCE_TYPE_PITCH2D: c_uint = 3;
const CU_AD_FORMAT_UNSIGNED_INT8: c_uint = 1;
const CU_TR_ADDRESS_MODE_CLAMP: c_uint = 1;
const CU_TR_FILTER_MODE_LINEAR: c_uint = 1;
const SCALE_BLOCK: (c_uint, c_uint) = (32, 16);
const SCALE_KERNEL_PARAMETERS: usize = 18;
const SCALE_PTX: &str = concat!(include_str!("cuda_scale.ptx"), "\0");
const SCALE_KERNELS: [&CStr; 3] = [c"fluxer_scale_c1", c"fluxer_scale_c2", c"fluxer_scale_c4"];

#[repr(C)]
#[derive(Clone, Copy)]
struct CuEglFrame {
    planes: [*mut c_void; 3],
    width: c_uint,
    height: c_uint,
    depth: c_uint,
    pitch: c_uint,
    plane_count: c_uint,
    num_channels: c_uint,
    frame_type: c_int,
    color_format: c_int,
    cu_format: c_int,
}

#[repr(C)]
struct CudaMemcpy2d {
    src_x_in_bytes: usize,
    src_y: usize,
    src_memory_type: c_uint,
    src_host: *const c_void,
    src_device: u64,
    src_array: *mut c_void,
    src_pitch: usize,
    dst_x_in_bytes: usize,
    dst_y: usize,
    dst_memory_type: c_uint,
    dst_host: *mut c_void,
    dst_device: u64,
    dst_array: *mut c_void,
    dst_pitch: usize,
    width_in_bytes: usize,
    height: usize,
}

#[repr(C)]
#[derive(Clone, Copy)]
struct ResourcePitch2d {
    device: u64,
    format: c_uint,
    channels: c_uint,
    width: usize,
    height: usize,
    pitch: usize,
}

#[repr(C)]
#[derive(Clone, Copy)]
union ResourceSource {
    array: *mut c_void,
    pitch2d: ResourcePitch2d,
    reserved: [c_int; 32],
}

#[repr(C)]
struct CudaResourceDesc {
    resource_type: c_uint,
    source: ResourceSource,
    flags: c_uint,
}

#[repr(C)]
struct CudaTextureDesc {
    address_mode: [c_uint; 3],
    filter_mode: c_uint,
    flags: c_uint,
    max_anisotropy: c_uint,
    mipmap_filter_mode: c_uint,
    mipmap_level_bias: f32,
    min_mipmap_level_clamp: f32,
    max_mipmap_level_clamp: f32,
    border_color: [f32; 4],
    reserved: [c_int; 12],
}

const _: () = assert!(std::mem::size_of::<CudaResourceDesc>() == 144);
const _: () = assert!(std::mem::offset_of!(CudaResourceDesc, flags) == 136);
const _: () = assert!(std::mem::size_of::<CudaTextureDesc>() == 104);

struct Library(*mut c_void);

unsafe impl Send for Library {}
unsafe impl Sync for Library {}

impl Library {
    fn open(name: &CStr) -> Option<Self> {
        let handle = unsafe { libc::dlopen(name.as_ptr(), libc::RTLD_NOW | libc::RTLD_LOCAL) };
        (!handle.is_null()).then_some(Self(handle))
    }

    unsafe fn symbol<T: Copy>(&self, name: &CStr) -> Option<T> {
        assert_eq!(std::mem::size_of::<T>(), std::mem::size_of::<*mut c_void>());
        let symbol = unsafe { libc::dlsym(self.0, name.as_ptr()) };
        (!symbol.is_null()).then(|| unsafe { std::mem::transmute_copy(&symbol) })
    }
}

type CreateImage =
    unsafe extern "C" fn(EglDisplay, *mut c_void, c_uint, *mut c_void, *const EglInt) -> EglImage;
type DestroyImage = unsafe extern "C" fn(EglDisplay, EglImage) -> c_uint;
type QueryModifiers =
    unsafe extern "C" fn(EglDisplay, EglInt, EglInt, *mut u64, *mut c_uint, *mut EglInt) -> c_uint;

struct Egl {
    display: EglDisplay,
    create_image: CreateImage,
    destroy_image: DestroyImage,
    query_modifiers: QueryModifiers,
    _library: Library,
}

struct Cuda {
    push: unsafe extern "C" fn(CuContext) -> CuResult,
    pop: unsafe extern "C" fn(*mut CuContext) -> CuResult,
    register: unsafe extern "C" fn(*mut CuResource, EglImage, c_uint) -> CuResult,
    mapped_frame: unsafe extern "C" fn(*mut CuEglFrame, CuResource, c_uint, c_uint) -> CuResult,
    unregister: unsafe extern "C" fn(CuResource) -> CuResult,
    copy: unsafe extern "C" fn(*const CudaMemcpy2d) -> CuResult,
    synchronize: unsafe extern "C" fn() -> CuResult,
    scale: Option<ScaleApi>,
    _library: Library,
}

type LaunchKernel = unsafe extern "C" fn(
    CuFunction,
    c_uint,
    c_uint,
    c_uint,
    c_uint,
    c_uint,
    c_uint,
    c_uint,
    *mut c_void,
    *mut *mut c_void,
    *mut *mut c_void,
) -> CuResult;

struct ScaleApi {
    load_module: unsafe extern "C" fn(*mut CuModule, *const c_void) -> CuResult,
    function: unsafe extern "C" fn(*mut CuFunction, CuModule, *const c_char) -> CuResult,
    create_texture: unsafe extern "C" fn(
        *mut CuTexObject,
        *const CudaResourceDesc,
        *const CudaTextureDesc,
        *const c_void,
    ) -> CuResult,
    destroy_texture: unsafe extern "C" fn(CuTexObject) -> CuResult,
    launch: LaunchKernel,
}

struct Scaler {
    kernels: [CuFunction; 3],
}

struct Interop {
    egl: Egl,
    cuda: Cuda,
    device: BufferRef,
    context: CuContext,
    scaler: OnceLock<Option<Scaler>>,
}

unsafe impl Send for Interop {}
unsafe impl Sync for Interop {}

fn load_cuda() -> Option<Cuda> {
    let library = Library::open(c"libcuda.so.1")?;
    unsafe {
        Some(Cuda {
            push: library.symbol(c"cuCtxPushCurrent_v2")?,
            pop: library.symbol(c"cuCtxPopCurrent_v2")?,
            register: library.symbol(c"cuGraphicsEGLRegisterImage")?,
            mapped_frame: library.symbol(c"cuGraphicsResourceGetMappedEglFrame")?,
            unregister: library.symbol(c"cuGraphicsUnregisterResource")?,
            copy: library.symbol(c"cuMemcpy2D_v2")?,
            synchronize: library.symbol(c"cuCtxSynchronize")?,
            scale: load_scale_api(&library),
            _library: library,
        })
    }
}

fn load_scale_api(library: &Library) -> Option<ScaleApi> {
    unsafe {
        Some(ScaleApi {
            load_module: library.symbol(c"cuModuleLoadData")?,
            function: library.symbol(c"cuModuleGetFunction")?,
            create_texture: library.symbol(c"cuTexObjectCreate")?,
            destroy_texture: library.symbol(c"cuTexObjectDestroy")?,
            launch: library.symbol(c"cuLaunchKernel")?,
        })
    }
}

fn load_scaler(api: &ScaleApi) -> Option<Scaler> {
    let mut module = std::ptr::null_mut();
    if unsafe { (api.load_module)(&mut module, SCALE_PTX.as_ptr().cast()) } != CU_SUCCESS {
        return None;
    }
    let mut kernels = [std::ptr::null_mut(); 3];
    for (kernel, name) in kernels.iter_mut().zip(SCALE_KERNELS) {
        if unsafe { (api.function)(kernel, module, name.as_ptr()) } != CU_SUCCESS {
            return None;
        }
    }
    Some(Scaler { kernels })
}

const fn kernel_index(channels: u32) -> usize {
    match channels {
        1 => 0,
        2 => 1,
        _ => 2,
    }
}

const fn grid(extent: u32, block: c_uint) -> c_uint {
    extent.div_ceil(block)
}

struct Texture<'a> {
    api: &'a ScaleApi,
    handle: CuTexObject,
}

impl<'a> Texture<'a> {
    fn create(
        api: &'a ScaleApi,
        egl_frame: &CuEglFrame,
        plane: usize,
        geometry: &ScalePlane,
    ) -> Result<Self, CuResult> {
        let source = if egl_frame.frame_type == CU_EGL_FRAME_TYPE_ARRAY {
            (
                CU_RESOURCE_TYPE_ARRAY,
                ResourceSource {
                    array: egl_frame.planes[plane],
                },
            )
        } else {
            (
                CU_RESOURCE_TYPE_PITCH2D,
                ResourceSource {
                    pitch2d: ResourcePitch2d {
                        device: egl_frame.planes[plane] as u64,
                        format: CU_AD_FORMAT_UNSIGNED_INT8,
                        channels: geometry.channels,
                        width: geometry.source.0 as usize,
                        height: geometry.source.1 as usize,
                        pitch: egl_frame.pitch as usize,
                    },
                },
            )
        };
        let resource = CudaResourceDesc {
            resource_type: source.0,
            source: source.1,
            flags: 0,
        };
        let texture = CudaTextureDesc {
            address_mode: [CU_TR_ADDRESS_MODE_CLAMP; 3],
            filter_mode: CU_TR_FILTER_MODE_LINEAR,
            flags: 0,
            max_anisotropy: 0,
            mipmap_filter_mode: 0,
            mipmap_level_bias: 0.0,
            min_mipmap_level_clamp: 0.0,
            max_mipmap_level_clamp: 0.0,
            border_color: [0.0; 4],
            reserved: [0; 12],
        };
        let mut handle = 0;
        let status =
            unsafe { (api.create_texture)(&mut handle, &resource, &texture, std::ptr::null()) };
        if status != CU_SUCCESS {
            return Err(status);
        }
        Ok(Self { api, handle })
    }
}

impl Drop for Texture<'_> {
    fn drop(&mut self) {
        unsafe { (self.api.destroy_texture)(self.handle) };
    }
}

fn has_extension(extensions: *const c_char, name: &str) -> bool {
    if extensions.is_null() {
        return false;
    }
    let extensions = unsafe { CStr::from_ptr(extensions) }.to_string_lossy();
    extensions
        .split_ascii_whitespace()
        .any(|extension| extension == name)
}

fn load_egl(cuda_device: c_int) -> Option<Egl> {
    type GetProc = unsafe extern "C" fn(*const c_char) -> *mut c_void;
    type QueryString = unsafe extern "C" fn(EglDisplay, EglInt) -> *const c_char;
    type Initialize = unsafe extern "C" fn(EglDisplay, *mut EglInt, *mut EglInt) -> c_uint;
    type QueryDevices = unsafe extern "C" fn(EglInt, *mut EglDevice, *mut EglInt) -> c_uint;
    type QueryDeviceAttrib = unsafe extern "C" fn(EglDevice, EglInt, *mut isize) -> c_uint;
    type PlatformDisplay = unsafe extern "C" fn(c_uint, *mut c_void, *const EglInt) -> EglDisplay;
    let library = Library::open(c"libEGL.so.1")?;
    let get_proc: GetProc = unsafe { library.symbol(c"eglGetProcAddress")? };
    let query_string: QueryString = unsafe { library.symbol(c"eglQueryString")? };
    let initialize: Initialize = unsafe { library.symbol(c"eglInitialize")? };
    let proc = |name: &CStr| {
        let address = unsafe { get_proc(name.as_ptr()) };
        (!address.is_null()).then_some(address)
    };
    let query_devices =
        unsafe { std::mem::transmute::<*mut c_void, QueryDevices>(proc(c"eglQueryDevicesEXT")?) };
    let query_attrib = unsafe {
        std::mem::transmute::<*mut c_void, QueryDeviceAttrib>(proc(c"eglQueryDeviceAttribEXT")?)
    };
    let platform_display = unsafe {
        std::mem::transmute::<*mut c_void, PlatformDisplay>(proc(c"eglGetPlatformDisplayEXT")?)
    };
    let mut devices = [std::ptr::null_mut(); EGL_DEVICES_MAX];
    let mut count: EglInt = 0;
    if unsafe { query_devices(EGL_DEVICES_MAX as EglInt, devices.as_mut_ptr(), &mut count) } == 0 {
        return None;
    }
    let count = usize::try_from(count).ok()?.min(EGL_DEVICES_MAX);
    let device = devices[..count].iter().copied().find(|&device| {
        let mut ordinal: isize = -1;
        let queried = unsafe { query_attrib(device, EGL_CUDA_DEVICE_NV, &mut ordinal) };
        queried != 0 && ordinal == cuda_device as isize
    })?;
    let display = unsafe { platform_display(EGL_PLATFORM_DEVICE_EXT, device, std::ptr::null()) };
    if display.is_null() {
        return None;
    }
    let (mut major, mut minor) = (0, 0);
    if unsafe { initialize(display, &mut major, &mut minor) } == 0 {
        return None;
    }
    let extensions = unsafe { query_string(display, EGL_EXTENSIONS) };
    if !has_extension(extensions, "EGL_EXT_image_dma_buf_import_modifiers") {
        return None;
    }
    Some(Egl {
        display,
        create_image: unsafe {
            std::mem::transmute::<*mut c_void, CreateImage>(proc(c"eglCreateImageKHR")?)
        },
        destroy_image: unsafe {
            std::mem::transmute::<*mut c_void, DestroyImage>(proc(c"eglDestroyImageKHR")?)
        },
        query_modifiers: unsafe {
            std::mem::transmute::<*mut c_void, QueryModifiers>(proc(c"eglQueryDmaBufModifiersEXT")?)
        },
        _library: library,
    })
}

fn interop() -> Option<&'static Interop> {
    static INTEROP: OnceLock<Option<Interop>> = OnceLock::new();
    INTEROP
        .get_or_init(|| {
            super::ffmpeg::ensure_initialized();
            let cuda = load_cuda()?;
            let device = create_device(ff::AVHWDeviceType::AV_HWDEVICE_TYPE_CUDA).ok()?;
            let context = unsafe {
                let context = (*device.as_ptr()).data.cast::<ff::AVHWDeviceContext>();
                let hwctx = (*context).hwctx.cast::<ff::AVCUDADeviceContext>();
                (*hwctx).cuda_ctx.cast::<c_void>()
            };
            if context.is_null() {
                return None;
            }
            let ordinal = cuda_device_ordinal(&cuda, context)?;
            let egl = load_egl(ordinal)?;
            Some(Interop {
                egl,
                cuda,
                device,
                context,
                scaler: OnceLock::new(),
            })
        })
        .as_ref()
}

fn cuda_device_ordinal(cuda: &Cuda, context: CuContext) -> Option<c_int> {
    type CtxGetDevice = unsafe extern "C" fn(*mut c_int) -> CuResult;
    let get_device: CtxGetDevice = unsafe { cuda._library.symbol(c"cuCtxGetDevice")? };
    let _current = CurrentContext::push(cuda, context).ok()?;
    let mut ordinal: c_int = -1;
    (unsafe { get_device(&mut ordinal) } == CU_SUCCESS).then_some(ordinal)
}

struct CurrentContext<'a> {
    cuda: &'a Cuda,
}

impl<'a> CurrentContext<'a> {
    fn push(cuda: &'a Cuda, context: CuContext) -> Result<Self, String> {
        let status = unsafe { (cuda.push)(context) };
        if status != CU_SUCCESS {
            return Err(format!("cuCtxPushCurrent failed with {status}"));
        }
        Ok(Self { cuda })
    }
}

impl Drop for CurrentContext<'_> {
    fn drop(&mut self) {
        let mut popped = std::ptr::null_mut();
        let status = unsafe { (self.cuda.pop)(&mut popped) };
        assert_eq!(status, CU_SUCCESS, "a pushed CUDA context pops");
    }
}

fn modifiers_for(egl: &Egl, format: CaptureFormat) -> Vec<u64> {
    let mut modifiers = [0_u64; DMABUF_MODIFIERS_PER_FORMAT_MAX];
    let mut external = [0 as c_uint; DMABUF_MODIFIERS_PER_FORMAT_MAX];
    let mut count: EglInt = 0;
    let fourcc = format.drm_fourcc() as EglInt;
    let queried = unsafe {
        (egl.query_modifiers)(
            egl.display,
            fourcc,
            DMABUF_MODIFIERS_PER_FORMAT_MAX as EglInt,
            modifiers.as_mut_ptr(),
            external.as_mut_ptr(),
            &mut count,
        )
    };
    if queried == 0 {
        return Vec::new();
    }
    let count = usize::try_from(count)
        .unwrap_or(0)
        .min(DMABUF_MODIFIERS_PER_FORMAT_MAX);
    modifiers[..count]
        .iter()
        .zip(&external[..count])
        .filter(|(_, external)| **external == 0)
        .map(|(modifier, _)| *modifier)
        .collect()
}

pub fn importable_formats() -> Option<&'static Vec<ImportableFormat>> {
    static FORMATS: OnceLock<Option<Vec<ImportableFormat>>> = OnceLock::new();
    FORMATS
        .get_or_init(|| {
            let interop = interop()?;
            let formats: Vec<ImportableFormat> = CaptureFormat::ALL
                .iter()
                .filter_map(|&format| {
                    let native_modifiers = modifiers_for(&interop.egl, format);
                    (!native_modifiers.is_empty()).then_some(ImportableFormat {
                        format,
                        native_modifiers,
                    })
                })
                .collect();
            (!formats.is_empty()).then_some(formats)
        })
        .as_ref()
}

#[derive(Clone, Copy, PartialEq, Eq)]
struct ImageKey {
    device: u64,
    inode: u64,
    modifier: u64,
    offsets: [u32; 2],
    width: u32,
    height: u32,
}

#[derive(Clone, Copy, PartialEq, Eq)]
struct GeometryKey {
    extent: (u32, u32),
    crop: VideoRect,
    range: ColorRange,
}

struct CachedImage {
    image: EglImage,
    resource: CuResource,
}

fn release_image(interop: &Interop, cached: CachedImage) {
    unsafe {
        (interop.cuda.unregister)(cached.resource);
        (interop.egl.destroy_image)(interop.egl.display, cached.image);
    }
}

fn image_key(input: &DmabufInput<'_>) -> Result<ImageKey, String> {
    let planes = input.frame.planes();
    let mut stat = std::mem::MaybeUninit::<libc::stat>::zeroed();
    if unsafe { libc::fstat(input.frame.plane_fd(0).as_raw_fd(), stat.as_mut_ptr()) } != 0 {
        return Err("fstat on a DMA-BUF plane failed".to_owned());
    }
    let stat = unsafe { stat.assume_init() };
    Ok(ImageKey {
        device: stat.st_dev,
        inode: stat.st_ino,
        modifier: input.frame.modifier,
        offsets: [
            planes[0].offset,
            planes.get(1).map_or(0, |plane| plane.offset),
        ],
        width: input.extent().0,
        height: input.extent().1,
    })
}

fn egl_attributes(input: &DmabufInput<'_>) -> Result<[EglInt; EGL_ATTRIBUTES_MAX], String> {
    let planes = input.frame.planes();
    if planes.len() > 2 {
        return Err(format!(
            "EGL import takes at most two planes, got {}",
            planes.len()
        ));
    }
    let mut attributes = [EGL_NONE; EGL_ATTRIBUTES_MAX];
    let mut next = 0;
    let mut push = |key: EglInt, value: EglInt| {
        attributes[next] = key;
        attributes[next + 1] = value;
        next += 2;
    };
    let (width, height) = input.extent();
    push(EGL_WIDTH, i32::try_from(width).map_err(|_| "width")?);
    push(EGL_HEIGHT, i32::try_from(height).map_err(|_| "height")?);
    push(EGL_LINUX_DRM_FOURCC_EXT, input.frame.drm_format as EglInt);
    for (index, plane) in planes.iter().enumerate() {
        push(EGL_PLANE_FD[index], input.frame.plane_fd(index).as_raw_fd());
        push(EGL_PLANE_OFFSET[index], plane.offset as EglInt);
        push(EGL_PLANE_PITCH[index], plane.stride as EglInt);
        if input.frame.modifier != DRM_FORMAT_MOD_INVALID {
            push(
                EGL_PLANE_MODIFIER_LO[index],
                input.frame.modifier as u32 as EglInt,
            );
            push(
                EGL_PLANE_MODIFIER_HI[index],
                (input.frame.modifier >> 32) as u32 as EglInt,
            );
        }
    }
    Ok(attributes)
}

pub struct CudaImport {
    name: &'static str,
    interop: &'static Interop,
    frames: BufferRef,
    format: CaptureFormat,
    target: (u32, u32),
    geometry: Option<(GeometryKey, ScaleGeometry)>,
    images: ImportCache<ImageKey, CachedImage>,
    output: Frame,
}

impl CudaImport {
    pub(crate) fn open(
        name: &'static str,
        settings: EncodeSettings,
        format: CaptureFormat,
    ) -> Result<GpuOpen<Self>, String> {
        let interop = interop().ok_or("CUDA and EGL interop is unavailable")?;
        let frames = create_frames_ctx(
            &interop.device,
            FramesSpec {
                format: ff::AVPixelFormat::AV_PIX_FMT_CUDA,
                sw_format: sw_format(format),
                width: settings.width,
                height: settings.height,
                pool: 0,
            },
            |_| {},
        )?;
        let device = interop
            .device
            .try_clone()
            .ok_or("av_buffer_ref for the CUDA device failed")?;
        let encoder_frames = frames
            .try_clone()
            .ok_or("av_buffer_ref for the CUDA frames failed")?;
        Ok(GpuOpen {
            import: Self {
                name,
                interop,
                frames,
                format,
                target: (settings.width, settings.height),
                geometry: None,
                images: ImportCache::with_capacity(IMAGE_CACHE),
                output: Frame::new()?,
            },
            device,
            frames: encoder_frames,
            format: ff::AVPixelFormat::AV_PIX_FMT_CUDA,
        })
    }

    fn import_error(&self, reason: String) -> EncodeError {
        EncodeError::Import {
            name: self.name,
            reason,
        }
    }

    fn image(&mut self, input: &DmabufInput<'_>) -> Result<usize, EncodeError> {
        let key = image_key(input).map_err(|reason| self.import_error(reason))?;
        let interop = self.interop;
        self.images
            .renegotiate(input.format, input.frame.modifier, |cached| {
                release_image(interop, cached);
            });
        if let Some(index) = self.images.position(&key) {
            return Ok(index);
        }
        let attributes = egl_attributes(input).map_err(|reason| self.import_error(reason))?;
        let egl = &self.interop.egl;
        let image = unsafe {
            (egl.create_image)(
                egl.display,
                std::ptr::null_mut(),
                EGL_LINUX_DMA_BUF_EXT,
                std::ptr::null_mut(),
                attributes.as_ptr(),
            )
        };
        if image.is_null() {
            return Err(self.import_error("eglCreateImageKHR refused the DMA-BUF".to_owned()));
        }
        let mut resource = std::ptr::null_mut();
        let status = unsafe {
            (self.interop.cuda.register)(&mut resource, image, CU_GRAPHICS_REGISTER_FLAGS_READ_ONLY)
        };
        if status != CU_SUCCESS {
            unsafe { (egl.destroy_image)(egl.display, image) };
            return Err(
                self.import_error(format!("cuGraphicsEGLRegisterImage failed with {status}"))
            );
        }
        Ok(self
            .images
            .insert(key, CachedImage { image, resource }, |cached| {
                release_image(interop, cached);
            }))
    }

    pub fn prepare(&mut self, input: &DmabufInput<'_>) -> Result<*mut ff::AVFrame, EncodeError> {
        let prepared = self.import_frame(input);
        if prepared.is_err() {
            self.output.clear();
        }
        prepared
    }

    fn import_frame(&mut self, input: &DmabufInput<'_>) -> Result<*mut ff::AVFrame, EncodeError> {
        if input.format != self.format {
            return Err(EncodeError::HostMemoryRequired {
                reason: format!(
                    "the frame is {:?}, the CUDA import was opened for {:?}",
                    input.format, self.format
                ),
            });
        }
        let path = cuda_path(input.frame.region(), self.target);
        let interop = self.interop;
        let _current = CurrentContext::push(&interop.cuda, interop.context)
            .map_err(|reason| self.import_error(reason))?;
        let scaler = match path {
            SurfacePath::Direct => None,
            SurfacePath::Process => Some(self.scaler()?),
        };
        let index = self.image(input)?;
        let mut egl_frame: CuEglFrame = unsafe { std::mem::zeroed() };
        let status = unsafe {
            (interop.cuda.mapped_frame)(&mut egl_frame, self.images.get(index).resource, 0, 0)
        };
        if status != CU_SUCCESS {
            release_image(interop, self.images.remove(index));
            return Err(self.import_error(format!(
                "cuGraphicsResourceGetMappedEglFrame failed with {status}"
            )));
        }
        self.output.clear();
        let status =
            unsafe { ff::av_hwframe_get_buffer(self.frames.as_ptr(), self.output.as_ptr(), 0) };
        if status < 0 {
            return Err(EncodeError::Busy { name: self.name });
        }
        let planes = self.format.plane_count();
        if egl_frame.plane_count as usize != planes {
            return Err(self.import_error(format!(
                "the EGL frame has {} planes, {} expected",
                egl_frame.plane_count, planes
            )));
        }
        let _textures = match scaler {
            None => {
                self.copy_planes(&egl_frame, input)?;
                [None, None]
            }
            Some((api, scaler)) => self.scale_planes(api, scaler, &egl_frame, input)?,
        };
        let status = unsafe { (interop.cuda.synchronize)() };
        if status != CU_SUCCESS {
            return Err(EncodeError::Encode {
                name: self.name,
                reason: format!("cuCtxSynchronize after the EGL copy failed with {status}"),
            });
        }
        Ok(self.output.as_ptr())
    }

    fn scaler(&self) -> Result<(&'static ScaleApi, &'static Scaler), EncodeError> {
        let interop = self.interop;
        let unavailable =
            |reason: &str| input_fault(self.name, InputFault::Processor, reason.to_owned());
        let api =
            interop.cuda.scale.as_ref().ok_or_else(|| {
                unavailable("the CUDA driver has no texture or launch entry points")
            })?;
        let scaler = interop
            .scaler
            .get_or_init(|| load_scaler(api))
            .as_ref()
            .ok_or_else(|| unavailable("the CUDA scale kernels did not load"))?;
        Ok((api, scaler))
    }

    fn geometry(&mut self, input: &DmabufInput<'_>) -> ScaleGeometry {
        let key = GeometryKey {
            extent: input.extent(),
            crop: input.frame.region(),
            range: input.source_color.range,
        };
        match self.geometry {
            Some((cached, geometry)) if cached == key => geometry,
            _ => {
                let geometry =
                    scale_geometry(self.format, key.extent, key.crop, self.target, key.range);
                self.geometry = Some((key, geometry));
                geometry
            }
        }
    }

    fn scale_planes(
        &mut self,
        api: &'static ScaleApi,
        scaler: &Scaler,
        egl_frame: &CuEglFrame,
        input: &DmabufInput<'_>,
    ) -> Result<[Option<Texture<'static>>; SCALE_PLANES_MAX], EncodeError> {
        let geometry = self.geometry(input);
        assert_eq!(geometry.planes().len(), self.format.plane_count());
        let mut textures = [None, None];
        for (index, plane) in geometry.planes().iter().enumerate() {
            let texture = Texture::create(api, egl_frame, index, plane).map_err(|status| {
                input_fault(
                    self.name,
                    InputFault::Surface,
                    format!("cuTexObjectCreate on the EGL frame failed with {status}"),
                )
            })?;
            let (mut destination, mut pitch) = unsafe {
                (
                    (*self.output.as_ptr()).data[index] as u64,
                    c_uint::try_from((*self.output.as_ptr()).linesize[index]).unwrap_or(0),
                )
            };
            let mut handle = texture.handle;
            textures[index] = Some(texture);
            let (mut width, mut height) = plane.output;
            let mut left = plane.rect.left;
            let mut top = plane.rect.top;
            let mut right = plane.rect.right;
            let mut bottom = plane.rect.bottom;
            let mut crop_left = plane.crop.left;
            let mut crop_top = plane.crop.top;
            let mut crop_right = plane.crop.right;
            let mut crop_bottom = plane.crop.bottom;
            let (mut hscale, mut vscale) = (plane.hscale, plane.vscale);
            let (mut dx, mut dy) = (plane.dx, plane.dy);
            let mut black = plane.black;
            let mut parameters: [*mut c_void; SCALE_KERNEL_PARAMETERS] = [
                (&raw mut handle).cast(),
                (&raw mut destination).cast(),
                (&raw mut pitch).cast(),
                (&raw mut width).cast(),
                (&raw mut height).cast(),
                (&raw mut left).cast(),
                (&raw mut top).cast(),
                (&raw mut right).cast(),
                (&raw mut bottom).cast(),
                (&raw mut crop_left).cast(),
                (&raw mut crop_top).cast(),
                (&raw mut crop_right).cast(),
                (&raw mut crop_bottom).cast(),
                (&raw mut hscale).cast(),
                (&raw mut vscale).cast(),
                (&raw mut dx).cast(),
                (&raw mut dy).cast(),
                (&raw mut black).cast(),
            ];
            let status = unsafe {
                (api.launch)(
                    scaler.kernels[kernel_index(plane.channels)],
                    grid(width, SCALE_BLOCK.0),
                    grid(height, SCALE_BLOCK.1),
                    1,
                    SCALE_BLOCK.0,
                    SCALE_BLOCK.1,
                    1,
                    0,
                    std::ptr::null_mut(),
                    parameters.as_mut_ptr(),
                    std::ptr::null_mut(),
                )
            };
            if status != CU_SUCCESS {
                unsafe { (self.interop.cuda.synchronize)() };
                return Err(input_fault(
                    self.name,
                    InputFault::Processor,
                    format!("cuLaunchKernel for the CUDA scale failed with {status}"),
                ));
            }
        }
        Ok(textures)
    }

    fn copy_planes(
        &self,
        egl_frame: &CuEglFrame,
        input: &DmabufInput<'_>,
    ) -> Result<(), EncodeError> {
        assert_eq!(egl_frame.plane_count as usize, self.format.plane_count());
        let crop = input.frame.region();
        let (width, height) = (crop.width() as usize, crop.height() as usize);
        let (left, top) = (crop.left as usize, crop.top as usize);
        for plane in 0..self.format.plane_count() {
            let (row_bytes, rows, x_bytes, y) = match (self.format, plane) {
                (CaptureFormat::Nv12, 0) => (width, height, left, top),
                (CaptureFormat::Nv12, _) => (width, height / 2, left, top / 2),
                _ => (width * 4, height, left * 4, top),
            };
            let array = egl_frame.frame_type == CU_EGL_FRAME_TYPE_ARRAY;
            let (destination, destination_pitch) = unsafe {
                (
                    (*self.output.as_ptr()).data[plane] as u64,
                    (*self.output.as_ptr()).linesize[plane] as usize,
                )
            };
            let copy = CudaMemcpy2d {
                src_x_in_bytes: x_bytes,
                src_y: y,
                src_memory_type: if array {
                    CU_MEMORYTYPE_ARRAY
                } else {
                    CU_MEMORYTYPE_DEVICE
                },
                src_host: std::ptr::null(),
                src_device: if array {
                    0
                } else {
                    egl_frame.planes[plane] as u64
                },
                src_array: if array {
                    egl_frame.planes[plane]
                } else {
                    std::ptr::null_mut()
                },
                src_pitch: if array { 0 } else { egl_frame.pitch as usize },
                dst_x_in_bytes: 0,
                dst_y: 0,
                dst_memory_type: CU_MEMORYTYPE_DEVICE,
                dst_host: std::ptr::null_mut(),
                dst_device: destination,
                dst_array: std::ptr::null_mut(),
                dst_pitch: destination_pitch,
                width_in_bytes: row_bytes,
                height: rows,
            };
            let status = unsafe { (self.interop.cuda.copy)(&copy) };
            if status != CU_SUCCESS {
                return Err(input_fault(
                    self.name,
                    InputFault::Surface,
                    format!("cuMemcpy2D from the EGL frame failed with {status}"),
                ));
            }
        }
        Ok(())
    }

    pub fn finish(&mut self) {
        self.output.clear();
    }
}

impl Drop for CudaImport {
    fn drop(&mut self) {
        self.output.clear();
        let interop = self.interop;
        let _current = CurrentContext::push(&interop.cuda, interop.context);
        for cached in self.images.drain() {
            release_image(interop, cached);
        }
    }
}
