// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::ffi::{CStr, CString, c_char, c_int, c_long, c_uint, c_void};
use std::ptr::{self, NonNull};
use std::sync::Once;
use std::time::{Duration, Instant};

use ffmpeg_sys_next as ff;
use fluxer_voice_client_core::VideoRtpCodec;
use fluxer_voice_protocol::media_contract::VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX;
use fluxer_voice_protocol::video_rtp::codec::VideoPayloadKind;

use super::annexb::{AnnexBError, validate_access_unit};
use super::gpu::{GpuFrameSource, Residency};
use super::{
    ENCODED_UNITS_PER_FRAME_MAX, ENCODER_REOPEN_INTERVAL_MIN_US, EncodeError, EncodeInput,
    EncodeSettings, EncodedUnit, Nv12Frame, ScreenEncoder, UnitTemporal, clamp_bitrate,
};
use crate::video::codec::{SoftwarePreset, software_preset};
use crate::video::hw_probe::Backend;
use crate::video::lease::{ColorMatrix, ColorMetadata, ColorPrimaries, ColorRange, ColorTransfer};

pub const ENCODER_TIME_BASE_HZ: c_int = 1_000_000;
pub(crate) const RTC_VBV_BUFFER_MS: u64 = 200;
const HW_FRAME_POOL_SIZE: c_int = 4;
const VPX_TILE_COLUMNS_LOG2_UHD: &str = "2";
const VPX_TILE_COLUMNS_LOG2_HD: &str = "1";
const X264_AQ_STRENGTH: &str = "1.00";
const NVENC_PRESET_FAST: &str = "p2";
const NVENC_PRESET_BALANCED: &str = "p4";
const UHD_WIDTH: u32 = 2560;
const AMF_RECEIVE_POLL_INTERVAL: Duration = Duration::from_micros(250);
const VP8_UNDERSHOOT_PCT: &str = "100";
const VP8_OVERSHOOT_PCT: &str = "15";
const VP8_SCREEN_CONTENT_MODE: &str = "2";
const VP8_SCREEN_STATIC_THRESHOLD: &str = "100";
const VP8_MAX_INTRA_PCT_MIN: u64 = 300;
const VPX_DROP_FRAME_THRESHOLD: &str = "10";
const VPX_QUANTIZER_MIN: c_int = 2;
const VP8_QUANTIZER_MAX: c_int = 63;
const VP9_QUANTIZER_MAX: c_int = 56;
const VPX_BUFFER_MS: c_uint = 1_000;
const VPX_BUFFER_INITIAL_MS: c_uint = 500;
const VPX_BUFFER_OPTIMAL_MS: c_uint = 600;
const VPX_ENC_CFG_BYTES: usize = 504;
const VPX_ENC_CFG_TARGET_BITRATE_OFFSET: usize = 112;
const VPX_ENC_CFG_BUFFER_OPTIMAL_OFFSET: usize = 140;
const VPX_ENC_CFG_TS_NUMBER_LAYERS_OFFSET: usize = 216;
const VPX_ENC_CFG_TS_TARGET_BITRATE_OFFSET: usize = 220;
const VPX_TS_MAX_LAYERS: usize = 5;
const VP8_TEMPORAL_LAYER_IDS: [u8; 2] = [0, 1];
const VP8_TEMPORAL_LAYERING_MODE: u8 = 2;
const VP8_TEMPORAL_RATE_PERCENT: [u64; 2] = [60, 100];
const TEMPORAL_PENDING_MAX: usize = 8;

#[repr(C)]
struct VpxRational {
    num: c_int,
    den: c_int,
}

#[repr(C)]
struct VpxFixedBuf {
    buf: *mut c_void,
    sz: usize,
}

#[repr(C)]
struct VpxEncCfg {
    g_usage: c_uint,
    g_threads: c_uint,
    g_profile: c_uint,
    g_w: c_uint,
    g_h: c_uint,
    g_bit_depth: c_int,
    g_input_bit_depth: c_uint,
    g_timebase: VpxRational,
    g_error_resilient: u32,
    g_pass: c_int,
    g_lag_in_frames: c_uint,
    rc_dropframe_thresh: c_uint,
    rc_resize_allowed: c_uint,
    rc_scaled_width: c_uint,
    rc_scaled_height: c_uint,
    rc_resize_up_thresh: c_uint,
    rc_resize_down_thresh: c_uint,
    rc_end_usage: c_int,
    rc_twopass_stats_in: VpxFixedBuf,
    rc_firstpass_mb_stats_in: VpxFixedBuf,
    rc_target_bitrate: c_uint,
    rc_min_quantizer: c_uint,
    rc_max_quantizer: c_uint,
    rc_undershoot_pct: c_uint,
    rc_overshoot_pct: c_uint,
    rc_buf_sz: c_uint,
    rc_buf_initial_sz: c_uint,
    rc_buf_optimal_sz: c_uint,
    between: [u8; VPX_ENC_CFG_TS_NUMBER_LAYERS_OFFSET - VPX_ENC_CFG_BUFFER_OPTIMAL_OFFSET - 4],
    ts_number_layers: c_uint,
    ts_target_bitrate: [c_uint; VPX_TS_MAX_LAYERS],
    rest: [u8; VPX_ENC_CFG_BYTES - VPX_ENC_CFG_TS_TARGET_BITRATE_OFFSET - 4 * VPX_TS_MAX_LAYERS],
}

#[repr(C)]
struct VpxCodecCtx {
    name: *const c_char,
    iface: *mut c_void,
    err: c_int,
    err_detail: *const c_char,
    init_flags: c_long,
    config: *const VpxEncCfg,
    private: *mut c_void,
}

#[repr(C)]
struct VpxEncoderContext {
    class: *const c_void,
    encoder: VpxCodecCtx,
}

const _: () = assert!(size_of::<VpxEncCfg>() == VPX_ENC_CFG_BYTES);
const _: () = assert!(
    std::mem::offset_of!(VpxEncCfg, rc_target_bitrate) == VPX_ENC_CFG_TARGET_BITRATE_OFFSET
);
const _: () = assert!(
    std::mem::offset_of!(VpxEncCfg, rc_buf_optimal_sz) == VPX_ENC_CFG_BUFFER_OPTIMAL_OFFSET
);
const _: () = assert!(
    std::mem::offset_of!(VpxEncCfg, ts_number_layers) == VPX_ENC_CFG_TS_NUMBER_LAYERS_OFFSET
);
const _: () = assert!(
    std::mem::offset_of!(VpxEncCfg, ts_target_bitrate) == VPX_ENC_CFG_TS_TARGET_BITRATE_OFFSET
);

unsafe extern "C" {
    fn vpx_codec_enc_config_set(ctx: *mut VpxCodecCtx, cfg: *const VpxEncCfg) -> c_int;
}

fn libvpx(encoder: &str) -> bool {
    matches!(encoder, "libvpx" | "libvpx-vp9")
}

unsafe fn libvpx_encoder(context: *mut ff::AVCodecContext) -> *mut VpxCodecCtx {
    let private = unsafe { (*context).priv_data }.cast::<VpxEncoderContext>();
    assert!(!private.is_null());
    unsafe { &raw mut (*private).encoder }
}

unsafe fn reconfigure_libvpx(
    context: *mut ff::AVCodecContext,
    change: impl FnOnce(&mut VpxEncCfg),
) -> c_int {
    let encoder = unsafe { libvpx_encoder(context) };
    let current = unsafe { (*encoder).config };
    assert!(!current.is_null());
    let mut config = unsafe { ptr::read(current) };
    change(&mut config);
    unsafe { vpx_codec_enc_config_set(encoder, &raw const config) }
}

fn vp8_temporal_rates_kbps(kbps: u64) -> [u64; VP8_TEMPORAL_RATE_PERCENT.len()] {
    VP8_TEMPORAL_RATE_PERCENT.map(|percent| (kbps * percent / 100).max(1))
}

fn set_vp8_temporal_rates(config: &mut VpxEncCfg, kbps: c_uint) {
    let layers = config.ts_number_layers as usize;
    if layers != VP8_TEMPORAL_RATE_PERCENT.len() {
        return;
    }
    for (slot, rate) in config
        .ts_target_bitrate
        .iter_mut()
        .zip(vp8_temporal_rates_kbps(u64::from(kbps)))
    {
        *slot = c_uint::try_from(rate).unwrap_or(c_uint::MAX);
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
enum TemporalLayers {
    Single,
    Pattern {
        next: usize,
        sent: VecDeque<(i64, u8)>,
    },
}

impl TemporalLayers {
    fn for_encoder(encoder: &str) -> Self {
        match encoder {
            "libvpx" => Self::Pattern {
                next: 0,
                sent: VecDeque::with_capacity(TEMPORAL_PENDING_MAX),
            },
            _ => Self::Single,
        }
    }

    fn sent(&mut self, pts: i64, keyframe: bool) {
        let Self::Pattern { next, sent } = self else {
            return;
        };
        if keyframe {
            *next = 0;
        }
        if sent.len() == TEMPORAL_PENDING_MAX {
            sent.pop_front();
        }
        sent.push_back((pts, VP8_TEMPORAL_LAYER_IDS[*next]));
        *next = (*next + 1) % VP8_TEMPORAL_LAYER_IDS.len();
    }

    fn unit(&mut self, pts: i64, keyframe: bool) -> Option<UnitTemporal> {
        match self {
            Self::Single => None,
            Self::Pattern { sent, .. } => {
                while sent.front().is_some_and(|&(sent_pts, _)| sent_pts < pts) {
                    sent.pop_front();
                }
                let id = match sent.front() {
                    Some(&(sent_pts, id)) if sent_pts == pts => {
                        sent.pop_front();
                        id
                    }
                    _ => 0,
                };
                Some(UnitTemporal {
                    id: if keyframe { 0 } else { id },
                    layers: VP8_TEMPORAL_RATE_PERCENT.len() as u8,
                })
            }
        }
    }
}

fn vp8_max_intra_pct(frame_rate: u32) -> u64 {
    (u64::from(VPX_BUFFER_OPTIMAL_MS) * u64::from(frame_rate) / 20).max(VP8_MAX_INTRA_PCT_MIN)
}

pub fn ensure_initialized() {
    static INIT: Once = Once::new();
    INIT.call_once(|| unsafe { ff::av_log_set_level(ff::AV_LOG_FATAL) });
}

pub fn error_string(code: c_int) -> String {
    let mut buffer = [0 as std::ffi::c_char; 128];
    let status = unsafe { ff::av_strerror(code, buffer.as_mut_ptr(), buffer.len()) };
    if status < 0 {
        return format!("FFmpeg error {code}");
    }
    unsafe { CStr::from_ptr(buffer.as_ptr()) }
        .to_string_lossy()
        .into_owned()
}

pub fn encoder_present(name: &str) -> bool {
    if name == super::svt::NAME {
        return super::svt::abi_supported();
    }
    ensure_initialized();
    let Ok(name) = CString::new(name) else {
        return false;
    };
    !unsafe { ff::avcodec_find_encoder_by_name(name.as_ptr()) }.is_null()
}

pub struct BufferRef(NonNull<ff::AVBufferRef>);

unsafe impl Send for BufferRef {}

unsafe impl Sync for BufferRef {}

impl BufferRef {
    #[cfg(any(target_os = "linux", target_os = "windows"))]
    pub(crate) fn from_raw(raw: *mut ff::AVBufferRef) -> Option<Self> {
        NonNull::new(raw).map(Self)
    }

    pub(crate) fn as_ptr(&self) -> *mut ff::AVBufferRef {
        self.0.as_ptr()
    }

    pub(crate) fn new_ref(&self) -> Option<*mut ff::AVBufferRef> {
        let reference = unsafe { ff::av_buffer_ref(self.0.as_ptr()) };
        (!reference.is_null()).then_some(reference)
    }

    #[cfg(any(target_os = "linux", target_os = "windows"))]
    pub(crate) fn try_clone(&self) -> Option<Self> {
        self.new_ref().and_then(Self::from_raw)
    }
}

impl Drop for BufferRef {
    fn drop(&mut self) {
        let mut raw = self.0.as_ptr();
        unsafe { ff::av_buffer_unref(&mut raw) };
    }
}

pub fn create_device(device_type: ff::AVHWDeviceType) -> Result<BufferRef, String> {
    ensure_initialized();
    let mut device: *mut ff::AVBufferRef = ptr::null_mut();
    let status = unsafe {
        ff::av_hwdevice_ctx_create(&mut device, device_type, ptr::null(), ptr::null_mut(), 0)
    };
    match NonNull::new(device) {
        Some(device) if status >= 0 => Ok(BufferRef(device)),
        Some(device) => {
            drop(BufferRef(device));
            Err(error_string(status))
        }
        None => Err(error_string(status.min(-1))),
    }
}

pub(crate) struct FramesSpec {
    pub format: ff::AVPixelFormat,
    pub sw_format: ff::AVPixelFormat,
    pub width: u32,
    pub height: u32,
    pub pool: c_int,
}

pub(crate) fn create_frames_ctx(
    device: &BufferRef,
    spec: FramesSpec,
    configure: impl FnOnce(*mut ff::AVHWFramesContext),
) -> Result<BufferRef, String> {
    let frames = NonNull::new(unsafe { ff::av_hwframe_ctx_alloc(device.as_ptr()) })
        .map(BufferRef)
        .ok_or_else(|| "av_hwframe_ctx_alloc failed".to_owned())?;
    unsafe {
        let context = (*frames.as_ptr()).data.cast::<ff::AVHWFramesContext>();
        assert!(!context.is_null(), "a frames reference holds its context");
        (*context).format = spec.format;
        (*context).sw_format = spec.sw_format;
        (*context).width = dimension(spec.width);
        (*context).height = dimension(spec.height);
        (*context).initial_pool_size = spec.pool;
        configure(context);
    }
    let status = unsafe { ff::av_hwframe_ctx_init(frames.as_ptr()) };
    if status < 0 {
        return Err(error_string(status));
    }
    Ok(frames)
}

fn create_frames(
    device: &BufferRef,
    format: ff::AVPixelFormat,
    width: u32,
    height: u32,
) -> Result<BufferRef, String> {
    create_frames_ctx(
        device,
        FramesSpec {
            format,
            sw_format: ff::AVPixelFormat::AV_PIX_FMT_NV12,
            width,
            height,
            pool: HW_FRAME_POOL_SIZE,
        },
        |_| {},
    )
}

pub(crate) fn dimension(value: u32) -> c_int {
    c_int::try_from(value).expect("a validated dimension fits c_int")
}

struct Dictionary(*mut ff::AVDictionary);

impl Dictionary {
    fn new() -> Self {
        Self(ptr::null_mut())
    }

    fn set(&mut self, key: &str, value: &str) {
        let key = CString::new(key).expect("option keys have no NUL");
        let value = CString::new(value).expect("option values have no NUL");
        let status = unsafe { ff::av_dict_set(&mut self.0, key.as_ptr(), value.as_ptr(), 0) };
        assert!(status >= 0, "av_dict_set allocates a small option");
    }

    fn first_key(&self) -> Option<String> {
        let entry = unsafe {
            ff::av_dict_get(
                self.0,
                c"".as_ptr(),
                ptr::null(),
                ff::AV_DICT_IGNORE_SUFFIX as c_int,
            )
        };
        if entry.is_null() {
            return None;
        }
        let key = unsafe { CStr::from_ptr((*entry).key) };
        Some(key.to_string_lossy().into_owned())
    }
}

impl Drop for Dictionary {
    fn drop(&mut self) {
        unsafe { ff::av_dict_free(&mut self.0) };
    }
}

pub(crate) struct Frame(NonNull<ff::AVFrame>);

unsafe impl Send for Frame {}

impl Frame {
    pub(crate) fn new() -> Result<Self, String> {
        NonNull::new(unsafe { ff::av_frame_alloc() })
            .map(Self)
            .ok_or_else(|| "av_frame_alloc failed".to_owned())
    }

    fn software(format: ff::AVPixelFormat, width: u32, height: u32) -> Result<Self, String> {
        let frame = Self::new()?;
        unsafe {
            let raw = frame.0.as_ptr();
            (*raw).format = format as c_int;
            (*raw).width = dimension(width);
            (*raw).height = dimension(height);
        }
        let status = unsafe { ff::av_frame_get_buffer(frame.0.as_ptr(), 0) };
        if status < 0 {
            return Err(error_string(status));
        }
        Ok(frame)
    }

    pub(crate) fn as_ptr(&self) -> *mut ff::AVFrame {
        self.0.as_ptr()
    }

    pub(crate) fn clear(&self) {
        unsafe { ff::av_frame_unref(self.0.as_ptr()) };
    }
}

impl Drop for Frame {
    fn drop(&mut self) {
        let mut raw = self.0.as_ptr();
        unsafe { ff::av_frame_free(&mut raw) };
    }
}

struct Packet(NonNull<ff::AVPacket>);

impl Drop for Packet {
    fn drop(&mut self) {
        let mut raw = self.0.as_ptr();
        unsafe { ff::av_packet_free(&mut raw) };
    }
}

struct Scaler {
    context: NonNull<ff::SwsContext>,
    key: (u32, u32, u32, u32, ff::AVPixelFormat),
}

impl Drop for Scaler {
    fn drop(&mut self) {
        unsafe { ff::sws_freeContext(self.context.as_ptr()) };
    }
}

pub(crate) struct HostFrame {
    frame: Frame,
    scaler: Option<Scaler>,
    format: ff::AVPixelFormat,
    width: u32,
    height: u32,
}

impl HostFrame {
    fn unallocated() -> Result<Self, String> {
        Ok(Self {
            frame: Frame::new()?,
            scaler: None,
            format: ff::AVPixelFormat::AV_PIX_FMT_NV12,
            width: 0,
            height: 0,
        })
    }

    pub(crate) fn new(format: ff::AVPixelFormat, width: u32, height: u32) -> Result<Self, String> {
        Ok(Self {
            frame: Frame::software(format, width, height)?,
            scaler: None,
            format,
            width,
            height,
        })
    }

    pub(crate) fn as_ptr(&self) -> *mut ff::AVFrame {
        self.frame.as_ptr()
    }

    pub(crate) fn format(&self) -> ff::AVPixelFormat {
        self.format
    }

    pub(crate) fn fill(
        &mut self,
        name: &'static str,
        source: &Nv12Frame<'_>,
    ) -> Result<(), EncodeError> {
        source.validate()?;
        assert!(
            self.width > 0 && self.height > 0,
            "a host frame is allocated before it is filled"
        );
        let target = self.frame.as_ptr();
        let status = unsafe { ff::av_frame_make_writable(target) };
        if status < 0 {
            return Err(EncodeError::Encode {
                name,
                reason: error_string(status),
            });
        }
        let (width, height) = (self.width, self.height);
        let same_size = source.width == width && source.height == height;
        if same_size && self.format == ff::AVPixelFormat::AV_PIX_FMT_NV12 {
            unsafe {
                copy_plane(
                    target,
                    0,
                    source.y,
                    source.y_stride,
                    width as usize,
                    height as usize,
                );
                copy_plane(
                    target,
                    1,
                    source.uv,
                    source.uv_stride,
                    width as usize,
                    height as usize / 2,
                );
            }
            return Ok(());
        }
        let key = (source.width, source.height, width, height, self.format);
        if self.scaler.as_ref().is_none_or(|scaler| scaler.key != key) {
            self.scaler = None;
            let context = unsafe {
                ff::sws_getContext(
                    dimension(source.width),
                    dimension(source.height),
                    ff::AVPixelFormat::AV_PIX_FMT_NV12,
                    dimension(width),
                    dimension(height),
                    self.format,
                    ff::SwsFlags::SWS_BICUBIC as c_int,
                    ptr::null_mut(),
                    ptr::null_mut(),
                    ptr::null(),
                )
            };
            let context = NonNull::new(context).ok_or(EncodeError::Input)?;
            self.scaler = Some(Scaler { context, key });
        }
        let scaler = self.scaler.as_ref().expect("the scaler was just prepared");
        let planes: [*const u8; 4] = [
            source.y.as_ptr(),
            source.uv.as_ptr(),
            ptr::null(),
            ptr::null(),
        ];
        let strides: [c_int; 4] = [
            c_int::try_from(source.y_stride).map_err(|_| EncodeError::Input)?,
            c_int::try_from(source.uv_stride).map_err(|_| EncodeError::Input)?,
            0,
            0,
        ];
        let rows = unsafe {
            ff::sws_scale(
                scaler.context.as_ptr(),
                planes.as_ptr(),
                strides.as_ptr(),
                0,
                dimension(source.height),
                (*target).data.as_ptr().cast(),
                (*target).linesize.as_ptr(),
            )
        };
        if rows != dimension(height) {
            return Err(EncodeError::Input);
        }
        Ok(())
    }
}

enum Upload {
    None,
    Frames { frames: BufferRef, target: Frame },
}

pub const fn holds_inputs_until_output(backend: Backend) -> bool {
    matches!(backend, Backend::MediaFoundation)
}

#[derive(Debug)]
pub struct InputHold<T> {
    held: VecDeque<(i64, T)>,
    capacity: usize,
}

impl<T> InputHold<T> {
    pub fn new(capacity: usize) -> Self {
        assert!(capacity > 0);
        Self {
            held: VecDeque::with_capacity(capacity),
            capacity,
        }
    }

    pub fn len(&self) -> usize {
        self.held.len()
    }

    pub fn is_empty(&self) -> bool {
        self.held.is_empty()
    }

    pub fn is_full(&self) -> bool {
        self.held.len() == self.capacity
    }

    pub fn hold(&mut self, pts: i64, input: T) {
        assert!(!self.is_full(), "a held input needs a free pool slot");
        assert!(
            self.held.back().is_none_or(|(last, _)| *last < pts),
            "held inputs keep presentation order"
        );
        self.held.push_back((pts, input));
    }

    pub fn release_through(&mut self, packet_pts: Option<i64>, mut release: impl FnMut(T)) {
        match packet_pts {
            Some(pts) => {
                while self.held.front().is_some_and(|(held, _)| *held <= pts) {
                    let (_, input) = self.held.pop_front().expect("the front was just seen");
                    release(input);
                }
            }
            None => {
                if let Some((_, input)) = self.held.pop_front() {
                    release(input);
                }
            }
        }
    }
}

struct HeldInputs {
    hold: InputHold<Frame>,
    spare: Vec<Frame>,
}

impl HeldInputs {
    fn new(capacity: usize) -> Result<Self, String> {
        let spare = (0..capacity)
            .map(|_| Frame::new())
            .collect::<Result<Vec<_>, _>>()?;
        Ok(Self {
            hold: InputHold::new(capacity),
            spare,
        })
    }

    fn reference(&mut self, frame: *const ff::AVFrame) -> Result<Frame, c_int> {
        let held = self.spare.pop().ok_or(ff::AVERROR(ff::ENOSPC))?;
        let status = unsafe { ff::av_frame_ref(held.as_ptr(), frame) };
        if status < 0 {
            self.spare.push(held);
            return Err(status);
        }
        Ok(held)
    }

    fn keep(&mut self, held: Frame) {
        let pts = unsafe { (*held.as_ptr()).pts };
        self.hold.hold(pts, held);
    }

    fn give_back(&mut self, held: Frame) {
        held.clear();
        self.spare.push(held);
    }

    fn release_through(&mut self, packet_pts: Option<i64>) {
        let spare = &mut self.spare;
        self.hold.release_through(packet_pts, |held| {
            held.clear();
            spare.push(held);
        });
    }
}

#[cfg(any(target_os = "linux", target_os = "windows"))]
pub struct GpuOpen<T> {
    pub import: T,
    pub device: BufferRef,
    pub frames: BufferRef,
    pub format: ff::AVPixelFormat,
}

#[cfg(any(target_os = "linux", target_os = "windows"))]
enum GpuImport {
    #[cfg(target_os = "windows")]
    D3d11(super::d3d11::D3d11Import),
    #[cfg(target_os = "linux")]
    Vaapi(super::vaapi::VaapiImport),
    #[cfg(target_os = "linux")]
    Cuda(super::cuda::CudaImport),
}

pub(crate) unsafe fn stamp_frame(
    frame: *mut ff::AVFrame,
    pts: i64,
    keyframe: bool,
    color: ColorMetadata,
) {
    let (range, space, primaries, transfer) = color_fields(color);
    unsafe {
        (*frame).pts = pts;
        (*frame).color_range = range;
        (*frame).colorspace = space;
        (*frame).color_primaries = primaries;
        (*frame).color_trc = transfer;
        if keyframe {
            (*frame).pict_type = ff::AVPictureType::AV_PICTURE_TYPE_I;
            (*frame).flags |= ff::AV_FRAME_FLAG_KEY as c_int;
        } else {
            (*frame).pict_type = ff::AVPictureType::AV_PICTURE_TYPE_NONE;
            (*frame).flags &= !(ff::AV_FRAME_FLAG_KEY as c_int);
        }
    }
}

pub fn color_fields(
    color: ColorMetadata,
) -> (
    ff::AVColorRange,
    ff::AVColorSpace,
    ff::AVColorPrimaries,
    ff::AVColorTransferCharacteristic,
) {
    let range = match color.range {
        ColorRange::Limited => ff::AVColorRange::AVCOL_RANGE_MPEG,
        ColorRange::Full => ff::AVColorRange::AVCOL_RANGE_JPEG,
    };
    let space = match color.matrix {
        ColorMatrix::Bt709 => ff::AVColorSpace::AVCOL_SPC_BT709,
        ColorMatrix::Bt601 => ff::AVColorSpace::AVCOL_SPC_SMPTE170M,
        ColorMatrix::Bt2020Ncl => ff::AVColorSpace::AVCOL_SPC_BT2020_NCL,
    };
    let primaries = match color.primaries {
        ColorPrimaries::Bt709 => ff::AVColorPrimaries::AVCOL_PRI_BT709,
        ColorPrimaries::Bt601 => ff::AVColorPrimaries::AVCOL_PRI_SMPTE170M,
        ColorPrimaries::Bt2020 => ff::AVColorPrimaries::AVCOL_PRI_BT2020,
    };
    let transfer = match color.transfer {
        ColorTransfer::Bt709 => ff::AVColorTransferCharacteristic::AVCOL_TRC_BT709,
        ColorTransfer::Srgb => ff::AVColorTransferCharacteristic::AVCOL_TRC_IEC61966_2_1,
        ColorTransfer::Pq => ff::AVColorTransferCharacteristic::AVCOL_TRC_SMPTE2084,
        ColorTransfer::Hlg => ff::AVColorTransferCharacteristic::AVCOL_TRC_ARIB_STD_B67,
    };
    (range, space, primaries, transfer)
}

pub fn vbv_buffer_bits(bitrate_bps: u32) -> c_int {
    let bits = u64::from(bitrate_bps) * RTC_VBV_BUFFER_MS / 1_000;
    c_int::try_from(bits.max(1_000)).unwrap_or(c_int::MAX)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RateChange {
    Context,
    Libvpx,
    Amf,
    MediaFoundation,
    Reopen,
}

pub fn rate_change(encoder: &str) -> RateChange {
    if libvpx(encoder) {
        RateChange::Libvpx
    } else if encoder == "libx264" || encoder.ends_with("_nvenc") || encoder.ends_with("_qsv") {
        RateChange::Context
    } else if encoder.ends_with("_amf") {
        RateChange::Amf
    } else if encoder.ends_with("_mf") {
        RateChange::MediaFoundation
    } else {
        RateChange::Reopen
    }
}

pub const PRIVATE_LAYOUT_AVCODEC_VERSION: c_uint = (63 << 16) | (1 << 8) | 102;

#[cfg(target_os = "windows")]
unsafe fn pinned_private<T>(context: *const ff::AVCodecContext) -> Option<*const T> {
    if unsafe { ff::avcodec_version() } != PRIVATE_LAYOUT_AVCODEC_VERSION {
        return None;
    }
    let codec = unsafe { (*context).codec };
    let private = unsafe { (*context).priv_data };
    if codec.is_null() || private.is_null() {
        return None;
    }
    let class = unsafe { *private.cast::<*const ff::AVClass>() };
    (class == unsafe { (*codec).priv_class }).then_some(private.cast::<T>())
}

#[cfg(target_os = "windows")]
#[repr(C)]
struct AmfEncoderPrefix {
    _class: *const ff::AVClass,
    _device: *mut ff::AVBufferRef,
    encoder: *mut super::amf::AmfComponent,
}

pub fn encoder_options(encoder: &str, settings: &EncodeSettings) -> Vec<(&'static str, String)> {
    let kbit = (settings.bitrate_bps / 1_000).max(1);
    let buffer_kbit = (u64::from(kbit) * RTC_VBV_BUFFER_MS / 1_000).max(1);
    let wide = settings.width.max(settings.height) > UHD_WIDTH;
    let preset = software_preset(
        encoder,
        settings.width,
        settings.height,
        settings.frame_rate,
    );
    let mut options = Vec::new();
    match (encoder, preset) {
        ("libx264", Some(SoftwarePreset::X264(preset))) => {
            options.push(("preset", preset.to_owned()));
            options.push(("tune", "zerolatency".to_owned()));
            options.push(("forced-idr", "1".to_owned()));
            options.push((
                "x264-params",
                format!(
                    "keyint=infinite:scenecut=0:open-gop=0:repeat-headers=1:aq-mode=1:aq-strength={X264_AQ_STRENGTH}:vbv-maxrate={kbit}:vbv-bufsize={buffer_kbit}"
                ),
            ));
        }
        ("libvpx" | "libvpx-vp9", Some(SoftwarePreset::Vpx(cpu_used))) => {
            options.push(("deadline", "realtime".to_owned()));
            options.push(("speed", cpu_used.to_string()));
            options.push(("lag-in-frames", "0".to_owned()));
            options.push(("error-resilient", "1".to_owned()));
            if encoder == "libvpx-vp9" {
                options.push(("row-mt", "1".to_owned()));
                options.push(("tune-content", "screen".to_owned()));
                let tiles = if wide {
                    VPX_TILE_COLUMNS_LOG2_UHD
                } else {
                    VPX_TILE_COLUMNS_LOG2_HD
                };
                options.push(("tile-columns", tiles.to_owned()));
            } else {
                options.push(("drop-threshold", VPX_DROP_FRAME_THRESHOLD.to_owned()));
                options.push(("screen-content-mode", VP8_SCREEN_CONTENT_MODE.to_owned()));
                options.push(("static-thresh", VP8_SCREEN_STATIC_THRESHOLD.to_owned()));
                options.push(("undershoot-pct", VP8_UNDERSHOOT_PCT.to_owned()));
                options.push(("overshoot-pct", VP8_OVERSHOOT_PCT.to_owned()));
                options.push((
                    "max-intra-rate",
                    vp8_max_intra_pct(settings.frame_rate).to_string(),
                ));
                let [base, top] = vp8_temporal_rates_kbps(u64::from(kbit));
                options.push((
                    "ts-parameters",
                    format!(
                        "ts_number_layers={}:ts_target_bitrate={base},{top}:ts_layering_mode={VP8_TEMPORAL_LAYERING_MODE}",
                        VP8_TEMPORAL_RATE_PERCENT.len()
                    ),
                ));
            }
        }
        (name, _) if name.ends_with("_nvenc") => {
            let preset = if wide && settings.frame_rate > 60 {
                NVENC_PRESET_FAST
            } else {
                NVENC_PRESET_BALANCED
            };
            options.push(("preset", preset.to_owned()));
            options.push(("tune", "ull".to_owned()));
            options.push(("rc", "cbr".to_owned()));
            options.push(("zerolatency", "1".to_owned()));
            options.push(("delay", "0".to_owned()));
            options.push(("forced-idr", "1".to_owned()));
            options.push(("rc-lookahead", "0".to_owned()));
        }
        (name, _) if name.ends_with("_qsv") => {
            options.push(("preset", "veryfast".to_owned()));
            options.push(("async_depth", "1".to_owned()));
            options.push(("forced_idr", "1".to_owned()));
            if name != "vp9_qsv" {
                options.push(("low_delay_brc", "1".to_owned()));
            }
        }
        (name, _) if name.ends_with("_amf") => {
            options.push(("usage", "ultralowlatency".to_owned()));
            options.push(("quality", "speed".to_owned()));
            options.push(("rc", "cbr".to_owned()));
            let latency = if name == "av1_amf" {
                "lowest_latency"
            } else {
                "1"
            };
            options.push(("latency", latency.to_owned()));
            options.push(("async_depth", "1".to_owned()));
            options.push(("forced_idr", "1".to_owned()));
        }
        (name, _) if name.ends_with("_mf") => {
            options.push(("rate_control", "cbr".to_owned()));
            options.push(("scenario", "display_remoting".to_owned()));
            options.push(("hw_encoding", "1".to_owned()));
        }
        (name, _) if name.ends_with("_vaapi") || name.ends_with("_d3d12va") => {
            options.push(("rc_mode", "CBR".to_owned()));
            options.push(("async_depth", "1".to_owned()));
        }
        _ => {}
    }
    options
}

fn supported_formats(
    context: *const ff::AVCodecContext,
    codec: *const ff::AVCodec,
) -> Vec<ff::AVPixelFormat> {
    let mut configs: *const c_void = ptr::null();
    let mut count: c_int = 0;
    let status = unsafe {
        ff::avcodec_get_supported_config(
            context,
            codec,
            ff::AVCodecConfig::AV_CODEC_CONFIG_PIX_FORMAT,
            0,
            &mut configs,
            &mut count,
        )
    };
    if status < 0 || configs.is_null() || count <= 0 {
        return Vec::new();
    }
    let count = usize::try_from(count).expect("a positive count fits usize");
    unsafe { std::slice::from_raw_parts(configs.cast::<ff::AVPixelFormat>(), count) }.to_vec()
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InputFormat {
    Nv12,
    Yuv420p,
    Hardware(ff::AVPixelFormat),
}

pub fn choose_input_format(
    supported: &[ff::AVPixelFormat],
    backend: Backend,
) -> Option<InputFormat> {
    if supported.is_empty() || supported.contains(&ff::AVPixelFormat::AV_PIX_FMT_NV12) {
        return Some(InputFormat::Nv12);
    }
    if supported.contains(&ff::AVPixelFormat::AV_PIX_FMT_YUV420P) {
        return Some(InputFormat::Yuv420p);
    }
    let hardware = backend.hw_pixel_format()?;
    supported
        .contains(&hardware)
        .then_some(InputFormat::Hardware(hardware))
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct ReopenGate {
    opened_at_us: Option<u64>,
}

impl ReopenGate {
    pub fn opened_at(now_us: u64) -> Self {
        Self {
            opened_at_us: Some(now_us),
        }
    }

    pub fn due(&mut self, now_us: u64) -> bool {
        let opened = *self.opened_at_us.get_or_insert(now_us);
        now_us.saturating_sub(opened) >= ENCODER_REOPEN_INTERVAL_MIN_US
    }
}

pub struct FfmpegEncoder {
    context: NonNull<ff::AVCodecContext>,
    host: HostFrame,
    upload: Upload,
    packet: Packet,
    device: Option<BufferRef>,
    name: &'static str,
    backend: Backend,
    settings: EncodeSettings,
    reopen_gate: ReopenGate,
    force_keyframe: bool,
    source: GpuFrameSource,
    held: Option<HeldInputs>,
    gpu_fallback: Option<String>,
    dropped: u64,
    temporal: TemporalLayers,
    #[cfg(any(target_os = "linux", target_os = "windows"))]
    gpu: Option<GpuImport>,
}

unsafe impl Send for FfmpegEncoder {}

impl Drop for FfmpegEncoder {
    fn drop(&mut self) {
        let mut raw = self.context.as_ptr();
        unsafe { ff::avcodec_free_context(&mut raw) };
    }
}

impl FfmpegEncoder {
    pub fn open(
        name: &'static str,
        backend: Backend,
        settings: EncodeSettings,
    ) -> Result<Self, EncodeError> {
        Self::open_with(name, backend, settings, GpuFrameSource::Host)
    }

    #[must_use]
    pub fn with_gpu_refusal(mut self, refusal: Option<EncodeError>) -> Self {
        self.gpu_fallback = refusal.map(|error| format!("the GPU input open failed: {error}"));
        self
    }

    #[cfg(any(target_os = "linux", target_os = "windows"))]
    pub fn open_gpu(
        name: &'static str,
        backend: Backend,
        settings: EncodeSettings,
        source: GpuFrameSource,
    ) -> Result<Self, EncodeError> {
        if source == GpuFrameSource::Host {
            return Err(EncodeError::Open {
                name,
                reason: "a GPU input encoder needs a GPU frame source".to_owned(),
            });
        }
        Self::open_with(name, backend, settings, source.encoder_key())
    }

    fn open_with(
        name: &'static str,
        backend: Backend,
        settings: EncodeSettings,
        source: GpuFrameSource,
    ) -> Result<Self, EncodeError> {
        ensure_initialized();
        settings.validate()?;
        let failed = |reason: String| EncodeError::Open { name, reason };
        if name == super::svt::NAME {
            return Err(failed(
                "SVT-AV1 opens through its own binding for live rate changes".to_owned(),
            ));
        }
        let c_name = CString::new(name).map_err(|_| failed("invalid encoder name".to_owned()))?;
        let codec = unsafe { ff::avcodec_find_encoder_by_name(c_name.as_ptr()) };
        if codec.is_null() {
            return Err(failed("the encoder is not in this FFmpeg build".to_owned()));
        }
        let context = NonNull::new(unsafe { ff::avcodec_alloc_context3(codec) })
            .ok_or_else(|| failed("avcodec_alloc_context3 failed".to_owned()))?;
        let packet = Packet(
            NonNull::new(unsafe { ff::av_packet_alloc() })
                .ok_or_else(|| failed("av_packet_alloc failed".to_owned()))?,
        );
        let mut encoder = Self {
            context,
            host: HostFrame::unallocated().map_err(&failed)?,
            upload: Upload::None,
            packet,
            device: None,
            name,
            backend,
            settings,
            reopen_gate: ReopenGate::default(),
            force_keyframe: true,
            source,
            held: None,
            gpu_fallback: None,
            dropped: 0,
            temporal: TemporalLayers::for_encoder(name),
            #[cfg(any(target_os = "linux", target_os = "windows"))]
            gpu: None,
        };
        let supported = supported_formats(context.as_ptr(), codec);
        let input = if source == GpuFrameSource::Host {
            let input = choose_input_format(&supported, backend).ok_or_else(|| {
                failed("the encoder takes no NV12, I420 or upload format".to_owned())
            })?;
            encoder.prepare_input(input).map_err(&failed)?;
            input
        } else {
            encoder.prepare_gpu(source, &supported).map_err(&failed)?
        };
        encoder.configure(input);
        encoder.held = encoder.input_hold().map_err(&failed)?;
        let mut options = Dictionary::new();
        for (key, value) in encoder_options(name, &settings) {
            options.set(key, &value);
        }
        let status = unsafe { ff::avcodec_open2(context.as_ptr(), codec, &mut options.0) };
        if status < 0 {
            return Err(failed(error_string(status)));
        }
        if let Some(key) = options.first_key() {
            return Err(failed(format!("the encoder has no option {key}")));
        }
        if name == "libvpx" {
            let status = unsafe {
                reconfigure_libvpx(context.as_ptr(), |config| {
                    config.rc_buf_sz = VPX_BUFFER_MS;
                    config.rc_buf_initial_sz = VPX_BUFFER_INITIAL_MS;
                    config.rc_buf_optimal_sz = VPX_BUFFER_OPTIMAL_MS;
                })
            };
            if status != 0 {
                return Err(failed(format!(
                    "libvpx refused the rate control buffer ({status})"
                )));
            }
        }
        Ok(encoder)
    }

    fn input_hold(&self) -> Result<Option<HeldInputs>, String> {
        let Upload::Frames { frames, .. } = &self.upload else {
            return Ok(None);
        };
        if !holds_inputs_until_output(self.backend) {
            return Ok(None);
        }
        let pool =
            unsafe { (*(*frames.as_ptr()).data.cast::<ff::AVHWFramesContext>()).initial_pool_size };
        let capacity = usize::try_from(pool)
            .ok()
            .filter(|capacity| *capacity > 0)
            .ok_or("held encoder inputs need a fixed frame pool")?;
        HeldInputs::new(capacity).map(Some)
    }

    fn ensure_hold_room(&self) -> Result<(), EncodeError> {
        match &self.held {
            Some(held) if held.hold.is_full() => Err(EncodeError::Encode {
                name: self.name,
                reason: format!(
                    "the encoder still reads all {} pooled inputs and returns no output",
                    held.hold.len()
                ),
            }),
            _ => Ok(()),
        }
    }

    fn prepare_input(&mut self, input: InputFormat) -> Result<(), String> {
        let EncodeSettings { width, height, .. } = self.settings;
        let software_format = match input {
            InputFormat::Nv12 => ff::AVPixelFormat::AV_PIX_FMT_NV12,
            InputFormat::Yuv420p => ff::AVPixelFormat::AV_PIX_FMT_YUV420P,
            InputFormat::Hardware(format) => {
                let device_type = self
                    .backend
                    .device_type()
                    .ok_or_else(|| "the backend has no FFmpeg device".to_owned())?;
                let device = create_device(device_type)?;
                let frames = create_frames(&device, format, width, height)?;
                self.upload = Upload::Frames {
                    frames,
                    target: Frame::new()?,
                };
                self.device = Some(device);
                ff::AVPixelFormat::AV_PIX_FMT_NV12
            }
        };
        self.host = HostFrame::new(software_format, width, height)?;
        Ok(())
    }

    #[cfg(not(any(target_os = "linux", target_os = "windows")))]
    fn prepare_gpu(
        &mut self,
        _source: GpuFrameSource,
        _supported: &[ff::AVPixelFormat],
    ) -> Result<InputFormat, String> {
        Err("this platform encodes GPU frames through VideoToolbox".to_owned())
    }

    #[cfg(any(target_os = "linux", target_os = "windows"))]
    fn prepare_gpu(
        &mut self,
        source: GpuFrameSource,
        supported: &[ff::AVPixelFormat],
    ) -> Result<InputFormat, String> {
        let (import, device, frames, format) = self.open_import(source)?;
        if !supported.is_empty() && !supported.contains(&format) {
            return Err(format!("the encoder does not take {format:?} frames"));
        }
        let EncodeSettings { width, height, .. } = self.settings;
        self.host = HostFrame::new(ff::AVPixelFormat::AV_PIX_FMT_NV12, width, height)?;
        self.upload = Upload::Frames {
            frames,
            target: Frame::new()?,
        };
        self.device = Some(device);
        self.gpu = Some(import);
        Ok(InputFormat::Hardware(format))
    }

    #[cfg(target_os = "windows")]
    fn open_import(
        &self,
        source: GpuFrameSource,
    ) -> Result<(GpuImport, BufferRef, BufferRef, ff::AVPixelFormat), String> {
        let GpuFrameSource::D3d11 {
            adapter_luid,
            format,
        } = source
        else {
            return Err("Windows encoders import D3D11 textures only".to_owned());
        };
        let open = super::d3d11::D3d11Import::open(
            self.name,
            self.backend,
            self.settings,
            adapter_luid,
            format,
        )?;
        Ok((
            GpuImport::D3d11(open.import),
            open.device,
            open.frames,
            open.format,
        ))
    }

    #[cfg(target_os = "linux")]
    fn open_import(
        &self,
        source: GpuFrameSource,
    ) -> Result<(GpuImport, BufferRef, BufferRef, ff::AVPixelFormat), String> {
        let GpuFrameSource::Dmabuf { format, .. } = source else {
            return Err("Linux encoders import DMA-BUF frames only".to_owned());
        };
        match self.backend {
            Backend::Vaapi => {
                let open = super::vaapi::VaapiImport::open(self.name, self.settings)?;
                Ok((
                    GpuImport::Vaapi(open.import),
                    open.device,
                    open.frames,
                    open.format,
                ))
            }
            Backend::Nvenc => {
                let open = super::cuda::CudaImport::open(self.name, self.settings, format)?;
                Ok((
                    GpuImport::Cuda(open.import),
                    open.device,
                    open.frames,
                    open.format,
                ))
            }
            other => Err(format!("{} does not import DMA-BUF frames", other.as_str())),
        }
    }

    #[cfg(target_os = "windows")]
    fn encode_d3d11(
        &mut self,
        frame: &super::d3d11::D3d11Frame<'_>,
        pts: i64,
        keyframe: bool,
        out: &mut Vec<EncodedUnit>,
    ) -> Result<(), EncodeError> {
        self.ensure_hold_room()?;
        let Some(GpuImport::D3d11(import)) = self.gpu.as_mut() else {
            return Err(EncodeError::HostMemoryRequired {
                reason: "the encoder holds no D3D11 import".to_owned(),
            });
        };
        let prepared = match import.prepare(frame) {
            Ok(prepared) => prepared,
            Err(EncodeError::HostMemoryRequired { reason }) => {
                self.gpu = None;
                self.source = GpuFrameSource::Host;
                self.gpu_fallback = Some(format!("the D3D11 input was dropped: {reason}"));
                return Err(EncodeError::HostMemoryRequired { reason });
            }
            Err(error) => {
                self.finish_gpu();
                return Err(error);
            }
        };
        self.send_gpu(prepared, pts, keyframe, out)
    }

    #[cfg(target_os = "linux")]
    fn encode_dmabuf(
        &mut self,
        frame: &super::drm::DmabufInput<'_>,
        pts: i64,
        keyframe: bool,
        out: &mut Vec<EncodedUnit>,
    ) -> Result<(), EncodeError> {
        let prepared = match self.gpu.as_mut() {
            Some(GpuImport::Vaapi(import)) => import.prepare(frame),
            Some(GpuImport::Cuda(import)) => import.prepare(frame),
            None => Err(EncodeError::HostMemoryRequired {
                reason: "the encoder holds no DMA-BUF import".to_owned(),
            }),
        };
        match prepared {
            Ok(prepared) => self.send_gpu(prepared, pts, keyframe, out),
            Err(error) => {
                self.finish_gpu();
                Err(error)
            }
        }
    }

    #[cfg(any(target_os = "linux", target_os = "windows"))]
    fn send_gpu(
        &mut self,
        prepared: *mut ff::AVFrame,
        pts: i64,
        keyframe: bool,
        out: &mut Vec<EncodedUnit>,
    ) -> Result<(), EncodeError> {
        assert!(!prepared.is_null(), "a GPU import prepares a frame");
        unsafe { stamp_frame(prepared, pts, keyframe, self.settings.color) };
        let sent = self.send(prepared, out);
        self.finish_gpu();
        sent
    }

    #[cfg(any(target_os = "linux", target_os = "windows"))]
    fn finish_gpu(&mut self) {
        match self.gpu.as_mut() {
            #[cfg(target_os = "windows")]
            Some(GpuImport::D3d11(import)) => import.finish(),
            #[cfg(target_os = "linux")]
            Some(GpuImport::Vaapi(import)) => import.finish(),
            #[cfg(target_os = "linux")]
            Some(GpuImport::Cuda(import)) => import.finish(),
            None => {}
        }
    }

    fn encode_host(
        &mut self,
        source: &Nv12Frame<'_>,
        pts: i64,
        keyframe: bool,
        out: &mut Vec<EncodedUnit>,
    ) -> Result<(), EncodeError> {
        self.host.fill(self.name, source)?;
        let frame = self.host.as_ptr();
        unsafe { stamp_frame(frame, pts, keyframe, self.settings.color) };
        let send = match &self.upload {
            Upload::None => frame,
            Upload::Frames { frames, target } => {
                self.ensure_hold_room()?;
                let target = target.as_ptr();
                unsafe { ff::av_frame_unref(target) };
                let status = unsafe { ff::av_hwframe_get_buffer(frames.as_ptr(), target, 0) };
                if status < 0 {
                    return Err(self.encode_error(status));
                }
                let status = unsafe { ff::av_hwframe_transfer_data(target, frame, 0) };
                if status < 0 {
                    return Err(self.encode_error(status));
                }
                let status = unsafe { ff::av_frame_copy_props(target, frame) };
                if status < 0 {
                    return Err(self.encode_error(status));
                }
                target
            }
        };
        let sent = self.send(send, out);
        if let Upload::Frames { target, .. } = &self.upload {
            unsafe { ff::av_frame_unref(target.as_ptr()) };
        }
        sent
    }

    fn configure(&mut self, input: InputFormat) {
        let settings = self.settings;
        let (range, space, primaries, transfer) = color_fields(settings.color);
        let bitrate = i64::from(settings.bitrate_bps);
        let raw = self.context.as_ptr();
        unsafe {
            (*raw).width = dimension(settings.width);
            (*raw).height = dimension(settings.height);
            (*raw).pix_fmt = match input {
                InputFormat::Hardware(format) => format,
                InputFormat::Nv12 | InputFormat::Yuv420p => self.host.format(),
            };
            (*raw).time_base = ff::AVRational {
                num: 1,
                den: ENCODER_TIME_BASE_HZ,
            };
            (*raw).framerate = ff::AVRational {
                num: c_int::try_from(settings.frame_rate).expect("a frame rate fits c_int"),
                den: 1,
            };
            (*raw).gop_size = c_int::MAX;
            (*raw).max_b_frames = 0;
            (*raw).bit_rate = bitrate;
            (*raw).rc_max_rate = bitrate;
            (*raw).rc_buffer_size = vbv_buffer_bits(settings.bitrate_bps);
            (*raw).color_range = range;
            (*raw).colorspace = space;
            (*raw).color_primaries = primaries;
            (*raw).color_trc = transfer;
            (*raw).thread_count = 0;
            if settings.codec != VideoRtpCodec::Av1 {
                (*raw).flags |=
                    (ff::AV_CODEC_FLAG_LOW_DELAY | ff::AV_CODEC_FLAG_CLOSED_GOP) as c_int;
            } else if self.backend == Backend::Amf {
                (*raw).flags |= ff::AV_CODEC_FLAG_LOW_DELAY as c_int;
            }
            if libvpx(self.name) {
                (*raw).rc_min_rate = bitrate;
                (*raw).qmin = VPX_QUANTIZER_MIN;
                (*raw).qmax = if self.name == "libvpx" {
                    VP8_QUANTIZER_MAX
                } else {
                    VP9_QUANTIZER_MAX
                };
            }
            if let (Upload::Frames { frames, .. }, Some(device)) = (&self.upload, &self.device) {
                (*raw).hw_device_ctx = device.new_ref().unwrap_or(ptr::null_mut());
                (*raw).hw_frames_ctx = frames.new_ref().unwrap_or(ptr::null_mut());
            }
        }
    }

    fn set_libvpx_rate(&mut self, bitrate_bps: u32) -> Result<(), EncodeError> {
        let kbps = c_uint::try_from((bitrate_bps / 1_000).max(1)).unwrap_or(c_uint::MAX);
        let status = unsafe {
            reconfigure_libvpx(self.context.as_ptr(), |config| {
                config.rc_target_bitrate = kbps;
                set_vp8_temporal_rates(config, kbps);
            })
        };
        if status != 0 {
            return Err(EncodeError::Encode {
                name: self.name,
                reason: format!("libvpx refused the rate change ({status})"),
            });
        }
        Ok(())
    }

    #[cfg(target_os = "windows")]
    fn set_amf_rate(&mut self, bitrate_bps: u32) -> bool {
        let Some(private) = (unsafe { pinned_private::<AmfEncoderPrefix>(self.context.as_ptr()) })
        else {
            return false;
        };
        let Some(component) = NonNull::new(unsafe { (*private).encoder }) else {
            return false;
        };
        let vbv = i64::from(vbv_buffer_bits(bitrate_bps));
        unsafe { super::amf::set_rate(component, self.settings.codec, bitrate_bps, vbv) }.is_ok()
    }

    #[cfg(not(target_os = "windows"))]
    fn set_amf_rate(&mut self, _bitrate_bps: u32) -> bool {
        false
    }

    #[cfg(target_os = "windows")]
    fn set_mf_rate(&mut self, bitrate_bps: u32) -> bool {
        let Some(private) =
            (unsafe { pinned_private::<super::mf::MfContextPrefix>(self.context.as_ptr()) })
        else {
            return false;
        };
        let vbv = u32::try_from(vbv_buffer_bits(bitrate_bps)).unwrap_or(u32::MAX);
        unsafe { super::mf::set_rate(&(*private).codec_api, bitrate_bps, vbv) }
    }

    #[cfg(not(target_os = "windows"))]
    fn set_mf_rate(&mut self, _bitrate_bps: u32) -> bool {
        false
    }

    fn encode_error(&self, status: c_int) -> EncodeError {
        EncodeError::Encode {
            name: self.name,
            reason: error_string(status),
        }
    }

    fn reopen(&mut self, bitrate_bps: u32, now_us: u64) -> Result<(), EncodeError> {
        let settings = EncodeSettings {
            bitrate_bps,
            ..self.settings
        };
        let mut reopened = Self::open_with(self.name, self.backend, settings, self.source)?;
        reopened.reopen_gate = ReopenGate::opened_at(now_us);
        *self = reopened;
        Ok(())
    }

    fn send(
        &mut self,
        frame: *const ff::AVFrame,
        out: &mut Vec<EncodedUnit>,
    ) -> Result<(), EncodeError> {
        let context = self.context.as_ptr();
        let held = match self.held.as_mut().map(|held| held.reference(frame)) {
            Some(Ok(held)) => Some(held),
            Some(Err(status)) => return Err(self.encode_error(status)),
            None => None,
        };
        let mut status = unsafe { ff::avcodec_send_frame(context, frame) };
        if status == ff::AVERROR(ff::EAGAIN) {
            if let Err(error) = self.receive(out) {
                self.give_back(held);
                return Err(error);
            }
            status = unsafe { ff::avcodec_send_frame(context, frame) };
        }
        if status < 0 {
            self.give_back(held);
            return Err(self.encode_error(status));
        }
        if let (Some(hold), Some(held)) = (self.held.as_mut(), held) {
            hold.keep(held);
        }
        let (pts, keyframe) = unsafe {
            (
                (*frame).pts,
                (*frame).pict_type == ff::AVPictureType::AV_PICTURE_TYPE_I,
            )
        };
        self.temporal.sent(pts, keyframe);
        let before = out.len();
        self.receive(out)?;
        if libvpx(self.name) && out.len() == before {
            self.dropped += 1;
        }
        if self.backend != Backend::Amf || out.len() > before {
            return Ok(());
        }
        let budget = Duration::from_micros(1_000_000 / u64::from(self.settings.frame_rate));
        poll_for_output(budget, AMF_RECEIVE_POLL_INTERVAL, || {
            self.receive(out)?;
            Ok(out.len() > before)
        })
        .map(|_| ())
    }

    fn give_back(&mut self, held: Option<Frame>) {
        if let (Some(hold), Some(held)) = (self.held.as_mut(), held) {
            hold.give_back(held);
        }
    }

    fn receive(&mut self, out: &mut Vec<EncodedUnit>) -> Result<(), EncodeError> {
        let packet = self.packet.0.as_ptr();
        for _ in 0..ENCODED_UNITS_PER_FRAME_MAX {
            let status = unsafe { ff::avcodec_receive_packet(self.context.as_ptr(), packet) };
            if status == ff::AVERROR(ff::EAGAIN) || status == ff::AVERROR_EOF {
                return Ok(());
            }
            if status < 0 {
                return Err(self.encode_error(status));
            }
            if let Some(held) = self.held.as_mut() {
                let pts = unsafe { (*packet).pts };
                held.release_through((pts != ff::AV_NOPTS_VALUE).then_some(pts));
            }
            let unit = self.unit(packet);
            unsafe { ff::av_packet_unref(packet) };
            if let Some(unit) = unit? {
                out.push(unit);
            }
        }
        Err(EncodeError::Encode {
            name: self.name,
            reason: "the encoder produced too many packets for one frame".to_owned(),
        })
    }

    fn unit(&mut self, packet: *const ff::AVPacket) -> Result<Option<EncodedUnit>, EncodeError> {
        let (data, size, flags, pts) = unsafe {
            (
                (*packet).data,
                (*packet).size,
                (*packet).flags,
                (*packet).pts,
            )
        };
        let Ok(size) = usize::try_from(size) else {
            return Ok(None);
        };
        if data.is_null() || size == 0 {
            return Ok(None);
        }
        if size > VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX {
            return Err(EncodeError::AccessUnitTooLarge(
                VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX,
            ));
        }
        let bytes = unsafe { std::slice::from_raw_parts(data, size) };
        if self.settings.codec.payload_kind() == VideoPayloadKind::AnnexB {
            match validate_access_unit(bytes, VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX) {
                Ok(_) => {}
                Err(AnnexBError::Malformed) => {
                    return Err(EncodeError::Malformed { name: self.name });
                }
                Err(AnnexBError::LimitExceeded) => {
                    return Err(EncodeError::AccessUnitTooLarge(
                        VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX,
                    ));
                }
            }
        }
        let keyframe = flags & ff::AV_PKT_FLAG_KEY as c_int != 0;
        Ok(Some(EncodedUnit {
            data: bytes.to_vec(),
            keyframe,
            pts_us: u64::try_from(pts).unwrap_or(0),
            temporal: self.temporal.unit(pts, keyframe),
        }))
    }
}

pub fn poll_for_output(
    budget: Duration,
    interval: Duration,
    mut receive: impl FnMut() -> Result<bool, EncodeError>,
) -> Result<bool, EncodeError> {
    assert!(!interval.is_zero());
    let deadline = Instant::now() + budget;
    loop {
        let now = Instant::now();
        if now >= deadline {
            return Ok(false);
        }
        std::thread::sleep(interval.min(deadline - now));
        if receive()? {
            return Ok(true);
        }
    }
}

unsafe fn copy_plane(
    target: *mut ff::AVFrame,
    plane: usize,
    source: &[u8],
    source_stride: usize,
    row_bytes: usize,
    rows: usize,
) {
    unsafe {
        let destination = (*target).data[plane];
        let destination_stride = (*target).linesize[plane];
        assert!(
            !destination.is_null(),
            "a software frame plane is allocated"
        );
        assert!(
            usize::try_from(destination_stride).is_ok_and(|stride| stride >= row_bytes),
            "a software frame row holds the source row"
        );
        assert!(source.len() >= (rows - 1) * source_stride + row_bytes);
        ff::av_image_copy_plane(
            destination,
            destination_stride,
            source.as_ptr(),
            c_int::try_from(source_stride).expect("a validated stride fits c_int"),
            c_int::try_from(row_bytes).expect("a row fits c_int"),
            c_int::try_from(rows).expect("a height fits c_int"),
        );
    }
}

impl ScreenEncoder for FfmpegEncoder {
    fn name(&self) -> &'static str {
        self.name
    }

    fn backend(&self) -> Backend {
        self.backend
    }

    fn settings(&self) -> EncodeSettings {
        self.settings
    }

    fn gpu_input(&self) -> Residency {
        #[cfg(any(target_os = "linux", target_os = "windows"))]
        if self.gpu.is_some() {
            return self.source.residency();
        }
        Residency::Host
    }

    fn encode(
        &mut self,
        input: EncodeInput<'_>,
        pts_us: u64,
        keyframe: bool,
        out: &mut Vec<EncodedUnit>,
    ) -> Result<(), EncodeError> {
        let pts = i64::try_from(pts_us).map_err(|_| EncodeError::Input)?;
        let keyframe = std::mem::take(&mut self.force_keyframe) || keyframe;
        let encoded = match input {
            #[cfg(target_os = "windows")]
            EncodeInput::D3d11(frame) => self.encode_d3d11(frame, pts, keyframe, out),
            #[cfg(target_os = "linux")]
            EncodeInput::Dmabuf(frame) => self.encode_dmabuf(frame, pts, keyframe, out),
            input => match input.nv12() {
                Some(source) => self.encode_host(source, pts, keyframe, out),
                None => Err(EncodeError::Input),
            },
        };
        if keyframe && encoded.as_ref().is_err_and(EncodeError::is_frame_skip) {
            self.force_keyframe = true;
        }
        encoded
    }

    fn drain(&mut self, out: &mut Vec<EncodedUnit>) -> Result<(), EncodeError> {
        self.receive(out)
    }

    fn take_gpu_fallback(&mut self) -> Option<String> {
        self.gpu_fallback.take()
    }

    fn take_dropped(&mut self) -> u64 {
        std::mem::take(&mut self.dropped)
    }

    fn set_bitrate(&mut self, bitrate_bps: u32, now_us: u64) -> Result<(), EncodeError> {
        let bitrate_bps = clamp_bitrate(bitrate_bps);
        if bitrate_bps == self.settings.bitrate_bps {
            return Ok(());
        }
        let live = match rate_change(self.name) {
            RateChange::Context => true,
            RateChange::Libvpx => {
                self.set_libvpx_rate(bitrate_bps)?;
                true
            }
            RateChange::Amf => self.set_amf_rate(bitrate_bps),
            RateChange::MediaFoundation => self.set_mf_rate(bitrate_bps),
            RateChange::Reopen => false,
        };
        if !live {
            if !self.reopen_gate.due(now_us) {
                return Ok(());
            }
            return self.reopen(bitrate_bps, now_us);
        }
        let raw = self.context.as_ptr();
        unsafe {
            (*raw).bit_rate = i64::from(bitrate_bps);
            (*raw).rc_max_rate = i64::from(bitrate_bps);
            (*raw).rc_buffer_size = vbv_buffer_bits(bitrate_bps);
        }
        self.settings.bitrate_bps = bitrate_bps;
        Ok(())
    }
}

pub fn encode_synthetic_keyframe(encoder: &mut dyn ScreenEncoder) -> Result<bool, EncodeError> {
    let EncodeSettings {
        width,
        height,
        color,
        ..
    } = encoder.settings();
    let width_bytes = width as usize;
    let luma = vec![0x80_u8; width_bytes * height as usize];
    let chroma = vec![0x80_u8; width_bytes * height as usize / 2];
    let frame = Nv12Frame {
        width,
        height,
        y: &luma,
        y_stride: width_bytes,
        uv: &chroma,
        uv_stride: width_bytes,
        color,
    };
    let mut units = Vec::new();
    for index in 0..4_u64 {
        encoder.encode(
            EncodeInput::Nv12(&frame),
            index * 33_333,
            index == 0,
            &mut units,
        )?;
        if units.iter().any(|unit| !unit.data.is_empty()) {
            return Ok(true);
        }
    }
    Ok(false)
}
