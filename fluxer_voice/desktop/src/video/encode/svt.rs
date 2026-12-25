// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ffi::{CStr, CString, c_char, c_int, c_void};
use std::ptr::{self, NonNull};

use ffmpeg_sys_next as ff;
use fluxer_voice_protocol::media_contract::VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX;

use super::ffmpeg::{HostFrame, RTC_VBV_BUFFER_MS, color_fields};
use super::{
    EncodeError, EncodeInput, EncodeSettings, EncodedUnit, ScreenEncoder, UnitTemporal,
    clamp_bitrate,
};
use crate::video::codec::{SoftwarePreset, software_preset};
use crate::video::hw_probe::Backend;
use crate::video::lease::ColorRange;

pub const NAME: &str = "libsvtav1";
pub const TEMPORAL_LAYERS: u8 = 2;
const ABI_MAJOR: u32 = 4;
const BUFFER_INITIAL_MS: u64 = RTC_VBV_BUFFER_MS * 3 / 5;
const QP_MIN: &str = "1";
const QP_MAX: &str = "63";
const CONFIGURATION_BYTES: usize = 664;
const CONFIGURATION_WORDS: usize = 128;

const EB_ERROR_NONE: c_int = 0;
const EB_NO_ERROR_EMPTY_QUEUE: c_int = 0x8000_2033_u32 as c_int;
const EB_NO_ERROR_FRAME_SKIPPED: c_int = 0x8000_2035_u32 as c_int;
const EB_AV1_KEY_PICTURE: c_int = 3;
const EB_AV1_INVALID_PICTURE: c_int = 0xFF;
const EB_BUFFERFLAG_EOS: u32 = 0x1;
const EB_BUFFERFLAG_ERROR_MASK: u32 = 0xFFFF_FFF0;
const RATE_CHANGE_EVENT: c_int = 4;

#[repr(C)]
struct EbComponentType {
    size: u32,
    p_component_private: *mut c_void,
    p_application_private: *mut c_void,
}

#[repr(C)]
struct EbBufferHeaderType {
    size: u32,
    p_buffer: *mut u8,
    n_filled_len: u32,
    n_alloc_len: u32,
    p_app_private: *mut c_void,
    wrapper_ptr: *mut c_void,
    n_tick_count: u32,
    dts: i64,
    pts: i64,
    temporal_layer_index: u8,
    qp: u32,
    avg_qp: u32,
    pic_type: c_int,
    luma_sse: u64,
    cr_sse: u64,
    cb_sse: u64,
    flags: u32,
    luma_ssim: f64,
    cr_ssim: f64,
    cb_ssim: f64,
    metadata: *mut c_void,
}

#[repr(C)]
struct EbSvtIoFormat {
    luma: *mut u8,
    cb: *mut u8,
    cr: *mut u8,
    y_stride: u32,
    cr_stride: u32,
    cb_stride: u32,
}

#[repr(C)]
struct EbPrivDataNode {
    node_type: c_int,
    data: *mut c_void,
    size: u32,
    next: *mut EbPrivDataNode,
}

#[repr(C)]
struct SvtAv1RateInfo {
    seq_qp: u32,
    target_bit_rate: u32,
}

#[repr(C, align(8))]
struct Configuration([u64; CONFIGURATION_WORDS]);

const _: () = assert!(size_of::<Configuration>() >= CONFIGURATION_BYTES + CONFIGURATION_BYTES / 2);
const _: () = assert!(size_of::<EbComponentType>() == 24);
const _: () = assert!(size_of::<EbBufferHeaderType>() == 144);
const _: () = assert!(std::mem::offset_of!(EbBufferHeaderType, n_filled_len) == 16);
const _: () = assert!(std::mem::offset_of!(EbBufferHeaderType, p_app_private) == 24);
const _: () = assert!(std::mem::offset_of!(EbBufferHeaderType, pts) == 56);
const _: () = assert!(std::mem::offset_of!(EbBufferHeaderType, temporal_layer_index) == 64);
const _: () = assert!(std::mem::offset_of!(EbBufferHeaderType, pic_type) == 76);
const _: () = assert!(std::mem::offset_of!(EbBufferHeaderType, flags) == 104);
const _: () = assert!(std::mem::offset_of!(EbBufferHeaderType, metadata) == 136);
const _: () = assert!(size_of::<EbSvtIoFormat>() == 40);
const _: () = assert!(size_of::<EbPrivDataNode>() == 32);
const _: () = assert!(std::mem::offset_of!(EbPrivDataNode, size) == 16);
const _: () = assert!(size_of::<SvtAv1RateInfo>() == 8);

unsafe extern "C" {
    fn svt_av1_get_version() -> *const c_char;
    fn svt_av1_enc_init_handle(
        handle: *mut *mut EbComponentType,
        configuration: *mut Configuration,
    ) -> c_int;
    fn svt_av1_enc_parse_parameter(
        configuration: *mut Configuration,
        name: *const c_char,
        value: *const c_char,
    ) -> c_int;
    fn svt_av1_enc_set_parameter(
        handle: *mut EbComponentType,
        configuration: *mut Configuration,
    ) -> c_int;
    fn svt_av1_enc_init(handle: *mut EbComponentType) -> c_int;
    fn svt_av1_enc_send_picture(
        handle: *mut EbComponentType,
        buffer: *mut EbBufferHeaderType,
    ) -> c_int;
    fn svt_av1_enc_get_packet(
        handle: *mut EbComponentType,
        buffer: *mut *mut EbBufferHeaderType,
        pic_send_done: u8,
    ) -> c_int;
    fn svt_av1_enc_release_out_buffer(buffer: *mut *mut EbBufferHeaderType);
    fn svt_av1_enc_deinit(handle: *mut EbComponentType) -> c_int;
    fn svt_av1_enc_deinit_handle(handle: *mut EbComponentType) -> c_int;
}

pub fn library_version() -> String {
    let version = unsafe { svt_av1_get_version() };
    if version.is_null() {
        return String::new();
    }
    unsafe { CStr::from_ptr(version) }
        .to_string_lossy()
        .into_owned()
}

fn major_version(version: &str) -> Option<u32> {
    let digits = version.trim_start_matches('v');
    let end = digits
        .find(|character: char| !character.is_ascii_digit())
        .unwrap_or(digits.len());
    digits[..end].parse().ok()
}

pub fn abi_supported() -> bool {
    major_version(&library_version()) == Some(ABI_MAJOR)
}

pub fn parameters(settings: &EncodeSettings) -> Vec<(&'static str, String)> {
    let Some(SoftwarePreset::SvtAv1(preset)) =
        software_preset(NAME, settings.width, settings.height, settings.frame_rate)
    else {
        unreachable!("SVT-AV1 has a preset for every pixel rate");
    };
    let (_, matrix, primaries, transfer) = color_fields(settings.color);
    let full_range = settings.color.range == ColorRange::Full;
    vec![
        ("preset", preset.to_string()),
        ("rc", "cbr".to_owned()),
        ("tbr", format!("{}b", settings.bitrate_bps)),
        ("min-qp", QP_MIN.to_owned()),
        ("max-qp", QP_MAX.to_owned()),
        ("color-primaries", (primaries as u32).to_string()),
        ("transfer-characteristics", (transfer as u32).to_string()),
        ("matrix-coefficients", (matrix as u32).to_string()),
        ("color-range", u8::from(full_range).to_string()),
        ("fps-num", settings.frame_rate.to_string()),
        ("fps-denom", "1".to_owned()),
        ("rtc", "1".to_owned()),
        ("pred-struct", "1".to_owned()),
        ("hierarchical-levels", (TEMPORAL_LAYERS - 1).to_string()),
        ("keyint", "-1".to_owned()),
        ("irefresh-type", "2".to_owned()),
        ("buf-sz", RTC_VBV_BUFFER_MS.to_string()),
        ("buf-initial-sz", BUFFER_INITIAL_MS.to_string()),
        ("buf-optimal-sz", BUFFER_INITIAL_MS.to_string()),
        ("scm", "2".to_owned()),
        ("tune", "0".to_owned()),
        ("width", settings.width.to_string()),
        ("height", settings.height.to_string()),
        ("input-depth", "8".to_owned()),
        ("color-format", "420".to_owned()),
    ]
}

struct Handle {
    component: NonNull<EbComponentType>,
    sent: bool,
}

impl Drop for Handle {
    fn drop(&mut self) {
        let component = self.component.as_ptr();
        if self.sent {
            let mut end = EbBufferHeaderType::empty();
            end.flags = EB_BUFFERFLAG_EOS;
            unsafe { svt_av1_enc_send_picture(component, &raw mut end) };
        }
        unsafe {
            svt_av1_enc_deinit(component);
            svt_av1_enc_deinit_handle(component);
        }
    }
}

impl EbBufferHeaderType {
    fn empty() -> Self {
        Self {
            size: size_of::<Self>() as u32,
            p_buffer: ptr::null_mut(),
            n_filled_len: 0,
            n_alloc_len: 0,
            p_app_private: ptr::null_mut(),
            wrapper_ptr: ptr::null_mut(),
            n_tick_count: 0,
            dts: 0,
            pts: 0,
            temporal_layer_index: 0,
            qp: 0,
            avg_qp: 0,
            pic_type: EB_AV1_INVALID_PICTURE,
            luma_sse: 0,
            cr_sse: 0,
            cb_sse: 0,
            flags: 0,
            luma_ssim: 0.0,
            cr_ssim: 0.0,
            cb_ssim: 0.0,
            metadata: ptr::null_mut(),
        }
    }
}

struct Packet {
    header: NonNull<EbBufferHeaderType>,
}

impl Drop for Packet {
    fn drop(&mut self) {
        let mut raw = self.header.as_ptr();
        unsafe { svt_av1_enc_release_out_buffer(&mut raw) };
    }
}

pub struct SvtAv1Encoder {
    handle: Handle,
    host: HostFrame,
    settings: EncodeSettings,
    pending_rate_bps: Option<u32>,
    force_keyframe: bool,
    dropped: u64,
}

unsafe impl Send for SvtAv1Encoder {}

impl SvtAv1Encoder {
    pub fn open(settings: EncodeSettings) -> Result<Self, EncodeError> {
        settings.validate()?;
        let failed = |reason: String| EncodeError::Open { name: NAME, reason };
        if !abi_supported() {
            return Err(failed(format!(
                "SVT-AV1 {} is not the {ABI_MAJOR}.x ABI this binding is built for",
                library_version()
            )));
        }
        let mut configuration = Box::new(Configuration([0; CONFIGURATION_WORDS]));
        let mut component: *mut EbComponentType = ptr::null_mut();
        let status = unsafe { svt_av1_enc_init_handle(&mut component, &raw mut *configuration) };
        let component = NonNull::new(component).ok_or_else(|| {
            failed(format!(
                "svt_av1_enc_init_handle returned no handle ({status:#x})"
            ))
        })?;
        let handle = Handle {
            component,
            sent: false,
        };
        if status != EB_ERROR_NONE {
            return Err(failed(format!(
                "svt_av1_enc_init_handle failed ({status:#x})"
            )));
        }
        for (key, value) in parameters(&settings) {
            let name = CString::new(key).expect("parameter names have no NUL");
            let text = CString::new(value.as_str()).expect("parameter values have no NUL");
            let status = unsafe {
                svt_av1_enc_parse_parameter(&raw mut *configuration, name.as_ptr(), text.as_ptr())
            };
            if status != EB_ERROR_NONE {
                return Err(failed(format!(
                    "SVT-AV1 refused {key}={value} ({status:#x})"
                )));
            }
        }
        let status =
            unsafe { svt_av1_enc_set_parameter(component.as_ptr(), &raw mut *configuration) };
        if status != EB_ERROR_NONE {
            return Err(failed(format!(
                "svt_av1_enc_set_parameter failed ({status:#x})"
            )));
        }
        let status = unsafe { svt_av1_enc_init(component.as_ptr()) };
        if status != EB_ERROR_NONE {
            return Err(failed(format!("svt_av1_enc_init failed ({status:#x})")));
        }
        let host = HostFrame::new(
            ff::AVPixelFormat::AV_PIX_FMT_YUV420P,
            settings.width,
            settings.height,
        )
        .map_err(&failed)?;
        Ok(Self {
            handle,
            host,
            settings,
            pending_rate_bps: None,
            force_keyframe: true,
            dropped: 0,
        })
    }

    fn encode_error(reason: String) -> EncodeError {
        EncodeError::Encode { name: NAME, reason }
    }

    fn picture(&self) -> Result<(EbSvtIoFormat, u32), EncodeError> {
        let frame = self.host.as_ptr();
        let (data, linesize) = unsafe { ((*frame).data, (*frame).linesize) };
        let stride = |plane: usize| u32::try_from(linesize[plane]).map_err(|_| EncodeError::Input);
        let (y_stride, cb_stride, cr_stride) = (stride(0)?, stride(1)?, stride(2)?);
        let rows = self.settings.height;
        let filled = u64::from(y_stride) * u64::from(rows)
            + (u64::from(cb_stride) + u64::from(cr_stride)) * u64::from(rows / 2);
        let filled = u32::try_from(filled).map_err(|_| EncodeError::Input)?;
        assert!(!data[0].is_null() && !data[1].is_null() && !data[2].is_null());
        Ok((
            EbSvtIoFormat {
                luma: data[0],
                cb: data[1],
                cr: data[2],
                y_stride,
                cr_stride,
                cb_stride,
            },
            filled,
        ))
    }

    fn send(&mut self, pts: i64, keyframe: bool) -> Result<bool, EncodeError> {
        let (mut picture, filled) = self.picture()?;
        let mut header = EbBufferHeaderType::empty();
        header.p_buffer = (&raw mut picture).cast();
        header.n_filled_len = filled;
        header.pts = pts;
        if keyframe {
            header.pic_type = EB_AV1_KEY_PICTURE;
        }
        let mut rate = SvtAv1RateInfo {
            seq_qp: 0,
            target_bit_rate: self.pending_rate_bps.unwrap_or(0),
        };
        let mut node = EbPrivDataNode {
            node_type: RATE_CHANGE_EVENT,
            data: (&raw mut rate).cast(),
            size: size_of::<SvtAv1RateInfo>() as u32,
            next: ptr::null_mut(),
        };
        if self.pending_rate_bps.is_some() {
            header.p_app_private = (&raw mut node).cast();
        }
        let status =
            unsafe { svt_av1_enc_send_picture(self.handle.component.as_ptr(), &raw mut header) };
        self.handle.sent = true;
        match status {
            EB_ERROR_NONE => {
                self.pending_rate_bps = None;
                Ok(true)
            }
            EB_NO_ERROR_FRAME_SKIPPED => {
                self.pending_rate_bps = None;
                Ok(false)
            }
            status => Err(Self::encode_error(format!(
                "svt_av1_enc_send_picture failed ({status:#x})"
            ))),
        }
    }

    fn receive(&self) -> Result<Option<Packet>, EncodeError> {
        let mut header: *mut EbBufferHeaderType = ptr::null_mut();
        let status =
            unsafe { svt_av1_enc_get_packet(self.handle.component.as_ptr(), &mut header, 0) };
        let packet = NonNull::new(header).map(|header| Packet { header });
        match (status, packet) {
            (EB_NO_ERROR_EMPTY_QUEUE, _) | (EB_ERROR_NONE, None) => Ok(None),
            (EB_ERROR_NONE, Some(packet)) => Ok(Some(packet)),
            (status, _) => Err(Self::encode_error(format!(
                "svt_av1_enc_get_packet failed ({status:#x})"
            ))),
        }
    }

    fn unit(packet: &Packet) -> Result<Option<EncodedUnit>, EncodeError> {
        let header = unsafe { packet.header.as_ref() };
        if header.flags & EB_BUFFERFLAG_ERROR_MASK != 0 {
            return Err(Self::encode_error(format!(
                "SVT-AV1 flagged its packet ({:#x})",
                header.flags
            )));
        }
        let size = header.n_filled_len as usize;
        if header.p_buffer.is_null() || size == 0 {
            return Ok(None);
        }
        if size > VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX {
            return Err(EncodeError::AccessUnitTooLarge(
                VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX,
            ));
        }
        if header.temporal_layer_index >= TEMPORAL_LAYERS {
            return Err(Self::encode_error(format!(
                "SVT-AV1 sent temporal layer {} of {TEMPORAL_LAYERS}",
                header.temporal_layer_index
            )));
        }
        let keyframe = header.pic_type == EB_AV1_KEY_PICTURE;
        let bytes = unsafe { std::slice::from_raw_parts(header.p_buffer, size) };
        Ok(Some(EncodedUnit {
            data: bytes.to_vec(),
            keyframe,
            pts_us: u64::try_from(header.pts).unwrap_or(0),
            temporal: Some(UnitTemporal {
                id: if keyframe {
                    0
                } else {
                    header.temporal_layer_index
                },
                layers: TEMPORAL_LAYERS,
            }),
        }))
    }
}

impl ScreenEncoder for SvtAv1Encoder {
    fn name(&self) -> &'static str {
        NAME
    }

    fn backend(&self) -> Backend {
        Backend::Software
    }

    fn settings(&self) -> EncodeSettings {
        self.settings
    }

    fn encode(
        &mut self,
        input: EncodeInput<'_>,
        pts_us: u64,
        keyframe: bool,
        out: &mut Vec<EncodedUnit>,
    ) -> Result<(), EncodeError> {
        let pts = i64::try_from(pts_us).map_err(|_| EncodeError::Input)?;
        let source = input.nv12().ok_or(EncodeError::Input)?;
        self.host.fill(NAME, source)?;
        let keyframe = std::mem::take(&mut self.force_keyframe) || keyframe;
        let sent = match self.send(pts, keyframe) {
            Ok(sent) => sent,
            Err(error) => {
                self.force_keyframe |= keyframe;
                return Err(error);
            }
        };
        if !sent {
            self.force_keyframe |= keyframe;
            self.dropped += 1;
            return Ok(());
        }
        let Some(packet) = self.receive()? else {
            return Ok(());
        };
        if let Some(unit) = Self::unit(&packet)? {
            out.push(unit);
        }
        Ok(())
    }

    fn take_dropped(&mut self) -> u64 {
        std::mem::take(&mut self.dropped)
    }

    fn set_bitrate(&mut self, bitrate_bps: u32, _now_us: u64) -> Result<(), EncodeError> {
        let bitrate_bps = clamp_bitrate(bitrate_bps);
        if bitrate_bps == self.settings.bitrate_bps {
            return Ok(());
        }
        self.settings.bitrate_bps = bitrate_bps;
        self.pending_rate_bps = Some(bitrate_bps);
        Ok(())
    }
}
