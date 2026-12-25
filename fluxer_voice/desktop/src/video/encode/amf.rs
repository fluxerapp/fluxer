// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ffi::c_void;
use std::ptr::NonNull;

use fluxer_voice_client_core::VideoRtpCodec;

pub const AMF_OK: i32 = 0;
pub const AMF_VARIANT_INT64: i32 = 2;

#[repr(C)]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AmfVariant {
    pub kind: i32,
    pub int64: i64,
    pub tail: i64,
}

const _: () = assert!(size_of::<AmfVariant>() == 24);
const _: () = assert!(std::mem::offset_of!(AmfVariant, int64) == 8);

pub type SetProperty = unsafe extern "system" fn(*mut AmfComponent, *const u16, AmfVariant) -> i32;

#[repr(C)]
pub struct AmfComponentVtbl {
    pub acquire: *const c_void,
    pub release: *const c_void,
    pub query_interface: *const c_void,
    pub set_property: SetProperty,
}

#[repr(C)]
pub struct AmfComponent {
    pub vtable: *const AmfComponentVtbl,
}

const fn wide<const N: usize>(text: &str) -> [u16; N] {
    let bytes = text.as_bytes();
    assert!(bytes.len() + 1 == N);
    let mut out = [0u16; N];
    let mut index = 0;
    while index < bytes.len() {
        assert!(bytes[index].is_ascii());
        out[index] = bytes[index] as u16;
        index += 1;
    }
    out
}

const H264_TARGET: [u16; 14] = wide("TargetBitrate");
const H264_PEAK: [u16; 12] = wide("PeakBitrate");
const H264_VBV: [u16; 14] = wide("VBVBufferSize");
const HEVC_TARGET: [u16; 18] = wide("HevcTargetBitrate");
const HEVC_PEAK: [u16; 16] = wide("HevcPeakBitrate");
const HEVC_VBV: [u16; 18] = wide("HevcVBVBufferSize");
const AV1_TARGET: [u16; 17] = wide("Av1TargetBitrate");
const AV1_PEAK: [u16; 15] = wide("Av1PeakBitrate");
const AV1_VBV: [u16; 17] = wide("Av1VBVBufferSize");

pub struct RateProperties {
    pub target: &'static [u16],
    pub peak: &'static [u16],
    pub vbv: &'static [u16],
}

pub const fn rate_properties(codec: VideoRtpCodec) -> Option<RateProperties> {
    match codec {
        VideoRtpCodec::H264 => Some(RateProperties {
            target: &H264_TARGET,
            peak: &H264_PEAK,
            vbv: &H264_VBV,
        }),
        VideoRtpCodec::H265 => Some(RateProperties {
            target: &HEVC_TARGET,
            peak: &HEVC_PEAK,
            vbv: &HEVC_VBV,
        }),
        VideoRtpCodec::Av1 => Some(RateProperties {
            target: &AV1_TARGET,
            peak: &AV1_PEAK,
            vbv: &AV1_VBV,
        }),
        VideoRtpCodec::Vp8 | VideoRtpCodec::Vp9 => None,
    }
}

pub(crate) unsafe fn set_rate(
    component: NonNull<AmfComponent>,
    codec: VideoRtpCodec,
    bitrate_bps: u32,
    vbv_bits: i64,
) -> Result<(), i32> {
    let properties = rate_properties(codec).ok_or(-1)?;
    let raw = component.as_ptr();
    let vtable = unsafe { (*raw).vtable };
    assert!(!vtable.is_null());
    let set = unsafe { (*vtable).set_property };
    let bitrate = i64::from(bitrate_bps);
    for (name, value) in [
        (properties.target, bitrate),
        (properties.peak, bitrate),
        (properties.vbv, vbv_bits),
    ] {
        assert!(name.last() == Some(&0));
        let variant = AmfVariant {
            kind: AMF_VARIANT_INT64,
            int64: value,
            tail: 0,
        };
        let status = unsafe { set(raw, name.as_ptr(), variant) };
        if status != AMF_OK {
            return Err(status);
        }
    }
    Ok(())
}
