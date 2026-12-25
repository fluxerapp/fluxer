// SPDX-License-Identifier: AGPL-3.0-or-later

#![allow(non_camel_case_types)]

use core::ffi::c_int;

pub const OPUS_OK: c_int = 0;
pub const OPUS_APPLICATION_VOIP: c_int = 2048;
pub const OPUS_APPLICATION_AUDIO: c_int = 2049;
pub const OPUS_SET_BITRATE_REQUEST: c_int = 4002;
pub const OPUS_SET_BANDWIDTH_REQUEST: c_int = 4008;
pub const OPUS_SET_COMPLEXITY_REQUEST: c_int = 4010;
pub const OPUS_SET_INBAND_FEC_REQUEST: c_int = 4012;
pub const OPUS_SET_PACKET_LOSS_PERC_REQUEST: c_int = 4014;
pub const OPUS_SET_DTX_REQUEST: c_int = 4016;
pub const OPUS_SET_VBR_REQUEST: c_int = 4006;
pub const OPUS_SET_SIGNAL_REQUEST: c_int = 4024;
pub const OPUS_GET_IN_DTX_REQUEST: c_int = 4049;
pub const OPUS_RESET_STATE: c_int = 4028;
pub const OPUS_GET_LAST_PACKET_DURATION_REQUEST: c_int = 4039;
pub const OPUS_AUTO: c_int = -1000;
pub const OPUS_BANDWIDTH_NARROWBAND: c_int = 1101;
pub const OPUS_BANDWIDTH_MEDIUMBAND: c_int = 1102;
pub const OPUS_BANDWIDTH_WIDEBAND: c_int = 1103;
pub const OPUS_BANDWIDTH_SUPERWIDEBAND: c_int = 1104;
pub const OPUS_BANDWIDTH_FULLBAND: c_int = 1105;
pub const OPUS_SIGNAL_VOICE: c_int = 3001;
pub const OPUS_SIGNAL_MUSIC: c_int = 3002;

#[cfg(not(target_arch = "wasm32"))]
pub use opusic_sys::{
    OpusDecoder, OpusEncoder, opus_decode_float, opus_decoder_ctl, opus_decoder_get_size,
    opus_decoder_init, opus_encode_float, opus_encoder_ctl, opus_encoder_get_size,
    opus_encoder_init, opus_packet_get_nb_samples, opus_packet_has_lbrr,
};

#[cfg(target_arch = "wasm32")]
#[repr(C)]
pub struct OpusEncoder {
    _opaque: [u8; 0],
}

#[cfg(target_arch = "wasm32")]
#[repr(C)]
pub struct OpusDecoder {
    _opaque: [u8; 0],
}

#[cfg(target_arch = "wasm32")]
unsafe extern "C" {
    pub fn opus_decoder_get_size(channels: c_int) -> c_int;
    pub fn opus_decoder_init(st: *mut OpusDecoder, fs: i32, channels: c_int) -> c_int;
    pub fn opus_decode_float(
        st: *mut OpusDecoder,
        data: *const u8,
        len: i32,
        pcm: *mut f32,
        frame_size: c_int,
        decode_fec: c_int,
    ) -> c_int;
    pub fn opus_decoder_ctl(st: *mut OpusDecoder, request: c_int, ...) -> c_int;
    pub fn opus_packet_get_nb_samples(packet: *const u8, len: i32, fs: i32) -> c_int;
    pub fn opus_packet_has_lbrr(packet: *const u8, len: i32) -> c_int;

    pub fn opus_encoder_get_size(channels: c_int) -> c_int;
    pub fn opus_encoder_init(
        st: *mut OpusEncoder,
        fs: i32,
        channels: c_int,
        application: c_int,
    ) -> c_int;
    pub fn opus_encode_float(
        st: *mut OpusEncoder,
        pcm: *const f32,
        frame_size: c_int,
        data: *mut u8,
        max_data_bytes: i32,
    ) -> i32;
    pub fn opus_encoder_ctl(st: *mut OpusEncoder, request: c_int, ...) -> c_int;
}

#[cfg(target_arch = "wasm32")]
mod shim {
    use std::alloc::{Layout, alloc, dealloc, realloc};
    use std::ffi::c_void;

    const ALIGN: usize = 16;

    fn layout(size: usize) -> Option<Layout> {
        Layout::from_size_align(size.checked_add(ALIGN)?, ALIGN).ok()
    }

    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn fluxer_opus_malloc(size: usize) -> *mut c_void {
        let Some(layout) = layout(size) else {
            return std::ptr::null_mut();
        };
        unsafe {
            let base = alloc(layout);
            if base.is_null() {
                return std::ptr::null_mut();
            }
            base.cast::<usize>().write(size);
            base.add(ALIGN).cast()
        }
    }

    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn fluxer_opus_realloc(ptr: *mut c_void, size: usize) -> *mut c_void {
        if ptr.is_null() {
            return unsafe { fluxer_opus_malloc(size) };
        }
        let Some(new) = layout(size) else {
            return std::ptr::null_mut();
        };
        unsafe {
            let base = ptr.cast::<u8>().sub(ALIGN);
            let old = layout(base.cast::<usize>().read()).expect("stored size fits a layout");
            let moved = realloc(base, old, new.size());
            if moved.is_null() {
                return std::ptr::null_mut();
            }
            moved.cast::<usize>().write(size);
            moved.add(ALIGN).cast()
        }
    }

    #[unsafe(no_mangle)]
    pub unsafe extern "C" fn fluxer_opus_free(ptr: *mut c_void) {
        if ptr.is_null() {
            return;
        }
        unsafe {
            let base = ptr.cast::<u8>().sub(ALIGN);
            let old = layout(base.cast::<usize>().read()).expect("stored size fits a layout");
            dealloc(base, old);
        }
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn fluxer_opus_exp(x: f64) -> f64 {
        x.exp()
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn fluxer_opus_log(x: f64) -> f64 {
        x.ln()
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn fluxer_opus_log10(x: f64) -> f64 {
        x.log10()
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn fluxer_opus_pow(x: f64, y: f64) -> f64 {
        x.powf(y)
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn fluxer_opus_cos(x: f64) -> f64 {
        x.cos()
    }

    #[unsafe(no_mangle)]
    pub extern "C" fn fluxer_opus_acos(x: f64) -> f64 {
        x.acos()
    }
}
