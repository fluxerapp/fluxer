// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ffi::c_void;
use std::mem::ManuallyDrop;

use windows::Win32::Foundation::S_OK;
use windows::Win32::Media::MediaFoundation::{
    CODECAPI_AVEncCommonBufferSize, CODECAPI_AVEncCommonMeanBitRate, ICodecAPI,
};
use windows::Win32::System::Variant::{VARIANT, VARIANT_0, VARIANT_0_0, VARIANT_0_0_0, VT_UI4};
use windows_core::{GUID, Interface};

#[repr(C)]
struct MftInputStreamInfo {
    _max_latency: i64,
    _flags: u32,
    _size: u32,
    _max_lookahead: u32,
    _alignment: u32,
}

#[repr(C)]
struct MftOutputStreamInfo {
    _flags: u32,
    _size: u32,
    _alignment: u32,
}

#[repr(C)]
pub struct MfContextPrefix {
    _class: *const c_void,
    _library: *mut c_void,
    _d3d_dll: *mut c_void,
    _d3d_context: *mut c_void,
    _dxgi_manager: *mut c_void,
    _reset_token: i32,
    _functions: [*const c_void; 8],
    _frame: *mut c_void,
    _is_video: i32,
    _is_audio: i32,
    _main_subtype: GUID,
    _mft: *mut c_void,
    _async_events: *mut c_void,
    _in_stream_id: u32,
    _out_stream_id: u32,
    _in_info: MftInputStreamInfo,
    _out_info: MftOutputStreamInfo,
    _out_stream_provides_samples: i32,
    _draining: i32,
    _draining_done: i32,
    _sample_sent: i32,
    _stream_started: i32,
    _async_need_input: i32,
    _async_have_output: i32,
    _async_marker: i32,
    _reorder_delay: i64,
    pub codec_api: *mut c_void,
}

const _: () = assert!(std::mem::offset_of!(MfContextPrefix, _mft) == 144);
const _: () = assert!(std::mem::offset_of!(MfContextPrefix, codec_api) == 248);

fn ui4(value: u32) -> VARIANT {
    VARIANT {
        Anonymous: VARIANT_0 {
            Anonymous: ManuallyDrop::new(VARIANT_0_0 {
                vt: VT_UI4,
                wReserved1: 0,
                wReserved2: 0,
                wReserved3: 0,
                Anonymous: VARIANT_0_0_0 { ulVal: value },
            }),
        },
    }
}

fn set_if_modifiable(api: &ICodecAPI, property: &GUID, value: u32) -> bool {
    if unsafe { api.IsModifiable(property) } != S_OK {
        return false;
    }
    unsafe { api.SetValue(property, &ui4(value)) }.is_ok()
}

pub(crate) unsafe fn set_rate(codec_api: &*mut c_void, bitrate_bps: u32, vbv_bits: u32) -> bool {
    let Some(api) = (unsafe { ICodecAPI::from_raw_borrowed(codec_api) }) else {
        return false;
    };
    if !set_if_modifiable(api, &CODECAPI_AVEncCommonMeanBitRate, bitrate_bps) {
        return false;
    }
    set_if_modifiable(api, &CODECAPI_AVEncCommonBufferSize, vbv_bits);
    true
}
