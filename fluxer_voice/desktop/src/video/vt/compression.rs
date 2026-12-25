// SPDX-License-Identifier: AGPL-3.0-or-later

use core::ffi::c_void;
use core::ptr::{self, NonNull};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use bytes::{Bytes, BytesMut};
use crossbeam_queue::ArrayQueue;
use fluxer_voice_protocol::media_contract::VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX;
use objc2_core_video::CVPixelBuffer;
use objc2_io_surface::IOSurfaceRef as IoSurface;

use super::handoff::{
    ENCODER_FRAME_RATE_MAX, ENCODER_FRAME_RATE_MIN, EncodedBitstream, EncoderDims, EncoderError,
    EncoderFrameRate, HandoffSlot, HardwareEncodeCodec, PicParams,
};
use super::iosurface::IOSURFACE_SLOT_CAPACITY;
use crate::video::format::core_video::{
    CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE, CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE,
};
use crate::video::format::{MAX_ENCODED_ACCESS_UNIT_BYTES, MAX_FRAME_HEIGHT, MAX_FRAME_WIDTH};
use crate::video::lease::{ColorMatrix, ColorMetadata, ColorPrimaries, ColorRange, ColorTransfer};

type CfDictionaryRef = *const c_void;
type CfStringRef = *const c_void;
type CfNumberRef = *const c_void;
type CfBooleanRef = *const c_void;
type CfAllocatorRef = *const c_void;
type CfArrayRef = *const c_void;
type CfTypeRef = *const c_void;
type CmTime = OsCmTime;
pub(crate) type CvPixelBufferRef = *mut c_void;
type CmSampleBufferRef = *mut c_void;
type CmBlockBufferRef = *mut c_void;
type VtCompressionSessionRef = *mut c_void;
type VtPixelTransferSessionRef = *mut c_void;
type OsStatus = i32;
pub(crate) type IoSurfaceRef = *mut c_void;

const KCM_VIDEO_CODEC_TYPE_H264: u32 = u32::from_be_bytes(*b"avc1");
const KCM_VIDEO_CODEC_TYPE_HEVC: u32 = u32::from_be_bytes(*b"hvc1");
const NOERR: OsStatus = 0;
const KCM_TIME_FLAGS_VALID: u32 = 1;
const KVT_ENCODE_INFO_FRAME_DROPPED: u32 = 1 << 1;
const KCF_NUMBER_SINT32_TYPE: isize = 3;
const KCF_NUMBER_SINT64_TYPE: isize = 4;
const KCF_NUMBER_FLOAT64_TYPE: isize = 13;
const VT_BASE_LAYER_FRAME_RATE_FRACTION: f64 = 0.5;
pub const VT_TEMPORAL_LAYERS: u8 = 2;
const LTR_ACKNOWLEDGED_TOKENS_MAX: usize = 4;
pub const VT_COMPLETION_RING_CAPACITY: usize = 16;
pub const VT_ENCODED_OUTPUT_UPWARD_ADMISSION_BYTES_MAX: usize = VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX;
const VT_ENCODED_OUTPUT_POOL_CAPACITY: usize = VT_COMPLETION_RING_CAPACITY;
const VT_ENCODED_OUTPUT_SIZE_CLASS_COUNT: usize = 3;
const VT_ENCODED_OUTPUT_RETAINABLE_PROGRESS_SLOTS_MIN: usize = 3;
const VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES: [usize; VT_ENCODED_OUTPUT_SIZE_CLASS_COUNT] = [
    512 * 1024,
    1024 * 1024,
    VT_ENCODED_OUTPUT_UPWARD_ADMISSION_BYTES_MAX,
];
const VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS: [usize; VT_ENCODED_OUTPUT_SIZE_CLASS_COUNT] = [8, 4, 4];
const VT_ENCODED_OUTPUT_RESIDENT_BYTES_MAX: usize = VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[0]
    * VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS[0]
    + VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[1] * VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS[1]
    + VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[2] * VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS[2];
const LTR_ISSUED_TOKENS_MAX: usize = VT_COMPLETION_RING_CAPACITY;
const _: () = assert!(LTR_ISSUED_TOKENS_MAX > 0);
const _: () = assert!(VT_ENCODED_OUTPUT_POOL_CAPACITY > 0);
const _: () = assert!(VT_ENCODED_OUTPUT_POOL_CAPACITY <= i64::MAX as usize);
const _: () =
    assert!(VT_ENCODED_OUTPUT_UPWARD_ADMISSION_BYTES_MAX <= MAX_ENCODED_ACCESS_UNIT_BYTES);
const _: () = assert!(VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS[0] > 0);
const _: () = assert!(VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS[1] > 0);
const _: () = assert!(VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS[2] > 0);
const _: () = assert!(
    VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS[VT_ENCODED_OUTPUT_SIZE_CLASS_COUNT - 1]
        >= VT_ENCODED_OUTPUT_RETAINABLE_PROGRESS_SLOTS_MIN
);
const _: () = assert!(
    VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS[0]
        + VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS[1]
        + VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS[2]
        == VT_ENCODED_OUTPUT_POOL_CAPACITY
);
const _: () =
    assert!(VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[0] < VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[1]);
const _: () =
    assert!(VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[1] < VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[2]);
const _: () = assert!(
    VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[VT_ENCODED_OUTPUT_SIZE_CLASS_COUNT - 1]
        == VT_ENCODED_OUTPUT_UPWARD_ADMISSION_BYTES_MAX
);
const _: () = assert!(VT_ENCODED_OUTPUT_RESIDENT_BYTES_MAX == 24 * 1024 * 1024);
const KVT_INVALID_SESSION_ERR: OsStatus = -12903;
const VT_SURFACE_SLOT_CAPACITY: usize = IOSURFACE_SLOT_CAPACITY;

pub const VT_BITRATE_BPS_MIN: u32 = 8_000;
pub const VT_BITRATE_BPS_MAX: u32 = 100_000_000;
pub const VT_BITRATE_BPS_DEFAULT: u32 = 2_000_000;

const VT_DATA_RATE_WINDOW_SECONDS: i32 = 1;
const VT_MAX_KEYFRAME_INTERVAL: i32 = i32::MAX;
const VT_BITS_PER_BYTE: u32 = 8;
const VT_FRAME_QP_MAX: i32 = 51;

const KCM_TIME_INVALID: CmTime = CmTime {
    value: 0,
    timescale: 0,
    flags: 0,
    epoch: 0,
};

#[repr(C)]
#[derive(Copy, Clone)]
struct OsCmTime {
    value: i64,
    timescale: i32,
    flags: u32,
    epoch: i64,
}

#[link(name = "CoreFoundation", kind = "framework")]
unsafe extern "C" {
    static kCFAllocatorDefault: CfAllocatorRef;
    static kCFBooleanTrue: CfBooleanRef;
    static kCFBooleanFalse: CfBooleanRef;
    static kCFTypeDictionaryKeyCallBacks: c_void;
    static kCFTypeDictionaryValueCallBacks: c_void;
    static kCFTypeArrayCallBacks: c_void;
    fn CFNumberCreate(
        allocator: CfAllocatorRef,
        the_type: isize,
        value_ptr: *const c_void,
    ) -> CfNumberRef;
    fn CFNumberGetValue(number: CfNumberRef, the_type: isize, value_ptr: *mut c_void) -> u8;
    fn CFDictionaryCreate(
        allocator: CfAllocatorRef,
        keys: *const *const c_void,
        values: *const *const c_void,
        num_values: isize,
        key_callbacks: *const c_void,
        value_callbacks: *const c_void,
    ) -> CfDictionaryRef;
    fn CFDictionaryGetValue(dict: CfDictionaryRef, key: *const c_void) -> *const c_void;
    fn CFArrayCreate(
        allocator: CfAllocatorRef,
        values: *const *const c_void,
        num_values: isize,
        callbacks: *const c_void,
    ) -> CfArrayRef;
    fn CFArrayGetCount(array: CfArrayRef) -> isize;
    fn CFArrayGetValueAtIndex(array: CfArrayRef, index: isize) -> *const c_void;
    fn CFBooleanGetValue(boolean: CfBooleanRef) -> u8;
    fn CFRetain(cf: *const c_void) -> *const c_void;
    fn CFRelease(cf: *const c_void);
}

#[link(name = "CoreVideo", kind = "framework")]
unsafe extern "C" {
    static kCVImageBufferColorPrimaries_ITU_R_709_2: CfStringRef;
    static kCVImageBufferTransferFunction_ITU_R_709_2: CfStringRef;
    static kCVImageBufferTransferFunction_sRGB: CfStringRef;
    static kCVImageBufferYCbCrMatrix_ITU_R_709_2: CfStringRef;
}

#[link(name = "CoreVideo", kind = "framework")]
unsafe extern "C" {
    fn CVPixelBufferCreateWithIOSurface(
        allocator: CfAllocatorRef,
        surface: IoSurfaceRef,
        pixel_buffer_attributes: CfDictionaryRef,
        pixel_buffer_out: *mut CvPixelBufferRef,
    ) -> i32;
    fn CVPixelBufferGetHeight(buffer: CvPixelBufferRef) -> usize;
    fn CVPixelBufferGetPixelFormatType(buffer: CvPixelBufferRef) -> u32;
    fn CVPixelBufferGetWidth(buffer: CvPixelBufferRef) -> usize;
    fn CVPixelBufferRelease(buffer: CvPixelBufferRef);
}

type CmFormatDescriptionRef = *mut c_void;

#[link(name = "CoreMedia", kind = "framework")]
unsafe extern "C" {
    static kCMSampleAttachmentKey_NotSync: CfStringRef;
    static kCMSampleAttachmentKey_IsDependedOnByOthers: CfStringRef;
    fn CMSampleBufferGetDataBuffer(sample_buffer: CmSampleBufferRef) -> CmBlockBufferRef;
    fn CMSampleBufferGetFormatDescription(
        sample_buffer: CmSampleBufferRef,
    ) -> CmFormatDescriptionRef;
    fn CMSampleBufferGetSampleAttachmentsArray(
        sample_buffer: CmSampleBufferRef,
        create_if_necessary: u8,
    ) -> CfArrayRef;
    fn CMVideoFormatDescriptionGetH264ParameterSetAtIndex(
        video_desc: CmFormatDescriptionRef,
        parameter_set_index: usize,
        parameter_set_pointer_out: *mut *const u8,
        parameter_set_size_out: *mut usize,
        parameter_set_count_out: *mut usize,
        nal_unit_header_length_out: *mut i32,
    ) -> OsStatus;
    fn CMVideoFormatDescriptionGetHEVCParameterSetAtIndex(
        video_desc: CmFormatDescriptionRef,
        parameter_set_index: usize,
        parameter_set_pointer_out: *mut *const u8,
        parameter_set_size_out: *mut usize,
        parameter_set_count_out: *mut usize,
        nal_unit_header_length_out: *mut i32,
    ) -> OsStatus;
    fn CMBlockBufferGetDataLength(block_buffer: CmBlockBufferRef) -> usize;
    fn CMBlockBufferCopyDataBytes(
        block_buffer: CmBlockBufferRef,
        offset_to_data: usize,
        data_length: usize,
        destination: *mut c_void,
    ) -> OsStatus;
}

#[link(name = "VideoToolbox", kind = "framework")]
unsafe extern "C" {
    static kVTCompressionPropertyKey_RealTime: CfStringRef;
    static kVTCompressionPropertyKey_ProfileLevel: CfStringRef;
    static kVTProfileLevel_H264_High_AutoLevel: CfStringRef;
    static kVTCompressionPropertyKey_AverageBitRate: CfStringRef;
    static kVTCompressionPropertyKey_DataRateLimits: CfStringRef;
    static kVTCompressionPropertyKey_ExpectedFrameRate: CfStringRef;
    static kVTCompressionPropertyKey_MaxKeyFrameInterval: CfStringRef;
    static kVTCompressionPropertyKey_AllowFrameReordering: CfStringRef;
    static kVTCompressionPropertyKey_MaxAllowedFrameQP: CfStringRef;
    static kVTCompressionPropertyKey_ColorPrimaries: CfStringRef;
    static kVTCompressionPropertyKey_TransferFunction: CfStringRef;
    static kVTCompressionPropertyKey_YCbCrMatrix: CfStringRef;
    static kVTVideoEncoderSpecification_EnableLowLatencyRateControl: CfStringRef;
    static kVTEncodeFrameOptionKey_ForceKeyFrame: CfStringRef;
    static kVTCompressionPropertyKey_EnableLTR: CfStringRef;
    static kVTCompressionPropertyKey_BaseLayerFrameRateFraction: CfStringRef;
    static kVTEncodeFrameOptionKey_ForceLTRRefresh: CfStringRef;
    static kVTEncodeFrameOptionKey_AcknowledgedLTRTokens: CfStringRef;
    static kVTSampleAttachmentKey_RequireLTRAcknowledgementToken: CfStringRef;
    static kVTVideoEncoderSpecification_RequireHardwareAcceleratedVideoEncoder: CfStringRef;
    fn VTCompressionSessionCreate(
        allocator: CfAllocatorRef,
        width: i32,
        height: i32,
        codec_type: u32,
        encoder_specification: CfDictionaryRef,
        source_image_buffer_attributes: CfDictionaryRef,
        compressed_data_allocator: CfAllocatorRef,
        output_callback: Option<VtCompressionOutputCallback>,
        output_callback_refcon: *mut c_void,
        session_out: *mut VtCompressionSessionRef,
    ) -> OsStatus;
    fn VTCompressionSessionEncodeFrame(
        session: VtCompressionSessionRef,
        image_buffer: CvPixelBufferRef,
        presentation_time_stamp: CmTime,
        duration: CmTime,
        frame_properties: CfDictionaryRef,
        source_frame_refcon: *mut c_void,
        info_flags_out: *mut u32,
    ) -> OsStatus;
    fn VTCompressionSessionCompleteFrames(
        session: VtCompressionSessionRef,
        complete_until: CmTime,
    ) -> OsStatus;
    fn VTCompressionSessionInvalidate(session: VtCompressionSessionRef);
    fn VTCompressionSessionPrepareToEncodeFrames(session: VtCompressionSessionRef) -> OsStatus;
    fn VTSessionSetProperty(
        session: *mut c_void,
        property_key: CfStringRef,
        property_value: *const c_void,
    ) -> OsStatus;
    fn VTPixelTransferSessionCreate(
        allocator: CfAllocatorRef,
        session_out: *mut VtPixelTransferSessionRef,
    ) -> OsStatus;
    fn VTPixelTransferSessionTransferImage(
        session: VtPixelTransferSessionRef,
        source: CvPixelBufferRef,
        destination: CvPixelBufferRef,
    ) -> OsStatus;
    fn VTPixelTransferSessionInvalidate(session: VtPixelTransferSessionRef);
}

type VtCompressionOutputCallback = unsafe extern "C" fn(
    output_callback_refcon: *mut c_void,
    source_frame_refcon: *mut c_void,
    status: OsStatus,
    info_flags: u32,
    sample_buffer: CmSampleBufferRef,
);

fn invalidate_compression_session(session: NonNull<c_void>) {
    unsafe { VTCompressionSessionInvalidate(session.as_ptr()) };
}

fn release_invalidated_compression_session(session: NonNull<c_void>) {
    unsafe { CFRelease(session.as_ptr()) };
}

fn release_compression_session(session: NonNull<c_void>) {
    invalidate_compression_session(session);
    release_invalidated_compression_session(session);
}

fn runtime_property_error(error: EncoderError) -> EncoderError {
    match error {
        EncoderError::SessionInitFailed { vendor, status }
            if status == KVT_INVALID_SESSION_ERR as i64 =>
        {
            EncoderError::ResourceLost { vendor, status }
        }
        EncoderError::SessionInitFailed { vendor, status } => {
            EncoderError::EncodeFailed { vendor, status }
        }
        error => error,
    }
}

fn vt_codec_type(codec: HardwareEncodeCodec) -> u32 {
    match codec {
        HardwareEncodeCodec::H264 => KCM_VIDEO_CODEC_TYPE_H264,
        HardwareEncodeCodec::H265 => KCM_VIDEO_CODEC_TYPE_HEVC,
    }
}

fn cf_num_i32(v: i32) -> CfNumberRef {
    let ptr: *const i32 = &v;
    unsafe {
        CFNumberCreate(
            kCFAllocatorDefault,
            KCF_NUMBER_SINT32_TYPE,
            ptr as *const c_void,
        )
    }
}

fn cf_num_f64(value: f64) -> CfNumberRef {
    let ptr: *const f64 = &value;
    unsafe {
        CFNumberCreate(
            kCFAllocatorDefault,
            KCF_NUMBER_FLOAT64_TYPE,
            ptr as *const c_void,
        )
    }
}

fn apply_base_layer_fraction(session: *mut c_void) -> bool {
    assert!(!session.is_null(), "base layer session non-null");
    let key: *const c_void = unsafe { kVTCompressionPropertyKey_BaseLayerFrameRateFraction };
    if key.is_null() {
        return false;
    }
    let fraction = cf_num_f64(VT_BASE_LAYER_FRAME_RATE_FRACTION);
    if fraction.is_null() {
        return false;
    }
    let status = unsafe { VTSessionSetProperty(session, key, fraction) };
    unsafe { CFRelease(fraction) };
    status == NOERR
}

fn cf_num_i64(value: i64) -> CfNumberRef {
    let ptr: *const i64 = &value;
    unsafe {
        CFNumberCreate(
            kCFAllocatorDefault,
            KCF_NUMBER_SINT64_TYPE,
            ptr as *const c_void,
        )
    }
}

fn apply_enable_ltr(session: *mut c_void, enabled: bool) -> Result<(), EncoderError> {
    assert!(!session.is_null(), "enable-ltr session non-null");
    let key: *const c_void = unsafe { kVTCompressionPropertyKey_EnableLTR };
    if key.is_null() {
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-enable-ltr",
            status: -1,
        });
    }
    let value: *const c_void = if enabled {
        unsafe { kCFBooleanTrue }
    } else {
        unsafe { kCFBooleanFalse }
    };
    set_session_property(session, key, value, "vt-compression-enable-ltr")
}

fn frame_properties_error() -> EncoderError {
    EncoderError::EncodeFailed {
        vendor: "vt-compression-frame-properties",
        status: -1,
    }
}

fn build_acknowledged_tokens_array(tokens: &[i64]) -> Result<CfArrayRef, EncoderError> {
    assert!(
        tokens.len() <= LTR_ACKNOWLEDGED_TOKENS_MAX,
        "acknowledged tokens bounded"
    );
    let mut numbers: [*const c_void; LTR_ACKNOWLEDGED_TOKENS_MAX] =
        [ptr::null(); LTR_ACKNOWLEDGED_TOKENS_MAX];
    let mut count = 0usize;
    for token in tokens.iter().take(LTR_ACKNOWLEDGED_TOKENS_MAX) {
        let number = cf_num_i64(*token);
        if number.is_null() {
            for existing in numbers.iter().take(count) {
                unsafe { CFRelease(*existing) };
            }
            return Err(frame_properties_error());
        }
        numbers[count] = number;
        count += 1;
    }
    if count == 0 {
        return Ok(ptr::null());
    }
    let array = unsafe {
        CFArrayCreate(
            kCFAllocatorDefault,
            numbers.as_ptr(),
            count as isize,
            &kCFTypeArrayCallBacks,
        )
    };
    for number in numbers.iter().take(count) {
        unsafe { CFRelease(*number) };
    }
    if array.is_null() {
        return Err(frame_properties_error());
    }
    Ok(array)
}

fn compression_frame_properties(
    force_keyframe: bool,
    ltr_refresh: bool,
    acknowledged_tokens: &[i64],
) -> Result<CfDictionaryRef, EncoderError> {
    if force_keyframe {
        assert!(
            !ltr_refresh,
            "keyframe and LTR refresh are mutually exclusive"
        );
    }
    let mut keys: [*const c_void; 2] = [ptr::null(); 2];
    let mut values: [*const c_void; 2] = [ptr::null(); 2];
    let mut count = 0usize;
    let mode_key: Option<*const c_void> = if force_keyframe {
        Some(unsafe { kVTEncodeFrameOptionKey_ForceKeyFrame })
    } else if ltr_refresh {
        Some(unsafe { kVTEncodeFrameOptionKey_ForceLTRRefresh })
    } else {
        None
    };
    if let Some(mode_key) = mode_key {
        if mode_key.is_null() {
            return Err(frame_properties_error());
        }
        let true_value: *const c_void = unsafe { kCFBooleanTrue };
        if true_value.is_null() {
            return Err(frame_properties_error());
        }
        keys[count] = mode_key;
        values[count] = true_value;
        count += 1;
    }
    let acked_array = build_acknowledged_tokens_array(acknowledged_tokens)?;
    let acked_key: *const c_void = unsafe { kVTEncodeFrameOptionKey_AcknowledgedLTRTokens };
    if !acked_array.is_null() {
        if acked_key.is_null() {
            unsafe { CFRelease(acked_array) };
            return Err(frame_properties_error());
        }
        keys[count] = acked_key;
        values[count] = acked_array;
        count += 1;
    }
    if count == 0 {
        return Ok(ptr::null());
    }
    let dict = unsafe {
        CFDictionaryCreate(
            kCFAllocatorDefault,
            keys.as_ptr(),
            values.as_ptr(),
            count as isize,
            &kCFTypeDictionaryKeyCallBacks,
            &kCFTypeDictionaryValueCallBacks,
        )
    };
    if !acked_array.is_null() {
        unsafe { CFRelease(acked_array) };
    }
    if dict.is_null() {
        return Err(frame_properties_error());
    }
    Ok(dict)
}

fn release_frame_properties(properties: CfDictionaryRef) {
    if !properties.is_null() {
        unsafe { CFRelease(properties) };
    }
}

struct CompressionFrameProperties {
    ordinary: CfDictionaryRef,
    force_keyframe: CfDictionaryRef,
    ltr_refresh: CfDictionaryRef,
}

impl CompressionFrameProperties {
    fn try_new(ltr_enabled: bool, acknowledged_tokens: &[i64]) -> Result<Self, EncoderError> {
        let ordinary = compression_frame_properties(false, false, acknowledged_tokens)?;
        let force_keyframe = match compression_frame_properties(true, false, acknowledged_tokens) {
            Ok(properties) => properties,
            Err(error) => {
                release_frame_properties(ordinary);
                return Err(error);
            }
        };
        let ltr_refresh = if ltr_enabled {
            match compression_frame_properties(false, true, acknowledged_tokens) {
                Ok(properties) => properties,
                Err(error) => {
                    release_frame_properties(ordinary);
                    release_frame_properties(force_keyframe);
                    return Err(error);
                }
            }
        } else {
            ptr::null()
        };
        assert!(!force_keyframe.is_null(), "keyframe properties non-null");
        if ltr_enabled {
            assert!(
                !ltr_refresh.is_null(),
                "LTR properties non-null when enabled"
            );
        }
        Ok(Self {
            ordinary,
            force_keyframe,
            ltr_refresh,
        })
    }

    fn select(&self, force_keyframe: bool, ltr_refresh: bool) -> CfDictionaryRef {
        if force_keyframe {
            assert!(
                !ltr_refresh,
                "keyframe and LTR refresh are mutually exclusive"
            );
        }
        if force_keyframe {
            assert!(!self.force_keyframe.is_null());
            return self.force_keyframe;
        }
        if ltr_refresh {
            assert!(!self.ltr_refresh.is_null());
            return self.ltr_refresh;
        }
        self.ordinary
    }
}

impl Drop for CompressionFrameProperties {
    fn drop(&mut self) {
        release_frame_properties(self.ordinary);
        release_frame_properties(self.force_keyframe);
        release_frame_properties(self.ltr_refresh);
    }
}

fn source_pixel_format(range: ColorRange) -> u32 {
    match range {
        ColorRange::Limited => CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE,
        ColorRange::Full => CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE,
    }
}

fn source_image_buffer_attributes(
    dims: EncoderDims,
    range: ColorRange,
) -> objc2_core_foundation::CFRetained<
    objc2_core_foundation::CFDictionary<
        objc2_core_foundation::CFString,
        objc2_core_foundation::CFType,
    >,
> {
    use objc2_core_foundation::{CFDictionary, CFNumber, CFString, CFType};
    use objc2_core_video::{
        kCVPixelBufferHeightKey, kCVPixelBufferIOSurfacePropertiesKey,
        kCVPixelBufferPixelFormatTypeKey, kCVPixelBufferWidthKey,
    };
    let width = CFNumber::new_i32(i32::try_from(dims.width).expect("validated width fits i32"));
    let height = CFNumber::new_i32(i32::try_from(dims.height).expect("validated height fits i32"));
    let format = CFNumber::new_i64(i64::from(source_pixel_format(range)));
    let surface = CFDictionary::<CFString, CFType>::from_slices(&[], &[]);
    let keys: [&CFString; 4] = unsafe {
        [
            kCVPixelBufferWidthKey,
            kCVPixelBufferHeightKey,
            kCVPixelBufferPixelFormatTypeKey,
            kCVPixelBufferIOSurfacePropertiesKey,
        ]
    };
    let values: [&CFType; 4] = [&width, &height, &format, &surface];
    CFDictionary::<CFString, CFType>::from_slices(&keys, &values)
}

fn required_low_latency_encoder_spec() -> Result<CfDictionaryRef, EncoderError> {
    let low_latency_key: *const c_void =
        unsafe { kVTVideoEncoderSpecification_EnableLowLatencyRateControl };
    let hardware_key: *const c_void =
        unsafe { kVTVideoEncoderSpecification_RequireHardwareAcceleratedVideoEncoder };
    let value: *const c_void = unsafe { kCFBooleanTrue };
    if low_latency_key.is_null() {
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-encoder-specification",
            status: -1,
        });
    }
    if hardware_key.is_null() {
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-encoder-specification",
            status: -1,
        });
    }
    if value.is_null() {
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-encoder-specification",
            status: -1,
        });
    }
    let keys = [low_latency_key, hardware_key];
    let values = [value, value];
    let specification = unsafe {
        CFDictionaryCreate(
            kCFAllocatorDefault,
            keys.as_ptr(),
            values.as_ptr(),
            2,
            &kCFTypeDictionaryKeyCallBacks,
            &kCFTypeDictionaryValueCallBacks,
        )
    };
    if specification.is_null() {
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-encoder-specification",
            status: -1,
        });
    }
    Ok(specification)
}

fn set_session_property(
    session: *mut c_void,
    key: CfStringRef,
    value: *const c_void,
    vendor: &'static str,
) -> Result<(), EncoderError> {
    assert!(!session.is_null(), "property session non-null");
    assert!(!key.is_null(), "property key non-null");
    assert!(!value.is_null(), "property value non-null");
    let status = unsafe { VTSessionSetProperty(session, key, value) };
    if status != NOERR {
        return Err(EncoderError::SessionInitFailed {
            vendor,
            status: status as i64,
        });
    }
    Ok(())
}

fn apply_bitrate(session: *mut c_void, bitrate_bps: u32) -> Result<(), EncoderError> {
    assert!(!session.is_null(), "bitrate session non-null");
    assert!(bitrate_bps >= VT_BITRATE_BPS_MIN, "bitrate >= min");
    assert!(bitrate_bps <= VT_BITRATE_BPS_MAX, "bitrate <= max");
    let average = cf_num_i32(bitrate_bps as i32);
    if average.is_null() {
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-bitrate",
            status: -1,
        });
    }
    let status =
        unsafe { VTSessionSetProperty(session, kVTCompressionPropertyKey_AverageBitRate, average) };
    unsafe { CFRelease(average) };
    if status != NOERR {
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-bitrate",
            status: status as i64,
        });
    }
    apply_data_rate_limits(session, bitrate_bps)
}

fn data_rate_limit_bytes(bitrate_bps: u32) -> i32 {
    (bitrate_bps / VT_BITS_PER_BYTE) as i32
}

fn apply_data_rate_limits(session: *mut c_void, bitrate_bps: u32) -> Result<(), EncoderError> {
    assert!(!session.is_null(), "data rate session non-null");
    let bytes_per_window = data_rate_limit_bytes(bitrate_bps);
    let num_bytes = cf_num_i32(bytes_per_window);
    let num_seconds = cf_num_i32(VT_DATA_RATE_WINDOW_SECONDS);
    if num_bytes.is_null() {
        if !num_seconds.is_null() {
            unsafe { CFRelease(num_seconds) };
        }
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-data-rate-limits",
            status: -1,
        });
    }
    if num_seconds.is_null() {
        unsafe { CFRelease(num_bytes) };
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-data-rate-limits",
            status: -1,
        });
    }
    let values: [*const c_void; 2] = [num_bytes, num_seconds];
    let array = unsafe {
        CFArrayCreate(
            kCFAllocatorDefault,
            values.as_ptr(),
            2,
            &kCFTypeArrayCallBacks,
        )
    };
    unsafe {
        CFRelease(num_bytes);
        CFRelease(num_seconds);
    }
    if array.is_null() {
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-data-rate-limits",
            status: -1,
        });
    }
    let status = set_session_property(
        session,
        unsafe { kVTCompressionPropertyKey_DataRateLimits },
        array,
        "vt-compression-data-rate-limits",
    );
    unsafe { CFRelease(array) };
    status
}

fn apply_max_frame_qp(session: *mut c_void) -> Result<(), EncoderError> {
    assert!(!session.is_null(), "max frame qp session non-null");
    let qp = cf_num_i32(VT_FRAME_QP_MAX);
    if qp.is_null() {
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-max-frame-qp",
            status: -1,
        });
    }
    let status = set_session_property(
        session,
        unsafe { kVTCompressionPropertyKey_MaxAllowedFrameQP },
        qp,
        "vt-compression-max-frame-qp",
    );
    unsafe { CFRelease(qp) };
    status
}

fn apply_keyframe_interval(
    session: *mut c_void,
    keyframe_gop_frames: Option<u32>,
) -> Result<(), EncoderError> {
    assert!(!session.is_null(), "keyframe interval session non-null");
    let interval_frames = keyframe_gop_frames.unwrap_or(VT_MAX_KEYFRAME_INTERVAL as u32);
    assert!(interval_frames > 0, "keyframe interval positive");
    assert!(
        interval_frames <= VT_MAX_KEYFRAME_INTERVAL as u32,
        "keyframe interval fits VideoToolbox"
    );
    let interval = cf_num_i32(interval_frames as i32);
    if interval.is_null() {
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-keyframe-interval",
            status: -1,
        });
    }
    let status = set_session_property(
        session,
        unsafe { kVTCompressionPropertyKey_MaxKeyFrameInterval },
        interval,
        "vt-compression-keyframe-interval",
    );
    unsafe { CFRelease(interval) };
    status
}

pub fn videotoolbox_color_supported(color: ColorMetadata) -> bool {
    if color.primaries != ColorPrimaries::Bt709 {
        return false;
    }
    if !matches!(color.transfer, ColorTransfer::Bt709 | ColorTransfer::Srgb) {
        return false;
    }
    if color.matrix != ColorMatrix::Bt709 {
        return false;
    }
    matches!(color.range, ColorRange::Limited | ColorRange::Full)
}

fn apply_color_signaling(session: *mut c_void, color: ColorMetadata) -> Result<(), EncoderError> {
    assert!(!session.is_null(), "color session non-null");
    if !videotoolbox_color_supported(color) {
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-color",
            status: -1,
        });
    }
    let primaries: *const c_void = unsafe { kCVImageBufferColorPrimaries_ITU_R_709_2 };
    let transfer: *const c_void = match color.transfer {
        ColorTransfer::Bt709 => unsafe { kCVImageBufferTransferFunction_ITU_R_709_2 },
        ColorTransfer::Srgb => unsafe { kCVImageBufferTransferFunction_sRGB },
        _ => unreachable!("validated VideoToolbox transfer function"),
    };
    let matrix: *const c_void = unsafe { kCVImageBufferYCbCrMatrix_ITU_R_709_2 };
    set_session_property(
        session,
        unsafe { kVTCompressionPropertyKey_ColorPrimaries },
        primaries,
        "vt-compression-color-primaries",
    )?;
    set_session_property(
        session,
        unsafe { kVTCompressionPropertyKey_TransferFunction },
        transfer,
        "vt-compression-transfer-function",
    )?;
    set_session_property(
        session,
        unsafe { kVTCompressionPropertyKey_YCbCrMatrix },
        matrix,
        "vt-compression-ycbcr-matrix",
    )
}

pub struct VtPixelTransfer {
    session: NonNull<c_void>,
}

unsafe impl Send for VtPixelTransfer {}

impl VtPixelTransfer {
    pub fn new() -> Result<Self, EncoderError> {
        let mut raw: VtPixelTransferSessionRef = ptr::null_mut();
        let status = unsafe { VTPixelTransferSessionCreate(kCFAllocatorDefault, &mut raw) };
        if status != NOERR {
            if !raw.is_null() {
                unsafe { VTPixelTransferSessionInvalidate(raw) };
                unsafe { CFRelease(raw) };
            }
            return Err(EncoderError::SessionInitFailed {
                vendor: "vt-pixel-transfer",
                status: status as i64,
            });
        }
        let session = NonNull::new(raw).ok_or(EncoderError::SessionInitFailed {
            vendor: "vt-pixel-transfer",
            status: -1,
        })?;
        assert!(
            session.as_ptr() as usize != 0,
            "transfer session non-null after create"
        );
        Ok(Self { session })
    }

    pub fn transfer(
        &self,
        source: &CVPixelBuffer,
        destination: &CVPixelBuffer,
    ) -> Result<(), EncoderError> {
        let source = cv_pixel_buffer_ref(source);
        let destination = cv_pixel_buffer_ref(destination);
        assert!(!source.is_null(), "source pixel buffer non-null");
        assert!(!destination.is_null(), "destination pixel buffer non-null");
        let status = unsafe {
            VTPixelTransferSessionTransferImage(self.session.as_ptr(), source, destination)
        };
        if status != NOERR {
            return Err(EncoderError::EncodeFailed {
                vendor: "vt-pixel-transfer",
                status: status as i64,
            });
        }
        Ok(())
    }
}

impl Drop for VtPixelTransfer {
    fn drop(&mut self) {
        let p = self.session.as_ptr();
        unsafe { VTPixelTransferSessionInvalidate(p) };
        unsafe { CFRelease(p) };
    }
}

struct VtEncodedOutputPool {
    free: [ArrayQueue<BytesMut>; VT_ENCODED_OUTPUT_SIZE_CLASS_COUNT],
    in_flight: [ArrayQueue<Bytes>; VT_ENCODED_OUTPUT_SIZE_CLASS_COUNT],
}

impl VtEncodedOutputPool {
    fn new() -> Arc<Self> {
        let free = std::array::from_fn(|size_class| {
            let slot_count = VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS[size_class];
            let slot_capacity = VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[size_class];
            let slots = ArrayQueue::new(slot_count);
            for _ in 0..slot_count {
                let buffer = allocate_shared_output_buffer(slot_capacity);
                let stored = slots.push(buffer);
                assert!(
                    stored.is_ok(),
                    "VideoToolbox output size class stores every slot once"
                );
            }
            assert_eq!(slots.len(), slot_count);
            slots
        });
        let in_flight = std::array::from_fn(|size_class| {
            ArrayQueue::new(VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS[size_class])
        });
        assert_eq!(VT_ENCODED_OUTPUT_RESIDENT_BYTES_MAX, 24 * 1024 * 1024);
        Arc::new(Self { free, in_flight })
    }

    fn try_acquire(self: &Arc<Self>, output_len: usize) -> Option<VtEncodedOutputBuffer> {
        let minimum_size_class = encoded_output_size_class(output_len);
        let maximum_size_class = VT_ENCODED_OUTPUT_SIZE_CLASS_COUNT - 1;
        assert!(minimum_size_class <= maximum_size_class);
        for size_class in minimum_size_class..=maximum_size_class {
            if let Some(buffer) = self.free[size_class].pop() {
                return Some(VtEncodedOutputBuffer::new(
                    buffer,
                    size_class,
                    Arc::clone(self),
                ));
            }
            if let Some(buffer) = self.try_reclaim(size_class) {
                return Some(VtEncodedOutputBuffer::new(
                    buffer,
                    size_class,
                    Arc::clone(self),
                ));
            }
        }
        None
    }

    fn try_reclaim(&self, size_class: usize) -> Option<BytesMut> {
        assert!(size_class < VT_ENCODED_OUTPUT_SIZE_CLASS_COUNT);
        let tracker_count = self.in_flight[size_class].len();
        assert!(tracker_count <= VT_ENCODED_OUTPUT_SIZE_CLASS_SLOTS[size_class]);
        for _ in 0..tracker_count {
            let data = self.in_flight[size_class]
                .pop()
                .expect("tracked VideoToolbox output remains queued");
            match data.try_into_mut() {
                Ok(mut buffer) => {
                    buffer.clear();
                    assert_eq!(
                        buffer.capacity(),
                        VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[size_class]
                    );
                    return Some(buffer);
                }
                Err(data) => {
                    let stored = self.in_flight[size_class].push(data);
                    assert!(
                        stored.is_ok(),
                        "VideoToolbox output size class tracker remains bounded"
                    );
                }
            }
        }
        None
    }

    fn retain_finished(&self, size_class: usize, data: Bytes) {
        assert!(size_class < VT_ENCODED_OUTPUT_SIZE_CLASS_COUNT);
        assert!(!data.is_empty());
        assert!(data.len() <= VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[size_class]);
        let stored = self.in_flight[size_class].push(data);
        assert!(
            stored.is_ok(),
            "VideoToolbox output size class conserves every slot"
        );
    }

    fn release(&self, size_class: usize, mut buffer: BytesMut) {
        assert!(size_class < VT_ENCODED_OUTPUT_SIZE_CLASS_COUNT);
        buffer.clear();
        assert_eq!(
            buffer.capacity(),
            VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[size_class]
        );
        let stored = self.free[size_class].push(buffer);
        assert!(
            stored.is_ok(),
            "VideoToolbox output size class accepts its owned slot"
        );
    }
}

fn encoded_output_size_class(output_len: usize) -> usize {
    assert!(output_len > 0);
    assert!(output_len <= VT_ENCODED_OUTPUT_UPWARD_ADMISSION_BYTES_MAX);
    VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES
        .iter()
        .position(|size_class_bytes| output_len <= *size_class_bytes)
        .expect("maximum VideoToolbox output size class admits every bounded access unit")
}

fn allocate_shared_output_buffer(slot_capacity: usize) -> BytesMut {
    assert!(slot_capacity > 0);
    assert!(slot_capacity <= VT_ENCODED_OUTPUT_UPWARD_ADMISSION_BYTES_MAX);
    let mut allocation = BytesMut::with_capacity(slot_capacity);
    let buffer = allocation.split_off(0);
    assert_eq!(allocation.capacity(), 0);
    drop(allocation);
    assert_eq!(buffer.capacity(), slot_capacity);
    buffer
}

struct VtEncodedOutputBuffer {
    buffer: Option<BytesMut>,
    size_class: usize,
    pool: Arc<VtEncodedOutputPool>,
}

impl VtEncodedOutputBuffer {
    fn new(mut buffer: BytesMut, size_class: usize, pool: Arc<VtEncodedOutputPool>) -> Self {
        assert!(size_class < VT_ENCODED_OUTPUT_SIZE_CLASS_COUNT);
        buffer.clear();
        assert!(buffer.is_empty(), "acquired output buffer empty");
        assert_eq!(
            buffer.capacity(),
            VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[size_class]
        );
        Self {
            buffer: Some(buffer),
            size_class,
            pool,
        }
    }

    fn buffer_mut(&mut self) -> &mut BytesMut {
        self.buffer
            .as_mut()
            .expect("output buffer storage remains owned")
    }

    fn finish(mut self) -> Bytes {
        let buffer = self
            .buffer
            .take()
            .expect("finished output buffer retains storage");
        assert!(!buffer.is_empty(), "finished output buffer non-empty");
        assert!(buffer.len() <= VT_ENCODED_OUTPUT_SIZE_CLASS_BYTES[self.size_class]);
        let data = buffer.freeze();
        self.pool.retain_finished(self.size_class, data.clone());
        data
    }
}

impl Drop for VtEncodedOutputBuffer {
    fn drop(&mut self) {
        if let Some(buffer) = self.buffer.take() {
            self.pool.release(self.size_class, buffer);
        }
    }
}

struct CompletedSample {
    sample_buffer: NonNull<c_void>,
    block_length: usize,
    pts_us: u64,
}

unsafe impl Send for CompletedSample {}

impl CompletedSample {
    fn retain(sample_buffer: CmSampleBufferRef, pts_us: u64) -> Option<Self> {
        let sample_buffer = NonNull::new(sample_buffer)?;
        let block = unsafe { CMSampleBufferGetDataBuffer(sample_buffer.as_ptr()) };
        if block.is_null() {
            return None;
        }
        let block_length = unsafe { CMBlockBufferGetDataLength(block) };
        if block_length == 0 {
            return None;
        }
        if block_length > MAX_ENCODED_ACCESS_UNIT_BYTES {
            return None;
        }
        let retained = unsafe { CFRetain(sample_buffer.as_ptr()) };
        let retained = NonNull::new(retained as *mut c_void)?;
        assert_eq!(
            retained, sample_buffer,
            "CFRetain preserves sample identity"
        );
        Some(Self {
            sample_buffer: retained,
            block_length,
            pts_us,
        })
    }
}

impl Drop for CompletedSample {
    fn drop(&mut self) {
        unsafe { CFRelease(self.sample_buffer.as_ptr()) };
    }
}

enum VtCompletionEvent {
    Completed(CompletedSample),
    Dropped { pts_us: u64 },
    Failed { pts_us: u64 },
}

enum CompletedFrame {
    Sample(CompletedSample),
    Dropped { pts_us: u64 },
}

impl CompletedFrame {
    fn pts_us(&self) -> u64 {
        match self {
            Self::Sample(sample) => sample.pts_us,
            Self::Dropped { pts_us } => *pts_us,
        }
    }
}

struct CompletionRing {
    entries: [Option<CompletedFrame>; VT_COMPLETION_RING_CAPACITY],
    head: usize,
    len: usize,
}

impl CompletionRing {
    fn new() -> Self {
        Self {
            entries: std::array::from_fn(|_| None),
            head: 0,
            len: 0,
        }
    }

    fn try_push(&mut self, item: CompletedFrame) -> bool {
        if self.len >= VT_COMPLETION_RING_CAPACITY {
            return false;
        }
        let idx = (self.head + self.len) % VT_COMPLETION_RING_CAPACITY;
        assert!(
            self.entries[idx].is_none(),
            "completion slot free before push"
        );
        self.entries[idx] = Some(item);
        self.len += 1;
        assert!(
            self.len <= VT_COMPLETION_RING_CAPACITY,
            "completion ring bounded"
        );
        true
    }

    fn pop(&mut self) -> Option<CompletedFrame> {
        if self.len == 0 {
            return None;
        }
        let item = self.entries[self.head]
            .take()
            .expect("occupied completion slot contains a sample");
        self.head = (self.head + 1) % VT_COMPLETION_RING_CAPACITY;
        self.len -= 1;
        if self.len == 0 {
            self.head = 0;
        }
        assert!(
            self.len <= VT_COMPLETION_RING_CAPACITY,
            "completion ring bounded after pop"
        );
        Some(item)
    }

    fn front(&self) -> Option<&CompletedFrame> {
        if self.len == 0 {
            return None;
        }
        Some(
            self.entries[self.head]
                .as_ref()
                .expect("occupied completion slot contains a sample"),
        )
    }

    fn len(&self) -> usize {
        self.len
    }

    fn remove_pts(&mut self, pts_us: u64) -> bool {
        let count = self.len;
        let mut removed = false;
        for _ in 0..count {
            let item = self
                .pop()
                .expect("completion ring length guarantees an item");
            if removed {
                assert!(
                    self.try_push(item),
                    "completion ring rotation preserves capacity"
                );
                continue;
            }
            if item.pts_us() == pts_us {
                removed = true;
                continue;
            }
            assert!(
                self.try_push(item),
                "completion ring rotation preserves capacity"
            );
        }
        assert!(self.len <= count, "completion removal cannot grow ring");
        removed
    }

    fn clear(&mut self) {
        for entry in &mut self.entries {
            *entry = None;
        }
        self.head = 0;
        self.len = 0;
    }
}

struct CompletionState {
    completed: CompletionRing,
    pending_pts: [Option<u64>; VT_COMPLETION_RING_CAPACITY],
    pending_len: usize,
}

impl CompletionState {
    fn reservation_count(&self) -> usize {
        assert_eq!(
            self.pending_len,
            self.pending_pts.iter().flatten().count(),
            "pending completion count exact"
        );
        self.pending_len
            .checked_add(self.completed.len())
            .expect("bounded completion reservations must not overflow")
    }

    fn reserve(&mut self, pts_us: u64) -> bool {
        if self.reservation_count() >= VT_COMPLETION_RING_CAPACITY {
            return false;
        }
        if self.pending_pts.contains(&Some(pts_us)) {
            return false;
        }
        let Some(index) = self.pending_pts.iter().position(Option::is_none) else {
            return false;
        };
        self.pending_pts[index] = Some(pts_us);
        self.pending_len += 1;
        assert!(self.reservation_count() <= VT_COMPLETION_RING_CAPACITY);
        true
    }

    fn take_pending(&mut self, pts_us: u64) -> bool {
        let Some(index) = self
            .pending_pts
            .iter()
            .position(|pending| *pending == Some(pts_us))
        else {
            return false;
        };
        self.pending_pts[index] = None;
        let count_before = self.pending_len;
        self.pending_len = self.pending_pts.iter().flatten().count();
        assert!(count_before > 0, "removed pending completion was counted");
        assert_eq!(
            self.pending_len + 1,
            count_before,
            "removing one pending completion decrements the count once"
        );
        true
    }

    fn cancel(&mut self, pts_us: u64) -> bool {
        if self.take_pending(pts_us) {
            return true;
        }
        self.completed.remove_pts(pts_us)
    }

    fn clear(&mut self) {
        self.pending_pts.fill(None);
        self.pending_len = 0;
        self.completed.clear();
    }

    fn clear_pending(&mut self) {
        self.pending_pts.fill(None);
        self.pending_len = 0;
    }
}

struct VtCallbackContext {
    completion_events: ArrayQueue<VtCompletionEvent>,
    callback_failed: AtomicBool,
    accepting: AtomicBool,
}

struct VtCompressionOutputRequest {
    callback_context: *mut c_void,
    source_frame_refcon: *mut c_void,
    status: OsStatus,
    info_flags: u32,
    sample_buffer: CmSampleBufferRef,
}

unsafe extern "C" fn vt_compression_output(
    output_callback_refcon: *mut c_void,
    source_frame_refcon: *mut c_void,
    status: OsStatus,
    info_flags: u32,
    sample_buffer: CmSampleBufferRef,
) {
    let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        deliver_vt_compression_output(VtCompressionOutputRequest {
            callback_context: output_callback_refcon,
            source_frame_refcon,
            status,
            info_flags,
            sample_buffer,
        });
    }));
    if result.is_ok() {
        return;
    }
    if output_callback_refcon.is_null() {
        return;
    }
    let ctx = unsafe { &*(output_callback_refcon as *const VtCallbackContext) };
    if ctx.accepting.load(Ordering::Acquire) {
        mark_callback_failed(ctx);
    }
}

fn deliver_vt_compression_output(request: VtCompressionOutputRequest) {
    let VtCompressionOutputRequest {
        callback_context,
        source_frame_refcon,
        status,
        info_flags,
        sample_buffer,
    } = request;
    if callback_context.is_null() {
        return;
    }
    let ctx = unsafe { &*(callback_context as *const VtCallbackContext) };
    if !ctx.accepting.load(Ordering::Acquire) {
        return;
    }
    if status != NOERR {
        record_vt_completion_failure(ctx, source_frame_refcon);
        return;
    }
    if info_flags & KVT_ENCODE_INFO_FRAME_DROPPED != 0 {
        record_vt_completion_drop(ctx, source_frame_refcon);
        return;
    }
    if sample_buffer.is_null() {
        record_vt_completion_failure(ctx, source_frame_refcon);
        return;
    }
    let pts_us = source_frame_refcon as usize as u64;
    let Some(completion) = CompletedSample::retain(sample_buffer, pts_us) else {
        record_vt_completion_failure(ctx, source_frame_refcon);
        return;
    };
    if ctx
        .completion_events
        .push(VtCompletionEvent::Completed(completion))
        .is_err()
    {
        mark_callback_failed(ctx);
    }
}

struct PreparedVtEncodedSample {
    block: CmBlockBufferRef,
    block_length: usize,
    nal_length_bytes: usize,
    parameter_sets: Option<ParameterSetsAnnexBLayout>,
    annex_b_length: usize,
    is_keyframe: bool,
    ltr_token: Option<i64>,
    temporal_id: Option<u8>,
}

enum VtEncodedSamplePreparationError {
    Invalid,
    OutputLimitExceeded { output_len: usize },
}

fn prepare_vt_encoded_sample(
    codec: HardwareEncodeCodec,
    ltr_enabled: bool,
    temporal_layers: bool,
    completion: &CompletedSample,
) -> Result<PreparedVtEncodedSample, VtEncodedSamplePreparationError> {
    let sample_buffer = completion.sample_buffer.as_ptr();
    assert!(!sample_buffer.is_null(), "sample buffer validated above");
    assert!(completion.block_length > 0, "sample block length positive");
    assert!(
        completion.block_length <= MAX_ENCODED_ACCESS_UNIT_BYTES,
        "sample block length bounded"
    );
    let block = unsafe { CMSampleBufferGetDataBuffer(sample_buffer) };
    if block.is_null() {
        return Err(VtEncodedSamplePreparationError::Invalid);
    }
    let len = completion.block_length;
    let format = unsafe { CMSampleBufferGetFormatDescription(sample_buffer) };
    if format.is_null() {
        return Err(VtEncodedSamplePreparationError::Invalid);
    }
    let parameter_probe = unsafe { parameter_set_at_index(codec, format, 0) }
        .ok_or(VtEncodedSamplePreparationError::Invalid)?;
    let nal_length_bytes = parameter_probe.nal_length_bytes;
    let is_keyframe = unsafe { sample_buffer_is_keyframe(sample_buffer) };
    let ltr_token = if ltr_enabled {
        unsafe { read_ltr_acknowledgement_token(sample_buffer) }
    } else {
        None
    };
    let temporal_id = temporal_layers.then(|| {
        let droppable = !is_keyframe && unsafe { sample_buffer_is_droppable(sample_buffer) };
        u8::from(droppable)
    });
    let parameter_sets = if is_keyframe {
        Some(
            unsafe { parameter_sets_annex_b_layout(codec, format, parameter_probe) }
                .ok_or(VtEncodedSamplePreparationError::Invalid)?,
        )
    } else {
        None
    };
    let parameter_sets_length = match parameter_sets.as_ref() {
        Some(layout) => layout.output_len,
        None => 0,
    };
    let annex_b_length =
        block_nals_annex_b_output_len(block, len, nal_length_bytes, parameter_sets_length)
            .ok_or(VtEncodedSamplePreparationError::Invalid)?;
    if annex_b_length == 0 {
        return Err(VtEncodedSamplePreparationError::Invalid);
    }
    if annex_b_length > VT_ENCODED_OUTPUT_UPWARD_ADMISSION_BYTES_MAX {
        return Err(VtEncodedSamplePreparationError::OutputLimitExceeded {
            output_len: annex_b_length,
        });
    }
    Ok(PreparedVtEncodedSample {
        block,
        block_length: len,
        nal_length_bytes,
        parameter_sets,
        annex_b_length,
        is_keyframe,
        ltr_token,
        temporal_id,
    })
}

fn encoded_bitstream_from_sample(
    completion: &CompletedSample,
    prepared: PreparedVtEncodedSample,
    mut output_buffer: VtEncodedOutputBuffer,
) -> Option<EncodedBitstream> {
    assert!(prepared.annex_b_length > 0);
    assert!(prepared.annex_b_length <= VT_ENCODED_OUTPUT_UPWARD_ADMISSION_BYTES_MAX);
    let annex_b = output_buffer.buffer_mut();
    assert!(prepared.annex_b_length <= annex_b.capacity());
    let parameter_sets_appended = match prepared.parameter_sets.as_ref() {
        Some(layout) => unsafe { append_parameter_sets_annex_b(layout, annex_b) },
        None => true,
    };
    if !parameter_sets_appended {
        return None;
    }
    if !append_block_nals_annex_b(
        prepared.block,
        prepared.block_length,
        prepared.nal_length_bytes,
        annex_b,
    ) {
        return None;
    }
    assert_eq!(
        annex_b.len(),
        prepared.annex_b_length,
        "VideoToolbox Annex-B preflight length exact"
    );
    let annex_b = output_buffer.finish();
    Some(
        EncodedBitstream::new(
            annex_b,
            completion.pts_us,
            completion.pts_us,
            prepared.is_keyframe,
        )
        .with_ltr_token(prepared.ltr_token)
        .with_temporal_id(prepared.temporal_id),
    )
}

fn record_vt_completion_failure(ctx: &VtCallbackContext, source_frame_refcon: *mut c_void) {
    let pts_us = source_frame_refcon as usize as u64;
    let queued = ctx
        .completion_events
        .push(VtCompletionEvent::Failed { pts_us })
        .is_ok();
    mark_callback_failed(ctx);
    if !queued {
        assert!(!ctx.accepting.load(Ordering::Acquire));
    }
}

fn record_vt_completion_drop(ctx: &VtCallbackContext, source_frame_refcon: *mut c_void) {
    let pts_us = source_frame_refcon as usize as u64;
    if ctx
        .completion_events
        .push(VtCompletionEvent::Dropped { pts_us })
        .is_err()
    {
        mark_callback_failed(ctx);
    }
}

fn mark_callback_failed(ctx: &VtCallbackContext) {
    ctx.accepting.store(false, Ordering::Release);
    ctx.callback_failed.store(true, Ordering::Release);
}

fn callback_resource_lost() -> EncoderError {
    EncoderError::ResourceLost {
        vendor: "vt-compression-callback",
        status: 1,
    }
}

const ANNEXB_START_CODE: [u8; 4] = [0x00, 0x00, 0x00, 0x01];
const VT_BLOCK_NAL_COUNT_MAX: usize = 4_096;

fn checked_annex_b_output_len(output_len: usize, payload_len: usize) -> Option<usize> {
    let output_len = output_len.checked_add(ANNEXB_START_CODE.len())?;
    let output_len = output_len.checked_add(payload_len)?;
    if output_len > MAX_ENCODED_ACCESS_UNIT_BYTES {
        return None;
    }
    Some(output_len)
}

fn block_nal_length(
    block: CmBlockBufferRef,
    offset: usize,
    nal_length_bytes: usize,
) -> Option<usize> {
    if block.is_null() {
        return None;
    }
    if !matches!(nal_length_bytes, 1 | 2 | 4) {
        return None;
    }
    let mut length_prefix = [0u8; 4];
    let prefix_status = unsafe {
        CMBlockBufferCopyDataBytes(
            block,
            offset,
            nal_length_bytes,
            length_prefix.as_mut_ptr().cast::<c_void>(),
        )
    };
    if prefix_status != NOERR {
        return None;
    }
    match nal_length_bytes {
        1 => Some(usize::from(length_prefix[0])),
        2 => Some(usize::from(u16::from_be_bytes([
            length_prefix[0],
            length_prefix[1],
        ]))),
        4 => Some(u32::from_be_bytes(length_prefix) as usize),
        _ => None,
    }
}

fn block_nals_annex_b_output_len(
    block: CmBlockBufferRef,
    block_length: usize,
    nal_length_bytes: usize,
    initial_output_len: usize,
) -> Option<usize> {
    if block.is_null() {
        return None;
    }
    if block_length == 0 {
        return None;
    }
    if block_length > MAX_ENCODED_ACCESS_UNIT_BYTES {
        return None;
    }
    if initial_output_len > MAX_ENCODED_ACCESS_UNIT_BYTES {
        return None;
    }
    if !matches!(nal_length_bytes, 1 | 2 | 4) {
        return None;
    }
    if nal_length_bytes == ANNEXB_START_CODE.len() {
        let output_len = initial_output_len.checked_add(block_length)?;
        if output_len > MAX_ENCODED_ACCESS_UNIT_BYTES {
            return None;
        }
        return Some(output_len);
    }
    let mut offset = 0usize;
    let mut nal_count = 0usize;
    let mut output_len = initial_output_len;
    while offset < block_length {
        nal_count = nal_count.checked_add(1)?;
        if nal_count > VT_BLOCK_NAL_COUNT_MAX {
            return None;
        }
        let payload_offset = offset.checked_add(nal_length_bytes)?;
        if payload_offset > block_length {
            return None;
        }
        let nal_len = block_nal_length(block, offset, nal_length_bytes)?;
        let block_end = payload_offset.checked_add(nal_len)?;
        if nal_len == 0 {
            return None;
        }
        if block_end > block_length {
            return None;
        }
        output_len = checked_annex_b_output_len(output_len, nal_len)?;
        offset = block_end;
    }
    if offset != block_length {
        return None;
    }
    Some(output_len)
}

fn append_four_byte_block_nals_annex_b(
    block: CmBlockBufferRef,
    block_length: usize,
    out: &mut BytesMut,
) -> bool {
    assert!(!block.is_null(), "four-byte NAL block non-null");
    assert!(block_length > 0, "four-byte NAL block non-empty");
    let output_start = out.len();
    let Some(output_end) = output_start.checked_add(block_length) else {
        return false;
    };
    if output_end > MAX_ENCODED_ACCESS_UNIT_BYTES {
        return false;
    }
    if output_end > out.capacity() {
        return false;
    }
    out.resize(output_end, 0);
    let output = &mut out[output_start..output_end];
    let status = unsafe {
        CMBlockBufferCopyDataBytes(block, 0, block_length, output.as_mut_ptr().cast::<c_void>())
    };
    if status != NOERR {
        return false;
    }
    let mut offset = 0usize;
    let mut nal_count = 0usize;
    while offset < block_length {
        let Some(next_nal_count) = nal_count.checked_add(1) else {
            return false;
        };
        if next_nal_count > VT_BLOCK_NAL_COUNT_MAX {
            return false;
        }
        nal_count = next_nal_count;
        let Some(payload_offset) = offset.checked_add(ANNEXB_START_CODE.len()) else {
            return false;
        };
        if payload_offset > block_length {
            return false;
        }
        let nal_len = u32::from_be_bytes([
            output[offset],
            output[offset + 1],
            output[offset + 2],
            output[offset + 3],
        ]) as usize;
        let Some(block_end) = payload_offset.checked_add(nal_len) else {
            return false;
        };
        if nal_len == 0 {
            return false;
        }
        if block_end > block_length {
            return false;
        }
        output[offset..payload_offset].copy_from_slice(&ANNEXB_START_CODE);
        offset = block_end;
    }
    offset == block_length
}

fn append_block_nals_annex_b(
    block: CmBlockBufferRef,
    block_length: usize,
    nal_length_bytes: usize,
    out: &mut BytesMut,
) -> bool {
    if block.is_null() {
        return false;
    }
    if !matches!(nal_length_bytes, 1 | 2 | 4) {
        return false;
    }
    if nal_length_bytes == ANNEXB_START_CODE.len() {
        return append_four_byte_block_nals_annex_b(block, block_length, out);
    }
    let mut offset = 0usize;
    let mut nal_count = 0usize;
    while offset < block_length {
        let Some(next_nal_count) = nal_count.checked_add(1) else {
            return false;
        };
        if next_nal_count > VT_BLOCK_NAL_COUNT_MAX {
            return false;
        }
        nal_count = next_nal_count;
        let Some(payload_offset) = offset.checked_add(nal_length_bytes) else {
            return false;
        };
        if payload_offset > block_length {
            return false;
        }
        let Some(nal_len) = block_nal_length(block, offset, nal_length_bytes) else {
            return false;
        };
        let Some(block_end) = payload_offset.checked_add(nal_len) else {
            return false;
        };
        if nal_len == 0 {
            return false;
        }
        if block_end > block_length {
            return false;
        }
        let Some(payload_start) = out.len().checked_add(ANNEXB_START_CODE.len()) else {
            return false;
        };
        let Some(output_end) = payload_start.checked_add(nal_len) else {
            return false;
        };
        if output_end > MAX_ENCODED_ACCESS_UNIT_BYTES {
            return false;
        }
        if output_end > out.capacity() {
            return false;
        }
        out.extend_from_slice(&ANNEXB_START_CODE);
        out.resize(output_end, 0);
        let payload_status = unsafe {
            CMBlockBufferCopyDataBytes(
                block,
                payload_offset,
                nal_len,
                out[payload_start..output_end].as_mut_ptr().cast::<c_void>(),
            )
        };
        if payload_status != NOERR {
            return false;
        }
        offset = block_end;
    }
    offset == block_length
}

unsafe fn append_parameter_sets_annex_b(
    layout: &ParameterSetsAnnexBLayout,
    out: &mut BytesMut,
) -> bool {
    if layout.count == 0 {
        return false;
    }
    if layout.count > VT_PARAMETER_SET_COUNT_MAX {
        return false;
    }
    let initial_output_len = out.len();
    for parameter_set in layout.parameter_sets.iter().take(layout.count) {
        let Some(parameter_set) = *parameter_set else {
            return false;
        };
        let Some(parameter_start) = out.len().checked_add(ANNEXB_START_CODE.len()) else {
            return false;
        };
        let Some(output_end) = parameter_start.checked_add(parameter_set.length) else {
            return false;
        };
        if output_end > MAX_ENCODED_ACCESS_UNIT_BYTES {
            return false;
        }
        if output_end > out.capacity() {
            return false;
        }
        let set = unsafe { core::slice::from_raw_parts(parameter_set.bytes, parameter_set.length) };
        out.extend_from_slice(&ANNEXB_START_CODE);
        out.extend_from_slice(set);
    }
    let Some(appended_len) = out.len().checked_sub(initial_output_len) else {
        return false;
    };
    appended_len == layout.output_len
}

const VT_PARAMETER_SET_COUNT_MAX: usize = 8;

struct ParameterSetsAnnexBLayout {
    parameter_sets: [Option<ParameterSetLocation>; VT_PARAMETER_SET_COUNT_MAX],
    count: usize,
    output_len: usize,
}

unsafe fn parameter_sets_annex_b_layout(
    codec: HardwareEncodeCodec,
    format: CmFormatDescriptionRef,
    probe: ParameterSetLocation,
) -> Option<ParameterSetsAnnexBLayout> {
    if format.is_null() {
        return None;
    }
    if probe.count == 0 {
        return None;
    }
    if probe.count > VT_PARAMETER_SET_COUNT_MAX {
        return None;
    }
    let mut parameter_sets = [None; VT_PARAMETER_SET_COUNT_MAX];
    let mut output_len = 0usize;
    for (index, parameter_set_slot) in parameter_sets.iter_mut().enumerate().take(probe.count) {
        let parameter_set = if index == 0 {
            probe
        } else {
            unsafe { parameter_set_at_index(codec, format, index) }?
        };
        if parameter_set.count != probe.count {
            return None;
        }
        if parameter_set.nal_length_bytes != probe.nal_length_bytes {
            return None;
        }
        output_len = checked_annex_b_output_len(output_len, parameter_set.length)?;
        *parameter_set_slot = Some(parameter_set);
    }
    Some(ParameterSetsAnnexBLayout {
        parameter_sets,
        count: probe.count,
        output_len,
    })
}

#[derive(Clone, Copy)]
struct ParameterSetLocation {
    bytes: *const u8,
    length: usize,
    count: usize,
    nal_length_bytes: usize,
}

unsafe fn parameter_set_at_index(
    codec: HardwareEncodeCodec,
    format: CmFormatDescriptionRef,
    index: usize,
) -> Option<ParameterSetLocation> {
    let mut bytes: *const u8 = ptr::null();
    let mut length: usize = 0;
    let mut count: usize = 0;
    let mut nal_length_bytes: i32 = 0;
    let status = match codec {
        HardwareEncodeCodec::H264 => unsafe {
            CMVideoFormatDescriptionGetH264ParameterSetAtIndex(
                format,
                index,
                &mut bytes,
                &mut length,
                &mut count,
                &mut nal_length_bytes,
            )
        },
        HardwareEncodeCodec::H265 => unsafe {
            CMVideoFormatDescriptionGetHEVCParameterSetAtIndex(
                format,
                index,
                &mut bytes,
                &mut length,
                &mut count,
                &mut nal_length_bytes,
            )
        },
    };
    if status != NOERR {
        return None;
    }
    if bytes.is_null() {
        return None;
    }
    if length == 0 {
        return None;
    }
    if !matches!(nal_length_bytes, 1 | 2 | 4) {
        return None;
    }
    Some(ParameterSetLocation {
        bytes,
        length,
        count,
        nal_length_bytes: nal_length_bytes as usize,
    })
}

unsafe fn sample_buffer_is_keyframe(sample_buffer: CmSampleBufferRef) -> bool {
    assert!(
        !sample_buffer.is_null(),
        "keyframe probe sample buffer non-null"
    );
    let attachments = unsafe { CMSampleBufferGetSampleAttachmentsArray(sample_buffer, 0) };
    if attachments.is_null() {
        return true;
    }
    if unsafe { CFArrayGetCount(attachments) } <= 0 {
        return true;
    }
    let entry = unsafe { CFArrayGetValueAtIndex(attachments, 0) };
    if entry.is_null() {
        return true;
    }
    let key = unsafe { kCMSampleAttachmentKey_NotSync };
    let not_sync_value: CfTypeRef = unsafe { CFDictionaryGetValue(entry as CfDictionaryRef, key) };
    if not_sync_value.is_null() {
        return true;
    }
    let not_sync = unsafe { CFBooleanGetValue(not_sync_value as CfBooleanRef) } != 0;
    !not_sync
}

unsafe fn sample_buffer_is_droppable(sample_buffer: CmSampleBufferRef) -> bool {
    assert!(
        !sample_buffer.is_null(),
        "droppable probe sample buffer non-null"
    );
    let attachments = unsafe { CMSampleBufferGetSampleAttachmentsArray(sample_buffer, 0) };
    if attachments.is_null() || unsafe { CFArrayGetCount(attachments) } <= 0 {
        return false;
    }
    let entry = unsafe { CFArrayGetValueAtIndex(attachments, 0) };
    if entry.is_null() {
        return false;
    }
    let key = unsafe { kCMSampleAttachmentKey_IsDependedOnByOthers };
    let value: CfTypeRef = unsafe { CFDictionaryGetValue(entry as CfDictionaryRef, key) };
    if value.is_null() {
        return false;
    }
    unsafe { CFBooleanGetValue(value as CfBooleanRef) == 0 }
}

unsafe fn read_ltr_acknowledgement_token(sample_buffer: CmSampleBufferRef) -> Option<i64> {
    assert!(!sample_buffer.is_null(), "ltr token sample buffer non-null");
    let attachments = unsafe { CMSampleBufferGetSampleAttachmentsArray(sample_buffer, 0) };
    if attachments.is_null() {
        return None;
    }
    if unsafe { CFArrayGetCount(attachments) } <= 0 {
        return None;
    }
    let entry = unsafe { CFArrayGetValueAtIndex(attachments, 0) };
    if entry.is_null() {
        return None;
    }
    let key = unsafe { kVTSampleAttachmentKey_RequireLTRAcknowledgementToken };
    if key.is_null() {
        return None;
    }
    let token_value: CfTypeRef = unsafe { CFDictionaryGetValue(entry as CfDictionaryRef, key) };
    if token_value.is_null() {
        return None;
    }
    let mut token: i64 = 0;
    let got = unsafe {
        CFNumberGetValue(
            token_value as CfNumberRef,
            KCF_NUMBER_SINT64_TYPE,
            &mut token as *mut i64 as *mut c_void,
        )
    };
    if got == 0 {
        return None;
    }
    Some(token)
}

struct SlotSurface {
    surface: IoSurfaceRef,
    pixel_buffer: CvPixelBufferRef,
}

#[derive(Clone, Copy)]
struct IssuedLtrToken {
    public_token: i64,
    native_token: i64,
}

pub struct VtCompressionHandoff {
    session: NonNull<c_void>,
    callback_context: Box<VtCallbackContext>,
    completion_state: CompletionState,
    output_buffers: Arc<VtEncodedOutputPool>,
    frame_properties: CompressionFrameProperties,
    surfaces: [Option<SlotSurface>; VT_SURFACE_SLOT_CAPACITY],
    dims: EncoderDims,
    frame_interval_us: u64,
    shutdown: bool,
    callback_terminal: bool,
    next_pts_us: u64,
    bitrate_bps: u32,
    forced_keyframe_pts_us: Option<u64>,
    pending_force_keyframe: bool,
    codec: HardwareEncodeCodec,
    ltr_enabled: bool,
    temporal_layers: bool,
    pending_ltr_refresh: bool,
    acknowledged_tokens: [i64; LTR_ACKNOWLEDGED_TOKENS_MAX],
    acknowledged_len: usize,
    issued_ltr_tokens: [Option<IssuedLtrToken>; LTR_ISSUED_TOKENS_MAX],
    issued_ltr_len: usize,
    next_public_ltr_token: i64,
}

unsafe impl Send for VtCompressionHandoff {}

#[derive(Debug, Clone, Copy)]
pub struct VtCompressionSettings {
    pub dims: EncoderDims,
    pub frame_rate: EncoderFrameRate,
    pub bitrate_bps: u32,
    pub codec: HardwareEncodeCodec,
    pub keyframe_gop_frames: Option<u32>,
    pub color: ColorMetadata,
    pub temporal_layers: bool,
}

#[derive(Clone, Copy)]
struct VtCompressionSessionSettings {
    dims: EncoderDims,
    frame_rate: EncoderFrameRate,
    bitrate_bps: u32,
    codec: HardwareEncodeCodec,
    keyframe_gop_frames: Option<u32>,
    ltr_enabled: bool,
    temporal_layers: bool,
    color: ColorMetadata,
}

fn validate_compression_settings(settings: &VtCompressionSettings) -> Result<(), EncoderError> {
    let dims = settings.dims;
    let frame_rate = settings.frame_rate;
    if dims.width == 0 {
        return Err(EncoderError::DimensionsOutOfRange {
            width: dims.width,
            height: dims.height,
        });
    }
    if dims.height == 0 {
        return Err(EncoderError::DimensionsOutOfRange {
            width: dims.width,
            height: dims.height,
        });
    }
    if dims.width > MAX_FRAME_WIDTH {
        return Err(EncoderError::DimensionsOutOfRange {
            width: dims.width,
            height: dims.height,
        });
    }
    if dims.height > MAX_FRAME_HEIGHT {
        return Err(EncoderError::DimensionsOutOfRange {
            width: dims.width,
            height: dims.height,
        });
    }
    if frame_rate.numerator < ENCODER_FRAME_RATE_MIN {
        return Err(EncoderError::FrameRateOutOfRange {
            numerator: frame_rate.numerator,
            denominator: frame_rate.denominator,
        });
    }
    if frame_rate.denominator == 0 {
        return Err(EncoderError::FrameRateOutOfRange {
            numerator: frame_rate.numerator,
            denominator: frame_rate.denominator,
        });
    }
    let maximum_scaled_numerator =
        u64::from(ENCODER_FRAME_RATE_MAX) * u64::from(frame_rate.denominator);
    if u64::from(frame_rate.numerator) > maximum_scaled_numerator {
        return Err(EncoderError::FrameRateOutOfRange {
            numerator: frame_rate.numerator,
            denominator: frame_rate.denominator,
        });
    }
    if !(VT_BITRATE_BPS_MIN..=VT_BITRATE_BPS_MAX).contains(&settings.bitrate_bps) {
        return Err(EncoderError::BitrateOutOfRange {
            bitrate_bps: settings.bitrate_bps,
        });
    }
    if !videotoolbox_color_supported(settings.color) {
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-compression-color",
            status: -1,
        });
    }
    Ok(())
}

impl VtCompressionHandoff {
    pub fn try_new(settings: VtCompressionSettings) -> Result<Self, EncoderError> {
        validate_compression_settings(&settings)?;
        let VtCompressionSettings {
            dims,
            frame_rate,
            bitrate_bps,
            codec,
            keyframe_gop_frames,
            color,
            temporal_layers,
        } = settings;
        let completion_state = CompletionState {
            completed: CompletionRing::new(),
            pending_pts: [None; VT_COMPLETION_RING_CAPACITY],
            pending_len: 0,
        };
        let mut callback_context = Box::new(VtCallbackContext {
            completion_events: ArrayQueue::new(VT_COMPLETION_RING_CAPACITY),
            callback_failed: AtomicBool::new(false),
            accepting: AtomicBool::new(true),
        });
        let frame_properties = CompressionFrameProperties::try_new(false, &[])?;
        let cb_ctx_ptr = callback_context.as_mut() as *mut VtCallbackContext as *mut c_void;
        let (session, temporal_layers) = Self::create_session(
            VtCompressionSessionSettings {
                dims,
                frame_rate,
                bitrate_bps,
                codec,
                keyframe_gop_frames,
                ltr_enabled: false,
                temporal_layers,
                color,
            },
            cb_ctx_ptr,
        )?;
        let handoff = Self {
            session,
            callback_context,
            completion_state,
            output_buffers: VtEncodedOutputPool::new(),
            frame_properties,
            surfaces: std::array::from_fn(|_| None),
            dims,
            frame_interval_us: frame_rate.frame_interval_us(),
            shutdown: false,
            callback_terminal: false,
            next_pts_us: 0,
            bitrate_bps,
            forced_keyframe_pts_us: None,
            pending_force_keyframe: false,
            codec,
            ltr_enabled: false,
            temporal_layers,
            pending_ltr_refresh: false,
            acknowledged_tokens: [0; LTR_ACKNOWLEDGED_TOKENS_MAX],
            acknowledged_len: 0,
            issued_ltr_tokens: [None; LTR_ISSUED_TOKENS_MAX],
            issued_ltr_len: 0,
            next_public_ltr_token: 1,
        };
        assert!(
            handoff.session.as_ptr() as usize != 0,
            "session non-null after init"
        );
        assert!(
            handoff.surfaces.iter().all(Option::is_none),
            "surface slots start vacant"
        );
        assert_eq!(
            handoff.bitrate_bps, bitrate_bps,
            "bitrate starts at configured value"
        );
        Ok(handoff)
    }

    fn create_session(
        settings: VtCompressionSessionSettings,
        cb_ctx_ptr: *mut c_void,
    ) -> Result<(NonNull<c_void>, bool), EncoderError> {
        let VtCompressionSessionSettings {
            dims,
            frame_rate,
            bitrate_bps,
            codec,
            ltr_enabled,
            temporal_layers,
            color,
            ..
        } = settings;
        assert!(dims.width > 0, "session dims width positive");
        assert!(!cb_ctx_ptr.is_null(), "session callback context non-null");
        assert!(frame_rate.numerator > 0, "frame rate numerator positive");
        assert!(bitrate_bps >= VT_BITRATE_BPS_MIN, "session bitrate >= min");
        let codec_type = vt_codec_type(codec);
        let spec = required_low_latency_encoder_spec()?;
        let source_attributes = source_image_buffer_attributes(dims, color.range);
        let mut raw: VtCompressionSessionRef = ptr::null_mut();
        let status = unsafe {
            VTCompressionSessionCreate(
                kCFAllocatorDefault,
                dims.width as i32,
                dims.height as i32,
                codec_type,
                spec,
                ptr::from_ref(&*source_attributes).cast(),
                kCFAllocatorDefault,
                Some(vt_compression_output),
                cb_ctx_ptr,
                &mut raw,
            )
        };
        unsafe { CFRelease(spec) };
        let Some(session) = NonNull::new(raw) else {
            return Err(EncoderError::SessionInitFailed {
                vendor: "vt-compression",
                status: if status == NOERR { -1 } else { status as i64 },
            });
        };
        if status != NOERR {
            release_compression_session(session);
            return Err(EncoderError::SessionInitFailed {
                vendor: "vt-compression",
                status: status as i64,
            });
        }
        let configured = Self::configure(session.as_ptr(), settings).and_then(|()| {
            if ltr_enabled {
                apply_enable_ltr(session.as_ptr(), true)?;
            }
            let layered = temporal_layers && apply_base_layer_fraction(session.as_ptr());
            let prepare_status =
                unsafe { VTCompressionSessionPrepareToEncodeFrames(session.as_ptr()) };
            if prepare_status != NOERR {
                return Err(EncoderError::SessionInitFailed {
                    vendor: "vt-compression-prepare",
                    status: prepare_status as i64,
                });
            }
            Ok(layered)
        });
        match configured {
            Ok(layered) => Ok((session, layered)),
            Err(error) => {
                release_compression_session(session);
                Err(error)
            }
        }
    }

    pub fn shutdown(&mut self) {
        if self.shutdown {
            return;
        }
        self.callback_context
            .accepting
            .store(false, Ordering::Release);
        invalidate_compression_session(self.session);
        self.clear_completion_state();
        self.callback_context
            .callback_failed
            .store(false, Ordering::Release);
        self.callback_terminal = false;
        self.forced_keyframe_pts_us = None;
        self.pending_force_keyframe = false;
        self.pending_ltr_refresh = false;
        self.clear_ltr_reference_state();
        self.shutdown = true;
        assert!(self.shutdown, "shutdown invalidates session");
    }

    fn ensure_session_active(&self) -> Result<(), EncoderError> {
        if self.shutdown {
            return Err(EncoderError::ResourceLost {
                vendor: "vt-compression-shutdown",
                status: -1,
            });
        }
        if self.callback_terminal {
            return Err(callback_resource_lost());
        }
        if !self.callback_context.accepting.load(Ordering::Acquire) {
            return Err(callback_resource_lost());
        }
        if self
            .callback_context
            .callback_failed
            .load(Ordering::Acquire)
        {
            return Err(callback_resource_lost());
        }
        Ok(())
    }

    fn ensure_not_shutdown(&self) -> Result<(), EncoderError> {
        if self.shutdown {
            return Err(EncoderError::ResourceLost {
                vendor: "vt-compression-shutdown",
                status: -1,
            });
        }
        Ok(())
    }

    fn prepare_control_operation(&mut self) -> Result<(), EncoderError> {
        self.ensure_not_shutdown()?;
        self.drain_completion_events();
        self.latch_callback_failure();
        let completed = self.completion_state.completed.len();
        if completed > 0 {
            return Err(EncoderError::WouldBlock {
                vendor: "vt-compression-control-completion",
                status: i64::try_from(completed)
                    .expect("bounded completed control count must fit i64"),
            });
        }
        self.ensure_session_active()
    }

    fn configure(
        session: *mut c_void,
        settings: VtCompressionSessionSettings,
    ) -> Result<(), EncoderError> {
        let VtCompressionSessionSettings {
            frame_rate,
            bitrate_bps,
            codec,
            keyframe_gop_frames,
            color,
            ..
        } = settings;
        assert!(!session.is_null(), "configure session non-null");
        assert!(frame_rate.numerator > 0, "frame rate numerator positive");
        assert!(
            bitrate_bps >= VT_BITRATE_BPS_MIN,
            "configure bitrate >= min"
        );
        set_session_property(
            session,
            unsafe { kVTCompressionPropertyKey_RealTime },
            unsafe { kCFBooleanTrue },
            "vt-compression-realtime",
        )?;
        if codec == HardwareEncodeCodec::H264 {
            set_session_property(
                session,
                unsafe { kVTCompressionPropertyKey_ProfileLevel },
                unsafe { kVTProfileLevel_H264_High_AutoLevel },
                "vt-compression-profile",
            )?;
        }
        apply_bitrate(session, bitrate_bps)?;
        let fps = cf_num_i32(frame_rate.gop_pic_size() as i32);
        if fps.is_null() {
            return Err(EncoderError::SessionInitFailed {
                vendor: "vt-compression-fps",
                status: -1,
            });
        }
        let fps_status = set_session_property(
            session,
            unsafe { kVTCompressionPropertyKey_ExpectedFrameRate },
            fps,
            "vt-compression-fps",
        );
        unsafe { CFRelease(fps) };
        fps_status?;
        set_session_property(
            session,
            unsafe { kVTCompressionPropertyKey_AllowFrameReordering },
            unsafe { kCFBooleanFalse },
            "vt-compression-reorder",
        )?;
        apply_keyframe_interval(session, keyframe_gop_frames)?;
        apply_max_frame_qp(session)?;
        apply_color_signaling(session, color)
    }

    pub fn bitrate_bps(&self) -> u32 {
        let n = self.bitrate_bps;
        assert!(n >= VT_BITRATE_BPS_MIN, "tracked bitrate >= min");
        assert!(n <= VT_BITRATE_BPS_MAX, "tracked bitrate <= max");
        n
    }

    pub fn set_bitrate_bps(&mut self, bitrate_bps: u32) -> Result<(), EncoderError> {
        if !(VT_BITRATE_BPS_MIN..=VT_BITRATE_BPS_MAX).contains(&bitrate_bps) {
            return Err(EncoderError::BitrateOutOfRange { bitrate_bps });
        }
        self.prepare_control_operation()?;
        apply_bitrate(self.session.as_ptr(), bitrate_bps).map_err(runtime_property_error)?;
        self.bitrate_bps = bitrate_bps;
        assert_eq!(
            self.bitrate_bps, bitrate_bps,
            "bitrate recorded after apply"
        );
        Ok(())
    }

    pub fn request_keyframe(&mut self) {
        if self.shutdown {
            return;
        }
        if self.forced_keyframe_pts_us.is_some() {
            return;
        }
        self.pending_force_keyframe = true;
        assert!(
            self.pending_force_keyframe,
            "keyframe request flag latched on"
        );
    }
    pub fn set_ltr_enabled(&mut self, enabled: bool) -> Result<(), EncoderError> {
        if self.ltr_enabled == enabled {
            return Ok(());
        }
        self.prepare_control_operation()?;
        let acknowledged = if enabled {
            &self.acknowledged_tokens[..self.acknowledged_len]
        } else {
            &[]
        };
        let frame_properties = CompressionFrameProperties::try_new(enabled, acknowledged)?;
        apply_enable_ltr(self.session.as_ptr(), enabled).map_err(runtime_property_error)?;
        self.ltr_enabled = enabled;
        if !enabled {
            self.pending_ltr_refresh = false;
            self.clear_ltr_reference_state();
        }
        self.frame_properties = frame_properties;
        assert_eq!(self.ltr_enabled, enabled, "ltr enabled state recorded");
        Ok(())
    }

    pub fn ltr_enabled(&self) -> bool {
        self.ltr_enabled
    }

    pub fn request_ltr_refresh(&mut self) {
        if self.shutdown {
            return;
        }
        if !self.ltr_enabled {
            return;
        }
        self.pending_ltr_refresh = true;
        assert!(self.pending_ltr_refresh, "ltr refresh request latched on");
    }

    fn clear_ltr_reference_state(&mut self) {
        self.acknowledged_tokens.fill(0);
        self.acknowledged_len = 0;
        self.issued_ltr_tokens.fill(None);
        self.issued_ltr_len = 0;
        assert_eq!(self.acknowledged_len, 0, "acknowledged LTR tokens cleared");
        assert_eq!(self.issued_ltr_len, 0, "issued LTR tokens cleared");
    }

    fn issue_ltr_token(&mut self, native_token: i64) -> i64 {
        let public_token = self.next_public_ltr_token;
        self.next_public_ltr_token = self
            .next_public_ltr_token
            .checked_add(1)
            .expect("public LTR token sequence must remain representable");
        let issued = Some(IssuedLtrToken {
            public_token,
            native_token,
        });
        if self.issued_ltr_len < LTR_ISSUED_TOKENS_MAX {
            self.issued_ltr_tokens[self.issued_ltr_len] = issued;
            self.issued_ltr_len += 1;
        } else {
            self.issued_ltr_tokens.copy_within(1.., 0);
            self.issued_ltr_tokens[LTR_ISSUED_TOKENS_MAX - 1] = issued;
        }
        assert!(public_token > 0, "public LTR token positive");
        assert!(self.issued_ltr_len <= LTR_ISSUED_TOKENS_MAX);
        public_token
    }

    fn native_ltr_token(&self, public_token: i64) -> Option<i64> {
        self.issued_ltr_tokens[..self.issued_ltr_len]
            .iter()
            .flatten()
            .find(|issued| issued.public_token == public_token)
            .map(|issued| issued.native_token)
    }

    pub fn acknowledge_ltr_token(&mut self, public_token: i64) -> Result<(), EncoderError> {
        if !self.ltr_enabled {
            return Ok(());
        }
        let Some(token) = self.native_ltr_token(public_token) else {
            return Ok(());
        };
        assert!(
            self.acknowledged_len <= LTR_ACKNOWLEDGED_TOKENS_MAX,
            "acknowledged tokens bounded on entry"
        );
        for existing in self.acknowledged_tokens[..self.acknowledged_len].iter() {
            if *existing == token {
                return Ok(());
            }
        }
        self.prepare_control_operation()?;
        let mut acknowledged_tokens = self.acknowledged_tokens;
        let acknowledged_len = if self.acknowledged_len < LTR_ACKNOWLEDGED_TOKENS_MAX {
            acknowledged_tokens[self.acknowledged_len] = token;
            self.acknowledged_len + 1
        } else {
            acknowledged_tokens.copy_within(1.., 0);
            acknowledged_tokens[LTR_ACKNOWLEDGED_TOKENS_MAX - 1] = token;
            LTR_ACKNOWLEDGED_TOKENS_MAX
        };
        let frame_properties =
            CompressionFrameProperties::try_new(true, &acknowledged_tokens[..acknowledged_len])?;
        self.acknowledged_tokens = acknowledged_tokens;
        self.acknowledged_len = acknowledged_len;
        self.frame_properties = frame_properties;
        assert!(
            self.acknowledged_len <= LTR_ACKNOWLEDGED_TOKENS_MAX,
            "acknowledged tokens bounded after insert"
        );
        Ok(())
    }

    pub fn acknowledged_ltr_token_count(&self) -> usize {
        self.acknowledged_len
    }

    fn drain_completion_events(&mut self) {
        let mut terminal = false;
        for _ in 0..VT_COMPLETION_RING_CAPACITY {
            let Some(event) = self.callback_context.completion_events.pop() else {
                break;
            };
            if terminal {
                continue;
            }
            match event {
                VtCompletionEvent::Completed(completion) => {
                    if !self.completion_state.take_pending(completion.pts_us) {
                        mark_callback_failed(&self.callback_context);
                        terminal = true;
                        continue;
                    }
                    assert!(
                        self.completion_state
                            .completed
                            .try_push(CompletedFrame::Sample(completion)),
                        "reserved completion capacity remains available"
                    );
                }
                VtCompletionEvent::Dropped { pts_us } => {
                    if !self.completion_state.take_pending(pts_us) {
                        mark_callback_failed(&self.callback_context);
                        terminal = true;
                        continue;
                    }
                    assert!(
                        self.completion_state
                            .completed
                            .try_push(CompletedFrame::Dropped { pts_us }),
                        "reserved drop capacity remains available"
                    );
                }
                VtCompletionEvent::Failed { pts_us } => {
                    self.completion_state.take_pending(pts_us);
                    mark_callback_failed(&self.callback_context);
                    terminal = true;
                }
            }
        }
    }

    fn clear_completion_state(&mut self) {
        for _ in 0..VT_COMPLETION_RING_CAPACITY {
            if self.callback_context.completion_events.pop().is_none() {
                break;
            }
        }
        self.completion_state.clear();
    }

    fn latch_callback_failure(&mut self) {
        if self.callback_terminal {
            return;
        }
        let accepting = self.callback_context.accepting.load(Ordering::Acquire);
        let failed = self
            .callback_context
            .callback_failed
            .swap(false, Ordering::AcqRel);
        if accepting {
            if failed {
                self.latch_callback_terminal();
            }
            return;
        }
        self.latch_callback_terminal();
    }

    fn latch_callback_terminal(&mut self) {
        self.callback_context
            .accepting
            .store(false, Ordering::Release);
        for _ in 0..VT_COMPLETION_RING_CAPACITY {
            if self.callback_context.completion_events.pop().is_none() {
                break;
            }
        }
        self.completion_state.clear_pending();
        self.callback_terminal = true;
        assert!(self.callback_terminal, "callback terminal state latched");
        assert!(!self.callback_context.accepting.load(Ordering::Acquire));
    }

    fn ensure_callback_operational(&mut self) -> Result<(), EncoderError> {
        self.latch_callback_failure();
        if self.callback_terminal {
            return Err(callback_resource_lost());
        }
        Ok(())
    }

    fn complete_probe_frames(&mut self) -> Result<(), EncoderError> {
        self.ensure_session_active()?;
        let status =
            unsafe { VTCompressionSessionCompleteFrames(self.session.as_ptr(), KCM_TIME_INVALID) };
        if status != NOERR {
            self.clear_completion_state();
            self.callback_context
                .callback_failed
                .store(false, Ordering::Release);
            return Err(EncoderError::ResourceLost {
                vendor: "vt-compression-complete",
                status: status as i64,
            });
        }
        self.drain_completion_events();
        self.ensure_callback_operational()?;
        let pending = self.completion_state.pending_len;
        if pending > 0 {
            self.clear_completion_state();
            return Err(EncoderError::ResourceLost {
                vendor: "vt-compression-missing-callback",
                status: i64::try_from(pending)
                    .expect("bounded pending completion count must fit i64"),
            });
        }
        Ok(())
    }

    pub fn complete_until(&mut self, pts_us: u64) -> Result<(), EncoderError> {
        self.ensure_session_active()?;
        let value =
            i64::try_from(pts_us).map_err(|_| EncoderError::TimestampOutOfRange { pts_us })?;
        let until = CmTime {
            value,
            timescale: 1_000_000,
            flags: KCM_TIME_FLAGS_VALID,
            epoch: 0,
        };
        let status = unsafe { VTCompressionSessionCompleteFrames(self.session.as_ptr(), until) };
        if status != NOERR {
            return Err(EncoderError::ResourceLost {
                vendor: "vt-compression-complete",
                status: status as i64,
            });
        }
        self.drain_completion_events();
        self.ensure_callback_operational()
    }

    pub fn take_completed_result(&mut self) -> Result<Option<EncodedBitstream>, EncoderError> {
        self.ensure_not_shutdown()?;
        self.drain_completion_events();
        self.latch_callback_failure();
        if self.completion_state.completed.len() == 0 {
            if self.callback_terminal {
                return Err(callback_resource_lost());
            }
            return Ok(None);
        }
        let front = self
            .completion_state
            .completed
            .front()
            .expect("non-empty completion ring has a front item");
        if let CompletedFrame::Dropped { pts_us } = front {
            let pts_us = *pts_us;
            let dropped = self
                .completion_state
                .completed
                .pop()
                .expect("dropped completion remains at the ring front");
            assert_eq!(dropped.pts_us(), pts_us);
            self.finish_rejected_output(pts_us);
            return Err(EncoderError::FrameDropped { pts_us });
        }
        let CompletedFrame::Sample(completion) = front else {
            unreachable!("completion ring front has one explicit variant")
        };
        let block_length = completion.block_length;
        if block_length > VT_ENCODED_OUTPUT_UPWARD_ADMISSION_BYTES_MAX {
            return Err(self.reject_completed_output_over_limit(block_length));
        }
        let preparation = {
            let front = self
                .completion_state
                .completed
                .front()
                .expect("non-empty completion ring has a front item");
            let CompletedFrame::Sample(completion) = front else {
                unreachable!("validated sample remains at completion ring front")
            };
            prepare_vt_encoded_sample(
                self.codec,
                self.ltr_enabled,
                self.temporal_layers,
                completion,
            )
        };
        let prepared = match preparation {
            Ok(prepared) => prepared,
            Err(VtEncodedSamplePreparationError::OutputLimitExceeded { output_len }) => {
                return Err(self.reject_completed_output_over_limit(output_len));
            }
            Err(VtEncodedSamplePreparationError::Invalid) => {
                self.clear_completion_state();
                return Err(EncoderError::ResourceLost {
                    vendor: "vt-compression-bitstream",
                    status: -1,
                });
            }
        };
        let Some(output_buffer) = self.output_buffers.try_acquire(prepared.annex_b_length) else {
            return Err(EncoderError::WouldBlock {
                vendor: "vt-compression-output-buffer-capacity",
                status: VT_ENCODED_OUTPUT_POOL_CAPACITY as i64,
            });
        };
        let completion = self
            .completion_state
            .completed
            .pop()
            .expect("non-empty completion ring yields an item");
        let CompletedFrame::Sample(completion) = completion else {
            unreachable!("validated sample remains at completion ring front")
        };
        let payload = encoded_bitstream_from_sample(&completion, prepared, output_buffer);
        drop(completion);
        let Some(payload) = payload else {
            self.clear_completion_state();
            return Err(EncoderError::ResourceLost {
                vendor: "vt-compression-bitstream",
                status: -1,
            });
        };
        Ok(Some(self.finish_completed_output(payload)))
    }

    fn reject_completed_output_over_limit(&mut self, output_len: usize) -> EncoderError {
        assert!(output_len > VT_ENCODED_OUTPUT_UPWARD_ADMISSION_BYTES_MAX);
        assert!(output_len <= MAX_ENCODED_ACCESS_UNIT_BYTES);
        let completion = self
            .completion_state
            .completed
            .pop()
            .expect("oversized completion remains at the ring front");
        let CompletedFrame::Sample(completion) = completion else {
            unreachable!("only an encoded sample has an oversized output")
        };
        let pts_us = completion.pts_us;
        drop(completion);
        self.finish_rejected_output(pts_us);
        EncoderError::OutputLimitExceeded {
            pts_us,
            limit: VT_ENCODED_OUTPUT_UPWARD_ADMISSION_BYTES_MAX,
        }
    }

    fn finish_rejected_output(&mut self, pts_us: u64) {
        if self.forced_keyframe_pts_us == Some(pts_us) {
            self.forced_keyframe_pts_us = None;
        }
        self.pending_force_keyframe = true;
        assert!(self.pending_force_keyframe);
        assert_ne!(self.forced_keyframe_pts_us, Some(pts_us));
    }

    fn finish_completed_output(&mut self, mut payload: EncodedBitstream) -> EncodedBitstream {
        assert!(!payload.data.is_empty(), "polled payload non-empty");
        assert!(
            payload.data.len() <= VT_ENCODED_OUTPUT_UPWARD_ADMISSION_BYTES_MAX,
            "polled payload bounded"
        );
        if self.forced_keyframe_pts_us == Some(payload.pts_us) {
            self.forced_keyframe_pts_us = None;
            if !payload.is_keyframe {
                self.pending_force_keyframe = true;
            }
        }
        if let Some(native_token) = payload.ltr_token {
            if self.ltr_enabled {
                payload.ltr_token = Some(self.issue_ltr_token(native_token));
            } else {
                payload.ltr_token = None;
            }
        }
        payload
    }

    fn reserve_completion_capacity(&mut self, pts_us: u64) -> Result<(), EncoderError> {
        self.drain_completion_events();
        self.ensure_callback_operational()?;
        let reservation_count = self.completion_state.reservation_count();
        if !self.completion_state.reserve(pts_us) {
            return Err(EncoderError::WouldBlock {
                vendor: "vt-compression-completion-capacity",
                status: i64::try_from(reservation_count)
                    .expect("bounded completion count must fit i64"),
            });
        }
        Ok(())
    }

    fn cancel_completion(&mut self, pts_us: u64) -> bool {
        self.drain_completion_events();
        self.completion_state.cancel(pts_us)
    }

    fn encode_frame_once(
        &mut self,
        pixel_buffer: CvPixelBufferRef,
        pic_params: PicParams,
        force_keyframe: bool,
        ltr_refresh: bool,
    ) -> Result<u64, EncoderError> {
        assert!(!pixel_buffer.is_null(), "encode pixel buffer non-null");
        assert!(self.frame_interval_us > 0, "frame interval positive");
        let pts_us = pic_params.pts_us;
        if pts_us < self.next_pts_us {
            let previous_pts_us = self
                .next_pts_us
                .checked_sub(1)
                .expect("positive next timestamp has a predecessor");
            return Err(EncoderError::TimestampNotMonotonic {
                previous_pts_us,
                pts_us,
            });
        }
        let next_pts_us = pts_us
            .checked_add(1)
            .ok_or(EncoderError::TimestampOutOfRange { pts_us })?;
        let pts_value =
            i64::try_from(pts_us).map_err(|_| EncoderError::TimestampOutOfRange { pts_us })?;
        let duration_value = i64::try_from(self.frame_interval_us)
            .expect("bounded frame interval must fit signed CoreMedia time");
        let refcon_value =
            usize::try_from(pts_us).map_err(|_| EncoderError::TimestampOutOfRange { pts_us })?;
        let pts = CmTime {
            value: pts_value,
            timescale: 1_000_000,
            flags: KCM_TIME_FLAGS_VALID,
            epoch: 0,
        };
        let dur = CmTime {
            value: duration_value,
            timescale: 1_000_000,
            flags: KCM_TIME_FLAGS_VALID,
            epoch: 0,
        };
        let mut flags_out: u32 = 0;
        let refcon = refcon_value as *mut c_void;
        let frame_properties = self.frame_properties.select(force_keyframe, ltr_refresh);
        self.reserve_completion_capacity(pts_us)?;
        let enc_status = unsafe {
            VTCompressionSessionEncodeFrame(
                self.session.as_ptr(),
                pixel_buffer,
                pts,
                dur,
                frame_properties,
                refcon,
                &mut flags_out,
            )
        };
        if enc_status != NOERR {
            self.cancel_completion(pts_us);
            if enc_status == KVT_INVALID_SESSION_ERR {
                return Err(EncoderError::ResourceLost {
                    vendor: "vt-compression-encode",
                    status: enc_status as i64,
                });
            }
            return Err(EncoderError::EncodeFailed {
                vendor: "vt-compression-encode",
                status: enc_status as i64,
            });
        }
        self.next_pts_us = next_pts_us;
        if flags_out & KVT_ENCODE_INFO_FRAME_DROPPED != 0 {
            self.cancel_completion(pts_us);
            return Err(EncoderError::WouldBlock {
                vendor: "vt-compression-frame-dropped",
                status: i64::from(flags_out),
            });
        }
        Ok(pts_us)
    }

    pub fn encode_pixel_buffer(
        &mut self,
        pixel_buffer: &CVPixelBuffer,
        pic_params: PicParams,
    ) -> Result<u64, EncoderError> {
        self.encode_pixel_buffer_ref(cv_pixel_buffer_ref(pixel_buffer), pic_params)
    }

    fn encode_pixel_buffer_ref(
        &mut self,
        pixel_buffer: CvPixelBufferRef,
        pic_params: PicParams,
    ) -> Result<u64, EncoderError> {
        assert!(
            !pixel_buffer.is_null(),
            "encode source pixel buffer non-null"
        );
        self.ensure_session_active()?;
        let keyframe_requested = pic_params.force_keyframe || self.pending_force_keyframe;
        let force_keyframe = keyframe_requested && self.forced_keyframe_pts_us.is_none();
        let ltr_refresh = self.pending_ltr_refresh && !force_keyframe;
        let pts_us =
            self.encode_frame_once(pixel_buffer, pic_params, force_keyframe, ltr_refresh)?;
        if force_keyframe {
            assert!(
                self.forced_keyframe_pts_us.is_none(),
                "only one forced keyframe may be in flight"
            );
            self.forced_keyframe_pts_us = Some(pts_us);
            self.pending_force_keyframe = false;
        }
        if ltr_refresh {
            self.pending_ltr_refresh = false;
        }
        Ok(pts_us)
    }

    fn encode_one(
        &mut self,
        slot: HandoffSlot,
        pic_params: PicParams,
    ) -> Result<u64, EncoderError> {
        assert!(
            slot.surface_address != 0,
            "encode IOSurface address non-zero"
        );
        let slot_index = slot.slot_index as usize;
        let Some(entry) = self.surfaces.get(slot_index).and_then(Option::as_ref) else {
            return Err(EncoderError::SlotUnknown {
                slot_index: slot.slot_index,
            });
        };
        assert!(!entry.surface.is_null(), "cached slot surface non-null");
        if entry.surface as u64 != slot.surface_address {
            return Err(EncoderError::SlotUnknown {
                slot_index: slot.slot_index,
            });
        }
        assert!(
            !entry.pixel_buffer.is_null(),
            "cached pixel buffer non-null"
        );
        let pixel_buffer = entry.pixel_buffer;
        self.encode_pixel_buffer_ref(pixel_buffer, pic_params)
    }

    pub fn encode_shared_surface(
        &mut self,
        slot: HandoffSlot,
        pic_params: PicParams,
    ) -> Result<u64, EncoderError> {
        self.ensure_session_active()?;
        self.encode_one(slot, pic_params)
    }
}

impl Drop for VtCompressionHandoff {
    fn drop(&mut self) {
        self.shutdown();
        release_invalidated_compression_session(self.session);
        for slot in &mut self.surfaces {
            if let Some(entry) = slot.take() {
                assert!(!entry.pixel_buffer.is_null());
                unsafe { CVPixelBufferRelease(entry.pixel_buffer) };
            }
        }
    }
}

impl VtCompressionHandoff {
    pub fn register_slot(&mut self, surface: &IoSurface) -> Result<HandoffSlot, EncoderError> {
        let surface = (surface as *const IoSurface).cast_mut().cast::<c_void>();
        self.ensure_session_active()?;
        if surface.is_null() {
            return Err(EncoderError::SlotUnknown {
                slot_index: u32::MAX,
            });
        }
        let iosurface_address = surface as u64;
        if self
            .surfaces
            .iter()
            .flatten()
            .any(|entry| entry.surface == surface)
        {
            return Err(EncoderError::RegisterFailed {
                vendor: "vt-duplicate-iosurface",
                status: -1,
            });
        }
        let slot_index =
            self.surfaces
                .iter()
                .position(Option::is_none)
                .ok_or(EncoderError::WouldBlock {
                    vendor: "vt-surface-slot-capacity",
                    status: VT_SURFACE_SLOT_CAPACITY as i64,
                })?;
        let mut pixel_buffer: CvPixelBufferRef = ptr::null_mut();
        let status = unsafe {
            CVPixelBufferCreateWithIOSurface(
                kCFAllocatorDefault,
                surface,
                ptr::null(),
                &mut pixel_buffer,
            )
        };
        if status != 0 {
            if !pixel_buffer.is_null() {
                unsafe { CVPixelBufferRelease(pixel_buffer) };
            }
            return Err(EncoderError::RegisterFailed {
                vendor: "vt-cv-create",
                status: status as i64,
            });
        }
        if pixel_buffer.is_null() {
            return Err(EncoderError::RegisterFailed {
                vendor: "vt-cv-create",
                status: -1,
            });
        }
        let pixel_width = unsafe { CVPixelBufferGetWidth(pixel_buffer) };
        let pixel_height = unsafe { CVPixelBufferGetHeight(pixel_buffer) };
        let pixel_format = unsafe { CVPixelBufferGetPixelFormatType(pixel_buffer) };
        let supported_pixel_format = matches!(
            pixel_format,
            CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE
                | CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE
        );
        if pixel_width != self.dims.width as usize {
            unsafe { CVPixelBufferRelease(pixel_buffer) };
            return Err(EncoderError::RegisterFailed {
                vendor: "vt-cv-iosurface-format",
                status: i64::from(pixel_format),
            });
        }
        if pixel_height != self.dims.height as usize {
            unsafe { CVPixelBufferRelease(pixel_buffer) };
            return Err(EncoderError::RegisterFailed {
                vendor: "vt-cv-iosurface-format",
                status: i64::from(pixel_format),
            });
        }
        if !supported_pixel_format {
            unsafe { CVPixelBufferRelease(pixel_buffer) };
            return Err(EncoderError::RegisterFailed {
                vendor: "vt-cv-iosurface-format",
                status: i64::from(pixel_format),
            });
        }
        self.surfaces[slot_index] = Some(SlotSurface {
            surface,
            pixel_buffer,
        });
        let idx = u32::try_from(slot_index).expect("bounded VideoToolbox slot index must fit u32");
        let slot = HandoffSlot::new(idx, iosurface_address);
        assert_eq!(
            slot.surface_address, iosurface_address,
            "IOSurface address preserved"
        );
        assert!(self.surfaces[slot_index].is_some(), "slot registered");
        Ok(slot)
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct VtBitstreamProbe {
    pub h264: bool,
    pub h265: bool,
}

impl VtBitstreamProbe {
    pub fn any(&self) -> bool {
        self.h264 || self.h265
    }
}

pub fn videotoolbox_bitstream_probe() -> VtBitstreamProbe {
    VtBitstreamProbe {
        h264: probe_codec_bitstream(HardwareEncodeCodec::H264),
        h265: probe_codec_bitstream(HardwareEncodeCodec::H265),
    }
}

pub fn videotoolbox_ltr_recovery_probe() -> bool {
    std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        probe_ltr_recovery().unwrap_or(false)
    }))
    .unwrap_or(false)
}

fn probe_codec_bitstream(codec: HardwareEncodeCodec) -> bool {
    std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| {
        encode_one_synthetic_keyframe(codec).is_ok()
    }))
    .unwrap_or(false)
}

fn probe_encoder_error(vendor: &'static str) -> EncoderError {
    EncoderError::EncodeFailed { vendor, status: 0 }
}

fn cv_pixel_buffer_ref(pixel_buffer: &CVPixelBuffer) -> CvPixelBufferRef {
    (pixel_buffer as *const CVPixelBuffer)
        .cast_mut()
        .cast::<c_void>()
}

fn encode_one_synthetic_keyframe(codec: HardwareEncodeCodec) -> Result<(), EncoderError> {
    let dims = EncoderDims::new(1280, 720);
    let mut handoff = VtCompressionHandoff::try_new(VtCompressionSettings {
        dims,
        frame_rate: EncoderFrameRate::from_fps(30),
        bitrate_bps: VT_BITRATE_BPS_DEFAULT,
        codec,
        keyframe_gop_frames: None,
        color: ColorMetadata::bt709_limited(),
        temporal_layers: false,
    })?;
    let pb = make_cv_nv12_pixel_buffer(1280, 720)?;
    let surface = objc2_core_video::CVPixelBufferGetIOSurface(Some(&pb))
        .ok_or(probe_encoder_error("vt-probe-no-iosurface"))?;
    let slot = handoff.register_slot(&surface)?;
    handoff.request_keyframe();
    handoff.encode_shared_surface(slot, PicParams::new(0, true))?;
    handoff.complete_probe_frames()?;
    let payload = handoff
        .take_completed_result()?
        .ok_or(probe_encoder_error("vt-probe-no-bitstream"))?;
    if payload.data.is_empty() {
        return Err(probe_encoder_error("vt-probe-bitstream-invalid"));
    }
    if !payload.data.starts_with(&ANNEXB_START_CODE) {
        return Err(probe_encoder_error("vt-probe-bitstream-invalid"));
    }
    Ok(())
}

fn probe_ltr_recovery() -> Result<bool, EncoderError> {
    let dims = EncoderDims::new(1280, 720);
    let mut handoff = VtCompressionHandoff::try_new(VtCompressionSettings {
        dims,
        frame_rate: EncoderFrameRate::from_fps(30),
        bitrate_bps: VT_BITRATE_BPS_DEFAULT,
        codec: HardwareEncodeCodec::H264,
        keyframe_gop_frames: None,
        color: ColorMetadata::bt709_limited(),
        temporal_layers: false,
    })?;
    handoff.set_ltr_enabled(true)?;
    let pb = make_cv_nv12_pixel_buffer(1280, 720)?;
    let surface = objc2_core_video::CVPixelBufferGetIOSurface(Some(&pb))
        .ok_or(probe_encoder_error("vt-probe-no-iosurface"))?;
    let slot = handoff.register_slot(&surface)?;
    handoff.request_ltr_refresh();
    handoff.encode_shared_surface(slot, PicParams::new(0, false))?;
    handoff.complete_probe_frames()?;
    let anchor = handoff
        .take_completed_result()?
        .ok_or(probe_encoder_error("vt-probe-no-anchor"))?;
    let Some(token) = anchor.ltr_token else {
        return Ok(false);
    };
    handoff.acknowledge_ltr_token(token)?;
    for index in 1..3u64 {
        handoff.encode_shared_surface(slot, PicParams::new(index * 33_333, false))?;
        handoff.complete_probe_frames()?;
        drop(
            handoff
                .take_completed_result()?
                .ok_or(probe_encoder_error("vt-probe-no-intermediate"))?,
        );
    }
    handoff.request_ltr_refresh();
    handoff.encode_shared_surface(slot, PicParams::new(3 * 33_333, false))?;
    handoff.complete_probe_frames()?;
    let recovery = handoff
        .take_completed_result()?
        .ok_or(probe_encoder_error("vt-probe-no-recovery"))?;
    Ok(!recovery.is_keyframe)
}

pub(crate) fn make_cv_nv12_pixel_buffer(
    width: u32,
    height: u32,
) -> Result<objc2_core_foundation::CFRetained<objc2_core_video::CVPixelBuffer>, EncoderError> {
    use core::ptr::NonNull;
    use objc2_core_foundation::{CFDictionary, CFRetained};
    use objc2_core_video::CVPixelBuffer;

    let mut empty_keys: [*const c_void; 0] = [];
    let mut empty_vals: [*const c_void; 0] = [];
    if width == 0 {
        return Err(EncoderError::DimensionsOutOfRange { width, height });
    }
    if height == 0 {
        return Err(EncoderError::DimensionsOutOfRange { width, height });
    }
    if width > MAX_FRAME_WIDTH {
        return Err(EncoderError::DimensionsOutOfRange { width, height });
    }
    if height > MAX_FRAME_HEIGHT {
        return Err(EncoderError::DimensionsOutOfRange { width, height });
    }
    if !width.is_multiple_of(2) {
        return Err(EncoderError::DimensionsOutOfRange { width, height });
    }
    if !height.is_multiple_of(2) {
        return Err(EncoderError::DimensionsOutOfRange { width, height });
    }
    let iosurf_dict: CFRetained<CFDictionary> = unsafe {
        CFDictionary::new(
            None,
            empty_keys.as_mut_ptr(),
            empty_vals.as_mut_ptr(),
            0,
            &objc2_core_foundation::kCFTypeDictionaryKeyCallBacks,
            &objc2_core_foundation::kCFTypeDictionaryValueCallBacks,
        )
    }
    .ok_or(EncoderError::SessionInitFailed {
        vendor: "vt-probe-iosurface-properties",
        status: -1,
    })?;
    let key_ref: &objc2_core_foundation::CFString =
        unsafe { objc2_core_video::kCVPixelBufferIOSurfacePropertiesKey };
    let key_ptr: *const c_void = key_ref as *const _ as *const c_void;
    let val_ptr: *const c_void = &*iosurf_dict as *const _ as *const c_void;
    let mut keys = [key_ptr];
    let mut vals = [val_ptr];
    let attrs: CFRetained<CFDictionary> = unsafe {
        CFDictionary::new(
            None,
            keys.as_mut_ptr(),
            vals.as_mut_ptr(),
            1,
            &objc2_core_foundation::kCFTypeDictionaryKeyCallBacks,
            &objc2_core_foundation::kCFTypeDictionaryValueCallBacks,
        )
    }
    .ok_or(EncoderError::SessionInitFailed {
        vendor: "vt-probe-pixel-buffer-attributes",
        status: -1,
    })?;
    let mut out: *mut CVPixelBuffer = std::ptr::null_mut();
    let status = unsafe {
        objc2_core_video::CVPixelBufferCreate(
            None,
            width as usize,
            height as usize,
            CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE,
            Some(&attrs),
            NonNull::new(&mut out).expect("out pointer non-null"),
        )
    };
    if status != 0 {
        if let Some(out) = NonNull::new(out) {
            drop(unsafe { CFRetained::from_raw(out) });
        }
        return Err(EncoderError::SessionInitFailed {
            vendor: "vt-probe-pixel-buffer",
            status: status as i64,
        });
    }
    let out = NonNull::new(out).ok_or(EncoderError::SessionInitFailed {
        vendor: "vt-probe-pixel-buffer",
        status: -1,
    })?;
    Ok(unsafe { CFRetained::from_raw(out) })
}
