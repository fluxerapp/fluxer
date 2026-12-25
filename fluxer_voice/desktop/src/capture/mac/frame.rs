// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ffi::c_void;

use objc2_core_foundation::{CFNumberType, CFString, CFType};
use objc2_core_media::CMSampleBuffer;
use objc2_core_video::{
    CVPixelBuffer, CVPixelBufferGetHeightOfPlane, CVPixelBufferGetPlaneCount,
    CVPixelBufferGetWidthOfPlane, kCVImageBufferColorPrimaries_ITU_R_709_2,
    kCVImageBufferColorPrimariesKey, kCVImageBufferTransferFunction_ITU_R_709_2,
    kCVImageBufferTransferFunction_sRGB, kCVImageBufferTransferFunctionKey,
    kCVImageBufferYCbCrMatrix_ITU_R_709_2, kCVImageBufferYCbCrMatrixKey,
};
use objc2_screen_capture_kit::{SCFrameStatus, SCStreamFrameInfoStatus};

use super::config::SckPixelFormat;
use crate::video::format::core_video::{
    CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE, CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE,
};
use crate::video::format::{MAX_FRAME_HEIGHT, MAX_FRAME_WIDTH};
use crate::video::lease::{ColorMatrix, ColorMetadata, ColorPrimaries, ColorTransfer};

const FRAME_EDGE_MIN: u32 = 2;

#[link(name = "CoreFoundation", kind = "framework")]
unsafe extern "C" {
    fn CFArrayGetCount(array: *const c_void) -> isize;
    fn CFArrayGetValueAtIndex(array: *const c_void, index: isize) -> *const c_void;
    fn CFDictionaryGetValue(dictionary: *const c_void, key: *const c_void) -> *const c_void;
    fn CFNumberGetValue(number: *const c_void, number_type: isize, value: *mut c_void) -> u8;
}

#[link(name = "CoreMedia", kind = "framework")]
unsafe extern "C" {
    fn CMSampleBufferGetSampleAttachmentsArray(
        sample_buffer: *mut c_void,
        create_if_necessary: u8,
    ) -> *const c_void;
}

pub(super) fn valid_frame_dimensions(width: u32, height: u32) -> bool {
    if width < FRAME_EDGE_MIN || height < FRAME_EDGE_MIN {
        return false;
    }
    if !width.is_multiple_of(2) || !height.is_multiple_of(2) {
        return false;
    }
    width <= MAX_FRAME_WIDTH && height <= MAX_FRAME_HEIGHT
}

pub(super) fn nv12_pixel_format(pixel_format: u32) -> bool {
    matches!(
        pixel_format,
        CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_VIDEO_RANGE
            | CV_PIXEL_FORMAT_420YPCBCR8_BIPLANAR_FULL_RANGE
    )
}

pub(super) fn sck_source_color(pixel_format: SckPixelFormat) -> ColorMetadata {
    let color = ColorMetadata {
        primaries: ColorPrimaries::Bt709,
        transfer: ColorTransfer::Srgb,
        matrix: ColorMatrix::Bt709,
        range: pixel_format.range(),
    };
    assert_eq!(color.transfer, ColorTransfer::Srgb);
    assert!(!color.is_hdr());
    color
}

pub(super) fn screen_frame_has_content(sample_buffer: &CMSampleBuffer) -> bool {
    let sample_buffer = (sample_buffer as *const CMSampleBuffer)
        .cast_mut()
        .cast::<c_void>();
    let attachments = unsafe { CMSampleBufferGetSampleAttachmentsArray(sample_buffer, 0) };
    if attachments.is_null() {
        return false;
    }
    let attachment_count = unsafe { CFArrayGetCount(attachments) };
    if attachment_count <= 0 {
        return false;
    }
    let attachment = unsafe { CFArrayGetValueAtIndex(attachments, 0) };
    if attachment.is_null() {
        return false;
    }
    let status_key = unsafe { SCStreamFrameInfoStatus } as *const _ as *const c_void;
    let status_value = unsafe { CFDictionaryGetValue(attachment, status_key) };
    if status_value.is_null() {
        return false;
    }
    let mut status = -1_isize;
    let read_status = unsafe {
        CFNumberGetValue(
            status_value,
            CFNumberType::NSIntegerType.0,
            (&mut status as *mut isize).cast::<c_void>(),
        )
    };
    if read_status == 0 {
        return false;
    }
    status == SCFrameStatus::Complete.0 || status == SCFrameStatus::Started.0
}

fn attachment_agrees(pixel_buffer: &CVPixelBuffer, key: &CFString, accepted: &[&CFString]) -> bool {
    let Some(value) = (unsafe { pixel_buffer.attachment(key, std::ptr::null_mut()) }) else {
        return true;
    };
    let value: &CFType = &value;
    accepted.iter().any(|expected| {
        let expected: &CFType = expected;
        value == expected
    })
}

pub(super) fn sck_nv12_color_attachments_valid(pixel_buffer: &CVPixelBuffer) -> bool {
    let (primaries_key, primaries_bt709) = unsafe {
        (
            kCVImageBufferColorPrimariesKey,
            kCVImageBufferColorPrimaries_ITU_R_709_2,
        )
    };
    let (transfer_key, transfer_srgb, transfer_bt709) = unsafe {
        (
            kCVImageBufferTransferFunctionKey,
            kCVImageBufferTransferFunction_sRGB,
            kCVImageBufferTransferFunction_ITU_R_709_2,
        )
    };
    let (matrix_key, matrix_bt709) = unsafe {
        (
            kCVImageBufferYCbCrMatrixKey,
            kCVImageBufferYCbCrMatrix_ITU_R_709_2,
        )
    };
    attachment_agrees(pixel_buffer, primaries_key, &[primaries_bt709])
        && attachment_agrees(pixel_buffer, transfer_key, &[transfer_srgb, transfer_bt709])
        && attachment_agrees(pixel_buffer, matrix_key, &[matrix_bt709])
}

pub(super) fn nv12_pixel_buffer_layout_valid(
    pixel_buffer: &CVPixelBuffer,
    width: usize,
    height: usize,
) -> bool {
    if CVPixelBufferGetPlaneCount(pixel_buffer) != 2 {
        return false;
    }
    if CVPixelBufferGetWidthOfPlane(pixel_buffer, 0) != width {
        return false;
    }
    if CVPixelBufferGetHeightOfPlane(pixel_buffer, 0) != height {
        return false;
    }
    if CVPixelBufferGetWidthOfPlane(pixel_buffer, 1) != width / 2 {
        return false;
    }
    CVPixelBufferGetHeightOfPlane(pixel_buffer, 1) == height / 2
}
