// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ffi::c_void;

use objc2::AnyThread;
use objc2::rc::Retained;
use objc2::runtime::{NSObject, NSObjectProtocol, ProtocolObject};
use objc2::sel;
use objc2_core_foundation::{CFString, CGRect};
use objc2_core_media::{CMSampleBuffer, CMTime, CMTimeFlags};
use objc2_core_video::kCVImageBufferYCbCrMatrix_ITU_R_709_2;
use objc2_foundation::{NSArray, NSError, NSString};
use objc2_screen_capture_kit::{
    SCCaptureDynamicRange, SCContentFilter, SCDisplay, SCShareableContent, SCStream,
    SCStreamConfiguration, SCStreamOutput, SCStreamOutputType, SCWindow,
};

use super::config::{FPS_MAX, FPS_MIN, QUEUE_DEPTH_MIN, SckCaptureConfig};
use super::source::{
    ContentGeometry, DisplayScale, MacSource, PointRect, checked_positive_rounded_dimension,
    window_point_pixel_scale,
};
use crate::video::format::{screen_frame_interval, screen_source_update_interval};

const DISPLAY_SOURCE_LIMIT: usize = 16;
const WINDOW_ENUMERATION_LIMIT: usize = 4096;
const NANOSECONDS_PER_SECOND: i32 = 1_000_000_000;

#[link(name = "CoreGraphics", kind = "framework")]
unsafe extern "C" {
    #[link_name = "kCGColorSpaceSRGB"]
    static CG_COLOR_SPACE_SRGB: &'static CFString;
    fn CGPreflightScreenCaptureAccess() -> bool;
    fn CGDisplayCopyDisplayMode(display: u32) -> *mut c_void;
    fn CGDisplayModeGetPixelWidth(mode: *const c_void) -> usize;
    fn CGDisplayModeGetPixelHeight(mode: *const c_void) -> usize;
    fn CGDisplayModeRelease(mode: *mut c_void);
}

pub(super) fn screen_recording_preflight() -> bool {
    unsafe { CGPreflightScreenCaptureAccess() }
}

fn responds_to(object: &NSObject, selector: objc2::runtime::Sel) -> bool {
    object.respondsToSelector(selector)
}

pub(super) fn cmtime_seconds(value: i64, timescale: i32) -> CMTime {
    CMTime {
        value,
        timescale,
        flags: CMTimeFlags(1),
        epoch: 0,
    }
}

pub(super) fn sample_buffer_output_presentation_timestamp_us(
    sample_buffer: &CMSampleBuffer,
) -> Option<i64> {
    let timestamp = unsafe { sample_buffer.output_presentation_time_stamp() };
    if !timestamp.flags.contains(CMTimeFlags::Valid) {
        return None;
    }
    if timestamp
        .flags
        .intersects(CMTimeFlags::ImpliedValueFlagsMask)
    {
        return None;
    }
    if timestamp.timescale <= 0 || timestamp.value <= 0 || timestamp.epoch != 0 {
        return None;
    }
    let value = timestamp.value as i128;
    let timescale = timestamp.timescale as i128;
    let timestamp_us = (value * 1_000_000) / timescale;
    let timestamp_us = i64::try_from(timestamp_us).ok()?;
    if timestamp_us <= 0 {
        return None;
    }
    Some(timestamp_us)
}

pub(super) fn sc_stream_add_stream_output(
    stream: &SCStream,
    output: &ProtocolObject<dyn SCStreamOutput>,
    output_type: SCStreamOutputType,
    queue: Option<&dispatch2::DispatchQueue>,
) -> Result<(), Retained<NSError>> {
    unsafe { stream.addStreamOutput_type_sampleHandlerQueue_error(output, output_type, queue) }
}

fn filter_content_rect_if_available(filter: &SCContentFilter) -> Option<CGRect> {
    let object: &NSObject = filter.as_ref();
    if !responds_to(object, sel!(contentRect)) {
        return None;
    }
    let rect = unsafe { filter.contentRect() };
    if !rect.size.width.is_finite() || !rect.size.height.is_finite() {
        return None;
    }
    if rect.size.width <= 0.0 || rect.size.height <= 0.0 {
        return None;
    }
    Some(rect)
}

fn filter_point_pixel_scale_if_available(filter: &SCContentFilter) -> Option<f64> {
    let object: &NSObject = filter.as_ref();
    if !responds_to(object, sel!(pointPixelScale)) {
        return None;
    }
    let scale = f64::from(unsafe { filter.pointPixelScale() });
    if !scale.is_finite() || scale <= 0.0 {
        return None;
    }
    Some(scale)
}

fn cfg_set_scales_to_fit_if_available(cfg: &SCStreamConfiguration, scales_to_fit: bool) {
    let object: &NSObject = cfg.as_ref();
    if responds_to(object, sel!(setScalesToFit:)) {
        unsafe { cfg.setScalesToFit(scales_to_fit) };
    }
}

fn cfg_set_preserves_aspect_ratio_if_available(cfg: &SCStreamConfiguration) {
    let object: &NSObject = cfg.as_ref();
    if responds_to(object, sel!(setPreservesAspectRatio:)) {
        unsafe { cfg.setPreservesAspectRatio(true) };
    }
}

fn cfg_set_capture_dynamic_range_sdr_if_available(cfg: &SCStreamConfiguration) {
    let object: &NSObject = cfg.as_ref();
    if responds_to(object, sel!(setCaptureDynamicRange:)) {
        unsafe { cfg.setCaptureDynamicRange(SCCaptureDynamicRange::SDR) };
    }
}

fn cfg_set_stream_name_if_available(cfg: &SCStreamConfiguration, name: &NSString) {
    let object: &NSObject = cfg.as_ref();
    if responds_to(object, sel!(setStreamName:)) {
        unsafe { cfg.setStreamName(Some(name)) };
    }
}

fn cfg_set_sdr_color_contract(cfg: &SCStreamConfiguration) {
    let color_space = unsafe { CG_COLOR_SPACE_SRGB };
    let color_matrix = unsafe { kCVImageBufferYCbCrMatrix_ITU_R_709_2 };
    unsafe {
        cfg.setColorSpaceName(color_space);
        cfg.setColorMatrix(color_matrix);
    }
    let configured_color_space = unsafe { cfg.colorSpaceName() };
    let configured_color_matrix = unsafe { cfg.colorMatrix() };
    assert!(&*configured_color_space == color_space);
    assert!(&*configured_color_matrix == color_matrix);
}

pub(super) fn minimum_frame_interval(target_fps: u32) -> CMTime {
    assert!(target_fps >= FPS_MIN);
    assert!(target_fps <= FPS_MAX);
    let interval = screen_source_update_interval(screen_frame_interval(target_fps));
    let interval_ns = interval.as_nanos();
    assert!(interval_ns > 0);
    assert!(interval_ns <= i64::MAX as u128);
    cmtime_seconds(interval_ns as i64, NANOSECONDS_PER_SECOND)
}

fn apply_capture_config(cfg: &SCStreamConfiguration, capture: &SckCaptureConfig) {
    assert!(capture.target_fps() >= FPS_MIN);
    assert!(capture.queue_depth() >= QUEUE_DEPTH_MIN);
    unsafe {
        cfg.setQueueDepth(capture.queue_depth() as isize);
        cfg.setPixelFormat(capture.pixel_format().as_fourcc());
        cfg.setMinimumFrameInterval(minimum_frame_interval(capture.target_fps()));
    }
    cfg_set_sdr_color_contract(cfg);
    cfg_set_capture_dynamic_range_sdr_if_available(cfg);
}

pub(super) struct StreamGeometry {
    pub width: u32,
    pub height: u32,
    pub shows_cursor: bool,
    pub capture: SckCaptureConfig,
}

pub(super) fn build_stream_configuration(
    geometry: &StreamGeometry,
    source: MacSource,
) -> Retained<SCStreamConfiguration> {
    assert!(geometry.width >= super::config::OUTPUT_DIMENSION_MIN);
    assert!(geometry.height >= super::config::OUTPUT_DIMENSION_MIN);
    let configuration = unsafe { SCStreamConfiguration::new() };
    unsafe {
        configuration.setWidth(geometry.width as usize);
        configuration.setHeight(geometry.height as usize);
        configuration.setShowsCursor(geometry.shows_cursor);
    }
    cfg_set_scales_to_fit_if_available(&configuration, true);
    cfg_set_preserves_aspect_ratio_if_available(&configuration);
    apply_capture_config(&configuration, &geometry.capture);
    let stream_name = NSString::from_str(&format!(
        "Fluxer voice screen share ({}:{})",
        source.kind(),
        source.id()
    ));
    cfg_set_stream_name_if_available(&configuration, &stream_name);
    assert_eq!(unsafe { configuration.width() }, geometry.width as usize);
    assert_eq!(unsafe { configuration.height() }, geometry.height as usize);
    configuration
}

fn point_rect(rect: CGRect) -> PointRect {
    PointRect {
        x: rect.origin.x,
        y: rect.origin.y,
        width: rect.size.width,
        height: rect.size.height,
    }
}

fn display_pixel_size(display_id: u32) -> Option<(u32, u32)> {
    let mode = unsafe { CGDisplayCopyDisplayMode(display_id) };
    if mode.is_null() {
        return None;
    }
    let width = unsafe { CGDisplayModeGetPixelWidth(mode) };
    let height = unsafe { CGDisplayModeGetPixelHeight(mode) };
    unsafe { CGDisplayModeRelease(mode) };
    let width = u32::try_from(width).ok().filter(|width| *width > 0)?;
    let height = u32::try_from(height).ok().filter(|height| *height > 0)?;
    Some((width, height))
}

fn display_scale(display: &SCDisplay) -> Option<DisplayScale> {
    let points = unsafe { display.width() };
    if points <= 0 {
        return None;
    }
    let (pixel_width, _) = display_pixel_size(unsafe { display.displayID() })?;
    let frame = point_rect(unsafe { display.frame() });
    Some(DisplayScale {
        frame,
        point_pixel_scale: f64::from(pixel_width) / points as f64,
    })
}

fn display_geometry(display: &SCDisplay) -> Result<ContentGeometry, String> {
    let scale = display_scale(display)
        .ok_or_else(|| "the display mode of the shared screen is unavailable".to_owned())?;
    Ok(ContentGeometry {
        width_points: unsafe { display.width() } as f64,
        height_points: unsafe { display.height() } as f64,
        point_pixel_scale: scale.point_pixel_scale,
    })
}

fn window_geometry(
    content: &SCShareableContent,
    window: &SCWindow,
) -> Result<ContentGeometry, String> {
    let frame = point_rect(unsafe { window.frame() });
    checked_positive_rounded_dimension(frame.width)
        .ok_or_else(|| "SCWindow reported an invalid width".to_owned())?;
    checked_positive_rounded_dimension(frame.height)
        .ok_or_else(|| "SCWindow reported an invalid height".to_owned())?;
    let displays: Retained<NSArray<SCDisplay>> = unsafe { content.displays() };
    let count = displays.count().min(DISPLAY_SOURCE_LIMIT);
    let mut scales = [DisplayScale {
        frame: PointRect {
            x: 0.0,
            y: 0.0,
            width: 0.0,
            height: 0.0,
        },
        point_pixel_scale: 0.0,
    }; DISPLAY_SOURCE_LIMIT];
    let mut known = 0;
    for index in 0..count {
        if let Some(scale) = display_scale(&displays.objectAtIndex(index)) {
            scales[known] = scale;
            known += 1;
        }
    }
    let point_pixel_scale = window_point_pixel_scale(frame, &scales[..known]).unwrap_or(1.0);
    Ok(ContentGeometry {
        width_points: frame.width,
        height_points: frame.height,
        point_pixel_scale,
    })
}

pub(super) fn filter_geometry(
    filter: &SCContentFilter,
    fallback: ContentGeometry,
) -> ContentGeometry {
    match (
        filter_content_rect_if_available(filter),
        filter_point_pixel_scale_if_available(filter),
    ) {
        (Some(rect), Some(point_pixel_scale)) => ContentGeometry {
            width_points: rect.size.width,
            height_points: rect.size.height,
            point_pixel_scale,
        },
        _ => fallback,
    }
}

pub(super) fn build_filter_for_source(
    content: &SCShareableContent,
    source: MacSource,
) -> Result<(Retained<SCContentFilter>, ContentGeometry), String> {
    match source {
        MacSource::Display(display_id) => {
            let displays: Retained<NSArray<SCDisplay>> = unsafe { content.displays() };
            let count = displays.count().min(DISPLAY_SOURCE_LIMIT);
            let display = (0..count)
                .map(|index| displays.objectAtIndex(index))
                .find(|display| unsafe { display.displayID() } == display_id)
                .ok_or_else(|| format!("no shareable display has id {display_id}"))?;
            let geometry = display_geometry(&display)?;
            let empty: Retained<NSArray<SCWindow>> = NSArray::new();
            let filter = unsafe {
                SCContentFilter::initWithDisplay_excludingWindows(
                    SCContentFilter::alloc(),
                    &display,
                    &empty,
                )
            };
            Ok((filter, geometry))
        }
        MacSource::Window(window_id) => {
            let windows: Retained<NSArray<SCWindow>> = unsafe { content.windows() };
            let count = windows.count().min(WINDOW_ENUMERATION_LIMIT);
            let window = (0..count)
                .map(|index| windows.objectAtIndex(index))
                .find(|window| unsafe { window.windowID() } == window_id)
                .ok_or_else(|| format!("no shareable window has id {window_id}"))?;
            let geometry = window_geometry(content, &window)?;
            let filter = unsafe {
                SCContentFilter::initWithDesktopIndependentWindow(SCContentFilter::alloc(), &window)
            };
            Ok((filter, geometry))
        }
    }
}

pub(super) fn sck_classes_present() -> bool {
    objc2::runtime::AnyClass::get(c"SCStream").is_some()
}
