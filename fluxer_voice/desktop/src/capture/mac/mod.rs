// SPDX-License-Identifier: AGPL-3.0-or-later

mod completion;
mod config;
mod frame;
mod geometry;
mod sck;
mod source;
mod stream;
mod support;
mod termination;

use std::sync::Arc;
use std::time::Duration;

use dispatch2::{DispatchQoS, DispatchQueue, GlobalQueueIdentifier};
use objc2::AnyThread;
use objc2::rc::autoreleasepool;
use objc2::runtime::ProtocolObject;
use objc2_screen_capture_kit::{SCStream, SCStreamOutputType};

use self::completion::{await_start, get_shareable_content};
use self::config::{QUEUE_DEPTH_DEFAULT, SckCaptureConfig, SckCaptureSettings, SckPixelFormat};
use self::frame::sck_source_color;
use self::geometry::{SckExpectedFrameDescriptor, SckFrozenGeometryConfiguration};
use self::sck::{
    StreamGeometry, build_filter_for_source, build_stream_configuration, filter_geometry,
    sc_stream_add_stream_output,
};
use self::source::{MacSource, resolve_source_pixels};
use self::stream::{
    CaptureFormat, CaptureShared, FluxerVoiceSCKScreenSource, StreamResources,
    build_scstream_sample_queue,
};
use self::support::{classify_support, current_macos_version, format_version};
use crate::capture::events::{CaptureEventKind, CaptureEvents, EventGate};
use crate::video::format::{
    clamp_screen_frame_rate, fit_requested_output_size, screen_frame_interval,
};
use crate::video::lease::{ColorMetadata, ColorRange, PixelFormat, VideoPreparation};

pub use self::stream::{MacCaptureCounters, MacFrameSink};
pub use self::support::NATIVE_CAPTURE_MIN_MACOS;

const CAPTURE_START_TIMEOUT: Duration = Duration::from_secs(30);
const CAPTURE_STOP_TIMEOUT: Duration = Duration::from_secs(5);
const CAPTURE_DROP_STOP_TIMEOUT: Duration = Duration::from_secs(2);

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct MacScreenCaptureRequest {
    pub source_id: String,
    pub frame_rate: u32,
    pub max_width: Option<u32>,
    pub max_height: Option<u32>,
    pub capture_cursor: bool,
    pub color_range: ColorRange,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MacScreenCaptureStarted {
    pub width: u32,
    pub height: u32,
    pub source_width: u32,
    pub source_height: u32,
    pub frame_rate: u32,
    pub cursor_capture: bool,
    pub color: ColorMetadata,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct MacCaptureDiagnostics {
    pub started: MacScreenCaptureStarted,
    pub counters: MacCaptureCounters,
    pub last_timestamp_us: i64,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SckAvailability {
    pub available: bool,
    pub reason: Option<String>,
    pub macos_version: String,
    pub screen_recording_granted: bool,
}

pub fn availability() -> SckAvailability {
    let version = current_macos_version();
    let support = classify_support(version);
    let screen_recording_granted = sck::screen_recording_preflight();
    let (available, reason) = if !support.supported {
        (false, Some(support.reason))
    } else if !sck::sck_classes_present() {
        (false, Some("ScreenCaptureKit is not present".to_owned()))
    } else {
        (true, None)
    };
    SckAvailability {
        available,
        reason,
        macos_version: format_version(version),
        screen_recording_granted,
    }
}

pub struct MacScreenCapture {
    shared: Arc<CaptureShared>,
    started: MacScreenCaptureStarted,
}

impl MacScreenCapture {
    pub fn start(
        request: MacScreenCaptureRequest,
        frame_sink: MacFrameSink,
        events: Arc<dyn CaptureEvents>,
    ) -> Result<Self, String> {
        autoreleasepool(|_| start_capture(request, frame_sink, events))
    }

    pub fn started(&self) -> MacScreenCaptureStarted {
        self.started
    }

    pub fn is_running(&self) -> bool {
        !self.shared.is_closing()
    }

    pub fn diagnostics(&self) -> MacCaptureDiagnostics {
        MacCaptureDiagnostics {
            started: self.started,
            counters: self.shared.counters(),
            last_timestamp_us: self.shared.last_timestamp_us(),
        }
    }

    pub fn stop(&mut self) -> Result<(), String> {
        if !self.shared.claim_close() {
            let finished = self.shared.wait_finished(CAPTURE_STOP_TIMEOUT);
            self.shared.close_events();
            if !finished {
                return Err(format!(
                    "the ScreenCaptureKit stream did not stop within {} ms",
                    CAPTURE_STOP_TIMEOUT.as_millis()
                ));
            }
            return Ok(());
        }
        let teardown = autoreleasepool(|_| self.shared.teardown(CAPTURE_STOP_TIMEOUT));
        self.shared.mark_finished();
        if teardown.is_ok() {
            self.shared.emit(
                CaptureEventKind::ClosedClean,
                "ScreenCaptureKit capture stopped",
            );
        }
        self.shared.close_events();
        teardown
    }
}

impl Drop for MacScreenCapture {
    fn drop(&mut self) {
        self.shared.close_events();
        if !self.shared.claim_close() {
            return;
        }
        let shared = Arc::clone(&self.shared);
        let queue = DispatchQueue::global_queue(GlobalQueueIdentifier::QualityOfService(
            DispatchQoS::Utility,
        ));
        queue.exec_async(move || {
            autoreleasepool(|_| {
                if let Err(error) = shared.teardown(CAPTURE_DROP_STOP_TIMEOUT) {
                    eprintln!("fluxer-voice: macOS screen capture drop cleanup failed: {error}");
                }
                shared.mark_finished();
            });
        });
    }
}

fn start_capture(
    request: MacScreenCaptureRequest,
    frame_sink: MacFrameSink,
    events: Arc<dyn CaptureEvents>,
) -> Result<MacScreenCapture, String> {
    let support = classify_support(current_macos_version());
    if !support.supported {
        return Err(support.reason);
    }
    let source = MacSource::parse(&request.source_id)?;
    let frame_rate = clamp_screen_frame_rate(request.frame_rate);
    let content = get_shareable_content(CAPTURE_START_TIMEOUT)
        .map_err(|error| format!("SCShareableContent could not be read: {error}"))?;
    let (filter, fallback_geometry) = build_filter_for_source(&content, source)?;
    let (source_width, source_height) =
        resolve_source_pixels(filter_geometry(&filter, fallback_geometry))?;
    let (width, height) = fit_requested_output_size(
        source_width,
        source_height,
        request.max_width,
        request.max_height,
    );
    let pixel_format = SckPixelFormat::for_range(request.color_range);
    let capture = SckCaptureConfig::new(SckCaptureSettings {
        target_fps: frame_rate,
        queue_depth: QUEUE_DEPTH_DEFAULT,
        pixel_format,
    })
    .map_err(|error| error.to_string())?;
    let configuration = build_stream_configuration(
        &StreamGeometry {
            width,
            height,
            shows_cursor: request.capture_cursor,
            capture,
        },
        source,
    );
    let color = sck_source_color(pixel_format);
    frame_sink.prepare_video(&VideoPreparation {
        width,
        height,
        format: PixelFormat::Nv12,
        adapter_luid: 0,
        color,
    })?;
    let gate = Arc::new(EventGate::new(events));
    let shared = CaptureShared::new(
        Arc::clone(&gate),
        frame_sink,
        CaptureFormat {
            width,
            height,
            color,
            frame_interval: screen_frame_interval(frame_rate),
            slot_count: capture.queue_depth(),
        },
    );
    let configuration = SckFrozenGeometryConfiguration::new(configuration, width, height);
    let delegate = FluxerVoiceSCKScreenSource::new(
        &shared,
        pixel_format,
        SckExpectedFrameDescriptor {
            configuration: configuration.clone(),
            width,
            height,
            pixel_format: pixel_format.as_fourcc(),
        },
    );
    let stream = unsafe {
        SCStream::initWithFilter_configuration_delegate(
            SCStream::alloc(),
            &filter,
            configuration.stream_configuration(),
            Some(ProtocolObject::from_ref(&*delegate)),
        )
    };
    let sample_queue = build_scstream_sample_queue(source);
    if let Err(error) = sc_stream_add_stream_output(
        &stream,
        ProtocolObject::from_ref(&*delegate),
        SCStreamOutputType::Screen,
        Some(&sample_queue),
    ) {
        delegate.clear_inner();
        gate.close();
        return Err(format!(
            "SCStream rejected the screen output: {}",
            completion::ns_error_message(&error)
        ));
    }
    shared.install(StreamResources {
        delegate: delegate.clone(),
        stream: stream.clone(),
        sample_queue,
    });
    let started = MacScreenCaptureStarted {
        width,
        height,
        source_width,
        source_height,
        frame_rate,
        cursor_capture: request.capture_cursor,
        color,
    };
    let start_result = await_start(&stream, CAPTURE_START_TIMEOUT)
        .map_err(|error| format!("SCStream startCapture failed: {error}"))
        .and_then(|()| {
            if delegate.stream_is_stopped() {
                return Err("SCStream stopped during startCapture".to_owned());
            }
            if delegate.callback_failed() {
                return Err("an SCStream callback failed during startCapture".to_owned());
            }
            Ok(())
        });
    if let Err(error) = start_result {
        abort_start(&shared);
        return Err(match shared.start_failure() {
            Some(reason) => format!("{error}: {reason}"),
            None => error,
        });
    }
    if !shared.activate() {
        abort_start(&shared);
        return Err(match shared.start_failure() {
            Some(reason) => format!("SCStream stopped during startCapture: {reason}"),
            None => "SCStream stopped during startCapture".to_owned(),
        });
    }
    shared.emit(
        CaptureEventKind::Diagnostic,
        &format!(
            "ScreenCaptureKit started {}:{} at {width}x{height} from {source_width}x{source_height}, {frame_rate} fps, cursor {}, range {:?}",
            source.kind(),
            source.id(),
            request.capture_cursor,
            color.range
        ),
    );
    Ok(MacScreenCapture { shared, started })
}

fn abort_start(shared: &CaptureShared) {
    shared.close_events();
    if !shared.claim_close() {
        shared.wait_finished(CAPTURE_STOP_TIMEOUT);
        return;
    }
    if let Err(error) = shared.teardown(CAPTURE_STOP_TIMEOUT) {
        eprintln!("fluxer-voice: macOS screen capture start rollback failed: {error}");
    }
    shared.mark_finished();
}
