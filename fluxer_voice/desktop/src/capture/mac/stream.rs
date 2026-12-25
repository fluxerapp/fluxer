// SPDX-License-Identifier: AGPL-3.0-or-later

use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::atomic::{AtomicBool, AtomicI64, AtomicU64, Ordering};
use std::sync::{Arc, Condvar, Mutex, Weak};
use std::time::Duration;

use dispatch2::{DispatchQoS, DispatchQueue, DispatchQueueAttr, DispatchRetained};
use objc2::rc::Retained;
use objc2::runtime::{NSObject, NSObjectProtocol};
use objc2::{AnyThread, DefinedClass, define_class, msg_send};
use objc2_core_media::CMSampleBuffer;
use objc2_core_video::{
    CVPixelBuffer, CVPixelBufferGetHeight, CVPixelBufferGetPixelFormatType, CVPixelBufferGetWidth,
};
use objc2_foundation::NSError;
use objc2_screen_capture_kit::{SCStream, SCStreamDelegate, SCStreamOutput, SCStreamOutputType};

use super::completion::{AsyncError, await_stop, is_sck_user_stop, ns_error_message};
use super::config::SckPixelFormat;
use super::frame::{
    nv12_pixel_buffer_layout_valid, nv12_pixel_format, sck_nv12_color_attachments_valid,
    screen_frame_has_content,
};
use super::geometry::{
    SckExpectedFrameDescriptor, SckFrameDescriptorObservation, SckGeometryRecovery,
};
use super::sck::sample_buffer_output_presentation_timestamp_us;
use super::source::MacSource;
use super::termination::{
    CaptureTerminationEvent, CaptureTerminationRequest, CaptureTerminationSignal,
    bounded_lifecycle_message,
};
use crate::capture::events::{CaptureEventKind, EventGate};
use crate::video::format::FramePacer;
use crate::video::lease::{
    ColorMetadata, CvPixelBufferSlot, FrameMetadata, FrameSink, LeaseSlot, PixelFormat,
    RetainedCvPixelBuffer, SinkOutcome,
};

pub type MacFrameSink = Arc<dyn FrameSink<CvPixelBufferSlot>>;

const NANOSECONDS_PER_MICROSECOND: u64 = 1_000;

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct MacCaptureCounters {
    pub accepted: u64,
    pub coalesced: u64,
    pub rejected: u64,
    pub paced: u64,
    pub without_slot: u64,
    pub without_content: u64,
    pub without_timestamp: u64,
    pub geometry_rejected: u64,
}

#[derive(Default)]
struct AtomicCounters {
    accepted: AtomicU64,
    coalesced: AtomicU64,
    rejected: AtomicU64,
    paced: AtomicU64,
    without_slot: AtomicU64,
    without_content: AtomicU64,
    without_timestamp: AtomicU64,
    geometry_rejected: AtomicU64,
}

fn bump(counter: &AtomicU64) {
    counter.fetch_add(1, Ordering::Relaxed);
}

impl AtomicCounters {
    fn snapshot(&self) -> MacCaptureCounters {
        MacCaptureCounters {
            accepted: self.accepted.load(Ordering::Relaxed),
            coalesced: self.coalesced.load(Ordering::Relaxed),
            rejected: self.rejected.load(Ordering::Relaxed),
            paced: self.paced.load(Ordering::Relaxed),
            without_slot: self.without_slot.load(Ordering::Relaxed),
            without_content: self.without_content.load(Ordering::Relaxed),
            without_timestamp: self.without_timestamp.load(Ordering::Relaxed),
            geometry_rejected: self.geometry_rejected.load(Ordering::Relaxed),
        }
    }
}

pub(super) struct StreamResources {
    pub delegate: Retained<FluxerVoiceSCKScreenSource>,
    pub stream: Retained<SCStream>,
    pub sample_queue: DispatchRetained<DispatchQueue>,
}

unsafe impl Send for StreamResources {}

pub(super) struct CaptureFormat {
    pub width: u32,
    pub height: u32,
    pub color: ColorMetadata,
    pub frame_interval: Duration,
    pub slot_count: u32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum CapturePhase {
    Starting,
    Active,
    Ended,
}

pub(super) struct CaptureShared {
    gate: Arc<EventGate>,
    frame_sink: MacFrameSink,
    slots: Box<[LeaseSlot<CvPixelBufferSlot>]>,
    width: u32,
    height: u32,
    color: ColorMetadata,
    active: AtomicBool,
    closing: AtomicBool,
    phase: parking_lot::Mutex<CapturePhase>,
    start_failure: parking_lot::Mutex<Option<String>>,
    finished: Mutex<bool>,
    finished_cv: Condvar,
    pacer: parking_lot::Mutex<FramePacer>,
    counters: AtomicCounters,
    last_timestamp_us: AtomicI64,
    resources: parking_lot::Mutex<Option<StreamResources>>,
    termination_queue: DispatchRetained<DispatchQueue>,
}

unsafe impl Send for CaptureShared {}
unsafe impl Sync for CaptureShared {}

impl CaptureShared {
    pub(super) fn new(
        gate: Arc<EventGate>,
        frame_sink: MacFrameSink,
        format: CaptureFormat,
    ) -> Arc<Self> {
        assert!(format.slot_count > 0);
        assert!(!format.frame_interval.is_zero());
        let slots = (0..format.slot_count)
            .map(|_| CvPixelBufferSlot::lease_slot())
            .collect::<Vec<_>>()
            .into_boxed_slice();
        Arc::new(Self {
            gate,
            frame_sink,
            slots,
            width: format.width,
            height: format.height,
            color: format.color,
            active: AtomicBool::new(false),
            closing: AtomicBool::new(false),
            phase: parking_lot::Mutex::new(CapturePhase::Starting),
            start_failure: parking_lot::Mutex::new(None),
            finished: Mutex::new(false),
            finished_cv: Condvar::new(),
            pacer: parking_lot::Mutex::new(FramePacer::new(format.frame_interval)),
            counters: AtomicCounters::default(),
            last_timestamp_us: AtomicI64::new(0),
            resources: parking_lot::Mutex::new(None),
            termination_queue: build_capture_termination_queue(),
        })
    }

    pub(super) fn termination_queue(&self) -> &DispatchQueue {
        &self.termination_queue
    }

    pub(super) fn install(&self, resources: StreamResources) {
        let replaced = self.resources.lock().replace(resources);
        assert!(replaced.is_none(), "a capture installs its stream once");
    }

    pub(super) fn activate(&self) -> bool {
        let mut phase = self.phase.lock();
        if *phase != CapturePhase::Starting || self.is_closing() {
            return false;
        }
        *phase = CapturePhase::Active;
        self.active.store(true, Ordering::Release);
        true
    }

    pub(super) fn start_failure(&self) -> Option<String> {
        self.start_failure.lock().clone()
    }

    fn end_phase(&self) -> CapturePhase {
        std::mem::replace(&mut *self.phase.lock(), CapturePhase::Ended)
    }

    pub(super) fn is_closing(&self) -> bool {
        self.closing.load(Ordering::Acquire)
    }

    pub(super) fn counters(&self) -> MacCaptureCounters {
        self.counters.snapshot()
    }

    pub(super) fn last_timestamp_us(&self) -> i64 {
        self.last_timestamp_us.load(Ordering::Acquire)
    }

    pub(super) fn emit(&self, kind: CaptureEventKind, message: &str) {
        self.gate.emit(kind, message);
    }

    pub(super) fn close_events(&self) {
        self.gate.close();
    }

    pub(super) fn claim_close(&self) -> bool {
        let claimed = !self.closing.swap(true, Ordering::AcqRel);
        if claimed {
            self.active.store(false, Ordering::Release);
        }
        claimed
    }

    pub(super) fn teardown(&self, timeout: Duration) -> Result<(), String> {
        assert!(self.is_closing());
        self.active.store(false, Ordering::Release);
        let Some(resources) = self.resources.lock().take() else {
            return Ok(());
        };
        resources.delegate.clear_inner();
        let stopped = if resources.delegate.stream_is_stopped() {
            Ok(())
        } else {
            await_stop(&resources.stream, timeout)
        };
        resources.sample_queue.exec_sync(|| {});
        drop(resources);
        stopped.map_err(|error: AsyncError| format!("SCStream stopCapture failed: {error}"))
    }

    pub(super) fn mark_finished(&self) {
        let mut finished = self
            .finished
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        *finished = true;
        self.finished_cv.notify_all();
    }

    pub(super) fn wait_finished(&self, timeout: Duration) -> bool {
        let finished = self
            .finished
            .lock()
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        let (finished, _) = self
            .finished_cv
            .wait_timeout_while(finished, timeout, |finished| !*finished)
            .unwrap_or_else(|poisoned| poisoned.into_inner());
        *finished
    }

    pub(super) fn terminate(&self, event: CaptureTerminationEvent) {
        if !self.claim_close() {
            return;
        }
        let phase = self.end_phase();
        let teardown = self.teardown(super::CAPTURE_STOP_TIMEOUT);
        if phase != CapturePhase::Active {
            let message = event.into_message();
            *self.start_failure.lock() = Some(match teardown {
                Ok(()) => message,
                Err(error) => format!("{message} ({error})"),
            });
            self.mark_finished();
            return;
        }
        self.mark_finished();
        if let Err(error) = teardown {
            self.emit(CaptureEventKind::Diagnostic, &error);
        }
        match event {
            CaptureTerminationEvent::ClosedClean(message) => {
                self.emit(CaptureEventKind::ClosedClean, &message);
            }
            CaptureTerminationEvent::StreamError(message) => {
                self.emit(CaptureEventKind::Error, &message);
                self.emit(
                    CaptureEventKind::Closed,
                    "ScreenCaptureKit capture stopped after a failure",
                );
            }
            CaptureTerminationEvent::CallbackPanicked => {
                self.emit(
                    CaptureEventKind::Error,
                    "a ScreenCaptureKit callback panicked",
                );
                self.emit(
                    CaptureEventKind::Closed,
                    "ScreenCaptureKit capture stopped after a failure",
                );
            }
        }
        self.gate.close();
    }

    fn record_outcome(&self, outcome: SinkOutcome) {
        let counter = match outcome {
            SinkOutcome::Accepted => &self.counters.accepted,
            SinkOutcome::Coalesced => &self.counters.coalesced,
            SinkOutcome::Rejected => &self.counters.rejected,
        };
        bump(counter);
    }

    fn deliver_frame(&self, pixel_buffer: &CVPixelBuffer, sample_buffer: &CMSampleBuffer) {
        if !self.active.load(Ordering::Acquire) {
            return;
        }
        let Some(timestamp_us) = sample_buffer_output_presentation_timestamp_us(sample_buffer)
        else {
            bump(&self.counters.without_timestamp);
            return;
        };
        let timestamp_ns = u64::try_from(timestamp_us)
            .expect("a validated presentation timestamp is positive")
            .saturating_mul(NANOSECONDS_PER_MICROSECOND);
        if !self.pacer.lock().keep(timestamp_ns) {
            bump(&self.counters.paced);
            return;
        }
        let Some(reservation) = self.slots.iter().find_map(LeaseSlot::try_reserve) else {
            bump(&self.counters.without_slot);
            return;
        };
        reservation
            .resource()
            .fill(RetainedCvPixelBuffer::retain(pixel_buffer));
        let metadata = FrameMetadata {
            adapter_luid: 0,
            width: self.width,
            height: self.height,
            format: PixelFormat::Nv12,
            timestamp_us,
            color: self.color,
        };
        let lease = match reservation.publish(metadata) {
            Ok(lease) => lease,
            Err(_) => {
                bump(&self.counters.rejected);
                return;
            }
        };
        let outcome = self.frame_sink.offer(lease);
        self.record_outcome(outcome);
        if outcome.delivered() {
            self.last_timestamp_us
                .store(timestamp_us, Ordering::Release);
        }
    }
}

pub struct DelegateIvars {
    shared: Weak<CaptureShared>,
    cleared: AtomicBool,
    stream_stopped: AtomicBool,
    callback_failed: Arc<AtomicBool>,
    termination_request: Arc<CaptureTerminationRequest>,
    termination_signal: Arc<CaptureTerminationSignal>,
    geometry_recovery: Arc<SckGeometryRecovery>,
    expected_pixel_format: SckPixelFormat,
}

define_class!(
    #[unsafe(super(NSObject))]
    #[name = "FluxerVoiceSCKScreenSource"]
    #[ivars = DelegateIvars]
    pub struct FluxerVoiceSCKScreenSource;

    unsafe impl NSObjectProtocol for FluxerVoiceSCKScreenSource {}

    unsafe impl SCStreamDelegate for FluxerVoiceSCKScreenSource {
        #[unsafe(method(stream:didStopWithError:))]
        unsafe fn did_stop_with_error(&self, _stream: &SCStream, err: &NSError) {
            self.run_capture_callback(|| self.deliver_stop(err));
        }
    }

    unsafe impl SCStreamOutput for FluxerVoiceSCKScreenSource {
        #[unsafe(method(stream:didOutputSampleBuffer:ofType:))]
        unsafe fn did_output_sample_buffer(
            &self,
            stream: &SCStream,
            sample_buffer: &CMSampleBuffer,
            output_type: SCStreamOutputType,
        ) {
            self.run_capture_callback(|| self.deliver_sample(stream, sample_buffer, output_type));
        }
    }
);

impl FluxerVoiceSCKScreenSource {
    pub(super) fn new(
        shared: &Arc<CaptureShared>,
        expected_pixel_format: SckPixelFormat,
        expected_frame_descriptor: SckExpectedFrameDescriptor,
    ) -> Retained<Self> {
        assert!(nv12_pixel_format(expected_pixel_format.as_fourcc()));
        let termination_request = Arc::new(CaptureTerminationRequest::new());
        let callback_failed = Arc::new(AtomicBool::new(false));
        let termination_signal = Arc::new(CaptureTerminationSignal::new(
            Arc::downgrade(shared),
            Arc::clone(&termination_request),
            shared.termination_queue(),
        ));
        let geometry_recovery = SckGeometryRecovery::new(
            expected_frame_descriptor,
            Arc::clone(&callback_failed),
            Arc::clone(&termination_request),
            Arc::clone(&termination_signal),
        );
        let this = Self::alloc().set_ivars(DelegateIvars {
            shared: Arc::downgrade(shared),
            cleared: AtomicBool::new(false),
            stream_stopped: AtomicBool::new(false),
            callback_failed,
            termination_request,
            termination_signal,
            geometry_recovery,
            expected_pixel_format,
        });
        unsafe { msg_send![super(this), init] }
    }

    pub(super) fn clear_inner(&self) {
        self.ivars().cleared.store(true, Ordering::Release);
        self.ivars().geometry_recovery.invalidate();
    }

    pub(super) fn stream_is_stopped(&self) -> bool {
        self.ivars().stream_stopped.load(Ordering::Acquire)
    }

    pub(super) fn callback_failed(&self) -> bool {
        self.ivars().callback_failed.load(Ordering::Acquire)
    }

    fn run_capture_callback(&self, callback: impl FnOnce()) {
        if self.ivars().cleared.load(Ordering::Acquire) {
            return;
        }
        if self.ivars().termination_request.is_requested() {
            return;
        }
        if catch_unwind(AssertUnwindSafe(callback)).is_ok() {
            return;
        }
        let _ = catch_unwind(AssertUnwindSafe(|| {
            self.ivars().callback_failed.store(true, Ordering::Release);
            self.request_termination(CaptureTerminationEvent::CallbackPanicked);
        }));
    }

    fn deliver_stop(&self, err: &NSError) {
        if self.ivars().stream_stopped.swap(true, Ordering::AcqRel) {
            return;
        }
        self.ivars().geometry_recovery.invalidate();
        let msg = bounded_lifecycle_message(ns_error_message(err));
        let msg = if msg.is_empty() {
            "stream stopped".to_owned()
        } else {
            msg
        };
        let event = if is_sck_user_stop(err) {
            CaptureTerminationEvent::ClosedClean(msg)
        } else {
            CaptureTerminationEvent::StreamError(msg)
        };
        self.request_termination(event);
    }

    fn request_termination(&self, event: CaptureTerminationEvent) {
        let ivars = self.ivars();
        if !ivars.termination_request.request(event) {
            return;
        }
        ivars.termination_signal.request();
    }

    fn deliver_sample(
        &self,
        stream: &SCStream,
        sample_buffer: &CMSampleBuffer,
        output_type: SCStreamOutputType,
    ) {
        if output_type != SCStreamOutputType::Screen {
            return;
        }
        let Some(shared) = self.ivars().shared.upgrade() else {
            return;
        };
        if !shared.active.load(Ordering::Acquire) {
            return;
        }
        if !unsafe { sample_buffer.data_is_ready() } {
            return;
        }
        if !screen_frame_has_content(sample_buffer) {
            bump(&shared.counters.without_content);
            return;
        }
        let Some(image_buffer) = (unsafe { sample_buffer.image_buffer() }) else {
            bump(&shared.counters.without_content);
            return;
        };
        let pixel_buffer: &CVPixelBuffer = &image_buffer;
        let expected_pixel_format = self.ivars().expected_pixel_format.as_fourcc();
        let width = CVPixelBufferGetWidth(pixel_buffer);
        let height = CVPixelBufferGetHeight(pixel_buffer);
        let pixel_format = CVPixelBufferGetPixelFormatType(pixel_buffer);
        let observation = SckFrameDescriptorObservation {
            width,
            height,
            pixel_format,
            plane_layout_valid: nv12_pixel_buffer_layout_valid(pixel_buffer, width, height),
            color_attachments_valid: sck_nv12_color_attachments_valid(pixel_buffer),
        };
        if !self
            .ivars()
            .geometry_recovery
            .accepts_frame(stream, observation)
        {
            bump(&shared.counters.geometry_rejected);
            return;
        }
        assert_eq!(pixel_format, expected_pixel_format);
        assert_eq!(width, shared.width as usize);
        assert_eq!(height, shared.height as usize);
        shared.deliver_frame(pixel_buffer, sample_buffer);
    }
}

pub(super) fn build_scstream_sample_queue(source: MacSource) -> DispatchRetained<DispatchQueue> {
    let label = format!(
        "com.fluxer.voice.scstream.{}-{}",
        source.kind(),
        source.id()
    );
    let queue_attr = DispatchQueueAttr::with_qos_class(
        DispatchQueueAttr::SERIAL,
        DispatchQoS::UserInteractive,
        0,
    );
    DispatchQueue::new(label.as_str(), Some(&queue_attr))
}

fn build_capture_termination_queue() -> DispatchRetained<DispatchQueue> {
    let queue_attr =
        DispatchQueueAttr::with_qos_class(DispatchQueueAttr::SERIAL, DispatchQoS::Utility, 0);
    DispatchQueue::new("com.fluxer.voice.scstream.termination", Some(&queue_attr))
}
