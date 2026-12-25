// SPDX-License-Identifier: AGPL-3.0-or-later

#[cfg(target_os = "linux")]
mod linux;
#[cfg(target_os = "macos")]
mod mac;
#[cfg(target_os = "windows")]
mod win;

use std::sync::atomic::{AtomicBool, AtomicU8, AtomicU32, AtomicU64, Ordering};
use std::sync::{Arc, Mutex, PoisonError};
use std::thread::{self, JoinHandle};
use std::time::{Duration, Instant};

use fluxer_voice_client_core::limits::fit_to_limits;
use fluxer_voice_client_core::{DegradationPreference, VideoRtpCodec};

use super::capture::FrameWaker;
use super::protocol::{EncodedVideoMeta, ScreenCursor, ScreenStartError, VideoTrack};
use super::pump::EncodedVideo;
use super::ring::Ring;
use crate::capture::events::CaptureCondition;
use crate::capture::linux::dmabuf::DmabufFeedback;
use crate::capture::linux::policy::RestoreToken;
use crate::capture::source_id::{DesktopSourceId, NativeScreenSource, PortalSurface};
use crate::preview::snapshot::{
    RgbaSnapshot, ScreenSnapshotter, SnapshotError, SnapshotOutcome, SnapshotTap,
};
use crate::preview::surface::{
    LeaseState, PreviewHold, PreviewLease, PreviewSurfaces, Registration, SurfaceExport,
    SurfaceFrame, SurfaceIdentity, SurfaceLayout, SurfacePlane, SurfaceRegistry,
};
#[cfg(any(target_os = "linux", target_os = "macos", target_os = "windows"))]
use crate::preview::{SurfaceChannel, surface::SurfaceError};
use crate::video::codec::EncodePath;
use crate::video::encode::gpu::{FrameRoute, GpuFrameSource, Residency, feedback_for, route};
use crate::video::encode::{
    EncodeError, EncodeInput, EncodedUnit, EncoderMode, Nv12Frame, OpenRequest, ScreenEncoder,
    open_screen_encoder,
};
use crate::video::format::{FramePacer, MAX_SCREEN_FRAME_RATE, screen_frame_interval};
use crate::video::gpu_scheduling::GpuSchedulingReport;
use crate::video::hw_probe::{Backend, hardware_encoders};
use crate::video::lease::ColorMetadata;
use crate::video::stepdown::{
    Adaptation, EncodeFormat, PressureStepDown, StepDown, pressure_frame_rate,
};

#[cfg(target_os = "linux")]
pub use self::linux::LinuxCapture as PlatformCapture;
#[cfg(target_os = "macos")]
pub use self::mac::MacCapture as PlatformCapture;
#[cfg(target_os = "windows")]
pub use self::win::WindowsCapture as PlatformCapture;

pub const SCREEN_VIDEO_QUEUED_MAX: usize = 256;
pub const SCREEN_NOTICES_QUEUED_MAX: usize = 64;
pub const SCREEN_LAYER: u8 = 0;
pub const IDLE_REPEAT_US: u64 = 1_000_000;
pub const FRAME_WAIT: Duration = Duration::from_millis(50);
pub const ENCODE_FAILURES_MAX: usize = 2;
pub const ENCODE_FAILURE_WINDOW_US: u64 = 30_000_000;
const ENCODE_FAILURES_TRACKED_MAX: usize = 16;
const SUBMITTED_TRACKED_MAX: usize = 64;
const VIDEO_RTP_TICKS_PER_MS: u64 = 90;
const NO_TARGET: u32 = u32::MAX;
const RATE_CONTROL_RESTART_BELOW_BPS: u32 = 300_000;
const RATE_CONTROL_RESTART_RAISE: u32 = 4;
const ACHIEVED_WINDOW_US: u64 = 1_000_000;

#[derive(Debug, Clone, PartialEq)]
pub struct ScreenRequest {
    pub generation: i64,
    pub source_id: String,
    pub frame_rate: u32,
    pub bitrate_bps: u32,
    pub codecs: Vec<VideoRtpCodec>,
    pub max_size: Option<(u32, u32)>,
    pub scale_down_by: f64,
    pub max_pixels: Option<u64>,
    pub max_long_edge: Option<u32>,
    pub degradation: DegradationPreference,
    pub active: bool,
    pub restore_token: Option<RestoreToken>,
    pub cursor: ScreenCursor,
    pub encoder_mode: EncoderMode,
}

#[must_use]
pub fn cursor_visible(cursor: ScreenCursor, source_id: &str) -> bool {
    match cursor {
        ScreenCursor::Always => true,
        ScreenCursor::Never => false,
        ScreenCursor::Auto => !matches!(
            NativeScreenSource::parse(source_id),
            Ok(NativeScreenSource::Desktop(DesktopSourceId::Window(_))
                | NativeScreenSource::Portal(PortalSurface::Window))
        ),
    }
}

impl ScreenRequest {
    pub fn encodable_codecs(&self) -> Vec<VideoRtpCodec> {
        let software = |codec: &VideoRtpCodec| {
            !crate::video::codec::encoder_name_candidates(*codec).is_empty()
        };
        match self.encoder_mode {
            EncoderMode::Software => self.codecs.iter().copied().filter(software).collect(),
            EncoderMode::Auto | EncoderMode::Hardware => self.codecs.clone(),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StartFailure {
    pub kind: ScreenStartError,
    pub detail: String,
    pub restore_token: Option<RestoreToken>,
}

impl StartFailure {
    pub fn new(kind: ScreenStartError, detail: impl Into<String>) -> Self {
        Self {
            kind,
            detail: detail.into(),
            restore_token: None,
        }
    }

    pub fn with_restore_token(self, restore_token: Option<RestoreToken>) -> Self {
        Self {
            restore_token,
            ..self
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ScreenNotice {
    Started {
        generation: i64,
        failure: Option<StartFailure>,
    },
    Ended {
        generation: i64,
    },
    EncodeFailed {
        generation: i64,
        detail: String,
        codecs: Vec<VideoRtpCodec>,
    },
    RateLowered {
        generation: i64,
        frame_rate: u32,
    },
    RateReset {
        generation: i64,
    },
    RestoreToken {
        source_id: String,
        token: Option<RestoreToken>,
    },
    CaptureCondition {
        generation: i64,
        condition: Option<CaptureCondition>,
    },
    Snapshot(SnapshotOutcome),
    SurfaceExported(SurfaceExport),
    SurfaceRetired {
        slot: u32,
    },
}

#[cfg(target_os = "macos")]
pub type SurfaceHandle<'a> = &'a objc2_io_surface::IOSurfaceRef;
#[cfg(target_os = "windows")]
pub type SurfaceHandle<'a> = &'a std::os::windows::io::OwnedHandle;
#[cfg(target_os = "linux")]
pub type SurfaceHandle<'a> = &'a crate::capture::linux::DmabufFrame;
#[cfg(not(any(target_os = "linux", target_os = "macos", target_os = "windows")))]
pub type SurfaceHandle<'a> = &'a ();

pub struct PreviewSource<'a> {
    pub identity: SurfaceIdentity,
    pub hold: PreviewHold,
    pub surface: PreviewSurface<'a>,
}

pub struct PreviewSurface<'a> {
    pub layout: SurfaceLayout,
    pub color: ColorMetadata,
    pub planes: Vec<SurfacePlane>,
    pub modifier: Option<u64>,
    pub handle: SurfaceHandle<'a>,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct ScreenEncodeStats {
    pub fps_requested: u32,
    pub fps_encoding: u32,
    pub fps_achieved: f64,
    pub encoder: &'static str,
    pub codec: VideoRtpCodec,
    pub path: EncodePath,
    pub width: u32,
    pub height: u32,
    pub bitrate_bps: u32,
    pub encoder_drops: u64,
    pub frames_encoded: u64,
    pub encode_micros: u64,
    pub gpu_scheduling: GpuSchedulingReport,
}

#[derive(Debug, Default)]
struct AchievedRate {
    window_start_us: Option<u64>,
    frames: u32,
    rate: f64,
}

impl AchievedRate {
    fn frame(&mut self, now_us: u64) {
        self.window_start_us.get_or_insert(now_us);
        self.frames = self.frames.saturating_add(1);
    }

    fn roll(&mut self, now_us: u64) -> bool {
        let Some(start_us) = self.window_start_us else {
            return false;
        };
        let elapsed_us = now_us.saturating_sub(start_us);
        if elapsed_us < ACHIEVED_WINDOW_US {
            return false;
        }
        self.rate = f64::from(self.frames) * 1_000_000.0 / elapsed_us as f64;
        self.window_start_us = Some(now_us);
        self.frames = 0;
        true
    }
}

#[derive(Default)]
pub struct CaptureWatch {
    closed: AtomicBool,
    detail: Mutex<Option<String>>,
    failure: Mutex<Option<String>>,
    condition: Mutex<Option<CaptureCondition>>,
    portal_parent: Vec<u8>,
}

impl CaptureWatch {
    #[must_use]
    pub fn for_portal_parent(native_handle: Vec<u8>) -> Self {
        Self {
            portal_parent: native_handle,
            ..Self::default()
        }
    }

    #[must_use]
    pub fn portal_parent(&self) -> &[u8] {
        &self.portal_parent
    }

    pub fn close(&self, detail: &str) {
        *self.detail.lock().unwrap_or_else(PoisonError::into_inner) = Some(detail.to_owned());
        self.closed.store(true, Ordering::Release);
    }

    pub fn is_closed(&self) -> bool {
        self.closed.load(Ordering::Acquire)
    }

    pub fn set_condition(&self, condition: Option<CaptureCondition>) {
        *self
            .condition
            .lock()
            .unwrap_or_else(PoisonError::into_inner) = condition;
    }

    pub fn condition(&self) -> Option<CaptureCondition> {
        *self
            .condition
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
    }
}

impl crate::capture::events::CaptureEvents for CaptureWatch {
    fn on_capture_event(&self, kind: crate::capture::events::CaptureEventKind, message: &str) {
        use crate::capture::events::CaptureEventKind;
        let mut failure = self.failure.lock().unwrap_or_else(PoisonError::into_inner);
        match kind {
            CaptureEventKind::Error => *failure = Some(message.to_owned()),
            CaptureEventKind::Closed => self.close(failure.take().as_deref().unwrap_or(message)),
            CaptureEventKind::ClosedClean => self.close(message),
            CaptureEventKind::Diagnostic
            | CaptureEventKind::FullscreenExclusiveStall
            | CaptureEventKind::WindowMinimized
            | CaptureEventKind::FramesResumed => {}
        }
        drop(failure);
        if let Some(condition) = kind.condition() {
            self.set_condition(condition);
        }
    }
}

pub trait ScreenFrame: Send {
    fn timestamp_us(&self) -> i64;

    fn size(&self) -> (u32, u32);

    fn color(&self) -> ColorMetadata;

    fn with_nv12(&self, read: &mut dyn FnMut(&Nv12Frame<'_>)) -> Result<(), SnapshotError>;

    fn snapshot(
        &self,
        snapshotter: &mut ScreenSnapshotter,
        max_edge: u32,
    ) -> Result<RgbaSnapshot, SnapshotError>;

    #[cfg(target_os = "macos")]
    fn pixel_buffer(&self) -> Option<&objc2_core_video::CVPixelBuffer> {
        None
    }

    fn gpu_source(&self) -> GpuFrameSource {
        GpuFrameSource::Host
    }

    fn with_gpu(&self, _encode: &mut dyn FnMut(EncodeInput<'_>)) -> bool {
        false
    }

    fn preview_source(&self) -> Option<PreviewSource<'_>> {
        None
    }
}

pub trait CaptureBackend: Send + Sized + 'static {
    type Frame: ScreenFrame;

    fn start(
        request: &ScreenRequest,
        watch: Arc<CaptureWatch>,
        cancel: &AtomicBool,
    ) -> Result<Self, StartFailure>;

    fn next_frame(&self, timeout: Duration) -> Option<Self::Frame>;

    fn gpu_feedback(&self, _feedback: DmabufFeedback) {}

    fn gpu_scheduling(&self) -> GpuSchedulingReport {
        GpuSchedulingReport::default()
    }

    fn issued_restore_token(&self) -> Option<RestoreToken> {
        None
    }

    fn stop(self);
}

pub trait EncoderFactory: Send {
    fn open(&mut self, request: OpenRequest) -> Result<Box<dyn ScreenEncoder>, EncodeError>;

    fn set_aside(&mut self, _backend: Backend, _codec: VideoRtpCodec) {}
}

#[derive(Debug, Default)]
pub struct HardwareFirst {
    failed: Vec<(Backend, VideoRtpCodec)>,
}

impl EncoderFactory for HardwareFirst {
    fn open(&mut self, request: OpenRequest) -> Result<Box<dyn ScreenEncoder>, EncodeError> {
        open_screen_encoder(request, hardware_encoders(), &self.failed)
    }

    fn set_aside(&mut self, backend: Backend, codec: VideoRtpCodec) {
        if !self.failed.contains(&(backend, codec)) {
            self.failed.push((backend, codec));
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct EncodeFailure {
    backend: Backend,
    codec: VideoRtpCodec,
    at_us: u64,
}

pub trait Clock: Send {
    fn now_us(&self) -> u64;
}

pub struct MonotonicClock(Instant);

impl Default for MonotonicClock {
    fn default() -> Self {
        Self(Instant::now())
    }
}

impl Clock for MonotonicClock {
    fn now_us(&self) -> u64 {
        u64::try_from(self.0.elapsed().as_micros()).unwrap_or(u64::MAX)
    }
}

pub struct ScreenShared {
    pending: Mutex<Option<(ScreenRequest, bool)>>,
    portal_parent: Mutex<Vec<u8>>,
    stats: Mutex<Option<ScreenEncodeStats>>,
    last_diagnostic: Mutex<Option<String>>,
    target_bps: AtomicU32,
    encoder_drops: AtomicU64,
    frames_encoded: AtomicU64,
    encode_micros: AtomicU64,
    keyframe: AtomicBool,
    route_open: AtomicBool,
    stop: AtomicBool,
    finished: AtomicBool,
    send_pressure: AtomicU8,
    pub notices: Ring<ScreenNotice>,
    pub video: Ring<EncodedVideo>,
    pub tap: SnapshotTap,
    pub preview: PreviewSurfaces,
    waker: Option<FrameWaker>,
}

impl ScreenShared {
    pub fn new(waker: Option<FrameWaker>) -> Self {
        Self {
            pending: Mutex::new(None),
            portal_parent: Mutex::new(Vec::new()),
            stats: Mutex::new(None),
            last_diagnostic: Mutex::new(None),
            target_bps: AtomicU32::new(NO_TARGET),
            encoder_drops: AtomicU64::new(0),
            frames_encoded: AtomicU64::new(0),
            encode_micros: AtomicU64::new(0),
            keyframe: AtomicBool::new(false),
            route_open: AtomicBool::new(false),
            stop: AtomicBool::new(false),
            finished: AtomicBool::new(false),
            send_pressure: AtomicU8::new(0),
            notices: Ring::new(SCREEN_NOTICES_QUEUED_MAX),
            video: Ring::new(SCREEN_VIDEO_QUEUED_MAX),
            tap: SnapshotTap::new(),
            preview: PreviewSurfaces::default(),
            waker,
        }
    }

    pub fn stats(&self) -> Option<ScreenEncodeStats> {
        *self.stats.lock().unwrap_or_else(PoisonError::into_inner)
    }

    fn set_stats(&self, stats: Option<ScreenEncodeStats>) {
        *self.stats.lock().unwrap_or_else(PoisonError::into_inner) = stats;
    }

    pub fn last_diagnostic(&self) -> Option<String> {
        self.last_diagnostic
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .clone()
    }

    fn diagnose(&self, message: String) {
        eprintln!("fluxer-voice: {message}");
        *self
            .last_diagnostic
            .lock()
            .unwrap_or_else(PoisonError::into_inner) = Some(message);
    }

    pub fn encoder_drops(&self) -> u64 {
        self.encoder_drops.load(Ordering::Acquire)
    }

    fn count_encoded(&self, micros: u64) {
        self.frames_encoded.fetch_add(1, Ordering::AcqRel);
        self.encode_micros.fetch_add(micros, Ordering::AcqRel);
    }

    fn count_encoder_drops(&self, dropped: u64) {
        if dropped > 0 {
            self.encoder_drops.fetch_add(dropped, Ordering::AcqRel);
        }
    }

    pub fn set_send_pressure(&self, steps: u8) {
        self.send_pressure.store(steps, Ordering::Release);
    }

    pub fn set_route_open(&self, open: bool) {
        let was_open = self.route_open.swap(open, Ordering::AcqRel);
        if open && !was_open {
            self.keyframe.store(true, Ordering::Release);
        }
    }

    fn route_open(&self) -> bool {
        self.route_open.load(Ordering::Acquire)
    }

    fn notify(&self, notice: ScreenNotice) {
        self.queue_notice(notice);
        self.wake_pump();
    }

    fn queue_notice(&self, notice: ScreenNotice) {
        if let Some(ScreenNotice::SurfaceExported(export)) = self.notices.replace(notice) {
            self.preview.refuse(export.slot);
            discard_export(&self.preview, &export);
        }
    }

    pub fn wake_pump(&self) {
        if let Some(waker) = &self.waker {
            waker();
        }
    }

    fn portal_parent(&self) -> Vec<u8> {
        self.portal_parent
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .clone()
    }

    fn set_portal_parent(&self, native_handle: Vec<u8>) {
        *self
            .portal_parent
            .lock()
            .unwrap_or_else(PoisonError::into_inner) = native_handle;
    }

    pub fn update(&self, request: ScreenRequest, answer: bool) {
        let mut pending = self.pending.lock().unwrap_or_else(PoisonError::into_inner);
        let mut answer = answer;
        if let Some((previous, true)) = pending.take() {
            if previous.generation == request.generation {
                answer = true;
            } else {
                self.queue_notice(superseded(previous.generation));
            }
        }
        *pending = Some((request, answer));
    }

    fn take_pending(&self) -> Option<(ScreenRequest, bool)> {
        self.pending
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .take()
    }

    fn target(&self) -> Option<u32> {
        let target = self.target_bps.load(Ordering::Acquire);
        (target != NO_TARGET).then_some(target)
    }

    fn stopping(&self) -> bool {
        self.stop.load(Ordering::Acquire)
    }

    pub fn finished(&self) -> bool {
        self.finished.load(Ordering::Acquire)
    }
}

struct WorkerExit(Arc<ScreenShared>);

impl Drop for WorkerExit {
    fn drop(&mut self) {
        self.0.finished.store(true, Ordering::Release);
        self.0.wake_pump();
    }
}

pub struct ScreenSession {
    shared: Arc<ScreenShared>,
    join: Option<JoinHandle<()>>,
}

impl ScreenSession {
    pub fn spawn<B: CaptureBackend>(
        request: ScreenRequest,
        portal_parent: Vec<u8>,
        factory: Box<dyn EncoderFactory>,
        waker: Option<FrameWaker>,
    ) -> std::io::Result<Self> {
        let shared = Arc::new(ScreenShared::new(waker));
        shared.set_portal_parent(portal_parent);
        let worker = Arc::clone(&shared);
        let join = thread::Builder::new()
            .name("fluxer-voice-screen".to_owned())
            .spawn(move || {
                let _exit = WorkerExit(Arc::clone(&worker));
                let mut session = Session::<B>::new(
                    request,
                    worker,
                    factory,
                    Box::new(MonotonicClock::default()),
                );
                session.run();
            })?;
        Ok(Self {
            shared,
            join: Some(join),
        })
    }

    pub fn shared(&self) -> &Arc<ScreenShared> {
        &self.shared
    }

    pub fn set_portal_parent(&self, native_handle: Vec<u8>) {
        self.shared.set_portal_parent(native_handle);
    }

    pub fn update(&self, request: ScreenRequest, answer: bool) {
        self.shared.update(request, answer);
    }

    pub fn set_target(&self, bps: u32) {
        self.shared
            .target_bps
            .store(bps.min(NO_TARGET - 1), Ordering::Release);
    }

    pub fn request_keyframe(&self) {
        self.shared.keyframe.store(true, Ordering::Release);
    }

    pub fn set_send_pressure(&self, steps: u8) {
        self.shared.set_send_pressure(steps);
    }

    pub fn is_finished(&self) -> bool {
        self.join.as_ref().is_none_or(JoinHandle::is_finished)
    }

    pub fn stop(&mut self) -> Option<SnapshotOutcome> {
        self.shared.stop.store(true, Ordering::Release);
        self.join = None;
        self.shared.tap.cancel()
    }

    pub fn stop_and_wait(&mut self, timeout: Duration) {
        self.shared.stop.store(true, Ordering::Release);
        let Some(join) = self.join.take() else {
            return;
        };
        let deadline = Instant::now() + timeout;
        while !join.is_finished() && Instant::now() < deadline {
            thread::sleep(Duration::from_millis(5));
        }
        if join.is_finished() {
            let _ = join.join();
        }
    }
}

fn superseded(generation: i64) -> ScreenNotice {
    ScreenNotice::Started {
        generation,
        failure: Some(StartFailure::new(
            ScreenStartError::Cancelled,
            "a newer screen share start replaced this one",
        )),
    }
}

struct Pending<B> {
    request: ScreenRequest,
    cancel: Arc<AtomicBool>,
    watch: Arc<CaptureWatch>,
    join: JoinHandle<Result<B, StartFailure>>,
}

impl<B: CaptureBackend> Pending<B> {
    fn abandon(self) {
        self.cancel.store(true, Ordering::Release);
        thread::spawn(move || {
            if let Ok(Ok(backend)) = self.join.join() {
                backend.stop();
            }
        });
    }
}

struct Running<B: CaptureBackend> {
    backend: B,
    watch: Arc<CaptureWatch>,
    source_id: String,
}

struct Submitted {
    pts_us: u64,
    at_us: u64,
}

struct Held<F> {
    frame: F,
    pts_us: u64,
    received_us: u64,
}

pub struct Session<B: CaptureBackend> {
    shared: Arc<ScreenShared>,
    factory: Box<dyn EncoderFactory>,
    clock: Box<dyn Clock>,
    request: ScreenRequest,
    unanswered: Option<i64>,
    pending: Option<Pending<B>>,
    running: Option<Running<B>>,
    encoder: Option<Box<dyn ScreenEncoder>>,
    opened_source: GpuFrameSource,
    opened_codecs: Vec<VideoRtpCodec>,
    reopen: bool,
    force_keyframe: bool,
    last_encode_us: u64,
    last_pts_us: u64,
    flushed: bool,
    pacer: FramePacer,
    step_down: StepDown,
    pressure: PressureStepDown,
    submitted: Vec<Submitted>,
    units: Vec<EncodedUnit>,
    held: Option<Held<B::Frame>>,
    snapshotter: ScreenSnapshotter,
    achieved: AchievedRate,
    failures: Vec<EncodeFailure>,
    last_failure: Option<String>,
    skipped: u32,
    asked_host_memory: bool,
    ended: bool,
    surfaces: SurfaceExporter,
    condition: Option<CaptureCondition>,
}

impl<B: CaptureBackend> Session<B> {
    pub fn new(
        request: ScreenRequest,
        shared: Arc<ScreenShared>,
        factory: Box<dyn EncoderFactory>,
        clock: Box<dyn Clock>,
    ) -> Self {
        let frame_rate = request.frame_rate.clamp(1, MAX_SCREEN_FRAME_RATE);
        let mut step_down = StepDown::new();
        step_down.set_preference(request.degradation);
        Self {
            shared,
            factory,
            clock,
            request,
            unanswered: None,
            pending: None,
            running: None,
            encoder: None,
            opened_source: GpuFrameSource::Host,
            opened_codecs: Vec::new(),
            reopen: true,
            force_keyframe: true,
            last_encode_us: 0,
            last_pts_us: 0,
            flushed: false,
            pacer: FramePacer::new(screen_frame_interval(frame_rate)),
            step_down,
            pressure: PressureStepDown::default(),
            submitted: Vec::with_capacity(SUBMITTED_TRACKED_MAX),
            units: Vec::new(),
            held: None,
            snapshotter: ScreenSnapshotter::new(),
            achieved: AchievedRate::default(),
            failures: Vec::with_capacity(ENCODE_FAILURES_TRACKED_MAX),
            last_failure: None,
            skipped: 0,
            asked_host_memory: false,
            ended: false,
            surfaces: SurfaceExporter::default(),
            condition: None,
        }
    }

    pub fn run(&mut self) {
        self.start();
        while !self.shared.stopping() && !self.ended {
            self.step();
        }
        self.finish();
    }

    pub fn start(&mut self) {
        self.begin(self.request.clone());
    }

    pub fn ended(&self) -> bool {
        self.ended
    }

    pub fn step(&mut self) {
        if let Some((request, answer)) = self.shared.take_pending() {
            self.apply(request, answer);
        }
        self.poll_pending();
        if self.ended {
            return;
        }
        if self
            .running
            .as_ref()
            .is_some_and(|running| running.watch.is_closed())
        {
            self.end();
            return;
        }
        self.report_condition();
        self.follow_pressure();
        let frame = match &self.running {
            Some(running) => running.backend.next_frame(FRAME_WAIT),
            None => {
                thread::sleep(Duration::from_millis(5));
                None
            }
        };
        let now = self.clock.now_us();
        match frame {
            Some(frame) => self.on_frame(frame, now),
            None => self.on_idle(now),
        }
        if self.achieved.roll(self.clock.now_us()) {
            self.publish_stats();
        }
    }

    fn report_condition(&mut self) {
        let Some(condition) = self
            .running
            .as_ref()
            .map(|running| running.watch.condition())
        else {
            return;
        };
        if condition == self.condition {
            return;
        }
        if condition.is_some()
            && let Some(generation) = self.unanswered.take()
        {
            self.shared.notify(ScreenNotice::Started {
                generation,
                failure: None,
            });
        }
        self.condition = condition;
        self.shared.notify(ScreenNotice::CaptureCondition {
            generation: self.request.generation,
            condition,
        });
    }

    fn publish_stats(&self) {
        let gpu_scheduling = self
            .running
            .as_ref()
            .map(|running| running.backend.gpu_scheduling())
            .unwrap_or_default();
        let stats = self.encoder.as_ref().map(|encoder| {
            let settings = encoder.settings();
            ScreenEncodeStats {
                fps_requested: self.request.frame_rate,
                fps_encoding: settings.frame_rate,
                fps_achieved: self.achieved.rate,
                encoder: encoder.name(),
                codec: settings.codec,
                path: encoder.path(),
                width: settings.width,
                height: settings.height,
                bitrate_bps: settings.bitrate_bps,
                encoder_drops: self.shared.encoder_drops(),
                frames_encoded: self.shared.frames_encoded.load(Ordering::Acquire),
                encode_micros: self.shared.encode_micros.load(Ordering::Acquire),
                gpu_scheduling,
            }
        });
        self.shared.set_stats(stats);
    }

    fn begin(&mut self, request: ScreenRequest) {
        if let Some(previous) = self.pending.take() {
            if previous.request.generation != request.generation {
                self.shared.notify(superseded(previous.request.generation));
            }
            previous.abandon();
        }
        let cancel = Arc::new(AtomicBool::new(false));
        let watch = Arc::new(CaptureWatch::for_portal_parent(self.shared.portal_parent()));
        let start = request.clone();
        let start_cancel = Arc::clone(&cancel);
        let start_watch = Arc::clone(&watch);
        let join = thread::Builder::new()
            .name("fluxer-voice-screen-start".to_owned())
            .spawn(move || B::start(&start, start_watch, &start_cancel));
        match join {
            Ok(join) => {
                self.pending = Some(Pending {
                    request,
                    cancel,
                    watch,
                    join,
                });
            }
            Err(error) => self.refuse(
                request.generation,
                StartFailure::new(ScreenStartError::Failed, error.to_string()),
            ),
        }
    }

    fn refuse(&mut self, generation: i64, failure: StartFailure) {
        self.shared.notify(ScreenNotice::Started {
            generation,
            failure: Some(failure),
        });
        if self.running.is_none() {
            self.ended = true;
        }
    }

    fn apply(&mut self, request: ScreenRequest, answer: bool) {
        if !answer {
            if let Some(pending) = self
                .pending
                .as_mut()
                .filter(|pending| pending.request.generation == request.generation)
            {
                pending.request = ScreenRequest {
                    source_id: pending.request.source_id.clone(),
                    ..request
                };
                return;
            }
            if let Some(source_id) = self
                .running
                .as_ref()
                .map(|running| running.source_id.clone())
            {
                self.adjust(ScreenRequest {
                    source_id,
                    ..request
                });
            }
            return;
        }
        if let Some(pending) = self.pending.as_mut().filter(|pending| {
            pending.request.generation == request.generation
                && pending.request.source_id == request.source_id
        }) {
            pending.request = request;
            return;
        }
        let running_source = self
            .running
            .as_ref()
            .map(|running| running.source_id.clone());
        match running_source {
            Some(source_id) if source_id == request.source_id => {
                if let Some(pending) = self.pending.take() {
                    self.shared.notify(superseded(pending.request.generation));
                    pending.abandon();
                }
                self.retune(request);
                self.shared.notify(ScreenNotice::Started {
                    generation: self.request.generation,
                    failure: None,
                });
            }
            Some(source_id) => {
                self.retune(ScreenRequest {
                    source_id,
                    ..request.clone()
                });
                self.begin(request);
            }
            None => self.begin(request),
        }
    }

    fn retune(&mut self, request: ScreenRequest) {
        let frame_rate = request.frame_rate.clamp(1, MAX_SCREEN_FRAME_RATE);
        self.request = request;
        self.pacer = FramePacer::new(screen_frame_interval(frame_rate));
        self.step_down.reset();
        self.step_down.set_preference(self.request.degradation);
        self.reopen = true;
        self.force_keyframe = true;
        self.pause_when_inactive();
    }

    fn adjust(&mut self, request: ScreenRequest) {
        let frame_rate_cap = self.frame_rate_cap();
        self.request = request;
        self.step_down.set_preference(self.request.degradation);
        if self.frame_rate_cap() != frame_rate_cap {
            self.pacer = FramePacer::new(screen_frame_interval(self.frame_rate_cap()));
            self.reopen = true;
        }
        self.pause_when_inactive();
    }

    fn pause_when_inactive(&mut self) {
        if self.request.active || self.encoder.is_none() {
            return;
        }
        self.encoder = None;
        self.submitted.clear();
        self.force_keyframe = true;
        self.publish_stats();
    }

    fn poll_pending(&mut self) {
        if !self
            .pending
            .as_ref()
            .is_some_and(|pending| pending.join.is_finished())
        {
            return;
        }
        let pending = self.pending.take().expect("a finished start is pending");
        let started = pending.join.join().unwrap_or_else(|_| {
            Err(StartFailure::new(
                ScreenStartError::Failed,
                "the screen capture start panicked",
            ))
        });
        match started {
            Ok(backend) => {
                if let Ok(NativeScreenSource::Portal(_)) =
                    NativeScreenSource::parse(&pending.request.source_id)
                {
                    self.shared.notify(ScreenNotice::RestoreToken {
                        source_id: pending.request.source_id.clone(),
                        token: backend.issued_restore_token(),
                    });
                }
                if let Some(previous) = self.running.take() {
                    thread::spawn(move || previous.backend.stop());
                }
                self.held = None;
                if self.condition.take().is_some() {
                    self.shared.notify(ScreenNotice::CaptureCondition {
                        generation: self.request.generation,
                        condition: None,
                    });
                }
                self.unanswered = Some(pending.request.generation);
                self.running = Some(Running {
                    backend,
                    watch: pending.watch,
                    source_id: pending.request.source_id.clone(),
                });
                self.retune(pending.request);
            }
            Err(mut failure) => {
                if let Some(token) = failure.restore_token.take()
                    && let Ok(NativeScreenSource::Portal(_)) =
                        NativeScreenSource::parse(&pending.request.source_id)
                {
                    self.shared.notify(ScreenNotice::RestoreToken {
                        source_id: pending.request.source_id.clone(),
                        token: Some(token),
                    });
                }
                self.refuse(pending.request.generation, failure);
            }
        }
    }

    fn end(&mut self) {
        match self.unanswered.take() {
            Some(generation) => {
                let detail = self
                    .running
                    .as_ref()
                    .and_then(|running| {
                        running
                            .watch
                            .detail
                            .lock()
                            .unwrap_or_else(PoisonError::into_inner)
                            .clone()
                    })
                    .unwrap_or_else(|| {
                        "the screen capture ended before its first frame".to_owned()
                    });
                self.shared.notify(ScreenNotice::Started {
                    generation,
                    failure: Some(StartFailure::new(
                        ScreenStartError::SourceUnavailable,
                        detail,
                    )),
                });
            }
            None => self.shared.notify(ScreenNotice::Ended {
                generation: self.request.generation,
            }),
        }
        self.ended = true;
    }

    fn finish(&mut self) {
        if let Some(pending) = self.pending.take() {
            if !self.shared.stopping() {
                self.shared.notify(ScreenNotice::Started {
                    generation: pending.request.generation,
                    failure: Some(StartFailure::new(
                        ScreenStartError::Cancelled,
                        "the screen share ended",
                    )),
                });
            }
            pending.abandon();
        }
        self.held = None;
        self.surfaces.reset(&self.shared);
        self.encoder = None;
        self.shared.set_stats(None);
        if let Some(running) = self.running.take() {
            running.backend.stop();
        }
        if let Some(outcome) = self.shared.tap.cancel() {
            self.shared.notify(ScreenNotice::Snapshot(outcome));
        }
    }

    fn on_frame(&mut self, frame: B::Frame, now_us: u64) {
        if let Some(generation) = self.unanswered.take() {
            self.shared.notify(ScreenNotice::Started {
                generation,
                failure: None,
            });
        }
        let timestamp = u64::try_from(frame.timestamp_us()).unwrap_or(0);
        let pts_us = timestamp.max(self.last_pts_us + 1);
        let keep = self.pacer.keep(timestamp.saturating_mul(1_000));
        let urgent = self.shared.keyframe.load(Ordering::Acquire) || self.force_keyframe;
        self.held = Some(Held {
            frame,
            pts_us,
            received_us: now_us,
        });
        self.serve_snapshot();
        if keep || urgent {
            self.flushed = false;
            self.encode_held(pts_us, now_us);
        }
    }

    fn on_idle(&mut self, now_us: u64) {
        self.serve_snapshot();
        self.drain_encoder();
        if self.ended {
            return;
        }
        let Some(held) = &self.held else {
            return;
        };
        let urgent = self.shared.keyframe.load(Ordering::Acquire);
        let stale = now_us.saturating_sub(held.received_us) >= IDLE_REPEAT_US
            && now_us.saturating_sub(self.last_encode_us) >= IDLE_REPEAT_US;
        let flush = !self.flushed && !self.submitted.is_empty() && self.flush_due(now_us);
        if !urgent && !stale && !flush {
            return;
        }
        let pts_us =
            (held.pts_us + now_us.saturating_sub(held.received_us)).max(self.last_pts_us + 1);
        self.encode_held(pts_us, now_us);
        self.flushed = !urgent;
    }

    fn flush_due(&self, now_us: u64) -> bool {
        self.encoder.as_ref().is_some_and(|encoder| {
            let interval = screen_frame_interval(encoder.settings().frame_rate);
            let interval_us = u64::try_from(interval.as_micros()).unwrap_or(u64::MAX);
            now_us.saturating_sub(self.last_encode_us) >= interval_us
        })
    }

    fn drain_encoder(&mut self) {
        let Some(encoder) = self.encoder.as_mut() else {
            return;
        };
        let started_us = self.clock.now_us();
        let mut units = std::mem::take(&mut self.units);
        units.clear();
        let outcome = encoder.drain(&mut units);
        self.shared.count_encoder_drops(encoder.take_dropped());
        let done_us = self.clock.now_us();
        for unit in units.drain(..) {
            self.publish(unit, started_us, done_us);
        }
        self.units = units;
        if let Err(error) = outcome {
            self.encode_failed(error);
        }
    }

    fn serve_snapshot(&mut self) {
        if !self.shared.tap.is_armed() {
            return;
        }
        let Some(held) = &self.held else {
            return;
        };
        let Some(request) = self.shared.tap.take(Instant::now()) else {
            return;
        };
        let result = held.frame.snapshot(&mut self.snapshotter, request.max_edge);
        self.shared.notify(ScreenNotice::Snapshot(SnapshotOutcome {
            request_id: request.request_id,
            result,
        }));
    }

    pub fn size_for(&self, width: u32, height: u32) -> (u32, u32) {
        let mut scale = self.request.scale_down_by.max(1.0);
        if let Some((max_width, max_height)) = self.request.max_size {
            let fit = (f64::from(width) / f64::from(max_width.max(2)))
                .max(f64::from(height) / f64::from(max_height.max(2)));
            scale = scale.max(fit);
        }
        if let Some(cap) = self.step_down.short_edge_cap() {
            scale = scale.max(f64::from(width.min(height)) / f64::from(cap.max(2)));
        }
        let scaled = if scale <= 1.0 {
            ((width & !1).max(2), (height & !1).max(2))
        } else {
            let even =
                |edge: u32| -> u32 { ((f64::from(edge) / scale).round() as u32 & !1).max(2) };
            (even(width), even(height))
        };
        if self.request.max_pixels.is_none() && self.request.max_long_edge.is_none() {
            return scaled;
        }
        let fitted = fit_to_limits(
            scaled,
            self.request.max_pixels.unwrap_or(u64::MAX),
            self.request.max_long_edge.unwrap_or(u32::MAX),
        );
        assert!(fitted.0 <= scaled.0.max(2));
        assert!(fitted.1 <= scaled.1.max(2));
        fitted
    }

    fn target_bitrate(&self) -> u32 {
        self.shared
            .target()
            .map_or(self.request.bitrate_bps, |target| {
                target.min(self.request.bitrate_bps)
            })
    }

    fn fail_encoder(&mut self, detail: String) {
        match self.unanswered.take() {
            Some(generation) => self.shared.notify(ScreenNotice::Started {
                generation,
                failure: Some(StartFailure::new(ScreenStartError::Failed, detail)),
            }),
            None => self.shared.notify(ScreenNotice::EncodeFailed {
                generation: self.request.generation,
                detail,
                codecs: self.request.codecs.clone(),
            }),
        }
        self.ended = true;
    }

    fn ensure_encoder(
        &mut self,
        width: u32,
        height: u32,
        color: ColorMetadata,
        gpu: GpuFrameSource,
    ) -> bool {
        let (width, height) = self.size_for(width, height);
        let fits = self.encoder.as_ref().is_some_and(|encoder| {
            let settings = encoder.settings();
            settings.width == width
                && settings.height == height
                && settings.frame_rate <= self.frame_rate_cap()
                && settings.color == color
        }) && self.opened_source == gpu.encoder_key()
            && self.opened_codecs == self.request.codecs;
        if fits && !self.reopen {
            return true;
        }
        self.encoder = None;
        self.submitted.clear();
        let mut failure = None;
        for codec in self.request.encodable_codecs() {
            let opened = self.factory.open(OpenRequest {
                codec,
                mode: self.request.encoder_mode,
                width,
                height,
                frame_rate: self.frame_rate_cap(),
                bitrate_bps: self.target_bitrate().max(1),
                color,
                gpu,
            });
            match opened {
                Ok(encoder) => {
                    self.opened_source = gpu.encoder_key();
                    self.opened_codecs.clone_from(&self.request.codecs);
                    self.skipped = 0;
                    self.asked_host_memory = false;
                    let frame_rate = encoder.settings().frame_rate;
                    self.pacer = FramePacer::new(screen_frame_interval(frame_rate));
                    self.encoder = Some(encoder);
                    self.report_gpu_fallback();
                    self.reopen = false;
                    self.force_keyframe = true;
                    self.publish_stats();
                    return true;
                }
                Err(error) => failure = Some(error),
            }
        }
        let opened = failure.map_or_else(
            || "no screen codec was requested".to_owned(),
            |error| error.to_string(),
        );
        let detail = match self.last_failure.take() {
            Some(last) => format!("{opened}; the last encoder failed: {last}"),
            None => opened,
        };
        self.fail_encoder(detail);
        false
    }

    fn encode_held(&mut self, pts_us: u64, now_us: u64) {
        let target = self.target_bitrate();
        if target == 0 || !self.request.active {
            self.force_keyframe = true;
            return;
        }
        let Some(held) = self.held.take() else {
            return;
        };
        let (width, height) = held.frame.size();
        let gpu = held.frame.gpu_source();
        if self
            .encoder
            .as_ref()
            .is_some_and(|encoder| restarts_rate_control(encoder.settings().bitrate_bps, target))
        {
            self.reopen = true;
        }
        if !self.ensure_encoder(width, height, held.frame.color(), gpu) {
            self.held = Some(held);
            return;
        }
        if !self.shared.route_open() {
            self.force_keyframe = true;
            self.shared.keyframe.store(false, Ordering::Release);
            if !self.shared.route_open() {
                self.surfaces
                    .announce(&self.shared, &held.frame, pts_us, self.clock.now_us());
                self.last_encode_us = now_us;
                self.held = Some(held);
                return;
            }
        }
        let encoder = self.encoder.as_mut().expect("an encoder is open");
        if encoder.settings().bitrate_bps != target && encoder.set_bitrate(target, now_us).is_err()
        {
            self.reopen = true;
        }
        let settings = encoder.settings();
        let format = EncodeFormat {
            width: settings.width,
            height: settings.height,
            frame_rate: settings.frame_rate,
        };
        if let Some(adaptation) = self.step_down.record_bandwidth(now_us, target, format) {
            self.adapt(adaptation);
        }
        let encoder = self.encoder.as_mut().expect("an encoder is open");
        let requested = self.shared.keyframe.swap(false, Ordering::AcqRel);
        let forced = std::mem::take(&mut self.force_keyframe);
        let keyframe = requested || forced;
        if self.submitted.len() == SUBMITTED_TRACKED_MAX {
            self.submitted.remove(0);
        }
        let started_us = self.clock.now_us();
        self.submitted.push(Submitted {
            pts_us,
            at_us: started_us,
        });
        let mut units = std::mem::take(&mut self.units);
        units.clear();
        let outcome = encode_frame(encoder.as_mut(), &held.frame, pts_us, keyframe, &mut units);
        self.shared.count_encoder_drops(encoder.take_dropped());
        self.report_gpu_fallback();
        self.last_pts_us = pts_us;
        self.last_encode_us = now_us;
        self.held = Some(held);
        let done_us = self.clock.now_us();
        for unit in units.drain(..) {
            self.publish(unit, started_us, done_us);
        }
        self.units = units;
        match outcome {
            Ok(()) => {
                self.skipped = 0;
                self.last_failure = None;
                if let Some(held) = &self.held {
                    self.surfaces
                        .announce(&self.shared, &held.frame, pts_us, self.clock.now_us());
                }
            }
            Err(error) if error.is_frame_skip() => self.skip_frame(&error, gpu, pts_us, keyframe),
            Err(error) => self.encode_failed(error),
        }
    }

    fn skip_frame(
        &mut self,
        error: &EncodeError,
        gpu: GpuFrameSource,
        pts_us: u64,
        keyframe: bool,
    ) {
        self.submitted
            .retain(|submitted| submitted.pts_us != pts_us);
        self.force_keyframe |= keyframe;
        if matches!(error, EncodeError::InteropBusy { .. }) {
            return;
        }
        self.skipped += 1;
        let Some(encoder) = self.encoder.as_ref() else {
            return;
        };
        let bound = encoder.settings().frame_rate.max(1);
        let name = encoder.name();
        if self.skipped < bound {
            let feedback = feedback_for(error, gpu);
            if feedback == Some(DmabufFeedback::HostMemoryRequired) && !self.asked_host_memory {
                self.asked_host_memory = true;
                self.shared.diagnose(format!(
                    "screen encoder {name} asked the capture for host memory: {error}"
                ));
            }
            if let (Some(feedback), Some(running)) = (feedback, self.running.as_ref()) {
                running.backend.gpu_feedback(feedback);
            }
            return;
        }
        let reason = format!(
            "{} GPU frames in a row were skipped, the last: {error}",
            self.skipped
        );
        self.shared
            .diagnose(format!("screen encoder {name} stalled: {reason}"));
        if gpu.residency() == Residency::Dmabuf
            && let Some(running) = self.running.as_ref()
        {
            running
                .backend
                .gpu_feedback(DmabufFeedback::HostMemoryRequired);
        }
        self.encode_failed(EncodeError::Encode { name, reason });
    }

    fn report_gpu_fallback(&mut self) {
        let Some(encoder) = self.encoder.as_mut() else {
            return;
        };
        if let Some(reason) = encoder.take_gpu_fallback() {
            let message = format!(
                "screen encoder {} ({}) reads host memory: {reason}",
                encoder.name(),
                encoder.backend().as_str()
            );
            self.shared.diagnose(message);
        }
    }

    fn encode_failed(&mut self, error: EncodeError) {
        self.skipped = 0;
        self.reopen = true;
        self.force_keyframe = true;
        self.submitted.clear();
        let Some(encoder) = self.encoder.as_ref() else {
            return;
        };
        let (name, backend, codec) = (encoder.name(), encoder.backend(), encoder.settings().codec);
        let now_us = self.clock.now_us();
        let failures = record_failure(&mut self.failures, backend, codec, now_us);
        self.last_failure = Some(error.to_string());
        if failures < ENCODE_FAILURES_MAX {
            return;
        }
        self.factory.set_aside(backend, codec);
        self.shared.diagnose(format!(
            "screen encoder {name} ({}) failed {failures} times in {} s, trying the next encoder: {error}",
            backend.as_str(),
            ENCODE_FAILURE_WINDOW_US / 1_000_000
        ));
    }

    fn publish(&mut self, unit: EncodedUnit, call_started_us: u64, done_us: u64) {
        let Some(settings) = self.encoder.as_ref().map(|encoder| encoder.settings()) else {
            return;
        };
        self.achieved.frame(done_us);
        let submitted_at = self
            .submitted
            .iter()
            .find(|submitted| submitted.pts_us == unit.pts_us)
            .map(|submitted| submitted.at_us);
        self.submitted
            .retain(|submitted| submitted.pts_us > unit.pts_us);
        if let Some(at_us) = submitted_at {
            let format = EncodeFormat {
                width: settings.width,
                height: settings.height,
                frame_rate: settings.frame_rate,
            };
            let latency = done_us.saturating_sub(at_us.max(call_started_us));
            self.shared.count_encoded(latency);
            if let Some(adaptation) = self.step_down.record(done_us, latency, format) {
                self.adapt(adaptation);
            }
        }
        let meta = EncodedVideoMeta {
            track: VideoTrack::Screen,
            layer: u32::from(SCREEN_LAYER),
            codec: u32::from(settings.codec as u8),
            keyframe: unit.keyframe,
            rtp_timestamp: (unit.pts_us * VIDEO_RTP_TICKS_PER_MS / 1_000) as u32,
            generation: self.request.generation,
            temporal_id: unit.temporal.map(|temporal| u32::from(temporal.id)),
            temporal_layers: unit.temporal.map(|temporal| u32::from(temporal.layers)),
        };
        if !self.shared.video.push(EncodedVideo {
            meta,
            data: unit.data,
        }) {
            self.force_keyframe = true;
        }
        self.shared.wake_pump();
    }

    fn frame_rate_cap(&self) -> u32 {
        let requested = self.request.frame_rate.clamp(1, MAX_SCREEN_FRAME_RATE);
        let pressured = pressure_frame_rate(requested, self.pressure.steps());
        self.step_down
            .frame_rate_cap()
            .map_or(pressured, |cap| cap.min(pressured))
    }

    fn follow_pressure(&mut self) {
        let target = self.shared.send_pressure.load(Ordering::Acquire);
        let frame_rate_cap = self.frame_rate_cap();
        if !self.pressure.observe(target, self.clock.now_us()) {
            return;
        }
        if self.frame_rate_cap() != frame_rate_cap {
            self.pacer = FramePacer::new(screen_frame_interval(self.frame_rate_cap()));
            self.reopen = true;
        }
    }

    fn adapt(&mut self, adaptation: Adaptation) {
        self.reopen = true;
        let generation = self.request.generation;
        let notice = match adaptation {
            Adaptation::Lowered(format)
            | Adaptation::Raised {
                format,
                restored: false,
            } => ScreenNotice::RateLowered {
                generation,
                frame_rate: format.frame_rate,
            },
            Adaptation::Raised { restored: true, .. } => ScreenNotice::RateReset { generation },
        };
        self.shared.notify(notice);
    }
}

fn record_failure(
    failures: &mut Vec<EncodeFailure>,
    backend: Backend,
    codec: VideoRtpCodec,
    now_us: u64,
) -> usize {
    failures.retain(|failure| now_us.saturating_sub(failure.at_us) < ENCODE_FAILURE_WINDOW_US);
    if failures.len() == ENCODE_FAILURES_TRACKED_MAX {
        failures.remove(0);
    }
    failures.push(EncodeFailure {
        backend,
        codec,
        at_us: now_us,
    });
    failures
        .iter()
        .filter(|failure| failure.backend == backend && failure.codec == codec)
        .count()
}

fn restarts_rate_control(encoder_bps: u32, target_bps: u32) -> bool {
    encoder_bps < RATE_CONTROL_RESTART_BELOW_BPS
        && target_bps / RATE_CONTROL_RESTART_RAISE >= encoder_bps
}

fn encode_frame<F: ScreenFrame>(
    encoder: &mut dyn ScreenEncoder,
    frame: &F,
    pts_us: u64,
    keyframe: bool,
    units: &mut Vec<EncodedUnit>,
) -> Result<(), EncodeError> {
    #[cfg(target_os = "macos")]
    if encoder.accepts_pixel_buffer()
        && let Some(buffer) = frame.pixel_buffer()
    {
        return encoder.encode(EncodeInput::PixelBuffer(buffer), pts_us, keyframe, units);
    }
    match route(frame.gpu_source(), encoder.gpu_input()) {
        FrameRoute::HostMemoryRequired => {
            return Err(EncodeError::HostMemoryRequired {
                reason: format!("{} takes host memory only", encoder.name()),
            });
        }
        FrameRoute::Gpu => {
            let mut outcome = Err(EncodeError::Input);
            let offered = frame.with_gpu(&mut |input| {
                outcome = encoder.encode(input, pts_us, keyframe, units);
            });
            let host_retry = matches!(outcome, Err(EncodeError::HostMemoryRequired { .. }))
                && frame.gpu_source().residency() != Residency::Dmabuf;
            if offered && !host_retry {
                return outcome;
            }
        }
        FrameRoute::Host => {}
    }
    let mut outcome = Err(EncodeError::Input);
    let read = frame.with_nv12(&mut |nv12| {
        outcome = encoder.encode(EncodeInput::Nv12(nv12), pts_us, keyframe, units);
    });
    read.map_err(|_| EncodeError::Input)?;
    outcome
}

#[cfg(any(target_os = "linux", target_os = "macos", target_os = "windows"))]
type Channel = SurfaceChannel;
#[cfg(not(any(target_os = "linux", target_os = "macos", target_os = "windows")))]
type Channel = ();

#[derive(Default)]
struct SurfaceExporter {
    registry: SurfaceRegistry,
    lease: PreviewLease,
    channel: Option<Channel>,
    endpoint_version: u32,
    retired: Vec<u32>,
    refused: Vec<u32>,
}

impl SurfaceExporter {
    fn reset(&mut self, shared: &ScreenShared) {
        self.lease.release();
        self.registry.clear(&mut self.retired);
        self.flush_retired(shared);
    }

    fn flush_retired(&mut self, shared: &ScreenShared) {
        if self.retired.is_empty() {
            return;
        }
        shared.preview.counters.retired(self.retired.len());
        for slot in self.retired.drain(..) {
            shared.queue_notice(ScreenNotice::SurfaceRetired { slot });
        }
        shared.wake_pump();
    }

    fn sync_endpoint(&mut self, shared: &ScreenShared) {
        let version = shared.preview.endpoint_version();
        if version == self.endpoint_version {
            return;
        }
        self.endpoint_version = version;
        self.channel = None;
        self.reset(shared);
    }

    fn announce<F: ScreenFrame>(
        &mut self,
        shared: &ScreenShared,
        frame: &F,
        pts_us: u64,
        now_us: u64,
    ) {
        if shared.stopping() {
            return;
        }
        let preview = &shared.preview;
        if self.lease.acknowledge(preview.acked_seq()) {
            preview.counters.acked();
        }
        self.sync_endpoint(shared);
        preview.take_refused(&mut self.refused);
        for slot in self.refused.drain(..) {
            if self.registry.refuse(slot) {
                preview.counters.refused();
            }
        }
        if !preview.enabled() {
            self.lease.release();
            return;
        }
        match self.lease.state(now_us) {
            LeaseState::Busy => {
                preview.counters.skipped_busy();
                return;
            }
            LeaseState::TimedOut => preview.counters.ack_timeout(),
            LeaseState::Free => {}
        }
        let Some(PreviewSource {
            identity,
            hold,
            surface,
        }) = frame.preview_source()
        else {
            return;
        };
        let slot = match self
            .registry
            .register(identity, surface.layout, &mut self.retired)
        {
            Registration::Refused => {
                self.flush_retired(shared);
                return;
            }
            Registration::Known(slot) => slot,
            Registration::Fresh(slot) => match self.export(shared, slot, &surface) {
                Some(export) => {
                    preview.counters.exported();
                    shared.queue_notice(ScreenNotice::SurfaceExported(export));
                    slot
                }
                None => {
                    preview.counters.export_failed();
                    self.registry.forget(slot);
                    self.flush_retired(shared);
                    return;
                }
            },
        };
        self.flush_retired(shared);
        let (width, height) = (
            surface.layout.visible.width(),
            surface.layout.visible.height(),
        );
        let seq = self.lease.lend(hold, now_us);
        preview.publish_frame(SurfaceFrame {
            slot,
            seq,
            timestamp_us: pts_us,
            width,
            height,
        });
        preview.counters.announced();
        shared.wake_pump();
    }

    #[cfg(any(target_os = "linux", target_os = "macos", target_os = "windows"))]
    fn export(
        &mut self,
        shared: &ScreenShared,
        slot: u32,
        source: &PreviewSurface<'_>,
    ) -> Option<SurfaceExport> {
        if self.channel.is_none() {
            let endpoint = shared.preview.endpoint()?;
            self.channel = SurfaceChannel::connect(&endpoint).ok();
        }
        let channel = self.channel.as_mut()?;
        match export_surface(channel, slot, source) {
            Ok(nt_handle) => Some(SurfaceExport {
                slot,
                layout: source.layout,
                color: source.color,
                nt_handle,
                modifier: source.modifier,
                planes: source.planes.clone(),
            }),
            Err(SurfaceError::WouldBlock | SurfaceError::Export(_)) => None,
            Err(_) => {
                self.channel = None;
                None
            }
        }
    }

    #[cfg(not(any(target_os = "linux", target_os = "macos", target_os = "windows")))]
    fn export(
        &mut self,
        _shared: &ScreenShared,
        _slot: u32,
        _source: &PreviewSurface<'_>,
    ) -> Option<SurfaceExport> {
        None
    }
}

pub(crate) fn discard_export(preview: &PreviewSurfaces, export: &SurfaceExport) {
    preview.counters.discarded();
    close_remote_handle(preview, export);
}

#[cfg(target_os = "windows")]
fn close_remote_handle(preview: &PreviewSurfaces, export: &SurfaceExport) {
    if let (Some(value), Some(endpoint)) = (export.nt_handle, preview.endpoint()) {
        let _ = SurfaceChannel::connect(&endpoint).and_then(|mut channel| channel.discard(value));
    }
}

#[cfg(not(target_os = "windows"))]
fn close_remote_handle(_preview: &PreviewSurfaces, _export: &SurfaceExport) {}

#[cfg(target_os = "macos")]
fn export_surface(
    channel: &mut SurfaceChannel,
    slot: u32,
    source: &PreviewSurface<'_>,
) -> Result<Option<i64>, SurfaceError> {
    channel.send(slot, source.handle).map(|()| None)
}

#[cfg(target_os = "windows")]
fn export_surface(
    channel: &mut SurfaceChannel,
    _slot: u32,
    source: &PreviewSurface<'_>,
) -> Result<Option<i64>, SurfaceError> {
    channel.send(source.handle).map(Some)
}

#[cfg(target_os = "linux")]
fn export_surface(
    channel: &mut SurfaceChannel,
    slot: u32,
    source: &PreviewSurface<'_>,
) -> Result<Option<i64>, SurfaceError> {
    let fds = source.handle.unique_fds();
    channel.send(slot, &fds).map(|()| None)
}
