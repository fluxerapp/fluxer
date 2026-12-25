// SPDX-License-Identifier: AGPL-3.0-or-later

mod frame;
mod gpu;

use self::frame::{on_frame_arrived, service_frame_arrivals, service_frame_control};
use self::gpu::{WgcDevice, WgcGpu};
use super::api::{self, BorderlessConsent};
use super::nv12_gpu::Nv12OutputQuarantine;
use super::target::{self, WgcTarget, WindowState};
use super::thread::WinRtApartment;
use super::{EventGate, ScreenCaptureStarted, SessionOptionsApplied, WindowsFrameSink};
use crate::capture::events::{CaptureCondition, CaptureEventKind};
use crate::capture::recovery::{
    DeviceRecoveryDecision, DeviceRecoverySnapshot, DeviceRecoveryTracker,
    OUTPUT_REPAIR_ATTEMPTS_MAX, OutputRepairBudget, OutputRepairDecision,
};
use crate::capture::stall::{FRAME_STALL_POLL, FrameStallDetector, StallProbe, StallTransition};
use crate::capture::window_match::{
    WINDOW_REACQUIRE_LIMIT, WINDOW_REACQUIRE_POLL, WINDOW_REACQUIRE_WINDOW, WindowIdentity,
};
use crate::rt::{
    LazyRealtimePriorityGuard, PriorityAcquireOutcome, PriorityOutcomeProbe, PriorityProfile,
};
use crate::video::format::{FramePacer, fit_requested_output_size, screen_source_update_interval};
use crate::video::gpu_scheduling::d3d11_encoder_input;
use crate::video::hw_probe::Backend;
use crate::video::lease::{PixelFormat, VideoPreparation};
use std::ffi::c_void;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::atomic::{AtomicBool, AtomicI32, AtomicI64, AtomicU32, AtomicU64, Ordering};
use std::sync::mpsc::SyncSender;
use std::sync::{Arc, Mutex, MutexGuard, OnceLock};
use std::time::{Duration, Instant};
use windows::Foundation::{TimeSpan, TypedEventHandler};
use windows::Graphics::Capture::{
    Direct3D11CaptureFramePool, GraphicsCaptureItem, GraphicsCaptureSession,
};
use windows::Graphics::DirectX::Direct3D11::IDirect3DDevice;
use windows::Graphics::DirectX::DirectXPixelFormat;
use windows::Graphics::SizeInt32;
use windows::Win32::Foundation::HWND;
use windows::Win32::Graphics::Dxgi::Common::{
    DXGI_COLOR_SPACE_RGB_FULL_G2084_NONE_P2020, DXGI_FORMAT, DXGI_FORMAT_B8G8R8A8_UNORM,
    DXGI_FORMAT_R16G16B16A16_FLOAT,
};
use windows::Win32::Graphics::Dxgi::{
    CreateDXGIFactory1, DXGI_ERROR_NOT_FOUND, IDXGIAdapter, IDXGIFactory1, IDXGIOutput6,
};
use windows::Win32::Graphics::Gdi::{HMONITOR, MONITOR_DEFAULTTONEAREST, MonitorFromWindow};
use windows::Win32::System::WinRT::Graphics::Capture::IGraphicsCaptureItemInterop;
use windows::core::{IInspectable, Interface, Ref};

pub(super) const WGC_FRAME_POOL_BUFFERS: i32 = 2;
pub(super) const WGC_MAX_DIMENSION: u32 = 8192;
const WGC_MAX_CONSECUTIVE_FRAME_FAILURES: u32 = 30;
const WGC_CAPTURE_FORMAT_SDR: u32 = 1;
const WGC_CAPTURE_FORMAT_HDR_FP16: u32 = 2;
pub(super) const WGC_ADAPTER_LIMIT: u32 = 16;
pub(super) const WGC_OUTPUT_LIMIT: u32 = 16;
const WGC_PENDING_FAILURE_EMPTY: u32 = 0;
const WGC_PENDING_FAILURE_WRITING: u32 = 1;
const WGC_PENDING_FAILURE_KIND_OFFSET: u32 = 2;
pub(super) const TIME_SPAN_TICK_NANOS: u64 = 100;
pub(super) const TIME_SPAN_TICKS_PER_MICROSECOND: i64 = 10;

pub(super) type StartupResult = Result<(Arc<WgcRuntime>, ScreenCaptureStarted), String>;

enum WgcTerminalOutcome {
    Clean,
    Closed(&'static str),
    FailedStatic(&'static str),
    Failed(String),
}

impl WgcTerminalOutcome {
    fn with_failure(self, failure: String) -> Self {
        match self {
            Self::Clean => Self::Failed(failure),
            Self::Closed(message) => Self::Failed(format!("{message}; {failure}")),
            Self::FailedStatic(primary) => {
                Self::Failed(format!("{primary}; independent WGC failure: {failure}"))
            }
            Self::Failed(primary) => {
                Self::Failed(format!("{primary}; independent WGC failure: {failure}"))
            }
        }
    }
}

#[derive(Clone, Copy, Debug, Default)]
pub(super) struct WgcOptions {
    pub capture_cursor: bool,
    pub request_borderless: bool,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum WgcCaptureFormat {
    SdrBgra8,
    HdrRgba16Float,
}

impl WgcCaptureFormat {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::SdrBgra8 => "sdr-bgra8",
            Self::HdrRgba16Float => "hdr-rgba16f",
        }
    }

    fn code(self) -> u32 {
        match self {
            Self::SdrBgra8 => WGC_CAPTURE_FORMAT_SDR,
            Self::HdrRgba16Float => WGC_CAPTURE_FORMAT_HDR_FP16,
        }
    }

    fn from_code(code: u32) -> Self {
        match code {
            WGC_CAPTURE_FORMAT_SDR => Self::SdrBgra8,
            WGC_CAPTURE_FORMAT_HDR_FP16 => Self::HdrRgba16Float,
            _ => panic!("WGC runtime stored invalid capture format code {code}"),
        }
    }

    fn pixel_format(self) -> DirectXPixelFormat {
        match self {
            Self::SdrBgra8 => DirectXPixelFormat::B8G8R8A8UIntNormalized,
            Self::HdrRgba16Float => DirectXPixelFormat::R16G16B16A16Float,
        }
    }

    pub(super) fn input_dxgi_format(self) -> DXGI_FORMAT {
        match self {
            Self::SdrBgra8 => DXGI_FORMAT_B8G8R8A8_UNORM,
            Self::HdrRgba16Float => DXGI_FORMAT_R16G16B16A16_FLOAT,
        }
    }
}

#[derive(Clone, Copy)]
enum WgcFrameFailureKind {
    TryGetNextFrame,
    ContentSize,
    InvalidFrameSize,
    SystemRelativeTime,
    NonPositiveTimestamp,
    Surface,
    SurfaceInterfaceAccess,
    TextureInterface,
    SourceTextureFormat,
    SourceTextureSize,
    SourceDescriptorTooSmall,
    PreparedDescriptorGeometryChanged,
    PreparedResourcesMissing,
    Nv12VideoProcessor,
    FrameMetadata,
    FrameClose,
    TryGetNextFrameAfterDrain,
}

impl WgcFrameFailureKind {
    const ALL: [Self; 17] = [
        Self::TryGetNextFrame,
        Self::ContentSize,
        Self::InvalidFrameSize,
        Self::SystemRelativeTime,
        Self::NonPositiveTimestamp,
        Self::Surface,
        Self::SurfaceInterfaceAccess,
        Self::TextureInterface,
        Self::SourceTextureFormat,
        Self::SourceTextureSize,
        Self::SourceDescriptorTooSmall,
        Self::PreparedDescriptorGeometryChanged,
        Self::PreparedResourcesMissing,
        Self::Nv12VideoProcessor,
        Self::FrameMetadata,
        Self::FrameClose,
        Self::TryGetNextFrameAfterDrain,
    ];

    fn code(self) -> u32 {
        self as u32 + WGC_PENDING_FAILURE_KIND_OFFSET
    }

    fn from_code(code: u32) -> Self {
        assert!(code >= WGC_PENDING_FAILURE_KIND_OFFSET);
        let index = (code - WGC_PENDING_FAILURE_KIND_OFFSET) as usize;
        *Self::ALL
            .get(index)
            .unwrap_or_else(|| panic!("WGC pending frame failure stored an invalid kind {code}"))
    }
}

#[derive(Clone, Copy)]
pub(super) struct WgcFrameFailure {
    kind: WgcFrameFailureKind,
    data: i64,
    independent_close_hresult: i32,
}

impl WgcFrameFailure {
    fn new(kind: WgcFrameFailureKind, data: i64) -> Self {
        Self {
            kind,
            data,
            independent_close_hresult: 0,
        }
    }

    fn hresult(kind: WgcFrameFailureKind, hresult: i32) -> Self {
        assert!(hresult < 0);
        Self::new(kind, i64::from(hresult))
    }

    fn with_independent_close(mut self, hresult: i32) -> Self {
        assert!(hresult < 0);
        if self.independent_close_hresult == 0 {
            self.independent_close_hresult = hresult;
        }
        self
    }

    fn message(self) -> String {
        let mut message = self.primary_message();
        if self.independent_close_hresult != 0 {
            message.push_str(&format!(
                "; independent WGC frame close failure with HRESULT {:#010x}",
                self.independent_close_hresult as u32
            ));
        }
        message
    }

    fn primary_message(self) -> String {
        match self.kind {
            WgcFrameFailureKind::TryGetNextFrame => self.hresult_message("WGC TryGetNextFrame"),
            WgcFrameFailureKind::ContentSize => self.hresult_message("WGC frame ContentSize"),
            WgcFrameFailureKind::SystemRelativeTime => {
                self.hresult_message("WGC frame SystemRelativeTime")
            }
            WgcFrameFailureKind::Surface => self.hresult_message("WGC frame Surface"),
            WgcFrameFailureKind::SurfaceInterfaceAccess => {
                self.hresult_message("WGC surface interface access cast")
            }
            WgcFrameFailureKind::TextureInterface => {
                self.hresult_message("WGC texture interface query")
            }
            WgcFrameFailureKind::FrameClose => self.hresult_message("WGC capture frame close"),
            WgcFrameFailureKind::TryGetNextFrameAfterDrain => {
                self.hresult_message("WGC post-drain TryGetNextFrame")
            }
            WgcFrameFailureKind::InvalidFrameSize => {
                let (width, height) = unpack_i32_pair(self.data);
                format!("WGC frame reported invalid size {width}x{height}")
            }
            WgcFrameFailureKind::SourceTextureFormat => {
                let (expected, actual) = unpack_i32_pair(self.data);
                format!("WGC source texture format changed: expected {expected}, received {actual}")
            }
            WgcFrameFailureKind::SourceTextureSize => {
                let (width, height) = unpack_u32_pair(self.data);
                format!("WGC source texture reported invalid size {width}x{height}")
            }
            WgcFrameFailureKind::SourceDescriptorTooSmall => {
                let (width, height) = unpack_u32_pair(self.data);
                format!("WGC texture descriptor is too small for NV12: {width}x{height}")
            }
            WgcFrameFailureKind::PreparedDescriptorGeometryChanged => {
                let (width, height) = unpack_u32_pair(self.data);
                format!(
                    "WGC prepared GPU geometry does not match the current {width}x{height} texture descriptor"
                )
            }
            WgcFrameFailureKind::NonPositiveTimestamp => format!(
                "WGC frame SystemRelativeTime was non-positive: {}",
                self.data
            ),
            WgcFrameFailureKind::PreparedResourcesMissing => {
                "WGC prepared GPU resources were unavailable during frame conversion".to_owned()
            }
            WgcFrameFailureKind::FrameMetadata => {
                "WGC converted frame metadata was rejected by its lease".to_owned()
            }
            WgcFrameFailureKind::Nv12VideoProcessor => self.nv12_video_processor_message(),
        }
    }

    fn hresult_message(self, operation: &str) -> String {
        format!(
            "{operation} failed with HRESULT {:#010x}",
            self.data as i32 as u32
        )
    }

    fn nv12_video_processor_message(self) -> String {
        match unpack_i32_pair(self.data) {
            (0, device) => format!(
                "WGC NV12 converter device failed with HRESULT {:#010x}",
                device as u32
            ),
            (blt, 0) => format!(
                "WGC NV12 VideoProcessorBlt failed with HRESULT {:#010x}",
                blt as u32
            ),
            (blt, device) => format!(
                "WGC NV12 VideoProcessorBlt failed with HRESULT {:#010x}; device failed independently with HRESULT {:#010x}",
                blt as u32, device as u32
            ),
        }
    }
}

pub(super) fn pack_i32_pair(first: i32, second: i32) -> i64 {
    pack_u32_pair(first as u32, second as u32)
}

fn unpack_i32_pair(packed: i64) -> (i32, i32) {
    let (first, second) = unpack_u32_pair(packed);
    (first as i32, second as i32)
}

pub(super) fn pack_u32_pair(first: u32, second: u32) -> i64 {
    ((u64::from(first) << 32) | u64::from(second)) as i64
}

fn unpack_u32_pair(packed: i64) -> (u32, u32) {
    let packed = packed as u64;
    ((packed >> 32) as u32, packed as u32)
}

struct WgcAtomicFrameFailure {
    kind: AtomicU32,
    data: AtomicI64,
    independent_close_hresult: AtomicI32,
}

impl WgcAtomicFrameFailure {
    fn new() -> Self {
        Self {
            kind: AtomicU32::new(WGC_PENDING_FAILURE_EMPTY),
            data: AtomicI64::new(0),
            independent_close_hresult: AtomicI32::new(0),
        }
    }

    fn publish(&self, failure: WgcFrameFailure) -> bool {
        let reserved = self.kind.compare_exchange(
            WGC_PENDING_FAILURE_EMPTY,
            WGC_PENDING_FAILURE_WRITING,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
        if reserved.is_err() {
            return false;
        }
        self.data.store(failure.data, Ordering::Relaxed);
        self.independent_close_hresult
            .store(failure.independent_close_hresult, Ordering::Relaxed);
        self.kind.store(failure.kind.code(), Ordering::Release);
        true
    }

    fn has_pending(&self) -> bool {
        self.kind.load(Ordering::Acquire) != WGC_PENDING_FAILURE_EMPTY
    }

    fn take(&self) -> Option<WgcFrameFailure> {
        let kind = self.kind.load(Ordering::Acquire);
        if kind <= WGC_PENDING_FAILURE_WRITING {
            return None;
        }
        let failure = WgcFrameFailure {
            kind: WgcFrameFailureKind::from_code(kind),
            data: self.data.load(Ordering::Relaxed),
            independent_close_hresult: self.independent_close_hresult.load(Ordering::Relaxed),
        };
        let cleared = self.kind.compare_exchange(
            kind,
            WGC_PENDING_FAILURE_EMPTY,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
        assert!(cleared.is_ok());
        Some(failure)
    }
}

struct WgcPendingFrameFailures {
    diagnostic: WgcAtomicFrameFailure,
    recovery: WgcAtomicFrameFailure,
}

impl WgcPendingFrameFailures {
    fn has_pending(&self) -> bool {
        self.recovery.has_pending() || self.diagnostic.has_pending()
    }
}

#[derive(Clone, Copy)]
pub(super) enum WgcDropReason {
    FrameAcquisitionFailure,
    FramePoolResize,
    Pacing,
    Nv12OutputBackpressure,
    Nv12OutputQuarantine,
    ProcessingFailure,
    SinkRejection,
    NewestWins,
}

#[derive(Default)]
struct WgcDropCounters {
    frame_acquisition_failure: AtomicU64,
    frame_pool_resize: AtomicU64,
    pacing: AtomicU64,
    nv12_output_backpressure: AtomicU64,
    nv12_output_quarantine: AtomicU64,
    processing_failure: AtomicU64,
    sink_rejection: AtomicU64,
    newest_wins: AtomicU64,
    post_drain_empty: AtomicU64,
}

impl WgcDropCounters {
    fn add(&self, reason: WgcDropReason, count: u64) {
        let counter = match reason {
            WgcDropReason::FrameAcquisitionFailure => &self.frame_acquisition_failure,
            WgcDropReason::FramePoolResize => &self.frame_pool_resize,
            WgcDropReason::Pacing => &self.pacing,
            WgcDropReason::Nv12OutputBackpressure => &self.nv12_output_backpressure,
            WgcDropReason::Nv12OutputQuarantine => &self.nv12_output_quarantine,
            WgcDropReason::ProcessingFailure => &self.processing_failure,
            WgcDropReason::SinkRejection => &self.sink_rejection,
            WgcDropReason::NewestWins => &self.newest_wins,
        };
        saturating_add(counter, count);
    }

    fn snapshot(&self) -> WgcDropCounterSnapshot {
        WgcDropCounterSnapshot {
            frame_acquisition_failure: self.frame_acquisition_failure.load(Ordering::Acquire),
            frame_pool_resize: self.frame_pool_resize.load(Ordering::Acquire),
            pacing: self.pacing.load(Ordering::Acquire),
            nv12_output_backpressure: self.nv12_output_backpressure.load(Ordering::Acquire),
            nv12_output_quarantine: self.nv12_output_quarantine.load(Ordering::Acquire),
            processing_failure: self.processing_failure.load(Ordering::Acquire),
            sink_rejection: self.sink_rejection.load(Ordering::Acquire),
            newest_wins: self.newest_wins.load(Ordering::Acquire),
            post_drain_empty: self.post_drain_empty.load(Ordering::Acquire),
        }
    }
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct WgcDropCounterSnapshot {
    pub frame_acquisition_failure: u64,
    pub frame_pool_resize: u64,
    pub pacing: u64,
    pub nv12_output_backpressure: u64,
    pub nv12_output_quarantine: u64,
    pub processing_failure: u64,
    pub sink_rejection: u64,
    pub newest_wins: u64,
    pub post_drain_empty: u64,
}

fn saturating_add(counter: &AtomicU64, increment: u64) {
    assert!(increment > 0);
    let updated = counter.try_update(Ordering::AcqRel, Ordering::Acquire, |count| {
        Some(count.saturating_add(increment))
    });
    assert!(updated.is_ok());
}

fn lock<T>(mutex: &Mutex<T>) -> MutexGuard<'_, T> {
    mutex
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner())
}

pub(super) fn wgc_supported() -> Result<bool, String> {
    GraphicsCaptureSession::IsSupported()
        .map_err(|error| format!("GraphicsCaptureSession.IsSupported failed: {error}"))
}

pub(super) struct WgcStartRequest {
    pub source_id: String,
    pub options: WgcOptions,
    pub requested_width: Option<u32>,
    pub requested_height: Option<u32>,
    pub encoder: Option<Backend>,
    pub frame_rate: u32,
    pub target_frame_interval: Duration,
    pub frame_sink: WindowsFrameSink,
    pub gate: Arc<EventGate>,
}

pub(crate) struct WgcRuntime {
    gate: Arc<EventGate>,
    frame_sink: WindowsFrameSink,
    target: Mutex<WgcTarget>,
    window_identity: Option<WindowIdentity>,
    start_condition: Option<CaptureCondition>,
    item_closed: AtomicBool,
    window_reacquires: AtomicU32,
    options: WgcOptions,
    output_width: u32,
    output_height: u32,
    frame_rate: u32,
    adapter_luid: u64,
    gpu: Mutex<WgcGpu>,
    frame_control_armed: AtomicBool,
    frame_arrival_sequence: AtomicU64,
    frame_drained_sequence: AtomicU64,
    frame_worker_thread: OnceLock<std::thread::Thread>,
    frame_counter: AtomicU64,
    dropped_counter: AtomicU64,
    drop_counters: WgcDropCounters,
    last_timestamp_us: AtomicI64,
    last_width: AtomicU32,
    last_height: AtomicU32,
    capture_format: AtomicU32,
    pool_width: AtomicI32,
    pool_height: AtomicI32,
    pending_pool_width: AtomicI32,
    pending_pool_height: AtomicI32,
    frame_pool_resize_requested: AtomicBool,
    stop_requested: AtomicBool,
    terminal_outcome: Mutex<Option<WgcTerminalOutcome>>,
    device_recovery: Mutex<DeviceRecoveryTracker>,
    pending_frame_failures: WgcPendingFrameFailures,
    gpu_rebuild_requested: AtomicBool,
    device_rebuild_awaiting_frame: AtomicBool,
    nv12_output_repair_budget: Mutex<OutputRepairBudget>,
    nv12_output_repair_pending: AtomicU32,
    consecutive_frame_failures: AtomicU32,
    frame_interval: Duration,
    pacer: Mutex<FramePacer>,
}

struct WgcRuntimeInitialization {
    gate: Arc<EventGate>,
    frame_sink: WindowsFrameSink,
    target: WgcTarget,
    window_identity: Option<WindowIdentity>,
    start_condition: Option<CaptureCondition>,
    options: WgcOptions,
    initial_width: u32,
    initial_height: u32,
    output_width: u32,
    output_height: u32,
    frame_rate: u32,
    capture_format: WgcCaptureFormat,
    gpu: WgcGpu,
    target_frame_interval: Duration,
}

impl WgcRuntime {
    fn new(initialization: WgcRuntimeInitialization) -> Arc<Self> {
        assert!(initialization.initial_width > 0 && initialization.initial_height > 0);
        assert!(initialization.initial_width <= WGC_MAX_DIMENSION);
        assert!(initialization.initial_height <= WGC_MAX_DIMENSION);
        assert!(initialization.output_width > 0 && initialization.output_height > 0);
        assert!(!initialization.target_frame_interval.is_zero());
        let adapter_luid = initialization.gpu.adapter_luid();
        Arc::new(Self {
            gate: initialization.gate,
            frame_sink: initialization.frame_sink,
            target: Mutex::new(initialization.target),
            window_identity: initialization.window_identity,
            start_condition: initialization.start_condition,
            item_closed: AtomicBool::new(false),
            window_reacquires: AtomicU32::new(0),
            options: initialization.options,
            output_width: initialization.output_width,
            output_height: initialization.output_height,
            frame_rate: initialization.frame_rate,
            adapter_luid,
            gpu: Mutex::new(initialization.gpu),
            frame_control_armed: AtomicBool::new(false),
            frame_arrival_sequence: AtomicU64::new(0),
            frame_drained_sequence: AtomicU64::new(0),
            frame_worker_thread: OnceLock::new(),
            frame_counter: AtomicU64::new(0),
            dropped_counter: AtomicU64::new(0),
            drop_counters: WgcDropCounters::default(),
            last_timestamp_us: AtomicI64::new(0),
            last_width: AtomicU32::new(0),
            last_height: AtomicU32::new(0),
            capture_format: AtomicU32::new(initialization.capture_format.code()),
            pool_width: AtomicI32::new(initialization.initial_width as i32),
            pool_height: AtomicI32::new(initialization.initial_height as i32),
            pending_pool_width: AtomicI32::new(initialization.initial_width as i32),
            pending_pool_height: AtomicI32::new(initialization.initial_height as i32),
            frame_pool_resize_requested: AtomicBool::new(false),
            stop_requested: AtomicBool::new(false),
            terminal_outcome: Mutex::new(None),
            device_recovery: Mutex::new(DeviceRecoveryTracker::default()),
            pending_frame_failures: WgcPendingFrameFailures {
                diagnostic: WgcAtomicFrameFailure::new(),
                recovery: WgcAtomicFrameFailure::new(),
            },
            gpu_rebuild_requested: AtomicBool::new(false),
            device_rebuild_awaiting_frame: AtomicBool::new(false),
            nv12_output_repair_budget: Mutex::new(OutputRepairBudget::default()),
            nv12_output_repair_pending: AtomicU32::new(0),
            consecutive_frame_failures: AtomicU32::new(0),
            frame_interval: initialization.target_frame_interval,
            pacer: Mutex::new(FramePacer::new(initialization.target_frame_interval)),
        })
    }

    pub(super) fn target(&self) -> WgcTarget {
        *lock(&self.target)
    }

    fn replace_target(&self, target: WgcTarget) {
        assert!(target.is_window());
        *lock(&self.target) = target;
    }

    fn on_item_closed(&self) {
        if self.stop_requested.load(Ordering::Acquire) {
            return;
        }
        let reacquire = self.target().is_window()
            && self.window_identity.is_some()
            && self.window_reacquires.load(Ordering::Acquire) < WINDOW_REACQUIRE_LIMIT;
        if !reacquire {
            self.stop_with_outcome(WgcTerminalOutcome::Closed("WGC capture item was closed"));
            return;
        }
        self.item_closed.store(true, Ordering::Release);
        self.wake_frame_worker();
    }

    fn stall_probe(&self) -> StallProbe {
        let target = self.target();
        let window_minimized = match target {
            WgcTarget::Window(raw) => target::window_minimized(raw),
            WgcTarget::Monitor(_) => false,
        };
        let fullscreen_exclusive = !window_minimized
            && target_monitor(target)
                .is_ok_and(|monitor| target::foreground_probe(monitor).fullscreen_exclusive());
        StallProbe {
            fullscreen_exclusive,
            window_minimized,
        }
    }

    fn report_stall(&self, transition: StallTransition) {
        if self.stop_requested.load(Ordering::Acquire) {
            return;
        }
        match transition {
            StallTransition::Entered(CaptureCondition::FullscreenExclusiveStall) => self.gate.emit(
                CaptureEventKind::FullscreenExclusiveStall,
                "WGC receives no frames while a fullscreen exclusive app owns the display",
            ),
            StallTransition::Entered(CaptureCondition::WindowMinimized) => self.gate.emit(
                CaptureEventKind::WindowMinimized,
                "the shared window is minimized",
            ),
            StallTransition::Cleared => self
                .gate
                .emit(CaptureEventKind::FramesResumed, "WGC frames resumed"),
        };
    }

    pub(super) fn frame_count(&self) -> u64 {
        self.frame_counter.load(Ordering::Acquire)
    }

    pub(super) fn dropped_count(&self) -> u64 {
        self.dropped_counter.load(Ordering::Acquire)
    }

    pub(super) fn last_dimensions(&self) -> (u32, u32) {
        (
            self.last_width.load(Ordering::Acquire),
            self.last_height.load(Ordering::Acquire),
        )
    }

    pub(super) fn last_timestamp_us(&self) -> i64 {
        self.last_timestamp_us.load(Ordering::Acquire)
    }

    pub(super) fn capture_format(&self) -> WgcCaptureFormat {
        WgcCaptureFormat::from_code(self.capture_format.load(Ordering::Acquire))
    }

    fn set_capture_format(&self, capture_format: WgcCaptureFormat) {
        self.capture_format
            .store(capture_format.code(), Ordering::Release);
    }

    pub(super) fn device_recovery_snapshot(&self) -> DeviceRecoverySnapshot {
        lock(&self.device_recovery).snapshot()
    }

    pub(super) fn drop_counter_snapshot(&self) -> WgcDropCounterSnapshot {
        self.drop_counters.snapshot()
    }

    pub(super) fn close_events(&self) {
        self.gate.close();
    }

    fn diagnostic(&self, message: &str) {
        if self.stop_requested.load(Ordering::Acquire) {
            return;
        }
        self.gate.emit(CaptureEventKind::Diagnostic, message);
    }

    pub(super) fn request_stop(&self) {
        let terminal_outcome = lock(&self.terminal_outcome);
        self.stop_requested.store(true, Ordering::Release);
        drop(terminal_outcome);
        self.wake_frame_worker();
    }

    fn bind_frame_worker(&self) {
        let bound = self.frame_worker_thread.set(std::thread::current());
        assert!(bound.is_ok());
    }

    fn wake_frame_worker(&self) {
        if let Some(worker) = self.frame_worker_thread.get() {
            worker.unpark();
        }
    }

    fn signal_frame_arrival(&self) {
        let previous = self.frame_arrival_sequence.fetch_add(1, Ordering::AcqRel);
        assert!(previous < u64::MAX);
        self.wake_frame_worker();
    }

    fn stop_with_outcome(&self, outcome: WgcTerminalOutcome) {
        assert!(!matches!(&outcome, WgcTerminalOutcome::Clean));
        let mut current = lock(&self.terminal_outcome);
        let replace = matches!(
            (&*current, &outcome),
            (None, _)
                | (
                    Some(WgcTerminalOutcome::Closed(_)),
                    WgcTerminalOutcome::FailedStatic(_) | WgcTerminalOutcome::Failed(_)
                )
        );
        if replace {
            *current = Some(outcome);
        }
        self.stop_requested.store(true, Ordering::Release);
        drop(current);
        self.wake_frame_worker();
    }

    fn take_terminal_outcome(&self) -> WgcTerminalOutcome {
        lock(&self.terminal_outcome)
            .take()
            .unwrap_or(WgcTerminalOutcome::Clean)
    }

    fn record_stopping_frame_failure(&self, failure: WgcFrameFailure) {
        assert!(self.stop_requested.load(Ordering::Acquire));
        let mut terminal_outcome = lock(&self.terminal_outcome);
        let current = terminal_outcome.take().unwrap_or(WgcTerminalOutcome::Clean);
        *terminal_outcome = Some(current.with_failure(failure.message()));
    }

    fn note_dropped_frame(&self, reason: WgcDropReason) {
        self.note_dropped_frames(reason, 1);
    }

    fn note_dropped_frames(&self, reason: WgcDropReason, count: u64) {
        saturating_add(&self.dropped_counter, count);
        self.drop_counters.add(reason, count);
    }

    fn note_post_drain_empty(&self) {
        saturating_add(&self.drop_counters.post_drain_empty, 1);
    }

    fn note_delivered_frame(&self, width: u32, height: u32, timestamp_us: i64) {
        saturating_add(&self.frame_counter, 1);
        self.last_width.store(width, Ordering::Release);
        self.last_height.store(height, Ordering::Release);
        self.last_timestamp_us
            .store(timestamp_us, Ordering::Release);
        let cleared = self.device_rebuild_awaiting_frame.compare_exchange(
            true,
            false,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
        if cleared.is_ok() {
            lock(&self.device_recovery).record_success();
        }
    }

    fn removed_gpu_detected(&self) -> bool {
        lock(&self.gpu).is_removed()
    }

    fn defer_nv12_output_repair(&self, quarantine: Nv12OutputQuarantine) {
        let code = quarantine.code();
        assert_ne!(code, 0);
        let queued = self.nv12_output_repair_pending.compare_exchange(
            0,
            code,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
        if let Err(existing) = queued {
            assert!(Nv12OutputQuarantine::from_code(existing).is_some());
        }
        self.frame_control_armed.store(true, Ordering::Release);
    }

    fn request_nv12_output_repair(&self, quarantine: Nv12OutputQuarantine) {
        if self.stop_requested.load(Ordering::Acquire) {
            return;
        }
        if self.gpu_rebuild_requested.load(Ordering::Acquire) {
            return;
        }
        let decision = lock(&self.nv12_output_repair_budget).admit();
        match decision {
            OutputRepairDecision::Rebuild { attempt } => {
                let failure = format!(
                    "WGC NV12 output repair attempt {attempt}/{OUTPUT_REPAIR_ATTEMPTS_MAX} requested because {}",
                    quarantine.detail()
                );
                self.request_device_recovery(&failure);
            }
            OutputRepairDecision::Exhausted => {
                self.stop_with_outcome(WgcTerminalOutcome::Failed(format!(
                    "WGC NV12 output repair exhausted after {OUTPUT_REPAIR_ATTEMPTS_MAX} session-lifetime attempt(s) because {}",
                    quarantine.detail()
                )));
            }
        }
    }

    fn claim_pacing_slot(&self, timestamp_ns: u64) -> bool {
        lock(&self.pacer).keep(timestamp_ns)
    }

    fn reset_frame_failures(&self) {
        self.consecutive_frame_failures.store(0, Ordering::Release);
    }

    fn note_frame_failure(&self) -> u32 {
        let previous = self.consecutive_frame_failures.try_update(
            Ordering::AcqRel,
            Ordering::Acquire,
            |count| Some(count.saturating_add(1)),
        );
        previous.unwrap_or(u32::MAX).saturating_add(1)
    }

    fn defer_frame_diagnostic(&self, failure: WgcFrameFailure) {
        self.pending_frame_failures.diagnostic.publish(failure);
        self.frame_control_armed.store(true, Ordering::Release);
    }

    fn defer_frame_recovery(&self, failure: WgcFrameFailure) {
        if self.stop_requested.load(Ordering::Acquire) {
            return;
        }
        if self.gpu_rebuild_requested.load(Ordering::Acquire) {
            return;
        }
        self.pending_frame_failures.recovery.publish(failure);
        self.frame_control_armed.store(true, Ordering::Release);
    }

    fn request_device_recovery(&self, failure: &str) {
        assert!(!failure.is_empty());
        if self.stop_requested.load(Ordering::Acquire) {
            return;
        }
        if self.gpu_rebuild_requested.load(Ordering::Acquire) {
            return;
        }
        let decision = lock(&self.device_recovery).observe_failure(failure);
        match decision {
            DeviceRecoveryDecision::Rebuild { attempt, message } => {
                assert!(attempt > 0);
                let queued = self.gpu_rebuild_requested.compare_exchange(
                    false,
                    true,
                    Ordering::AcqRel,
                    Ordering::Acquire,
                );
                assert!(queued.is_ok());
                self.frame_control_armed.store(true, Ordering::Release);
                self.diagnostic(&format!("WGC {message}"));
            }
            DeviceRecoveryDecision::Stop { message } => {
                self.stop_with_outcome(WgcTerminalOutcome::Failed(format!("WGC {message}")));
            }
        }
    }

    fn finish(&self, outcome: WgcTerminalOutcome) {
        match outcome {
            WgcTerminalOutcome::Clean => {
                self.gate
                    .emit(CaptureEventKind::ClosedClean, "WGC capture stopped");
            }
            WgcTerminalOutcome::Closed(message) => {
                self.gate.emit(CaptureEventKind::Closed, message);
            }
            WgcTerminalOutcome::FailedStatic(message) => {
                self.gate.emit(CaptureEventKind::Error, message);
                self.gate.emit(
                    CaptureEventKind::Closed,
                    "WGC capture stopped after a failure",
                );
            }
            WgcTerminalOutcome::Failed(message) => {
                self.gate.emit(CaptureEventKind::Error, &message);
                self.gate.emit(
                    CaptureEventKind::Closed,
                    "WGC capture stopped after a failure",
                );
            }
        }
    }
}

fn target_initial_size(
    target: WgcTarget,
    item: &GraphicsCaptureItem,
) -> Result<(u32, u32), String> {
    if let WgcTarget::Window(raw) = target
        && target::window_minimized(raw)
        && let Some((width, height)) = target::window_restored_size(raw)
        && let Ok(size) = sanitize_size(width, height)
    {
        return Ok(size);
    }
    let size = item
        .Size()
        .map_err(|error| format!("GraphicsCaptureItem.Size failed: {error}"))?;
    sanitize_size(size.Width, size.Height)
}

fn sanitize_size(width: i32, height: i32) -> Result<(u32, u32), String> {
    if width <= 0 || height <= 0 {
        return Err(format!(
            "WGC capture target has non-positive size {width}x{height}"
        ));
    }
    let (width, height) = (width as u32, height as u32);
    if width > WGC_MAX_DIMENSION || height > WGC_MAX_DIMENSION {
        return Err(format!("WGC capture target too large: {width}x{height}"));
    }
    Ok((width, height))
}

fn create_capture_item(target: WgcTarget) -> Result<GraphicsCaptureItem, String> {
    let interop = windows::core::factory::<GraphicsCaptureItem, IGraphicsCaptureItemInterop>()
        .map_err(|error| format!("GraphicsCaptureItem interop factory failed: {error}"))?;
    match target {
        WgcTarget::Monitor(raw) => {
            let monitor = HMONITOR(raw as *mut c_void);
            assert!(!monitor.is_invalid());
            unsafe { interop.CreateForMonitor::<GraphicsCaptureItem>(monitor) }.map_err(|error| {
                format!("IGraphicsCaptureItemInterop.CreateForMonitor failed: {error}")
            })
        }
        WgcTarget::Window(raw) => {
            let window = HWND(raw as *mut c_void);
            assert!(!window.is_invalid());
            unsafe { interop.CreateForWindow::<GraphicsCaptureItem>(window) }.map_err(|error| {
                format!("IGraphicsCaptureItemInterop.CreateForWindow failed: {error}")
            })
        }
    }
}

pub(super) fn target_monitor(target: WgcTarget) -> Result<HMONITOR, String> {
    match target {
        WgcTarget::Monitor(raw) => {
            let monitor = HMONITOR(raw as *mut c_void);
            if monitor.is_invalid() {
                return Err("WGC monitor handle is invalid".to_owned());
            }
            Ok(monitor)
        }
        WgcTarget::Window(raw) => {
            let window = HWND(raw as *mut c_void);
            if window.is_invalid() {
                return Err("WGC window handle is invalid".to_owned());
            }
            let monitor = unsafe { MonitorFromWindow(window, MONITOR_DEFAULTTONEAREST) };
            if monitor.is_invalid() {
                return Err("WGC target window monitor could not be resolved".to_owned());
            }
            Ok(monitor)
        }
    }
}

enum MonitorCaptureFormatLookup {
    NotFound,
    Found(WgcCaptureFormat),
}

fn detect_capture_format(target: WgcTarget) -> Result<WgcCaptureFormat, String> {
    let monitor = target_monitor(target)?;
    let factory = unsafe { CreateDXGIFactory1::<IDXGIFactory1>() }
        .map_err(|error| format!("CreateDXGIFactory1 for WGC HDR detection: {error}"))?;
    for adapter_index in 0..WGC_ADAPTER_LIMIT {
        let adapter = match unsafe { factory.EnumAdapters(adapter_index) } {
            Ok(adapter) => adapter,
            Err(error) if error.code() == DXGI_ERROR_NOT_FOUND => {
                return Err("WGC target monitor was not found on any DXGI adapter".to_owned());
            }
            Err(error) => {
                return Err(format!(
                    "WGC HDR adapter enumeration failed at index {adapter_index}: {error}"
                ));
            }
        };
        if let MonitorCaptureFormatLookup::Found(format) =
            adapter_output_capture_format(&adapter, monitor)?
        {
            return Ok(format);
        }
    }
    Err("WGC HDR adapter enumeration exceeded its bounded limit".to_owned())
}

fn adapter_output_capture_format(
    adapter: &IDXGIAdapter,
    monitor: HMONITOR,
) -> Result<MonitorCaptureFormatLookup, String> {
    for output_index in 0..WGC_OUTPUT_LIMIT {
        let output = match unsafe { adapter.EnumOutputs(output_index) } {
            Ok(output) => output,
            Err(error) if error.code() == DXGI_ERROR_NOT_FOUND => {
                return Ok(MonitorCaptureFormatLookup::NotFound);
            }
            Err(error) => {
                return Err(format!(
                    "WGC HDR output enumeration failed at index {output_index}: {error}"
                ));
            }
        };
        let base_desc = unsafe { output.GetDesc() }
            .map_err(|error| format!("WGC HDR output description failed: {error}"))?;
        if base_desc.Monitor != monitor {
            continue;
        }
        let output6 = output
            .cast::<IDXGIOutput6>()
            .map_err(|error| format!("WGC target output does not expose IDXGIOutput6: {error}"))?;
        let desc = unsafe { output6.GetDesc1() }
            .map_err(|error| format!("WGC target output HDR description failed: {error}"))?;
        if desc.Monitor != monitor {
            return Err(
                "WGC target output monitor identity changed during HDR detection".to_owned(),
            );
        }
        if desc.ColorSpace != DXGI_COLOR_SPACE_RGB_FULL_G2084_NONE_P2020 {
            return Ok(MonitorCaptureFormatLookup::Found(
                WgcCaptureFormat::SdrBgra8,
            ));
        }
        return Ok(MonitorCaptureFormatLookup::Found(
            WgcCaptureFormat::HdrRgba16Float,
        ));
    }
    Err("WGC HDR output enumeration exceeded its bounded limit".to_owned())
}

pub(super) fn run_capture_thread(request: WgcStartRequest, startup: SyncSender<StartupResult>) {
    let started_runtime: OnceLock<Arc<WgcRuntime>> = OnceLock::new();
    let outcome = catch_unwind(AssertUnwindSafe(|| {
        capture_thread(request, startup, &started_runtime);
    }));
    if outcome.is_err()
        && let Some(runtime) = started_runtime.get()
    {
        runtime.request_stop();
        runtime.finish(WgcTerminalOutcome::FailedStatic(
            "the WGC capture thread panicked",
        ));
    }
}

fn capture_thread(
    request: WgcStartRequest,
    startup: SyncSender<StartupResult>,
    started_runtime: &OnceLock<Arc<WgcRuntime>>,
) {
    let apartment = match WinRtApartment::initialize() {
        Ok(apartment) => apartment,
        Err(error) => {
            let _ = startup.send(Err(error));
            return;
        }
    };
    let priority_outcome = PriorityOutcomeProbe::new();
    let mut priority =
        LazyRealtimePriorityGuard::with_probe(PriorityProfile::Video, priority_outcome.clone());
    priority.ensure_acquired();
    let (runtime, capture_item) = match prepare_runtime(request) {
        Ok(prepared) => prepared,
        Err(error) => {
            let _ = startup.send(Err(error));
            drop(apartment);
            return;
        }
    };
    runtime.bind_frame_worker();
    let (mut pipeline, session) = match build_pipeline(&runtime, capture_item) {
        Ok(built) => built,
        Err(error) => {
            let _ = startup.send(Err(error));
            drop(apartment);
            return;
        }
    };
    let (output_format, hardware_scheduling) = {
        let gpu = lock(&runtime.gpu);
        (gpu.output_format(), gpu.hardware_scheduling())
    };
    let started = ScreenCaptureStarted {
        width: runtime.output_width,
        height: runtime.output_height,
        frame_rate: runtime.frame_rate,
        capture_format: runtime.capture_format(),
        output_format,
        hardware_scheduling,
        sdr_white_nits: match runtime.capture_format() {
            WgcCaptureFormat::SdrBgra8 => None,
            WgcCaptureFormat::HdrRgba16Float => Some(lock(&runtime.gpu).sdr_white_nits()),
        },
        session,
    };
    if startup.send(Ok((Arc::clone(&runtime), started))).is_err() {
        runtime.request_stop();
        runtime.close_events();
        if let Err(error) = pipeline.shutdown() {
            eprintln!("fluxer-voice: {error}");
        }
        drop(pipeline);
        drop(apartment);
        return;
    }
    let bound = started_runtime.set(Arc::clone(&runtime));
    assert!(bound.is_ok());
    let priority_report = priority_outcome.snapshot();
    if priority_report != PriorityAcquireOutcome::Acquired {
        runtime.diagnostic(&format!(
            "WGC capture thread MMCSS Capture at high priority: {} via {} (status {:?})",
            priority_report.as_str(),
            priority_outcome.path().as_str(),
            priority_outcome.platform_status()
        ));
    }
    runtime.diagnostic(&format!(
        "WGC capture started ({}x{} at {} fps, {}, encoder input={}, hardware GPU scheduling={}, cursor={}, min-update-interval={}, border={}, borderless consent={})",
        started.width,
        started.height,
        started.frame_rate,
        started.capture_format.as_str(),
        match started.output_format {
            PixelFormat::Nv12 => "nv12",
            PixelFormat::Bgra => "bgra",
        },
        started.hardware_scheduling.as_str(),
        started.session.cursor_capture,
        started.session.min_update_interval,
        started.session.border_required,
        started.session.borderless_consent.as_str(),
    ));
    let mut stall = StallClock::new(&runtime);
    while let PumpExit::ItemClosed = pump_until_stopped(&runtime, &pipeline.frame_pool, &mut stall)
    {
        match follow_recreated_window(&runtime, &mut pipeline) {
            Ok(()) => {}
            Err(WgcTerminalOutcome::Clean) => break,
            Err(outcome) => {
                runtime.stop_with_outcome(outcome);
                break;
            }
        }
    }
    let shutdown = pipeline.shutdown();
    let mut outcome = runtime.take_terminal_outcome();
    if let Err(error) = shutdown {
        outcome = outcome.with_failure(format!("WGC capture shutdown failed: {error}"));
    }
    drop(pipeline);
    drop(priority);
    drop(apartment);
    runtime.finish(outcome);
}

fn prepare_runtime(
    request: WgcStartRequest,
) -> Result<(Arc<WgcRuntime>, GraphicsCaptureItem), String> {
    let WgcStartRequest {
        source_id,
        options,
        requested_width,
        requested_height,
        encoder,
        frame_rate,
        target_frame_interval,
        frame_sink,
        gate,
    } = request;
    if !wgc_supported()? {
        return Err("Windows.Graphics.Capture is not supported on this OS".to_owned());
    }
    if target_frame_interval.is_zero() {
        return Err("the WGC frame interval is zero".to_owned());
    }
    let resolved = target::resolve(&source_id)?;
    let target = resolved.target;
    let (window_identity, start_condition) = match target {
        WgcTarget::Window(raw) => {
            let identity = match target::window_identity(raw) {
                Ok(identity) => Some(identity),
                Err(error) => {
                    gate.emit(
                        CaptureEventKind::Diagnostic,
                        &format!("WGC cannot follow a recreated window: {error}"),
                    );
                    None
                }
            };
            let condition = (resolved.window_state == WindowState::Minimized)
                .then_some(CaptureCondition::WindowMinimized);
            (identity, condition)
        }
        WgcTarget::Monitor(_) => (None, None),
    };
    let capture_item = create_capture_item(target)?;
    let (initial_width, initial_height) = target_initial_size(target, &capture_item)?;
    let (output_width, output_height) = fit_requested_output_size(
        initial_width,
        initial_height,
        requested_width,
        requested_height,
    );
    let capture_format = match detect_capture_format(target) {
        Ok(format) => format,
        Err(error) => {
            gate.emit(
                CaptureEventKind::Diagnostic,
                &format!("WGC HDR detection failed, capturing as SDR: {error}"),
            );
            WgcCaptureFormat::SdrBgra8
        }
    };
    let mut device = WgcDevice::create(target, capture_format)?;
    for warning in device.take_warnings() {
        gate.emit(
            CaptureEventKind::Diagnostic,
            &format!("WGC device: {warning}"),
        );
    }
    let output_format = d3d11_encoder_input(
        device.hardware_scheduling(),
        capture_format == WgcCaptureFormat::HdrRgba16Float,
        encoder,
    );
    let gpu = WgcGpu::new(device, output_format);
    frame_sink
        .prepare_video(&VideoPreparation {
            width: output_width,
            height: output_height,
            format: output_format,
            adapter_luid: gpu.adapter_luid(),
            color: super::nv12_gpu::output_color_metadata(output_format, output_height),
        })
        .map_err(|error| format!("the frame sink refused the WGC output: {error}"))?;
    let runtime = WgcRuntime::new(WgcRuntimeInitialization {
        gate,
        frame_sink,
        target,
        window_identity,
        start_condition,
        options,
        initial_width,
        initial_height,
        output_width,
        output_height,
        frame_rate,
        capture_format,
        gpu,
        target_frame_interval,
    });
    Ok((runtime, capture_item))
}

struct WgcPipeline {
    runtime: Arc<WgcRuntime>,
    frame_pool: Direct3D11CaptureFramePool,
    session: GraphicsCaptureSession,
    capture_item: GraphicsCaptureItem,
    frame_arrived_token: Option<i64>,
    closed_token: Option<i64>,
    session_closed: bool,
    frame_pool_closed: bool,
}

impl WgcPipeline {
    fn shutdown(&mut self) -> Result<(), String> {
        if self.shutdown_complete() {
            return Ok(());
        }
        self.runtime.request_stop();
        self.release()
    }

    fn release(&mut self) -> Result<(), String> {
        if self.shutdown_complete() {
            return Ok(());
        }
        let mut failures = Vec::with_capacity(4);
        if let Some(token) = self.frame_arrived_token {
            match self.frame_pool.RemoveFrameArrived(token) {
                Ok(()) => self.frame_arrived_token = None,
                Err(error) => {
                    failures.push(format!("WGC FrameArrived unsubscribe failed: {error}"))
                }
            }
        }
        if let Some(token) = self.closed_token {
            match self.capture_item.RemoveClosed(token) {
                Ok(()) => self.closed_token = None,
                Err(error) => failures.push(format!("WGC Closed unsubscribe failed: {error}")),
            }
        }
        if !self.session_closed {
            match self.session.Close() {
                Ok(()) => self.session_closed = true,
                Err(error) => failures.push(format!("WGC capture session close failed: {error}")),
            }
        }
        if !self.frame_pool_closed && self.frame_arrived_token.is_none() {
            match self.frame_pool.Close() {
                Ok(()) => self.frame_pool_closed = true,
                Err(error) => failures.push(format!("WGC frame pool close failed: {error}")),
            }
        }
        if failures.is_empty() {
            assert!(self.shutdown_complete());
            return Ok(());
        }
        Err(failures.join("; "))
    }

    fn shutdown_complete(&self) -> bool {
        self.frame_arrived_token.is_none()
            && self.closed_token.is_none()
            && self.session_closed
            && self.frame_pool_closed
    }

    fn startup_error(&mut self, primary: String) -> String {
        match self.shutdown() {
            Ok(()) => primary,
            Err(cleanup) => format!("{primary}; WGC startup cleanup failed: {cleanup}"),
        }
    }
}

impl Drop for WgcPipeline {
    fn drop(&mut self) {
        if let Err(error) = self.shutdown() {
            eprintln!("fluxer-voice: {error}");
        }
    }
}

enum PumpExit {
    Stopped,
    ItemClosed,
}

enum WindowReacquire {
    Found(isize),
    NotFound,
    Stopped,
}

struct StallClock {
    origin: Instant,
    detector: FrameStallDetector,
}

impl StallClock {
    fn new(runtime: &WgcRuntime) -> Self {
        let mut clock = Self {
            origin: Instant::now(),
            detector: FrameStallDetector::new(
                0,
                runtime.frame_arrival_sequence.load(Ordering::Acquire),
            ),
        };
        if let Some(condition) = runtime.start_condition {
            runtime.report_stall(clock.detector.report_at_start(condition));
        }
        clock
    }

    fn observe(&mut self, runtime: &WgcRuntime) {
        let now_us = u64::try_from(self.origin.elapsed().as_micros()).unwrap_or(u64::MAX);
        let sequence = runtime.frame_arrival_sequence.load(Ordering::Acquire);
        if let Some(transition) = self
            .detector
            .observe(now_us, sequence, || runtime.stall_probe())
        {
            runtime.report_stall(transition);
        }
    }
}

fn pump_until_stopped(
    runtime: &Arc<WgcRuntime>,
    frame_pool: &Direct3D11CaptureFramePool,
    stall: &mut StallClock,
) -> PumpExit {
    loop {
        if runtime.stop_requested.load(Ordering::Acquire) {
            return PumpExit::Stopped;
        }
        if runtime.item_closed.swap(false, Ordering::AcqRel) {
            return PumpExit::ItemClosed;
        }
        service_frame_control(runtime, frame_pool);
        if !runtime.frame_control_armed.load(Ordering::Acquire) {
            service_frame_arrivals(runtime, frame_pool);
        }
        stall.observe(runtime);
        if runtime.frame_control_armed.load(Ordering::Acquire) {
            continue;
        }
        std::thread::park_timeout(FRAME_STALL_POLL);
    }
}

fn reacquire_window(runtime: &WgcRuntime, previous: isize) -> WindowReacquire {
    let Some(identity) = runtime.window_identity.as_ref() else {
        return WindowReacquire::NotFound;
    };
    let deadline = Instant::now() + WINDOW_REACQUIRE_WINDOW;
    loop {
        if runtime.stop_requested.load(Ordering::Acquire) {
            return WindowReacquire::Stopped;
        }
        if let Some(raw) = target::find_replacement_window(identity, previous) {
            return WindowReacquire::Found(raw);
        }
        let Some(remaining) = deadline.checked_duration_since(Instant::now()) else {
            return WindowReacquire::NotFound;
        };
        std::thread::park_timeout(remaining.min(WINDOW_REACQUIRE_POLL));
    }
}

fn follow_recreated_window(
    runtime: &Arc<WgcRuntime>,
    pipeline: &mut WgcPipeline,
) -> Result<(), WgcTerminalOutcome> {
    let previous = match runtime.target() {
        WgcTarget::Window(raw) => raw,
        WgcTarget::Monitor(_) => unreachable!("only a window share follows its recreation"),
    };
    let attempt = runtime.window_reacquires.fetch_add(1, Ordering::AcqRel) + 1;
    assert!(attempt <= WINDOW_REACQUIRE_LIMIT);
    if let Err(error) = pipeline.release() {
        return Err(WgcTerminalOutcome::Failed(format!(
            "WGC capture of the closed window did not release: {error}"
        )));
    }
    runtime.frame_drained_sequence.store(
        runtime.frame_arrival_sequence.load(Ordering::Acquire),
        Ordering::Release,
    );
    let replacement = match reacquire_window(runtime, previous) {
        WindowReacquire::Found(raw) => raw,
        WindowReacquire::NotFound => {
            return Err(WgcTerminalOutcome::Closed("WGC capture item was closed"));
        }
        WindowReacquire::Stopped => return Err(WgcTerminalOutcome::Clean),
    };
    let replacement_target = WgcTarget::Window(replacement);
    runtime.replace_target(replacement_target);
    let (next, _) = create_capture_item(replacement_target)
        .and_then(|capture_item| build_pipeline(runtime, capture_item))
        .map_err(|error| {
            WgcTerminalOutcome::Failed(format!(
                "WGC could not capture the recreated window: {error}"
            ))
        })?;
    *pipeline = next;
    runtime.diagnostic(&format!(
        "WGC followed the recreated window {previous:#x} to {replacement:#x} (attempt {attempt}/{WINDOW_REACQUIRE_LIMIT})"
    ));
    Ok(())
}

fn build_pipeline(
    runtime: &Arc<WgcRuntime>,
    capture_item: GraphicsCaptureItem,
) -> Result<(WgcPipeline, SessionOptionsApplied), String> {
    let (initial_width, initial_height) = target_initial_size(runtime.target(), &capture_item)?;
    let winrt_device = lock(&runtime.gpu).winrt_device();
    let pool_size = SizeInt32 {
        Width: initial_width as i32,
        Height: initial_height as i32,
    };
    let creation =
        create_frame_pool_with_fallback(&winrt_device, runtime.capture_format(), pool_size)?;
    if let Some(error) = creation.hdr_failure.as_ref() {
        runtime.diagnostic(&format!(
            "WGC HDR frame pool creation failed, using SDR: {error}"
        ));
    }
    runtime.set_capture_format(creation.capture_format);
    runtime
        .pool_width
        .store(initial_width as i32, Ordering::Release);
    runtime
        .pool_height
        .store(initial_height as i32, Ordering::Release);
    let frame_pool = creation.frame_pool;
    let session = match frame_pool.CreateCaptureSession(&capture_item) {
        Ok(session) => session,
        Err(primary) => {
            let primary =
                format!("Direct3D11CaptureFramePool.CreateCaptureSession failed: {primary}");
            return match frame_pool.Close() {
                Ok(()) => Err(primary),
                Err(cleanup) => Err(format!("{primary}; WGC frame pool close failed: {cleanup}")),
            };
        }
    };
    let mut pipeline = WgcPipeline {
        runtime: Arc::clone(runtime),
        frame_pool,
        session,
        capture_item,
        frame_arrived_token: None,
        closed_token: None,
        session_closed: false,
        frame_pool_closed: false,
    };
    let applied = apply_session_options(runtime, &pipeline.session);
    pipeline.frame_arrived_token = match register_frame_arrived(&pipeline.frame_pool, runtime) {
        Ok(token) => Some(token),
        Err(error) => return Err(pipeline.startup_error(error)),
    };
    pipeline.closed_token = match register_closed(&pipeline.capture_item, runtime) {
        Ok(token) => Some(token),
        Err(error) => return Err(pipeline.startup_error(error)),
    };
    if let Err(error) = pipeline.session.StartCapture() {
        let primary = format!("GraphicsCaptureSession.StartCapture failed: {error}");
        return Err(pipeline.startup_error(primary));
    }
    Ok((pipeline, applied))
}

struct WgcFramePoolCreation {
    frame_pool: Direct3D11CaptureFramePool,
    capture_format: WgcCaptureFormat,
    hdr_failure: Option<String>,
}

fn create_frame_pool_with_fallback(
    winrt_device: &IDirect3DDevice,
    capture_format: WgcCaptureFormat,
    size: SizeInt32,
) -> Result<WgcFramePoolCreation, String> {
    match create_frame_pool(winrt_device, capture_format, size) {
        Ok(frame_pool) => Ok(WgcFramePoolCreation {
            frame_pool,
            capture_format,
            hdr_failure: None,
        }),
        Err(primary) if capture_format == WgcCaptureFormat::HdrRgba16Float => {
            let frame_pool = create_frame_pool(winrt_device, WgcCaptureFormat::SdrBgra8, size)
                .map_err(|fallback| {
                    format!(
                        "WGC HDR frame pool failed ({primary}); SDR fallback failed ({fallback})"
                    )
                })?;
            Ok(WgcFramePoolCreation {
                frame_pool,
                capture_format: WgcCaptureFormat::SdrBgra8,
                hdr_failure: Some(primary),
            })
        }
        Err(error) => Err(error),
    }
}

fn create_frame_pool(
    winrt_device: &IDirect3DDevice,
    capture_format: WgcCaptureFormat,
    size: SizeInt32,
) -> Result<Direct3D11CaptureFramePool, String> {
    Direct3D11CaptureFramePool::CreateFreeThreaded(
        winrt_device,
        capture_format.pixel_format(),
        WGC_FRAME_POOL_BUFFERS,
        size,
    )
    .map_err(|error| format!("Direct3D11CaptureFramePool.CreateFreeThreaded failed: {error}"))
}

fn apply_session_options(
    runtime: &Arc<WgcRuntime>,
    session: &GraphicsCaptureSession,
) -> SessionOptionsApplied {
    let mut applied = SessionOptionsApplied {
        min_update_interval: false,
        cursor_capture: true,
        secondary_windows: false,
        border_required: true,
        borderless_consent: BorderlessConsent::NotRequested,
    };
    if api::min_update_interval_present() {
        let source_interval = screen_source_update_interval(runtime.frame_interval);
        let ticks = source_interval.as_nanos() / u128::from(TIME_SPAN_TICK_NANOS);
        let ticks = i64::try_from(ticks.max(1)).unwrap_or(i64::MAX);
        match session.SetMinUpdateInterval(TimeSpan { Duration: ticks }) {
            Ok(()) => applied.min_update_interval = true,
            Err(error) => {
                runtime.diagnostic(&format!("WGC minimum update interval was refused: {error}"))
            }
        }
    }
    if api::cursor_capture_present() {
        match session.SetIsCursorCaptureEnabled(runtime.options.capture_cursor) {
            Ok(()) => applied.cursor_capture = runtime.options.capture_cursor,
            Err(error) => {
                runtime.diagnostic(&format!("WGC cursor capture option was refused: {error}"))
            }
        }
    }
    if runtime.target().is_window() && api::secondary_windows_present() {
        match session.SetIncludeSecondaryWindows(true) {
            Ok(()) => applied.secondary_windows = true,
            Err(error) => runtime.diagnostic(&format!(
                "WGC secondary window capture was refused: {error}"
            )),
        }
    }
    if !runtime.options.request_borderless {
        return applied;
    }
    applied.borderless_consent = match api::request_borderless_access() {
        Ok(consent) => consent,
        Err(error) => {
            runtime.diagnostic(&format!("WGC borderless consent request failed: {error}"));
            BorderlessConsent::Failed
        }
    };
    if applied.borderless_consent != BorderlessConsent::Allowed || !api::border_control_present() {
        return applied;
    }
    match session.SetIsBorderRequired(false) {
        Ok(()) => applied.border_required = false,
        Err(error) => runtime.diagnostic(&format!("WGC border suppression was refused: {error}")),
    }
    applied
}

fn register_frame_arrived(
    frame_pool: &Direct3D11CaptureFramePool,
    runtime: &Arc<WgcRuntime>,
) -> Result<i64, String> {
    let handler_runtime = Arc::clone(runtime);
    let handler = TypedEventHandler::<Direct3D11CaptureFramePool, IInspectable>::new(
        move |pool: Ref<Direct3D11CaptureFramePool>, _| {
            let result = catch_unwind(AssertUnwindSafe(|| {
                if pool.as_ref().is_none() {
                    handler_runtime.stop_with_outcome(WgcTerminalOutcome::FailedStatic(
                        "WGC FrameArrived callback had no frame pool",
                    ));
                    return;
                }
                on_frame_arrived(&handler_runtime);
            }));
            if result.is_err() {
                handler_runtime.stop_with_outcome(WgcTerminalOutcome::FailedStatic(
                    "WGC FrameArrived callback panicked",
                ));
            }
            Ok(())
        },
    );
    frame_pool.FrameArrived(&handler).map_err(|error| {
        format!("Direct3D11CaptureFramePool.FrameArrived subscribe failed: {error}")
    })
}

fn register_closed(item: &GraphicsCaptureItem, runtime: &Arc<WgcRuntime>) -> Result<i64, String> {
    let handler_runtime = Arc::clone(runtime);
    let handler = TypedEventHandler::<GraphicsCaptureItem, IInspectable>::new(move |_, _| {
        let result = catch_unwind(AssertUnwindSafe(|| handler_runtime.on_item_closed()));
        if result.is_err() {
            handler_runtime.stop_with_outcome(WgcTerminalOutcome::FailedStatic(
                "WGC Closed callback panicked",
            ));
        }
        Ok(())
    });
    item.Closed(&handler)
        .map_err(|error| format!("GraphicsCaptureItem.Closed subscribe failed: {error}"))
}
