// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};
use std::time::{Duration, Instant};

#[cfg(target_os = "macos")]
use cpal::traits::DeviceTrait;

#[cfg(target_os = "macos")]
use crate::audio::io::capture::VoiceProcessingCaptureFormat;
use crate::audio::io::capture::{
    CaptureBuilder, CaptureDuckingStep, CaptureEffectsProbeState, CaptureError, CaptureOsEffects,
    CaptureProcessingMode, CaptureProcessingState, CaptureStream, InputChannels, InputGain,
    MacVoiceProcessingFallbackReason, open_capture,
};
use crate::audio::io::echo_reference::{EchoReference, EchoReferenceFrames, OutputLoopbackStatus};
#[cfg(target_os = "macos")]
use crate::audio::io::enumerate::resolve_device;
use crate::audio::io::enumerate::{
    DeviceDirection, DeviceInfo, default_device_id, list_devices, validate_device_id,
};
#[cfg(target_os = "macos")]
use crate::audio::io::mac_vpio::{
    MacVoiceProcessingDuplex, MacVoiceProcessingError, MacVoiceProcessingRequest,
    MacVoiceProcessingTopologyRequest, resolve_topology,
};
#[cfg(any(target_os = "windows", target_os = "linux"))]
use crate::audio::io::output_loopback::{
    OutputLoopback, OutputLoopbackDesired, OutputLoopbackRequest, OutputLoopbackTarget,
};
#[cfg(target_os = "macos")]
use crate::audio::io::playout::VoiceProcessingPlayoutFormat;
use crate::audio::io::playout::{
    PlayoutBuilder, PlayoutDeviceReplacementError, PlayoutError, PlayoutStream, open_playout,
};
use crate::audio::io::playout_pull::RemotePlayout;
use crate::audio::io::render_identity::SPLIT_SUPPORTED;
use crate::audio::io::ring::{
    CaptureRingConsumer, RENDER_REF_RING_CAP_SAMPLES, RenderRefConsumer, RenderRefProducer,
    RenderRefRing,
};
use crate::audio::io::streams_output::{StreamsOutput, StreamsOutputChoice, StreamsOutputContext};
use crate::audio::mix::MasterGain;
use crate::rt::{AudioCallbackPriorityRequest, PriorityAcquireOutcome, PriorityPath};
use parking_lot::Mutex;

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct PlayoutDevice {
    pub underrun_micros: u64,
    pub period_micros: u64,
    pub output_latency_micros: u64,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum CaptureBackend {
    #[default]
    Software,
    AppleVoiceProcessing,
}

impl CaptureBackend {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Software => "software",
            Self::AppleVoiceProcessing => "apple_vpio",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct VoiceProcessingFallback {
    pub reason: MacVoiceProcessingFallbackReason,
    pub code: Option<i32>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum EchoCanceller {
    AppleVoiceProcessing,
    Sonora(Option<VoiceProcessingFallback>),
    Off,
}

impl Default for EchoCanceller {
    fn default() -> Self {
        Self::Sonora(None)
    }
}

impl EchoCanceller {
    pub const fn core_aec_enabled(self) -> bool {
        matches!(self, Self::Sonora(_))
    }

    pub fn diagnostics(self) -> String {
        match self {
            Self::AppleVoiceProcessing => "aec: apple_vpio".to_owned(),
            Self::Sonora(None) => "aec: sonora".to_owned(),
            Self::Sonora(Some(VoiceProcessingFallback { reason, code: None })) => {
                format!("aec: sonora (vpio: {})", reason.as_str().replace('_', " "))
            }
            Self::Sonora(Some(VoiceProcessingFallback {
                reason,
                code: Some(code),
            })) => format!(
                "aec: sonora (vpio: {} {code})",
                reason.as_str().replace('_', " ")
            ),
            Self::Off => "aec: off".to_owned(),
        }
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
#[repr(u8)]
pub enum PowerThrottlingOutcome {
    #[cfg_attr(not(target_os = "windows"), default)]
    NotApplicable = 0,
    #[cfg_attr(target_os = "windows", default)]
    NotAttempted = 1,
    Disabled = 2,
    PlatformDenied = 3,
    Unsupported = 4,
}

impl PowerThrottlingOutcome {
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::NotApplicable => "not_applicable",
            Self::NotAttempted => "not_attempted",
            Self::Disabled => "disabled",
            Self::PlatformDenied => "platform_denied",
            Self::Unsupported => "unsupported",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum AudioIoError {
    Capture(CaptureError),
    Playout(PlayoutError),
    DuplexStartRollback {
        playout: PlayoutError,
        capture: CaptureError,
    },
    CaptureReplacementRollback {
        replacement: CaptureError,
        previous: CaptureError,
    },
    PlayoutReplacementRollback {
        replacement: PlayoutError,
        rollback: PlayoutError,
    },
    CaptureNotRunning,
    PlayoutNotRunning,
    SenderLimitReached,
    SenderChannelMismatch {
        sender_id: u64,
        configured_channels: u8,
        received_channels: u8,
    },
    EchoReferenceInit,
    LifecycleThreadSpawn,
    LifecycleOwnershipStranded,
    LifecycleWorkerCapacity,
    LifecycleWorkerPanicked,
    LifecycleWorkerQuarantined,
    LifecycleUnavailable,
    LifecycleCommandQueueFull,
    LifecycleCommandTimedOut,
    PumpAlreadyActive,
    PumpHandoffTimedOut,
    PumpCommandQueueFull,
    LocalPlayoutQueueFull,
    VoiceProcessingStageRequired,
}

impl core::fmt::Display for AudioIoError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            AudioIoError::Capture(e) => write!(f, "{e}"),
            AudioIoError::Playout(e) => write!(f, "{e}"),
            AudioIoError::DuplexStartRollback { playout, capture } => {
                write!(
                    f,
                    "{playout}; capture rollback after playout start failure failed: {capture}"
                )
            }
            AudioIoError::CaptureReplacementRollback {
                replacement,
                previous,
            } => write!(
                f,
                "{replacement}; previous capture restart after replacement failure failed: {previous}"
            ),
            AudioIoError::PlayoutReplacementRollback {
                replacement,
                rollback,
            } => write!(
                f,
                "{replacement}; playout device replacement rollback failed: {rollback}"
            ),
            AudioIoError::CaptureNotRunning => write!(f, "capture is not running"),
            AudioIoError::PlayoutNotRunning => write!(f, "playout is not running"),
            AudioIoError::SenderLimitReached => write!(f, "playout sender limit reached"),
            AudioIoError::SenderChannelMismatch {
                sender_id,
                configured_channels,
                received_channels,
            } => write!(
                f,
                "playout sender {sender_id} is configured for {configured_channels} channels but received {received_channels}"
            ),
            AudioIoError::EchoReferenceInit => {
                write!(f, "echo reference ring initialization failed")
            }
            AudioIoError::LifecycleThreadSpawn => {
                write!(f, "audio device lifecycle thread failed to start")
            }
            AudioIoError::LifecycleOwnershipStranded => {
                write!(f, "audio device ownership was not returned during shutdown")
            }
            AudioIoError::LifecycleWorkerCapacity => {
                write!(f, "audio device lifecycle worker capacity is exhausted")
            }
            AudioIoError::LifecycleWorkerPanicked => {
                write!(f, "audio device lifecycle worker panicked")
            }
            AudioIoError::LifecycleWorkerQuarantined => {
                write!(f, "audio device lifecycle worker quarantine is active")
            }
            AudioIoError::LifecycleUnavailable => {
                write!(f, "audio device lifecycle thread is unavailable")
            }
            AudioIoError::LifecycleCommandQueueFull => {
                write!(f, "audio device lifecycle command queue is full")
            }
            AudioIoError::LifecycleCommandTimedOut => {
                write!(f, "audio device lifecycle command timed out")
            }
            AudioIoError::PumpAlreadyActive => write!(f, "audio pump is already active"),
            AudioIoError::PumpHandoffTimedOut => write!(f, "audio pump handoff timed out"),
            AudioIoError::PumpCommandQueueFull => {
                write!(f, "audio pump command queue is full")
            }
            AudioIoError::LocalPlayoutQueueFull => {
                write!(f, "local playout queue is full")
            }
            AudioIoError::VoiceProcessingStageRequired => {
                write!(
                    f,
                    "voice processing must be prepared before the transport changes"
                )
            }
        }
    }
}

impl std::error::Error for AudioIoError {}

impl From<CaptureError> for AudioIoError {
    fn from(value: CaptureError) -> Self {
        AudioIoError::Capture(value)
    }
}

impl From<PlayoutError> for AudioIoError {
    fn from(value: PlayoutError) -> Self {
        AudioIoError::Playout(value)
    }
}

impl From<PlayoutDeviceReplacementError> for AudioIoError {
    fn from(value: PlayoutDeviceReplacementError) -> Self {
        match value {
            PlayoutDeviceReplacementError::Replacement(error) => AudioIoError::Playout(error),
            PlayoutDeviceReplacementError::Rollback {
                replacement,
                rollback,
            } => AudioIoError::PlayoutReplacementRollback {
                replacement,
                rollback,
            },
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct AudioIoCounters {
    pub lifecycle_power_throttling_outcome: PowerThrottlingOutcome,
    pub capture_dropped_samples: u64,
    pub capture_callbacks: u64,
    pub capture_callback_frames: u32,
    pub capture_device_rate_hz: u32,
    pub capture_device_channels: u16,
    pub capture_buffer_frames_min: Option<u32>,
    pub capture_buffer_frames_max: Option<u32>,
    pub capture_downmix_active_channels: u32,
    pub capture_downmix_normalise_q12: u32,
    pub capture_priority_outcome: PriorityAcquireOutcome,
    pub capture_priority_path: PriorityPath,
    pub capture_processing_mode: CaptureProcessingMode,
    pub capture_os_effects_requested: bool,
    pub capture_raw_processing_supported: Option<bool>,
    pub capture_effects_probe: CaptureEffectsProbeState,
    pub capture_effects_probe_error_code: Option<i32>,
    pub capture_ducking_other_streams: CaptureDuckingStep,
    pub capture_ducking_session: CaptureDuckingStep,
    pub capture_ducking_error_code: Option<i32>,
    pub capture_os_acoustic_echo_cancellation: bool,
    pub capture_os_noise_suppression: bool,
    pub capture_os_automatic_gain_control: bool,
    pub capture_os_deep_noise_suppression: bool,
    pub capture_os_aec_overlap: bool,
    pub capture_backend: CaptureBackend,
    pub echo_canceller: EchoCanceller,
    pub echo_reference_enabled: bool,
    pub echo_reference_dropped_samples: u64,
    pub playout_underrun_samples: u64,
    pub playout_render_ref_dropped_samples: u64,
    pub playout_local_dropped_samples: u64,
    pub playout_callbacks: u64,
    pub playout_callback_frames: u32,
    pub playout_device_rate_hz: u32,
    pub playout_device_channels: u16,
    pub playout_buffer_frames_min: Option<u32>,
    pub playout_buffer_frames_max: Option<u32>,
    pub playout_callback_priority_outcome: PriorityAcquireOutcome,
    pub playout_callback_priority_path: PriorityPath,
    pub output_loopback: OutputLoopbackStatus,
    pub output_loopback_error_code: Option<i32>,
    pub output_loopback_underrun_samples: u64,
    pub output_loopback_discarded_samples: u64,
    pub output_loopback_inserted_samples: u64,
    pub output_loopback_dropped_samples: u64,
    pub output_loopback_slack_samples: u64,
    pub streams_output_open: bool,
    pub streams_output_open_failures: u64,
    pub streams_output_fallback_blocks: u64,
    pub streams_output_session_naming: CaptureDuckingStep,
    pub playout_session_naming: CaptureDuckingStep,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct StreamsCounters {
    open: bool,
    open_failures: u64,
    fallback_blocks: u64,
    session_naming: CaptureDuckingStep,
    playout_session_naming: CaptureDuckingStep,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
struct CaptureCounters {
    dropped_samples: u64,
    callbacks: u64,
    callback_frames: u32,
    device_rate_hz: u32,
    device_channels: u16,
    buffer_frames_min: Option<u32>,
    buffer_frames_max: Option<u32>,
    downmix_active_channels: u32,
    downmix_normalise_q12: u32,
    priority_outcome: PriorityAcquireOutcome,
    priority_path: PriorityPath,
    processing_state: CaptureProcessingState,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
struct PlayoutCounters {
    underrun_samples: u64,
    render_ref_dropped_samples: u64,
    local_dropped_samples: u64,
    callbacks: u64,
    callback_frames: u32,
    device_rate_hz: u32,
    device_channels: u16,
    buffer_frames_min: Option<u32>,
    buffer_frames_max: Option<u32>,
    callback_priority_outcome: PriorityAcquireOutcome,
    callback_priority_path: PriorityPath,
}

pub struct LocalPlayoutFrame<'a> {
    pub channels: u8,
    pub samples: &'a [i16],
}

pub const CAPTURE_STALL_TIMEOUT: Duration = Duration::from_secs(1);
pub const CAPTURE_FIRST_CALLBACK_TIMEOUT: Duration = Duration::from_secs(5);

const _: () =
    assert!(CAPTURE_STALL_TIMEOUT.as_millis() < CAPTURE_FIRST_CALLBACK_TIMEOUT.as_millis());

#[cfg(target_os = "macos")]
const VOICE_PROCESSING_RESTARTS_MAX: usize = 3;
#[cfg(target_os = "macos")]
const VOICE_PROCESSING_RESTART_WINDOW: Duration = Duration::from_secs(10);

#[cfg(target_os = "macos")]
#[derive(Debug, Clone, Copy, Default)]
struct VoiceProcessingRestarts {
    recent: [Option<Instant>; VOICE_PROCESSING_RESTARTS_MAX],
    next: usize,
}

#[cfg(target_os = "macos")]
impl VoiceProcessingRestarts {
    fn exhausted(&self, now: Instant) -> bool {
        self.recent.iter().all(|restart| {
            restart.is_some_and(|at| {
                now.saturating_duration_since(at) < VOICE_PROCESSING_RESTART_WINDOW
            })
        })
    }

    fn record(&mut self, now: Instant) {
        self.recent[self.next] = Some(now);
        self.next = (self.next + 1) % VOICE_PROCESSING_RESTARTS_MAX;
    }
}

#[derive(Debug, Clone, Copy, Default)]
struct CaptureStallWatch {
    callbacks: u64,
    since: Option<Instant>,
}

pub struct CaptureSession {
    stream: CaptureStream,
    consumer: CaptureRingConsumer,
    stall: CaptureStallWatch,
}

impl CaptureSession {
    fn new(stream: CaptureStream, consumer: CaptureRingConsumer) -> Self {
        Self {
            stream,
            consumer,
            stall: CaptureStallWatch::default(),
        }
    }

    fn watch_stall(&mut self, now: Instant) -> bool {
        if self.stream.device_lost() {
            return false;
        }
        let callbacks = self.stream.callbacks();
        let since = match self.stall.since {
            Some(since) if self.stall.callbacks == callbacks => since,
            _ => {
                self.stall = CaptureStallWatch {
                    callbacks,
                    since: Some(now),
                };
                return false;
            }
        };
        let limit = if callbacks == 0 {
            CAPTURE_FIRST_CALLBACK_TIMEOUT
        } else {
            CAPTURE_STALL_TIMEOUT
        };
        if now.saturating_duration_since(since) < limit {
            return false;
        }
        self.stream.mark_device_lost();
        assert!(self.stream.device_lost());
        true
    }

    pub fn drain_frame_at(&mut self, out: &mut [i16]) -> Option<u64> {
        self.consumer.drain_frame_at(out)
    }

    pub fn dropped_samples(&self) -> u64 {
        self.stream
            .dropped_samples()
            .saturating_add(self.consumer.latency_dropped_samples())
    }

    pub fn drained_samples(&self) -> u64 {
        self.consumer.drained_samples()
    }
}

enum AudioTransportState {
    Stopped,
    CaptureOnly {
        capture: CaptureSession,
        echo: Arc<EchoReference>,
    },
    PlayoutOnly {
        playout: Box<PlayoutStream>,
        retained_echo: Option<Arc<EchoReference>>,
    },
    SoftwareDuplex {
        capture: CaptureSession,
        playout: Box<PlayoutStream>,
        echo: Arc<EchoReference>,
    },
    #[cfg(target_os = "macos")]
    VoiceProcessingDuplex {
        _duplex: MacVoiceProcessingDuplex,
        capture: CaptureSession,
        playout: Box<PlayoutStream>,
    },
}

impl AudioTransportState {
    fn capture(&self) -> Option<&CaptureSession> {
        match self {
            Self::CaptureOnly { capture, .. } | Self::SoftwareDuplex { capture, .. } => {
                Some(capture)
            }
            #[cfg(target_os = "macos")]
            Self::VoiceProcessingDuplex { capture, .. } => Some(capture),
            Self::Stopped | Self::PlayoutOnly { .. } => None,
        }
    }

    fn capture_mut(&mut self) -> Option<&mut CaptureSession> {
        match self {
            Self::CaptureOnly { capture, .. } | Self::SoftwareDuplex { capture, .. } => {
                Some(capture)
            }
            #[cfg(target_os = "macos")]
            Self::VoiceProcessingDuplex { capture, .. } => Some(capture),
            Self::Stopped | Self::PlayoutOnly { .. } => None,
        }
    }

    fn playout(&self) -> Option<&PlayoutStream> {
        match self {
            Self::PlayoutOnly { playout, .. } | Self::SoftwareDuplex { playout, .. } => {
                Some(playout.as_ref())
            }
            #[cfg(target_os = "macos")]
            Self::VoiceProcessingDuplex { playout, .. } => Some(playout.as_ref()),
            Self::Stopped | Self::CaptureOnly { .. } => None,
        }
    }

    fn playout_mut(&mut self) -> Option<&mut PlayoutStream> {
        match self {
            Self::PlayoutOnly { playout, .. } | Self::SoftwareDuplex { playout, .. } => {
                Some(playout.as_mut())
            }
            #[cfg(target_os = "macos")]
            Self::VoiceProcessingDuplex { playout, .. } => Some(playout.as_mut()),
            Self::Stopped | Self::CaptureOnly { .. } => None,
        }
    }

    fn echo(&self) -> Option<&Arc<EchoReference>> {
        match self {
            Self::CaptureOnly { echo, .. } | Self::SoftwareDuplex { echo, .. } => Some(echo),
            Self::Stopped | Self::PlayoutOnly { .. } => None,
            #[cfg(target_os = "macos")]
            Self::VoiceProcessingDuplex { .. } => None,
        }
    }

    fn voice_processing_active(&self) -> bool {
        #[cfg(target_os = "macos")]
        {
            matches!(self, Self::VoiceProcessingDuplex { .. })
        }
        #[cfg(not(target_os = "macos"))]
        {
            false
        }
    }

    fn drain_capture_frame_at(
        &mut self,
        out: &mut [i16],
        references: &mut EchoReferenceFrames,
    ) -> Option<Option<u64>> {
        let (capture, echo) = match self {
            Self::CaptureOnly { capture, echo } | Self::SoftwareDuplex { capture, echo, .. } => {
                (capture, echo)
            }
            #[cfg(target_os = "macos")]
            Self::VoiceProcessingDuplex { capture, .. } => {
                for reference in references.iter_mut() {
                    reference.clear();
                }
                return Some(capture.drain_frame_at(out));
            }
            Self::Stopped | Self::PlayoutOnly { .. } => return None,
        };
        let Some(pts_us) = capture.drain_frame_at(out) else {
            return Some(None);
        };
        for reference in references.iter_mut() {
            echo.fill(reference);
        }
        Some(Some(pts_us))
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct TransportRequest {
    capture_enabled: bool,
    playout_enabled: bool,
    capture_channels: u8,
    input_device_id: Option<String>,
    output_device_id: Option<String>,
}

#[cfg(target_os = "macos")]
fn voice_processing_eligible(request: &TransportRequest, echo_reference_enabled: bool) -> bool {
    request.capture_enabled
        && request.playout_enabled
        && echo_reference_enabled
        && request.capture_channels == crate::audio::mix::SOURCE_CHANNELS_MONO
}

#[cfg(target_os = "macos")]
struct ReleasedTransport {
    request: TransportRequest,
    voice_processing: bool,
    fallback: Option<VoiceProcessingFallback>,
}

#[cfg(target_os = "macos")]
#[derive(Clone)]
struct VoiceProcessingHandles {
    muted: Arc<AtomicBool>,
    remote: Arc<RemotePlayout>,
    input_gain: Arc<InputGain>,
    capture_callback_priority_request: AudioCallbackPriorityRequest,
    playout_callback_priority_request: AudioCallbackPriorityRequest,
}

#[cfg(target_os = "macos")]
pub(crate) struct VoiceProcessingStageRequest {
    request: TransportRequest,
    auto_gain_enabled: bool,
    handles: VoiceProcessingHandles,
}

#[cfg(target_os = "macos")]
impl VoiceProcessingStageRequest {
    pub(crate) fn prepare(self) -> StagedVoiceProcessing {
        let prepared = prepare_voice_processing(&self);
        StagedVoiceProcessing {
            request: self.request,
            auto_gain_enabled: self.auto_gain_enabled,
            prepared,
        }
    }
}

#[cfg(target_os = "macos")]
struct PreparedVoiceProcessing {
    duplex: MacVoiceProcessingDuplex,
    capture: CaptureSession,
    playout: Box<PlayoutStream>,
}

#[cfg(target_os = "macos")]
pub(crate) struct StagedVoiceProcessing {
    request: TransportRequest,
    auto_gain_enabled: bool,
    prepared: Result<PreparedVoiceProcessing, MacVoiceProcessingError>,
}

#[cfg(target_os = "macos")]
enum VoiceProcessingStage {
    Idle,
    Requested(VoiceProcessingStageRequest),
    Offered(Option<Box<StagedVoiceProcessing>>),
}

#[cfg(target_os = "macos")]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum VoiceProcessingStageStep {
    UseOffered,
    RequestStage,
    PrepareInline,
}

#[cfg(target_os = "macos")]
fn voice_processing_stage_step(
    staging_enabled: bool,
    offered: Option<bool>,
    transport_running: bool,
) -> VoiceProcessingStageStep {
    match offered {
        Some(true) => VoiceProcessingStageStep::UseOffered,
        Some(false) => VoiceProcessingStageStep::PrepareInline,
        None if staging_enabled && transport_running => VoiceProcessingStageStep::RequestStage,
        None => VoiceProcessingStageStep::PrepareInline,
    }
}

fn capture_os_effects_reopen_capture(capturing: bool) -> bool {
    cfg!(target_os = "windows") && capturing
}

fn capture_processing_rebuilds_transport(
    voice_processing_selection_changed: bool,
    voice_processing_active: bool,
    auto_gain_changed: bool,
) -> bool {
    voice_processing_selection_changed || (voice_processing_active && auto_gain_changed)
}

#[cfg(target_os = "macos")]
fn releases_device_before_rebuild(
    voice_processing_active: bool,
    voice_processing_wanted: bool,
) -> bool {
    voice_processing_active || voice_processing_wanted
}

#[cfg(target_os = "macos")]
fn rebuilds_transport_on_device_change(
    voice_processing_active: bool,
    request: &TransportRequest,
    echo_reference_enabled: bool,
    voice_processing_blocked: bool,
) -> bool {
    voice_processing_active
        || (!voice_processing_blocked && voice_processing_eligible(request, echo_reference_enabled))
}

pub struct VoiceAudioIo {
    muted: Arc<AtomicBool>,
    deafened: Arc<AtomicBool>,
    master_gain: Arc<MasterGain>,
    input_gain: Arc<InputGain>,
    input_device_id: Option<String>,
    input_channels: InputChannels,
    output_device_id: Option<String>,
    capture_channels: u8,
    echo_reference_enabled: bool,
    auto_gain_enabled: bool,
    capture_os_effects: bool,
    #[cfg(target_os = "macos")]
    voice_processing_block: Option<VoiceProcessingFallback>,
    #[cfg(target_os = "macos")]
    voice_processing_restarts: VoiceProcessingRestarts,
    #[cfg(target_os = "macos")]
    voice_processing_staging: bool,
    #[cfg(target_os = "macos")]
    voice_processing_stage: VoiceProcessingStage,
    capture_callback_priority_request: AudioCallbackPriorityRequest,
    playout_callback_priority_request: AudioCallbackPriorityRequest,
    #[cfg(any(target_os = "windows", target_os = "linux"))]
    output_loopback: OutputLoopback,
    #[cfg(any(target_os = "windows", target_os = "linux"))]
    output_device_generation: u64,
    transport: AudioTransportState,
    remote: Arc<RemotePlayout>,
    streams_remote: Option<Arc<RemotePlayout>>,
    streams: Option<Arc<Mutex<StreamsOutput>>>,
    built_default_input_id: Option<String>,
    built_default_output_id: Option<String>,
}

impl VoiceAudioIo {
    pub fn new() -> Self {
        #[cfg(feature = "virtual-audio")]
        let virtual_audio = crate::audio::io::virtual_audio::is_active();
        #[cfg(not(feature = "virtual-audio"))]
        let virtual_audio = false;
        Self::with_streams_output(SPLIT_SUPPORTED && !virtual_audio)
    }

    pub fn with_streams_output(split: bool) -> Self {
        let deafened = Arc::new(AtomicBool::new(false));
        let master_gain = MasterGain::unity();
        let remote = RemotePlayout::new(Arc::clone(&deafened), Arc::clone(&master_gain));
        let playout_callback_priority_request = AudioCallbackPriorityRequest::new();
        let streams_remote =
            split.then(|| RemotePlayout::new(Arc::clone(&deafened), Arc::clone(&master_gain)));
        let streams = streams_remote.as_ref().map(|streams_remote| {
            Arc::new(Mutex::new(StreamsOutput::new(
                Arc::clone(streams_remote),
                Arc::clone(&remote),
                playout_callback_priority_request.clone(),
            )))
        });
        Self {
            muted: Arc::new(AtomicBool::new(false)),
            remote,
            streams_remote,
            streams,
            deafened,
            master_gain,
            input_gain: InputGain::unity(),
            input_device_id: None,
            input_channels: InputChannels::default(),
            output_device_id: None,
            built_default_input_id: None,
            built_default_output_id: None,
            capture_channels: crate::audio::mix::SOURCE_CHANNELS_MONO,
            echo_reference_enabled: true,
            auto_gain_enabled: true,
            capture_os_effects: false,
            #[cfg(target_os = "macos")]
            voice_processing_block: None,
            #[cfg(target_os = "macos")]
            voice_processing_restarts: VoiceProcessingRestarts::default(),
            #[cfg(target_os = "macos")]
            voice_processing_staging: false,
            #[cfg(target_os = "macos")]
            voice_processing_stage: VoiceProcessingStage::Idle,
            capture_callback_priority_request: AudioCallbackPriorityRequest::new(),
            playout_callback_priority_request,
            #[cfg(any(target_os = "windows", target_os = "linux"))]
            output_loopback: OutputLoopback::new(),
            #[cfg(any(target_os = "windows", target_os = "linux"))]
            output_device_generation: 0,
            transport: AudioTransportState::Stopped,
        }
    }

    pub(crate) fn for_lifecycle() -> Self {
        #[cfg(target_os = "macos")]
        {
            Self {
                voice_processing_staging: true,
                ..Self::new()
            }
        }
        #[cfg(not(target_os = "macos"))]
        {
            Self::new()
        }
    }

    pub fn list_input_devices() -> Result<Vec<DeviceInfo>, AudioIoError> {
        list_devices(DeviceDirection::Input)
            .map_err(|e| AudioIoError::Capture(CaptureError::Device(e)))
    }

    pub fn list_output_devices() -> Result<Vec<DeviceInfo>, AudioIoError> {
        list_devices(DeviceDirection::Output)
            .map_err(|e| AudioIoError::Playout(PlayoutError::Device(e)))
    }

    pub(crate) fn muted_handle(&self) -> Arc<AtomicBool> {
        Arc::clone(&self.muted)
    }

    pub(crate) fn deafened_handle(&self) -> Arc<AtomicBool> {
        Arc::clone(&self.deafened)
    }

    pub(crate) fn master_gain_handle(&self) -> Arc<MasterGain> {
        Arc::clone(&self.master_gain)
    }

    pub(crate) fn input_gain_handle(&self) -> Arc<InputGain> {
        Arc::clone(&self.input_gain)
    }

    pub(crate) fn capture_callback_priority_request(&self) -> AudioCallbackPriorityRequest {
        self.capture_callback_priority_request.clone()
    }

    pub(crate) fn playout_callback_priority_request(&self) -> AudioCallbackPriorityRequest {
        self.playout_callback_priority_request.clone()
    }

    pub fn set_input_device(
        &mut self,
        device_id: Option<String>,
        input_channels: InputChannels,
    ) -> Result<(), AudioIoError> {
        if let Some(device_id) = device_id.as_deref() {
            assert!(validate_device_id(device_id).is_ok());
        }
        if self.input_device_id == device_id && self.input_channels == input_channels {
            return Ok(());
        }
        let previous_channels = core::mem::replace(&mut self.input_channels, input_channels);
        if self.is_capturing() {
            let mut request = self.current_transport_request();
            request.input_device_id = device_id.clone();
            let reopened = if self.device_change_rebuilds_transport(&request) {
                self.replace_transport(request)
            } else {
                self.replace_software_capture(device_id.as_deref())
            };
            if let Err(error) = reopened {
                self.input_channels = previous_channels;
                return Err(error);
            }
        }
        self.input_device_id = device_id;
        Ok(())
    }

    pub fn input_channels(&self) -> InputChannels {
        self.input_channels
    }

    pub fn set_output_device(&mut self, device_id: Option<String>) -> Result<(), AudioIoError> {
        if let Some(device_id) = device_id.as_deref() {
            assert!(validate_device_id(device_id).is_ok());
        }
        if self.output_device_id == device_id {
            return Ok(());
        }
        if self.is_playing() {
            let mut request = self.current_transport_request();
            request.output_device_id = device_id.clone();
            if self.device_change_rebuilds_transport(&request) {
                self.replace_transport(request)?;
            } else {
                self.replace_software_playout(device_id.as_deref())?;
            }
        }
        self.output_device_id = device_id;
        Ok(())
    }

    pub fn recover_lost_devices(&mut self) -> Result<(), AudioIoError> {
        let capture_lost = self
            .transport
            .capture()
            .as_ref()
            .is_some_and(|capture| capture.stream.device_lost());
        let playout_lost = self
            .transport
            .playout()
            .as_ref()
            .is_some_and(|playout| playout.device_adapter_lost());
        let input_default_changed = self.following_default_input_changed();
        let output_default_changed = self.following_default_output_changed();
        let replace_capture = capture_lost || input_default_changed;
        let replace_playout = playout_lost || output_default_changed;
        if !replace_capture && !replace_playout {
            return Ok(());
        }
        let coupled = self.device_change_rebuilds_transport(&self.current_transport_request());
        if replace_capture && !replace_playout && !coupled {
            let input_device_id = self.input_device_id.clone();
            return self.replace_software_capture(input_device_id.as_deref());
        }
        if replace_playout && !replace_capture && !coupled {
            let output_device_id = self.output_device_id.clone();
            return self.replace_software_playout(output_device_id.as_deref());
        }
        #[cfg(target_os = "macos")]
        {
            let restarting =
                (capture_lost || playout_lost) && self.transport.voice_processing_active();
            if restarting && self.voice_processing_restarts.exhausted(Instant::now()) {
                self.voice_processing_block = Some(VoiceProcessingFallback {
                    reason: MacVoiceProcessingFallbackReason::DeviceRestarts,
                    code: None,
                });
            }
            let replaced = self.replace_transport(self.current_transport_request());
            if replaced.is_ok() && restarting && self.transport.voice_processing_active() {
                self.voice_processing_restarts.record(Instant::now());
            }
            replaced
        }
        #[cfg(not(target_os = "macos"))]
        self.replace_transport(self.current_transport_request())
    }

    pub fn watch_capture_stall(&mut self, now: Instant) -> bool {
        self.transport
            .capture_mut()
            .is_some_and(|capture| capture.watch_stall(now))
    }

    pub(crate) fn has_lost_device(&self) -> bool {
        let capture_lost = self
            .transport
            .capture()
            .is_some_and(|capture| capture.stream.device_lost());
        let playout_lost = self
            .transport
            .playout()
            .is_some_and(PlayoutStream::device_adapter_lost);
        capture_lost || playout_lost
    }

    pub(crate) fn built_default_input_id(&self) -> Option<&str> {
        self.built_default_input_id.as_deref()
    }

    pub(crate) fn built_default_output_id(&self) -> Option<&str> {
        self.built_default_output_id.as_deref()
    }

    fn following_default_input_changed(&self) -> bool {
        if !self.is_capturing() {
            return false;
        }
        if self.input_device_id.is_some() {
            return false;
        }
        self.built_default_input_id != default_device_id(DeviceDirection::Input)
    }

    fn following_default_output_changed(&self) -> bool {
        if !self.is_playing() {
            return false;
        }
        if self.output_device_id.is_some() {
            return false;
        }
        self.built_default_output_id != default_device_id(DeviceDirection::Output)
    }

    pub fn input_device_id(&self) -> Option<&str> {
        self.input_device_id.as_deref()
    }

    pub fn output_device_id(&self) -> Option<&str> {
        self.output_device_id.as_deref()
    }

    pub fn capture_backend(&self) -> CaptureBackend {
        if self.transport.voice_processing_active() {
            return CaptureBackend::AppleVoiceProcessing;
        }
        CaptureBackend::Software
    }

    pub fn echo_canceller(&self) -> EchoCanceller {
        if !self.echo_reference_enabled {
            return EchoCanceller::Off;
        }
        if self.transport.voice_processing_active() {
            return EchoCanceller::AppleVoiceProcessing;
        }
        let state = self.capture_processing_state();
        EchoCanceller::Sonora(state.voice_processing_fallback.map(|reason| {
            VoiceProcessingFallback {
                reason,
                code: state.voice_processing_fallback_code,
            }
        }))
    }

    pub fn set_capture_processing(
        &mut self,
        echo_reference_enabled: bool,
        auto_gain_enabled: bool,
    ) -> Result<(), AudioIoError> {
        let previous = (self.echo_reference_enabled, self.auto_gain_enabled);
        if previous == (echo_reference_enabled, auto_gain_enabled) {
            return Ok(());
        }
        self.echo_reference_enabled = echo_reference_enabled;
        self.auto_gain_enabled = auto_gain_enabled;
        let rebuilds = capture_processing_rebuilds_transport(
            self.voice_processing_selection_changed(),
            self.transport.voice_processing_active(),
            previous.1 != auto_gain_enabled,
        );
        if !rebuilds {
            self.keep_voice_processing_block();
            return Ok(());
        }
        let request = self.current_transport_request();
        if let Err(error) = self.replace_transport(request) {
            (self.echo_reference_enabled, self.auto_gain_enabled) = previous;
            return Err(error);
        }
        Ok(())
    }

    pub fn auto_gain_enabled(&self) -> bool {
        self.auto_gain_enabled
    }

    pub fn capture_os_effects(&self) -> bool {
        self.capture_os_effects
    }

    pub fn set_capture_os_effects(&mut self, enabled: bool) -> Result<(), AudioIoError> {
        if self.capture_os_effects == enabled {
            return Ok(());
        }
        let previous = self.capture_os_effects;
        self.capture_os_effects = enabled;
        if !capture_os_effects_reopen_capture(self.is_capturing()) {
            return Ok(());
        }
        let request = self.current_transport_request();
        let reopened = if self.device_change_rebuilds_transport(&request) {
            self.replace_transport(request)
        } else {
            let input_device_id = self.input_device_id.clone();
            self.replace_software_capture(input_device_id.as_deref())
        };
        if let Err(error) = reopened {
            self.capture_os_effects = previous;
            return Err(error);
        }
        Ok(())
    }

    fn voice_processing_wanted(&self, request: &TransportRequest) -> bool {
        #[cfg(target_os = "macos")]
        {
            self.effective_voice_processing_block().is_none()
                && voice_processing_eligible(request, self.echo_reference_enabled)
        }
        #[cfg(not(target_os = "macos"))]
        {
            let _ = request;
            false
        }
    }

    fn device_change_rebuilds_transport(&self, request: &TransportRequest) -> bool {
        #[cfg(target_os = "macos")]
        {
            rebuilds_transport_on_device_change(
                self.transport.voice_processing_active(),
                request,
                self.echo_reference_enabled,
                self.effective_voice_processing_block().is_some(),
            )
        }
        #[cfg(not(target_os = "macos"))]
        {
            let _ = request;
            self.transport.voice_processing_active()
        }
    }

    fn keep_voice_processing_block(&mut self) {
        #[cfg(target_os = "macos")]
        if let Some(block) = self.effective_voice_processing_block()
            && !self.transport.voice_processing_active()
            && voice_processing_eligible(
                &self.current_transport_request(),
                self.echo_reference_enabled,
            )
        {
            set_voice_processing_fallback(&mut self.transport, block);
        }
    }

    #[cfg(target_os = "macos")]
    fn effective_voice_processing_block(&self) -> Option<VoiceProcessingFallback> {
        #[cfg(feature = "virtual-audio")]
        if crate::audio::io::virtual_audio::is_active() {
            return Some(VoiceProcessingFallback {
                reason: MacVoiceProcessingFallbackReason::VirtualAudio,
                code: None,
            });
        }
        self.voice_processing_block
    }

    fn voice_processing_selection_changed(&self) -> bool {
        if !self.is_capturing() || !self.is_playing() {
            return false;
        }
        let request = self.current_transport_request();
        self.voice_processing_wanted(&request) != self.transport.voice_processing_active()
    }

    pub fn echo_reference_enabled(&self) -> bool {
        self.echo_reference_enabled
    }

    pub fn capture_channels(&self) -> u8 {
        assert!(
            self.capture_channels == crate::audio::mix::SOURCE_CHANNELS_MONO
                || self.capture_channels == crate::audio::mix::SOURCE_CHANNELS_STEREO
        );
        self.capture_channels
    }

    pub fn set_capture_channels(&mut self, channels: u8) -> Result<(), AudioIoError> {
        assert!(
            channels == crate::audio::mix::SOURCE_CHANNELS_MONO
                || channels == crate::audio::mix::SOURCE_CHANNELS_STEREO
        );
        if self.capture_channels == channels {
            return Ok(());
        }
        if self.is_capturing() {
            let mut request = self.current_transport_request();
            request.capture_channels = channels;
            self.replace_transport(request)?;
        }
        self.capture_channels = channels;
        Ok(())
    }

    pub fn capture_processing_state(&self) -> CaptureProcessingState {
        let mut state = self
            .transport
            .capture()
            .map_or_else(CaptureProcessingState::default, |capture| {
                capture.stream.processing_state()
            });
        state.ducking.session = self.session_ducking();
        state
    }

    fn session_ducking(&self) -> CaptureDuckingStep {
        self.transport
            .playout()
            .map_or(CaptureDuckingStep::NotApplicable, |playout| {
                playout.session_ducking()
            })
    }

    pub fn set_input_gain_q12(&self, gain_q12: u32) {
        self.input_gain.set_q12(gain_q12);
    }

    pub(crate) fn output_loopback_due(&self, now: Instant) -> bool {
        #[cfg(any(target_os = "windows", target_os = "linux"))]
        {
            self.output_loopback.poll_due(now)
        }
        #[cfg(not(any(target_os = "windows", target_os = "linux")))]
        {
            let _ = now;
            false
        }
    }

    #[cfg(any(target_os = "windows", target_os = "linux"))]
    pub(crate) fn sync_output_loopback(&mut self, now: Instant) {
        let desired = self.output_loopback_desired();
        self.output_loopback.sync(desired, now);
    }

    #[cfg(any(target_os = "windows", target_os = "linux"))]
    fn output_loopback_desired(&self) -> OutputLoopbackDesired {
        #[cfg(feature = "virtual-audio")]
        if crate::audio::io::virtual_audio::is_active() {
            return OutputLoopbackDesired::Off(OutputLoopbackStatus::VirtualAudio);
        }
        if !self.echo_reference_enabled {
            return OutputLoopbackDesired::Off(OutputLoopbackStatus::AecDisabled);
        }
        let Some(echo) = self.transport.echo() else {
            return OutputLoopbackDesired::Off(OutputLoopbackStatus::NoCaptureReference);
        };
        let target = match OutputLoopbackTarget::resolve(
            self.output_device_id.as_deref(),
            self.built_default_output_id.as_deref(),
        ) {
            Ok(target) => target,
            Err(status) => return OutputLoopbackDesired::Off(status),
        };
        OutputLoopbackDesired::On(OutputLoopbackRequest {
            reference: Arc::clone(echo),
            target,
            output_device_generation: self.output_device_generation,
        })
    }

    #[cfg(any(target_os = "windows", target_os = "linux"))]
    fn advance_output_device_generation(&mut self) {
        self.output_device_generation = self
            .output_device_generation
            .checked_add(1)
            .expect("output device generation remains representable");
    }

    pub fn set_muted(&self, muted: bool) {
        self.muted.store(muted, Ordering::Relaxed);
        if let Some(capture) = self.transport.capture() {
            capture.stream.set_muted(muted);
        }
    }

    pub fn is_muted(&self) -> bool {
        self.muted.load(Ordering::Relaxed)
    }

    pub fn set_deafened(&self, deafened: bool) {
        self.deafened.store(deafened, Ordering::Relaxed);
    }

    pub fn is_deafened(&self) -> bool {
        self.deafened.load(Ordering::Relaxed)
    }

    pub fn is_capturing(&self) -> bool {
        self.transport.capture().is_some()
    }

    pub fn is_playing(&self) -> bool {
        self.transport.playout().is_some()
    }

    fn replace_software_capture(
        &mut self,
        input_device_id: Option<&str>,
    ) -> Result<(), AudioIoError> {
        assert!(self.is_capturing());
        assert!(!self.transport.voice_processing_active());
        let replacement = self.build_capture_session(self.capture_channels, input_device_id)?;
        let previous_paused = self.pause_capture_for_replacement()?;
        self.start_capture_replacement(&replacement, previous_paused)?;
        let previous = match &mut self.transport {
            AudioTransportState::CaptureOnly { capture, .. }
            | AudioTransportState::SoftwareDuplex { capture, .. } => {
                core::mem::replace(capture, replacement)
            }
            AudioTransportState::Stopped | AudioTransportState::PlayoutOnly { .. } => {
                unreachable!("active software capture owns a capture session")
            }
            #[cfg(target_os = "macos")]
            AudioTransportState::VoiceProcessingDuplex { .. } => {
                unreachable!("voice processing capture replacement is coupled")
            }
        };
        self.built_default_input_id = default_device_id(DeviceDirection::Input);
        drop(previous);
        self.keep_voice_processing_block();
        Ok(())
    }

    fn replace_software_playout(
        &mut self,
        output_device_id: Option<&str>,
    ) -> Result<(), AudioIoError> {
        assert!(self.is_playing());
        assert!(!self.transport.voice_processing_active());
        let playout = self
            .transport
            .playout_mut()
            .expect("software playout replacement requires an active playout stream");
        playout.replace_device(output_device_id)?;
        self.built_default_output_id = default_device_id(DeviceDirection::Output);
        #[cfg(any(target_os = "windows", target_os = "linux"))]
        self.advance_output_device_generation();
        Ok(())
    }

    fn pause_capture_for_replacement(&self) -> Result<bool, AudioIoError> {
        let capture = self
            .transport
            .capture()
            .expect("capture replacement requires an active capture session");
        if capture.stream.device_lost() {
            return Ok(false);
        }
        capture.stream.pause().map_err(AudioIoError::Capture)?;
        Ok(true)
    }

    fn start_capture_replacement(
        &self,
        replacement: &CaptureSession,
        previous_paused: bool,
    ) -> Result<(), AudioIoError> {
        let Err(replacement_error) = replacement.stream.play() else {
            return Ok(());
        };
        if !previous_paused {
            return Err(AudioIoError::Capture(replacement_error));
        }
        let previous = self
            .transport
            .capture()
            .expect("paused capture remains owned until replacement commits");
        if let Err(previous_error) = previous.stream.play() {
            return Err(AudioIoError::CaptureReplacementRollback {
                replacement: replacement_error,
                previous: previous_error,
            });
        }
        Err(AudioIoError::Capture(replacement_error))
    }

    pub fn start_call_audio(&mut self) -> Result<(), AudioIoError> {
        if self.is_capturing() && self.is_playing() {
            return Ok(());
        }
        if self.is_playing() {
            return self.start_capture();
        }
        if self.is_capturing() {
            return self.start_playout();
        }
        let mut request = self.current_transport_request();
        request.capture_enabled = true;
        request.playout_enabled = true;
        match self.replace_transport(request) {
            Err(AudioIoError::Capture(capture)) => {
                self.start_playout()?;
                Err(AudioIoError::Capture(capture))
            }
            started => started,
        }
    }

    pub fn start_playout(&mut self) -> Result<(), AudioIoError> {
        if self.is_playing() {
            return Ok(());
        }
        let mut request = self.current_transport_request();
        request.playout_enabled = true;
        if self.is_capturing() && !self.voice_processing_wanted(&request) {
            return self.start_playout_with_current_capture();
        }
        self.replace_transport(request)
    }

    fn start_playout_with_current_capture(&mut self) -> Result<(), AudioIoError> {
        assert!(matches!(
            &self.transport,
            AudioTransportState::CaptureOnly { .. }
        ));
        let (producer, consumer) = render_reference_pair()?;
        let playout =
            Box::new(self.build_playout(Some(producer), self.output_device_id.as_deref())?);
        playout.play().map_err(AudioIoError::Playout)?;
        self.commit_playout_with_current_capture(playout, consumer);
        self.keep_voice_processing_block();
        self.built_default_output_id = default_device_id(DeviceDirection::Output);
        #[cfg(any(target_os = "windows", target_os = "linux"))]
        self.advance_output_device_generation();
        Ok(())
    }

    fn commit_playout_with_current_capture(
        &mut self,
        playout: Box<PlayoutStream>,
        render_ref: RenderRefConsumer,
    ) {
        let previous = core::mem::replace(&mut self.transport, AudioTransportState::Stopped);
        let AudioTransportState::CaptureOnly { capture, echo } = previous else {
            unreachable!("directional playout start requires capture-only state")
        };
        echo.attach_render_reference(render_ref);
        self.transport = AudioTransportState::SoftwareDuplex {
            capture,
            playout,
            echo,
        };
    }

    pub fn start_capture(&mut self) -> Result<(), AudioIoError> {
        if self.is_capturing() {
            return Ok(());
        }
        let mut request = self.current_transport_request();
        request.capture_enabled = true;
        if self.can_start_capture_with_current_playout() && !self.voice_processing_wanted(&request)
        {
            return self.start_capture_with_current_playout();
        }
        self.replace_transport(request)
    }

    pub fn stop_capture(&mut self) -> Result<(), AudioIoError> {
        if !self.is_capturing() {
            return Ok(());
        }
        if self.transport.voice_processing_active() {
            let mut request = self.current_transport_request();
            request.capture_enabled = false;
            return self.replace_transport(request);
        }
        self.stop_software_capture();
        Ok(())
    }

    fn can_start_capture_with_current_playout(&self) -> bool {
        let AudioTransportState::PlayoutOnly { retained_echo, .. } = &self.transport else {
            return false;
        };
        retained_echo.is_some()
    }

    fn start_capture_with_current_playout(&mut self) -> Result<(), AudioIoError> {
        assert!(!self.is_capturing());
        assert!(self.is_playing());
        let capture =
            self.build_capture_session(self.capture_channels, self.input_device_id.as_deref())?;
        capture.stream.play().map_err(AudioIoError::Capture)?;
        let previous = core::mem::replace(&mut self.transport, AudioTransportState::Stopped);
        let AudioTransportState::PlayoutOnly {
            playout,
            retained_echo: Some(echo),
        } = previous
        else {
            unreachable!(
                "directional capture start requires playout with a retained echo reference"
            )
        };
        self.transport = AudioTransportState::SoftwareDuplex {
            capture,
            playout,
            echo,
        };
        self.keep_voice_processing_block();
        self.built_default_input_id = default_device_id(DeviceDirection::Input);
        Ok(())
    }

    fn stop_software_capture(&mut self) {
        assert!(self.is_capturing());
        assert!(!self.transport.voice_processing_active());
        let previous = core::mem::replace(&mut self.transport, AudioTransportState::Stopped);
        self.transport = match previous {
            AudioTransportState::CaptureOnly { .. } => AudioTransportState::Stopped,
            AudioTransportState::SoftwareDuplex { playout, echo, .. } => {
                AudioTransportState::PlayoutOnly {
                    playout,
                    retained_echo: Some(echo),
                }
            }
            AudioTransportState::Stopped | AudioTransportState::PlayoutOnly { .. } => {
                unreachable!("active software capture owns a capture session")
            }
            #[cfg(target_os = "macos")]
            AudioTransportState::VoiceProcessingDuplex { .. } => {
                unreachable!("voice processing capture stop is coupled")
            }
        };
    }

    pub fn drain_capture_frame_at(
        &mut self,
        out: &mut [i16],
        references: &mut EchoReferenceFrames,
    ) -> Result<Option<u64>, AudioIoError> {
        self.transport
            .drain_capture_frame_at(out, references)
            .ok_or(AudioIoError::CaptureNotRunning)
    }

    pub fn stop_all(&mut self) {
        #[cfg(any(target_os = "windows", target_os = "linux"))]
        self.output_loopback.close();
        if let Some(streams) = self.streams.as_ref() {
            let retired = streams.lock().close();
            drop(retired);
        }
        self.transport = AudioTransportState::Stopped;
        #[cfg(target_os = "macos")]
        {
            self.voice_processing_block = None;
            self.voice_processing_restarts = VoiceProcessingRestarts::default();
        }
        self.capture_channels = crate::audio::mix::SOURCE_CHANNELS_MONO;
    }

    fn current_transport_request(&self) -> TransportRequest {
        TransportRequest {
            capture_enabled: self.is_capturing(),
            playout_enabled: self.is_playing(),
            capture_channels: self.capture_channels,
            input_device_id: self.input_device_id.clone(),
            output_device_id: self.output_device_id.clone(),
        }
    }

    fn replace_transport(&mut self, request: TransportRequest) -> Result<(), AudioIoError> {
        let reopening_voice_processing = self.transport.voice_processing_active();
        #[cfg(target_os = "macos")]
        let voice_processing = self.prepare_wanted_voice_processing(&request)?;
        #[cfg(target_os = "macos")]
        let released =
            releases_device_before_rebuild(reopening_voice_processing, voice_processing.is_some())
                .then(|| self.release_transport());
        #[cfg(target_os = "macos")]
        let built = self.build_transport(&request, voice_processing);
        #[cfg(not(target_os = "macos"))]
        let built = self.build_transport(&request);
        let transport = match built {
            Ok(built) => built,
            Err(error) => {
                #[cfg(target_os = "macos")]
                if let Some(released) = released {
                    self.restore_released_transport(&released);
                }
                return Err(error);
            }
        };
        #[cfg(target_os = "macos")]
        if reopening_voice_processing
            && let Some(fallback) = transport_voice_processing_fallback(&transport)
            && fallback.reason.pins_after_reopen()
        {
            self.voice_processing_block = Some(fallback);
        }
        #[cfg(not(target_os = "macos"))]
        let _ = reopening_voice_processing;
        let previous = core::mem::replace(&mut self.transport, transport);
        self.built_default_input_id = default_device_id(DeviceDirection::Input);
        self.built_default_output_id = default_device_id(DeviceDirection::Output);
        #[cfg(any(target_os = "windows", target_os = "linux"))]
        self.advance_output_device_generation();
        drop(previous);
        Ok(())
    }

    #[cfg(target_os = "macos")]
    fn release_transport(&mut self) -> ReleasedTransport {
        let released = ReleasedTransport {
            request: self.current_transport_request(),
            voice_processing: self.transport.voice_processing_active(),
            fallback: transport_voice_processing_fallback(&self.transport),
        };
        self.transport = AudioTransportState::Stopped;
        assert!(!self.is_capturing());
        assert!(!self.is_playing());
        released
    }

    #[cfg(target_os = "macos")]
    fn restore_released_transport(&mut self, released: &ReleasedTransport) {
        assert!(matches!(self.transport, AudioTransportState::Stopped));
        if let Ok(transport) = self.rebuild_released_transport(released) {
            self.transport = transport;
        }
    }

    #[cfg(target_os = "macos")]
    fn rebuild_released_transport(
        &self,
        released: &ReleasedTransport,
    ) -> Result<AudioTransportState, AudioIoError> {
        let mut fallback = released.fallback;
        if released.voice_processing {
            match self.build_voice_processing_transport(&released.request) {
                Ok(transport) => return Ok(transport),
                Err(error) => {
                    fallback = Some(VoiceProcessingFallback {
                        reason: error.reason,
                        code: error.code,
                    });
                }
            }
        }
        let mut transport = self.build_software_transport(&released.request)?;
        if let Some(fallback) = fallback
            && transport.capture().is_some()
        {
            set_voice_processing_fallback(&mut transport, fallback);
        }
        Ok(transport)
    }

    #[cfg(target_os = "macos")]
    pub(crate) fn take_voice_processing_stage_request(
        &mut self,
    ) -> Option<VoiceProcessingStageRequest> {
        match core::mem::replace(&mut self.voice_processing_stage, VoiceProcessingStage::Idle) {
            VoiceProcessingStage::Requested(request) => Some(request),
            other => {
                self.voice_processing_stage = other;
                None
            }
        }
    }

    #[cfg(target_os = "macos")]
    pub(crate) fn offer_staged_voice_processing(&mut self, staged: StagedVoiceProcessing) {
        assert!(matches!(
            self.voice_processing_stage,
            VoiceProcessingStage::Idle
        ));
        self.voice_processing_stage = VoiceProcessingStage::Offered(Some(Box::new(staged)));
    }

    #[cfg(target_os = "macos")]
    pub(crate) fn discard_staged_voice_processing(&mut self) {
        assert!(!matches!(
            self.voice_processing_stage,
            VoiceProcessingStage::Requested(_)
        ));
        self.voice_processing_stage = VoiceProcessingStage::Idle;
    }

    #[cfg(target_os = "macos")]
    fn voice_processing_handles(&self) -> VoiceProcessingHandles {
        VoiceProcessingHandles {
            muted: Arc::clone(&self.muted),
            remote: Arc::clone(&self.remote),
            input_gain: Arc::clone(&self.input_gain),
            capture_callback_priority_request: self.capture_callback_priority_request.clone(),
            playout_callback_priority_request: self.playout_callback_priority_request.clone(),
        }
    }

    #[cfg(target_os = "macos")]
    fn prepare_wanted_voice_processing(
        &mut self,
        request: &TransportRequest,
    ) -> Result<Option<Result<PreparedVoiceProcessing, MacVoiceProcessingError>>, AudioIoError>
    {
        if !self.voice_processing_wanted(request) {
            return Ok(None);
        }
        let stage_request = VoiceProcessingStageRequest {
            request: request.clone(),
            auto_gain_enabled: self.auto_gain_enabled,
            handles: self.voice_processing_handles(),
        };
        let offered = match core::mem::replace(
            &mut self.voice_processing_stage,
            VoiceProcessingStage::Idle,
        ) {
            VoiceProcessingStage::Idle => None,
            VoiceProcessingStage::Offered(staged) => {
                self.voice_processing_stage = VoiceProcessingStage::Offered(None);
                Some(staged.filter(|staged| {
                    staged.request == stage_request.request
                        && staged.auto_gain_enabled == stage_request.auto_gain_enabled
                }))
            }
            VoiceProcessingStage::Requested(_) => {
                unreachable!("a stage request is taken before the operation runs again")
            }
        };
        let transport_running = !matches!(self.transport, AudioTransportState::Stopped);
        let step = voice_processing_stage_step(
            self.voice_processing_staging,
            offered.as_ref().map(Option::is_some),
            transport_running,
        );
        match step {
            VoiceProcessingStageStep::UseOffered => Ok(Some(
                offered
                    .flatten()
                    .expect("an offered stage that matches is present")
                    .prepared,
            )),
            VoiceProcessingStageStep::RequestStage => {
                self.voice_processing_stage = VoiceProcessingStage::Requested(stage_request);
                Err(AudioIoError::VoiceProcessingStageRequired)
            }
            VoiceProcessingStageStep::PrepareInline => {
                Ok(Some(prepare_voice_processing(&stage_request)))
            }
        }
    }

    #[cfg(target_os = "macos")]
    fn build_transport(
        &self,
        request: &TransportRequest,
        voice_processing: Option<Result<PreparedVoiceProcessing, MacVoiceProcessingError>>,
    ) -> Result<AudioTransportState, AudioIoError> {
        if !voice_processing_eligible(request, self.echo_reference_enabled) {
            return self.build_software_transport(request);
        }
        let started = match (self.effective_voice_processing_block(), voice_processing) {
            (Some(block), _) => Err(MacVoiceProcessingError {
                reason: block.reason,
                code: block.code,
            }),
            (None, Some(prepared)) => prepared.and_then(start_voice_processing),
            (None, None) => unreachable!("an unblocked eligible call needs voice processing"),
        };
        let error = match started {
            Ok(transport) => return Ok(transport),
            Err(error) => error,
        };
        let mut transport = self.build_software_transport(request)?;
        set_voice_processing_fallback(
            &mut transport,
            VoiceProcessingFallback {
                reason: error.reason,
                code: error.code,
            },
        );
        Ok(transport)
    }

    #[cfg(not(target_os = "macos"))]
    fn build_transport(
        &self,
        request: &TransportRequest,
    ) -> Result<AudioTransportState, AudioIoError> {
        self.build_software_transport(request)
    }

    fn build_software_transport(
        &self,
        request: &TransportRequest,
    ) -> Result<AudioTransportState, AudioIoError> {
        match (request.capture_enabled, request.playout_enabled) {
            (false, false) => Ok(AudioTransportState::Stopped),
            (true, false) => {
                let capture = self.build_capture_session(
                    request.capture_channels,
                    request.input_device_id.as_deref(),
                )?;
                let transport = AudioTransportState::CaptureOnly {
                    capture,
                    echo: Arc::new(EchoReference::new(None)),
                };
                start_software_transport(&transport)?;
                Ok(transport)
            }
            (false, true) => {
                let playout = self.build_playout(None, request.output_device_id.as_deref())?;
                let transport = AudioTransportState::PlayoutOnly {
                    playout: Box::new(playout),
                    retained_echo: None,
                };
                start_software_transport(&transport)?;
                Ok(transport)
            }
            (true, true) => {
                let (producer, consumer) = render_reference_pair()?;
                let capture = self.build_capture_session(
                    request.capture_channels,
                    request.input_device_id.as_deref(),
                )?;
                let playout =
                    self.build_playout(Some(producer), request.output_device_id.as_deref())?;
                let transport = AudioTransportState::SoftwareDuplex {
                    capture,
                    playout: Box::new(playout),
                    echo: Arc::new(EchoReference::new(Some(consumer))),
                };
                start_software_transport(&transport)?;
                Ok(transport)
            }
        }
    }

    fn build_capture_session(
        &self,
        capture_channels: u8,
        input_device_id: Option<&str>,
    ) -> Result<CaptureSession, AudioIoError> {
        let builder = CaptureBuilder::new()
            .with_muted(Arc::clone(&self.muted))
            .with_output_channels(capture_channels)
            .with_input_channels(self.input_channels)
            .with_input_gain(Arc::clone(&self.input_gain))
            .with_callback_priority_request(self.capture_callback_priority_request.clone());
        #[cfg(target_os = "windows")]
        let builder = builder.with_os_effects(self.capture_os_effects);
        let (stream, consumer) = open_capture(input_device_id, builder)?;
        Ok(CaptureSession::new(stream, consumer))
    }

    fn build_playout(
        &self,
        render_ref: Option<RenderRefProducer>,
        output_device_id: Option<&str>,
    ) -> Result<PlayoutStream, AudioIoError> {
        let mut builder = PlayoutBuilder::new(Arc::clone(&self.remote))
            .with_callback_priority_request(self.playout_callback_priority_request.clone());
        if let Some(render_ref) = render_ref {
            builder = builder.with_render_ref(render_ref);
        }
        open_playout(output_device_id, builder).map_err(AudioIoError::Playout)
    }

    #[cfg(target_os = "macos")]
    fn build_voice_processing_transport(
        &self,
        request: &TransportRequest,
    ) -> Result<AudioTransportState, MacVoiceProcessingError> {
        let stage_request = VoiceProcessingStageRequest {
            request: request.clone(),
            auto_gain_enabled: self.auto_gain_enabled,
            handles: self.voice_processing_handles(),
        };
        prepare_voice_processing(&stage_request).and_then(start_voice_processing)
    }

    pub(crate) fn remote_playout(&self) -> Arc<RemotePlayout> {
        Arc::clone(&self.remote)
    }

    pub(crate) fn streams_remote_playout(&self) -> Option<Arc<RemotePlayout>> {
        self.streams_remote.clone()
    }

    pub(crate) fn streams_output(&self) -> Option<Arc<Mutex<StreamsOutput>>> {
        self.streams.clone()
    }

    pub fn set_streams_output(&mut self, choice: StreamsOutputChoice) {
        if let Some(streams) = self.streams.as_ref() {
            streams.lock().set_choice(choice);
        }
    }

    pub fn streams_output_choice(&self) -> Option<StreamsOutputChoice> {
        self.streams
            .as_ref()
            .map(|streams| streams.lock().choice().clone())
    }

    pub(crate) fn refresh_streams_output(&self) {
        let Some(streams) = self.streams.as_ref() else {
            return;
        };
        let context = StreamsOutputContext {
            playing: self.is_playing(),
            voice_output_id: self.output_device_id.clone(),
            voice_default_id: self.built_default_output_id.clone(),
            echo: self.transport.echo().cloned(),
        };
        streams.lock().set_context(context);
    }

    pub fn streams_playout_device(&self) -> Option<PlayoutDevice> {
        let streams = self.streams.as_ref()?.lock();
        streams.stream().map(playout_device_of)
    }

    pub fn push_local_playout(
        &mut self,
        frame: LocalPlayoutFrame<'_>,
    ) -> Result<usize, AudioIoError> {
        let playout = self
            .transport
            .playout_mut()
            .ok_or(AudioIoError::PlayoutNotRunning)?;
        Ok(playout.push_local_playout(frame.channels, frame.samples))
    }

    pub fn playout_device(&self) -> Option<PlayoutDevice> {
        self.transport.playout().map(playout_device_of)
    }

    fn capture_counters(&self) -> CaptureCounters {
        match self.transport.capture() {
            Some(c) => CaptureCounters {
                dropped_samples: c.dropped_samples(),
                callbacks: c.stream.callbacks(),
                callback_frames: c.stream.callback_frames(),
                device_rate_hz: c.stream.source_rate_hz(),
                device_channels: c.stream.source_channels(),
                buffer_frames_min: c.stream.buffer_frames_min(),
                buffer_frames_max: c.stream.buffer_frames_max(),
                downmix_active_channels: c.stream.downmix_active_channels(),
                downmix_normalise_q12: c.stream.downmix_normalise_q12(),
                priority_outcome: c.stream.callback_priority_outcome(),
                priority_path: c.stream.callback_priority_path(),
                processing_state: c.stream.processing_state(),
            },
            None => CaptureCounters::default(),
        }
    }

    fn streams_counters(&self) -> StreamsCounters {
        let streams = self.streams.as_ref().map(|streams| streams.lock());
        let streams = streams.as_deref();
        StreamsCounters {
            open: streams.is_some_and(StreamsOutput::is_open),
            open_failures: streams.map_or(0, StreamsOutput::open_failures),
            fallback_blocks: streams.map_or(0, |streams| streams.remote().fallback_blocks()),
            session_naming: streams.and_then(StreamsOutput::stream).map_or(
                CaptureDuckingStep::NotApplicable,
                PlayoutStream::session_naming,
            ),
            playout_session_naming: self.transport.playout().map_or(
                CaptureDuckingStep::NotApplicable,
                PlayoutStream::session_naming,
            ),
        }
    }

    fn playout_counters(&self) -> PlayoutCounters {
        match self.transport.playout() {
            Some(p) => PlayoutCounters {
                underrun_samples: p.underrun_samples(),
                render_ref_dropped_samples: p.render_ref_dropped_samples(),
                local_dropped_samples: p.local_playout_dropped_samples(),
                callbacks: p.callbacks(),
                callback_frames: p.callback_frames(),
                device_rate_hz: p.device_rate_hz(),
                device_channels: p.device_channels(),
                buffer_frames_min: p.buffer_frames_min(),
                buffer_frames_max: p.buffer_frames_max(),
                callback_priority_outcome: p.callback_priority_outcome(),
                callback_priority_path: p.callback_priority_path(),
            },
            None => PlayoutCounters::default(),
        }
    }

    pub fn counters(&self) -> AudioIoCounters {
        let capture = self.capture_counters();
        let playout = self.playout_counters();
        let streams = self.streams_counters();
        let echo_reference_dropped_samples = self
            .transport
            .echo()
            .map_or(0, |echo| echo.dropped_samples());
        let CaptureProcessingState {
            mode: capture_processing_mode,
            os_effects_requested: capture_os_effects_requested,
            raw_processing_supported: capture_raw_processing_supported,
            effects_probe: capture_effects_probe,
            ducking: mut capture_ducking,
            os_effects:
                CaptureOsEffects {
                    acoustic_echo_cancellation: capture_os_acoustic_echo_cancellation,
                    noise_suppression: capture_os_noise_suppression,
                    automatic_gain_control: capture_os_automatic_gain_control,
                    deep_noise_suppression: capture_os_deep_noise_suppression,
                },
            ..
        } = capture.processing_state;
        capture_ducking.session = self.session_ducking();
        #[cfg(any(target_os = "windows", target_os = "linux"))]
        let output_loopback = self.output_loopback.snapshot();
        #[cfg(not(any(target_os = "windows", target_os = "linux")))]
        let output_loopback = crate::audio::io::echo_reference::OutputLoopbackSnapshot::idle(
            OutputLoopbackStatus::UnsupportedPlatform,
            None,
        );
        #[cfg(feature = "virtual-audio")]
        let output_loopback = if crate::audio::io::virtual_audio::is_active() {
            crate::audio::io::echo_reference::OutputLoopbackSnapshot::idle(
                OutputLoopbackStatus::VirtualAudio,
                None,
            )
        } else {
            output_loopback
        };
        let capture_os_aec_overlap = capture_os_acoustic_echo_cancellation
            && self.transport.echo().is_some()
            && self.echo_reference_enabled;
        AudioIoCounters {
            lifecycle_power_throttling_outcome: PowerThrottlingOutcome::default(),
            capture_dropped_samples: capture.dropped_samples,
            capture_callbacks: capture.callbacks,
            capture_callback_frames: capture.callback_frames,
            capture_device_rate_hz: capture.device_rate_hz,
            capture_device_channels: capture.device_channels,
            capture_buffer_frames_min: capture.buffer_frames_min,
            capture_buffer_frames_max: capture.buffer_frames_max,
            capture_downmix_active_channels: capture.downmix_active_channels,
            capture_downmix_normalise_q12: capture.downmix_normalise_q12,
            capture_priority_outcome: capture.priority_outcome,
            capture_priority_path: capture.priority_path,
            capture_processing_mode,
            capture_os_effects_requested,
            capture_raw_processing_supported,
            capture_effects_probe,
            capture_effects_probe_error_code: capture_effects_probe.error_code(),
            capture_ducking_other_streams: capture_ducking.other_streams,
            capture_ducking_session: capture_ducking.session,
            capture_ducking_error_code: capture_ducking.error_code(),
            capture_os_acoustic_echo_cancellation,
            capture_os_noise_suppression,
            capture_os_automatic_gain_control,
            capture_os_deep_noise_suppression,
            capture_os_aec_overlap,
            capture_backend: self.capture_backend(),
            echo_canceller: self.echo_canceller(),
            echo_reference_enabled: self.echo_reference_enabled,
            echo_reference_dropped_samples,
            playout_underrun_samples: playout.underrun_samples,
            playout_render_ref_dropped_samples: playout.render_ref_dropped_samples,
            playout_local_dropped_samples: playout.local_dropped_samples,
            playout_callbacks: playout.callbacks,
            playout_callback_frames: playout.callback_frames,
            playout_device_rate_hz: playout.device_rate_hz,
            playout_device_channels: playout.device_channels,
            playout_buffer_frames_min: playout.buffer_frames_min,
            playout_buffer_frames_max: playout.buffer_frames_max,
            playout_callback_priority_outcome: playout.callback_priority_outcome,
            playout_callback_priority_path: playout.callback_priority_path,
            output_loopback: output_loopback.status,
            output_loopback_error_code: output_loopback.error_code,
            output_loopback_underrun_samples: output_loopback.underrun_samples,
            output_loopback_discarded_samples: output_loopback.discarded_samples,
            output_loopback_inserted_samples: output_loopback.inserted_samples,
            output_loopback_dropped_samples: output_loopback.dropped_samples,
            output_loopback_slack_samples: output_loopback.slack_samples,
            streams_output_open: streams.open,
            streams_output_open_failures: streams.open_failures,
            streams_output_fallback_blocks: streams.fallback_blocks,
            streams_output_session_naming: streams.session_naming,
            playout_session_naming: streams.playout_session_naming,
        }
    }
}

fn playout_device_of(playout: &PlayoutStream) -> PlayoutDevice {
    let rate = u64::from(playout.device_rate_hz());
    PlayoutDevice {
        underrun_micros: playout.underrun_micros(),
        period_micros: (u64::from(playout.callback_frames()) * 1_000_000)
            .checked_div(rate)
            .unwrap_or(0),
        output_latency_micros: u64::try_from(playout.output_latency().as_micros())
            .unwrap_or(u64::MAX),
    }
}

fn render_reference_pair() -> Result<(RenderRefProducer, RenderRefConsumer), AudioIoError> {
    RenderRefRing::create(RENDER_REF_RING_CAP_SAMPLES).map_err(|_| AudioIoError::EchoReferenceInit)
}

fn start_software_transport(transport: &AudioTransportState) -> Result<(), AudioIoError> {
    match transport {
        AudioTransportState::Stopped => Ok(()),
        AudioTransportState::CaptureOnly { capture, .. } => {
            capture.stream.play().map_err(AudioIoError::Capture)
        }
        AudioTransportState::PlayoutOnly { playout, .. } => {
            playout.play().map_err(AudioIoError::Playout)
        }
        AudioTransportState::SoftwareDuplex {
            capture, playout, ..
        } => {
            capture.stream.play().map_err(AudioIoError::Capture)?;
            if let Err(error) = playout.play() {
                if let Err(capture_error) = capture.stream.pause() {
                    return Err(AudioIoError::DuplexStartRollback {
                        playout: error,
                        capture: capture_error,
                    });
                }
                return Err(AudioIoError::Playout(error));
            }
            Ok(())
        }
        #[cfg(target_os = "macos")]
        AudioTransportState::VoiceProcessingDuplex { .. } => {
            unreachable!("voice processing duplex starts when it opens")
        }
    }
}

#[cfg(target_os = "macos")]
fn set_voice_processing_fallback(
    transport: &mut AudioTransportState,
    fallback: VoiceProcessingFallback,
) {
    let capture = transport
        .capture_mut()
        .expect("software voice processing fallback includes capture");
    let state = capture.stream.processing_state();
    capture
        .stream
        .set_processing_state(voice_processing_fallback_state(state, fallback));
}

#[cfg(target_os = "macos")]
fn voice_processing_fallback_state(
    state: CaptureProcessingState,
    fallback: VoiceProcessingFallback,
) -> CaptureProcessingState {
    CaptureProcessingState {
        mode: CaptureProcessingMode::MacOsSoftwareFallback,
        voice_processing_fallback: Some(fallback.reason),
        voice_processing_fallback_code: fallback.code,
        ..state
    }
}

#[cfg(target_os = "macos")]
fn transport_voice_processing_fallback(
    transport: &AudioTransportState,
) -> Option<VoiceProcessingFallback> {
    let state = transport.capture()?.stream.processing_state();
    state
        .voice_processing_fallback
        .map(|reason| VoiceProcessingFallback {
            reason,
            code: state.voice_processing_fallback_code,
        })
}

#[cfg(target_os = "macos")]
fn prepare_voice_processing(
    stage: &VoiceProcessingStageRequest,
) -> Result<PreparedVoiceProcessing, MacVoiceProcessingError> {
    let request = &stage.request;
    let handles = &stage.handles;
    let input_device =
        resolve_device(DeviceDirection::Input, request.input_device_id.as_deref())
            .map_err(|_| mac_fallback(MacVoiceProcessingFallbackReason::InputDeviceResolution))?;
    let output_device =
        resolve_device(DeviceDirection::Output, request.output_device_id.as_deref())
            .map_err(|_| mac_fallback(MacVoiceProcessingFallbackReason::OutputDeviceResolution))?;
    let input_uid = input_device
        .id()
        .map_err(|_| mac_fallback(MacVoiceProcessingFallbackReason::InputDeviceUid))?;
    let output_uid = output_device
        .id()
        .map_err(|_| mac_fallback(MacVoiceProcessingFallbackReason::OutputDeviceUid))?;
    let topology = resolve_topology(MacVoiceProcessingTopologyRequest {
        input_uid: input_uid.id(),
        output_uid: output_uid.id(),
    })?;
    let capture = CaptureBuilder::new()
        .with_muted(Arc::clone(&handles.muted))
        .with_input_gain(Arc::clone(&handles.input_gain))
        .with_callback_priority_request(handles.capture_callback_priority_request.clone())
        .prepare_voice_processing(VoiceProcessingCaptureFormat {
            rate_hz: topology.format.rate_hz,
            buffer_frames_min: Some(topology.format.input_buffer_frames_min),
            buffer_frames_max: Some(topology.format.input_buffer_frames_max),
            agc_enabled: stage.auto_gain_enabled,
        })
        .map_err(|_| mac_fallback(MacVoiceProcessingFallbackReason::CapturePreparation))?;
    let playout = PlayoutBuilder::new(Arc::clone(&handles.remote))
        .with_callback_priority_request(handles.playout_callback_priority_request.clone())
        .prepare_voice_processing(VoiceProcessingPlayoutFormat {
            rate_hz: topology.format.rate_hz,
            buffer_frames_min: topology.format.output_buffer_frames_min,
            buffer_frames_max: topology.format.output_buffer_frames_max,
        })
        .map_err(|_| mac_fallback(MacVoiceProcessingFallbackReason::PlayoutPreparation))?;
    let duplex = MacVoiceProcessingDuplex::open(MacVoiceProcessingRequest {
        topology,
        capture: capture.processor,
        playout: playout.callback,
        capture_device_lost: capture.stream.device_lost_handle(),
        playout_device_lifecycle: playout.stream.device_lifecycle(),
        agc_enabled: stage.auto_gain_enabled,
    })?;
    Ok(PreparedVoiceProcessing {
        duplex,
        capture: CaptureSession::new(capture.stream, capture.consumer),
        playout: Box::new(playout.stream),
    })
}

#[cfg(target_os = "macos")]
fn start_voice_processing(
    prepared: PreparedVoiceProcessing,
) -> Result<AudioTransportState, MacVoiceProcessingError> {
    let PreparedVoiceProcessing {
        mut duplex,
        capture,
        mut playout,
    } = prepared;
    playout
        .begin_voice_processing_start()
        .map_err(|_| mac_fallback(MacVoiceProcessingFallbackReason::Start))?;
    duplex.start()?;
    if capture.stream.device_lost() {
        return Err(mac_fallback(MacVoiceProcessingFallbackReason::Start));
    }
    playout
        .activate_voice_processing()
        .map_err(|_| mac_fallback(MacVoiceProcessingFallbackReason::Start))?;
    if playout.device_adapter_lost() || capture.stream.device_lost() {
        return Err(mac_fallback(MacVoiceProcessingFallbackReason::Start));
    }
    Ok(AudioTransportState::VoiceProcessingDuplex {
        _duplex: duplex,
        capture,
        playout,
    })
}

#[cfg(target_os = "macos")]
fn mac_fallback(reason: MacVoiceProcessingFallbackReason) -> MacVoiceProcessingError {
    MacVoiceProcessingError { reason, code: None }
}

impl Default for VoiceAudioIo {
    fn default() -> Self {
        VoiceAudioIo::new()
    }
}
