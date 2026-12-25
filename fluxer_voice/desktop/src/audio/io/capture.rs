// SPDX-License-Identifier: AGPL-3.0-or-later

#[cfg(not(target_os = "windows"))]
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU32, AtomicU64, Ordering};
#[cfg(not(target_os = "windows"))]
use std::time::Duration;

use crate::audio::mix::{SOURCE_CHANNELS_MONO, SOURCE_CHANNELS_STEREO};
use crate::rt::{
    AudioCallbackPriorityRequest, AudioCallbackPriorityStream, LazyRealtimePriorityGuard,
    PriorityAcquireOutcome, PriorityOutcomeProbe, PriorityPath,
};
#[cfg(not(target_os = "windows"))]
use cpal::SampleFormat;
use cpal::traits::DeviceTrait;
#[cfg(not(target_os = "windows"))]
use cpal::traits::StreamTrait;
use cpal::{Device, StreamConfig, SupportedStreamConfig};
#[cfg(not(target_os = "windows"))]
use cpal::{InputCallbackInfo, Stream};

use crate::audio::io::convert::{
    CHANNELS_MAX, ConvertError, DEVICE_CALLBACK_CHUNKS_MAX, DEVICE_CHUNK_SAMPLES_MAX,
    FRAME_SAMPLES_10MS, FRAME_SAMPLES_20MS, FrameAccumulator, RateConversionReset,
    RateConversionTimeline, RateConverter, SAMPLE_RATE_HZ, downmix_f32, downmix_i16, f32_to_i16,
    i16_to_f32, scale_frames_ceil_saturating, stereo_f32, stereo_i16, validate_sample_rate,
};
use crate::audio::io::device_format::DeviceStreamFormat;
use crate::audio::io::downmix_policy::{DownmixMetrics, DownmixPolicy};
use crate::audio::io::enumerate::{DeviceDirection, DeviceError, pick_config, resolve_device};
use crate::audio::io::ring::{
    CAPTURE_RING_CAP_SAMPLES, CaptureRing, CaptureRingConsumer, CaptureRingProducer,
};
use crate::audio::io::rt_callback::saturating_add_single_writer;

#[cfg(not(target_os = "windows"))]
const STREAM_BUILD_TIMEOUT: Duration = Duration::from_secs(2);

const CAPTURE_TIMESTAMP_SMOOTH_US: u64 = 70_000;

const MICROSECONDS_PER_SECOND: u64 = 1_000_000;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CaptureError {
    Device(DeviceError),
    UnsupportedSampleFormat,
    ChannelsOutOfRange {
        channels: u16,
    },
    RequestedChannelsUnavailable {
        requested: u16,
        available: u16,
    },
    Convert(ConvertError),
    StreamBuild,
    StreamPlay,
    PermissionDenied,
    #[cfg(target_os = "windows")]
    Windows(WindowsCaptureError),
}

impl core::fmt::Display for CaptureError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            CaptureError::Device(e) => write!(f, "capture device error: {e}"),
            CaptureError::UnsupportedSampleFormat => write!(f, "unsupported capture sample format"),
            CaptureError::ChannelsOutOfRange { channels } => {
                write!(f, "capture channel count {channels} out of range")
            }
            CaptureError::RequestedChannelsUnavailable {
                requested,
                available,
            } => {
                write!(
                    f,
                    "capture device provides {available} channels but {requested} were requested"
                )
            }
            CaptureError::Convert(e) => write!(f, "capture conversion error: {e}"),
            CaptureError::StreamBuild => write!(f, "failed to build capture stream"),
            CaptureError::StreamPlay => write!(f, "failed to start capture stream"),
            CaptureError::PermissionDenied => {
                write!(f, "the operating system denied microphone access")
            }
            #[cfg(target_os = "windows")]
            CaptureError::Windows(error) => write!(f, "{error}"),
        }
    }
}

impl std::error::Error for CaptureError {}

impl From<DeviceError> for CaptureError {
    fn from(value: DeviceError) -> Self {
        CaptureError::Device(value)
    }
}

#[cfg(target_os = "windows")]
impl From<WindowsCaptureError> for CaptureError {
    fn from(value: WindowsCaptureError) -> Self {
        if value.code == Some(windows::Win32::Foundation::E_ACCESSDENIED.0) {
            return CaptureError::PermissionDenied;
        }
        CaptureError::Windows(value)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct CaptureOsEffects {
    pub acoustic_echo_cancellation: bool,
    pub noise_suppression: bool,
    pub automatic_gain_control: bool,
    pub deep_noise_suppression: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum CaptureEffectsProbeState {
    #[default]
    NotApplicable,
    Observed,
    Failed(CaptureEffectsProbeError),
}

impl CaptureEffectsProbeState {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::NotApplicable => "not_applicable",
            Self::Observed => "observed",
            Self::Failed(error) => error.as_str(),
        }
    }

    pub fn error_code(self) -> Option<i32> {
        match self {
            Self::Failed(error) => error.code(),
            Self::NotApplicable | Self::Observed => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum CaptureDuckingStep {
    #[default]
    NotApplicable,
    Applied,
    Unsupported,
    Failed(i32),
}

impl CaptureDuckingStep {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::NotApplicable => "not_applicable",
            Self::Applied => "applied",
            Self::Unsupported => "unsupported",
            Self::Failed(_) => "failed",
        }
    }

    pub fn error_code(self) -> Option<i32> {
        match self {
            Self::Failed(code) => Some(code),
            Self::NotApplicable | Self::Applied | Self::Unsupported => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct CaptureDuckingState {
    pub other_streams: CaptureDuckingStep,
    pub session: CaptureDuckingStep,
}

impl CaptureDuckingState {
    pub fn error_code(self) -> Option<i32> {
        self.other_streams
            .error_code()
            .or_else(|| self.session.error_code())
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CaptureEffectsProbeError {
    CreateCompletionEvent(i32),
    Activation(i32),
    ActivationTimeout,
    ActivationCancelled,
    ActivationSignal,
    ActivationWaitFailed(i32),
    ActivationWaitResult(u32),
    ActivationCompletion(i32),
    EffectQuery(i32),
    EffectCountExceeded(u32),
    EffectBufferMissing,
}

impl CaptureEffectsProbeError {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::CreateCompletionEvent(_) => "create_completion_event_failed",
            Self::Activation(_) => "activation_failed",
            Self::ActivationTimeout => "activation_timeout",
            Self::ActivationCancelled => "activation_cancelled",
            Self::ActivationSignal => "activation_signal_failed",
            Self::ActivationWaitFailed(_) => "activation_wait_failed",
            Self::ActivationWaitResult(_) => "activation_wait_result_invalid",
            Self::ActivationCompletion(_) => "activation_completion_failed",
            Self::EffectQuery(_) => "effect_query_failed",
            Self::EffectCountExceeded(_) => "effect_count_exceeded",
            Self::EffectBufferMissing => "effect_buffer_missing",
        }
    }

    pub fn code(self) -> Option<i32> {
        match self {
            Self::CreateCompletionEvent(code)
            | Self::Activation(code)
            | Self::ActivationCompletion(code)
            | Self::ActivationWaitFailed(code)
            | Self::EffectQuery(code) => Some(code),
            Self::ActivationTimeout
            | Self::ActivationCancelled
            | Self::ActivationSignal
            | Self::ActivationWaitResult(_)
            | Self::EffectCountExceeded(_)
            | Self::EffectBufferMissing => None,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum CaptureProcessingMode {
    #[default]
    PlatformDefault,
    MacOsVoiceProcessing,
    MacOsSoftwareFallback,
    WindowsProcessedDefault,
    WindowsProcessedCommunications,
    WindowsRawCommunications,
    WindowsRawOther,
}

impl CaptureProcessingMode {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::PlatformDefault => "platform_default",
            Self::MacOsVoiceProcessing => "macos_voice_processing",
            Self::MacOsSoftwareFallback => "macos_software_fallback",
            Self::WindowsProcessedDefault => "windows_processed_default",
            Self::WindowsProcessedCommunications => "windows_processed_communications",
            Self::WindowsRawCommunications => "windows_raw_communications",
            Self::WindowsRawOther => "windows_raw_other",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MacVoiceProcessingFallbackReason {
    InputDeviceResolution,
    OutputDeviceResolution,
    InputDeviceUid,
    OutputDeviceUid,
    InputDeviceUnavailable,
    OutputDeviceUnavailable,
    AggregateInputDevice,
    AggregateOutputDevice,
    SampleRateUnavailable,
    InputBufferRange,
    OutputBufferRange,
    BufferFramesUnsupported,
    CapturePreparation,
    PlayoutPreparation,
    ComponentUnavailable,
    InstanceCreation,
    InstanceCapacity,
    CleanupQuarantine,
    InputDeviceBinding,
    OutputDeviceBinding,
    StreamFormat,
    CallbackConfiguration,
    ProcessingConfiguration,
    DeviceListener,
    UnexpectedInputChannels,
    Initialisation,
    Start,
    DeviceRestarts,
    #[cfg(feature = "virtual-audio")]
    VirtualAudio,
}

impl MacVoiceProcessingFallbackReason {
    #[cfg(not(feature = "virtual-audio"))]
    pub const ALL: [Self; 28] = Self::SYSTEM;
    #[cfg(feature = "virtual-audio")]
    pub const ALL: [Self; 29] = {
        let mut all = [Self::VirtualAudio; 29];
        let mut index = 0;
        while index < Self::SYSTEM.len() {
            all[index] = Self::SYSTEM[index];
            index += 1;
        }
        all
    };

    const SYSTEM: [Self; 28] = [
        Self::InputDeviceResolution,
        Self::OutputDeviceResolution,
        Self::InputDeviceUid,
        Self::OutputDeviceUid,
        Self::InputDeviceUnavailable,
        Self::OutputDeviceUnavailable,
        Self::AggregateInputDevice,
        Self::AggregateOutputDevice,
        Self::SampleRateUnavailable,
        Self::InputBufferRange,
        Self::OutputBufferRange,
        Self::BufferFramesUnsupported,
        Self::CapturePreparation,
        Self::PlayoutPreparation,
        Self::ComponentUnavailable,
        Self::InstanceCreation,
        Self::InstanceCapacity,
        Self::CleanupQuarantine,
        Self::InputDeviceBinding,
        Self::OutputDeviceBinding,
        Self::StreamFormat,
        Self::CallbackConfiguration,
        Self::ProcessingConfiguration,
        Self::DeviceListener,
        Self::UnexpectedInputChannels,
        Self::Initialisation,
        Self::Start,
        Self::DeviceRestarts,
    ];

    pub const fn pins_after_reopen(self) -> bool {
        !matches!(
            self,
            Self::InputDeviceResolution
                | Self::OutputDeviceResolution
                | Self::InputDeviceUid
                | Self::OutputDeviceUid
                | Self::InputDeviceUnavailable
                | Self::OutputDeviceUnavailable
                | Self::AggregateInputDevice
                | Self::AggregateOutputDevice
        )
    }

    pub fn as_str(self) -> &'static str {
        match self {
            Self::InputDeviceResolution => "input_device_resolution",
            Self::OutputDeviceResolution => "output_device_resolution",
            Self::InputDeviceUid => "input_device_uid",
            Self::OutputDeviceUid => "output_device_uid",
            Self::InputDeviceUnavailable => "input_device_unavailable",
            Self::OutputDeviceUnavailable => "output_device_unavailable",
            Self::AggregateInputDevice => "aggregate_input_device",
            Self::AggregateOutputDevice => "aggregate_output_device",
            Self::SampleRateUnavailable => "sample_rate_unavailable",
            Self::InputBufferRange => "input_buffer_range",
            Self::OutputBufferRange => "output_buffer_range",
            Self::BufferFramesUnsupported => "buffer_frames_unsupported",
            Self::CapturePreparation => "capture_preparation",
            Self::PlayoutPreparation => "playout_preparation",
            Self::ComponentUnavailable => "component_unavailable",
            Self::InstanceCreation => "instance_creation",
            Self::InstanceCapacity => "instance_capacity",
            Self::CleanupQuarantine => "cleanup_quarantine",
            Self::InputDeviceBinding => "input_device_binding",
            Self::OutputDeviceBinding => "output_device_binding",
            Self::StreamFormat => "stream_format",
            Self::CallbackConfiguration => "callback_configuration",
            Self::ProcessingConfiguration => "processing_configuration",
            Self::DeviceListener => "device_listener",
            Self::UnexpectedInputChannels => "unexpected_input_channels",
            Self::Initialisation => "initialisation",
            Self::Start => "start",
            Self::DeviceRestarts => "device_restarts",
            #[cfg(feature = "virtual-audio")]
            Self::VirtualAudio => "virtual_audio",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum InputChannels {
    First,
    Second,
    #[default]
    FirstTwo,
}

impl InputChannels {
    pub fn as_str(self) -> &'static str {
        match self {
            Self::First => "first",
            Self::Second => "second",
            Self::FirstTwo => "firstTwo",
        }
    }

    pub(crate) fn window(self, source_channels: u16) -> (usize, u16) {
        assert!((1..=CHANNELS_MAX).contains(&source_channels));
        if source_channels == 1 {
            return (0, 1);
        }
        match self {
            Self::First => (0, 1),
            Self::Second => (1, 1),
            Self::FirstTwo => (0, 2),
        }
    }

    fn device_channels_min(self, output_channels: u16) -> u16 {
        match self {
            Self::Second => output_channels.max(2),
            Self::First | Self::FirstTwo => output_channels,
        }
    }
}

fn select_channels<T: Copy>(
    interleaved: &[T],
    source_channels: usize,
    first: usize,
    count: usize,
    out: &mut Vec<T>,
) {
    assert!(first + count <= source_channels);
    assert!(interleaved.len().is_multiple_of(source_channels));
    let frames = interleaved.len() / source_channels;
    assert!(out.capacity() >= frames * count);
    out.clear();
    for frame in interleaved.chunks_exact(source_channels) {
        out.extend_from_slice(&frame[first..first + count]);
    }
    assert_eq!(out.len(), frames * count);
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct CaptureProcessingState {
    pub input_channels: InputChannels,
    pub device_channels: u16,
    pub mode: CaptureProcessingMode,
    pub os_effects_requested: bool,
    pub raw_processing_supported: Option<bool>,
    pub effects_probe: CaptureEffectsProbeState,
    pub ducking: CaptureDuckingState,
    pub os_effects: CaptureOsEffects,
    pub voice_processing_fallback: Option<MacVoiceProcessingFallbackReason>,
    pub voice_processing_fallback_code: Option<i32>,
}

#[cfg(target_os = "windows")]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum WindowsCaptureStage {
    EndpointId,
    EndpointIdLength,
    ComInitialisation,
    DeviceEnumerator,
    Device,
    PropertyStore,
    RawSupportProperty,
    RawSupportPropertyType,
    AudioClient,
    ClientProperties,
    Format,
    Initialisation,
    BufferSize,
    BufferEvent,
    ControlEvent,
    EventHandle,
    CaptureService,
    SessionControl,
    SessionNotificationRegistration,
    SessionNotificationUnregistration,
    SessionDisconnected,
    WorkerSpawn,
    WorkerInitialisation,
    WorkerInitialisationTimeout,
    WorkerStopped,
    WorkerCapacity,
    WorkerQuarantined,
    WorkerPanicked,
    WorkerShutdownTimeout,
    ControlQueue,
    ControlTimeout,
    Start,
    Stop,
    Reset,
    Wait,
    PacketSize,
    CaptureBuffer,
    ReleaseBuffer,
    PerformanceFrequency,
    PerformanceCounter,
}

#[cfg(target_os = "windows")]
impl WindowsCaptureStage {
    fn as_str(self) -> &'static str {
        match self {
            Self::EndpointId => "endpoint id",
            Self::EndpointIdLength => "endpoint id length",
            Self::ComInitialisation => "COM initialisation",
            Self::DeviceEnumerator => "device enumerator activation",
            Self::Device => "capture device resolution",
            Self::PropertyStore => "capture device property store",
            Self::RawSupportProperty => "RAW processing support property",
            Self::RawSupportPropertyType => "RAW processing support property type",
            Self::AudioClient => "audio client activation",
            Self::ClientProperties => "audio client properties",
            Self::Format => "capture format validation",
            Self::Initialisation => "audio client initialisation",
            Self::BufferSize => "capture buffer size",
            Self::BufferEvent => "capture buffer event",
            Self::ControlEvent => "capture control event",
            Self::EventHandle => "audio client event handle",
            Self::CaptureService => "capture service",
            Self::SessionControl => "capture session control",
            Self::SessionNotificationRegistration => "capture session notification registration",
            Self::SessionNotificationUnregistration => {
                "capture session notification unregistration"
            }
            Self::SessionDisconnected => "capture session disconnection",
            Self::WorkerSpawn => "capture worker spawn",
            Self::WorkerInitialisation => "capture worker initialisation",
            Self::WorkerInitialisationTimeout => "capture worker initialisation timeout",
            Self::WorkerStopped => "capture worker availability",
            Self::WorkerCapacity => "capture worker capacity",
            Self::WorkerQuarantined => "capture worker quarantine",
            Self::WorkerPanicked => "capture worker panic",
            Self::WorkerShutdownTimeout => "capture worker shutdown timeout",
            Self::ControlQueue => "capture control queue",
            Self::ControlTimeout => "capture control timeout",
            Self::Start => "capture start",
            Self::Stop => "capture stop",
            Self::Reset => "capture reset",
            Self::Wait => "capture event wait",
            Self::PacketSize => "capture packet size",
            Self::CaptureBuffer => "capture buffer",
            Self::ReleaseBuffer => "capture buffer release",
            Self::PerformanceFrequency => "performance counter frequency",
            Self::PerformanceCounter => "performance counter",
        }
    }
}

#[cfg(target_os = "windows")]
const WINDOWS_CAPTURE_CLEANUP_FAILURES_MAX: usize = 3;

#[cfg(target_os = "windows")]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct WindowsCaptureFailure {
    stage: WindowsCaptureStage,
    code: Option<i32>,
}

#[cfg(target_os = "windows")]
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct WindowsCaptureError {
    pub stage: WindowsCaptureStage,
    pub code: Option<i32>,
    cleanup: [Option<WindowsCaptureFailure>; WINDOWS_CAPTURE_CLEANUP_FAILURES_MAX],
}

#[cfg(target_os = "windows")]
impl WindowsCaptureError {
    pub(crate) const fn stage(stage: WindowsCaptureStage) -> Self {
        Self {
            stage,
            code: None,
            cleanup: [None; WINDOWS_CAPTURE_CLEANUP_FAILURES_MAX],
        }
    }

    pub(crate) const fn code(stage: WindowsCaptureStage, code: i32) -> Self {
        Self {
            stage,
            code: Some(code),
            cleanup: [None; WINDOWS_CAPTURE_CLEANUP_FAILURES_MAX],
        }
    }

    pub(crate) fn with_cleanup(mut self, failures: impl IntoIterator<Item = Self>) -> Self {
        assert!(self.cleanup.iter().all(Option::is_none));
        let mut slots = self.cleanup.iter_mut();
        for failure in failures {
            assert!(failure.cleanup.iter().all(Option::is_none));
            let slot = slots
                .next()
                .expect("Windows capture cleanup failure capacity exceeded");
            *slot = Some(WindowsCaptureFailure {
                stage: failure.stage,
                code: failure.code,
            });
        }
        self
    }
}

#[cfg(target_os = "windows")]
impl core::fmt::Display for WindowsCaptureError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        write_windows_capture_failure(f, "Windows capture failed", self.stage, self.code)?;
        for failure in self.cleanup.iter().flatten() {
            f.write_str("; ")?;
            write_windows_capture_failure(f, "cleanup failed", failure.stage, failure.code)?;
        }
        Ok(())
    }
}

#[cfg(target_os = "windows")]
fn write_windows_capture_failure(
    f: &mut core::fmt::Formatter<'_>,
    context: &str,
    stage: WindowsCaptureStage,
    code: Option<i32>,
) -> core::fmt::Result {
    match code {
        Some(code) => write!(
            f,
            "{context} at {}: hr=0x{:08x}",
            stage.as_str(),
            code as u32
        ),
        None => write!(f, "{context} at {}", stage.as_str()),
    }
}

#[cfg(target_os = "windows")]
impl std::error::Error for WindowsCaptureError {}

pub const INPUT_GAIN_UNITY_Q12: u32 = 4_096;

pub const INPUT_GAIN_MAX: f32 = 4.0;

pub const INPUT_GAIN_Q12_MAX: u32 = INPUT_GAIN_UNITY_Q12 * INPUT_GAIN_MAX as u32;

const INPUT_GAIN_LIMITER_THRESHOLD: f32 = 0.891_250_9;
const INPUT_GAIN_LIMITER_ATTACK_COEFFICIENT: f32 = 0.0;
const INPUT_GAIN_LIMITER_RELEASE_COEFFICIENT: f32 = 0.999_5;

const _: () = assert!(INPUT_GAIN_UNITY_Q12 == 4_096);
const _: () = assert!(INPUT_GAIN_MAX >= 1.0);
const _: () = assert!(INPUT_GAIN_Q12_MAX > INPUT_GAIN_UNITY_Q12);
const _: () = assert!(INPUT_GAIN_LIMITER_THRESHOLD > 0.0);
const _: () = assert!(INPUT_GAIN_LIMITER_THRESHOLD < 1.0);
const _: () = assert!(INPUT_GAIN_LIMITER_ATTACK_COEFFICIENT >= 0.0);
const _: () = assert!(INPUT_GAIN_LIMITER_ATTACK_COEFFICIENT < 1.0);
const _: () = assert!(INPUT_GAIN_LIMITER_RELEASE_COEFFICIENT >= 0.0);
const _: () = assert!(INPUT_GAIN_LIMITER_RELEASE_COEFFICIENT < 1.0);

struct InputGainProcessor {
    limiter_gain: f32,
}

impl InputGainProcessor {
    fn new() -> Self {
        Self { limiter_gain: 1.0 }
    }

    fn process(&mut self, samples: &mut [i16], gain_q12: u32) {
        assert!(gain_q12 <= INPUT_GAIN_Q12_MAX);
        if gain_q12 == INPUT_GAIN_UNITY_Q12 {
            self.limiter_gain = 1.0;
            return;
        }
        if gain_q12 == 0 {
            self.limiter_gain = 1.0;
            samples.fill(0);
            return;
        }
        let gain = gain_q12 as f32 / INPUT_GAIN_UNITY_Q12 as f32;
        for sample in samples.iter_mut() {
            let boosted = i16_to_f32(*sample) * gain;
            let limiter_target = if boosted.abs() > INPUT_GAIN_LIMITER_THRESHOLD {
                INPUT_GAIN_LIMITER_THRESHOLD / boosted.abs()
            } else {
                1.0
            };
            let coefficient = if limiter_target < self.limiter_gain {
                INPUT_GAIN_LIMITER_ATTACK_COEFFICIENT
            } else {
                INPUT_GAIN_LIMITER_RELEASE_COEFFICIENT
            };
            self.limiter_gain = limiter_target + coefficient * (self.limiter_gain - limiter_target);
            assert!(self.limiter_gain > 0.0);
            assert!(self.limiter_gain <= 1.0);
            *sample = f32_to_i16(boosted * self.limiter_gain);
        }
    }
}

pub fn input_gain_q12_from_volume(volume: f32) -> u32 {
    assert!(volume.is_finite());
    assert!(volume >= 0.0);
    assert!(volume <= INPUT_GAIN_MAX);
    let scaled = (volume * INPUT_GAIN_UNITY_Q12 as f32).round();
    assert!(scaled >= 0.0);
    assert!(scaled <= INPUT_GAIN_Q12_MAX as f32);
    scaled as u32
}

pub struct InputGain {
    gain_q12: AtomicU32,
}

impl InputGain {
    pub fn unity() -> Arc<Self> {
        Arc::new(Self {
            gain_q12: AtomicU32::new(INPUT_GAIN_UNITY_Q12),
        })
    }

    pub fn set_q12(&self, gain_q12: u32) {
        assert!(gain_q12 <= INPUT_GAIN_Q12_MAX);
        self.gain_q12.store(gain_q12, Ordering::Relaxed);
    }

    pub fn q12(&self) -> u32 {
        let value = self.gain_q12.load(Ordering::Relaxed);
        assert!(value <= INPUT_GAIN_Q12_MAX);
        value
    }
}

pub(crate) struct CaptureProcessor {
    channels: u16,
    selected_first: usize,
    selected_channels: u16,
    output_channels: u16,
    downmix_policy: DownmixPolicy,
    resampler: CaptureRateConverter,
    accumulator_10ms: FrameAccumulator,
    accumulator_20ms: FrameAccumulator,
    select_scratch_i16: Vec<i16>,
    select_scratch_f32: Vec<f32>,
    downmix_scratch: Vec<i16>,
    resample_scratch: Vec<i16>,
    gain_frame: Vec<i16>,
    out_frame: Vec<i16>,
    producer: CaptureRingProducer,
    muted: Arc<AtomicBool>,
    input_gain_level: Arc<InputGain>,
    input_gain: InputGainProcessor,
    callbacks: Arc<AtomicU64>,
    callback_frames: Arc<AtomicU32>,
    dropped_samples: Arc<AtomicU64>,
    rt_priority: LazyRealtimePriorityGuard,
    callback_pts_us_last: Option<u64>,
    callback_frames_last: usize,
    output_pts_us_next: Option<u64>,
}

struct CaptureRateConverter {
    channels: u16,
    left: RateConverter,
    right: Option<RateConverter>,
    left_input: Vec<i16>,
    right_input: Vec<i16>,
    left_output: Vec<i16>,
    right_output: Vec<i16>,
}

impl CaptureRateConverter {
    fn new(source_rate_hz: u32, channels: u16) -> Result<Self, ConvertError> {
        assert!(channels >= u16::from(SOURCE_CHANNELS_MONO));
        assert!(channels <= u16::from(SOURCE_CHANNELS_STEREO));
        let left = RateConverter::new(source_rate_hz, SAMPLE_RATE_HZ)?;
        let right = if channels == 2 {
            Some(RateConverter::new(source_rate_hz, SAMPLE_RATE_HZ)?)
        } else {
            None
        };
        let output_capacity = left.output_frames_max(DEVICE_CHUNK_SAMPLES_MAX);
        assert!(output_capacity > 0);
        let converter = Self {
            channels,
            left,
            right,
            left_input: Vec::with_capacity(DEVICE_CHUNK_SAMPLES_MAX),
            right_input: Vec::with_capacity(DEVICE_CHUNK_SAMPLES_MAX),
            left_output: Vec::with_capacity(output_capacity),
            right_output: Vec::with_capacity(output_capacity),
        };
        assert_eq!(converter.timeline().pending_source_frames(), 0);
        Ok(converter)
    }

    fn process(&mut self, input: &[i16], out: &mut Vec<i16>) {
        let channel_count = usize::from(self.channels);
        assert!(input.len().is_multiple_of(channel_count));
        let input_frames = input.len() / channel_count;
        assert!(input_frames <= DEVICE_CHUNK_SAMPLES_MAX);
        let output_samples_max = self.output_samples_max(input_frames);
        assert!(out.capacity() >= output_samples_max);
        if self.channels == 1 {
            self.left.process(input, out);
            return;
        }
        assert_eq!(self.channels, 2);
        assert!(input.len().is_multiple_of(2));
        self.left_input.clear();
        self.right_input.clear();
        for frame in input.as_chunks::<2>().0 {
            self.left_input.push(frame[0]);
            self.right_input.push(frame[1]);
        }
        self.left.process(&self.left_input, &mut self.left_output);
        self.right
            .as_mut()
            .expect("stereo capture owns a right-channel resampler")
            .process(&self.right_input, &mut self.right_output);
        assert_eq!(self.left_output.len(), self.right_output.len());
        let output_samples = self
            .left_output
            .len()
            .checked_mul(2)
            .expect("bounded stereo resampler sample count fits usize");
        assert!(output_samples <= output_samples_max);
        out.clear();
        for (&left, &right) in self.left_output.iter().zip(&self.right_output) {
            out.push(left);
            out.push(right);
        }
    }

    fn timeline(&self) -> RateConversionTimeline {
        let left = self.left.timeline();
        match self.right.as_ref() {
            Some(right) => {
                assert_eq!(self.channels, u16::from(SOURCE_CHANNELS_STEREO));
                assert_eq!(left, right.timeline());
            }
            None => assert_eq!(self.channels, u16::from(SOURCE_CHANNELS_MONO)),
        }
        left
    }

    fn reset(&mut self) -> RateConversionReset {
        let left = self.left.reset();
        match self.right.as_mut() {
            Some(right) => {
                assert_eq!(self.channels, u16::from(SOURCE_CHANNELS_STEREO));
                assert_eq!(left, right.reset());
            }
            None => assert_eq!(self.channels, u16::from(SOURCE_CHANNELS_MONO)),
        }
        assert_eq!(left.timeline().pending_source_frames(), 0);
        left
    }

    fn source_rate_hz(&self) -> u32 {
        self.left.source_rate_hz()
    }

    fn target_rate_hz(&self) -> u32 {
        self.left.target_rate_hz()
    }

    fn output_samples_max(&self, input_frames: usize) -> usize {
        self.left
            .output_frames_max(input_frames)
            .saturating_mul(usize::from(self.channels))
    }
}

fn capture_timeline_start_pts_us(
    capture_pts_us: u64,
    target_rate_hz: u32,
    timeline: RateConversionTimeline,
) -> u64 {
    assert!(target_rate_hz > 0);
    assert_eq!(timeline.pending_source_frames(), 0);
    let delay_frames = u64::try_from(timeline.filter_delay_target_frames())
        .expect("bounded resampler filter delay fits u64");
    let delay_us = delay_frames
        .checked_mul(MICROSECONDS_PER_SECOND)
        .expect("bounded resampler filter delay duration fits u64")
        / u64::from(target_rate_hz);
    capture_pts_us.saturating_sub(delay_us)
}

impl CaptureProcessor {
    fn selects_every_channel(&self) -> bool {
        self.selected_first == 0 && self.selected_channels == self.channels
    }

    pub(crate) fn process_i16_at(&mut self, interleaved: &[i16], capture_pts_us: u64) {
        self.rt_priority.ensure_acquired();
        self.callbacks.fetch_add(1, Ordering::Relaxed);
        if interleaved.is_empty() {
            return;
        }
        let channels = usize::from(self.channels);
        if !interleaved.len().is_multiple_of(channels) {
            return;
        }
        let frames = interleaved.len() / channels;
        self.callback_frames
            .store(frames.min(u32::MAX as usize) as u32, Ordering::Relaxed);
        self.observe_capture_timestamp(capture_pts_us, frames);
        let dropped_frames = self.record_callback_cap(frames);
        let chunk_samples = DEVICE_CHUNK_SAMPLES_MAX * channels;
        for chunk in interleaved
            .chunks(chunk_samples)
            .take(DEVICE_CALLBACK_CHUNKS_MAX)
        {
            let selected = if self.selects_every_channel() {
                chunk
            } else {
                select_channels(
                    chunk,
                    channels,
                    self.selected_first,
                    usize::from(self.selected_channels),
                    &mut self.select_scratch_i16,
                );
                &self.select_scratch_i16
            };
            let projection = if self.output_channels == 1 {
                let normalise_q12 = self.downmix_policy.observe_i16(selected);
                downmix_i16(
                    selected,
                    self.selected_channels,
                    normalise_q12,
                    &mut self.downmix_scratch,
                )
            } else {
                stereo_i16(selected, self.selected_channels, &mut self.downmix_scratch)
            };
            if projection.is_err() {
                return;
            }
            self.process_downmixed();
        }
        self.finish_callback(capture_pts_us, frames, dropped_frames);
    }

    pub(crate) fn process_f32_at(&mut self, interleaved: &[f32], capture_pts_us: u64) {
        self.rt_priority.ensure_acquired();
        self.callbacks.fetch_add(1, Ordering::Relaxed);
        if interleaved.is_empty() {
            return;
        }
        let channels = usize::from(self.channels);
        if !interleaved.len().is_multiple_of(channels) {
            return;
        }
        let frames = interleaved.len() / channels;
        self.callback_frames
            .store(frames.min(u32::MAX as usize) as u32, Ordering::Relaxed);
        self.observe_capture_timestamp(capture_pts_us, frames);
        let dropped_frames = self.record_callback_cap(frames);
        let chunk_samples = DEVICE_CHUNK_SAMPLES_MAX * channels;
        for chunk in interleaved
            .chunks(chunk_samples)
            .take(DEVICE_CALLBACK_CHUNKS_MAX)
        {
            let selected = if self.selects_every_channel() {
                chunk
            } else {
                select_channels(
                    chunk,
                    channels,
                    self.selected_first,
                    usize::from(self.selected_channels),
                    &mut self.select_scratch_f32,
                );
                &self.select_scratch_f32
            };
            let projection = if self.output_channels == 1 {
                let normalise_q12 = self.downmix_policy.observe_f32(selected);
                downmix_f32(
                    selected,
                    self.selected_channels,
                    normalise_q12,
                    &mut self.downmix_scratch,
                )
            } else {
                stereo_f32(selected, self.selected_channels, &mut self.downmix_scratch)
            };
            if projection.is_err() {
                return;
            }
            self.process_downmixed();
        }
        self.finish_callback(capture_pts_us, frames, dropped_frames);
    }

    #[cfg(target_os = "windows")]
    pub(crate) fn process_silence_at(&mut self, frames: usize, capture_pts_us: u64) {
        self.rt_priority.ensure_acquired();
        self.callbacks.fetch_add(1, Ordering::Relaxed);
        if frames == 0 {
            return;
        }
        self.callback_frames
            .store(frames.min(u32::MAX as usize) as u32, Ordering::Relaxed);
        self.observe_capture_timestamp(capture_pts_us, frames);
        let dropped_frames = self.record_callback_cap(frames);
        for chunk_frames in (0..frames)
            .step_by(DEVICE_CHUNK_SAMPLES_MAX)
            .take(DEVICE_CALLBACK_CHUNKS_MAX)
            .map(|start| DEVICE_CHUNK_SAMPLES_MAX.min(frames - start))
        {
            let output_samples = chunk_frames
                .checked_mul(usize::from(self.output_channels))
                .expect("bounded silent capture sample count fits usize");
            assert!(self.downmix_scratch.capacity() >= output_samples);
            self.downmix_scratch.clear();
            self.downmix_scratch.resize(output_samples, 0);
            self.process_downmixed();
        }
        self.finish_callback(capture_pts_us, frames, dropped_frames);
    }

    #[cfg(target_os = "windows")]
    pub(crate) fn note_capture_discontinuity(&mut self, capture_pts_us: u64) {
        let Some(previous) = self.callback_pts_us_last else {
            return;
        };
        let elapsed_us = (self.callback_frames_last as u64).saturating_mul(MICROSECONDS_PER_SECOND)
            / u64::from(self.resampler.source_rate_hz());
        let gap_us = capture_pts_us.saturating_sub(previous.saturating_add(elapsed_us));
        if gap_us == 0 {
            return;
        }
        let lost_samples = gap_us
            .saturating_mul(u64::from(self.resampler.target_rate_hz()))
            .saturating_mul(u64::from(self.output_channels))
            / MICROSECONDS_PER_SECOND;
        saturating_add_single_writer(&self.dropped_samples, lost_samples);
        self.reset_output_timeline();
        self.output_pts_us_next = None;
    }

    fn process_downmixed(&mut self) {
        self.resampler
            .process(&self.downmix_scratch, &mut self.resample_scratch);
        self.emit_resampled();
    }

    fn observe_capture_timestamp(&mut self, capture_pts_us: u64, frames: usize) {
        assert!(frames > 0);
        let discontinuity = self.callback_pts_us_last.is_some_and(|previous| {
            let elapsed_us = (self.callback_frames_last as u64)
                .saturating_mul(MICROSECONDS_PER_SECOND)
                / u64::from(self.resampler.source_rate_hz());
            capture_pts_us.abs_diff(previous.saturating_add(elapsed_us))
                > CAPTURE_TIMESTAMP_SMOOTH_US
        });
        if discontinuity {
            self.reset_output_timeline();
            self.output_pts_us_next = None;
        }
        if self.output_pts_us_next.is_none() {
            let timeline = self.resampler.timeline();
            self.output_pts_us_next = Some(capture_timeline_start_pts_us(
                capture_pts_us,
                self.resampler.target_rate_hz(),
                timeline,
            ));
        }
        self.callback_pts_us_last = Some(capture_pts_us);
        self.callback_frames_last = frames;
    }

    fn record_callback_cap(&self, frames: usize) -> usize {
        let processed_frames_max = DEVICE_CHUNK_SAMPLES_MAX * DEVICE_CALLBACK_CHUNKS_MAX;
        let dropped_frames = frames.saturating_sub(processed_frames_max);
        if dropped_frames == 0 {
            return 0;
        }
        let dropped_samples = scale_frames_ceil_saturating(
            dropped_frames,
            self.resampler.source_rate_hz(),
            self.resampler.target_rate_hz(),
        )
        .saturating_mul(u64::from(self.output_channels));
        saturating_add_single_writer(&self.dropped_samples, dropped_samples);
        dropped_frames
    }

    fn finish_callback(&mut self, capture_pts_us: u64, frames: usize, dropped_frames: usize) {
        if dropped_frames == 0 {
            return;
        }
        let timeline = self.reset_output_timeline();
        let callback_duration_us = (frames as u64).saturating_mul(MICROSECONDS_PER_SECOND)
            / u64::from(self.resampler.source_rate_hz());
        let callback_end_pts_us = capture_pts_us.saturating_add(callback_duration_us);
        self.output_pts_us_next = Some(capture_timeline_start_pts_us(
            callback_end_pts_us,
            self.resampler.target_rate_hz(),
            timeline,
        ));
    }

    fn reset_output_timeline(&mut self) -> RateConversionTimeline {
        let pending_samples = self
            .accumulator_10ms
            .pending_len()
            .checked_add(self.accumulator_20ms.pending_len())
            .expect("bounded capture timeline backlog fits usize");
        let reset = self.resampler.reset();
        let dropped_resampler_frames = scale_frames_ceil_saturating(
            reset.dropped_source_frames(),
            self.resampler.source_rate_hz(),
            self.resampler.target_rate_hz(),
        );
        let dropped_resampler_samples =
            dropped_resampler_frames.saturating_mul(u64::from(self.output_channels));
        let dropped_samples = (pending_samples as u64).saturating_add(dropped_resampler_samples);
        saturating_add_single_writer(&self.dropped_samples, dropped_samples);
        self.accumulator_10ms.reset();
        self.accumulator_20ms.reset();
        let timeline = reset.timeline();
        assert_eq!(timeline.pending_source_frames(), 0);
        timeline
    }

    fn emit_resampled(&mut self) {
        assert!(self.output_channels >= u16::from(SOURCE_CHANNELS_MONO));
        assert!(self.output_channels <= u16::from(SOURCE_CHANNELS_STEREO));
        let output_channels = usize::from(self.output_channels);
        let frame_samples_10ms = FRAME_SAMPLES_10MS * output_channels;
        let frame_samples_20ms = FRAME_SAMPLES_20MS * output_channels;
        let muted = self.muted.load(Ordering::Relaxed);
        let gain_q12 = self.input_gain_level.q12();
        let input_gain = &mut self.input_gain;
        let gain_frame = &mut self.gain_frame;
        let producer = &mut self.producer;
        let acc20 = &mut self.accumulator_20ms;
        let out_frame = &mut self.out_frame;
        let output_pts_us_next = &mut self.output_pts_us_next;
        self.accumulator_10ms
            .push(&self.resample_scratch, |chunk_10ms| {
                assert_eq!(chunk_10ms.len(), frame_samples_10ms);
                gain_frame.clear();
                gain_frame.extend_from_slice(chunk_10ms);
                input_gain.process(gain_frame, gain_q12);
                if muted {
                    gain_frame.fill(0);
                }
                acc20.push(gain_frame, |frame_20ms| {
                    assert_eq!(frame_20ms.len(), frame_samples_20ms);
                    out_frame.clear();
                    out_frame.extend_from_slice(frame_20ms);
                    let pts_us = output_pts_us_next
                        .expect("capture timestamp established before frame emission");
                    *output_pts_us_next = Some(pts_us.saturating_add(20_000));
                    producer.push_frame_at(out_frame, pts_us);
                });
            });
    }
}

impl Drop for CaptureProcessor {
    fn drop(&mut self) {
        if std::thread::panicking() {
            return;
        }
        self.reset_output_timeline();
    }
}

#[cfg(target_os = "windows")]
type CaptureTransport = crate::audio::io::capture_wasapi::WindowsCaptureStream;

#[cfg(all(not(target_os = "windows"), not(target_os = "macos")))]
type CaptureTransport = Stream;

#[cfg(target_os = "macos")]
enum CaptureTransport {
    CoreAudio(Stream),
    VoiceProcessing,
}

pub struct CaptureStream {
    stream: CaptureTransport,
    muted: Arc<AtomicBool>,
    callbacks: Arc<AtomicU64>,
    callback_frames: Arc<AtomicU32>,
    dropped_samples: Arc<AtomicU64>,
    device_lost: Arc<AtomicBool>,
    device_format: DeviceStreamFormat,
    downmix_metrics: Arc<DownmixMetrics>,
    callback_priority_outcome: PriorityOutcomeProbe,
    processing_state: CaptureProcessingState,
}

impl CaptureStream {
    pub fn set_muted(&self, muted: bool) {
        self.muted.store(muted, Ordering::Relaxed);
    }

    pub fn is_muted(&self) -> bool {
        self.muted.load(Ordering::Relaxed)
    }

    pub fn callbacks(&self) -> u64 {
        self.callbacks.load(Ordering::Relaxed)
    }

    pub fn callback_frames(&self) -> u32 {
        self.callback_frames.load(Ordering::Relaxed)
    }

    pub fn dropped_samples(&self) -> u64 {
        self.dropped_samples.load(Ordering::Relaxed)
    }

    pub fn device_lost(&self) -> bool {
        self.device_lost.load(Ordering::Acquire)
    }

    pub(crate) fn mark_device_lost(&self) {
        self.device_lost.store(true, Ordering::Release);
    }

    #[cfg(target_os = "macos")]
    pub(crate) fn device_lost_handle(&self) -> Arc<AtomicBool> {
        Arc::clone(&self.device_lost)
    }

    pub fn source_rate_hz(&self) -> u32 {
        self.device_format.rate_hz()
    }

    pub fn source_channels(&self) -> u16 {
        self.device_format.channels()
    }

    pub fn buffer_frames_min(&self) -> Option<u32> {
        self.device_format.buffer_frames_min()
    }

    pub fn buffer_frames_max(&self) -> Option<u32> {
        self.device_format.buffer_frames_max()
    }

    pub fn downmix_active_channels(&self) -> u32 {
        self.downmix_metrics.active_channels()
    }

    pub fn downmix_normalise_q12(&self) -> u32 {
        self.downmix_metrics.normalise_q12()
    }

    pub fn callback_priority_outcome(&self) -> PriorityAcquireOutcome {
        self.callback_priority_outcome.snapshot()
    }

    pub fn callback_priority_path(&self) -> PriorityPath {
        self.callback_priority_outcome.path()
    }

    pub fn processing_state(&self) -> CaptureProcessingState {
        self.processing_state
    }

    #[cfg(target_os = "macos")]
    pub(crate) fn set_processing_state(&mut self, state: CaptureProcessingState) {
        self.processing_state = state;
    }

    pub fn play(&self) -> Result<(), CaptureError> {
        #[cfg(target_os = "windows")]
        {
            self.stream.play().map_err(CaptureError::Windows)
        }
        #[cfg(target_os = "macos")]
        {
            match &self.stream {
                CaptureTransport::CoreAudio(stream) => {
                    stream.play().map_err(|_| CaptureError::StreamPlay)
                }
                CaptureTransport::VoiceProcessing => Ok(()),
            }
        }
        #[cfg(all(not(target_os = "windows"), not(target_os = "macos")))]
        {
            self.stream.play().map_err(|_| CaptureError::StreamPlay)
        }
    }

    pub fn pause(&self) -> Result<(), CaptureError> {
        #[cfg(target_os = "windows")]
        {
            self.stream.pause().map_err(CaptureError::Windows)
        }
        #[cfg(target_os = "macos")]
        {
            match &self.stream {
                CaptureTransport::CoreAudio(stream) => {
                    stream.pause().map_err(|_| CaptureError::StreamPlay)
                }
                CaptureTransport::VoiceProcessing => Ok(()),
            }
        }
        #[cfg(all(not(target_os = "windows"), not(target_os = "macos")))]
        {
            self.stream.pause().map_err(|_| CaptureError::StreamPlay)
        }
    }
}

#[cfg(target_os = "macos")]
pub(crate) struct VoiceProcessingCaptureFormat {
    pub rate_hz: u32,
    pub buffer_frames_min: Option<u32>,
    pub buffer_frames_max: Option<u32>,
    pub agc_enabled: bool,
}

#[cfg(target_os = "macos")]
pub(crate) struct VoiceProcessingCapture {
    pub stream: CaptureStream,
    pub consumer: CaptureRingConsumer,
    pub processor: CaptureProcessor,
}

pub struct CaptureBuilder {
    muted: Arc<AtomicBool>,
    output_channels: u16,
    input_channels: InputChannels,
    input_gain: Arc<InputGain>,
    callback_priority_request: AudioCallbackPriorityRequest,
    #[cfg(target_os = "windows")]
    os_effects: bool,
}

struct CaptureProcessorSetup {
    channels: u16,
    input_channels: InputChannels,
    output_channels: u16,
    source_rate_hz: u32,
    producer: CaptureRingProducer,
    callbacks: Arc<AtomicU64>,
    callback_frames: Arc<AtomicU32>,
    dropped_samples: Arc<AtomicU64>,
    downmix_metrics: Arc<DownmixMetrics>,
    callback_priority_stream: AudioCallbackPriorityStream,
}

#[cfg(not(target_os = "windows"))]
struct CaptureStreamRequest<'a> {
    device: &'a Device,
    config: StreamConfig,
    sample_format: SampleFormat,
    processor: CaptureProcessor,
    device_lost: Arc<AtomicBool>,
}

impl CaptureBuilder {
    pub fn new() -> Self {
        Self {
            muted: Arc::new(AtomicBool::new(false)),
            output_channels: 1,
            input_channels: InputChannels::default(),
            input_gain: InputGain::unity(),
            callback_priority_request: AudioCallbackPriorityRequest::new(),
            #[cfg(target_os = "windows")]
            os_effects: false,
        }
    }

    pub fn with_muted(mut self, muted: Arc<AtomicBool>) -> Self {
        self.muted = muted;
        self
    }

    pub fn with_output_channels(mut self, channels: u8) -> Self {
        assert!(channels >= SOURCE_CHANNELS_MONO);
        assert!(channels <= SOURCE_CHANNELS_STEREO);
        self.output_channels = u16::from(channels);
        self
    }

    pub fn with_input_channels(mut self, input_channels: InputChannels) -> Self {
        self.input_channels = input_channels;
        self
    }

    #[cfg(target_os = "windows")]
    pub fn with_os_effects(mut self, os_effects: bool) -> Self {
        self.os_effects = os_effects;
        self
    }

    pub fn with_input_gain(mut self, input_gain: Arc<InputGain>) -> Self {
        self.input_gain = input_gain;
        self
    }

    pub(crate) fn with_callback_priority_request(
        mut self,
        request: AudioCallbackPriorityRequest,
    ) -> Self {
        self.callback_priority_request = request;
        self
    }

    pub fn open(
        mut self,
        device: &Device,
        config: SupportedStreamConfig,
    ) -> Result<(CaptureStream, CaptureRingConsumer), CaptureError> {
        let channels = config.channels();
        if !(1..=CHANNELS_MAX).contains(&channels) {
            return Err(CaptureError::ChannelsOutOfRange { channels });
        }
        if channels < self.output_channels {
            return Err(CaptureError::RequestedChannelsUnavailable {
                requested: self.output_channels,
                available: channels,
            });
        }
        let source_rate_hz = config.sample_rate();
        validate_sample_rate(source_rate_hz).map_err(CaptureError::Convert)?;
        let sample_format = config.sample_format();
        let device_format = DeviceStreamFormat::from_supported(&config);
        let output_channels =
            u8::try_from(self.output_channels).expect("capture output channels fit u8");
        let (producer, consumer) =
            CaptureRing::create_for_channels(CAPTURE_RING_CAP_SAMPLES, output_channels)
                .map_err(|_| CaptureError::StreamBuild)?;
        let dropped_samples = producer.dropped_handle();
        let callbacks = Arc::new(AtomicU64::new(0));
        let callback_frames = Arc::new(AtomicU32::new(0));
        let downmix_metrics = DownmixMetrics::new(self.input_channels.window(channels).1);
        let callback_priority_stream = self.callback_priority_request.begin_stream();
        let callback_priority_outcome = callback_priority_stream.outcome_probe();
        let device_lost = Arc::new(AtomicBool::new(false));
        let processor = self.build_processor(CaptureProcessorSetup {
            channels,
            input_channels: self.input_channels,
            output_channels: self.output_channels,
            source_rate_hz,
            producer,
            callbacks: Arc::clone(&callbacks),
            callback_frames: Arc::clone(&callback_frames),
            dropped_samples: Arc::clone(&dropped_samples),
            downmix_metrics: Arc::clone(&downmix_metrics),
            callback_priority_stream,
        })?;
        #[cfg(not(target_os = "macos"))]
        let stream_config: StreamConfig = config.config();
        #[cfg(target_os = "macos")]
        let stream_config = StreamConfig {
            buffer_size: device_format.capture_buffer_size(),
            ..config.config()
        };
        #[cfg(target_os = "windows")]
        let (stream, processing_state) = {
            let device_id = device
                .id()
                .map_err(|_| WindowsCaptureError::stage(WindowsCaptureStage::EndpointId))?
                .to_string();
            crate::audio::io::capture_wasapi::open(
                crate::audio::io::capture_wasapi::CaptureWasapiRequest {
                    device_id,
                    config: stream_config,
                    sample_format,
                    processor,
                    os_effects: self.os_effects,
                    device_lost: Arc::clone(&device_lost),
                },
            )?
        };
        #[cfg(not(target_os = "windows"))]
        let (stream, processing_state) = {
            let stream = build_stream(CaptureStreamRequest {
                device,
                config: stream_config,
                sample_format,
                processor,
                device_lost: Arc::clone(&device_lost),
            })?;
            #[cfg(target_os = "macos")]
            let stream = CaptureTransport::CoreAudio(stream);
            (stream, CaptureProcessingState::default())
        };
        let processing_state = CaptureProcessingState {
            input_channels: self.input_channels,
            device_channels: channels,
            ..processing_state
        };
        Ok((
            CaptureStream {
                stream,
                muted: self.muted,
                callbacks,
                callback_frames,
                dropped_samples,
                device_lost,
                device_format,
                downmix_metrics,
                callback_priority_outcome,
                processing_state,
            },
            consumer,
        ))
    }

    #[cfg(target_os = "macos")]
    pub(crate) fn prepare_voice_processing(
        mut self,
        format: VoiceProcessingCaptureFormat,
    ) -> Result<VoiceProcessingCapture, CaptureError> {
        validate_sample_rate(format.rate_hz).map_err(CaptureError::Convert)?;
        assert_eq!(self.output_channels, 1);
        let device_format = DeviceStreamFormat::new(
            format.rate_hz,
            1,
            format.buffer_frames_min,
            format.buffer_frames_max,
        );
        let (producer, consumer) =
            CaptureRing::create(CAPTURE_RING_CAP_SAMPLES).map_err(|_| CaptureError::StreamBuild)?;
        let dropped_samples = producer.dropped_handle();
        let callbacks = Arc::new(AtomicU64::new(0));
        let callback_frames = Arc::new(AtomicU32::new(0));
        let downmix_metrics = DownmixMetrics::new(1);
        let callback_priority_stream = self.callback_priority_request.begin_stream();
        let callback_priority_outcome = callback_priority_stream.outcome_probe();
        let device_lost = Arc::new(AtomicBool::new(false));
        let processor = self.build_processor(CaptureProcessorSetup {
            channels: 1,
            input_channels: self.input_channels,
            output_channels: 1,
            source_rate_hz: format.rate_hz,
            producer,
            callbacks: Arc::clone(&callbacks),
            callback_frames: Arc::clone(&callback_frames),
            dropped_samples: Arc::clone(&dropped_samples),
            downmix_metrics: Arc::clone(&downmix_metrics),
            callback_priority_stream,
        })?;
        let processing_state = CaptureProcessingState {
            input_channels: self.input_channels,
            device_channels: 1,
            mode: CaptureProcessingMode::MacOsVoiceProcessing,
            os_effects_requested: false,
            raw_processing_supported: None,
            effects_probe: CaptureEffectsProbeState::NotApplicable,
            ducking: CaptureDuckingState::default(),
            os_effects: CaptureOsEffects {
                acoustic_echo_cancellation: true,
                noise_suppression: true,
                automatic_gain_control: format.agc_enabled,
                deep_noise_suppression: false,
            },
            voice_processing_fallback: None,
            voice_processing_fallback_code: None,
        };
        let stream = CaptureStream {
            stream: CaptureTransport::VoiceProcessing,
            muted: self.muted,
            callbacks,
            callback_frames,
            dropped_samples,
            device_lost,
            device_format,
            downmix_metrics,
            callback_priority_outcome,
            processing_state,
        };
        Ok(VoiceProcessingCapture {
            stream,
            consumer,
            processor,
        })
    }

    fn build_processor(
        &mut self,
        setup: CaptureProcessorSetup,
    ) -> Result<CaptureProcessor, CaptureError> {
        let CaptureProcessorSetup {
            channels,
            input_channels,
            output_channels,
            source_rate_hz,
            producer,
            callbacks,
            callback_frames,
            dropped_samples,
            downmix_metrics,
            callback_priority_stream,
        } = setup;
        let resampler = CaptureRateConverter::new(source_rate_hz, output_channels)
            .map_err(CaptureError::Convert)?;
        let resample_capacity = resampler.output_samples_max(DEVICE_CHUNK_SAMPLES_MAX);
        assert!(resample_capacity > 0);
        assert!(output_channels >= u16::from(SOURCE_CHANNELS_MONO));
        assert!(output_channels <= u16::from(SOURCE_CHANNELS_STEREO));
        let output_channel_count = usize::from(output_channels);
        let frame_samples_10ms = FRAME_SAMPLES_10MS
            .checked_mul(output_channel_count)
            .expect("bounded 10 ms capture frame size fits usize");
        let frame_samples_20ms = FRAME_SAMPLES_20MS
            .checked_mul(output_channel_count)
            .expect("bounded 20 ms capture frame size fits usize");
        let (selected_first, selected_channels) = input_channels.window(channels);
        let select_capacity = DEVICE_CHUNK_SAMPLES_MAX * usize::from(selected_channels);
        let processor = CaptureProcessor {
            channels,
            selected_first,
            selected_channels,
            output_channels,
            downmix_policy: DownmixPolicy::new(selected_channels, source_rate_hz, downmix_metrics),
            resampler,
            accumulator_10ms: FrameAccumulator::new(frame_samples_10ms),
            accumulator_20ms: FrameAccumulator::new(frame_samples_20ms),
            select_scratch_i16: Vec::with_capacity(select_capacity),
            select_scratch_f32: Vec::with_capacity(select_capacity),
            downmix_scratch: Vec::with_capacity(DEVICE_CHUNK_SAMPLES_MAX * output_channel_count),
            resample_scratch: Vec::with_capacity(resample_capacity),
            gain_frame: Vec::with_capacity(frame_samples_10ms),
            out_frame: Vec::with_capacity(frame_samples_20ms),
            producer,
            muted: Arc::clone(&self.muted),
            input_gain_level: Arc::clone(&self.input_gain),
            input_gain: InputGainProcessor::new(),
            callbacks,
            callback_frames,
            dropped_samples,
            rt_priority: LazyRealtimePriorityGuard::for_audio_callback(callback_priority_stream),
            callback_pts_us_last: None,
            callback_frames_last: 0,
            output_pts_us_next: None,
        };
        assert_eq!(
            processor.accumulator_10ms.frame_samples(),
            FRAME_SAMPLES_10MS * output_channel_count
        );
        assert_eq!(
            processor.accumulator_20ms.frame_samples(),
            FRAME_SAMPLES_20MS * output_channel_count
        );
        Ok(processor)
    }
}

impl Default for CaptureBuilder {
    fn default() -> Self {
        CaptureBuilder::new()
    }
}

#[cfg(not(target_os = "windows"))]
fn build_stream(request: CaptureStreamRequest<'_>) -> Result<Stream, CaptureError> {
    let CaptureStreamRequest {
        device,
        config,
        sample_format,
        mut processor,
        device_lost,
    } = request;
    let callback_device_lost = Arc::clone(&device_lost);
    let err_cb = move |_err| {
        device_lost.store(true, Ordering::Release);
    };
    match sample_format {
        SampleFormat::I16 => device.build_input_stream(
            config,
            move |data: &[i16], info: &InputCallbackInfo| {
                if callback_device_lost.load(Ordering::Acquire) {
                    return;
                }
                if !data.len().is_multiple_of(usize::from(processor.channels)) {
                    callback_device_lost.store(true, Ordering::Release);
                    return;
                }
                let result = catch_unwind(AssertUnwindSafe(|| {
                    processor.process_i16_at(data, stream_pts_us(info));
                }));
                if result.is_err() {
                    callback_device_lost.store(true, Ordering::Release);
                }
            },
            err_cb,
            Some(STREAM_BUILD_TIMEOUT),
        ),
        SampleFormat::F32 => device.build_input_stream(
            config,
            move |data: &[f32], info: &InputCallbackInfo| {
                if callback_device_lost.load(Ordering::Acquire) {
                    return;
                }
                if !data.len().is_multiple_of(usize::from(processor.channels)) {
                    callback_device_lost.store(true, Ordering::Release);
                    return;
                }
                let result = catch_unwind(AssertUnwindSafe(|| {
                    processor.process_f32_at(data, stream_pts_us(info));
                }));
                if result.is_err() {
                    callback_device_lost.store(true, Ordering::Release);
                }
            },
            err_cb,
            Some(STREAM_BUILD_TIMEOUT),
        ),
        _ => return Err(CaptureError::UnsupportedSampleFormat),
    }
    .map_err(|_| CaptureError::StreamBuild)
}

#[cfg(not(target_os = "windows"))]
fn stream_pts_us(info: &InputCallbackInfo) -> u64 {
    let pts_us = info.timestamp().capture.as_nanos() / 1_000;
    pts_us.min(u128::from(u64::MAX)) as u64
}

pub fn open_capture(
    selected_id: Option<&str>,
    builder: CaptureBuilder,
) -> Result<(CaptureStream, CaptureRingConsumer), CaptureError> {
    let device = resolve_device(DeviceDirection::Input, selected_id)?;
    assert!(builder.output_channels >= u16::from(SOURCE_CHANNELS_MONO));
    assert!(builder.output_channels <= u16::from(SOURCE_CHANNELS_STEREO));
    let requested_channels = builder
        .input_channels
        .device_channels_min(builder.output_channels);
    let config = pick_config(&device, DeviceDirection::Input, requested_channels)?;
    builder.open(&device, config)
}
