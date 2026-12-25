// SPDX-License-Identifier: AGPL-3.0-or-later

#![deny(clippy::too_many_lines)]

pub mod capture;
#[cfg(target_os = "windows")]
mod capture_effects;
#[cfg(target_os = "windows")]
mod capture_path;
#[cfg(target_os = "windows")]
mod capture_wasapi;
pub mod convert;
mod device_format;
mod downmix_policy;
pub mod echo_reference;
pub mod engine;
pub mod enumerate;
mod lifecycle;
#[cfg(target_os = "macos")]
mod mac_device_label;
#[cfg(target_os = "macos")]
pub mod mac_vpio;
#[cfg(any(target_os = "windows", target_os = "linux"))]
pub(crate) mod output_loopback;
#[cfg(target_os = "linux")]
mod output_loopback_pipewire;
#[cfg(target_os = "windows")]
mod output_loopback_wasapi;
#[cfg(target_os = "linux")]
mod pipewire_default;
pub mod playout;
pub mod playout_pull;
pub mod render_identity;
pub mod ring;
mod rt_callback;
pub mod streams_output;
#[cfg(feature = "virtual-audio")]
pub mod virtual_audio;

pub use capture::{
    CaptureBuilder, CaptureDuckingState, CaptureDuckingStep, CaptureEffectsProbeError,
    CaptureEffectsProbeState, CaptureError, CaptureOsEffects, CaptureProcessingMode,
    CaptureProcessingState, CaptureStream, INPUT_GAIN_MAX, INPUT_GAIN_Q12_MAX,
    INPUT_GAIN_UNITY_Q12, InputChannels, InputGain, MacVoiceProcessingFallbackReason,
    input_gain_q12_from_volume, open_capture,
};
#[cfg(target_os = "windows")]
pub use capture::{WindowsCaptureError, WindowsCaptureStage};
pub use convert::{
    CHANNELS_MAX, ConvertError, DEVICE_SAMPLE_RATE_HZ_MAX, DEVICE_SAMPLE_RATE_HZ_MIN,
    FRAME_SAMPLES_10MS, FRAME_SAMPLES_20MS, FrameAccumulator, RateConversionReset,
    RateConversionTimeline, RateConverter, SAMPLE_RATE_HZ, downmix_f32, downmix_i16, f32_to_i16,
    i16_to_f32, stereo_f32, stereo_i16, validate_sample_rate,
};
pub use echo_reference::{
    ECHO_REFERENCE_FRAMES_PER_CAPTURE, EchoReference, EchoReferenceFrame, EchoReferenceFrames,
    OutputLoopbackStatus,
};
pub use engine::{
    AudioIoCounters, AudioIoError, CaptureBackend, CaptureSession, EchoCanceller,
    LocalPlayoutFrame, PlayoutDevice, PowerThrottlingOutcome, VoiceAudioIo,
    VoiceProcessingFallback,
};
pub use enumerate::{
    AudioBackend, CHROMIUM_TRANSPORT_SUFFIXES, DEVICE_ID_BYTES_MAX, DeviceDirection, DeviceError,
    DeviceIdError, DeviceInfo, audio_backend, list_devices, pick_config, resolve_device,
    validate_device_id,
};
pub use lifecycle::{AudioIoController, AudioIoPump, AudioIoRuntime};
pub use playout::{
    LOCAL_PLAYOUT_PUSH_FRAMES_MAX, PlayoutBuilder, PlayoutError, PlayoutStream, open_playout,
};
pub use playout_pull::{
    PlayoutPull, REMOTE_PLAYOUT_STREAMS_MAX, RemotePacket, RemotePlayout, RemotePlayoutStats,
};
pub use render_identity::{PlayoutBucket, SPLIT_SUPPORTED, playout_bucket};
pub use ring::{
    CAPTURE_RING_CAP_SAMPLES, CaptureRing, CaptureRingConsumer, CaptureRingProducer,
    RENDER_REF_RING_CAP_SAMPLES, RenderRefConsumer, RenderRefProducer, RenderRefRing, RingError,
};
pub use streams_output::StreamsOutputChoice;
