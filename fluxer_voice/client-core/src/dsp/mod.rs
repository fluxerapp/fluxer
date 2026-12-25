// SPDX-License-Identifier: AGPL-3.0-or-later

mod chain;
#[cfg(feature = "deepfilternet")]
mod deepfilternet;
mod noise;
mod processor;
mod reference;
mod resample;
mod rnnoise;
mod vad;

pub use chain::{CaptureChain, CaptureConfig, CaptureStats, Frame10ms};
#[cfg(feature = "deepfilternet")]
pub use deepfilternet::{
    DEEP_FILTER_ATTENUATION_LIMIT_DB, DeepFilterError, DeepFilterModel, DeepFilterProcessor,
};
pub use noise::{
    DEEP_FILTER_FRAME_BUDGET_US, DEEP_FILTER_LOAD_WINDOW_FRAMES, DEEP_FILTER_RETRY_FRAMES,
    DEEP_FILTER_RETRY_MAX_FRAMES, DeepFilterLoad, LoadChange, NoiseStage, NoiseStageError, NsMode,
};
pub use processor::{AecMetrics, ApmConfig, AudioProcessor, SonoraProcessor};
pub use reference::ReferenceSource;
pub use rnnoise::RnnoiseProcessor;
pub use vad::VadThresholds;

pub const SAMPLE_RATE_HZ: u32 = 48_000;
pub const FRAME_SAMPLES: usize = 480;
pub const MAX_CHANNELS: u16 = 2;
pub const MIN_INPUT_RATE_HZ: u32 = 8_000;
pub const MAX_INPUT_RATE_HZ: u32 = 192_000;
pub const MAX_INPUT_MS_PER_CALL: u32 = 100;

const _: () = assert!(FRAME_SAMPLES == SAMPLE_RATE_HZ as usize / 100);
const _: () = assert!(MIN_INPUT_RATE_HZ <= SAMPLE_RATE_HZ);
const _: () = assert!(SAMPLE_RATE_HZ <= MAX_INPUT_RATE_HZ);

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
#[non_exhaustive]
pub enum DspError {
    #[error("sample rate {rate} hz is not supported")]
    UnsupportedSampleRate { rate: u32 },
    #[error("channel count {channels} outside [1, {MAX_CHANNELS}]")]
    UnsupportedChannels { channels: u16 },
    #[error("channels mismatch: expected={expected} observed={observed}")]
    ChannelsMismatch { expected: u16, observed: u16 },
    #[error("frame length mismatch: expected={expected} observed={observed}")]
    FrameLengthMismatch { expected: usize, observed: usize },
    #[error("input of {frames} frames is longer than {max} frames")]
    InputTooLong { frames: usize, max: usize },
    #[error("missing is a reference state, not a reference input")]
    MissingIsNotAReference,
    #[error("noise suppression needs mono capture")]
    NsUnavailableForStereo,
    #[error("DeepFilterNet noise suppression has no stage installed")]
    DeepFilterStageMissing,
    #[error("noise stage failed: {0}")]
    NoiseStage(#[from] NoiseStageError),
    #[error("voice activity thresholds must satisfy 0 <= off < on <= 1")]
    InvalidVadThresholds,
    #[error("audio processor failed")]
    ProcessingFailed,
}
