// SPDX-License-Identifier: AGPL-3.0-or-later

#![deny(clippy::too_many_lines)]

pub mod master_gain;
pub mod source_ring;

pub use master_gain::{MASTER_GAIN_MAX, MASTER_GAIN_UNITY_Q12, MasterGain};
pub use source_ring::{
    AUDIO_OUTPUT_FRAMES, AUDIO_SAMPLE_RATE_HZ_MAX, AUDIO_SAMPLE_RATE_HZ_MIN, SOURCE_CHANNELS_MONO,
    SOURCE_CHANNELS_STEREO, SourceRing, SourceRingConsumer, SourceRingProducer,
};

#[derive(Debug, PartialEq, Eq, Clone)]
pub enum AudioMixError {
    ZeroCapacity,
    CapacityExceedsLimit { requested: usize, limit: usize },
    SampleRateOutOfRange { sample_rate_hz: u32 },
}

impl core::fmt::Display for AudioMixError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            AudioMixError::ZeroCapacity => write!(f, "ring capacity must be non-zero"),
            AudioMixError::CapacityExceedsLimit { requested, limit } => {
                write!(f, "ring capacity {requested} exceeds hard limit {limit}",)
            }
            AudioMixError::SampleRateOutOfRange { sample_rate_hz } => {
                write!(f, "sample rate {sample_rate_hz} hz outside accepted range")
            }
        }
    }
}

impl std::error::Error for AudioMixError {}
