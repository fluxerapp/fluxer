// SPDX-License-Identifier: AGPL-3.0-or-later

#![deny(clippy::too_many_lines)]

pub mod codec;
pub mod stream;

pub use codec::{
    AudioApplication, AudioBandwidth, AudioChannels, AudioSignal, BITRATE_BPS_MAX, BITRATE_BPS_MIN,
    CHANNELS_MONO, CHANNELS_STEREO, COMPLEXITY_MAX, DECODER_COMPLEXITY_DEEP_PLC,
    DRED_DURATION_FRAMES_MAX, DRED_RECOVER_SAMPLES_MAX, FEC_PACKET_LOSS_PERC_DEFAULT,
    FRAME_DURATION_MS, OPUS_DTX_PACKET_LEN_MAX, OPUS_ENCODE_BUFFER_LEN, OPUS_PACKET_LEN_MAX,
    OpusDecoder, OpusEncodeOutcome, OpusEncoder, OpusEncoderConfig, SAMPLE_RATE_HZ,
    SAMPLES_PER_CHANNEL_20MS, opus_packet_has_lbrr, opus_packet_samples_per_channel,
};
pub use stream::{CaptureEncoder, SAMPLES_PER_CHANNEL_10MS};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AudioCodecError {
    BitrateOutOfRange { bitrate_bps: u32 },
    ComplexityOutOfRange { complexity: u8 },
    PacketLossPercOutOfRange { percent: u8 },
    DredDurationOutOfRange { frames: u8 },
    FrameSize { len: usize, expected: usize },
    NonFinitePcmSample { index: usize },
    PcmSampleOutOfRange { index: usize },
    OutputTooSmall { len: usize, need: usize },
    EmptyPacket,
    PacketTooLarge { len: usize, limit: usize },
    PacketDurationUnreadable,
    UnsupportedFrameDuration { samples: usize },
    DredOffsetOutOfRange { samples: usize },
    EncoderInit,
    EncoderConfigure,
    Encode,
    DecoderInit,
    DecoderConfigure,
    Decode,
    DredInit,
    DredParse,
    DredDecode,
}

impl core::fmt::Display for AudioCodecError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            AudioCodecError::BitrateOutOfRange { bitrate_bps } => {
                write!(
                    f,
                    "bitrate {bitrate_bps} out of range [{BITRATE_BPS_MIN}, {BITRATE_BPS_MAX}]"
                )
            }
            AudioCodecError::ComplexityOutOfRange { complexity } => {
                write!(f, "complexity {complexity} exceeds {COMPLEXITY_MAX}")
            }
            AudioCodecError::PacketLossPercOutOfRange { percent } => {
                write!(f, "packet loss percentage {percent} exceeds 100")
            }
            AudioCodecError::DredDurationOutOfRange { frames } => {
                write!(
                    f,
                    "dred duration {frames} exceeds {DRED_DURATION_FRAMES_MAX}"
                )
            }
            AudioCodecError::FrameSize { len, expected } => {
                write!(f, "pcm frame length {len} must be {expected} samples")
            }
            AudioCodecError::NonFinitePcmSample { index } => {
                write!(f, "pcm sample at index {index} must be finite")
            }
            AudioCodecError::PcmSampleOutOfRange { index } => {
                write!(
                    f,
                    "pcm sample at index {index} must be normalized to [-1.0, 1.0]"
                )
            }
            AudioCodecError::OutputTooSmall { len, need } => {
                write!(
                    f,
                    "decode output buffer length {len} must be at least {need}"
                )
            }
            AudioCodecError::EmptyPacket => write!(f, "opus packet must be non-empty"),
            AudioCodecError::PacketTooLarge { len, limit } => {
                write!(f, "opus packet length {len} exceeds {limit} bytes")
            }
            AudioCodecError::PacketDurationUnreadable => {
                write!(f, "opus packet duration could not be read")
            }
            AudioCodecError::UnsupportedFrameDuration { samples } => {
                write!(
                    f,
                    "opus packet duration {samples} samples per channel must be {SAMPLES_PER_CHANNEL_20MS}"
                )
            }
            AudioCodecError::DredOffsetOutOfRange { samples } => {
                write!(
                    f,
                    "opus dred offset {samples} exceeds {DRED_RECOVER_SAMPLES_MAX} samples"
                )
            }
            AudioCodecError::EncoderInit => write!(f, "opus encoder init failed"),
            AudioCodecError::EncoderConfigure => write!(f, "opus encoder configure failed"),
            AudioCodecError::Encode => write!(f, "opus encode failed"),
            AudioCodecError::DecoderInit => write!(f, "opus decoder init failed"),
            AudioCodecError::DecoderConfigure => write!(f, "opus decoder configure failed"),
            AudioCodecError::Decode => write!(f, "opus decode failed"),
            AudioCodecError::DredInit => write!(f, "opus dred decoder init failed"),
            AudioCodecError::DredParse => write!(f, "opus dred parse failed"),
            AudioCodecError::DredDecode => write!(f, "opus dred decode failed"),
        }
    }
}

impl std::error::Error for AudioCodecError {}
