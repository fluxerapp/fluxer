// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::audio::opus::{
    AudioChannels, AudioCodecError, CaptureEncoder, OpusEncodeOutcome, OpusEncoderConfig,
    SAMPLE_RATE_HZ, SAMPLES_PER_CHANNEL_10MS,
};
use crate::host::pump::audio_level_dbov;

pub const SCREEN_AUDIO_BITRATE_BPS: u32 = 128_000;
pub const SCREEN_AUDIO_SAMPLE_RATE_HZ: u32 = SAMPLE_RATE_HZ;
pub const SCREEN_AUDIO_CHANNELS_MAX: u32 = 2;
pub const SCREEN_AUDIO_CHUNK_FRAMES_MAX: usize = SCREEN_AUDIO_SAMPLE_RATE_HZ as usize;
pub const SCREEN_AUDIO_CHUNKS_QUEUED_MAX: usize = 64;

const STEREO: usize = 2;
const FRAME_SAMPLES: usize = SAMPLES_PER_CHANNEL_10MS * STEREO;
const SILENT_FRAMES_PER_PACKET: u8 = 2;

const _: () = assert!(SCREEN_AUDIO_CHUNKS_QUEUED_MAX > 0);
const _: () = assert!(SCREEN_AUDIO_CHUNK_FRAMES_MAX >= SAMPLES_PER_CHANNEL_10MS);

#[derive(Debug, Clone, PartialEq)]
pub struct ScreenAudioPcm {
    samples: Vec<f32>,
    channels: usize,
    generation: Option<i64>,
}

impl ScreenAudioPcm {
    #[must_use]
    pub fn new(samples: Vec<f32>, sample_rate: u32, channels: u32) -> Option<Self> {
        if sample_rate != SCREEN_AUDIO_SAMPLE_RATE_HZ
            || !(1..=SCREEN_AUDIO_CHANNELS_MAX).contains(&channels)
        {
            return None;
        }
        let channels = channels as usize;
        let frames = samples.len() / channels;
        if frames == 0
            || !samples.len().is_multiple_of(channels)
            || frames > SCREEN_AUDIO_CHUNK_FRAMES_MAX
        {
            return None;
        }
        Some(Self {
            samples,
            channels,
            generation: None,
        })
    }

    #[must_use]
    pub fn for_generation(mut self, generation: i64) -> Self {
        self.generation = Some(generation);
        self
    }

    #[must_use]
    pub fn frames(&self) -> usize {
        self.samples.len() / self.channels
    }

    #[must_use]
    pub fn generation(&self) -> Option<i64> {
        self.generation
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ScreenAudioPacket<'a> {
    Opus { packet: &'a [u8], level_dbov: u8 },
    Silence,
}

pub trait ScreenAudioEncode: Send {
    fn push(
        &mut self,
        pcm: &ScreenAudioPcm,
        muted: bool,
        emit: &mut dyn FnMut(ScreenAudioPacket<'_>),
    ) -> Result<(), AudioCodecError>;
}

pub trait ScreenAudioEncoders: Send {
    fn create(&mut self) -> Result<Box<dyn ScreenAudioEncode>, AudioCodecError>;
}

pub struct OpusScreenAudioEncoders;

impl ScreenAudioEncoders for OpusScreenAudioEncoders {
    fn create(&mut self) -> Result<Box<dyn ScreenAudioEncode>, AudioCodecError> {
        Ok(Box::new(ScreenAudioEncoder::new()?))
    }
}

static SILENT_FRAME: [f32; FRAME_SAMPLES] = [0.0; FRAME_SAMPLES];

pub struct ScreenAudioEncoder {
    encoder: CaptureEncoder,
    frame: Box<[f32; FRAME_SAMPLES]>,
    filled: usize,
    level_sum_squares: f64,
    level_samples: usize,
    half_packet: bool,
    silent_frames: u8,
}

impl ScreenAudioEncoder {
    pub fn new() -> Result<Self, AudioCodecError> {
        let encoder = CaptureEncoder::new(OpusEncoderConfig::music(
            AudioChannels::Stereo,
            SCREEN_AUDIO_BITRATE_BPS,
        ))?;
        Ok(Self {
            encoder,
            frame: Box::new([0.0; FRAME_SAMPLES]),
            filled: 0,
            level_sum_squares: 0.0,
            level_samples: 0,
            half_packet: false,
            silent_frames: 0,
        })
    }

    fn finish_frame(
        &mut self,
        muted: bool,
        emit: &mut dyn FnMut(ScreenAudioPacket<'_>),
    ) -> Result<(), AudioCodecError> {
        assert!(self.silent_frames < SILENT_FRAMES_PER_PACKET);
        assert!(!(self.half_packet && self.silent_frames > 0));
        if muted {
            if self.half_packet {
                return self.encode_frame(true, emit);
            }
            self.silent_frames += 1;
            if self.silent_frames == SILENT_FRAMES_PER_PACKET {
                self.silent_frames = 0;
                emit(ScreenAudioPacket::Silence);
            }
            return Ok(());
        }
        if self.silent_frames > 0 {
            self.silent_frames = 0;
            self.encode_frame(true, emit)?;
        }
        self.encode_frame(false, emit)
    }

    fn encode_frame(
        &mut self,
        silent: bool,
        emit: &mut dyn FnMut(ScreenAudioPacket<'_>),
    ) -> Result<(), AudioCodecError> {
        let pcm: &[f32] = if silent {
            &SILENT_FRAME
        } else {
            &self.frame[..]
        };
        for &sample in pcm {
            let sample = f64::from(sample);
            self.level_sum_squares += if sample.is_nan() {
                0.0
            } else {
                (sample * sample).min(1.0)
            };
        }
        self.level_samples += FRAME_SAMPLES;
        let level_dbov = audio_level_dbov(self.level_sum_squares, self.level_samples);
        let pushed = self.encoder.push_10ms(pcm, |outcome| match outcome {
            OpusEncodeOutcome::Transmit { packet } => {
                emit(ScreenAudioPacket::Opus { packet, level_dbov });
            }
            OpusEncodeOutcome::Discontinuous { .. } => emit(ScreenAudioPacket::Silence),
        });
        self.half_packet = !self.half_packet && pushed.is_ok();
        if !self.half_packet {
            self.level_sum_squares = 0.0;
            self.level_samples = 0;
        }
        pushed
    }
}

impl ScreenAudioEncode for ScreenAudioEncoder {
    fn push(
        &mut self,
        pcm: &ScreenAudioPcm,
        muted: bool,
        emit: &mut dyn FnMut(ScreenAudioPacket<'_>),
    ) -> Result<(), AudioCodecError> {
        assert!(self.filled < FRAME_SAMPLES);
        let mono = pcm.channels == 1;
        for frame in pcm.samples.chunks_exact(pcm.channels) {
            let left = frame[0];
            self.frame[self.filled] = left;
            self.frame[self.filled + 1] = if mono { left } else { frame[1] };
            self.filled += STEREO;
            if self.filled == FRAME_SAMPLES {
                self.filled = 0;
                self.finish_frame(muted, emit)?;
            }
        }
        Ok(())
    }
}
