// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::audio::opus::codec::{
    AudioChannels, OpusEncodeOutcome, OpusEncoder, OpusEncoderConfig, SAMPLES_PER_CHANNEL_20MS,
};
use crate::audio::opus::{AudioCodecError, CHANNELS_STEREO};

pub const SAMPLES_PER_CHANNEL_10MS: usize = SAMPLES_PER_CHANNEL_20MS / 2;

const STREAM_SAMPLES_20MS_MAX: usize = SAMPLES_PER_CHANNEL_20MS * CHANNELS_STEREO as usize;

const _: () = assert!(SAMPLES_PER_CHANNEL_10MS * 2 == SAMPLES_PER_CHANNEL_20MS);

pub struct CaptureEncoder {
    encoder: OpusEncoder,
    channels: usize,
    pcm: Box<[f32; STREAM_SAMPLES_20MS_MAX]>,
    filled: usize,
}

impl CaptureEncoder {
    pub fn new(config: OpusEncoderConfig) -> Result<Self, AudioCodecError> {
        let channels = usize::from(config.channels.count());
        let encoder = OpusEncoder::new(config)?;
        assert_eq!(
            encoder.samples_per_frame(),
            SAMPLES_PER_CHANNEL_20MS * channels
        );
        Ok(Self {
            encoder,
            channels,
            pcm: Box::new([0.0; STREAM_SAMPLES_20MS_MAX]),
            filled: 0,
        })
    }

    pub fn encoder_mut(&mut self) -> &mut OpusEncoder {
        &mut self.encoder
    }

    pub fn channels(&self) -> AudioChannels {
        self.encoder.channels()
    }

    pub fn reset_frame(&mut self) {
        self.filled = 0;
    }

    pub fn push_10ms(
        &mut self,
        pcm: &[f32],
        emit: impl FnOnce(OpusEncodeOutcome<'_>),
    ) -> Result<(), AudioCodecError> {
        let frame_samples = SAMPLES_PER_CHANNEL_10MS * self.channels;
        if pcm.len() != frame_samples {
            return Err(AudioCodecError::FrameSize {
                len: pcm.len(),
                expected: frame_samples,
            });
        }
        let total = self.encoder.samples_per_frame();
        assert!(self.filled + frame_samples <= total);
        for (slot, sample) in self.pcm[self.filled..self.filled + frame_samples]
            .iter_mut()
            .zip(pcm)
        {
            *slot = if sample.is_finite() {
                sample.clamp(-1.0, 1.0)
            } else {
                0.0
            };
        }
        self.filled += frame_samples;
        if self.filled < total {
            return Ok(());
        }
        self.filled = 0;
        let outcome = self.encoder.encode_float(&self.pcm[..total])?;
        emit(outcome);
        Ok(())
    }
}
