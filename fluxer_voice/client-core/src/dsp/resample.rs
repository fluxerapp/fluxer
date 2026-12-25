// SPDX-License-Identifier: AGPL-3.0-or-later

use sonora_common_audio::push_sinc_resampler::PushSincResampler;

use super::{
    DspError, FRAME_SAMPLES, MAX_CHANNELS, MAX_INPUT_MS_PER_CALL, MAX_INPUT_RATE_HZ,
    MIN_INPUT_RATE_HZ, SAMPLE_RATE_HZ,
};

const MAX_FRAMES_PER_CHUNK: usize = 4;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Layout {
    Keep,
    Downmix,
}

pub(crate) struct StreamFramer {
    layout: Layout,
    rate: u32,
    channels: usize,
    out_channels: usize,
    chunk_in: usize,
    frames_per_chunk: usize,
    accumulator: Vec<f32>,
    filled: usize,
    chunk_start: u64,
    resamplers: Vec<PushSincResampler>,
    resampled: Vec<f32>,
    frame: [f32; FRAME_SAMPLES * MAX_CHANNELS as usize],
}

impl StreamFramer {
    pub(crate) fn new(layout: Layout, rate: u32, channels: u16) -> Result<Self, DspError> {
        let (chunk_in, frames_per_chunk) = chunk_sizes(rate)?;
        if !(1..=MAX_CHANNELS).contains(&channels) {
            return Err(DspError::UnsupportedChannels { channels });
        }
        let channels = usize::from(channels);
        let out_channels = match layout {
            Layout::Keep => channels,
            Layout::Downmix => 1,
        };
        let chunk_out = FRAME_SAMPLES * frames_per_chunk;
        let resamplers = if rate == SAMPLE_RATE_HZ {
            Vec::new()
        } else {
            (0..out_channels)
                .map(|_| PushSincResampler::new(chunk_in, chunk_out))
                .collect()
        };
        Ok(Self {
            layout,
            rate,
            channels,
            out_channels,
            chunk_in,
            frames_per_chunk,
            accumulator: vec![0.0; chunk_in * out_channels],
            filled: 0,
            chunk_start: 0,
            resamplers,
            resampled: vec![0.0; chunk_out * out_channels],
            frame: [0.0; FRAME_SAMPLES * MAX_CHANNELS as usize],
        })
    }

    pub(crate) fn rate(&self) -> u32 {
        self.rate
    }

    pub(crate) fn channels(&self) -> u16 {
        self.channels as u16
    }

    pub(crate) fn out_channels(&self) -> u16 {
        self.out_channels as u16
    }

    pub(crate) fn push<E>(
        &mut self,
        pcm: &[f32],
        stamp: u64,
        mut emit: impl FnMut(&[f32], u64) -> Result<(), E>,
    ) -> Result<(), E> {
        assert_eq!(pcm.len() % self.channels, 0);
        let mut position = stamp;
        for input in pcm.chunks_exact(self.channels) {
            if self.filled == 0 {
                self.chunk_start = position;
            }
            match self.layout {
                Layout::Keep => {
                    for (channel, value) in input.iter().enumerate() {
                        self.accumulator[channel * self.chunk_in + self.filled] = *value;
                    }
                }
                Layout::Downmix => {
                    let sum: f32 = input.iter().sum();
                    self.accumulator[self.filled] = sum / self.channels as f32;
                }
            }
            self.filled += 1;
            position = position.wrapping_add(1);
            if self.filled == self.chunk_in {
                self.filled = 0;
                self.flush_chunk(&mut emit)?;
            }
        }
        Ok(())
    }

    fn flush_chunk<E>(
        &mut self,
        emit: &mut impl FnMut(&[f32], u64) -> Result<(), E>,
    ) -> Result<(), E> {
        let chunk_out = FRAME_SAMPLES * self.frames_per_chunk;
        if self.resamplers.is_empty() {
            self.resampled.copy_from_slice(&self.accumulator);
        } else {
            for (channel, resampler) in self.resamplers.iter_mut().enumerate() {
                let source = &self.accumulator[channel * self.chunk_in..][..self.chunk_in];
                let destination = &mut self.resampled[channel * chunk_out..][..chunk_out];
                let written = resampler.resample(source, destination);
                assert_eq!(written, chunk_out);
            }
        }
        let base = to_output_position(self.chunk_start, self.rate);
        for frame_index in 0..self.frames_per_chunk {
            for sample in 0..FRAME_SAMPLES {
                for channel in 0..self.out_channels {
                    self.frame[sample * self.out_channels + channel] =
                        self.resampled[channel * chunk_out + frame_index * FRAME_SAMPLES + sample];
                }
            }
            let stamp = base.wrapping_add((frame_index * FRAME_SAMPLES) as u64);
            emit(&self.frame[..FRAME_SAMPLES * self.out_channels], stamp)?;
        }
        Ok(())
    }
}

pub(crate) fn validate_input(pcm_len: usize, rate: u32, channels: u16) -> Result<(), DspError> {
    chunk_sizes(rate)?;
    if !(1..=MAX_CHANNELS).contains(&channels) {
        return Err(DspError::UnsupportedChannels { channels });
    }
    let channels = usize::from(channels);
    if !pcm_len.is_multiple_of(channels) {
        return Err(DspError::FrameLengthMismatch {
            expected: pcm_len - pcm_len % channels,
            observed: pcm_len,
        });
    }
    let frames = pcm_len / channels;
    let max = rate as usize * MAX_INPUT_MS_PER_CALL as usize / 1000;
    if frames > max {
        return Err(DspError::InputTooLong { frames, max });
    }
    Ok(())
}

fn chunk_sizes(rate: u32) -> Result<(usize, usize), DspError> {
    if !(MIN_INPUT_RATE_HZ..=MAX_INPUT_RATE_HZ).contains(&rate) {
        return Err(DspError::UnsupportedSampleRate { rate });
    }
    (1..=MAX_FRAMES_PER_CHUNK)
        .find(|frames| (rate as usize * frames).is_multiple_of(100))
        .map(|frames| (rate as usize * frames / 100, frames))
        .ok_or(DspError::UnsupportedSampleRate { rate })
}

fn to_output_position(position: u64, rate: u32) -> u64 {
    let scaled = u128::from(position) * u128::from(SAMPLE_RATE_HZ) / u128::from(rate);
    scaled as u64
}
