// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::audio::mix::{
    AUDIO_SAMPLE_RATE_HZ_MAX, AUDIO_SAMPLE_RATE_HZ_MIN, SOURCE_CHANNELS_STEREO,
};

pub const SAMPLE_RATE_HZ: u32 = 48_000;

pub const DEVICE_SAMPLE_RATE_HZ_MIN: u32 = AUDIO_SAMPLE_RATE_HZ_MIN;

pub const DEVICE_SAMPLE_RATE_HZ_MAX: u32 = AUDIO_SAMPLE_RATE_HZ_MAX;

pub const FRAME_SAMPLES_10MS: usize = (SAMPLE_RATE_HZ as usize) / 100;

pub const FRAME_SAMPLES_20MS: usize = (SAMPLE_RATE_HZ as usize) / 50;

pub const CHANNELS_MAX: u16 = 8;

pub const DEVICE_CHUNK_SAMPLES_MAX: usize = 4_096;

pub const DEVICE_CALLBACK_CHUNKS_MAX: usize = 8;

const FRAME_ACCUMULATOR_INTERLEAVED_SAMPLES_MAX: usize =
    FRAME_SAMPLES_20MS * SOURCE_CHANNELS_STEREO as usize;

const _: () = assert!(FRAME_SAMPLES_10MS == 480);
const _: () = assert!(FRAME_SAMPLES_20MS == 960);
const _: () = assert!(FRAME_SAMPLES_20MS == FRAME_SAMPLES_10MS * 2);
const _: () = assert!(FRAME_ACCUMULATOR_INTERLEAVED_SAMPLES_MAX == 1_920);
const _: () = assert!(DEVICE_CALLBACK_CHUNKS_MAX > 0);
const _: () = assert!(SAMPLE_RATE_HZ >= DEVICE_SAMPLE_RATE_HZ_MIN);
const _: () = assert!(SAMPLE_RATE_HZ <= DEVICE_SAMPLE_RATE_HZ_MAX);

pub(crate) fn scale_frames_ceil_saturating(
    frames: usize,
    source_rate_hz: u32,
    target_rate_hz: u32,
) -> u64 {
    assert!(source_rate_hz > 0);
    assert!(target_rate_hz > 0);
    let frames = u128::try_from(frames).expect("frame count fits u128");
    let numerator = frames.saturating_mul(u128::from(target_rate_hz));
    let scaled = numerator.div_ceil(u128::from(source_rate_hz));
    u64::try_from(scaled).unwrap_or(u64::MAX)
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ConvertError {
    ChannelsOutOfRange { channels: u16 },
    SampleRateOutOfRange { rate_hz: u32 },
    ResamplerInit,
    InterleaveMismatch { len: usize, channels: u16 },
}

impl core::fmt::Display for ConvertError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            ConvertError::ChannelsOutOfRange { channels } => {
                write!(f, "channel count {channels} outside [1, {CHANNELS_MAX}]")
            }
            ConvertError::SampleRateOutOfRange { rate_hz } => write!(
                f,
                "sample rate {rate_hz} Hz outside [{DEVICE_SAMPLE_RATE_HZ_MIN}, {DEVICE_SAMPLE_RATE_HZ_MAX}]"
            ),
            ConvertError::ResamplerInit => write!(f, "failed to initialise sample-rate converter"),
            ConvertError::InterleaveMismatch { len, channels } => {
                write!(f, "interleaved length {len} not divisible by {channels}")
            }
        }
    }
}

impl std::error::Error for ConvertError {}

pub fn validate_sample_rate(rate_hz: u32) -> Result<(), ConvertError> {
    if !(DEVICE_SAMPLE_RATE_HZ_MIN..=DEVICE_SAMPLE_RATE_HZ_MAX).contains(&rate_hz) {
        return Err(ConvertError::SampleRateOutOfRange { rate_hz });
    }
    Ok(())
}

#[inline]
pub fn f32_to_i16(sample: f32) -> i16 {
    let finite = if sample.is_nan() { 0.0 } else { sample };
    let clamped = finite.clamp(-1.0, 1.0);
    let scaled = (clamped * 32768.0)
        .round()
        .clamp(i16::MIN as f32, i16::MAX as f32);
    assert!(scaled <= 32767.0);
    assert!(scaled >= -32768.0);
    scaled as i16
}

#[inline]
pub fn i16_to_f32(sample: i16) -> f32 {
    let v = (sample as f32) / 32768.0;
    assert!(v <= 1.0);
    assert!(v >= -1.0);
    v
}

pub fn downmix_i16(
    interleaved: &[i16],
    channels: u16,
    normalise_q12: u32,
    out: &mut Vec<i16>,
) -> Result<(), ConvertError> {
    if !(1..=CHANNELS_MAX).contains(&channels) {
        return Err(ConvertError::ChannelsOutOfRange { channels });
    }
    let count = channels as usize;
    if !interleaved.len().is_multiple_of(count) {
        return Err(ConvertError::InterleaveMismatch {
            len: interleaved.len(),
            channels,
        });
    }
    assert!(count >= 1);
    let frames = interleaved.len() / count;
    assert!(out.capacity() >= frames);
    out.clear();
    if count == 1 {
        out.extend_from_slice(interleaved);
        assert_eq!(out.len(), frames);
        return Ok(());
    }
    assert!(normalise_q12 > 0);
    assert!(normalise_q12 <= 4_096);
    for frame in interleaved.chunks_exact(count) {
        let mut sum = 0i64;
        for &s in frame {
            sum += i64::from(s);
        }
        let scaled = sum * i64::from(normalise_q12) / 4_096;
        out.push(scaled.clamp(i16::MIN as i64, i16::MAX as i64) as i16);
    }
    assert_eq!(out.len(), frames);
    Ok(())
}

pub fn downmix_f32(
    interleaved: &[f32],
    channels: u16,
    normalise_q12: u32,
    out: &mut Vec<i16>,
) -> Result<(), ConvertError> {
    if !(1..=CHANNELS_MAX).contains(&channels) {
        return Err(ConvertError::ChannelsOutOfRange { channels });
    }
    let count = channels as usize;
    if !interleaved.len().is_multiple_of(count) {
        return Err(ConvertError::InterleaveMismatch {
            len: interleaved.len(),
            channels,
        });
    }
    assert!(count >= 1);
    assert!(normalise_q12 > 0);
    assert!(normalise_q12 <= 4_096);
    let frames = interleaved.len() / count;
    assert!(out.capacity() >= frames);
    out.clear();
    for frame in interleaved.chunks_exact(count) {
        let mut sum: f32 = 0.0;
        for &s in frame {
            sum += s;
        }
        let scaled = sum * normalise_q12 as f32 / 4_096.0;
        out.push(f32_to_i16(scaled));
    }
    assert_eq!(out.len(), frames);
    Ok(())
}

pub fn stereo_i16(
    interleaved: &[i16],
    channels: u16,
    out: &mut Vec<i16>,
) -> Result<(), ConvertError> {
    validate_stereo_projection(interleaved.len(), channels)?;
    let count = usize::from(channels);
    let frames = interleaved.len() / count;
    let output_samples = frames
        .checked_mul(2)
        .expect("bounded stereo projection sample count fits usize");
    assert!(out.capacity() >= output_samples);
    out.clear();
    if count == 1 {
        for &sample in interleaved {
            out.push(sample);
            out.push(sample);
        }
    } else {
        for frame in interleaved.chunks_exact(count) {
            out.push(frame[0]);
            out.push(frame[1]);
        }
    }
    assert_eq!(out.len(), output_samples);
    Ok(())
}

pub fn stereo_f32(
    interleaved: &[f32],
    channels: u16,
    out: &mut Vec<i16>,
) -> Result<(), ConvertError> {
    validate_stereo_projection(interleaved.len(), channels)?;
    let count = usize::from(channels);
    let frames = interleaved.len() / count;
    let output_samples = frames
        .checked_mul(2)
        .expect("bounded stereo projection sample count fits usize");
    assert!(out.capacity() >= output_samples);
    out.clear();
    if count == 1 {
        for &sample in interleaved {
            let converted = f32_to_i16(sample);
            out.push(converted);
            out.push(converted);
        }
    } else {
        for frame in interleaved.chunks_exact(count) {
            out.push(f32_to_i16(frame[0]));
            out.push(f32_to_i16(frame[1]));
        }
    }
    assert_eq!(out.len(), output_samples);
    Ok(())
}

fn validate_stereo_projection(len: usize, channels: u16) -> Result<(), ConvertError> {
    if !(1..=CHANNELS_MAX).contains(&channels) {
        return Err(ConvertError::ChannelsOutOfRange { channels });
    }
    if !len.is_multiple_of(usize::from(channels)) {
        return Err(ConvertError::InterleaveMismatch { len, channels });
    }
    Ok(())
}

const RESAMPLER_CHUNK_FRAMES: usize = 256;
const RESAMPLER_SINC_LEN: usize = 128;

const RESAMPLER_PENDING_CAP: usize = DEVICE_CHUNK_SAMPLES_MAX + RESAMPLER_CHUNK_FRAMES;

const _: () = assert!(RESAMPLER_PENDING_CAP > DEVICE_CHUNK_SAMPLES_MAX);
const _: () = assert!(RESAMPLER_PENDING_CAP > RESAMPLER_CHUNK_FRAMES);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RateConversionTimeline {
    pending_source_frames: usize,
    filter_delay_target_frames: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RateConversionReset {
    dropped_source_frames: usize,
    timeline: RateConversionTimeline,
}

impl RateConversionReset {
    const PASSTHROUGH: Self = Self {
        dropped_source_frames: 0,
        timeline: RateConversionTimeline::PASSTHROUGH,
    };

    pub fn dropped_source_frames(self) -> usize {
        self.dropped_source_frames
    }

    pub fn timeline(self) -> RateConversionTimeline {
        self.timeline
    }
}

impl RateConversionTimeline {
    const PASSTHROUGH: Self = Self {
        pending_source_frames: 0,
        filter_delay_target_frames: 0,
    };

    pub fn pending_source_frames(&self) -> usize {
        self.pending_source_frames
    }

    pub fn filter_delay_target_frames(&self) -> usize {
        self.filter_delay_target_frames
    }
}

pub struct RateConverter {
    source_rate_hz: u32,
    target_rate_hz: u32,
    inner: Option<SincResampler>,
}

struct SincResampler {
    resampler: rubato::Async<f32>,
    pending_in: Vec<f32>,
    pending_head: usize,
    chunk_in: [Vec<f32>; 1],
    chunk_out: [Vec<f32>; 1],
}

impl RateConverter {
    pub fn new(source_rate_hz: u32, target_rate_hz: u32) -> Result<Self, ConvertError> {
        validate_sample_rate(source_rate_hz)?;
        validate_sample_rate(target_rate_hz)?;
        assert!((DEVICE_SAMPLE_RATE_HZ_MIN..=DEVICE_SAMPLE_RATE_HZ_MAX).contains(&source_rate_hz));
        assert!((DEVICE_SAMPLE_RATE_HZ_MIN..=DEVICE_SAMPLE_RATE_HZ_MAX).contains(&target_rate_hz));
        let inner = if source_rate_hz == target_rate_hz {
            None
        } else {
            Some(SincResampler::new(source_rate_hz, target_rate_hz)?)
        };
        let converter = Self {
            source_rate_hz,
            target_rate_hz,
            inner,
        };
        assert_eq!(converter.timeline().pending_source_frames(), 0);
        Ok(converter)
    }

    pub fn source_rate_hz(&self) -> u32 {
        assert!(self.source_rate_hz > 0);
        self.source_rate_hz
    }

    pub fn target_rate_hz(&self) -> u32 {
        assert!(self.target_rate_hz > 0);
        self.target_rate_hz
    }
    pub fn input_chunk_frames(&self) -> usize {
        const { assert!(RESAMPLER_CHUNK_FRAMES > 0) };
        RESAMPLER_CHUNK_FRAMES
    }

    pub fn output_frames_max(&self, input_frames: usize) -> usize {
        match self.inner.as_ref() {
            None => input_frames,
            Some(resampler) => resampler.output_frames_max(input_frames),
        }
    }

    pub fn timeline(&self) -> RateConversionTimeline {
        match self.inner.as_ref() {
            None => RateConversionTimeline::PASSTHROUGH,
            Some(resampler) => resampler.timeline(),
        }
    }

    pub fn process(&mut self, input: &[i16], out: &mut Vec<i16>) {
        let output_frames_max = self.output_frames_max(input.len());
        assert!(out.capacity() >= output_frames_max);
        out.clear();
        if input.is_empty() {
            return;
        }
        match self.inner.as_mut() {
            None => out.extend_from_slice(input),
            Some(resampler) => resampler.process(input, |samples| {
                out.extend(samples.iter().copied().map(f32_to_i16));
            }),
        }
        assert!(out.len() <= output_frames_max);
    }

    pub(super) fn process_f32(&mut self, input: &[i16], out: &mut Vec<f32>) {
        let output_frames_max = self.output_frames_max(input.len());
        assert!(out.capacity() >= output_frames_max);
        out.clear();
        match self.inner.as_mut() {
            None => out.extend(input.iter().copied().map(i16_to_f32)),
            Some(resampler) => resampler.process(input, |samples| out.extend_from_slice(samples)),
        }
        assert!(out.len() <= output_frames_max);
    }

    pub fn reset(&mut self) -> RateConversionReset {
        let reset = match self.inner.as_mut() {
            None => RateConversionReset::PASSTHROUGH,
            Some(resampler) => resampler.reset(),
        };
        assert_eq!(reset.timeline().pending_source_frames(), 0);
        reset
    }
}

impl SincResampler {
    fn new(source_rate_hz: u32, target_rate_hz: u32) -> Result<Self, ConvertError> {
        use rubato::{
            Async, FixedAsync, Resampler, SincInterpolationParameters, SincInterpolationType,
            WindowFunction,
        };
        let ratio = target_rate_hz as f64 / source_rate_hz as f64;
        let parameters = SincInterpolationParameters {
            sinc_len: RESAMPLER_SINC_LEN,
            f_cutoff: Some(0.95),
            oversampling_factor: 256,
            interpolation: SincInterpolationType::Cubic,
            window: WindowFunction::BlackmanHarris2,
        };
        let resampler = Async::<f32>::new_sinc(
            ratio,
            2.0,
            &parameters,
            RESAMPLER_CHUNK_FRAMES,
            1,
            FixedAsync::Input,
        )
        .map_err(|_| ConvertError::ResamplerInit)?;
        let output_frames_max = resampler.output_frames_max();
        assert!(output_frames_max > 0);
        Ok(Self {
            resampler,
            pending_in: Vec::with_capacity(RESAMPLER_PENDING_CAP),
            pending_head: 0,
            chunk_in: [vec![0.0f32; RESAMPLER_CHUNK_FRAMES]],
            chunk_out: [vec![0.0f32; output_frames_max]],
        })
    }

    fn output_frames_max(&self, input_frames: usize) -> usize {
        use rubato::Resampler;
        if input_frames == 0 {
            return 0;
        }
        let blocks = input_frames.div_ceil(RESAMPLER_CHUNK_FRAMES);
        blocks
            .checked_mul(self.resampler.output_frames_max())
            .expect("bounded resampler output capacity must fit usize")
    }

    fn timeline(&self) -> RateConversionTimeline {
        use rubato::Resampler;
        assert!(self.pending_head <= self.pending_in.len());
        let pending_source_frames = self.pending_in.len() - self.pending_head;
        assert!(pending_source_frames < RESAMPLER_CHUNK_FRAMES);
        let filter_delay_target_frames = self.resampler.output_delay();
        assert!(filter_delay_target_frames <= self.resampler.output_frames_max());
        RateConversionTimeline {
            pending_source_frames,
            filter_delay_target_frames,
        }
    }

    fn process(&mut self, input: &[i16], mut emit: impl FnMut(&[f32])) {
        assert!(self.pending_head <= self.pending_in.len());
        assert!(self.pending_in.capacity() >= RESAMPLER_PENDING_CAP);
        for sub_chunk in input.chunks(DEVICE_CHUNK_SAMPLES_MAX) {
            self.process_bounded(sub_chunk, &mut emit);
        }
    }

    fn process_bounded(&mut self, input: &[i16], emit: &mut impl FnMut(&[f32])) {
        use rubato::{Resampler, audioadapter_buffers::direct::SequentialSliceOfVecs};
        assert!(input.len() <= DEVICE_CHUNK_SAMPLES_MAX);
        assert!(self.pending_in.len() - self.pending_head < RESAMPLER_CHUNK_FRAMES);
        for &sample in input {
            self.pending_in.push(i16_to_f32(sample));
        }
        assert!(self.pending_in.len() <= RESAMPLER_PENDING_CAP);
        while self.pending_in.len() - self.pending_head >= RESAMPLER_CHUNK_FRAMES {
            let start = self.pending_head;
            let end = start + RESAMPLER_CHUNK_FRAMES;
            self.chunk_in[0].copy_from_slice(&self.pending_in[start..end]);
            self.pending_head = end;
            let input_buffer =
                SequentialSliceOfVecs::new(&self.chunk_in, 1, RESAMPLER_CHUNK_FRAMES)
                    .expect("fixed input buffer dimensions must be valid");
            let output_frames_max = self.chunk_out[0].len();
            let mut output_buffer =
                SequentialSliceOfVecs::new_mut(&mut self.chunk_out, 1, output_frames_max)
                    .expect("fixed output buffer dimensions must be valid");
            let (_consumed, produced) = self
                .resampler
                .process_into_buffer(&input_buffer, &mut output_buffer, None)
                .expect("fixed resampler buffers and bounded ratio must remain valid");
            assert!(produced <= self.chunk_out[0].len());
            emit(&self.chunk_out[0][..produced]);
        }
        self.compact_pending();
    }

    fn compact_pending(&mut self) {
        let remaining = self.pending_in.len() - self.pending_head;
        assert!(remaining < RESAMPLER_CHUNK_FRAMES);
        if self.pending_head == 0 {
            return;
        }
        self.pending_in.copy_within(self.pending_head.., 0);
        self.pending_in.truncate(remaining);
        self.pending_head = 0;
        assert!(self.pending_in.len() == remaining);
    }

    fn reset(&mut self) -> RateConversionReset {
        use rubato::Resampler;
        assert!(self.pending_head <= self.pending_in.len());
        let dropped_source_frames = self.pending_in.len() - self.pending_head;
        assert!(dropped_source_frames < RESAMPLER_CHUNK_FRAMES);
        self.pending_in.clear();
        self.pending_head = 0;
        self.resampler.reset();
        let timeline = self.timeline();
        assert_eq!(timeline.pending_source_frames(), 0);
        RateConversionReset {
            dropped_source_frames,
            timeline,
        }
    }
}

pub struct FrameAccumulator {
    frame_samples: usize,
    pending: Vec<i16>,
}

impl FrameAccumulator {
    pub fn new(frame_samples: usize) -> Self {
        assert!(frame_samples > 0);
        assert!(frame_samples <= FRAME_ACCUMULATOR_INTERLEAVED_SAMPLES_MAX);
        let pending = Vec::with_capacity(frame_samples);
        assert!(pending.capacity() >= frame_samples);
        Self {
            frame_samples,
            pending,
        }
    }

    pub fn frame_samples(&self) -> usize {
        assert!(self.frame_samples > 0);
        self.frame_samples
    }

    pub fn pending_len(&self) -> usize {
        assert!(self.pending.len() < self.frame_samples);
        self.pending.len()
    }

    pub fn push<F: FnMut(&[i16])>(&mut self, input: &[i16], mut emit: F) {
        let mut cursor = 0usize;
        if !self.pending.is_empty() {
            let need = self.frame_samples - self.pending.len();
            let take = need.min(input.len());
            self.pending.extend_from_slice(&input[..take]);
            cursor = take;
            if self.pending.len() == self.frame_samples {
                emit(&self.pending);
                self.pending.clear();
            }
        }
        while input.len() - cursor >= self.frame_samples {
            let end = cursor + self.frame_samples;
            emit(&input[cursor..end]);
            cursor = end;
        }
        if cursor < input.len() {
            self.pending.extend_from_slice(&input[cursor..]);
        }
        assert!(self.pending.len() < self.frame_samples);
    }

    pub fn reset(&mut self) {
        self.pending.clear();
    }
}
