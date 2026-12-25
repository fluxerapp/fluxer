// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};

use rtrb::{Consumer, Producer, RingBuffer};

use crate::audio::mix::AudioMixError;

pub const AUDIO_OUTPUT_FRAMES: usize = 1024;

pub const AUDIO_SAMPLE_RATE_HZ_MIN: u32 = 8_000;
pub const AUDIO_SAMPLE_RATE_HZ_MAX: u32 = 384_000;

pub const SOURCE_CHANNELS_MONO: u8 = 1;
pub const SOURCE_CHANNELS_STEREO: u8 = 2;

const AUDIO_RING_CAP_SAMPLES: usize = AUDIO_OUTPUT_FRAMES * SOURCE_CHANNELS_STEREO as usize * 8;

pub const AUDIO_RING_CAP_SAMPLES_MAX: usize = 1 << 20;

const _: () =
    assert!(AUDIO_RING_CAP_SAMPLES >= AUDIO_OUTPUT_FRAMES * SOURCE_CHANNELS_STEREO as usize * 2);

pub struct SourceRingProducer {
    inner: Producer<i16>,
    capacity_samples: usize,
    dropped_total: Arc<AtomicU64>,
}

pub struct SourceRingConsumer {
    inner: Consumer<i16>,
    capacity_samples: usize,
}

pub struct SourceRing;

impl SourceRing {
    pub fn create(
        capacity_samples: usize,
        sample_rate_hz: u32,
    ) -> Result<(SourceRingProducer, SourceRingConsumer), AudioMixError> {
        if capacity_samples == 0 {
            return Err(AudioMixError::ZeroCapacity);
        }
        if capacity_samples > AUDIO_RING_CAP_SAMPLES_MAX {
            return Err(AudioMixError::CapacityExceedsLimit {
                requested: capacity_samples,
                limit: AUDIO_RING_CAP_SAMPLES_MAX,
            });
        }
        if !(AUDIO_SAMPLE_RATE_HZ_MIN..=AUDIO_SAMPLE_RATE_HZ_MAX).contains(&sample_rate_hz) {
            return Err(AudioMixError::SampleRateOutOfRange { sample_rate_hz });
        }
        let (producer, consumer) = RingBuffer::<i16>::new(capacity_samples);
        Ok((
            SourceRingProducer {
                inner: producer,
                capacity_samples,
                dropped_total: Arc::new(AtomicU64::new(0)),
            },
            SourceRingConsumer {
                inner: consumer,
                capacity_samples,
            },
        ))
    }

    pub fn create_default(
        sample_rate_hz: u32,
    ) -> Result<(SourceRingProducer, SourceRingConsumer), AudioMixError> {
        SourceRing::create(AUDIO_RING_CAP_SAMPLES, sample_rate_hz)
    }
}

impl SourceRingProducer {
    fn record_dropped(&self, samples: usize) {
        let dropped_total = self.dropped_total.load(Ordering::Relaxed);
        self.dropped_total.store(
            dropped_total.saturating_add(samples as u64),
            Ordering::Relaxed,
        );
    }

    pub fn try_push_frame_aligned(&mut self, samples: &[i16], frame_samples: usize) -> usize {
        assert!(frame_samples > 0);
        assert!(frame_samples <= self.capacity_samples);
        assert!(samples.len().is_multiple_of(frame_samples));
        let available = self.inner.slots();
        let aligned_available = available - available % frame_samples;
        let pushed = samples.len().min(aligned_available);
        if pushed > 0 {
            let (pushed_slice, remainder) = self.inner.push_partial_slice(&samples[..pushed]);
            assert_eq!(pushed_slice.len(), pushed);
            assert!(remainder.is_empty());
        }
        if samples.len() > pushed {
            self.record_dropped(samples.len() - pushed);
        }
        pushed
    }

    pub fn try_push_exact(&mut self, samples: &[i16]) -> bool {
        assert!(!samples.is_empty());
        assert!(samples.len() <= self.capacity_samples);
        if self.inner.slots() < samples.len() {
            self.record_dropped(samples.len());
            return false;
        }
        let (pushed, remainder) = self.inner.push_partial_slice(samples);
        assert_eq!(pushed.len(), samples.len());
        assert!(remainder.is_empty());
        true
    }

    pub fn dropped_total(&self) -> u64 {
        self.dropped_total.load(Ordering::Relaxed)
    }
}

impl SourceRingConsumer {
    pub fn drain_into(&mut self, dest: &mut [i16]) -> usize {
        assert!(!dest.is_empty());
        assert!(dest.len() <= self.capacity_samples);
        let (popped, _) = self.inner.pop_partial_slice(dest);
        popped.len()
    }
}
