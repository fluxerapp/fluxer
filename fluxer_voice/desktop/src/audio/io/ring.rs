// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicU64, Ordering};

use crate::audio::mix::AUDIO_OUTPUT_FRAMES;
use rtrb::{Consumer, Producer, RingBuffer};

use crate::audio::io::convert::FRAME_SAMPLES_20MS;
use crate::audio::io::rt_callback::saturating_add_single_writer;

pub const CAPTURE_RING_CAP_SAMPLES: usize = FRAME_SAMPLES_20MS * 32;

const CAPTURE_RING_TARGET_FRAMES: usize = 2;

pub const RING_CAP_SAMPLES_MAX: usize = 1 << 20;

const _: () = assert!(CAPTURE_RING_TARGET_FRAMES > 0);
const _: () = assert!(CAPTURE_RING_TARGET_FRAMES < CAPTURE_RING_CAP_SAMPLES / FRAME_SAMPLES_20MS);

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum RingError {
    ZeroCapacity,
    CapacityBelowFrame { requested: usize, minimum: usize },
    CapacityExceedsLimit { requested: usize, limit: usize },
}

impl core::fmt::Display for RingError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            RingError::ZeroCapacity => write!(f, "ring capacity must be non-zero"),
            RingError::CapacityBelowFrame { requested, minimum } => {
                write!(
                    f,
                    "ring capacity {requested} is below the frame size {minimum}"
                )
            }
            RingError::CapacityExceedsLimit { requested, limit } => {
                write!(f, "ring capacity {requested} exceeds hard limit {limit}")
            }
        }
    }
}

impl std::error::Error for RingError {}

pub struct CaptureRingProducer {
    inner: Producer<i16>,
    timestamps: Producer<u64>,
    capacity: usize,
    frame_samples: usize,
    dropped_samples: Arc<AtomicU64>,
    pushed_samples: Arc<AtomicU64>,
}

pub struct CaptureRingConsumer {
    inner: Consumer<i16>,
    timestamps: Consumer<u64>,
    capacity: usize,
    frame_samples: usize,
    drained_samples: Arc<AtomicU64>,
    latency_dropped_samples: u64,
}

pub struct CaptureRing;

impl CaptureRing {
    pub fn create(
        capacity: usize,
    ) -> Result<(CaptureRingProducer, CaptureRingConsumer), RingError> {
        Self::create_for_channels(capacity, 1)
    }

    pub fn create_for_channels(
        capacity_per_channel: usize,
        channels: u8,
    ) -> Result<(CaptureRingProducer, CaptureRingConsumer), RingError> {
        assert!(channels == 1 || channels == 2);
        let channel_count = usize::from(channels);
        let capacity = capacity_per_channel.saturating_mul(channel_count);
        let frame_samples = FRAME_SAMPLES_20MS.saturating_mul(channel_count);
        validate_frame_ring_capacity(capacity, frame_samples)?;
        let RingPairParts {
            capacity,
            dropped_samples,
            pushed_samples,
            drained_samples,
            producer,
            consumer,
        } = create_pair(capacity)?;
        let timestamp_capacity = capacity.div_ceil(frame_samples);
        let (timestamp_producer, timestamp_consumer) = RingBuffer::<u64>::new(timestamp_capacity);
        Ok((
            CaptureRingProducer {
                inner: producer,
                timestamps: timestamp_producer,
                capacity,
                frame_samples,
                dropped_samples,
                pushed_samples,
            },
            CaptureRingConsumer {
                inner: consumer,
                timestamps: timestamp_consumer,
                capacity,
                frame_samples,
                drained_samples,
                latency_dropped_samples: 0,
            },
        ))
    }
}

impl CaptureRingProducer {
    pub fn capacity(&self) -> usize {
        assert!(self.capacity > 0);
        self.capacity
    }

    pub fn push_frame_at(&mut self, frame: &[i16], pts_us: u64) -> bool {
        assert_eq!(frame.len(), self.frame_samples);
        assert!(frame.len() <= self.capacity);
        if self.inner.slots() < frame.len() || self.timestamps.slots() == 0 {
            saturating_add_single_writer(&self.dropped_samples, frame.len() as u64);
            return false;
        }
        let (written, remainder) = self.inner.push_partial_slice(frame);
        assert_eq!(written.len(), frame.len());
        assert!(remainder.is_empty());
        self.timestamps
            .push(pts_us)
            .expect("capture timestamp capacity matches sample capacity");
        saturating_add_single_writer(&self.pushed_samples, frame.len() as u64);
        true
    }

    pub fn dropped_samples(&self) -> u64 {
        self.dropped_samples.load(Ordering::Relaxed)
    }

    pub fn dropped_handle(&self) -> Arc<AtomicU64> {
        Arc::clone(&self.dropped_samples)
    }

    pub fn pushed_samples(&self) -> u64 {
        self.pushed_samples.load(Ordering::Relaxed)
    }
}

impl CaptureRingConsumer {
    pub fn capacity(&self) -> usize {
        assert!(self.capacity > 0);
        self.capacity
    }

    pub fn available(&self) -> usize {
        let slots = self.inner.slots();
        assert!(slots <= self.capacity);
        slots
    }
    pub fn drain_frame_at(&mut self, out: &mut [i16]) -> Option<u64> {
        assert_eq!(out.len(), self.frame_samples);
        self.discard_excess_latency();
        self.drain_oldest_frame_at(out)
    }

    fn drain_oldest_frame_at(&mut self, out: &mut [i16]) -> Option<u64> {
        assert_eq!(out.len(), self.frame_samples);
        assert!(out.len() <= self.capacity);
        if self.inner.slots() < out.len() {
            return None;
        }
        let pts_us = self.timestamps.pop().ok()?;
        let out_len = out.len();
        let (popped, remainder) = self.inner.pop_partial_slice(out);
        assert_eq!(popped.len(), out_len);
        assert!(remainder.is_empty());
        saturating_add_single_writer(&self.drained_samples, out_len as u64);
        Some(pts_us)
    }

    fn discard_excess_latency(&mut self) {
        let sample_slots = self.inner.slots();
        let capacity_frames = self.capacity / self.frame_samples;
        assert!(sample_slots <= self.capacity);
        assert!(sample_slots.is_multiple_of(self.frame_samples));
        let sample_frames = sample_slots / self.frame_samples;
        let timestamp_frames = self.timestamps.slots();
        assert!(timestamp_frames <= capacity_frames);
        let available_frames = sample_frames.min(timestamp_frames);
        assert!(available_frames <= capacity_frames);
        if available_frames <= CAPTURE_RING_TARGET_FRAMES {
            return;
        }
        let dropped_frames = available_frames - CAPTURE_RING_TARGET_FRAMES;
        let dropped_samples = dropped_frames
            .checked_mul(self.frame_samples)
            .expect("bounded capture latency drop fits usize");
        let chunk = self
            .inner
            .read_chunk(dropped_samples)
            .expect("capture availability guarantees latency discard capacity");
        for _ in 0..dropped_frames {
            self.timestamps
                .pop()
                .expect("capture timestamp availability matches latency discard");
        }
        chunk.commit_all();
        let dropped_samples =
            u64::try_from(dropped_samples).expect("bounded capture latency drop fits u64");
        self.latency_dropped_samples = self.latency_dropped_samples.saturating_add(dropped_samples);
    }

    pub fn drained_samples(&self) -> u64 {
        self.drained_samples.load(Ordering::Relaxed)
    }

    pub fn latency_dropped_samples(&self) -> u64 {
        self.latency_dropped_samples
    }
}

pub const RENDER_REF_RING_CAP_SAMPLES: usize = FRAME_SAMPLES_20MS * 32;

pub const RENDER_REF_TARGET_SAMPLES: usize = FRAME_SAMPLES_20MS * 4;

pub const RENDER_REF_HIGH_WATER_SAMPLES: usize = FRAME_SAMPLES_20MS * 8;

const _: () = assert!(RENDER_REF_TARGET_SAMPLES < RENDER_REF_HIGH_WATER_SAMPLES);
const _: () = assert!(RENDER_REF_HIGH_WATER_SAMPLES < RENDER_REF_RING_CAP_SAMPLES);

pub struct RenderRefProducer {
    inner: Producer<i16>,
    capacity: usize,
    dropped_samples: Arc<AtomicU64>,
}

pub struct RenderRefConsumer {
    inner: Consumer<i16>,
    capacity: usize,
}

pub struct RenderRefRing;

impl RenderRefRing {
    pub fn create(capacity: usize) -> Result<(RenderRefProducer, RenderRefConsumer), RingError> {
        validate_frame_ring_capacity(capacity, AUDIO_OUTPUT_FRAMES)?;
        assert!(capacity > 0);
        let (producer, consumer) = RingBuffer::<i16>::new(capacity);
        let dropped_samples = Arc::new(AtomicU64::new(0));
        Ok((
            RenderRefProducer {
                inner: producer,
                capacity,
                dropped_samples: Arc::clone(&dropped_samples),
            },
            RenderRefConsumer {
                inner: consumer,
                capacity,
            },
        ))
    }
}

impl RenderRefProducer {
    pub fn capacity(&self) -> usize {
        assert!(self.capacity > 0);
        self.capacity
    }

    pub fn push_block(&mut self, samples: &[i16]) -> bool {
        assert!(!samples.is_empty());
        assert!(samples.len() <= self.capacity);
        if self.inner.slots() < samples.len() {
            saturating_add_single_writer(&self.dropped_samples, samples.len() as u64);
            return false;
        }
        let (written, remainder) = self.inner.push_partial_slice(samples);
        assert_eq!(written.len(), samples.len());
        assert!(remainder.is_empty());
        true
    }

    pub fn dropped_samples(&self) -> u64 {
        self.dropped_samples.load(Ordering::Relaxed)
    }

    pub fn dropped_handle(&self) -> Arc<AtomicU64> {
        Arc::clone(&self.dropped_samples)
    }
}

impl RenderRefConsumer {
    pub fn capacity(&self) -> usize {
        assert!(self.capacity > 0);
        self.capacity
    }

    pub fn available(&self) -> usize {
        let slots = self.inner.slots();
        assert!(slots <= self.capacity);
        slots
    }

    fn discard_to(&mut self, target_samples: usize) -> usize {
        assert!(target_samples <= self.capacity);
        let slots = self.available();
        if slots <= target_samples {
            return 0;
        }
        let excess = slots - target_samples;
        let chunk = self
            .inner
            .read_chunk(excess)
            .expect("render reference availability guarantees discard capacity");
        chunk.commit_all();
        excess
    }

    pub fn drain_frame(&mut self, out: &mut [i16]) -> bool {
        assert!(!out.is_empty());
        assert!(out.len() <= self.capacity);
        if self.available() > RENDER_REF_HIGH_WATER_SAMPLES {
            self.discard_to(RENDER_REF_TARGET_SAMPLES);
        }
        if self.inner.slots() < out.len() {
            return false;
        }
        let (popped, remainder) = self.inner.pop_partial_slice(out);
        let drained = popped.len();
        assert_eq!(drained + remainder.len(), out.len());
        drained == out.len()
    }
}

struct RingPairParts {
    capacity: usize,
    dropped_samples: Arc<AtomicU64>,
    pushed_samples: Arc<AtomicU64>,
    drained_samples: Arc<AtomicU64>,
    producer: Producer<i16>,
    consumer: Consumer<i16>,
}

fn create_pair(capacity: usize) -> Result<RingPairParts, RingError> {
    if capacity == 0 {
        return Err(RingError::ZeroCapacity);
    }
    if capacity > RING_CAP_SAMPLES_MAX {
        return Err(RingError::CapacityExceedsLimit {
            requested: capacity,
            limit: RING_CAP_SAMPLES_MAX,
        });
    }
    assert!(capacity > 0);
    assert!(capacity <= RING_CAP_SAMPLES_MAX);
    let (producer, consumer) = RingBuffer::<i16>::new(capacity);
    Ok(RingPairParts {
        capacity,
        dropped_samples: Arc::new(AtomicU64::new(0)),
        pushed_samples: Arc::new(AtomicU64::new(0)),
        drained_samples: Arc::new(AtomicU64::new(0)),
        producer,
        consumer,
    })
}

fn validate_frame_ring_capacity(capacity: usize, frame_samples: usize) -> Result<(), RingError> {
    assert!(frame_samples > 0);
    assert!(frame_samples <= RING_CAP_SAMPLES_MAX);
    if capacity == 0 {
        return Err(RingError::ZeroCapacity);
    }
    if capacity < frame_samples {
        return Err(RingError::CapacityBelowFrame {
            requested: capacity,
            minimum: frame_samples,
        });
    }
    if capacity > RING_CAP_SAMPLES_MAX {
        return Err(RingError::CapacityExceedsLimit {
            requested: capacity,
            limit: RING_CAP_SAMPLES_MAX,
        });
    }
    Ok(())
}
