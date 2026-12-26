// SPDX-License-Identifier: AGPL-3.0-or-later

mod background;
mod buffer;
pub mod decoder;
mod delay;
mod merge;
mod stream;
mod stretch;
mod timeline;

use std::time::Duration;

use fluxer_voice_protocol::media_contract::{AUDIO_PAYLOAD_TYPE, RTP_AUDIO_RED_PAYLOAD_TYPE};
use fluxer_voice_protocol::rtp::split_audio_red;
use sonora_agc2::limiter::Limiter;

use crate::clock::Micros;
use crate::qoe::AudioPlayoutStats;
pub use buffer::{OPUS_PACKET_BYTES_MAX, PLAYOUT_PACKET_SLOTS};
pub use decoder::{
    DECODER_COMPLEXITY_DESKTOP, DECODER_COMPLEXITY_WEB, VoiceDecoder, VoiceDecoderError,
    opus_packet_has_lbrr, opus_packet_samples,
};
use stream::RemoteStream;
pub(crate) use stream::TARGET_MAX;
use timeline::Timeline;

pub const PLAYOUT_SAMPLE_RATE_HZ: u32 = 48_000;

pub const PLAYOUT_FRAME_SAMPLES: usize = 480;

pub const PLAYOUT_OUTPUT_CHANNELS: usize = 2;

pub const PLAYOUT_CEILING_DBFS: f32 = -0.1;

pub const PLAYOUT_GAIN_MAX: f32 = 8.0;

pub const COMFORT_NOISE_SUM_HEADROOM_DB: f32 = 3.0;

pub const PACKET_SAMPLES_MAX: usize = 2_880;

pub const GAIN_RAMP_SAMPLES: usize = 1_536;

pub const CUT_RAMP_SAMPLES: usize = 384;

const FULL_SCALE: f32 = 32_768.0;
const STEREO: usize = PLAYOUT_OUTPUT_CHANNELS;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PlayoutStreamConfig {
    pub channels: u16,
    pub music: bool,
    pub decoder_complexity: u8,
    pub minimum_delay: Duration,
}

impl PlayoutStreamConfig {
    #[must_use]
    pub const fn voice(decoder_complexity: u8) -> Self {
        Self {
            channels: 1,
            music: false,
            decoder_complexity,
            minimum_delay: Duration::ZERO,
        }
    }

    #[must_use]
    pub const fn music(decoder_complexity: u8) -> Self {
        Self {
            channels: 2,
            music: true,
            decoder_complexity,
            minimum_delay: Duration::ZERO,
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PlayoutPacket<'a> {
    pub payload_type: u8,
    pub timestamp: u32,
    pub marker: bool,
    pub voice_activity: Option<bool>,
    pub payload: &'a [u8],
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum InsertOutcome {
    Stored,
    Duplicate,
    Late,
    Overflow,
    Malformed,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, thiserror::Error)]
pub enum PlayoutError {
    #[error("no playout stream {0}")]
    UnknownStream(u32),
    #[error("playout stream {0} exists")]
    StreamExists(u32),
    #[error("the playout has {0} streams")]
    Full(usize),
    #[error(transparent)]
    Decoder(#[from] VoiceDecoderError),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct SpeakingEdge {
    pub stream: u32,
    pub speaking: bool,
}

#[derive(Debug, Clone, Copy, PartialEq)]
struct Matrix {
    left_from_left: f32,
    left_from_right: f32,
    right_from_left: f32,
    right_from_right: f32,
}

impl Matrix {
    const SILENT: Self = Self {
        left_from_left: 0.0,
        left_from_right: 0.0,
        right_from_left: 0.0,
        right_from_right: 0.0,
    };

    fn panned(gain: f32, pan: f32) -> Self {
        let gain = if gain.is_finite() {
            gain.clamp(0.0, PLAYOUT_GAIN_MAX)
        } else {
            0.0
        };
        let pan = if pan.is_finite() {
            pan.clamp(-1.0, 1.0)
        } else {
            0.0
        };
        let position = if pan <= 0.0 { pan + 1.0 } else { pan };
        let angle = position * core::f32::consts::FRAC_PI_2;
        let (toward_left, toward_right) = (angle.cos(), angle.sin());
        if pan <= 0.0 {
            Self {
                left_from_left: gain,
                left_from_right: gain * toward_left,
                right_from_left: 0.0,
                right_from_right: gain * toward_right,
            }
        } else {
            Self {
                left_from_left: gain * toward_left,
                left_from_right: 0.0,
                right_from_left: gain * toward_right,
                right_from_right: gain,
            }
        }
    }

    fn toward(self, to: Self, ramp_left: usize, index: usize) -> Self {
        if ramp_left == 0 || index >= ramp_left {
            to
        } else {
            self.lerp(to, index as f32 / ramp_left as f32)
        }
    }

    fn lerp(self, to: Self, t: f32) -> Self {
        let mix = |a: f32, b: f32| a + (b - a) * t;
        Self {
            left_from_left: mix(self.left_from_left, to.left_from_left),
            left_from_right: mix(self.left_from_right, to.left_from_right),
            right_from_left: mix(self.right_from_left, to.right_from_left),
            right_from_right: mix(self.right_from_right, to.right_from_right),
        }
    }

    fn is_silent(self) -> bool {
        self == Self::SILENT
    }
}

pub struct PreparedStream(Box<RemoteStream>);

impl core::fmt::Debug for PreparedStream {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        f.debug_struct("PreparedStream").finish_non_exhaustive()
    }
}

impl PreparedStream {
    pub fn new(config: PlayoutStreamConfig) -> Result<Self, PlayoutError> {
        Ok(Self(Box::new(RemoteStream::new(config)?)))
    }

    #[must_use]
    pub fn music(&self) -> bool {
        self.0.music()
    }
}

struct Slot {
    id: u32,
    stream: PreparedStream,
    current: Matrix,
    target: Matrix,
    level: Matrix,
    cut: bool,
    ramp_left: usize,
    leaving: bool,
    timeline: Timeline,
}

impl Slot {
    fn ramp_to(&mut self, target: Matrix, samples: usize) {
        self.target = target;
        self.ramp_left = samples;
    }
}

struct PendingEdges {
    edges: Vec<SpeakingEdge>,
    count: usize,
}

impl PendingEdges {
    fn new(capacity: usize) -> Self {
        Self {
            edges: vec![
                SpeakingEdge {
                    stream: 0,
                    speaking: false,
                };
                capacity
            ],
            count: 0,
        }
    }

    fn position(&self, stream: u32) -> Option<usize> {
        self.edges[..self.count]
            .iter()
            .position(|edge| edge.stream == stream)
    }

    fn remove(&mut self, stream: u32) {
        if let Some(index) = self.position(stream) {
            self.edges.copy_within(index + 1..self.count, index);
            self.count -= 1;
        }
    }

    fn push(&mut self, edge: SpeakingEdge) {
        if let Some(index) = self.position(edge.stream) {
            if self.edges[index].speaking != edge.speaking {
                self.remove(edge.stream);
            }
            return;
        }
        assert!(self.count < self.edges.len());
        self.edges[self.count] = edge;
        self.count += 1;
    }

    fn take(&mut self, out: &mut [SpeakingEdge]) -> usize {
        let taken = self.count.min(out.len());
        out[..taken].copy_from_slice(&self.edges[..taken]);
        self.edges.copy_within(taken..self.count, 0);
        self.count -= taken;
        taken
    }
}

pub struct Playout {
    slots: Vec<Option<Slot>>,
    retired: Option<Vec<PreparedStream>>,
    ahead_cursor: usize,
    edges: PendingEdges,
    voice: Vec<f32>,
    noise: Vec<f32>,
    mix: [[f32; PLAYOUT_FRAME_SAMPLES]; STEREO],
    comfort: [[f32; PLAYOUT_FRAME_SAMPLES]; STEREO],
    limiter: Limiter,
    ceiling: f32,
}

impl core::fmt::Debug for Playout {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        f.debug_struct("Playout")
            .field("capacity", &self.slots.len())
            .field("streams", &self.slots.iter().flatten().count())
            .finish_non_exhaustive()
    }
}

impl Playout {
    #[must_use]
    pub fn new(capacity: usize) -> Self {
        assert!(capacity > 0);
        Self {
            slots: (0..capacity).map(|_| None).collect(),
            retired: None,
            ahead_cursor: 0,
            edges: PendingEdges::new(capacity * 2),
            voice: vec![0.0; PLAYOUT_FRAME_SAMPLES * STEREO],
            noise: vec![0.0; PLAYOUT_FRAME_SAMPLES * STEREO],
            mix: [[0.0; PLAYOUT_FRAME_SAMPLES]; STEREO],
            comfort: [[0.0; PLAYOUT_FRAME_SAMPLES]; STEREO],
            limiter: Limiter::new(PLAYOUT_FRAME_SAMPLES).with_peak_limit(1.0),
            ceiling: 10f32.powf(PLAYOUT_CEILING_DBFS / 20.0),
        }
    }

    #[must_use]
    pub fn real_time(capacity: usize) -> Self {
        let mut playout = Self::new(capacity);
        playout.retired = Some(Vec::with_capacity(capacity * 2));
        playout
    }

    pub fn add_stream(&mut self, id: u32, config: PlayoutStreamConfig) -> Result<(), PlayoutError> {
        self.add_prepared(id, PreparedStream::new(config)?)
            .map_err(|(error, _)| error)
    }

    pub fn add_prepared(
        &mut self,
        id: u32,
        stream: PreparedStream,
    ) -> Result<(), (PlayoutError, PreparedStream)> {
        if self.position(id).is_some() {
            return Err((PlayoutError::StreamExists(id), stream));
        }
        let can_retire = self.can_retire();
        let Some(free) = self.slots.iter().position(Option::is_none).or_else(|| {
            self.slots
                .iter()
                .position(|slot| can_retire && slot.as_ref().is_some_and(|slot| slot.leaving))
        }) else {
            return Err((PlayoutError::Full(self.slots.len()), stream));
        };
        if let Some(replaced) = self.slots[free].take() {
            self.retire(replaced.stream);
        }
        let unity = Matrix::panned(1.0, 0.0);
        self.slots[free] = Some(Slot {
            id,
            stream,
            current: unity,
            target: unity,
            level: unity,
            cut: false,
            ramp_left: 0,
            leaving: false,
            timeline: Timeline::new(),
        });
        Ok(())
    }

    pub fn take_retired(&mut self) -> Option<PreparedStream> {
        self.retired.as_mut()?.pop()
    }

    fn can_retire(&self) -> bool {
        self.retired
            .as_ref()
            .is_none_or(|retired| retired.len() < retired.capacity())
    }

    fn retire(&mut self, stream: PreparedStream) {
        if let Some(retired) = &mut self.retired
            && retired.len() < retired.capacity()
        {
            retired.push(stream);
        }
    }

    pub fn remove_stream(&mut self, id: u32) -> Result<(), PlayoutError> {
        let slot = self.slot(id)?;
        slot.leaving = true;
        slot.ramp_to(Matrix::SILENT, CUT_RAMP_SAMPLES);
        let speaking = slot.stream.0.speaking();
        if speaking {
            self.edges.push(SpeakingEdge {
                stream: id,
                speaking: false,
            });
        }
        Ok(())
    }

    #[must_use]
    pub fn has_stream(&self, id: u32) -> bool {
        self.position(id).is_some()
    }

    fn position(&self, id: u32) -> Option<usize> {
        self.slots.iter().position(|slot| {
            slot.as_ref()
                .is_some_and(|slot| slot.id == id && !slot.leaving)
        })
    }

    fn slot(&mut self, id: u32) -> Result<&mut Slot, PlayoutError> {
        let index = self.position(id).ok_or(PlayoutError::UnknownStream(id))?;
        Ok(self.slots[index].as_mut().expect("positioned"))
    }

    pub fn insert(
        &mut self,
        id: u32,
        packet: PlayoutPacket<'_>,
        arrival: Micros,
    ) -> Result<InsertOutcome, PlayoutError> {
        let slot = self.slot(id)?;
        let (primary, redundant) = if packet.payload_type == RTP_AUDIO_RED_PAYLOAD_TYPE {
            match split_audio_red(packet.payload, AUDIO_PAYLOAD_TYPE) {
                Ok(blocks) => blocks,
                Err(_) => return Ok(InsertOutcome::Malformed),
            }
        } else if packet.payload_type == AUDIO_PAYLOAD_TYPE {
            (packet.payload, None)
        } else {
            return Ok(InsertOutcome::Malformed);
        };
        if primary.is_empty() || primary.len() > OPUS_PACKET_BYTES_MAX {
            return Ok(InsertOutcome::Malformed);
        }
        let redundant = redundant.filter(|copy| copy.len() <= OPUS_PACKET_BYTES_MAX);
        let Some(samples) = opus_packet_samples(primary) else {
            return Ok(InsertOutcome::Malformed);
        };
        let samples = u32::try_from(samples).expect("an Opus packet contains at most 120 ms");
        let Some(timestamp) = slot.timeline.map(packet.timestamp, samples, arrival.0) else {
            return Ok(InsertOutcome::Late);
        };
        Ok(slot.stream.0.insert(
            timestamp,
            packet.marker,
            packet.voice_activity,
            primary,
            redundant,
            arrival,
        ))
    }

    pub fn set_gain(&mut self, id: u32, gain: f32, pan: f32) -> Result<(), PlayoutError> {
        let slot = self.slot(id)?;
        slot.level = Matrix::panned(gain, pan);
        if !slot.cut {
            slot.ramp_to(slot.level, GAIN_RAMP_SAMPLES);
        }
        Ok(())
    }

    pub fn set_cut(&mut self, id: u32, cut: bool) -> Result<(), PlayoutError> {
        let slot = self.slot(id)?;
        if slot.cut == cut {
            return Ok(());
        }
        slot.cut = cut;
        if cut {
            slot.ramp_to(Matrix::SILENT, CUT_RAMP_SAMPLES);
        } else {
            slot.ramp_to(slot.level, GAIN_RAMP_SAMPLES);
        }
        Ok(())
    }

    pub fn decode_ahead(&mut self, budget: usize) -> usize {
        let count = self.slots.len();
        let mut decoded = 0;
        for step in 0..count {
            if decoded >= budget {
                break;
            }
            let index = (self.ahead_cursor + step) % count;
            if let Some(slot) = &mut self.slots[index]
                && !slot.leaving
                && slot.stream.0.decode_ahead()
            {
                decoded += 1;
                self.ahead_cursor = (index + 1) % count;
            }
        }
        decoded
    }

    pub fn set_live(&mut self, id: u32, live: bool) -> Result<(), PlayoutError> {
        self.slot(id)?.stream.0.set_live(live);
        Ok(())
    }

    pub fn set_minimum_delay(&mut self, id: u32, minimum: Duration) -> Result<(), PlayoutError> {
        self.slot(id)?.stream.0.set_minimum_delay(minimum);
        Ok(())
    }

    pub fn set_decoder_complexity(&mut self, id: u32, complexity: u8) -> Result<(), PlayoutError> {
        self.slot(id)?.stream.0.set_decoder_complexity(complexity)?;
        Ok(())
    }

    pub fn stats(&self, id: u32) -> Result<AudioPlayoutStats, PlayoutError> {
        let index = self.position(id).ok_or(PlayoutError::UnknownStream(id))?;
        Ok(self.slots[index]
            .as_ref()
            .expect("positioned")
            .stream
            .0
            .stats())
    }

    pub fn target_delay(&self, id: u32) -> Result<Duration, PlayoutError> {
        let index = self.position(id).ok_or(PlayoutError::UnknownStream(id))?;
        Ok(self.slots[index]
            .as_ref()
            .expect("positioned")
            .stream
            .0
            .target())
    }

    pub fn speaking(&self, id: u32) -> Result<bool, PlayoutError> {
        let index = self.position(id).ok_or(PlayoutError::UnknownStream(id))?;
        Ok(self.slots[index]
            .as_ref()
            .expect("positioned")
            .stream
            .0
            .speaking())
    }

    pub fn take_speaking_edges(&mut self, out: &mut [SpeakingEdge]) -> usize {
        self.edges.take(out)
    }

    pub fn pull_10ms(&mut self, out: &mut [f32], now: Micros) {
        assert_eq!(out.len(), PLAYOUT_FRAME_SAMPLES * STEREO);
        for channel in 0..STEREO {
            self.mix[channel].fill(0.0);
            self.comfort[channel].fill(0.0);
        }
        let mut loudest_noise = 0.0f32;
        for entry in &mut self.slots {
            let Some(slot) = entry else {
                continue;
            };
            let channels = slot.stream.0.channels();
            let voice = &mut self.voice[..PLAYOUT_FRAME_SAMPLES * channels];
            let noise = &mut self.noise[..PLAYOUT_FRAME_SAMPLES * channels];
            let audible = !slot.level.is_silent();
            let pulled = slot.stream.0.pull(now, voice, noise, audible);
            if let Some(speaking) = pulled.speaking_edge
                && !slot.leaving
            {
                self.edges.push(SpeakingEdge {
                    stream: slot.id,
                    speaking,
                });
            }
            let (from, to, ramp_left) = (slot.current, slot.target, slot.ramp_left);
            accumulate(&mut self.mix, voice, channels, from, to, ramp_left);
            let mut own = [[0.0f32; PLAYOUT_FRAME_SAMPLES]; STEREO];
            accumulate(&mut own, noise, channels, from, to, ramp_left);
            let energy = mean_square(&own);
            loudest_noise = loudest_noise.max(energy);
            for (sum, part) in self.comfort.iter_mut().zip(&own) {
                for (sum, part) in sum.iter_mut().zip(part) {
                    *sum += part;
                }
            }
            slot.current = from.toward(to, ramp_left, PLAYOUT_FRAME_SAMPLES);
            slot.ramp_left = ramp_left.saturating_sub(PLAYOUT_FRAME_SAMPLES);
            let retirable = self
                .retired
                .as_ref()
                .is_none_or(|retired| retired.len() < retired.capacity());
            if slot.leaving
                && slot.current.is_silent()
                && retirable
                && let Some(left) = entry.take()
                && let Some(retired) = &mut self.retired
            {
                retired.push(left.stream);
            }
        }
        let summed = mean_square(&self.comfort);
        let cap = loudest_noise * 10f32.powf(COMFORT_NOISE_SUM_HEADROOM_DB / 10.0);
        let scale = if summed > cap && summed > 0.0 {
            (cap / summed).sqrt()
        } else {
            1.0
        };
        let to_limiter = FULL_SCALE / self.ceiling;
        for channel in 0..STEREO {
            for (mixed, comfort) in self.mix[channel].iter_mut().zip(&self.comfort[channel]) {
                *mixed = (*mixed + comfort * scale) * to_limiter;
            }
        }
        self.limiter.process(&mut self.mix);
        let from_limiter = self.ceiling / FULL_SCALE;
        for (index, frame) in out.as_chunks_mut::<STEREO>().0.iter_mut().enumerate() {
            for (channel, sample) in frame.iter_mut().enumerate() {
                *sample =
                    (self.mix[channel][index] * from_limiter).clamp(-self.ceiling, self.ceiling);
            }
        }
    }
}

fn accumulate(
    into: &mut [[f32; PLAYOUT_FRAME_SAMPLES]; STEREO],
    samples: &[f32],
    channels: usize,
    from: Matrix,
    to: Matrix,
    ramp_left: usize,
) {
    let steady = from == to;
    for index in 0..PLAYOUT_FRAME_SAMPLES {
        let matrix = if steady {
            to
        } else {
            from.toward(to, ramp_left, index + 1)
        };
        let (left, right) = if channels == 1 {
            let sample = samples[index];
            (sample, sample)
        } else {
            (samples[index * 2], samples[index * 2 + 1])
        };
        into[0][index] += matrix.left_from_left * left + matrix.left_from_right * right;
        into[1][index] += matrix.right_from_left * left + matrix.right_from_right * right;
    }
}

fn mean_square(planes: &[[f32; PLAYOUT_FRAME_SAMPLES]; STEREO]) -> f32 {
    let mut sum = 0.0f32;
    for plane in planes {
        for sample in plane {
            sum += sample * sample;
        }
    }
    sum / (PLAYOUT_FRAME_SAMPLES * STEREO) as f32
}
