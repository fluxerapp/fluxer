// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::time::{Duration, Instant};

use crossbeam_queue::ArrayQueue;
use fluxer_voice_client_core::Micros;
use fluxer_voice_client_core::playout::{
    OPUS_PACKET_BYTES_MAX, PLAYOUT_CEILING_DBFS, PLAYOUT_FRAME_SAMPLES, PLAYOUT_OUTPUT_CHANNELS,
    Playout, PlayoutPacket, PlayoutStreamConfig, PreparedStream, SpeakingEdge,
};
use fluxer_voice_client_core::qoe::AudioPlayoutStats;
use fluxer_voice_protocol::media_contract::AUDIO_PAYLOAD_TYPE;
use parking_lot::Mutex;

use crate::audio::io::convert::{
    ConvertError, DEVICE_CHUNK_SAMPLES_MAX, RateConverter, SAMPLE_RATE_HZ, f32_to_i16,
};
use crate::audio::io::ring::RenderRefProducer;
use crate::audio::io::rt_callback::saturating_add_single_writer;
use crate::audio::mix::{MASTER_GAIN_UNITY_Q12, MasterGain, SourceRingConsumer};

pub const REMOTE_PLAYOUT_STREAMS_MAX: usize = 64;

const PACKETS_QUEUED_MAX: usize = 1_024;
const COMMANDS_QUEUED_MAX: usize = 512;
const EDGES_QUEUED_MAX: usize = REMOTE_PLAYOUT_STREAMS_MAX * 2;
const STATS_QUEUED_MAX: usize = REMOTE_PLAYOUT_STREAMS_MAX * 2;
const STATS_INTERVAL_PULLS: u32 = 100;
const SILENT_AFTER: Duration = Duration::from_secs(1);
const BLOCK_SAMPLES: usize = PLAYOUT_FRAME_SAMPLES * PLAYOUT_OUTPUT_CHANNELS;
const RESAMPLED_GAIN_RECOVERY_PER_MS: f32 = 0.005;
pub const FALLBACK_AFTER: Duration = Duration::from_millis(200);

const _: () = assert!(PLAYOUT_OUTPUT_CHANNELS == 2);

#[derive(Debug, Clone, Copy)]
pub struct RemotePacket<'a> {
    pub timestamp: u32,
    pub marker: bool,
    pub voice_activity: Option<bool>,
    pub opus: &'a [u8],
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RemotePlayoutStats {
    pub stream: u32,
    pub stats: AudioPlayoutStats,
    pub target: Duration,
}

struct QueuedPacket {
    stream: u32,
    timestamp: u32,
    marker: bool,
    voice_activity: Option<bool>,
    arrival: Micros,
    len: usize,
    payload: [u8; OPUS_PACKET_BYTES_MAX],
}

enum Command {
    Add {
        stream: u32,
        prepared: PreparedStream,
    },
    Remove(u32),
    Gain {
        stream: u32,
        gain: f32,
        pan: f32,
    },
    MinimumDelay {
        stream: u32,
        minimum: Duration,
    },
}

#[derive(Clone, Copy)]
struct StreamState {
    stream: u32,
    music: bool,
    gain: f32,
    pan: f32,
    last_arrival: Micros,
    live: bool,
}

struct OutputTaps {
    generation: u64,
    local: SourceRingConsumer,
    render_ref: Option<RenderRefProducer>,
}

struct PlayoutMix {
    playout: Playout,
    streams: Vec<StreamState>,
    deaf: bool,
    pulls: u32,
    block: [f32; BLOCK_SAMPLES],
    mixed: [i16; BLOCK_SAMPLES],
    local: [i16; BLOCK_SAMPLES],
    mono: [i16; PLAYOUT_FRAME_SAMPLES],
    edges: [SpeakingEdge; EDGES_QUEUED_MAX],
    taps: Option<OutputTaps>,
    master_q12: u32,
    fallback: Option<Arc<RemotePlayout>>,
}

pub struct RemotePlayout {
    mix: Mutex<PlayoutMix>,
    packets: ArrayQueue<QueuedPacket>,
    commands: ArrayQueue<Command>,
    edges: ArrayQueue<SpeakingEdge>,
    stats: ArrayQueue<RemotePlayoutStats>,
    retired: ArrayQueue<PreparedStream>,
    deafened: Arc<AtomicBool>,
    master_gain: Arc<MasterGain>,
    origin: Instant,
    clock: Option<Arc<AtomicU64>>,
    packets_dropped: AtomicU64,
    output_generation: AtomicU64,
    own_pull_us: AtomicU64,
    fallback_blocks: AtomicU64,
}

impl core::fmt::Debug for RemotePlayout {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        f.debug_struct("RemotePlayout").finish_non_exhaustive()
    }
}

fn silent_edge() -> SpeakingEdge {
    SpeakingEdge {
        stream: 0,
        speaking: false,
    }
}

impl RemotePlayout {
    pub fn new(deafened: Arc<AtomicBool>, master_gain: Arc<MasterGain>) -> Arc<Self> {
        Self::build(deafened, master_gain, None)
    }

    pub fn with_clock(
        deafened: Arc<AtomicBool>,
        master_gain: Arc<MasterGain>,
        clock: Arc<AtomicU64>,
    ) -> Arc<Self> {
        Self::build(deafened, master_gain, Some(clock))
    }

    fn build(
        deafened: Arc<AtomicBool>,
        master_gain: Arc<MasterGain>,
        clock: Option<Arc<AtomicU64>>,
    ) -> Arc<Self> {
        Arc::new(Self {
            mix: Mutex::new(PlayoutMix {
                playout: Playout::real_time(REMOTE_PLAYOUT_STREAMS_MAX),
                streams: Vec::with_capacity(REMOTE_PLAYOUT_STREAMS_MAX),
                deaf: false,
                pulls: 0,
                block: [0.0; BLOCK_SAMPLES],
                mixed: [0; BLOCK_SAMPLES],
                local: [0; BLOCK_SAMPLES],
                mono: [0; PLAYOUT_FRAME_SAMPLES],
                edges: [silent_edge(); EDGES_QUEUED_MAX],
                taps: None,
                master_q12: MASTER_GAIN_UNITY_Q12,
                fallback: None,
            }),
            packets: ArrayQueue::new(PACKETS_QUEUED_MAX),
            commands: ArrayQueue::new(COMMANDS_QUEUED_MAX),
            edges: ArrayQueue::new(EDGES_QUEUED_MAX),
            stats: ArrayQueue::new(STATS_QUEUED_MAX),
            retired: ArrayQueue::new(REMOTE_PLAYOUT_STREAMS_MAX * 2),
            deafened,
            master_gain,
            origin: Instant::now(),
            clock,
            packets_dropped: AtomicU64::new(0),
            output_generation: AtomicU64::new(0),
            own_pull_us: AtomicU64::new(0),
            fallback_blocks: AtomicU64::new(0),
        })
    }

    fn now(&self) -> Micros {
        match &self.clock {
            Some(clock) => Micros(clock.load(Ordering::Relaxed)),
            None => Micros(u64::try_from(self.origin.elapsed().as_micros()).unwrap_or(u64::MAX)),
        }
    }

    pub fn add(&self, stream: u32, config: PlayoutStreamConfig) -> bool {
        self.free_retired();
        let Ok(prepared) = PreparedStream::new(config) else {
            return false;
        };
        self.commands
            .push(Command::Add { stream, prepared })
            .is_ok()
    }

    pub fn remove(&self, stream: u32) -> bool {
        self.commands.push(Command::Remove(stream)).is_ok()
    }

    pub fn set_gain(&self, stream: u32, gain: f32, pan: f32) -> bool {
        self.commands
            .push(Command::Gain { stream, gain, pan })
            .is_ok()
    }

    pub fn set_minimum_delay(&self, stream: u32, minimum: Duration) -> bool {
        self.commands
            .push(Command::MinimumDelay { stream, minimum })
            .is_ok()
    }

    pub fn push(&self, stream: u32, packet: RemotePacket<'_>) -> bool {
        if packet.opus.is_empty() || packet.opus.len() > OPUS_PACKET_BYTES_MAX {
            return false;
        }
        let mut queued = QueuedPacket {
            stream,
            timestamp: packet.timestamp,
            marker: packet.marker,
            voice_activity: packet.voice_activity,
            arrival: self.now(),
            len: packet.opus.len(),
            payload: [0; OPUS_PACKET_BYTES_MAX],
        };
        queued.payload[..packet.opus.len()].copy_from_slice(packet.opus);
        if self.packets.push(queued).is_err() {
            self.packets_dropped.fetch_add(1, Ordering::Relaxed);
            return false;
        }
        true
    }

    pub fn packets_dropped(&self) -> u64 {
        self.packets_dropped.load(Ordering::Relaxed)
    }

    pub fn take_edges(&self, out: &mut Vec<SpeakingEdge>) {
        self.free_retired();
        while let Some(edge) = self.edges.pop() {
            out.push(edge);
        }
    }

    pub fn take_stats(&self, out: &mut Vec<RemotePlayoutStats>) {
        while let Some(stats) = self.stats.pop() {
            out.push(stats);
        }
    }

    fn free_retired(&self) {
        while self.retired.pop().is_some() {}
    }

    pub(crate) fn attach_output(
        &self,
        local: SourceRingConsumer,
        render_ref: Option<RenderRefProducer>,
    ) -> u64 {
        self.free_retired();
        let generation = self.output_generation.fetch_add(1, Ordering::Relaxed) + 1;
        let previous = self.mix.lock().taps.replace(OutputTaps {
            generation,
            local,
            render_ref,
        });
        drop(previous);
        generation
    }

    pub(crate) fn detach_output(&self, generation: u64) {
        let taps = {
            let mut mix = self.mix.lock();
            if mix
                .taps
                .as_ref()
                .is_some_and(|taps| taps.generation == generation)
            {
                mix.taps.take()
            } else {
                None
            }
        };
        drop(taps);
        self.free_retired();
    }

    pub fn set_fallback(&self, fallback: Option<Arc<RemotePlayout>>) {
        if let Some(fallback) = fallback.as_ref() {
            assert!(!core::ptr::eq(Arc::as_ptr(fallback), self));
        }
        let previous = core::mem::replace(&mut self.mix.lock().fallback, fallback);
        drop(previous);
    }

    pub fn fallback_blocks(&self) -> u64 {
        self.fallback_blocks.load(Ordering::Relaxed)
    }

    fn pull_block(&self) -> Option<[i16; BLOCK_SAMPLES]> {
        let mut mix = self.mix.try_lock()?;
        let now = self.now();
        self.own_pull_us.store(now.0.max(1), Ordering::Relaxed);
        let fallback = mix
            .fallback
            .as_ref()
            .and_then(|fallback| fallback.pull_orphaned_block());
        let mixed = self.mix_block(&mut mix, now, fallback.as_ref());
        Some(mixed)
    }

    fn pull_orphaned_block(&self) -> Option<[i16; BLOCK_SAMPLES]> {
        let now = self.now();
        let last = self.own_pull_us.load(Ordering::Relaxed);
        let fallback_after = u64::try_from(FALLBACK_AFTER.as_micros()).expect("fits");
        if last != 0 && now.0.saturating_sub(last) <= fallback_after {
            return None;
        }
        let mut mix = self.mix.try_lock()?;
        self.fallback_blocks.fetch_add(1, Ordering::Relaxed);
        Some(self.mix_block(&mut mix, now, None))
    }

    fn mix_block(
        &self,
        mix: &mut PlayoutMix,
        now: Micros,
        extra: Option<&[i16; BLOCK_SAMPLES]>,
    ) -> [i16; BLOCK_SAMPLES] {
        mix.apply_commands(&self.commands, &self.retired, &self.stats);
        mix.insert_packets(&self.packets);
        mix.follow_deafen(self.deafened.load(Ordering::Relaxed));
        mix.mark_silent_streams(now);
        mix.master_q12 = self.master_gain.target_q12();
        let mixed = mix.render(now, extra);
        mix.publish(&self.edges, &self.stats, &self.retired);
        mixed
    }
}

impl PlayoutMix {
    fn position(&self, stream: u32) -> Option<usize> {
        self.streams.iter().position(|state| state.stream == stream)
    }

    fn apply_commands(
        &mut self,
        commands: &ArrayQueue<Command>,
        retired: &ArrayQueue<PreparedStream>,
        stats: &ArrayQueue<RemotePlayoutStats>,
    ) {
        while let Some(command) = commands.pop() {
            match command {
                Command::Add { stream, prepared } => {
                    if let Some(refused) = self.add(stream, prepared) {
                        let _ = retired.push(refused);
                    }
                }
                Command::Remove(stream) => {
                    if let Some(index) = self.position(stream) {
                        self.publish_stream(stream, stats);
                        self.streams.swap_remove(index);
                        let _ = self.playout.remove_stream(stream);
                    }
                }
                Command::Gain { stream, gain, pan } => {
                    if let Some(index) = self.position(stream) {
                        let state = &mut self.streams[index];
                        state.gain = gain;
                        state.pan = pan;
                        let _ = self.playout.set_gain(stream, gain, pan);
                    }
                }
                Command::MinimumDelay { stream, minimum } => {
                    let _ = self.playout.set_minimum_delay(stream, minimum);
                }
            }
        }
    }

    fn add(&mut self, stream: u32, prepared: PreparedStream) -> Option<PreparedStream> {
        if let Some(index) = self.position(stream) {
            self.streams.swap_remove(index);
            let _ = self.playout.remove_stream(stream);
        }
        if self.streams.len() >= REMOTE_PLAYOUT_STREAMS_MAX {
            return Some(prepared);
        }
        let music = prepared.music();
        if let Err((_, refused)) = self.playout.add_prepared(stream, prepared) {
            return Some(refused);
        }
        if self.deaf && !music {
            let _ = self.playout.set_cut(stream, true);
        }
        self.streams.push(StreamState {
            stream,
            music,
            gain: 1.0,
            pan: 0.0,
            last_arrival: Micros::ZERO,
            live: true,
        });
        None
    }

    fn insert_packets(&mut self, packets: &ArrayQueue<QueuedPacket>) {
        while let Some(packet) = packets.pop() {
            let Some(index) = self.position(packet.stream) else {
                continue;
            };
            let state = &mut self.streams[index];
            state.last_arrival = packet.arrival;
            if !state.live {
                state.live = true;
                let _ = self.playout.set_live(packet.stream, true);
            }
            let _ = self.playout.insert(
                packet.stream,
                PlayoutPacket {
                    payload_type: AUDIO_PAYLOAD_TYPE,
                    timestamp: packet.timestamp,
                    marker: packet.marker,
                    voice_activity: packet.voice_activity,
                    payload: &packet.payload[..packet.len],
                },
                packet.arrival,
            );
        }
    }

    fn follow_deafen(&mut self, deaf: bool) {
        if deaf == self.deaf {
            return;
        }
        self.deaf = deaf;
        for state in &self.streams {
            if state.music {
                continue;
            }
            let _ = self.playout.set_cut(state.stream, deaf);
        }
    }

    fn mark_silent_streams(&mut self, now: Micros) {
        let silent_after = u64::try_from(SILENT_AFTER.as_micros()).expect("fits");
        for state in &mut self.streams {
            if state.live && now.0.saturating_sub(state.last_arrival.0) > silent_after {
                state.live = false;
                let _ = self.playout.set_live(state.stream, false);
            }
        }
    }

    fn render(
        &mut self,
        now: Micros,
        extra: Option<&[i16; BLOCK_SAMPLES]>,
    ) -> [i16; BLOCK_SAMPLES] {
        self.playout.pull_10ms(&mut self.block, now);
        let master = self.master_q12 as f32 / MASTER_GAIN_UNITY_Q12 as f32;
        self.local.fill(0);
        if let Some(taps) = &mut self.taps {
            taps.local.drain_into(&mut self.local);
        }
        for ((mixed, sample), local) in self.mixed.iter_mut().zip(&self.block).zip(&self.local) {
            let voice = i32::from(f32_to_i16(sample * master));
            *mixed =
                (voice + i32::from(*local)).clamp(i32::from(i16::MIN), i32::from(i16::MAX)) as i16;
        }
        if let Some(extra) = extra {
            for (mixed, sample) in self.mixed.iter_mut().zip(extra) {
                *mixed = mixed.saturating_add(*sample);
            }
        }
        if let Some(render_ref) = self.taps.as_mut().and_then(|taps| taps.render_ref.as_mut()) {
            for (mono, pair) in self.mono.iter_mut().zip(self.mixed.as_chunks::<2>().0) {
                *mono = ((i32::from(pair[0]) + i32::from(pair[1])) / 2) as i16;
            }
            render_ref.push_block(&self.mono);
        }
        self.mixed
    }

    fn publish(
        &mut self,
        edges: &ArrayQueue<SpeakingEdge>,
        stats: &ArrayQueue<RemotePlayoutStats>,
        retired: &ArrayQueue<PreparedStream>,
    ) {
        let taken = self.playout.take_speaking_edges(&mut self.edges);
        for edge in &self.edges[..taken] {
            let _ = edges.push(*edge);
        }
        while !retired.is_full() {
            let Some(stream) = self.playout.take_retired() else {
                break;
            };
            let _ = retired.push(stream);
        }
        self.pulls += 1;
        if self.pulls < STATS_INTERVAL_PULLS {
            return;
        }
        self.pulls = 0;
        for index in 0..self.streams.len() {
            self.publish_stream(self.streams[index].stream, stats);
        }
    }

    fn publish_stream(&self, stream: u32, stats: &ArrayQueue<RemotePlayoutStats>) {
        if let (Ok(counters), Ok(target)) = (
            self.playout.stats(stream),
            self.playout.target_delay(stream),
        ) {
            let _ = stats.push(RemotePlayoutStats {
                stream,
                stats: counters,
                target,
            });
        }
    }
}

struct StereoConverter {
    left: RateConverter,
    right: RateConverter,
    left_in: Vec<i16>,
    right_in: Vec<i16>,
    left_out: Vec<f32>,
    right_out: Vec<f32>,
    ceiling: f32,
    gain: f32,
}

impl StereoConverter {
    fn write_resampled(&mut self, fifo: &mut StereoFifo) {
        self.left.process_f32(&self.left_in, &mut self.left_out);
        self.right.process_f32(&self.right_in, &mut self.right_out);
        assert_eq!(self.left_out.len(), self.right_out.len());
        let frames_per_ms = self.left.target_rate_hz().div_ceil(1000) as usize;
        let mut windows = self
            .left_out
            .chunks(frames_per_ms)
            .zip(self.right_out.chunks(frames_per_ms))
            .map(|(left, right)| {
                let peak = left
                    .iter()
                    .chain(right)
                    .fold(self.ceiling, |p, sample| p.max(sample.abs()));
                (left, right, self.ceiling / peak)
            })
            .peekable();
        while let Some((left, right, limit)) = windows.next() {
            let next_limit = windows.peek().map_or(1.0, |w| w.2);
            let start = self.gain.min(limit);
            let release = RESAMPLED_GAIN_RECOVERY_PER_MS * left.len() as f32 / frames_per_ms as f32;
            self.gain = (start + release).min(limit).min(next_limit);
            let step = (self.gain - start) / left.len() as f32;
            for (index, (&l, &r)) in left.iter().zip(right).enumerate() {
                let gain = start + step * index as f32;
                fifo.push(f32_to_i16(l * gain), f32_to_i16(r * gain));
            }
        }
    }
}

struct StereoFifo {
    samples: Box<[i16]>,
    capacity: usize,
    read: usize,
    len: usize,
}

impl StereoFifo {
    fn new(capacity: usize) -> Self {
        Self {
            samples: vec![0; capacity * 2].into_boxed_slice(),
            capacity,
            read: 0,
            len: 0,
        }
    }

    fn push(&mut self, left: i16, right: i16) {
        assert!(self.len < self.capacity);
        let at = (self.read + self.len) % self.capacity;
        self.samples[at * 2] = left;
        self.samples[at * 2 + 1] = right;
        self.len += 1;
    }

    fn pop_into(&mut self, out: &mut [i16]) -> usize {
        let available = self.len.min(out.len() / 2);
        for index in 0..available {
            let at = (self.read + index) % self.capacity;
            out[index * 2] = self.samples[at * 2];
            out[index * 2 + 1] = self.samples[at * 2 + 1];
        }
        self.read = (self.read + available) % self.capacity;
        self.len -= available;
        available
    }
}

pub struct PlayoutPull {
    remote: Arc<RemotePlayout>,
    converter: Option<StereoConverter>,
    fifo: StereoFifo,
    out: Box<[i16]>,
    underrun_samples: Arc<AtomicU64>,
}

impl PlayoutPull {
    pub fn new(
        remote: Arc<RemotePlayout>,
        target_rate_hz: u32,
        underrun_samples: Arc<AtomicU64>,
    ) -> Result<Self, ConvertError> {
        let converter: Option<StereoConverter> = if target_rate_hz == SAMPLE_RATE_HZ {
            None
        } else {
            let left = RateConverter::new(SAMPLE_RATE_HZ, target_rate_hz)?;
            let right = RateConverter::new(SAMPLE_RATE_HZ, target_rate_hz)?;
            let capacity = left.output_frames_max(PLAYOUT_FRAME_SAMPLES);
            Some(StereoConverter {
                left,
                right,
                left_in: Vec::with_capacity(PLAYOUT_FRAME_SAMPLES),
                right_in: Vec::with_capacity(PLAYOUT_FRAME_SAMPLES),
                left_out: Vec::with_capacity(capacity),
                right_out: Vec::with_capacity(capacity),
                ceiling: 10f32.powf(PLAYOUT_CEILING_DBFS / 20.0),
                gain: 1.0,
            })
        };
        let block_frames_max = converter
            .as_ref()
            .map_or(PLAYOUT_FRAME_SAMPLES, |converter| {
                converter.left.output_frames_max(PLAYOUT_FRAME_SAMPLES)
            });
        let capacity = DEVICE_CHUNK_SAMPLES_MAX + block_frames_max;
        Ok(Self {
            remote,
            converter,
            fifo: StereoFifo::new(capacity),
            out: vec![0; DEVICE_CHUNK_SAMPLES_MAX * 2].into_boxed_slice(),
            underrun_samples,
        })
    }

    fn refill(&mut self) -> bool {
        let Some(block) = self.remote.pull_block() else {
            return false;
        };
        let Some(converter) = self.converter.as_mut() else {
            for pair in block.as_chunks::<2>().0 {
                self.fifo.push(pair[0], pair[1]);
            }
            return true;
        };
        converter.left_in.clear();
        converter.right_in.clear();
        for pair in block.as_chunks::<2>().0 {
            converter.left_in.push(pair[0]);
            converter.right_in.push(pair[1]);
        }
        converter.write_resampled(&mut self.fifo);
        true
    }

    pub fn render(&mut self, frames: usize) -> &[i16] {
        assert!(frames <= DEVICE_CHUNK_SAMPLES_MAX);
        while self.fifo.len < frames {
            if !self.refill() {
                break;
            }
        }
        let available = self.fifo.pop_into(&mut self.out[..frames * 2]);
        self.out[available * 2..frames * 2].fill(0);
        if available < frames {
            saturating_add_single_writer(
                &self.underrun_samples,
                u64::try_from((frames - available) * 2).unwrap_or(u64::MAX),
            );
        }
        &self.out[..frames * 2]
    }
}
