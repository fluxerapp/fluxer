// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use fluxer_voice_protocol::media_contract::AUDIO_RED_TIMESTAMP_OFFSET;

use super::background::BackgroundNoise;
use super::buffer::{PacketBuffer, Stored};
use super::decoder::{VoiceDecoder, VoiceDecoderError, opus_packet_has_lbrr, opus_packet_samples};
use super::delay::{DelayManager, DelayManagerConfig};
use super::merge::{
    MERGE_CONTINUATION_SAMPLES, MERGE_CORRELATION_SAMPLES, MERGE_LAG_MAX, MERGE_PERIOD_MIN,
    MergeHistory, MergeSource, merge_plan, merge_source,
};
use super::stretch::{
    CORRELATION_GATE, CORRELATION_GATE_FAST, SPLICE, STRETCH_INPUT_MIN, fade_in, insert, merge_lag,
    pitch_period, remove,
};
use super::{
    InsertOutcome, PACKET_SAMPLES_MAX, PLAYOUT_FRAME_SAMPLES, PLAYOUT_PACKET_SLOTS,
    PLAYOUT_SAMPLE_RATE_HZ, PlayoutStreamConfig,
};
use crate::clock::Micros;
use crate::qoe::{AudioPlayoutMeter, AudioPlayoutStats, PlayoutDelay};

pub(crate) const TARGET_FLOOR: Duration = Duration::from_millis(20);
pub(crate) const MUSIC_TARGET_FLOOR: Duration = Duration::from_millis(60);
pub(crate) const TARGET_MAX: Duration =
    Duration::from_millis(PLAYOUT_PACKET_SLOTS as u64 * PACKET_MS * 3 / 4);
pub(crate) const STRETCH_COOLDOWN_PULLS: u8 = 5;
pub(crate) const WAIT_FOR_PACKET_PULLS_MAX: u32 = 10;
pub(crate) const MUTE_SLOPE_FIRST_PULL: u32 = 3;
pub(crate) const MUTE_SLOPE_STEEP_PULL: u32 = 7;
pub(crate) const CONCEALMENT_TO_NOISE_PULLS: u32 = 20;
pub(crate) const MUSIC_QUIET_DB: f32 = 20.0;
pub(crate) const MERGE_SAMPLES: usize = 120;
pub(crate) const LIVE_FADE_SAMPLES: usize = 4_800;
pub(crate) const SPEAKING_LEVEL_DBOV_MAX: u8 = 45;
pub(crate) const SPEAKING_ON_FRAMES: u32 = 2;
pub(crate) const SPEAKING_OFF_FRAMES: u32 = 30;

const PACKET_MS: u64 = 20;
const PACKET_SAMPLES: usize = 960;
const CHANNELS_MAX: usize = 2;
const SYNC_CAPACITY: usize = 8_192;
const DECODE_CAPACITY: usize = PACKET_SAMPLES_MAX * CHANNELS_MAX;
const MUSIC_LEVEL_SMOOTHING: f32 = 0.05;
const MUTE_SLOPE_GENTLE: f32 = 0.05;
const MEAN_SQUARE_FLOOR: f32 = 1e-10;
const COMFORT_NOISE_UPDATE_MARGIN: f32 = 4.0;
const SILENT_EXPANSION_FLOOR: f32 = 1e-6;
const REFILLS_PER_PULL_MAX: usize = 64;
const PREROLL_SAMPLES: i64 = (crate::send::voice::PREROLL_PACKETS * PACKET_SAMPLES) as i64;

const _: () = assert!(PLAYOUT_FRAME_SAMPLES + 2 * PACKET_SAMPLES_MAX + SPLICE < SYNC_CAPACITY);
const _: () = assert!(MUTE_SLOPE_STEEP_PULL > MUTE_SLOPE_FIRST_PULL);
const _: () = assert!(CONCEALMENT_TO_NOISE_PULLS > MUTE_SLOPE_STEEP_PULL);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
enum Kind {
    Played,
    Concealed,
    ConcealedSilent,
    Noise,
    Silent,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Mode {
    Start,
    Normal,
    Lost,
    Expand,
    Noise,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Stretch {
    None,
    Accelerate { fast: bool },
    PreemptiveExpand,
}

struct SyncBuffer {
    voice: Vec<f32>,
    noise: Vec<f32>,
    kind: Vec<Kind>,
    start: usize,
    end: usize,
    appended: u64,
    channels: usize,
}

impl SyncBuffer {
    fn new(channels: usize) -> Self {
        Self {
            voice: vec![0.0; SYNC_CAPACITY * channels],
            noise: vec![0.0; SYNC_CAPACITY * channels],
            kind: vec![Kind::Silent; SYNC_CAPACITY],
            start: 0,
            end: 0,
            appended: 0,
            channels,
        }
    }

    fn len(&self) -> usize {
        self.end - self.start
    }

    fn reserve(&mut self, frames: usize) -> usize {
        if self.end + frames > SYNC_CAPACITY {
            let channels = self.channels;
            self.voice
                .copy_within(self.start * channels..self.end * channels, 0);
            self.noise
                .copy_within(self.start * channels..self.end * channels, 0);
            self.kind.copy_within(self.start..self.end, 0);
            self.end -= self.start;
            self.start = 0;
        }
        assert!(self.end + frames <= SYNC_CAPACITY);
        let at = self.end;
        let channels = self.channels;
        self.voice[at * channels..(at + frames) * channels].fill(0.0);
        self.noise[at * channels..(at + frames) * channels].fill(0.0);
        self.end += frames;
        self.appended += frames as u64;
        at
    }

    fn mark(&mut self, at: usize, frames: usize, kind: Kind) {
        self.kind[at..at + frames].fill(kind);
    }

    fn compact(&mut self) {
        let channels = self.channels;
        self.voice
            .copy_within(self.start * channels..self.end * channels, 0);
        self.noise
            .copy_within(self.start * channels..self.end * channels, 0);
        self.kind.copy_within(self.start..self.end, 0);
        self.end -= self.start;
        self.start = 0;
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct Pulled {
    pub(crate) speaking_edge: Option<bool>,
}

pub(crate) struct RemoteStream {
    config: PlayoutStreamConfig,
    channels: usize,
    buffer: PacketBuffer,
    delay: DelayManager,
    decoder: VoiceDecoder,
    sync: SyncBuffer,
    background: BackgroundNoise,
    meter: AudioPlayoutMeter,
    decoded: Vec<f32>,
    ahead: Vec<f32>,
    ahead_of: Option<(i64, usize)>,
    mono: Vec<f32>,
    continuation: Vec<f32>,
    continuation_mono: Vec<f32>,
    history: MergeHistory,
    real_appended: u64,
    real_end: i64,
    mode: Mode,
    next: Option<i64>,
    newest: Option<i64>,
    frame_samples: usize,
    dtx: bool,
    unvoiced: bool,
    sets_voice_bit: bool,
    quiet: bool,
    tail_quiet: bool,
    preroll_end: Option<i64>,
    expanded: usize,
    concealed_pulls: u32,
    expand_gain: f32,
    noise_generated: usize,
    cooldown: u8,
    live: bool,
    live_gain: f32,
    music_level: f32,
    speaking: bool,
    voiced_run: u32,
    quiet_run: u32,
    last_voice: [f32; CHANNELS_MAX],
    pending_merge: bool,
}

impl RemoteStream {
    pub(crate) fn new(config: PlayoutStreamConfig) -> Result<Self, VoiceDecoderError> {
        let decoder = VoiceDecoder::new(config.channels, config.decoder_complexity)?;
        let channels = decoder.channels();
        Ok(Self {
            config,
            channels,
            buffer: PacketBuffer::new(),
            delay: DelayManager::new(DelayManagerConfig {
                clock_rate_hz: PLAYOUT_SAMPLE_RATE_HZ,
                target_min: Self::floor_of(&config),
                target_max: TARGET_MAX,
            }),
            decoder,
            sync: SyncBuffer::new(channels),
            background: BackgroundNoise::new(PLAYOUT_SAMPLE_RATE_HZ),
            meter: AudioPlayoutMeter::new(PLAYOUT_SAMPLE_RATE_HZ),
            decoded: vec![0.0; DECODE_CAPACITY],
            ahead: vec![0.0; DECODE_CAPACITY],
            ahead_of: None,
            mono: vec![0.0; SYNC_CAPACITY],
            continuation: vec![0.0; MERGE_CONTINUATION_SAMPLES * CHANNELS_MAX],
            continuation_mono: vec![0.0; MERGE_CONTINUATION_SAMPLES],
            history: MergeHistory::new(),
            real_appended: 0,
            real_end: 0,
            mode: Mode::Start,
            next: None,
            newest: None,
            frame_samples: PACKET_SAMPLES,
            dtx: false,
            unvoiced: false,
            sets_voice_bit: false,
            quiet: true,
            tail_quiet: false,
            preroll_end: None,
            expanded: 0,
            concealed_pulls: 0,
            expand_gain: 1.0,
            noise_generated: 0,
            cooldown: 0,
            live: true,
            live_gain: 1.0,
            music_level: 0.0,
            speaking: false,
            voiced_run: 0,
            quiet_run: 0,
            last_voice: [0.0; CHANNELS_MAX],
            pending_merge: false,
        })
    }

    fn floor_of(config: &PlayoutStreamConfig) -> Duration {
        let floor = if config.music {
            MUSIC_TARGET_FLOOR
        } else {
            TARGET_FLOOR
        };
        floor.max(config.minimum_delay).min(TARGET_MAX)
    }

    pub(crate) fn channels(&self) -> usize {
        self.channels
    }

    pub(crate) fn music(&self) -> bool {
        self.config.music
    }

    pub(crate) fn stats(&self) -> AudioPlayoutStats {
        self.meter.stats()
    }

    pub(crate) fn speaking(&self) -> bool {
        self.speaking
    }

    pub(crate) fn target(&self) -> Duration {
        self.delay.target().max(Self::floor_of(&self.config))
    }

    pub(crate) fn set_minimum_delay(&mut self, minimum: Duration) {
        self.config.minimum_delay = minimum;
    }

    pub(crate) fn set_live(&mut self, live: bool) {
        self.live = live;
    }

    pub(crate) fn set_decoder_complexity(
        &mut self,
        complexity: u8,
    ) -> Result<(), VoiceDecoderError> {
        self.decoder.set_complexity(complexity)?;
        self.config.decoder_complexity = complexity;
        Ok(())
    }

    pub(crate) fn insert(
        &mut self,
        timestamp: u32,
        marker: bool,
        voice: Option<bool>,
        primary: &[u8],
        redundant: Option<&[u8]>,
        arrival: Micros,
    ) -> InsertOutcome {
        let Some(samples) = opus_packet_samples(primary) else {
            return InsertOutcome::Malformed;
        };
        let extended = self.delay.extend(timestamp);
        let dtx = primary.len() <= super::buffer::DTX_PAYLOAD_BYTES_MAX;
        self.sets_voice_bit |= dtx || voice == Some(true);
        let voice = voice.filter(|_| self.sets_voice_bit);
        let unvoiced = voice == Some(false);
        if marker || (self.quiet && !dtx && !unvoiced) {
            self.preroll_end = Some(extended + PREROLL_SAMPLES);
        }
        let held_back = self.preroll_end.is_some_and(|end| extended < end);
        self.delay
            .observe_extended(extended, samples, arrival, !held_back);
        self.quiet = dtx || unvoiced;
        self.newest = Some(self.newest.map_or(extended, |newest| newest.max(extended)));
        if let Some(copy) = redundant
            && !copy.is_empty()
            && let Some(copy_samples) = opus_packet_samples(copy)
        {
            let copy_timestamp = extended - i64::from(AUDIO_RED_TIMESTAMP_OFFSET);
            self.buffer
                .insert(copy_timestamp, copy_samples, copy, None, true, self.next);
        }
        match self
            .buffer
            .insert(extended, samples, primary, voice, false, self.next)
        {
            Stored::New | Stored::Replaced => InsertOutcome::Stored,
            Stored::Duplicate => InsertOutcome::Duplicate,
            Stored::Late => InsertOutcome::Late,
            Stored::Overflow => InsertOutcome::Overflow,
        }
    }

    pub(crate) fn pull(
        &mut self,
        now: Micros,
        voice: &mut [f32],
        noise: &mut [f32],
        audible: bool,
    ) -> Pulled {
        let channels = self.channels;
        assert_eq!(voice.len(), PLAYOUT_FRAME_SAMPLES * channels);
        assert_eq!(noise.len(), PLAYOUT_FRAME_SAMPLES * channels);
        let mut refills = 0;
        while self.sync.len() < PLAYOUT_FRAME_SAMPLES {
            self.refill(now);
            refills += 1;
            assert!(refills < REFILLS_PER_PULL_MAX);
        }
        let start = self.sync.start;
        let range = start * channels..(start + PLAYOUT_FRAME_SAMPLES) * channels;
        voice.copy_from_slice(&self.sync.voice[range.clone()]);
        noise.copy_from_slice(&self.sync.noise[range]);
        let delay = self.playout_delay(now);
        let mut played = 0u32;
        let mut run = (self.sync.kind[start], 0u32);
        for index in start..start + PLAYOUT_FRAME_SAMPLES {
            let kind = self.sync.kind[index];
            if kind == Kind::Played {
                played += 1;
            }
            if kind != run.0 {
                self.meter_run(run.0, run.1, delay);
                run = (kind, 0);
            }
            run.1 += 1;
        }
        self.meter_run(run.0, run.1, delay);
        self.sync.start += PLAYOUT_FRAME_SAMPLES;
        if self.sync.start == self.sync.end {
            self.sync.start = 0;
            self.sync.end = 0;
        }
        self.cooldown = self.cooldown.saturating_sub(1);
        self.apply_live_fade(noise);
        let edge = self.speaking_edge(voice, played, audible);
        Pulled {
            speaking_edge: edge,
        }
    }

    fn meter_run(&mut self, kind: Kind, samples: u32, delay: PlayoutDelay) {
        match kind {
            Kind::Played => self.meter.played(samples, delay),
            Kind::Concealed => self.meter.concealed(samples, false, delay),
            Kind::ConcealedSilent => self.meter.concealed(samples, true, delay),
            Kind::Noise => self.meter.comfort_noise(
                samples,
                PlayoutDelay {
                    buffered_micros: delay.target_micros,
                    ..delay
                },
            ),
            Kind::Silent => {}
        }
    }

    fn apply_live_fade(&mut self, noise: &mut [f32]) {
        let target = if self.live { 1.0 } else { 0.0 };
        if self.live_gain == target {
            if target == 0.0 {
                noise.fill(0.0);
            }
            return;
        }
        let step = 1.0 / LIVE_FADE_SAMPLES as f32;
        for frame in noise.chunks_exact_mut(self.channels) {
            self.live_gain = if self.live_gain < target {
                (self.live_gain + step).min(target)
            } else {
                (self.live_gain - step).max(target)
            };
            for sample in frame {
                *sample *= self.live_gain;
            }
        }
    }

    fn speaking_edge(&mut self, voice: &[f32], played: u32, audible: bool) -> Option<bool> {
        let voiced = played > 0 && self.live && audible && {
            let mean_square =
                voice.iter().map(|sample| sample * sample).sum::<f32>() / voice.len() as f32;
            rfc6464_level(mean_square) <= SPEAKING_LEVEL_DBOV_MAX
        };
        if voiced {
            self.voiced_run += 1;
            self.quiet_run = 0;
        } else {
            self.quiet_run += 1;
            self.voiced_run = 0;
        }
        if !self.speaking && self.voiced_run >= SPEAKING_ON_FRAMES {
            self.speaking = true;
            return Some(true);
        }
        if self.speaking && self.quiet_run >= SPEAKING_OFF_FRAMES {
            self.speaking = false;
            return Some(false);
        }
        None
    }

    fn target_samples(&self) -> usize {
        duration_samples(self.target())
    }

    fn playout_delay(&self, now: Micros) -> PlayoutDelay {
        PlayoutDelay {
            buffered_micros: u64::try_from(self.buffered_us(now).max(0)).unwrap_or(0),
            target_micros: u64::try_from(self.target().as_micros()).unwrap_or(u64::MAX),
            minimum_micros: u64::try_from(Self::floor_of(&self.config).as_micros())
                .unwrap_or(u64::MAX),
        }
    }

    fn buffered_us(&self, now: Micros) -> i64 {
        let (Some(next), Some(base)) = (self.next, self.delay.base_transit_us()) else {
            return 0;
        };
        let play = next - i64::try_from(self.sync.len()).expect("a sync length fits i64");
        let now_us = i64::try_from(now.0).expect("a clock fits i64");
        now_us - self.delay.media_us(play) - base
    }

    fn refill(&mut self, now: Micros) {
        if let Some(next) = self.next {
            self.buffer.discard_before(next);
        }
        let head = self
            .buffer
            .head()
            .map(|index| (index, self.buffer.get(index).timestamp));
        let target = self.target_samples();
        match (self.next, head) {
            (None, None) => self.silence(),
            (None, Some((_, timestamp))) => {
                let span = usize::try_from(self.buffer.span_from(timestamp)).unwrap_or(0);
                if span < target / 2 && self.mode == Mode::Start && !self.oldest_is_due(now) {
                    self.silence();
                    return;
                }
                self.next = Some(timestamp);
                self.decode_expected(now);
            }
            (Some(_), None) => {
                if self.dtx || self.mode == Mode::Noise {
                    self.comfort_noise(PLAYOUT_FRAME_SAMPLES);
                } else {
                    self.expand_stall();
                }
            }
            (Some(next), Some(_))
                if self.mode == Mode::Expand
                    && usize::try_from(self.buffer.span_from(next)).unwrap_or(0) < target / 2
                    && !self.oldest_is_due(now) =>
            {
                self.expand_stall();
            }
            (Some(next), Some((_, timestamp))) if timestamp == next => {
                self.decode_expected(now);
            }
            (Some(next), Some((index, timestamp))) => {
                self.future(now, next, index, timestamp, target);
            }
        }
    }

    fn oldest_is_due(&self, now: Micros) -> bool {
        let Some(head) = self.buffer.head() else {
            return false;
        };
        let Some(base) = self.delay.base_transit_us() else {
            return true;
        };
        let timestamp = self.buffer.get(head).timestamp;
        let now_us = i64::try_from(now.0).expect("a clock fits i64");
        let target_us = i64::try_from(self.target().as_micros()).expect("a target fits i64");
        now_us - self.delay.media_us(timestamp) - base >= target_us
    }

    fn future(&mut self, now: Micros, next: i64, index: usize, timestamp: i64, target: usize) {
        let leap = usize::try_from(timestamp - next).expect("a future packet is ahead");
        if self.dtx || self.mode == Mode::Noise {
            let target = i64::try_from(target).expect("a target fits i64");
            let mut diff = i64::try_from(self.noise_generated).expect("noise fits i64")
                - i64::try_from(leap).expect("a leap fits i64");
            let excess = -diff - target;
            if excess > target / 2 {
                self.noise_generated += usize::try_from(excess).expect("positive");
                diff += excess;
            }
            if diff < 0 {
                self.comfort_noise(PLAYOUT_FRAME_SAMPLES);
                return;
            }
            self.next = Some(timestamp);
            self.decode_expected(now);
            return;
        }
        if self.mode == Mode::Expand {
            let span = usize::try_from(self.buffer.span_from(next)).unwrap_or(0);
            if self.expanded < leap
                && self.concealed_pulls < WAIT_FOR_PACKET_PULLS_MAX
                && span < target
            {
                self.expand_stall();
                return;
            }
            self.next = Some(timestamp);
            self.decode_expected(now);
            return;
        }
        let lost = self.frame_samples.min(leap);
        let packet = self.buffer.get(index);
        let recovered = leap == lost && !packet.is_dtx() && opus_packet_has_lbrr(packet.payload());
        self.ahead_of = None;
        if recovered {
            let payload_len = packet.payload().len();
            let mut payload = [0u8; super::OPUS_PACKET_BYTES_MAX];
            payload[..payload_len].copy_from_slice(packet.payload());
            let channels = self.channels;
            if let Ok(samples) =
                self.decoder
                    .decode_fec(&payload[..payload_len], lost, &mut self.decoded)
                && samples == lost
            {
                self.observe_decoded(samples);
                let at = self.sync.reserve(samples);
                self.sync.voice[at * channels..(at + samples) * channels]
                    .copy_from_slice(&self.decoded[..samples * channels]);
                self.sync.mark(at, samples, Kind::Played);
                self.remember_real(next, samples);
                self.remember_tail();
                self.next = Some(next + i64::try_from(samples).expect("a frame fits i64"));
                self.mode = Mode::Normal;
                self.unvoiced = false;
                self.concealed_pulls = 0;
                self.expand_gain = 1.0;
                return;
            }
        }
        if self.mode == Mode::Lost
            && self.concealed_pulls >= CONCEALMENT_TO_NOISE_PULLS
            && (self.buffer.len() == PLAYOUT_PACKET_SLOTS || self.oldest_is_due(now))
        {
            self.next = Some(timestamp);
            self.decode_expected(now);
            return;
        }
        self.conceal(lost);
        self.next = Some(next + i64::try_from(lost).expect("a frame fits i64"));
        self.mode = Mode::Lost;
    }

    fn silence(&mut self) {
        let at = self.sync.reserve(PLAYOUT_FRAME_SAMPLES);
        self.sync.mark(at, PLAYOUT_FRAME_SAMPLES, Kind::Silent);
    }

    fn expand_stall(&mut self) {
        if self.unvoiced && self.expanded >= self.frame_samples {
            let expanded = self.expanded;
            self.comfort_noise(PLAYOUT_FRAME_SAMPLES);
            self.noise_generated += expanded;
            return;
        }
        self.conceal(PLAYOUT_FRAME_SAMPLES);
        self.expanded += PLAYOUT_FRAME_SAMPLES;
        self.mode = Mode::Expand;
    }

    fn conceal(&mut self, samples: usize) {
        self.ahead_of = None;
        let channels = self.channels;
        let mut done = 0;
        while done < samples {
            let block = (samples - done).min(PLAYOUT_FRAME_SAMPLES);
            self.concealed_pulls += 1;
            let start_gain = self.expand_gain;
            let end_gain = concealment_gain(self.concealed_pulls, start_gain);
            self.expand_gain = end_gain;
            let at = self.sync.reserve(block);
            if start_gain > 0.0 {
                let decoded = self.decoder.conceal(block, &mut self.decoded).unwrap_or(0);
                if decoded < block {
                    self.decoded[decoded * channels..block * channels].fill(0.0);
                }
                for index in 0..block {
                    let gain = start_gain + (end_gain - start_gain) * index as f32 / block as f32;
                    for channel in 0..channels {
                        self.sync.voice[(at + index) * channels + channel] =
                            self.decoded[index * channels + channel] * gain;
                    }
                }
                if end_gain == 0.0 {
                    self.decoder.reset();
                }
            }
            if end_gain < 1.0 {
                let noise = &mut self.sync.noise[at * channels..(at + block) * channels];
                self.background.render(noise, channels, 1.0);
                for (index, frame) in noise.chunks_exact_mut(channels).enumerate() {
                    let gain = start_gain + (end_gain - start_gain) * index as f32 / block as f32;
                    for sample in frame {
                        *sample *= 1.0 - gain;
                    }
                }
                self.pending_merge = true;
            }
            let kind = if (start_gain == 0.0 && end_gain == 0.0)
                || (self.tail_quiet && self.below_background(at, block))
            {
                Kind::ConcealedSilent
            } else {
                Kind::Concealed
            };
            self.sync.mark(at, block, kind);
            done += block;
        }
        self.remember_tail();
    }

    fn background_floor(&self) -> f32 {
        (self.background.mean_square() * COMFORT_NOISE_UPDATE_MARGIN).max(SILENT_EXPANSION_FLOOR)
    }

    fn below_background(&self, at: usize, frames: usize) -> bool {
        let voice = &self.sync.voice[at * self.channels..(at + frames) * self.channels];
        frame_mean_square(voice) <= self.background_floor()
    }

    fn observe_tail(&mut self, samples: usize, voice: Option<bool>) {
        self.tail_quiet = voice != Some(true)
            && frame_mean_square(&self.mono[..samples]) <= self.background_floor();
    }

    fn comfort_noise(&mut self, samples: usize) {
        let channels = self.channels;
        let at = self.sync.reserve(samples);
        let noise = &mut self.sync.noise[at * channels..(at + samples) * channels];
        self.background.render(noise, channels, 1.0);
        if self.mode != Mode::Noise {
            let merge = MERGE_SAMPLES.min(samples);
            for index in 0..merge {
                let weight = 1.0 - fade_in(index, merge);
                for channel in 0..channels {
                    self.sync.voice[(at + index) * channels + channel] =
                        self.last_voice[channel] * weight;
                }
            }
            self.noise_generated = 0;
        }
        self.sync.mark(at, samples, Kind::Noise);
        self.noise_generated += samples;
        self.mode = Mode::Noise;
        self.pending_merge = true;
        self.last_voice = [0.0; CHANNELS_MAX];
    }

    fn decode_expected(&mut self, now: Micros) {
        let next = self.next.expect("a decode follows a start");
        let Some(index) = self.buffer.find(next) else {
            self.expand_stall();
            return;
        };
        let previous = self.mode;
        let packet = self.buffer.get(index);
        let samples = packet.samples;
        if packet.is_dtx() {
            self.buffer.remove(index);
            self.ahead_of = None;
            if !self.dtx {
                self.decoder.reset();
            }
            self.dtx = true;
            self.comfort_noise(samples);
            self.noise_generated = 0;
            self.next = Some(next + i64::try_from(samples).expect("a frame fits i64"));
            return;
        }
        let expansion_gain = self.expand_gain;
        let shift = self.timeline_shift(next);
        let continuation = if previous == Mode::Expand {
            self.continue_expansion()
        } else {
            0
        };
        if !self.decode_into_sync(index) {
            self.conceal(samples);
            self.next = Some(next + i64::try_from(samples).expect("a frame fits i64"));
            self.mode = Mode::Lost;
            return;
        }
        if continuation > 0 {
            self.merge(continuation, expansion_gain, shift);
            return;
        }
        if previous == Mode::Normal && self.cooldown == 0 {
            self.time_stretch(now);
        }
    }

    fn continue_expansion(&mut self) -> usize {
        if self.expand_gain <= 0.0 {
            return 0;
        }
        let channels = self.channels;
        let Ok(samples) = self
            .decoder
            .conceal(MERGE_CONTINUATION_SAMPLES, &mut self.continuation)
        else {
            return 0;
        };
        if samples < MERGE_CONTINUATION_SAMPLES {
            return 0;
        }
        let gain = self.expand_gain;
        for (index, frame) in self.continuation[..samples * channels]
            .chunks_exact_mut(channels)
            .enumerate()
        {
            for sample in frame.iter_mut() {
                *sample *= gain;
            }
            self.continuation_mono[index] = frame.iter().sum::<f32>() / channels as f32;
        }
        samples
    }

    fn timeline_shift(&self, timestamp: i64) -> Option<i64> {
        if self.history.samples().is_empty() {
            return None;
        }
        let appended = i64::try_from(self.sync.appended - self.real_appended).ok()?;
        Some(appended - (timestamp - self.real_end))
    }

    fn remember_real(&mut self, timestamp: i64, samples: usize) {
        self.history.extend(&self.mono[..samples]);
        self.real_appended = self.sync.appended;
        self.real_end = timestamp + i64::try_from(samples).expect("a frame fits i64");
    }

    fn merge_lag(&self, continuation: usize, decoded: usize, shift: Option<i64>) -> usize {
        if let Some(lag) = shift.and_then(|shift| self.timeline_lag(decoded, shift)) {
            return lag;
        }
        merge_lag(
            &self.continuation_mono[..continuation],
            &self.mono[..decoded],
        )
        .0
    }

    fn timeline_lag(&self, decoded: usize, shift: i64) -> Option<usize> {
        let lag_max = i64::try_from(MERGE_LAG_MAX).expect("a lag fits i64");
        if shift < -lag_max {
            return self.history_match(decoded, usize::try_from(-shift - lag_max).ok()?);
        }
        if shift < 0 {
            self.history_match(decoded, MERGE_PERIOD_MIN)?;
            return usize::try_from(-shift).ok();
        }
        let lag = self.history_match(decoded, usize::try_from(shift).ok()?)?;
        Some(MERGE_LAG_MAX - lag)
    }

    fn history_match(&self, decoded: usize, nearest: usize) -> Option<usize> {
        let history = self.history.samples();
        let window = MERGE_CORRELATION_SAMPLES;
        let before = history.len().checked_sub(decoded)?;
        let from = before.checked_sub(window + nearest + MERGE_LAG_MAX)?;
        let (lag, correlation) = merge_lag(
            &history[from..from + MERGE_LAG_MAX + window],
            &history[before - window..before],
        );
        (correlation >= CORRELATION_GATE).then_some(lag)
    }

    fn merge(&mut self, continuation: usize, expansion_gain: f32, shift: Option<i64>) {
        let channels = self.channels;
        let decoded = self.frame_samples;
        assert!(self.sync.len() >= decoded);
        let lag = self.merge_lag(continuation, decoded, shift);
        let plan = merge_plan(lag, continuation, decoded);
        let at = self.sync.reserve(plan.lag) - decoded;
        self.real_appended += plan.lag as u64;
        let shifted = (at + plan.lag) * channels;
        self.sync
            .voice
            .copy_within(at * channels..(at + decoded) * channels, shifted);
        self.sync
            .noise
            .copy_within(at * channels..(at + decoded) * channels, shifted);
        self.sync.kind.copy_within(at..at + decoded, at + plan.lag);
        if plan.lag > 0 && expansion_gain < 1.0 {
            let noise = &mut self.sync.noise[at * channels..(at + plan.lag) * channels];
            self.background.render(noise, channels, 1.0);
            for sample in noise.iter_mut() {
                *sample *= 1.0 - expansion_gain;
            }
        } else {
            self.sync.noise[at * channels..(at + plan.lag) * channels].fill(0.0);
        }
        for index in 0..plan.len {
            let out = (at + index) * channels;
            match merge_source(plan, index) {
                MergeSource::Continuation(from) => {
                    self.sync.voice[out..out + channels].copy_from_slice(
                        &self.continuation[from * channels..(from + 1) * channels],
                    );
                }
                MergeSource::Blend {
                    continuation: from,
                    decoded: step,
                } => {
                    let weight = fade_in(step, plan.overlap);
                    for channel in 0..channels {
                        let expanded = self.continuation[from * channels + channel];
                        let played = self.sync.voice[out + channel];
                        self.sync.voice[out + channel] = expanded + (played - expanded) * weight;
                    }
                }
                MergeSource::Decoded(_) => {}
            }
        }
        let kind = if self.below_background(at, plan.lag) {
            Kind::ConcealedSilent
        } else {
            Kind::Concealed
        };
        self.sync.mark(at, plan.lag, kind);
        self.cooldown = STRETCH_COOLDOWN_PULLS;
        self.remember_tail();
    }

    pub(crate) fn decode_ahead(&mut self) -> bool {
        if self.ahead_of.is_some()
            || self.mode != Mode::Normal
            || self.dtx
            || self.sync.len() >= PLAYOUT_FRAME_SAMPLES
        {
            return false;
        }
        let Some(next) = self.next else {
            return false;
        };
        let Some(index) = self.buffer.find(next) else {
            return false;
        };
        let packet = self.buffer.get(index);
        if packet.is_dtx() {
            return false;
        }
        let len = packet.payload().len();
        let mut payload = [0u8; super::OPUS_PACKET_BYTES_MAX];
        payload[..len].copy_from_slice(packet.payload());
        match self.decoder.decode(&payload[..len], &mut self.ahead) {
            Ok(samples) if samples > 0 => {
                self.ahead_of = Some((next, samples));
                true
            }
            _ => false,
        }
    }

    fn decode_packet(&mut self, timestamp: i64, payload: &[u8]) -> Option<usize> {
        if let Some((ahead, samples)) = self.ahead_of.take()
            && ahead == timestamp
        {
            let len = samples * self.channels;
            self.decoded[..len].copy_from_slice(&self.ahead[..len]);
            return Some(samples);
        }
        self.decoder
            .decode(payload, &mut self.decoded)
            .ok()
            .filter(|samples| *samples > 0)
    }

    fn decode_into_sync(&mut self, index: usize) -> bool {
        let channels = self.channels;
        let packet = self.buffer.get(index);
        let timestamp = packet.timestamp;
        let voice = packet.voice;
        let len = packet.payload().len();
        let mut payload = [0u8; super::OPUS_PACKET_BYTES_MAX];
        payload[..len].copy_from_slice(packet.payload());
        self.buffer.remove(index);
        let Some(samples) = self.decode_packet(timestamp, &payload[..len]) else {
            return false;
        };
        self.mix_to_mono(samples);
        let comfort_noise_update = self.dtx
            && voice.map_or_else(
                || {
                    frame_mean_square(&self.mono[..samples])
                        <= self.background.mean_square() * COMFORT_NOISE_UPDATE_MARGIN
                },
                |voiced| !voiced,
            );
        if comfort_noise_update {
            self.background.adopt(&self.mono[..samples]);
        } else {
            self.observe_mono(samples);
        }
        self.observe_tail(samples, voice);
        let at = self.sync.reserve(samples);
        self.sync.voice[at * channels..(at + samples) * channels]
            .copy_from_slice(&self.decoded[..samples * channels]);
        if self.pending_merge {
            let merge = MERGE_SAMPLES.min(samples);
            let mut continuation = [0.0f32; MERGE_SAMPLES * CHANNELS_MAX];
            let gain = if self.live { 1.0 } else { 0.0 };
            self.background
                .render(&mut continuation[..merge * channels], channels, gain);
            for index in 0..merge {
                let weight = 1.0 - fade_in(index, merge);
                for channel in 0..channels {
                    self.sync.noise[(at + index) * channels + channel] =
                        continuation[index * channels + channel] * weight;
                }
            }
            self.pending_merge = false;
        }
        self.sync.mark(at, samples, Kind::Played);
        self.remember_real(timestamp, samples);
        self.remember_tail();
        self.next = Some(timestamp + i64::try_from(samples).expect("a frame fits i64"));
        self.frame_samples = samples;
        self.mode = Mode::Normal;
        self.dtx = comfort_noise_update;
        self.unvoiced = voice == Some(false);
        self.expanded = 0;
        self.concealed_pulls = 0;
        self.expand_gain = 1.0;
        true
    }

    fn observe_decoded(&mut self, samples: usize) {
        self.mix_to_mono(samples);
        self.observe_mono(samples);
        self.observe_tail(samples, None);
    }

    fn mix_to_mono(&mut self, samples: usize) {
        let channels = self.channels;
        for (index, frame) in self.decoded[..samples * channels]
            .chunks_exact(channels)
            .enumerate()
        {
            self.mono[index] = frame.iter().sum::<f32>() / channels as f32;
        }
    }

    fn observe_mono(&mut self, samples: usize) {
        let mono = &self.mono[..samples];
        self.background.observe(mono);
        if self.config.music {
            let mean_square = frame_mean_square(mono);
            if mean_square > self.background.mean_square() * 4.0 {
                self.music_level += (mean_square - self.music_level) * MUSIC_LEVEL_SMOOTHING;
            }
        }
    }

    fn remember_tail(&mut self) {
        if self.sync.len() == 0 {
            return;
        }
        let channels = self.channels;
        let last = self.sync.end - 1;
        for channel in 0..channels {
            self.last_voice[channel] = self.sync.voice[last * channels + channel]
                + self.sync.noise[last * channels + channel];
        }
    }

    fn decide(&self, now: Micros) -> Stretch {
        let delay_us = self.buffered_us(now);
        let low = i64::try_from(self.target().as_micros()).expect("a target fits i64");
        let high = low
            + i64::try_from(self.delay.max_relative_us()).unwrap_or(i64::MAX / 8)
            + i64::try_from(PACKET_MS * 1_000).expect("fits");
        if !self.config.music && delay_us >= 4 * high {
            return Stretch::Accelerate { fast: true };
        }
        if delay_us >= high {
            return Stretch::Accelerate { fast: false };
        }
        if delay_us < low {
            return Stretch::PreemptiveExpand;
        }
        Stretch::None
    }

    fn time_stretch(&mut self, now: Micros) {
        let decision = self.decide(now);
        if decision == Stretch::None {
            return;
        }
        if self.sync.len() < STRETCH_INPUT_MIN
            && let Some(next) = self.next
            && let Some(index) = self.buffer.find(next)
            && !self.buffer.get(index).is_dtx()
        {
            self.decode_into_sync(index);
        }
        let len = self.sync.len();
        if len < STRETCH_INPUT_MIN || len < SPLICE * 2 {
            return;
        }
        if decision == Stretch::PreemptiveExpand && len + SPLICE > SYNC_CAPACITY {
            return;
        }
        self.sync.compact();
        let channels = self.channels;
        for index in 0..len {
            let frame = &self.sync.voice[index * channels..(index + 1) * channels];
            self.mono[index] = frame.iter().sum::<f32>() / channels as f32;
        }
        let analysed = &self.mono[..STRETCH_INPUT_MIN];
        let period = pitch_period(analysed, self.background.mean_square());
        let gate = match decision {
            Stretch::Accelerate { fast: true } => CORRELATION_GATE_FAST,
            _ => CORRELATION_GATE,
        };
        let allowed = if self.config.music {
            let mean_square =
                analysed.iter().map(|sample| sample * sample).sum::<f32>() / analysed.len() as f32;
            mean_square.max(MEAN_SQUARE_FLOOR)
                <= self.music_level * 10f32.powf(-MUSIC_QUIET_DB / 10.0)
        } else {
            period.correlation > gate || !period.active
        };
        if !allowed {
            return;
        }
        let amount = match decision {
            Stretch::Accelerate { fast: true } => (SPLICE / period.lag) * period.lag,
            _ => period.lag,
        };
        match decision {
            Stretch::Accelerate { .. } => {
                if len < SPLICE + amount {
                    return;
                }
                let new_len = remove(&mut self.sync.voice, len, channels, amount);
                remove(&mut self.sync.noise, len, channels, amount);
                self.sync.kind.copy_within(SPLICE + amount..len, SPLICE);
                self.sync.end = new_len;
                self.meter
                    .accelerated(u32::try_from(amount).expect("a period fits u32"));
            }
            Stretch::PreemptiveExpand => {
                let new_len = insert(&mut self.sync.voice, len, channels, amount, SYNC_CAPACITY);
                insert(&mut self.sync.noise, len, channels, amount, SYNC_CAPACITY);
                self.sync.kind.copy_within(SPLICE..len, SPLICE + amount);
                self.sync.end = new_len;
                self.meter
                    .decelerated(u32::try_from(amount).expect("a period fits u32"));
            }
            Stretch::None => unreachable!(),
        }
        self.cooldown = STRETCH_COOLDOWN_PULLS;
        self.remember_tail();
    }
}

fn concealment_gain(pull: u32, previous: f32) -> f32 {
    if pull <= MUTE_SLOPE_FIRST_PULL {
        return previous;
    }
    if pull >= CONCEALMENT_TO_NOISE_PULLS {
        return 0.0;
    }
    if pull <= MUTE_SLOPE_STEEP_PULL {
        return (previous - MUTE_SLOPE_GENTLE).max(0.0);
    }
    let remaining = (CONCEALMENT_TO_NOISE_PULLS - pull + 1) as f32;
    (previous - previous / remaining).max(0.0)
}

pub(crate) fn rfc6464_level(mean_square: f32) -> u8 {
    if mean_square <= MEAN_SQUARE_FLOOR {
        return 127;
    }
    let dbov = -10.0 * mean_square.log10();
    dbov.round().clamp(0.0, 127.0) as u8
}

fn duration_samples(duration: Duration) -> usize {
    usize::try_from(duration.as_micros() * u128::from(PLAYOUT_SAMPLE_RATE_HZ) / 1_000_000)
        .expect("a delay fits usize")
}

fn frame_mean_square(mono: &[f32]) -> f32 {
    mono.iter().map(|sample| sample * sample).sum::<f32>() / mono.len().max(1) as f32
}
