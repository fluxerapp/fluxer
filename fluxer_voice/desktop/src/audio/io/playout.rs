// SPDX-License-Identifier: AGPL-3.0-or-later

use std::panic::{AssertUnwindSafe, catch_unwind};
use std::sync::Arc;
use std::sync::atomic::{AtomicU8, AtomicU32, AtomicU64, Ordering};
use std::thread;
use std::time::Duration;

use crate::audio::mix::{
    AUDIO_OUTPUT_FRAMES, SOURCE_CHANNELS_MONO, SOURCE_CHANNELS_STEREO, SourceRing,
    SourceRingConsumer, SourceRingProducer,
};
use crate::rt::{
    AudioCallbackPriorityRequest, AudioCallbackPriorityStream, LazyRealtimePriorityGuard,
    PriorityAcquireOutcome, PriorityOutcomeProbe, PriorityPath,
};
use cpal::traits::StreamTrait;
use cpal::{Device, OutputCallbackInfo, SampleFormat, Stream, StreamConfig, SupportedStreamConfig};

use crate::audio::io::capture::CaptureDuckingStep;
use crate::audio::io::convert::{
    CHANNELS_MAX, ConvertError, DEVICE_CALLBACK_CHUNKS_MAX, DEVICE_CHUNK_SAMPLES_MAX,
    SAMPLE_RATE_HZ, i16_to_f32, validate_sample_rate,
};
use crate::audio::io::device_format::DeviceStreamFormat;
use crate::audio::io::enumerate::{DeviceDirection, DeviceError, pick_config, resolve_device};
use crate::audio::io::playout_pull::{PlayoutPull, RemotePlayout};
use crate::audio::io::render_identity::{
    RenderIdentity, RenderSessionSetup, VOICE_CHAT_IDENTITY, output_stream_identity,
};
use crate::audio::io::ring::RenderRefProducer;
use crate::audio::io::rt_callback::saturating_add_single_writer;

pub const LOCAL_PLAYOUT_PUSH_FRAMES_MAX: usize = AUDIO_OUTPUT_FRAMES;

const STREAM_BUILD_TIMEOUT: Duration = Duration::from_secs(2);
const PLAYOUT_MIX_CHANNELS: usize = 2;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PlayoutError {
    Device(DeviceError),
    UnsupportedSampleFormat,
    ChannelsOutOfRange { channels: u16 },
    Convert(ConvertError),
    Mix,
    StreamBuild,
    StreamPlay,
    StreamPause,
    CallbackHandoffTimedOut,
}

impl core::fmt::Display for PlayoutError {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            PlayoutError::Device(e) => write!(f, "playout device error: {e}"),
            PlayoutError::UnsupportedSampleFormat => write!(f, "unsupported playout sample format"),
            PlayoutError::ChannelsOutOfRange { channels } => {
                write!(f, "playout channel count {channels} out of range")
            }
            PlayoutError::Convert(e) => write!(f, "playout conversion error: {e}"),
            PlayoutError::Mix => write!(f, "playout local ring construction failed"),
            PlayoutError::StreamBuild => write!(f, "failed to build playout stream"),
            PlayoutError::StreamPlay => write!(f, "failed to start playout stream"),
            PlayoutError::StreamPause => write!(f, "failed to pause playout stream"),
            PlayoutError::CallbackHandoffTimedOut => {
                write!(f, "playout callback device handoff timed out")
            }
        }
    }
}

impl std::error::Error for PlayoutError {}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PlayoutDeviceReplacementError {
    Replacement(PlayoutError),
    Rollback {
        replacement: PlayoutError,
        rollback: PlayoutError,
    },
}

impl From<DeviceError> for PlayoutError {
    fn from(value: DeviceError) -> Self {
        PlayoutError::Device(value)
    }
}

const PLAYOUT_DEVICE_GENERATION_MAX: u64 = u64::MAX >> 1;
const PLAYOUT_DEVICE_AVAILABLE_BIT: u64 = 1;
const PLAYOUT_CALLBACK_ACTIVE_MAX: u32 = 8;
const PLAYOUT_CALLBACK_CLOSED_BIT: u32 = 1 << 31;
const PLAYOUT_CALLBACK_QUIESCE_WAIT_ATTEMPTS: usize = 200;
const PLAYOUT_CALLBACK_QUIESCE_POLL_INTERVAL: Duration = Duration::from_millis(5);
const PLAYOUT_DEVICE_IDLE: u8 = 0;
const PLAYOUT_DEVICE_STARTING: u8 = 1;
const PLAYOUT_DEVICE_ACTIVE: u8 = 2;
const PLAYOUT_DEVICE_LOST: u8 = 3;

const _: () = assert!(PLAYOUT_CALLBACK_ACTIVE_MAX > 0);
const _: () = assert!(PLAYOUT_CALLBACK_ACTIVE_MAX < PLAYOUT_CALLBACK_CLOSED_BIT);
const _: () = assert!(PLAYOUT_CALLBACK_QUIESCE_WAIT_ATTEMPTS > 0);

struct PlayoutCallbackGate {
    state: AtomicU32,
}

struct PlayoutCallbackGuard<'a> {
    gate: &'a PlayoutCallbackGate,
}

impl PlayoutCallbackGate {
    fn new() -> Arc<Self> {
        Arc::new(Self {
            state: AtomicU32::new(PLAYOUT_CALLBACK_CLOSED_BIT),
        })
    }

    fn enter(&self) -> Option<PlayoutCallbackGuard<'_>> {
        let previous = self.state.fetch_add(1, Ordering::AcqRel);
        let active = previous & !PLAYOUT_CALLBACK_CLOSED_BIT;
        if previous & PLAYOUT_CALLBACK_CLOSED_BIT != 0 {
            let removed = self.state.fetch_sub(1, Ordering::AcqRel);
            assert!(removed & !PLAYOUT_CALLBACK_CLOSED_BIT > 0);
            return None;
        }
        if active >= PLAYOUT_CALLBACK_ACTIVE_MAX {
            let removed = self.state.fetch_sub(1, Ordering::AcqRel);
            assert!(removed & !PLAYOUT_CALLBACK_CLOSED_BIT > 0);
            panic!("playout callback concurrency bound exceeded");
        }
        Some(PlayoutCallbackGuard { gate: self })
    }

    fn open(&self) {
        let previous = self
            .state
            .fetch_and(!PLAYOUT_CALLBACK_CLOSED_BIT, Ordering::AcqRel);
        if previous & PLAYOUT_CALLBACK_CLOSED_BIT == 0 {
            return;
        }
        let active = previous & !PLAYOUT_CALLBACK_CLOSED_BIT;
        assert!(active <= PLAYOUT_CALLBACK_ACTIVE_MAX);
    }

    fn close(&self) {
        self.state
            .fetch_or(PLAYOUT_CALLBACK_CLOSED_BIT, Ordering::AcqRel);
    }

    fn close_and_wait(&self) -> Result<(), PlayoutError> {
        self.close();
        for _ in 0..PLAYOUT_CALLBACK_QUIESCE_WAIT_ATTEMPTS {
            let state = self.state.load(Ordering::Acquire);
            if state & !PLAYOUT_CALLBACK_CLOSED_BIT == 0 {
                return Ok(());
            }
            thread::park_timeout(PLAYOUT_CALLBACK_QUIESCE_POLL_INTERVAL);
        }
        Err(PlayoutError::CallbackHandoffTimedOut)
    }
}

impl Drop for PlayoutCallbackGuard<'_> {
    fn drop(&mut self) {
        let previous = self.gate.state.fetch_sub(1, Ordering::AcqRel);
        assert!(previous & !PLAYOUT_CALLBACK_CLOSED_BIT > 0);
    }
}

struct PlayoutDeviceState {
    packed: AtomicU64,
}

pub(crate) struct PlayoutDeviceLifecycle {
    phase: AtomicU8,
    generation: u64,
    callback_gate: Arc<PlayoutCallbackGate>,
    device_state: Arc<PlayoutDeviceState>,
}

impl PlayoutDeviceState {
    fn new(generation: u64) -> Arc<Self> {
        assert!(generation > 0);
        assert!(generation <= PLAYOUT_DEVICE_GENERATION_MAX);
        Arc::new(Self {
            packed: AtomicU64::new(Self::pack(generation, false)),
        })
    }

    fn activate(&self, generation: u64) {
        assert!(generation > 0);
        assert!(generation <= PLAYOUT_DEVICE_GENERATION_MAX);
        let current = self.packed.load(Ordering::Acquire);
        let current_generation = current >> 1;
        assert!(current_generation > 0);
        assert!(current & PLAYOUT_DEVICE_AVAILABLE_BIT == 0);
        self.packed
            .store(Self::pack(generation, true), Ordering::Release);
    }

    fn mark_unavailable(&self, generation: u64) {
        let available = Self::pack(generation, true);
        let unavailable = Self::pack(generation, false);
        let _result = self.packed.compare_exchange(
            available,
            unavailable,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
    }

    fn is_available(&self, generation: u64) -> bool {
        self.packed.load(Ordering::Acquire) == Self::pack(generation, true)
    }

    fn pack(generation: u64, available: bool) -> u64 {
        assert!(generation > 0);
        assert!(generation <= PLAYOUT_DEVICE_GENERATION_MAX);
        (generation << 1) | u64::from(available)
    }
}

impl PlayoutDeviceLifecycle {
    fn new(
        generation: u64,
        callback_gate: Arc<PlayoutCallbackGate>,
        device_state: Arc<PlayoutDeviceState>,
    ) -> Arc<Self> {
        assert!(generation > 0);
        assert!(generation <= PLAYOUT_DEVICE_GENERATION_MAX);
        Arc::new(Self {
            phase: AtomicU8::new(PLAYOUT_DEVICE_IDLE),
            generation,
            callback_gate,
            device_state,
        })
    }

    fn begin_start(&self) -> Result<(), PlayoutError> {
        self.phase
            .compare_exchange(
                PLAYOUT_DEVICE_IDLE,
                PLAYOUT_DEVICE_STARTING,
                Ordering::AcqRel,
                Ordering::Acquire,
            )
            .map(|_| ())
            .map_err(|_| PlayoutError::StreamPlay)
    }

    fn finish_start(&self) -> Result<(), PlayoutError> {
        self.device_state.activate(self.generation);
        self.callback_gate.open();
        let result = self.phase.compare_exchange(
            PLAYOUT_DEVICE_STARTING,
            PLAYOUT_DEVICE_ACTIVE,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
        if result.is_ok() {
            return Ok(());
        }
        let observed = result.expect_err("failed playout activation reports its lifecycle phase");
        assert_eq!(observed, PLAYOUT_DEVICE_LOST);
        self.callback_gate.close();
        self.device_state.mark_unavailable(self.generation);
        Err(PlayoutError::StreamPlay)
    }

    fn finish_pause(&self) -> Result<(), PlayoutError> {
        let result = self.phase.compare_exchange(
            PLAYOUT_DEVICE_ACTIVE,
            PLAYOUT_DEVICE_IDLE,
            Ordering::AcqRel,
            Ordering::Acquire,
        );
        if result.is_ok() {
            return Ok(());
        }
        let observed = result.expect_err("failed playout pause reports its lifecycle phase");
        assert_eq!(observed, PLAYOUT_DEVICE_LOST);
        Err(PlayoutError::StreamPause)
    }

    pub(crate) fn mark_lost(&self) {
        let previous = self.phase.swap(PLAYOUT_DEVICE_LOST, Ordering::AcqRel);
        assert!(previous <= PLAYOUT_DEVICE_LOST);
        self.callback_gate.close();
        self.device_state.mark_unavailable(self.generation);
    }

    fn close_and_wait(&self) -> Result<(), PlayoutError> {
        self.callback_gate.close_and_wait()
    }

    fn is_active(&self) -> bool {
        self.phase.load(Ordering::Acquire) == PLAYOUT_DEVICE_ACTIVE
    }

    fn is_lost(&self) -> bool {
        self.phase.load(Ordering::Acquire) == PLAYOUT_DEVICE_LOST
    }
}

#[derive(Clone, Copy)]
pub(crate) struct OutputCallbackTiming {
    playback_delay_ns: i64,
}

impl OutputCallbackTiming {
    fn from_cpal(info: &OutputCallbackInfo) -> Option<Self> {
        let timestamp = info.timestamp();
        let callback_ns = u64::try_from(timestamp.callback.as_nanos()).ok()?;
        let playback_ns = u64::try_from(timestamp.playback.as_nanos()).ok()?;
        Self::from_device_timestamps(playback_ns, callback_ns)
    }

    pub(crate) fn from_device_timestamps(
        playback_timestamp_ns: u64,
        callback_timestamp_ns: u64,
    ) -> Option<Self> {
        let delay = i128::from(playback_timestamp_ns) - i128::from(callback_timestamp_ns);
        let playback_delay_ns = i64::try_from(delay).ok()?;
        Some(Self { playback_delay_ns })
    }
}

pub(crate) struct OutputCallback {
    pull: PlayoutPull,
    channels: u16,
    device_generation: u64,
    device_state: Arc<PlayoutDeviceState>,
    device_lifecycle: Arc<PlayoutDeviceLifecycle>,
    callbacks: Arc<AtomicU64>,
    callback_frames: Arc<AtomicU32>,
    callback_silenced_samples: Arc<AtomicU64>,
    output_latency_ns: Arc<AtomicU64>,
    rt_priority: LazyRealtimePriorityGuard,
}

impl OutputCallback {
    fn begin(&mut self, frames: usize, timing: Option<OutputCallbackTiming>) {
        self.rt_priority.ensure_acquired();
        saturating_add_single_writer(&self.callbacks, 1);
        self.callback_frames
            .store(frames.min(u32::MAX as usize) as u32, Ordering::Relaxed);
        if let Some(timing) = timing
            && let Ok(delay) = u64::try_from(timing.playback_delay_ns)
        {
            self.output_latency_ns.store(delay, Ordering::Relaxed);
        }
    }

    pub(crate) fn fill_i16(&mut self, out: &mut [i16], timing: Option<OutputCallbackTiming>) {
        let channels = usize::from(self.channels);
        if !self.device_generation_is_active() || !out.len().is_multiple_of(channels) {
            out.fill(0);
            return;
        }
        let frames = out.len() / channels;
        self.begin(frames, timing);
        let bounded_frames = frames.min(DEVICE_CHUNK_SAMPLES_MAX * DEVICE_CALLBACK_CHUNKS_MAX);
        let bounded_samples = bounded_frames * channels;
        for chunk in out[..bounded_samples].chunks_mut(DEVICE_CHUNK_SAMPLES_MAX * channels) {
            let chunk_frames = chunk.len() / channels;
            let stereo = self.pull.render(chunk_frames);
            write_interleaved_stereo_i16(stereo, self.channels, chunk);
        }
        self.record_callback_cap(frames - bounded_frames);
        out[bounded_samples..].fill(0);
    }

    pub(crate) fn fill_f32(&mut self, out: &mut [f32], timing: Option<OutputCallbackTiming>) {
        let channels = usize::from(self.channels);
        if !self.device_generation_is_active() || !out.len().is_multiple_of(channels) {
            out.fill(0.0);
            return;
        }
        let frames = out.len() / channels;
        self.begin(frames, timing);
        let bounded_frames = frames.min(DEVICE_CHUNK_SAMPLES_MAX * DEVICE_CALLBACK_CHUNKS_MAX);
        let bounded_samples = bounded_frames * channels;
        for chunk in out[..bounded_samples].chunks_mut(DEVICE_CHUNK_SAMPLES_MAX * channels) {
            let chunk_frames = chunk.len() / channels;
            let stereo = self.pull.render(chunk_frames);
            write_interleaved_stereo_f32(stereo, self.channels, chunk);
        }
        self.record_callback_cap(frames - bounded_frames);
        out[bounded_samples..].fill(0.0);
    }

    fn device_generation_is_active(&self) -> bool {
        self.device_lifecycle.is_active() && self.device_state.is_available(self.device_generation)
    }

    fn record_callback_cap(&self, silenced_frames: usize) {
        if silenced_frames == 0 {
            return;
        }
        let silenced = u64::try_from(silenced_frames * PLAYOUT_MIX_CHANNELS).unwrap_or(u64::MAX);
        saturating_add_single_writer(&self.callback_silenced_samples, silenced);
    }
}

fn downmix_pair(left: i16, right: i16) -> i16 {
    ((i32::from(left) + i32::from(right)) / 2) as i16
}

fn write_interleaved_stereo_i16(source: &[i16], channels: u16, out: &mut [i16]) {
    let count = channels as usize;
    assert!(count >= 1);
    assert!(out.len().is_multiple_of(count));
    assert!(source.len().is_multiple_of(PLAYOUT_MIX_CHANNELS));
    assert_eq!(source.len() / PLAYOUT_MIX_CHANNELS, out.len() / count);
    for (frame, source_frame) in out
        .chunks_exact_mut(count)
        .zip(source.as_chunks::<PLAYOUT_MIX_CHANNELS>().0)
    {
        let left = source_frame[0];
        let right = source_frame[1];
        if count == 1 {
            frame[0] = downmix_pair(left, right);
            continue;
        }
        frame[0] = left;
        frame[1] = right;
        frame[2..].fill(0);
    }
}

fn write_interleaved_stereo_f32(source: &[i16], channels: u16, out: &mut [f32]) {
    let count = channels as usize;
    assert!(count >= 1);
    assert!(out.len().is_multiple_of(count));
    assert!(source.len().is_multiple_of(PLAYOUT_MIX_CHANNELS));
    assert_eq!(source.len() / PLAYOUT_MIX_CHANNELS, out.len() / count);
    for (frame, source_frame) in out
        .chunks_exact_mut(count)
        .zip(source.as_chunks::<PLAYOUT_MIX_CHANNELS>().0)
    {
        let left = source_frame[0];
        let right = source_frame[1];
        if count == 1 {
            frame[0] = i16_to_f32(downmix_pair(left, right));
            continue;
        }
        frame[0] = i16_to_f32(left);
        frame[1] = i16_to_f32(right);
        frame[2..].fill(0.0);
    }
}

#[cfg(not(target_os = "macos"))]
type PlayoutTransport = Stream;

#[cfg(target_os = "macos")]
enum PlayoutTransport {
    CoreAudio(Stream),
    VoiceProcessing,
}

struct PlayoutCore {
    remote: Arc<RemotePlayout>,
    output_generation: u64,
    #[cfg(target_os = "macos")]
    pending_local_playout: Option<SourceRingConsumer>,
    render_ref_dropped_samples: Option<Arc<AtomicU64>>,
    local_playout: SourceRingProducer,
    device_state: Arc<PlayoutDeviceState>,
    callback_priority_request: AudioCallbackPriorityRequest,
    next_device_generation: u64,
    identity: RenderIdentity,
}

struct PlayoutDevice {
    transport: PlayoutTransport,
    generation: u64,
    lifecycle: Arc<PlayoutDeviceLifecycle>,
    callbacks: Arc<AtomicU64>,
    callback_frames: Arc<AtomicU32>,
    underrun_samples: Arc<AtomicU64>,
    callback_silenced_samples: Arc<AtomicU64>,
    output_latency_ns: Arc<AtomicU64>,
    device_format: DeviceStreamFormat,
    callback_priority_outcome: PriorityOutcomeProbe,
    session: RenderSessionSetup,
}

pub struct PlayoutStream {
    core: PlayoutCore,
    device: PlayoutDevice,
}

impl PlayoutDevice {
    fn play(&self) -> Result<(), PlayoutError> {
        self.lifecycle.begin_start()?;
        #[cfg(target_os = "macos")]
        let result = match &self.transport {
            PlayoutTransport::CoreAudio(stream) => {
                stream.play().map_err(|_| PlayoutError::StreamPlay)
            }
            PlayoutTransport::VoiceProcessing => Ok(()),
        };
        #[cfg(not(target_os = "macos"))]
        let result = self.transport.play().map_err(|_| PlayoutError::StreamPlay);
        if let Err(error) = result {
            self.lifecycle.mark_lost();
            return Err(error);
        }
        self.lifecycle.finish_start()
    }

    fn pause(&self) -> Result<(), PlayoutError> {
        self.quiesce()?;
        #[cfg(target_os = "macos")]
        let result = match &self.transport {
            PlayoutTransport::CoreAudio(stream) => {
                stream.pause().map_err(|_| PlayoutError::StreamPause)
            }
            PlayoutTransport::VoiceProcessing => {
                unreachable!("voice processing playout pauses through its coupled audio unit")
            }
        };
        #[cfg(not(target_os = "macos"))]
        let result = self
            .transport
            .pause()
            .map_err(|_| PlayoutError::StreamPause);
        if let Err(error) = result {
            self.lifecycle.mark_lost();
            return Err(error);
        }
        self.lifecycle.finish_pause()
    }

    fn quiesce(&self) -> Result<(), PlayoutError> {
        if let Err(error) = self.lifecycle.close_and_wait() {
            self.lifecycle.mark_lost();
            return Err(error);
        }
        self.lifecycle
            .device_state
            .mark_unavailable(self.generation);
        Ok(())
    }

    fn is_lost(&self) -> bool {
        self.lifecycle.is_lost()
    }

    #[cfg(target_os = "macos")]
    fn is_voice_processing(&self) -> bool {
        matches!(&self.transport, PlayoutTransport::VoiceProcessing)
    }
}

impl PlayoutCore {
    fn reserve_device_generation(&mut self) -> u64 {
        let generation = self.next_device_generation;
        assert!(generation > 0);
        assert!(generation < PLAYOUT_DEVICE_GENERATION_MAX);
        self.next_device_generation = generation
            .checked_add(1)
            .expect("playout device generation sequence exhausted");
        assert!(self.next_device_generation <= PLAYOUT_DEVICE_GENERATION_MAX);
        generation
    }
}

impl PlayoutStream {
    pub fn channels(&self) -> u16 {
        self.device.device_format.channels()
    }

    pub fn callbacks(&self) -> u64 {
        self.device.callbacks.load(Ordering::Relaxed)
    }

    pub fn callback_frames(&self) -> u32 {
        self.device.callback_frames.load(Ordering::Relaxed)
    }

    pub fn device_rate_hz(&self) -> u32 {
        self.device.device_format.rate_hz()
    }

    pub fn device_channels(&self) -> u16 {
        self.device.device_format.channels()
    }

    pub fn buffer_frames_min(&self) -> Option<u32> {
        self.device.device_format.buffer_frames_min()
    }

    pub fn buffer_frames_max(&self) -> Option<u32> {
        self.device.device_format.buffer_frames_max()
    }

    pub fn underrun_samples(&self) -> u64 {
        self.device
            .underrun_samples
            .load(Ordering::Relaxed)
            .saturating_add(
                self.device
                    .callback_silenced_samples
                    .load(Ordering::Relaxed),
            )
    }

    pub fn underrun_micros(&self) -> u64 {
        let rate = u64::from(self.device_rate_hz()).max(1);
        self.underrun_samples() * 1_000_000 / (rate * PLAYOUT_MIX_CHANNELS as u64)
    }

    pub fn output_latency(&self) -> Duration {
        Duration::from_nanos(self.device.output_latency_ns.load(Ordering::Relaxed))
    }

    pub fn render_ref_dropped_samples(&self) -> u64 {
        self.core
            .render_ref_dropped_samples
            .as_ref()
            .map_or(0, |dropped| dropped.load(Ordering::Relaxed))
    }

    pub fn callback_priority_outcome(&self) -> PriorityAcquireOutcome {
        self.device.callback_priority_outcome.snapshot()
    }

    pub fn callback_priority_path(&self) -> PriorityPath {
        self.device.callback_priority_outcome.path()
    }

    pub fn session_ducking(&self) -> CaptureDuckingStep {
        self.device.session.ducking
    }

    pub fn session_naming(&self) -> CaptureDuckingStep {
        self.device.session.naming
    }

    pub fn device_lost(&self) -> bool {
        self.device.is_lost()
    }

    pub(crate) fn device_adapter_lost(&self) -> bool {
        self.device.is_lost()
    }

    #[cfg(target_os = "macos")]
    pub(crate) fn device_lifecycle(&self) -> Arc<PlayoutDeviceLifecycle> {
        Arc::clone(&self.device.lifecycle)
    }

    pub fn push_local_playout(&mut self, channels: u8, samples: &[i16]) -> usize {
        assert!(channels >= SOURCE_CHANNELS_MONO);
        assert!(channels <= SOURCE_CHANNELS_STEREO);
        assert!(!samples.is_empty());
        let channel_count = usize::from(channels);
        assert!(samples.len().is_multiple_of(channel_count));
        assert!(samples.len() / channel_count <= LOCAL_PLAYOUT_PUSH_FRAMES_MAX);
        if channels == SOURCE_CHANNELS_MONO {
            let mut frames_written = 0;
            for sample in samples {
                let stereo_frame = [*sample, *sample];
                frames_written +=
                    usize::from(self.core.local_playout.try_push_exact(&stereo_frame));
            }
            return frames_written;
        }
        let written = self
            .core
            .local_playout
            .try_push_frame_aligned(samples, channel_count);
        assert!(written.is_multiple_of(channel_count));
        written / channel_count
    }

    pub fn local_playout_dropped_samples(&self) -> u64 {
        self.core.local_playout.dropped_total()
    }

    pub fn play(&self) -> Result<(), PlayoutError> {
        self.device.play()
    }

    #[cfg(target_os = "macos")]
    pub(crate) fn begin_voice_processing_start(&mut self) -> Result<(), PlayoutError> {
        assert!(self.device.is_voice_processing());
        if let Some(local_consumer) = self.core.pending_local_playout.take() {
            self.core.output_generation = self.core.remote.attach_output(local_consumer, None);
        }
        self.device.lifecycle.begin_start()
    }

    #[cfg(target_os = "macos")]
    pub(crate) fn activate_voice_processing(&self) -> Result<(), PlayoutError> {
        assert!(self.device.is_voice_processing());
        self.device.lifecycle.finish_start()
    }

    pub(crate) fn replace_device(
        &mut self,
        selected_id: Option<&str>,
    ) -> Result<(), PlayoutDeviceReplacementError> {
        #[cfg(target_os = "macos")]
        assert!(!self.device.is_voice_processing());
        let generation = self.core.reserve_device_generation();
        let replacement = self
            .build_replacement_device(selected_id, generation)
            .map_err(PlayoutDeviceReplacementError::Replacement)?;
        let resume_previous = self.device.lifecycle.is_active();
        if resume_previous {
            if let Err(error) = self.device.pause() {
                if error == PlayoutError::CallbackHandoffTimedOut {
                    return Err(PlayoutDeviceReplacementError::Replacement(error));
                }
                return Err(self.rollback_device_replacement(error, true));
            }
        } else if let Err(error) = self.device.quiesce() {
            return Err(PlayoutDeviceReplacementError::Replacement(error));
        }
        if let Err(error) = replacement.play() {
            return Err(self.rollback_device_replacement(error, resume_previous));
        }
        let previous = core::mem::replace(&mut self.device, replacement);
        drop(previous);
        Ok(())
    }

    fn rollback_device_replacement(
        &mut self,
        replacement_error: PlayoutError,
        resume_previous: bool,
    ) -> PlayoutDeviceReplacementError {
        if !resume_previous {
            return PlayoutDeviceReplacementError::Replacement(replacement_error);
        }
        match self.device.play() {
            Ok(()) => PlayoutDeviceReplacementError::Replacement(replacement_error),
            Err(rollback) => PlayoutDeviceReplacementError::Rollback {
                replacement: replacement_error,
                rollback,
            },
        }
    }

    fn build_replacement_device(
        &self,
        selected_id: Option<&str>,
        generation: u64,
    ) -> Result<PlayoutDevice, PlayoutError> {
        assert!(generation > self.device.generation);
        assert!(generation <= PLAYOUT_DEVICE_GENERATION_MAX);
        let device = resolve_device(DeviceDirection::Output, selected_id)?;
        let requested_channels = u16::from(SOURCE_CHANNELS_STEREO);
        let config = pick_config(&device, DeviceDirection::Output, requested_channels)?;
        let channels = config.channels();
        if !(1..=CHANNELS_MAX).contains(&channels) {
            return Err(PlayoutError::ChannelsOutOfRange { channels });
        }
        validate_sample_rate(config.sample_rate()).map_err(PlayoutError::Convert)?;
        let sample_format = config.sample_format();
        let device_format = DeviceStreamFormat::from_supported(&config);
        let adapter = prepare_output_adapter(PrepareOutputAdapterSetup {
            remote: Arc::clone(&self.core.remote),
            device_format,
            device_generation: generation,
            device_state: Arc::clone(&self.core.device_state),
            callback_priority_request: self.core.callback_priority_request.clone(),
        })?;
        let (stream, session) = build_stream(PlayoutStreamRequest {
            device: &device,
            config: config.config(),
            sample_format,
            callback: adapter.callback,
            device_lifecycle: Arc::clone(&adapter.device.lifecycle),
            device_state: Arc::clone(&self.core.device_state),
            device_generation: generation,
            callback_gate: adapter.callback_gate,
            identity: &self.core.identity,
        })?;
        Ok(adapter.device.into_device(cpal_transport(stream), session))
    }
}

impl Drop for PlayoutStream {
    fn drop(&mut self) {
        let _ = self.device.lifecycle.close_and_wait();
        self.core.remote.detach_output(self.core.output_generation);
    }
}

pub struct PlayoutBuilder {
    remote: Arc<RemotePlayout>,
    render_ref: Option<RenderRefProducer>,
    callback_priority_request: AudioCallbackPriorityRequest,
    identity: RenderIdentity,
}

#[cfg(target_os = "macos")]
pub(crate) struct VoiceProcessingPlayoutFormat {
    pub rate_hz: u32,
    pub buffer_frames_min: u32,
    pub buffer_frames_max: u32,
}

#[cfg(target_os = "macos")]
pub(crate) struct VoiceProcessingPlayout {
    pub stream: PlayoutStream,
    pub callback: OutputCallback,
}

struct PreparedPlayout {
    callback: OutputCallback,
    callback_gate: Arc<PlayoutCallbackGate>,
    local_consumer: SourceRingConsumer,
    render_ref: Option<RenderRefProducer>,
    stream: PlayoutStreamParts,
}

struct PlayoutStreamParts {
    core: PlayoutCore,
    device: DeviceParts,
}

struct DeviceParts {
    generation: u64,
    lifecycle: Arc<PlayoutDeviceLifecycle>,
    callbacks: Arc<AtomicU64>,
    callback_frames: Arc<AtomicU32>,
    underrun_samples: Arc<AtomicU64>,
    callback_silenced_samples: Arc<AtomicU64>,
    output_latency_ns: Arc<AtomicU64>,
    device_format: DeviceStreamFormat,
    callback_priority_outcome: PriorityOutcomeProbe,
}

impl DeviceParts {
    fn into_device(
        self,
        transport: PlayoutTransport,
        session: RenderSessionSetup,
    ) -> PlayoutDevice {
        PlayoutDevice {
            transport,
            generation: self.generation,
            lifecycle: self.lifecycle,
            callbacks: self.callbacks,
            callback_frames: self.callback_frames,
            underrun_samples: self.underrun_samples,
            callback_silenced_samples: self.callback_silenced_samples,
            output_latency_ns: self.output_latency_ns,
            device_format: self.device_format,
            callback_priority_outcome: self.callback_priority_outcome,
            session,
        }
    }
}

impl PlayoutStreamParts {
    fn assemble(self, transport: PlayoutTransport, session: RenderSessionSetup) -> PlayoutStream {
        PlayoutStream {
            core: self.core,
            device: self.device.into_device(transport, session),
        }
    }
}

impl PlayoutBuilder {
    pub fn new(remote: Arc<RemotePlayout>) -> Self {
        Self {
            remote,
            render_ref: None,
            callback_priority_request: AudioCallbackPriorityRequest::new(),
            identity: VOICE_CHAT_IDENTITY,
        }
    }

    pub fn with_identity(mut self, identity: RenderIdentity) -> Self {
        self.identity = identity;
        self
    }

    pub fn with_render_ref(mut self, render_ref: RenderRefProducer) -> Self {
        self.render_ref = Some(render_ref);
        self
    }

    pub(crate) fn with_callback_priority_request(
        mut self,
        request: AudioCallbackPriorityRequest,
    ) -> Self {
        self.callback_priority_request = request;
        self
    }

    pub fn open(
        self,
        device: &Device,
        config: SupportedStreamConfig,
    ) -> Result<PlayoutStream, PlayoutError> {
        let channels = config.channels();
        if !(1..=CHANNELS_MAX).contains(&channels) {
            return Err(PlayoutError::ChannelsOutOfRange { channels });
        }
        validate_sample_rate(config.sample_rate()).map_err(PlayoutError::Convert)?;
        let sample_format = config.sample_format();
        let device_format = DeviceStreamFormat::from_supported(&config);
        let stream_config: StreamConfig = config.config();
        let PreparedPlayout {
            callback,
            callback_gate,
            local_consumer,
            render_ref,
            stream: mut parts,
        } = self.prepare(device_format)?;
        let (stream, session) = build_stream(PlayoutStreamRequest {
            device,
            config: stream_config,
            sample_format,
            callback,
            device_lifecycle: Arc::clone(&parts.device.lifecycle),
            device_state: Arc::clone(&parts.core.device_state),
            device_generation: parts.device.generation,
            callback_gate,
            identity: &parts.core.identity,
        })?;
        parts.core.output_generation = parts.core.remote.attach_output(local_consumer, render_ref);
        Ok(parts.assemble(cpal_transport(stream), session))
    }

    #[cfg(target_os = "macos")]
    pub(crate) fn prepare_voice_processing(
        self,
        format: VoiceProcessingPlayoutFormat,
    ) -> Result<VoiceProcessingPlayout, PlayoutError> {
        validate_sample_rate(format.rate_hz).map_err(PlayoutError::Convert)?;
        assert!(format.buffer_frames_min > 0);
        assert!(format.buffer_frames_min <= format.buffer_frames_max);
        assert!(self.render_ref.is_none());
        let device_format = DeviceStreamFormat::new(
            format.rate_hz,
            1,
            Some(format.buffer_frames_min),
            Some(format.buffer_frames_max),
        );
        let PreparedPlayout {
            callback,
            local_consumer,
            mut stream,
            ..
        } = self.prepare(device_format)?;
        stream.core.pending_local_playout = Some(local_consumer);
        Ok(VoiceProcessingPlayout {
            stream: stream.assemble(
                PlayoutTransport::VoiceProcessing,
                RenderSessionSetup::NOT_APPLICABLE,
            ),
            callback,
        })
    }

    fn prepare(self, device_format: DeviceStreamFormat) -> Result<PreparedPlayout, PlayoutError> {
        let device_generation = 1;
        assert!((1..=CHANNELS_MAX).contains(&device_format.channels()));
        assert!(validate_sample_rate(device_format.rate_hz()).is_ok());
        let (local_playout, local_consumer) =
            SourceRing::create_default(SAMPLE_RATE_HZ).map_err(|_| PlayoutError::Mix)?;
        let render_ref_dropped_samples = self
            .render_ref
            .as_ref()
            .map(RenderRefProducer::dropped_handle);
        let device_state = PlayoutDeviceState::new(device_generation);
        let adapter = prepare_output_adapter(PrepareOutputAdapterSetup {
            remote: Arc::clone(&self.remote),
            device_format,
            device_generation,
            device_state: Arc::clone(&device_state),
            callback_priority_request: self.callback_priority_request.clone(),
        })?;
        Ok(PreparedPlayout {
            callback: adapter.callback,
            callback_gate: adapter.callback_gate,
            local_consumer,
            render_ref: self.render_ref,
            stream: PlayoutStreamParts {
                core: PlayoutCore {
                    remote: self.remote,
                    output_generation: 0,
                    #[cfg(target_os = "macos")]
                    pending_local_playout: None,
                    render_ref_dropped_samples,
                    local_playout,
                    device_state,
                    callback_priority_request: self.callback_priority_request,
                    next_device_generation: device_generation + 1,
                    identity: self.identity,
                },
                device: adapter.device,
            },
        })
    }
}

struct PreparedOutputAdapter {
    callback: OutputCallback,
    callback_gate: Arc<PlayoutCallbackGate>,
    device: DeviceParts,
}

struct PrepareOutputAdapterSetup {
    remote: Arc<RemotePlayout>,
    device_format: DeviceStreamFormat,
    device_generation: u64,
    device_state: Arc<PlayoutDeviceState>,
    callback_priority_request: AudioCallbackPriorityRequest,
}

fn prepare_output_adapter(
    setup: PrepareOutputAdapterSetup,
) -> Result<PreparedOutputAdapter, PlayoutError> {
    let channels = setup.device_format.channels();
    let target_rate_hz = setup.device_format.rate_hz();
    assert!((1..=CHANNELS_MAX).contains(&channels));
    assert!(validate_sample_rate(target_rate_hz).is_ok());
    let underrun_samples = Arc::new(AtomicU64::new(0));
    let pull = PlayoutPull::new(setup.remote, target_rate_hz, Arc::clone(&underrun_samples))
        .map_err(PlayoutError::Convert)?;
    let callbacks = Arc::new(AtomicU64::new(0));
    let callback_frames = Arc::new(AtomicU32::new(0));
    let callback_silenced_samples = Arc::new(AtomicU64::new(0));
    let output_latency_ns = Arc::new(AtomicU64::new(0));
    let priority_stream: AudioCallbackPriorityStream =
        setup.callback_priority_request.begin_stream();
    let callback_priority_outcome = priority_stream.outcome_probe();
    let callback_gate = PlayoutCallbackGate::new();
    let lifecycle = PlayoutDeviceLifecycle::new(
        setup.device_generation,
        Arc::clone(&callback_gate),
        Arc::clone(&setup.device_state),
    );
    let callback = OutputCallback {
        pull,
        channels,
        device_generation: setup.device_generation,
        device_state: setup.device_state,
        device_lifecycle: Arc::clone(&lifecycle),
        callbacks: Arc::clone(&callbacks),
        callback_frames: Arc::clone(&callback_frames),
        callback_silenced_samples: Arc::clone(&callback_silenced_samples),
        output_latency_ns: Arc::clone(&output_latency_ns),
        rt_priority: LazyRealtimePriorityGuard::for_audio_callback(priority_stream),
    };
    Ok(PreparedOutputAdapter {
        callback,
        callback_gate,
        device: DeviceParts {
            generation: setup.device_generation,
            lifecycle,
            callbacks,
            callback_frames,
            underrun_samples,
            callback_silenced_samples,
            output_latency_ns,
            device_format: setup.device_format,
            callback_priority_outcome,
        },
    })
}

fn cpal_transport(stream: Stream) -> PlayoutTransport {
    #[cfg(target_os = "macos")]
    {
        PlayoutTransport::CoreAudio(stream)
    }
    #[cfg(not(target_os = "macos"))]
    {
        stream
    }
}

struct PlayoutStreamRequest<'a> {
    device: &'a Device,
    identity: &'a RenderIdentity,
    config: StreamConfig,
    sample_format: SampleFormat,
    callback: OutputCallback,
    device_lifecycle: Arc<PlayoutDeviceLifecycle>,
    device_state: Arc<PlayoutDeviceState>,
    device_generation: u64,
    callback_gate: Arc<PlayoutCallbackGate>,
}

fn build_stream(
    request: PlayoutStreamRequest<'_>,
) -> Result<(Stream, RenderSessionSetup), PlayoutError> {
    let PlayoutStreamRequest {
        device,
        config,
        sample_format,
        mut callback,
        device_lifecycle,
        device_state,
        device_generation,
        callback_gate,
        identity,
    } = request;
    let identity = output_stream_identity(identity);
    let callback_device_lifecycle = Arc::clone(&device_lifecycle);
    let callback_device_state = Arc::clone(&device_state);
    let callback_data_gate = Arc::clone(&callback_gate);
    let err_cb = move |_err| {
        device_lifecycle.mark_lost();
    };
    match sample_format {
        SampleFormat::I16 => device.build_output_stream_with_identity(
            config,
            move |data: &mut [i16], info| {
                let Some(callback_guard) = callback_data_gate.enter() else {
                    data.fill(0);
                    return;
                };
                if !callback_device_lifecycle.is_active() {
                    data.fill(0);
                    return;
                }
                if !callback_device_state.is_available(device_generation) {
                    data.fill(0);
                    return;
                }
                if !data.len().is_multiple_of(usize::from(callback.channels)) {
                    callback_device_lifecycle.mark_lost();
                    data.fill(0);
                    return;
                }
                let timing = OutputCallbackTiming::from_cpal(info);
                let result = catch_unwind(AssertUnwindSafe(|| callback.fill_i16(data, timing)));
                if result.is_err() {
                    callback_device_lifecycle.mark_lost();
                    data.fill(0);
                }
                drop(callback_guard);
            },
            err_cb,
            Some(STREAM_BUILD_TIMEOUT),
            &identity,
        ),
        SampleFormat::F32 => device.build_output_stream_with_identity(
            config,
            move |data: &mut [f32], info| {
                let Some(callback_guard) = callback_data_gate.enter() else {
                    data.fill(0.0);
                    return;
                };
                if !callback_device_lifecycle.is_active() {
                    data.fill(0.0);
                    return;
                }
                if !callback_device_state.is_available(device_generation) {
                    data.fill(0.0);
                    return;
                }
                if !data.len().is_multiple_of(usize::from(callback.channels)) {
                    callback_device_lifecycle.mark_lost();
                    data.fill(0.0);
                    return;
                }
                let timing = OutputCallbackTiming::from_cpal(info);
                let result = catch_unwind(AssertUnwindSafe(|| callback.fill_f32(data, timing)));
                if result.is_err() {
                    callback_device_lifecycle.mark_lost();
                    data.fill(0.0);
                }
                drop(callback_guard);
            },
            err_cb,
            Some(STREAM_BUILD_TIMEOUT),
            &identity,
        ),
        _ => return Err(PlayoutError::UnsupportedSampleFormat),
    }
    .map(|(stream, setup)| (stream, RenderSessionSetup::from_output(setup)))
    .map_err(|_| PlayoutError::StreamBuild)
}

pub fn open_playout(
    selected_id: Option<&str>,
    builder: PlayoutBuilder,
) -> Result<PlayoutStream, PlayoutError> {
    let device = resolve_device(DeviceDirection::Output, selected_id)?;
    let requested_channels = u16::from(SOURCE_CHANNELS_STEREO);
    let config = pick_config(&device, DeviceDirection::Output, requested_channels)?;
    builder.open(&device, config)
}
