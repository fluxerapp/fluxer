// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, OnceLock};
use std::thread::{self, JoinHandle, Thread};
use std::time::Duration;

use arc_swap::ArcSwapOption;
use fluxer_voice_client_core::dsp::{
    ApmConfig, CaptureChain, CaptureStats, Frame10ms, NsMode, ReferenceSource, VadThresholds,
};

use super::ring::Ring;
use crate::audio::enhanced::{EnhancedStatus, NoiseControl};
use crate::audio::io::convert::FRAME_SAMPLES_20MS;
use crate::audio::io::echo_reference::{
    ECHO_REFERENCE_FRAMES_PER_CAPTURE, EchoReferenceFrame, EchoReferenceFrames,
};
use crate::audio::mix::SOURCE_CHANNELS_STEREO;
use crate::audio::reference::CaptureInput;

pub const CAPTURE_BLOCK_SAMPLES_MAX: usize = 3_840;
pub const DEVICE_FRAME_SAMPLES_MAX: usize = FRAME_SAMPLES_20MS * SOURCE_CHANNELS_STEREO as usize;
pub const CAPTURE_BLOCKS_QUEUED_MAX: usize = 8;
pub const DEVICE_FRAMES_QUEUED_MAX: usize = 8;
pub const CAPTURE_FRAMES_QUEUED_MAX: usize = 32;
pub const CAPTURE_CONTROLS_QUEUED_MAX: usize = 16;
pub const CAPTURE_IDLE_PARK: Duration = Duration::from_millis(100);

pub type FrameWaker = Arc<dyn Fn() + Send + Sync>;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum CaptureLane {
    Microphone,
    Reference(ReferenceSource),
}

#[derive(Clone, Copy)]
pub struct CaptureBlock {
    pub lane: CaptureLane,
    pub rate: u32,
    pub channels: u16,
    pub stamp: u64,
    len: usize,
    samples: [f32; CAPTURE_BLOCK_SAMPLES_MAX],
}

impl CaptureBlock {
    #[must_use]
    pub fn new(
        lane: CaptureLane,
        pcm: &[f32],
        rate: u32,
        channels: u16,
        stamp: u64,
    ) -> Option<Self> {
        if pcm.len() > CAPTURE_BLOCK_SAMPLES_MAX {
            return None;
        }
        let mut block = Self {
            lane,
            rate,
            channels,
            stamp,
            len: pcm.len(),
            samples: [0.0; CAPTURE_BLOCK_SAMPLES_MAX],
        };
        block.samples[..pcm.len()].copy_from_slice(pcm);
        Some(block)
    }

    #[must_use]
    pub fn pcm(&self) -> &[f32] {
        &self.samples[..self.len]
    }
}

#[derive(Clone, Copy)]
pub struct DeviceFrame {
    pub pts_us: u64,
    pub references: EchoReferenceFrames,
    channels: u16,
    samples: [i16; DEVICE_FRAME_SAMPLES_MAX],
}

impl DeviceFrame {
    #[must_use]
    pub const fn new() -> Self {
        Self {
            pts_us: 0,
            references: [EchoReferenceFrame::new(); ECHO_REFERENCE_FRAMES_PER_CAPTURE],
            channels: 1,
            samples: [0; DEVICE_FRAME_SAMPLES_MAX],
        }
    }

    #[must_use]
    pub fn channels(&self) -> u16 {
        self.channels
    }

    #[must_use]
    pub fn pcm(&self) -> &[i16] {
        &self.samples[..FRAME_SAMPLES_20MS * usize::from(self.channels)]
    }

    pub fn parts_mut(&mut self, channels: u16) -> (&mut [i16], &mut EchoReferenceFrames) {
        assert!((1..=u16::from(SOURCE_CHANNELS_STEREO)).contains(&channels));
        self.channels = channels;
        (
            &mut self.samples[..FRAME_SAMPLES_20MS * usize::from(channels)],
            &mut self.references,
        )
    }
}

impl Default for DeviceFrame {
    fn default() -> Self {
        Self::new()
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum CaptureControl {
    Apm(ApmConfig),
    Noise(NsMode),
    Vad(VadThresholds),
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct CapturedFrame {
    pub generation: i64,
    pub frame: Frame10ms,
}

pub struct CaptureShared {
    generation: i64,
    input: Ring<CaptureBlock>,
    devices: Ring<DeviceFrame>,
    control: Ring<CaptureControl>,
    output: Ring<CapturedFrame>,
    stats: Ring<CaptureStats>,
    enhanced: ArcSwapOption<EnhancedStatus>,
    errors: AtomicU64,
    stop: AtomicBool,
    worker: OnceLock<Thread>,
    frames_ready: Option<FrameWaker>,
}

impl CaptureShared {
    pub fn push_input(&self, block: CaptureBlock) -> bool {
        let accepted = self.input.push(block);
        self.wake_worker();
        accepted
    }

    pub fn push_device(&self, frame: &DeviceFrame) -> bool {
        let accepted = self.devices.push(*frame);
        self.wake_worker();
        accepted
    }

    pub fn push_pcm(
        &self,
        lane: CaptureLane,
        pcm: &[f32],
        rate: u32,
        channels: u16,
        stamp: u64,
    ) -> bool {
        let width = usize::from(channels.max(1));
        let chunk = CAPTURE_BLOCK_SAMPLES_MAX / width * width;
        let mut accepted = true;
        let mut position = stamp;
        for samples in pcm.chunks(chunk) {
            let Some(block) = CaptureBlock::new(lane, samples, rate, channels, position) else {
                return false;
            };
            accepted &= self.input.push(block);
            position += (samples.len() / width) as u64;
        }
        self.wake_worker();
        accepted
    }

    fn wake_worker(&self) {
        if let Some(worker) = self.worker.get() {
            worker.unpark();
        }
    }

    pub fn input_dropped(&self) -> u64 {
        self.input.dropped() + self.devices.dropped()
    }

    pub fn output_dropped(&self) -> u64 {
        self.output.dropped()
    }

    pub fn pending_frames(&self) -> usize {
        self.output.len()
    }

    pub fn errors(&self) -> u64 {
        self.errors.load(Ordering::Relaxed)
    }

    #[must_use]
    pub fn enhanced(&self) -> Option<Arc<EnhancedStatus>> {
        self.enhanced.load_full()
    }
}

pub struct CaptureThread {
    shared: Arc<CaptureShared>,
    join: Option<JoinHandle<()>>,
}

impl CaptureThread {
    pub fn spawn(
        generation: i64,
        chain: CaptureChain,
        noise: NoiseControl,
        frames_ready: Option<FrameWaker>,
    ) -> std::io::Result<Self> {
        let shared = Arc::new(CaptureShared {
            generation,
            input: Ring::new(CAPTURE_BLOCKS_QUEUED_MAX),
            devices: Ring::new(DEVICE_FRAMES_QUEUED_MAX),
            control: Ring::new(CAPTURE_CONTROLS_QUEUED_MAX),
            output: Ring::new(CAPTURE_FRAMES_QUEUED_MAX),
            stats: Ring::new(1),
            enhanced: ArcSwapOption::new(noise.enhanced().cloned()),
            errors: AtomicU64::new(0),
            stop: AtomicBool::new(false),
            worker: OnceLock::new(),
            frames_ready,
        });
        let worker = Arc::clone(&shared);
        let join = thread::Builder::new()
            .name("fluxer-voice-capture".to_owned())
            .spawn(move || run(&worker, chain, noise, &mut CaptureInput::new()))?;
        let _ = shared.worker.set(join.thread().clone());
        shared.wake_worker();
        Ok(Self {
            shared,
            join: Some(join),
        })
    }

    #[must_use]
    pub fn shared(&self) -> &Arc<CaptureShared> {
        &self.shared
    }

    pub fn control(&self, control: CaptureControl) -> bool {
        let accepted = self.shared.control.push(control);
        self.shared.wake_worker();
        accepted
    }

    pub fn take_frame(&self) -> Option<CapturedFrame> {
        self.shared.output.pop()
    }

    pub fn take_stats(&self) -> Option<CaptureStats> {
        self.shared.stats.pop()
    }

    pub fn stop(mut self) {
        self.halt();
    }

    fn halt(&mut self) {
        self.shared.stop.store(true, Ordering::Release);
        if let Some(join) = self.join.take() {
            join.thread().unpark();
            let _ = join.join();
        }
    }
}

impl Drop for CaptureThread {
    fn drop(&mut self) {
        self.halt();
    }
}

fn run(
    shared: &CaptureShared,
    mut chain: CaptureChain,
    mut noise: NoiseControl,
    capture_input: &mut CaptureInput,
) {
    while !shared.stop.load(Ordering::Acquire) {
        if !process_pending(shared, &mut chain, &mut noise, capture_input) {
            thread::park_timeout(CAPTURE_IDLE_PARK);
        }
    }
}

fn process_pending(
    shared: &CaptureShared,
    chain: &mut CaptureChain,
    noise: &mut NoiseControl,
    capture_input: &mut CaptureInput,
) -> bool {
    while let Some(control) = shared.control.pop() {
        let outcome = match control {
            CaptureControl::Apm(config) => {
                chain.set_apm_config(config);
                Ok(())
            }
            CaptureControl::Noise(mode) => {
                let outcome = noise.apply(chain, mode);
                shared.enhanced.store(noise.enhanced().cloned());
                outcome
            }
            CaptureControl::Vad(thresholds) => chain.set_vad_thresholds(thresholds),
        };
        if outcome.is_err() {
            shared.errors.fetch_add(1, Ordering::Relaxed);
        }
    }
    let mut worked = false;
    let mut produced = false;
    loop {
        let outcome = if let Some(block) = shared.input.pop() {
            match block.lane {
                CaptureLane::Microphone => chain
                    .process(block.pcm(), block.rate, block.channels, block.stamp)
                    .map(|first| produced |= emit_frames(shared, chain, first)),
                CaptureLane::Reference(source) => chain.push_reference(
                    source,
                    block.pcm(),
                    block.rate,
                    block.channels,
                    block.stamp,
                ),
            }
        } else if let Some(frame) = shared.devices.pop() {
            capture_input
                .process(
                    chain,
                    frame.pcm(),
                    frame.channels,
                    frame.pts_us,
                    &frame.references,
                )
                .map(|captured| {
                    for frame in captured.iter() {
                        push_frame(shared, *frame);
                        produced = true;
                    }
                    produced |= emit_frames(shared, chain, None);
                })
        } else {
            break;
        };
        worked = true;
        if outcome.is_err() {
            shared.errors.fetch_add(1, Ordering::Relaxed);
        }
    }
    if worked {
        shared.stats.replace(chain.stats());
    }
    if produced && let Some(frames_ready) = &shared.frames_ready {
        frames_ready();
    }
    worked
}

fn push_frame(shared: &CaptureShared, frame: Frame10ms) {
    shared.output.push(CapturedFrame {
        generation: shared.generation,
        frame,
    });
}

fn emit_frames(shared: &CaptureShared, chain: &mut CaptureChain, first: Option<Frame10ms>) -> bool {
    let mut produced = false;
    let mut next = first.or_else(|| chain.next_frame());
    while let Some(frame) = next {
        push_frame(shared, frame);
        produced = true;
        next = chain.next_frame();
    }
    produced
}
