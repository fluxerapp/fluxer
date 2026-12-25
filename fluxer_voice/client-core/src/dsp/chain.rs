// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;

use super::noise::{DeepFilterLoad, LoadChange, NoiseStage, NsMode};
use super::processor::{AecMetrics, ApmConfig, AudioProcessor, SonoraProcessor};
use super::reference::{ReferenceRing, ReferenceSource};
use super::resample::{Layout, StreamFramer, validate_input};
use super::rnnoise::RnnoiseProcessor;
use super::vad::{VadThresholds, VoiceActivity};
use super::{DspError, FRAME_SAMPLES, MAX_CHANNELS, SAMPLE_RATE_HZ};

pub(crate) const OUTPUT_RING_FRAMES: usize = 16;
const METRICS_EVERY_FRAMES: u64 = 100;
const MAX_FRAME_SAMPLES: usize = FRAME_SAMPLES * MAX_CHANNELS as usize;

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct CaptureConfig {
    pub channels: u16,
    pub apm: ApmConfig,
    pub vad: VadThresholds,
}

impl Default for CaptureConfig {
    fn default() -> Self {
        Self {
            channels: 1,
            apm: ApmConfig::default(),
            vad: VadThresholds::default(),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct Frame10ms {
    samples: [f32; MAX_FRAME_SAMPLES],
    channels: u16,
    stamp: u64,
    speaking: bool,
    voice_probability: f32,
    reference: ReferenceSource,
}

impl Frame10ms {
    pub fn pcm(&self) -> &[f32] {
        &self.samples[..FRAME_SAMPLES * usize::from(self.channels)]
    }

    pub fn channels(&self) -> u16 {
        self.channels
    }

    pub fn stamp(&self) -> u64 {
        self.stamp
    }

    pub fn speaking(&self) -> bool {
        self.speaking
    }

    pub fn voice_probability(&self) -> f32 {
        self.voice_probability
    }

    pub fn reference(&self) -> ReferenceSource {
        self.reference
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub struct CaptureStats {
    pub frames: u64,
    pub aec: AecMetrics,
    pub reference: ReferenceSource,
    pub noise: NsMode,
    pub deep_filter_suspended: bool,
    pub speaking: bool,
    pub voice_probability: f32,
    pub dropped_reference_frames: u64,
    pub dropped_output_frames: u64,
    pub sanitized_samples: u64,
    pub silenced_frames: u64,
    pub noise_stage_errors: u64,
}

pub struct CaptureChain {
    input: Option<StreamFramer>,
    dsp: Dsp,
}

struct Dsp {
    channels: u16,
    echo: SonoraProcessor,
    gain: SonoraProcessor,
    rnnoise: RnnoiseProcessor,
    deep_filter: Option<Box<dyn NoiseStage>>,
    requested_noise: NsMode,
    load: DeepFilterLoad,
    references: ReferenceRing,
    vad: VoiceActivity,
    output: VecDeque<Frame10ms>,
    work: [f32; MAX_FRAME_SAMPLES],
    mono: [f32; FRAME_SAMPLES],
    stats: CaptureStats,
}

impl CaptureChain {
    pub fn new(config: CaptureConfig) -> Result<Self, DspError> {
        if !(1..=MAX_CHANNELS).contains(&config.channels) {
            return Err(DspError::UnsupportedChannels {
                channels: config.channels,
            });
        }
        if !config.vad.is_valid() {
            return Err(DspError::InvalidVadThresholds);
        }
        Ok(Self {
            input: None,
            dsp: Dsp {
                channels: config.channels,
                echo: SonoraProcessor::new(echo_config(config.apm), config.channels)?,
                gain: SonoraProcessor::new(gain_config(config.apm), config.channels)?,
                rnnoise: RnnoiseProcessor::new()?,
                deep_filter: None,
                requested_noise: NsMode::Off,
                load: DeepFilterLoad::default(),
                references: ReferenceRing::new(),
                vad: VoiceActivity::new(config.vad),
                output: VecDeque::with_capacity(OUTPUT_RING_FRAMES),
                work: [0.0; MAX_FRAME_SAMPLES],
                mono: [0.0; FRAME_SAMPLES],
                stats: CaptureStats::default(),
            },
        })
    }

    pub fn process(
        &mut self,
        pcm: &[f32],
        rate: u32,
        channels: u16,
        stamp: u64,
    ) -> Result<Option<Frame10ms>, DspError> {
        if channels != self.dsp.channels {
            return Err(DspError::ChannelsMismatch {
                expected: self.dsp.channels,
                observed: channels,
            });
        }
        validate_input(pcm.len(), rate, channels)?;
        let framer = match self.input.take() {
            Some(framer) if framer.rate() == rate => self.input.insert(framer),
            _ => self
                .input
                .insert(StreamFramer::new(Layout::Keep, rate, channels)?),
        };
        assert_eq!(framer.out_channels(), channels);
        let dsp = &mut self.dsp;
        framer.push(pcm, stamp, |frame, stamp| dsp.process_frame(frame, stamp))?;
        Ok(self.next_frame())
    }

    pub fn next_frame(&mut self) -> Option<Frame10ms> {
        self.dsp.output.pop_front()
    }

    pub fn prepare_reference(
        &mut self,
        source: ReferenceSource,
        rate: u32,
        channels: u16,
    ) -> Result<(), DspError> {
        self.dsp.references.prepare(source, rate, channels)
    }

    pub fn push_reference(
        &mut self,
        source: ReferenceSource,
        pcm: &[f32],
        rate: u32,
        channels: u16,
        stamp: u64,
    ) -> Result<(), DspError> {
        self.dsp.references.push(source, pcm, rate, channels, stamp)
    }

    pub fn set_apm_config(&mut self, config: ApmConfig) {
        self.dsp.echo.set_config(echo_config(config));
        self.dsp.gain.set_config(gain_config(config));
    }

    pub fn set_vad_thresholds(&mut self, thresholds: VadThresholds) -> Result<(), DspError> {
        if !thresholds.is_valid() {
            return Err(DspError::InvalidVadThresholds);
        }
        self.dsp.vad.set_thresholds(thresholds);
        Ok(())
    }

    pub fn set_noise_mode(&mut self, mode: NsMode) -> Result<(), DspError> {
        if mode != self.dsp.requested_noise {
            self.dsp.load.reset();
        }
        self.dsp.requested_noise = mode;
        self.dsp.resolve_noise()
    }

    pub fn set_noise_stage(&mut self, stage: Box<dyn NoiseStage>) -> Result<(), DspError> {
        self.dsp.deep_filter = Some(stage);
        self.dsp.resolve_noise()
    }

    pub fn take_noise_stage(&mut self) -> Option<Box<dyn NoiseStage>> {
        let stage = self.dsp.deep_filter.take();
        let _ = self.dsp.resolve_noise();
        stage
    }

    pub fn report_deep_filter_cost(&mut self, frames: u32, elapsed_us: u64) {
        if self.dsp.stats.noise != NsMode::DeepFilter {
            return;
        }
        if let Some(LoadChange::Suspended) = self.dsp.load.observe(frames, elapsed_us) {
            let _ = self.dsp.resolve_noise();
        }
    }

    pub fn suspend_deep_filter(&mut self) {
        if self.dsp.stats.noise != NsMode::DeepFilter {
            return;
        }
        if let Some(LoadChange::Suspended) = self.dsp.load.trip() {
            let _ = self.dsp.resolve_noise();
        }
    }

    pub fn noise_mode(&self) -> NsMode {
        self.dsp.stats.noise
    }

    pub fn stats(&self) -> CaptureStats {
        CaptureStats {
            dropped_reference_frames: self.dsp.references.dropped_frames(),
            ..self.dsp.stats
        }
    }
}

impl Dsp {
    fn resolve_noise(&mut self) -> Result<(), DspError> {
        let (effective, outcome) = match self.requested_noise {
            NsMode::Off => (NsMode::Off, Ok(())),
            _ if self.channels != 1 => (NsMode::Off, Err(DspError::NsUnavailableForStereo)),
            NsMode::Rnnoise => (NsMode::Rnnoise, Ok(())),
            NsMode::DeepFilter if self.deep_filter.is_none() => {
                (NsMode::Rnnoise, Err(DspError::DeepFilterStageMissing))
            }
            NsMode::DeepFilter if self.load.suspended() => (NsMode::Rnnoise, Ok(())),
            NsMode::DeepFilter => (NsMode::DeepFilter, Ok(())),
        };
        if effective != self.stats.noise {
            self.reset_noise_stage(effective);
        }
        self.stats.noise = effective;
        self.stats.deep_filter_suspended =
            self.requested_noise == NsMode::DeepFilter && self.load.suspended();
        outcome
    }

    fn reset_noise_stage(&mut self, mode: NsMode) {
        match mode {
            NsMode::Off => {}
            NsMode::Rnnoise => NoiseStage::reset(&mut self.rnnoise),
            NsMode::DeepFilter => {
                if let Some(stage) = self.deep_filter.as_mut() {
                    stage.reset();
                }
            }
        }
    }

    fn process_frame(&mut self, frame: &[f32], stamp: u64) -> Result<(), DspError> {
        let count = frame.len();
        assert_eq!(count, FRAME_SAMPLES * usize::from(self.channels));
        let mut sanitized = 0_u64;
        for (target, sample) in self.work.iter_mut().zip(frame.iter()) {
            let clean = if sample.is_finite() {
                sample.clamp(-1.0, 1.0)
            } else {
                0.0
            };
            if clean != *sample {
                sanitized += 1;
            }
            *target = clean;
        }
        self.stats.sanitized_samples += sanitized;

        if let Some(LoadChange::Resumed) = self.load.tick(1) {
            let _ = self.resolve_noise();
        }

        let echo = &mut self.echo;
        let reference = self.references.select_and_drain(stamp, |mono| {
            echo.process_render_frame(mono, SAMPLE_RATE_HZ, 1)
        })?;
        self.echo
            .process_capture_frame(&mut self.work[..count], SAMPLE_RATE_HZ, self.channels)?;

        if self.channels == 1 {
            self.mono.copy_from_slice(&self.work[..FRAME_SAMPLES]);
            self.suppress_noise();
        } else {
            for (target, pair) in self
                .mono
                .iter_mut()
                .zip(self.work[..count].as_chunks::<2>().0)
            {
                *target = pair[0];
            }
        }
        self.vad.analyze(&self.mono);

        self.gain
            .process_capture_frame(&mut self.work[..count], SAMPLE_RATE_HZ, self.channels)?;

        if self.work[..count].iter().any(|sample| !sample.is_finite()) {
            self.work[..count].fill(0.0);
            self.stats.silenced_frames += 1;
        }

        self.stats.frames += 1;
        if self.stats.frames.is_multiple_of(METRICS_EVERY_FRAMES) {
            self.stats.aec = self.echo.aec_metrics();
        }
        self.stats.reference = reference;
        self.stats.speaking = self.vad.speaking();
        self.stats.voice_probability = self.vad.probability();

        if self.output.len() == OUTPUT_RING_FRAMES {
            self.output.pop_front();
            self.stats.dropped_output_frames += 1;
        }
        let mut samples = [0.0; MAX_FRAME_SAMPLES];
        samples[..count].copy_from_slice(&self.work[..count]);
        self.output.push_back(Frame10ms {
            samples,
            channels: self.channels,
            stamp,
            speaking: self.stats.speaking,
            voice_probability: self.stats.voice_probability,
            reference,
        });
        Ok(())
    }

    fn suppress_noise(&mut self) {
        let outcome = match self.stats.noise {
            NsMode::Off => return,
            NsMode::Rnnoise => NoiseStage::process(&mut self.rnnoise, &mut self.mono),
            NsMode::DeepFilter => match self.deep_filter.as_mut() {
                Some(stage) => stage.process(&mut self.mono),
                None => return,
            },
        };
        match outcome {
            Ok(()) => self.work[..FRAME_SAMPLES].copy_from_slice(&self.mono),
            Err(_) => {
                self.mono.copy_from_slice(&self.work[..FRAME_SAMPLES]);
                self.stats.noise_stage_errors += 1;
                self.reset_noise_stage(self.stats.noise);
            }
        }
    }
}

fn echo_config(config: ApmConfig) -> ApmConfig {
    ApmConfig {
        agc_enabled: false,
        ..config
    }
}

fn gain_config(config: ApmConfig) -> ApmConfig {
    ApmConfig {
        aec_enabled: false,
        high_pass_enabled: false,
        agc_enabled: config.agc_enabled,
    }
}
