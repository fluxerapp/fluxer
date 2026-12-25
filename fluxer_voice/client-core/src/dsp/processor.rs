// SPDX-License-Identifier: AGPL-3.0-or-later

use sonora::config::{
    AdaptiveDigital, EchoCanceller, GainController2, HighPassFilter, TransparentModeType,
};
use sonora::{AudioProcessing, Config, StreamConfig};

use super::{DspError, FRAME_SAMPLES, MAX_CHANNELS, SAMPLE_RATE_HZ};

#[derive(Debug, Clone, Copy, PartialEq, Default)]
pub struct AecMetrics {
    pub echo_return_loss_db: Option<f32>,
    pub echo_return_loss_enhancement_db: Option<f32>,
    pub delay_ms: Option<i32>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ApmConfig {
    pub aec_enabled: bool,
    pub high_pass_enabled: bool,
    pub agc_enabled: bool,
}

impl Default for ApmConfig {
    fn default() -> Self {
        Self {
            aec_enabled: true,
            high_pass_enabled: true,
            agc_enabled: true,
        }
    }
}

impl ApmConfig {
    pub const OFF: Self = Self {
        aec_enabled: false,
        high_pass_enabled: false,
        agc_enabled: false,
    };

    fn any_enabled(self) -> bool {
        self.aec_enabled || self.high_pass_enabled || self.agc_enabled
    }
}

pub trait AudioProcessor: Send {
    fn process_capture_frame(
        &mut self,
        samples: &mut [f32],
        sample_rate_hz: u32,
        channels: u16,
    ) -> Result<(), DspError>;

    fn process_render_frame(
        &mut self,
        samples: &[f32],
        sample_rate_hz: u32,
        channels: u16,
    ) -> Result<(), DspError>;

    fn aec_metrics(&self) -> AecMetrics;
}

pub struct SonoraProcessor {
    apm: AudioProcessing,
    config: ApmConfig,
    channels: u16,
    capture_in: [[f32; FRAME_SAMPLES]; MAX_CHANNELS as usize],
    capture_out: [[f32; FRAME_SAMPLES]; MAX_CHANNELS as usize],
    render_out: [f32; FRAME_SAMPLES],
}

impl SonoraProcessor {
    pub fn new(config: ApmConfig, channels: u16) -> Result<Self, DspError> {
        if !(1..=MAX_CHANNELS).contains(&channels) {
            return Err(DspError::UnsupportedChannels { channels });
        }
        let apm = AudioProcessing::builder()
            .config(sonora_config(config))
            .capture_config(StreamConfig::new(SAMPLE_RATE_HZ, channels))
            .render_config(StreamConfig::new(SAMPLE_RATE_HZ, 1))
            .build();
        Ok(Self {
            apm,
            config,
            channels,
            capture_in: [[0.0; FRAME_SAMPLES]; MAX_CHANNELS as usize],
            capture_out: [[0.0; FRAME_SAMPLES]; MAX_CHANNELS as usize],
            render_out: [0.0; FRAME_SAMPLES],
        })
    }

    pub fn config(&self) -> ApmConfig {
        self.config
    }

    pub fn set_config(&mut self, config: ApmConfig) {
        if config == self.config {
            return;
        }
        self.config = config;
        self.apm.apply_config(sonora_config(config));
    }

    fn validate(
        &self,
        samples_len: usize,
        sample_rate_hz: u32,
        channels: u16,
        expected_channels: u16,
    ) -> Result<(), DspError> {
        if sample_rate_hz != SAMPLE_RATE_HZ {
            return Err(DspError::UnsupportedSampleRate {
                rate: sample_rate_hz,
            });
        }
        if channels != expected_channels {
            return Err(DspError::ChannelsMismatch {
                expected: expected_channels,
                observed: channels,
            });
        }
        let expected = FRAME_SAMPLES * usize::from(channels);
        if samples_len != expected {
            return Err(DspError::FrameLengthMismatch {
                expected,
                observed: samples_len,
            });
        }
        Ok(())
    }
}

impl AudioProcessor for SonoraProcessor {
    fn process_capture_frame(
        &mut self,
        samples: &mut [f32],
        sample_rate_hz: u32,
        channels: u16,
    ) -> Result<(), DspError> {
        self.validate(samples.len(), sample_rate_hz, channels, self.channels)?;
        if !self.config.any_enabled() {
            return Ok(());
        }
        let count = usize::from(channels);
        for (index, frame) in samples.chunks_exact(count).enumerate() {
            for (channel, value) in frame.iter().enumerate() {
                self.capture_in[channel][index] = *value;
            }
        }
        let [in_first, in_second] = &self.capture_in;
        let source: [&[f32]; MAX_CHANNELS as usize] = [in_first, in_second];
        let [out_first, out_second] = &mut self.capture_out;
        let mut destination: [&mut [f32]; MAX_CHANNELS as usize] = [out_first, out_second];
        self.apm
            .process_capture_f32(&source[..count], &mut destination[..count])
            .map_err(|_| DspError::ProcessingFailed)?;
        for (index, frame) in samples.chunks_exact_mut(count).enumerate() {
            for (channel, value) in frame.iter_mut().enumerate() {
                *value = self.capture_out[channel][index];
            }
        }
        Ok(())
    }

    fn process_render_frame(
        &mut self,
        samples: &[f32],
        sample_rate_hz: u32,
        channels: u16,
    ) -> Result<(), DspError> {
        self.validate(samples.len(), sample_rate_hz, channels, 1)?;
        if !self.config.aec_enabled {
            return Ok(());
        }
        self.apm
            .process_render_f32(&[samples], &mut [&mut self.render_out[..]])
            .map_err(|_| DspError::ProcessingFailed)
    }

    fn aec_metrics(&self) -> AecMetrics {
        if !self.config.aec_enabled {
            return AecMetrics::default();
        }
        let stats = self.apm.statistics();
        AecMetrics {
            echo_return_loss_db: stats.echo_return_loss.map(|value| value as f32),
            echo_return_loss_enhancement_db: stats
                .echo_return_loss_enhancement
                .map(|value| value as f32),
            delay_ms: stats.delay_ms,
        }
    }
}

fn sonora_config(config: ApmConfig) -> Config {
    Config {
        high_pass_filter: config.high_pass_enabled.then(HighPassFilter::default),
        echo_canceller: config.aec_enabled.then(|| EchoCanceller {
            transparent_mode: TransparentModeType::EarlyTransparency,
            ..EchoCanceller::default()
        }),
        gain_controller2: config.agc_enabled.then(|| GainController2 {
            adaptive_digital: Some(AdaptiveDigital::default()),
            limiter_ceiling: Some(0.891_250_9),
            ..GainController2::default()
        }),
        ..Config::default()
    }
}
