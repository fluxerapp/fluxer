// SPDX-License-Identifier: AGPL-3.0-or-later

use biquad::{Biquad, Coefficients, DirectForm2Transposed, Hertz, Q_BUTTERWORTH_F32, Type};
use nnnoiseless::DenoiseState;

use super::noise::{NoiseStage, NoiseStageError};
use super::{DspError, FRAME_SAMPLES, SAMPLE_RATE_HZ};

const VOICE_RUMBLE_CUTOFF_HZ: f32 = 60.0;
const PCM_SCALE: f32 = 32_768.0;
const PREFILTER_SAMPLE_MAX: f32 = 32_767.0;

const _: () = assert!(FRAME_SAMPLES == DenoiseState::FRAME_SIZE);

struct HighPass {
    filter: DirectForm2Transposed<f32>,
}

impl HighPass {
    fn voice_rumble_filter() -> Result<Self, NoiseStageError> {
        let fs = Hertz::<f32>::from_hz(SAMPLE_RATE_HZ as f32)
            .map_err(|_| NoiseStageError::HighPassInitialization)?;
        let f0 = Hertz::<f32>::from_hz(VOICE_RUMBLE_CUTOFF_HZ)
            .map_err(|_| NoiseStageError::HighPassInitialization)?;
        let coefficients =
            Coefficients::<f32>::from_params(Type::HighPass, fs, f0, Q_BUTTERWORTH_F32)
                .map_err(|_| NoiseStageError::HighPassInitialization)?;
        Ok(Self {
            filter: DirectForm2Transposed::<f32>::new(coefficients),
        })
    }

    fn reset(&mut self) {
        self.filter.reset_state();
    }

    fn process(&mut self, frame: &mut [f32; FRAME_SAMPLES]) -> Result<(), NoiseStageError> {
        for sample in frame.iter_mut() {
            let filtered = self.filter.run(*sample);
            if !filtered.is_finite() {
                return Err(NoiseStageError::NonFiniteOutput);
            }
            *sample = filtered.clamp(-PREFILTER_SAMPLE_MAX, PREFILTER_SAMPLE_MAX);
        }
        Ok(())
    }
}

pub struct RnnoiseProcessor {
    denoiser: Box<DenoiseState<'static>>,
    high_pass: HighPass,
    input: [f32; FRAME_SAMPLES],
}

impl RnnoiseProcessor {
    pub fn new() -> Result<Self, DspError> {
        Ok(Self {
            denoiser: DenoiseState::new(),
            high_pass: HighPass::voice_rumble_filter()?,
            input: [0.0; FRAME_SAMPLES],
        })
    }
}

impl NoiseStage for RnnoiseProcessor {
    fn process(&mut self, frame: &mut [f32; FRAME_SAMPLES]) -> Result<(), NoiseStageError> {
        for (target, sample) in self.input.iter_mut().zip(frame.iter()) {
            *target = sample * PCM_SCALE;
        }
        self.high_pass.process(&mut self.input)?;
        let voice_probability = self.denoiser.process_frame(frame, &self.input);
        if !voice_probability.is_finite() {
            return Err(NoiseStageError::NonFiniteVad);
        }
        for sample in frame.iter_mut() {
            if !sample.is_finite() {
                return Err(NoiseStageError::NonFiniteOutput);
            }
            *sample = sample.clamp(-PCM_SCALE, PREFILTER_SAMPLE_MAX) / PCM_SCALE;
        }
        Ok(())
    }

    fn reset(&mut self) {
        self.denoiser.reset();
        self.high_pass.reset();
        self.input = [0.0; FRAME_SAMPLES];
    }
}
