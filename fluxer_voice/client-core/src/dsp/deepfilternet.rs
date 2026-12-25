// SPDX-License-Identifier: AGPL-3.0-or-later

use std::panic::{AssertUnwindSafe, catch_unwind};

use df::tract::{DfParams, DfTract, RuntimeParams};
use ndarray::Array2;

use super::{FRAME_SAMPLES, SAMPLE_RATE_HZ};

pub const DEEP_FILTER_ATTENUATION_LIMIT_DB: f32 = 30.0;
const STAGE_GATING_OFF: (f32, f32, f32) = (-100.0, 100.0, 100.0);

#[derive(Debug, Clone, PartialEq, Eq, thiserror::Error)]
#[non_exhaustive]
pub enum DeepFilterError {
    #[error("DeepFilterNet initialization failed: {0}")]
    ModelInitialization(String),
    #[error("DeepFilterNet frame size {actual} does not match {FRAME_SAMPLES}")]
    FrameSize { actual: usize },
    #[error("DeepFilterNet sample rate {actual} does not match {SAMPLE_RATE_HZ}")]
    SampleRate { actual: usize },
    #[error("DeepFilterNet frame buffer is not contiguous")]
    BufferLayout,
    #[error("DeepFilterNet inference failed")]
    Inference,
    #[error("DeepFilterNet returned a non-finite metric")]
    NonFiniteMetric,
    #[error("DeepFilterNet returned a non-finite sample")]
    NonFiniteOutput,
}

#[derive(Clone)]
pub struct DeepFilterModel {
    template: DfTract,
}

impl DeepFilterModel {
    pub fn from_archive(archive: &[u8]) -> Result<Self, DeepFilterError> {
        let params = catch_unwind(AssertUnwindSafe(|| DfParams::from_bytes(archive)))
            .map_err(|payload| DeepFilterError::ModelInitialization(panic_reason(&*payload)))?
            .map_err(|error| DeepFilterError::ModelInitialization(error.to_string()))?;
        Self::from_params(params)
    }

    #[cfg(feature = "deepfilternet-bundled")]
    pub fn bundled() -> Result<Self, DeepFilterError> {
        let params = catch_unwind(AssertUnwindSafe(DfParams::default))
            .map_err(|payload| DeepFilterError::ModelInitialization(panic_reason(&*payload)))?;
        Self::from_params(params)
    }

    fn from_params(params: DfParams) -> Result<Self, DeepFilterError> {
        let runtime = RuntimeParams::default_with_ch(1)
            .with_atten_lim(DEEP_FILTER_ATTENUATION_LIMIT_DB)
            .with_thresholds(STAGE_GATING_OFF.0, STAGE_GATING_OFF.1, STAGE_GATING_OFF.2);
        let template = catch_unwind(AssertUnwindSafe(|| DfTract::new(params, &runtime)))
            .map_err(|payload| DeepFilterError::ModelInitialization(panic_reason(&*payload)))?
            .map_err(|error| DeepFilterError::ModelInitialization(error.to_string()))?;
        if template.hop_size != FRAME_SAMPLES {
            return Err(DeepFilterError::FrameSize {
                actual: template.hop_size,
            });
        }
        if template.sr != SAMPLE_RATE_HZ as usize {
            return Err(DeepFilterError::SampleRate {
                actual: template.sr,
            });
        }
        Ok(Self { template })
    }

    #[must_use]
    pub fn lookahead_frames(&self) -> usize {
        self.template.lookahead
    }
}

pub struct DeepFilterProcessor {
    template: DfTract,
    model: DfTract,
    noisy: Array2<f32>,
    output: Array2<f32>,
}

impl DeepFilterProcessor {
    #[must_use]
    pub fn new(model: &DeepFilterModel) -> Self {
        Self {
            template: model.template.clone(),
            model: model.template.clone(),
            noisy: Array2::zeros((1, FRAME_SAMPLES)),
            output: Array2::zeros((1, FRAME_SAMPLES)),
        }
    }

    pub fn clear(&mut self) {
        self.model = self.template.clone();
        self.noisy.fill(0.0);
        self.output.fill(0.0);
    }

    pub fn denoise(&mut self, frame: &mut [f32; FRAME_SAMPLES]) -> Result<(), DeepFilterError> {
        self.noisy
            .as_slice_mut()
            .ok_or(DeepFilterError::BufferLayout)?
            .copy_from_slice(frame);
        let lsnr = self
            .model
            .process(self.noisy.view(), self.output.view_mut())
            .map_err(|_| DeepFilterError::Inference)?;
        if !lsnr.is_finite() {
            return Err(DeepFilterError::NonFiniteMetric);
        }
        let output = self
            .output
            .as_slice()
            .ok_or(DeepFilterError::BufferLayout)?;
        if output.iter().any(|sample| !sample.is_finite()) {
            return Err(DeepFilterError::NonFiniteOutput);
        }
        for (sample, value) in frame.iter_mut().zip(output.iter()) {
            *sample = value.clamp(-1.0, 1.0);
        }
        Ok(())
    }
}

fn panic_reason(payload: &(dyn std::any::Any + Send)) -> String {
    if let Some(reason) = payload.downcast_ref::<&str>() {
        return (*reason).to_owned();
    }
    if let Some(reason) = payload.downcast_ref::<String>() {
        return reason.clone();
    }
    "model load panicked".to_owned()
}
