// SPDX-License-Identifier: AGPL-3.0-or-later

use sonora_agc2::vad_wrapper::VoiceActivityDetectorWrapper;

use super::{FRAME_SAMPLES, SAMPLE_RATE_HZ};

const PCM_SCALE: f32 = 32_768.0;
const SPEECH_ON_PROBABILITY: f32 = 0.6;
const SPEECH_OFF_PROBABILITY: f32 = 0.3;
const HANGOVER_FRAMES: u16 = 20;

const _: () = assert!(SPEECH_OFF_PROBABILITY < SPEECH_ON_PROBABILITY);

#[derive(Debug, Clone, Copy, PartialEq)]
pub struct VadThresholds {
    pub on: f32,
    pub off: f32,
}

impl VadThresholds {
    pub fn is_valid(self) -> bool {
        self.on.is_finite()
            && self.off.is_finite()
            && self.off >= 0.0
            && self.off < self.on
            && self.on <= 1.0
    }
}

impl Default for VadThresholds {
    fn default() -> Self {
        Self {
            on: SPEECH_ON_PROBABILITY,
            off: SPEECH_OFF_PROBABILITY,
        }
    }
}

pub(crate) struct VoiceActivity {
    detector: VoiceActivityDetectorWrapper,
    scaled: [f32; FRAME_SAMPLES],
    thresholds: VadThresholds,
    probability: f32,
    speaking: bool,
    quiet_frames: u16,
}

impl VoiceActivity {
    pub(crate) fn new(thresholds: VadThresholds) -> Self {
        assert!(thresholds.is_valid());
        Self {
            detector: VoiceActivityDetectorWrapper::new(
                sonora_simd::detect_backend(),
                SAMPLE_RATE_HZ as i32,
            ),
            scaled: [0.0; FRAME_SAMPLES],
            thresholds,
            probability: 0.0,
            speaking: false,
            quiet_frames: 0,
        }
    }

    pub(crate) fn set_thresholds(&mut self, thresholds: VadThresholds) {
        assert!(thresholds.is_valid());
        self.thresholds = thresholds;
    }

    pub(crate) fn analyze(&mut self, mono: &[f32; FRAME_SAMPLES]) {
        for (target, sample) in self.scaled.iter_mut().zip(mono.iter()) {
            *target = *sample * PCM_SCALE;
        }
        let probability = self.detector.analyze(&self.scaled);
        self.probability = if probability.is_finite() {
            probability.clamp(0.0, 1.0)
        } else {
            0.0
        };
        self.update_speaking();
    }

    fn update_speaking(&mut self) {
        if self.probability >= self.thresholds.on {
            self.speaking = true;
            self.quiet_frames = 0;
            return;
        }
        if !self.speaking {
            return;
        }
        if self.probability > self.thresholds.off {
            self.quiet_frames = 0;
            return;
        }
        self.quiet_frames += 1;
        if self.quiet_frames >= HANGOVER_FRAMES {
            self.speaking = false;
            self.quiet_frames = 0;
        }
    }

    pub(crate) fn probability(&self) -> f32 {
        self.probability
    }

    pub(crate) fn speaking(&self) -> bool {
        self.speaking
    }
}
