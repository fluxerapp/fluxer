// SPDX-License-Identifier: AGPL-3.0-or-later

pub(crate) const BACKGROUND_LEVEL_MAX_DBFS: f32 = -50.0;
pub(crate) const BACKGROUND_RISE_DB_PER_SECOND: f32 = 1.5;
pub(crate) const LPC_ORDER: usize = 8;

const UPDATE_MARGIN: f32 = 2.0;
const LAG_WINDOW: f32 = 0.98;
const WHITE_NOISE_CORRECTION: f32 = 1.0001;
const MEAN_SQUARE_FLOOR: f32 = 1e-12;
const CHANNELS_MAX: usize = 2;
const UNIFORM_VARIANCE: f32 = 1.0 / 3.0;
const DEFAULT_TILT: f32 = -0.5;

#[derive(Debug, Clone)]
pub(crate) struct BackgroundNoise {
    mean_square: Option<f32>,
    rise_per_sample: f32,
    level_max: f32,
    lpc: [f32; LPC_ORDER],
    excitation_ratio: f32,
    history: [[f32; LPC_ORDER]; CHANNELS_MAX],
    seed: u32,
}

impl BackgroundNoise {
    pub(crate) fn new(sample_rate_hz: u32) -> Self {
        assert!(sample_rate_hz > 0);
        let rise_db_per_sample = BACKGROUND_RISE_DB_PER_SECOND / sample_rate_hz as f32;
        let mut lpc = [0.0; LPC_ORDER];
        lpc[0] = DEFAULT_TILT;
        Self {
            mean_square: None,
            rise_per_sample: 10f32.powf(rise_db_per_sample / 10.0),
            level_max: 10f32.powf(BACKGROUND_LEVEL_MAX_DBFS / 10.0),
            lpc,
            excitation_ratio: 1.0 - DEFAULT_TILT * DEFAULT_TILT,
            history: [[0.0; LPC_ORDER]; CHANNELS_MAX],
            seed: 0x9E37_79B9,
        }
    }

    pub(crate) fn mean_square(&self) -> f32 {
        self.mean_square.unwrap_or(0.0)
    }

    pub(crate) fn observe(&mut self, mono: &[f32]) {
        if mono.len() <= LPC_ORDER {
            return;
        }
        let energy = mono.iter().map(|sample| sample * sample).sum::<f32>() / mono.len() as f32;
        let frames = i32::try_from(mono.len()).expect("a frame fits i32");
        let previous = self.mean_square;
        let capped = energy.min(self.level_max);
        self.mean_square = Some(match previous {
            None => capped,
            Some(level) if capped <= level => capped,
            Some(level) => capped.min(level * self.rise_per_sample.powi(frames)),
        });
        let level = self.mean_square.expect("just set");
        if energy > MEAN_SQUARE_FLOOR && energy <= level * UPDATE_MARGIN {
            self.update_lpc(mono);
        }
    }

    pub(crate) fn adopt(&mut self, mono: &[f32]) {
        if mono.len() <= LPC_ORDER {
            return;
        }
        let energy = mono.iter().map(|sample| sample * sample).sum::<f32>() / mono.len() as f32;
        self.mean_square = Some(energy.min(self.level_max));
        if energy > MEAN_SQUARE_FLOOR {
            self.update_lpc(mono);
        }
    }

    fn update_lpc(&mut self, mono: &[f32]) {
        let mut r = [0.0f32; LPC_ORDER + 1];
        for (lag, value) in r.iter_mut().enumerate() {
            *value = mono[lag..]
                .iter()
                .zip(mono)
                .map(|(a, b)| a * b)
                .sum::<f32>();
        }
        if r[0] <= MEAN_SQUARE_FLOOR {
            return;
        }
        r[0] *= WHITE_NOISE_CORRECTION;
        let mut window = LAG_WINDOW;
        for value in r.iter_mut().skip(1) {
            *value *= window;
            window *= LAG_WINDOW;
        }
        let mut a = [0.0f32; LPC_ORDER];
        let mut error = r[0];
        for order in 0..LPC_ORDER {
            let mut acc = r[order + 1];
            for k in 0..order {
                acc += a[k] * r[order - k];
            }
            let reflection = -acc / error;
            if !reflection.is_finite() || reflection.abs() >= 1.0 {
                return;
            }
            let previous = a;
            a[order] = reflection;
            for k in 0..order {
                a[k] = previous[k] + reflection * previous[order - 1 - k];
            }
            error *= 1.0 - reflection * reflection;
        }
        self.lpc = a;
        self.excitation_ratio = (error / r[0]).clamp(1e-4, 1.0);
    }

    pub(crate) fn render(&mut self, out: &mut [f32], channels: usize, gain: f32) {
        assert!((1..=CHANNELS_MAX).contains(&channels));
        let excitation = (self.mean_square() * self.excitation_ratio / UNIFORM_VARIANCE).sqrt();
        for frame in out.chunks_exact_mut(channels) {
            for (channel, slot) in frame.iter_mut().enumerate() {
                let white = self.next_uniform() * excitation;
                let history = &mut self.history[channel];
                let mut value = white;
                for (coefficient, past) in self.lpc.iter().zip(history.iter()) {
                    value -= coefficient * past;
                }
                history.copy_within(0..LPC_ORDER - 1, 1);
                history[0] = value;
                *slot = value * gain;
            }
        }
    }

    fn next_uniform(&mut self) -> f32 {
        let mut x = self.seed;
        x ^= x << 13;
        x ^= x >> 17;
        x ^= x << 5;
        self.seed = x;
        (x as f32 / u32::MAX as f32) * 2.0 - 1.0
    }
}
