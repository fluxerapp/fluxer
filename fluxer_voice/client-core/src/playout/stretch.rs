// SPDX-License-Identifier: AGPL-3.0-or-later

use super::merge::{MERGE_CORRELATION_SAMPLES, MERGE_LAG_MAX};

pub(crate) const DECIMATION: usize = 12;
pub(crate) const LAG_MIN: usize = 10;
pub(crate) const LAG_MAX: usize = 60;
pub(crate) const CORRELATION_LEN: usize = 50;
pub(crate) const SPLICE: usize = 720;
pub(crate) const STRETCH_INPUT_MIN: usize = 2 * SPLICE;
pub(crate) const CORRELATION_GATE: f32 = 0.9;
pub(crate) const CORRELATION_GATE_FAST: f32 = 0.5;

const DECIMATED_LEN: usize = LAG_MAX + CORRELATION_LEN;
const ACTIVE_SPEECH_RATIO: f32 = 4.0;
const REFINE_RADIUS: usize = DECIMATION;

const _: () = assert!(DECIMATED_LEN * DECIMATION <= STRETCH_INPUT_MIN);
const _: () = assert!(LAG_MAX * DECIMATION == SPLICE);
const _: () = assert!(MERGE_LAG_MAX.is_multiple_of(DECIMATION));
const _: () = assert!(MERGE_CORRELATION_SAMPLES.is_multiple_of(DECIMATION));

const MERGE_DECIMATED_LAGS: usize = MERGE_LAG_MAX / DECIMATION;
const MERGE_DECIMATED_WINDOW: usize = MERGE_CORRELATION_SAMPLES / DECIMATION;

#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct Period {
    pub(crate) lag: usize,
    pub(crate) correlation: f32,
    pub(crate) active: bool,
}

pub(crate) fn pitch_period(mono: &[f32], background_mean_square: f32) -> Period {
    assert!(mono.len() >= STRETCH_INPUT_MIN);
    let mut decimated = [0.0f32; DECIMATED_LEN];
    for (index, value) in decimated.iter_mut().enumerate() {
        let start = index * DECIMATION;
        *value = mono[start..start + DECIMATION].iter().sum::<f32>() / DECIMATION as f32;
    }
    let tail = &decimated[LAG_MAX..];
    let mut best = (f32::MIN, LAG_MIN);
    for lag in LAG_MIN..=LAG_MAX {
        let lagged = &decimated[LAG_MAX - lag..LAG_MAX - lag + CORRELATION_LEN];
        let mut cross = 0.0f32;
        let mut energy = 0.0f32;
        for (a, b) in tail.iter().zip(lagged) {
            cross += a * b;
            energy += b * b;
        }
        let score = if energy > 0.0 {
            cross / energy.sqrt()
        } else {
            0.0
        };
        if score > best.0 {
            best = (score, lag);
        }
    }
    let coarse = best.1 * DECIMATION;
    let low = coarse
        .saturating_sub(REFINE_RADIUS)
        .max(LAG_MIN * DECIMATION);
    let high = (coarse + REFINE_RADIUS).min(SPLICE);
    let mut refined = (f32::MIN, coarse, 0.0f32, 0.0f32);
    for lag in low..=high {
        let (correlation, energy_a, energy_b) = normalized(mono, lag);
        if correlation > refined.0 {
            refined = (correlation, lag, energy_a, energy_b);
        }
    }
    let (correlation, lag, energy_a, energy_b) = refined;
    let mean_square = (energy_a + energy_b) / (2 * lag) as f32;
    Period {
        lag,
        correlation: correlation.clamp(0.0, 1.0),
        active: mean_square > ACTIVE_SPEECH_RATIO * background_mean_square,
    }
}

fn normalized(mono: &[f32], lag: usize) -> (f32, f32, f32) {
    let first = &mono[SPLICE - lag..SPLICE];
    let second = &mono[SPLICE..SPLICE + lag];
    let mut cross = 0.0f32;
    let mut energy_a = 0.0f32;
    let mut energy_b = 0.0f32;
    for (a, b) in first.iter().zip(second) {
        cross += a * b;
        energy_a += a * a;
        energy_b += b * b;
    }
    let denominator = (energy_a * energy_b).sqrt();
    let correlation = if denominator > 0.0 {
        cross / denominator
    } else {
        0.0
    };
    (correlation, energy_a, energy_b)
}

fn decimate(samples: &[f32], out: &mut [f32]) {
    for (index, value) in out.iter_mut().enumerate() {
        let start = index * DECIMATION;
        *value = samples[start..start + DECIMATION].iter().sum::<f32>() / DECIMATION as f32;
    }
}

pub(crate) fn merge_lag(continuation: &[f32], decoded: &[f32]) -> (usize, f32) {
    let window = decoded.len().min(MERGE_CORRELATION_SAMPLES);
    assert!(continuation.len() >= MERGE_LAG_MAX + window);
    let coarse_window = window / DECIMATION;
    if coarse_window == 0 {
        return (0, 0.0);
    }
    let mut decimated_continuation = [0.0f32; MERGE_DECIMATED_LAGS + MERGE_DECIMATED_WINDOW];
    let mut decimated_decoded = [0.0f32; MERGE_DECIMATED_WINDOW];
    decimate(
        continuation,
        &mut decimated_continuation[..MERGE_DECIMATED_LAGS + coarse_window],
    );
    decimate(decoded, &mut decimated_decoded[..coarse_window]);
    let mut coarse = (f32::MIN, 0usize);
    for lag in 0..=MERGE_DECIMATED_LAGS {
        let lagged = &decimated_continuation[lag..lag + coarse_window];
        let mut cross = 0.0f32;
        let mut energy = 0.0f32;
        for (a, b) in decimated_decoded[..coarse_window].iter().zip(lagged) {
            cross += a * b;
            energy += b * b;
        }
        let score = if energy > 0.0 {
            cross / energy.sqrt()
        } else {
            0.0
        };
        if score > coarse.0 {
            coarse = (score, lag);
        }
    }
    let centre = coarse.1 * DECIMATION;
    let low = centre.saturating_sub(REFINE_RADIUS);
    let high = (centre + REFINE_RADIUS).min(MERGE_LAG_MAX);
    let mut refined = (f32::MIN, centre);
    for lag in low..=high {
        let lagged = &continuation[lag..lag + window];
        let mut cross = 0.0f32;
        let mut energy_a = 0.0f32;
        let mut energy_b = 0.0f32;
        for (a, b) in decoded[..window].iter().zip(lagged) {
            cross += a * b;
            energy_a += a * a;
            energy_b += b * b;
        }
        let denominator = (energy_a * energy_b).sqrt();
        let correlation = if denominator > 0.0 {
            cross / denominator
        } else {
            0.0
        };
        if correlation > refined.0 {
            refined = (correlation, lag);
        }
    }
    (refined.1, refined.0.clamp(0.0, 1.0))
}

pub(crate) fn fade_in(index: usize, len: usize) -> f32 {
    let phase = (index as f32 + 0.5) / len as f32;
    0.5 - 0.5 * (core::f32::consts::PI * phase).cos()
}

pub(crate) fn remove(samples: &mut [f32], len: usize, channels: usize, removed: usize) -> usize {
    assert!(removed > 0 && removed <= SPLICE);
    assert!(len >= SPLICE + removed);
    let start = SPLICE - removed;
    for index in 0..removed {
        let weight = fade_in(index, removed);
        for channel in 0..channels {
            let from = samples[(start + index) * channels + channel];
            let to = samples[(SPLICE + index) * channels + channel];
            samples[(start + index) * channels + channel] = from + (to - from) * weight;
        }
    }
    samples.copy_within(
        (SPLICE + removed) * channels..len * channels,
        SPLICE * channels,
    );
    len - removed
}

pub(crate) fn insert(
    samples: &mut [f32],
    len: usize,
    channels: usize,
    inserted: usize,
    capacity: usize,
) -> usize {
    assert!(inserted > 0 && inserted <= SPLICE);
    assert!(len >= SPLICE + inserted);
    assert!(len + inserted <= capacity);
    samples.copy_within(
        SPLICE * channels..len * channels,
        (SPLICE + inserted) * channels,
    );
    for index in 0..inserted {
        let weight = fade_in(index, inserted);
        for channel in 0..channels {
            let from = samples[(SPLICE + inserted + index) * channels + channel];
            let to = samples[(SPLICE - inserted + index) * channels + channel];
            samples[(SPLICE + index) * channels + channel] = from + (to - from) * weight;
        }
    }
    len + inserted
}
