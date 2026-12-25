// SPDX-License-Identifier: AGPL-3.0-or-later

pub const SDR_WHITE_NITS_DEFAULT: f32 = 203.0;
pub const TONE_MAP_KNEE: f32 = 0.75;

const PQ_M1: f64 = 2610.0 / 16384.0;
const PQ_M2: f64 = 2523.0 / 4096.0 * 128.0;
const PQ_C1: f64 = 3424.0 / 4096.0;
const PQ_C2: f64 = 2413.0 / 4096.0 * 32.0;
const PQ_C3: f64 = 2392.0 / 4096.0 * 32.0;
const PQ_PEAK_NITS: f64 = 10_000.0;
const HLG_A: f64 = 0.178_832_77;
const HLG_B: f64 = 0.284_668_92;
const HLG_C: f64 = 0.559_910_73;
const HLG_PEAK_NITS: f32 = 1_000.0;
const HLG_SYSTEM_GAMMA: f32 = 1.2;
const BT2020_LUMA: [f32; 3] = [0.2627, 0.6780, 0.0593];
const BT2020_TO_BT709: [[f32; 3]; 3] = [
    [1.660_491, -0.587_641_1, -0.072_849_86],
    [-0.124_550_5, 1.132_899_9, -0.008_349_42],
    [-0.018_150_76, -0.100_578_9, 1.118_729_7],
];
const SRGB_LINEAR_LIMIT: f32 = 0.003_130_8;
const SRGB_SIGNAL_LIMIT: f32 = 0.040_45;
const BT1886_GAMMA: f32 = 2.4;

pub fn pq_nits(signal: f32) -> f32 {
    let power = f64::from(signal.clamp(0.0, 1.0)).powf(1.0 / PQ_M2);
    let numerator = (power - PQ_C1).max(0.0);
    let denominator = PQ_C2 - PQ_C3 * power;
    assert!(denominator > 0.0);
    (PQ_PEAK_NITS * (numerator / denominator).powf(1.0 / PQ_M1)) as f32
}

pub fn hlg_scene_linear(signal: f32) -> f32 {
    let signal = f64::from(signal.clamp(0.0, 1.0));
    let linear = if signal <= 0.5 {
        signal * signal / 3.0
    } else {
        (((signal - HLG_C) / HLG_A).exp() + HLG_B) / 12.0
    };
    linear as f32
}

pub fn hlg_display_nits(scene: [f32; 3]) -> [f32; 3] {
    let luma = BT2020_LUMA[0] * scene[0] + BT2020_LUMA[1] * scene[1] + BT2020_LUMA[2] * scene[2];
    if luma <= 0.0 {
        return [0.0; 3];
    }
    let gain = HLG_PEAK_NITS * luma.powf(HLG_SYSTEM_GAMMA - 1.0);
    scene.map(|channel| channel * gain)
}

pub fn bt2020_to_bt709(rgb: [f32; 3]) -> [f32; 3] {
    BT2020_TO_BT709.map(|row| row[0] * rgb[0] + row[1] * rgb[1] + row[2] * rgb[2])
}

pub fn shoulder(rgb: [f32; 3]) -> [f32; 3] {
    let colour = rgb.map(|channel| channel.max(0.0));
    let peak = colour[0].max(colour[1]).max(colour[2]);
    if peak <= TONE_MAP_KNEE {
        return colour;
    }
    let excess = peak - TONE_MAP_KNEE;
    let range = 1.0 - TONE_MAP_KNEE;
    let mapped = TONE_MAP_KNEE + range * excess / (excess + range);
    colour.map(|channel| channel * mapped / peak)
}

pub fn srgb_encode(linear: f32) -> f32 {
    let linear = linear.clamp(0.0, 1.0);
    if linear <= SRGB_LINEAR_LIMIT {
        return linear * 12.92;
    }
    1.055 * linear.powf(1.0 / 2.4) - 0.055
}

pub fn srgb_decode(signal: f32) -> f32 {
    let signal = signal.clamp(0.0, 1.0);
    if signal <= SRGB_SIGNAL_LIMIT {
        return signal / 12.92;
    }
    ((signal + 0.055) / 1.055).powf(2.4)
}

pub fn bt1886_decode(signal: f32) -> f32 {
    signal.clamp(0.0, 1.0).powf(BT1886_GAMMA)
}
