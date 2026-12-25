// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod encoder;
pub mod gate;
pub mod policy;

pub use encoder::{
    OPUS_PACKET_BYTES_MAX, VOICE_BITRATE_BPS_MAX, VOICE_BITRATE_BPS_MIN, VoiceEncoder,
    VoiceEncoderConfig, VoiceEncoderError,
};
pub use gate::{FADE_IN_SAMPLES, FADE_OUT_SAMPLES, GateMode, MicGate, VoiceGate};
#[must_use]
pub fn audio_level_dbov(sum_squares: f64, samples: usize) -> u8 {
    const SILENCE: u8 = crate::send::AUDIO_LEVEL_SILENCE_DBOV;
    if samples == 0 || sum_squares <= 0.0 || sum_squares.is_nan() {
        return SILENCE;
    }
    let rms = (sum_squares / samples as f64).sqrt();
    let dbov = (-20.0 * rms.log10()).round();
    dbov.clamp(0.0, f64::from(SILENCE)) as u8
}

pub use policy::{
    INBAND_FEC_MODE_2_ABOVE_BPS, InbandFec, LossPolicy, OpusSettings, PACKET_LOSS_PERC_MAX,
    PACKET_LOSS_PERC_MIN, complexity_for, inband_fec_for,
};
