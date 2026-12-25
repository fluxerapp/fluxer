// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use crate::Micros;
use crate::recv::budget::CpuPressure;

const LOSS_SMOOTHING_ALPHA_PER_MS: f64 = 0.9999;

pub const PACKET_LOSS_PERC_MIN: u8 = 1;

pub const PACKET_LOSS_PERC_MAX: u8 = 20;

pub const INBAND_FEC_MODE_2_ABOVE_BPS: u32 = 40_000;

pub const fn complexity_for(pressure: CpuPressure) -> u8 {
    match pressure {
        CpuPressure::Nominal => 10,
        CpuPressure::Fair => 9,
        CpuPressure::Serious => 7,
        CpuPressure::Critical => 5,
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum InbandFec {
    Mode1,
    Mode2,
}

impl InbandFec {
    pub const fn value(self) -> i32 {
        match self {
            InbandFec::Mode1 => 1,
            InbandFec::Mode2 => 2,
        }
    }
}

pub const fn inband_fec_for(bitrate_bps: u32) -> InbandFec {
    if bitrate_bps > INBAND_FEC_MODE_2_ABOVE_BPS {
        InbandFec::Mode2
    } else {
        InbandFec::Mode1
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct OpusSettings {
    pub complexity: u8,
    pub packet_loss_perc: u8,
    pub dtx: bool,
}

impl Default for OpusSettings {
    fn default() -> Self {
        Self {
            complexity: complexity_for(CpuPressure::Nominal),
            packet_loss_perc: PACKET_LOSS_PERC_MIN,
            dtx: false,
        }
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq)]
pub struct LossPolicy {
    smoothed: Option<(f64, Micros)>,
}

impl LossPolicy {
    pub fn on_report(&mut self, lost: u64, expected: u64, now: Micros) {
        if expected == 0 {
            return;
        }
        let sample = (lost.min(expected) as f64) / (expected as f64);
        let smoothed = match self.smoothed {
            None => sample,
            Some((previous, at)) => {
                let elapsed = now
                    .checked_duration_since(at)
                    .unwrap_or(Duration::ZERO)
                    .as_millis();
                let weight = LOSS_SMOOTHING_ALPHA_PER_MS.powf(elapsed as f64);
                weight * previous + (1.0 - weight) * sample
            }
        };
        self.smoothed = Some((smoothed, now));
    }

    pub fn packet_loss_perc(&self) -> u8 {
        let percent = self.smoothed.map_or(0.0, |(fraction, _)| fraction * 100.0);
        let clamped = percent.round().clamp(
            f64::from(PACKET_LOSS_PERC_MIN),
            f64::from(PACKET_LOSS_PERC_MAX),
        );
        clamped as u8
    }
}
