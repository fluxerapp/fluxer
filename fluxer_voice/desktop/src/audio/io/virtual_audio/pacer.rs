// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

const NS_PER_SEC: u128 = 1_000_000_000;
const PPM: u128 = 1_000_000;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Pacer {
    rate_hz: u32,
    skew_ppm: i32,
    period_frames: u32,
    start: Duration,
    periods: u64,
}

impl Pacer {
    pub(crate) fn new(rate_hz: u32, skew_ppm: i32, period_frames: u32, start: Duration) -> Self {
        assert!(rate_hz > 0);
        assert!(period_frames > 0);
        assert!(skew_ppm.unsigned_abs() < 1_000_000);
        Self {
            rate_hz,
            skew_ppm,
            period_frames,
            start,
            periods: 0,
        }
    }

    pub(crate) fn period_frames(&self) -> u32 {
        self.period_frames
    }

    pub(crate) fn frames_to_duration(&self, frames: u64) -> Duration {
        let scaled_rate = u128::from(self.rate_hz)
            * u128::try_from(1_000_000 + i64::from(self.skew_ppm)).expect("skew under one second");
        let nanos = u128::from(frames) * NS_PER_SEC * PPM / scaled_rate;
        Duration::from_nanos(u64::try_from(nanos).expect("virtual device time fits u64 ns"))
    }

    pub(crate) fn period_start(&self) -> Duration {
        self.start + self.frames_to_duration(self.periods * u64::from(self.period_frames))
    }

    pub(crate) fn next_deadline(&self) -> Duration {
        self.start + self.frames_to_duration((self.periods + 1) * u64::from(self.period_frames))
    }

    pub(crate) fn advance(&mut self) {
        self.periods += 1;
    }
}
