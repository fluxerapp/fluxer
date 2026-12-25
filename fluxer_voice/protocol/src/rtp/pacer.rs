// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use crate::time::Micros;

pub const PACE_BURST_BUDGET: Duration = Duration::from_millis(40);
pub const PACE_MAX_DEBT: Duration = Duration::from_millis(500);
pub const PACE_QUEUE_LIMIT: Duration = Duration::from_millis(250);

pub struct LeakyBucketPacer {
    pacing_bps: u32,
    burst_budget: Duration,
    media_debt_bytes: u64,
    credit_bit_micros: u64,
    last_handle: Option<Micros>,
}

impl LeakyBucketPacer {
    pub fn new(initial_bps: u32) -> Self {
        Self::with_burst_budget(initial_bps, PACE_BURST_BUDGET)
    }

    pub fn with_burst_budget(initial_bps: u32, burst_budget: Duration) -> Self {
        assert!(burst_budget <= PACE_MAX_DEBT);
        Self {
            pacing_bps: initial_bps,
            burst_budget,
            media_debt_bytes: 0,
            credit_bit_micros: 0,
            last_handle: None,
        }
    }

    pub fn set_pacing_rate(&mut self, pacing_bps: u32) {
        if pacing_bps < self.pacing_bps {
            self.media_debt_bytes = self
                .media_debt_bytes
                .min(bytes_over(pacing_bps, PACE_MAX_DEBT));
        }
        self.pacing_bps = pacing_bps;
    }

    pub fn handle_timeout(&mut self, now: Micros) {
        let elapsed = match self.last_handle {
            Some(previous) => now
                .checked_duration_since(previous)
                .expect("RTP pacer clock is monotonic"),
            None => Duration::ZERO,
        };
        self.last_handle = Some(now);
        let earned = u128::from(self.pacing_bps) * elapsed.min(PACE_MAX_DEBT).as_micros()
            + u128::from(self.credit_bit_micros);
        let paid_bytes =
            u64::try_from(earned / BIT_MICROS_PER_BYTE).expect("bounded pacer credit fits u64");
        if self.media_debt_bytes > paid_bytes {
            self.media_debt_bytes -= paid_bytes;
            self.credit_bit_micros = u64::try_from(earned % BIT_MICROS_PER_BYTE)
                .expect("a credit remainder is below one byte");
        } else {
            self.media_debt_bytes = 0;
            self.credit_bit_micros = 0;
        }
        assert!(u128::from(self.credit_bit_micros) < BIT_MICROS_PER_BYTE);
    }

    pub fn debt_bytes(&self) -> u64 {
        self.media_debt_bytes
    }

    pub fn can_send(&self) -> bool {
        if self.pacing_bps == 0 {
            return true;
        }
        self.media_debt_bytes <= bytes_over(self.pacing_bps, self.burst_budget)
    }

    pub fn register_send(&mut self, packet_len: usize) {
        let len = u64::try_from(packet_len).expect("RTP packet length fits u64");
        let cap = bytes_over(self.pacing_bps, PACE_MAX_DEBT).max(len);
        self.media_debt_bytes = self
            .media_debt_bytes
            .checked_add(len)
            .expect("bounded RTP pacer debt fits u64")
            .min(cap);
    }
}

const BIT_MICROS_PER_BYTE: u128 = 8_000_000;

fn bytes_over(bps: u32, dur: Duration) -> u64 {
    assert!(dur <= PACE_MAX_DEBT);
    u64::try_from(u128::from(bps) * dur.as_micros() / BIT_MICROS_PER_BYTE)
        .expect("bounded pacer debt fits u64 bytes")
}
