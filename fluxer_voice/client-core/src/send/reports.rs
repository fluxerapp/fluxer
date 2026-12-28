// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use fluxer_voice_protocol::rtp::{SenderReportInput, ntp_from_micros, rtp_time_at};

use crate::clock::{Micros, deadline_after};

pub const SENDER_REPORT_INTERVAL: Duration = Duration::from_secs(1);

pub const SENDER_REPORT_ACTIVE_WINDOW: Duration = Duration::from_secs(5);

const INTERVAL_RANDOM_PERMILLE_MIN: u64 = 500;

const INTERVAL_RANDOM_PERMILLE_SPAN: u64 = 1_000;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct CaptureAnchor {
    rtp_time: u32,
    captured_at: Micros,
}

impl CaptureAnchor {
    fn earlier_capture_than(self, other: Self, clock_rate_hz: u32) -> bool {
        let projected = rtp_time_at(
            self.rtp_time,
            self.captured_at.0,
            other.captured_at.0,
            clock_rate_hz,
        );
        (projected.wrapping_sub(other.rtp_time) as i32) > 0
    }
}

#[derive(Debug, Clone)]
pub(crate) struct SenderClock {
    ssrc: u32,
    clock_rate_hz: u32,
    packets: u32,
    octets: u32,
    anchor: Option<CaptureAnchor>,
    candidate: Option<CaptureAnchor>,
    last_packet_at: Option<Micros>,
    next_report: Option<Micros>,
    random: u64,
}

impl SenderClock {
    pub(crate) fn new(ssrc: u32, clock_rate_hz: u32) -> Self {
        assert!(clock_rate_hz > 0);
        let seed = u64::from(ssrc) ^ 0x9E37_79B9_7F4A_7C15;
        Self {
            ssrc,
            clock_rate_hz,
            packets: 0,
            octets: 0,
            anchor: None,
            candidate: None,
            last_packet_at: None,
            next_report: None,
            random: if seed == 0 { 1 } else { seed },
        }
    }

    pub(crate) fn on_capture(&mut self, rtp_time: u32, captured_at: Micros) {
        let anchor = CaptureAnchor {
            rtp_time,
            captured_at,
        };
        let better = self
            .candidate
            .is_none_or(|current| anchor.earlier_capture_than(current, self.clock_rate_hz));
        if better {
            self.candidate = Some(anchor);
        }
    }

    pub(crate) fn on_sent(&mut self, packets: u32, payload_octets: usize, now: Micros) {
        self.packets = self.packets.wrapping_add(packets);
        let octets = u32::try_from(payload_octets).unwrap_or(u32::MAX);
        self.octets = self.octets.wrapping_add(octets);
        self.last_packet_at = Some(now);
        if self.next_report.is_none() {
            self.next_report = Some(deadline_after(now, SENDER_REPORT_INTERVAL / 2));
        }
    }

    pub(crate) fn stop(&mut self) {
        self.anchor = None;
        self.candidate = None;
        self.last_packet_at = None;
        self.next_report = None;
        assert!(self.next_report().is_none());
    }

    pub(crate) fn report_now(&mut self, now: Micros) {
        if self.next_report.is_some() {
            self.next_report = Some(now);
        }
    }

    pub(crate) fn next_report(&self) -> Option<Micros> {
        self.next_report
    }

    fn active(&self, now: Micros) -> bool {
        self.last_packet_at.is_some_and(|last| {
            now.checked_duration_since(last)
                .is_none_or(|idle| idle <= SENDER_REPORT_ACTIVE_WINDOW)
        })
    }

    pub(crate) fn report_due(&mut self, now: Micros) -> Option<SenderReportInput> {
        let due = self.next_report?;
        if now < due {
            return None;
        }
        if !self.active(now) {
            self.next_report = None;
            return None;
        }
        if let Some(candidate) = self.candidate.take() {
            self.anchor = Some(candidate);
        }
        self.next_report = Some(deadline_after(now, self.randomised(SENDER_REPORT_INTERVAL)));
        let anchor = self.anchor?;
        Some(SenderReportInput {
            ssrc: self.ssrc,
            ntp_time: ntp_from_micros(now.0),
            rtp_time: rtp_time_at(
                anchor.rtp_time,
                anchor.captured_at.0,
                now.0,
                self.clock_rate_hz,
            ),
            packet_count: self.packets,
            octet_count: self.octets,
        })
    }

    fn randomised(&mut self, interval: Duration) -> Duration {
        let mut value = self.random;
        value ^= value << 13;
        value ^= value >> 7;
        value ^= value << 17;
        self.random = value;
        let permille = INTERVAL_RANDOM_PERMILLE_MIN + value % (INTERVAL_RANDOM_PERMILLE_SPAN + 1);
        let micros = u64::try_from(interval.as_micros()).unwrap_or(u64::MAX);
        Duration::from_micros(micros.saturating_mul(permille) / 1_000)
    }
}
