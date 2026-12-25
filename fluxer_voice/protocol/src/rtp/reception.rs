// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use crate::media_contract::{RTCP_CUMULATIVE_LOST_MAX, RTCP_CUMULATIVE_LOST_MIN};

use crate::rtp::reception_sequence::SequenceLedger;
use crate::rtp::rtcp::ReceiverReportEntry;
use crate::time::Micros;

pub const RTP_AUDIO_CLOCK_RATE_HZ: u32 = 48_000;

pub const RTP_VIDEO_CLOCK_RATE_HZ: u32 = 90_000;

#[derive(Debug, Clone)]
pub struct RtpReceptionStats {
    ssrc: u32,
    clock_rate_hz: u32,
    sequence: SequenceLedger,
    first_arrival: Micros,
    first_timestamp: u32,
    transit: Option<i32>,
    jitter_q4: u64,
    last_packet_at: Micros,
    last_sender_report: u32,
    last_sender_report_arrival: Option<Micros>,
}

#[derive(Debug, Clone, Copy)]
pub struct RtpReceptionStart {
    pub ssrc: u32,
    pub clock_rate_hz: u32,
    pub sequence: u16,
    pub timestamp: Option<u32>,
    pub arrival: Micros,
}

impl RtpReceptionStats {
    pub fn new(start: RtpReceptionStart) -> Self {
        let RtpReceptionStart {
            ssrc,
            clock_rate_hz,
            sequence,
            timestamp,
            arrival,
        } = start;
        assert!(ssrc != 0);
        assert!(clock_rate_hz > 0);
        Self {
            ssrc,
            clock_rate_hz,
            sequence: SequenceLedger::new(sequence, timestamp),
            first_arrival: arrival,
            first_timestamp: timestamp.unwrap_or(0),
            transit: timestamp.map(|_| 0),
            jitter_q4: 0,
            last_packet_at: arrival,
            last_sender_report: 0,
            last_sender_report_arrival: None,
        }
    }

    pub fn observe(&mut self, sequence: u16, timestamp: u32, arrival: Micros) {
        self.sequence.observe(sequence, timestamp);
        self.update_jitter(timestamp, arrival);
        self.last_packet_at = arrival;
    }

    #[doc = "Observes the first packet of a talk spurt. The missing packets before `sequence` leave"]
    #[doc = "what was expected when the sender was silent for part of the jump: the timestamp advanced"]
    #[doc = "by more than a frame for each number the sequence advanced, so the sender stopped for a"]
    #[doc = "pause and a node that stopped the packets of the pause before forwarding them left the"]
    #[doc = "numbers behind. A jump where every frame was sent stays loss."]
    pub fn observe_spurt_start(
        &mut self,
        sequence: u16,
        timestamp: u32,
        frame_ticks: u32,
        arrival: Micros,
    ) {
        assert!(frame_ticks > 0);
        self.sequence
            .observe_spurt_start(sequence, timestamp, frame_ticks);
        self.update_jitter(timestamp, arrival);
        self.last_packet_at = arrival;
    }

    pub fn observe_with_clock_rate(
        &mut self,
        sequence: u16,
        timestamp: u32,
        clock_rate_hz: u32,
        arrival: Micros,
    ) {
        assert!(clock_rate_hz > 0);
        if clock_rate_hz != self.clock_rate_hz {
            self.reset(sequence, timestamp, clock_rate_hz, arrival);
            return;
        }
        self.observe(sequence, timestamp, arrival);
    }

    pub fn observe_sender_report(&mut self, compact_ntp: u32, arrival: Micros) {
        self.last_sender_report = compact_ntp;
        self.last_sender_report_arrival = Some(arrival);
    }

    #[must_use]
    pub fn is_active(&self, now: Micros, grace: Duration) -> bool {
        now.checked_duration_since(self.last_packet_at)
            .is_none_or(|idle| idle <= grace)
    }

    #[must_use]
    pub fn ssrc(&self) -> u32 {
        self.ssrc
    }

    #[must_use]
    pub fn packets_received(&self) -> u64 {
        self.sequence.received()
    }

    #[must_use]
    pub fn packets_lost(&self) -> i32 {
        cumulative_lost(self.sequence.expected(), self.sequence.received())
    }

    #[must_use]
    pub fn jitter_micros(&self) -> u64 {
        (self.jitter_q4 >> 4).min(u64::from(u32::MAX)) * 1_000_000 / u64::from(self.clock_rate_hz)
    }

    pub fn build_report_entry(&mut self, now: Micros) -> ReceiverReportEntry {
        let report = self.sequence.report();
        ReceiverReportEntry {
            source_ssrc: self.ssrc,
            fraction_lost: fraction_lost(report.expected_interval, report.received_interval),
            total_lost: cumulative_lost(report.expected, report.received),
            last_sequence_number: report.extended_highest as u32,
            jitter: u32::try_from((self.jitter_q4 >> 4).min(u64::from(u32::MAX)))
                .expect("clamped RTP jitter must fit u32"),
            last_sender_report: self.last_sender_report,
            delay: self.dlsr_units_at(now),
        }
    }

    fn reset(&mut self, sequence: u16, timestamp: u32, clock_rate_hz: u32, arrival: Micros) {
        assert!(clock_rate_hz > 0);
        self.clock_rate_hz = clock_rate_hz;
        self.sequence = SequenceLedger::new(sequence, Some(timestamp));
        self.first_arrival = arrival;
        self.first_timestamp = timestamp;
        self.transit = Some(0);
        self.jitter_q4 = 0;
        self.last_packet_at = arrival;
    }

    fn update_jitter(&mut self, timestamp: u32, arrival: Micros) {
        let elapsed = arrival
            .checked_duration_since(self.first_arrival)
            .expect("RTP arrival clock is monotonic");
        let elapsed_units = elapsed
            .as_nanos()
            .checked_mul(u128::from(self.clock_rate_hz))
            .expect("RTP arrival timestamp conversion fits u128")
            / 1_000_000_000;
        let elapsed_units = u32::try_from(elapsed_units % (u128::from(u32::MAX) + 1))
            .expect("RTP timestamp remainder fits u32");
        let arrival_timestamp = self.first_timestamp.wrapping_add(elapsed_units);
        let transit = arrival_timestamp.wrapping_sub(timestamp) as i32;
        if let Some(previous) = self.transit {
            let delta = transit.wrapping_sub(previous).unsigned_abs();
            let numerator = self
                .jitter_q4
                .checked_add(u64::from(delta))
                .expect("bounded RTP jitter numerator fits u64");
            let decay = self
                .jitter_q4
                .checked_add(8)
                .expect("bounded RTP jitter rounding fits u64")
                >> 4;
            self.jitter_q4 = numerator
                .checked_sub(decay)
                .expect("RTP jitter decay does not exceed its numerator");
        }
        self.transit = Some(transit);
    }

    fn dlsr_units_at(&self, now: Micros) -> u32 {
        let Some(arrival) = self.last_sender_report_arrival else {
            return 0;
        };
        if self.last_sender_report == 0 {
            return 0;
        }
        let elapsed = now
            .checked_duration_since(arrival)
            .unwrap_or(Duration::ZERO);
        let seconds = (elapsed.as_secs() & 0xFFFF) << 16;
        let fraction = (u64::from(elapsed.subsec_nanos()) << 16) / 1_000_000_000;
        u32::try_from(seconds | fraction).expect("compact RTCP delay must fit u32")
    }
}

fn cumulative_lost(expected: u64, received: u64) -> i32 {
    let lost = i128::from(expected) - i128::from(received);
    i32::try_from(lost.clamp(
        i128::from(RTCP_CUMULATIVE_LOST_MIN),
        i128::from(RTCP_CUMULATIVE_LOST_MAX),
    ))
    .expect("clamped cumulative RTP loss must fit i32")
}

fn fraction_lost(expected_interval: u64, received_interval: u64) -> u8 {
    if expected_interval == 0 || received_interval >= expected_interval {
        return 0;
    }
    let lost_interval = expected_interval - received_interval;
    let fraction = (u128::from(lost_interval) << 8) / u128::from(expected_interval);
    u8::try_from(fraction.min(u128::from(u8::MAX))).expect("clamped RTP loss fraction must fit u8")
}
