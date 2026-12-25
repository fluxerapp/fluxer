// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::{Duration, Instant};

use fluxer_voice_protocol::rtp::reception::{
    RTP_AUDIO_CLOCK_RATE_HZ, RTP_VIDEO_CLOCK_RATE_HZ, RtpReceptionStart, RtpReceptionStats,
};
use fluxer_voice_protocol::rtp::rtcp::{ReceiverReportEntry, ntp_to_compact, ntp_to_micros};
use fluxer_voice_protocol::time::Micros;

use crate::sfu::session::TrackSource;

pub fn clock_rate_for_source(source: TrackSource) -> u32 {
    match source {
        TrackSource::Mic | TrackSource::ScreenAudio => RTP_AUDIO_CLOCK_RATE_HZ,
        TrackSource::Camera | TrackSource::ScreenVideo | TrackSource::Rtx => {
            RTP_VIDEO_CLOCK_RATE_HZ
        }
    }
}

pub const PUBLISHER_SENDER_REPORT_FRESHNESS: Duration = Duration::from_secs(5);

pub const PUBLISHER_CLOCK_ANCHOR_WINDOW: Duration = Duration::from_secs(30);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PublisherClockAnchor {
    pub ntp_time: u64,
    pub arrival: Instant,
    pub uplink: Duration,
}

impl PublisherClockAnchor {
    #[must_use]
    pub fn delay_over(self, other: Self) -> i128 {
        signed_micros(self.arrival, other.arrival)
            - (i128::from(ntp_to_micros(self.ntp_time)) - i128::from(ntp_to_micros(other.ntp_time)))
    }
}

#[must_use]
pub fn signed_micros(later: Instant, earlier: Instant) -> i128 {
    match later.checked_duration_since(earlier) {
        Some(elapsed) => i128::try_from(elapsed.as_micros()).expect("an instant span fits i128"),
        None => -i128::try_from(earlier.duration_since(later).as_micros())
            .expect("an instant span fits i128"),
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct PublisherSenderReport {
    pub ntp_time: u64,
    pub rtp_time: u32,
    pub arrival: Instant,
}

pub struct PublisherReception {
    stats: RtpReceptionStats,
    epoch: Instant,
    sender_report: Option<PublisherSenderReport>,
    clock_anchor: Option<PublisherClockAnchor>,
    newest_sequence: u16,
}

impl PublisherReception {
    pub fn new(
        ssrc: u32,
        source: TrackSource,
        sequence: u16,
        timestamp: u32,
        arrival: Instant,
    ) -> Self {
        assert!(ssrc != 0);
        Self {
            stats: RtpReceptionStats::new(RtpReceptionStart {
                ssrc,
                clock_rate_hz: clock_rate_for_source(source),
                sequence,
                timestamp: Some(timestamp),
                arrival: Micros::ZERO,
            }),
            epoch: arrival,
            sender_report: None,
            clock_anchor: None,
            newest_sequence: sequence,
        }
    }

    pub const fn newest_sequence(&self) -> u16 {
        self.newest_sequence
    }

    fn micros(&self, instant: Instant) -> Micros {
        let elapsed = instant.saturating_duration_since(self.epoch);
        Micros(u64::try_from(elapsed.as_micros()).expect("reception clock fits u64 micros"))
    }

    pub fn observe(&mut self, sequence: u16, timestamp: u32, arrival: Instant) {
        if sequence.wrapping_sub(self.newest_sequence) < 1 << 15 {
            self.newest_sequence = sequence;
        }
        self.stats
            .observe(sequence, timestamp, self.micros(arrival));
    }

    pub fn observe_sender_report(
        &mut self,
        ntp_time: u64,
        rtp_time: u32,
        arrival: Instant,
        uplink: Duration,
    ) {
        self.stats
            .observe_sender_report(ntp_to_compact(ntp_time), self.micros(arrival));
        self.sender_report = Some(PublisherSenderReport {
            ntp_time,
            rtp_time,
            arrival,
        });
        let candidate = PublisherClockAnchor {
            ntp_time,
            arrival,
            uplink,
        };
        let keep = self.clock_anchor.filter(|anchor| {
            arrival.saturating_duration_since(anchor.arrival) < PUBLISHER_CLOCK_ANCHOR_WINDOW
                && candidate.delay_over(*anchor) > 0
        });
        self.clock_anchor = Some(keep.unwrap_or(candidate));
    }

    #[must_use]
    pub fn clock_anchor(&self) -> Option<PublisherClockAnchor> {
        self.clock_anchor
    }

    pub fn fresh_sender_report(&self, now: Instant) -> Option<PublisherSenderReport> {
        self.sender_report.filter(|report| {
            now.saturating_duration_since(report.arrival) <= PUBLISHER_SENDER_REPORT_FRESHNESS
        })
    }

    pub fn is_active(&self, now: Instant, grace: Duration) -> bool {
        self.stats.is_active(self.micros(now), grace)
    }

    pub fn build_report_entry(&mut self, now: Instant) -> ReceiverReportEntry {
        self.stats.build_report_entry(self.micros(now))
    }
}
