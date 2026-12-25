// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_protocol::rtp::rtcp::ReceiverReportEntry;
use fluxer_voice_protocol::rtp::{RTP_AUDIO_CLOCK_RATE_HZ, RTP_VIDEO_CLOCK_RATE_HZ};

use crate::ClientConfig;
use crate::session::{AudioSource, SsrcKind, UplinkStats};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct ReportMark {
    highest_sequence: u32,
    total_lost: i32,
}

#[derive(Debug, Clone)]
struct UplinkStream {
    ssrc: u32,
    audio: bool,
    microphone: bool,
    last: Option<ReportMark>,
    jitter_micros: u64,
}

#[derive(Debug, Clone)]
pub(crate) struct UplinkReports {
    streams: Vec<UplinkStream>,
    stats: UplinkStats,
}

impl UplinkReports {
    pub(crate) fn new(config: &ClientConfig) -> Self {
        let streams = config
            .local_ssrcs
            .iter()
            .filter_map(|assignment| {
                let (audio, microphone) = match assignment.kind {
                    SsrcKind::Audio(source) => (true, source == AudioSource::Microphone),
                    SsrcKind::Video { .. } => (false, false),
                    SsrcKind::Rtx { .. } => return None,
                };
                Some(UplinkStream {
                    ssrc: assignment.ssrc,
                    audio,
                    microphone,
                    last: None,
                    jitter_micros: 0,
                })
            })
            .collect();
        Self {
            streams,
            stats: UplinkStats::default(),
        }
    }

    pub(crate) fn on_report(&mut self, entry: &ReceiverReportEntry) -> Option<(u64, u64)> {
        let stream = self
            .streams
            .iter_mut()
            .find(|stream| stream.ssrc == entry.source_ssrc)?;
        self.stats.reports_received += 1;
        let clock_rate_hz = if stream.audio {
            RTP_AUDIO_CLOCK_RATE_HZ
        } else {
            RTP_VIDEO_CLOCK_RATE_HZ
        };
        stream.jitter_micros = u64::from(entry.jitter) * 1_000_000 / u64::from(clock_rate_hz);
        let mark = ReportMark {
            highest_sequence: entry.last_sequence_number,
            total_lost: entry.total_lost,
        };
        let last = stream.last.replace(mark)?;
        let expected = mark.highest_sequence.checked_sub(last.highest_sequence)?;
        let lost = u32::try_from(i64::from(mark.total_lost) - i64::from(last.total_lost))
            .unwrap_or(0)
            .min(expected);
        let (expected_total, lost_total) = if stream.audio {
            (
                &mut self.stats.audio_packets_expected,
                &mut self.stats.audio_packets_lost,
            )
        } else {
            (
                &mut self.stats.video_packets_expected,
                &mut self.stats.video_packets_lost,
            )
        };
        *expected_total += u64::from(expected);
        *lost_total += u64::from(lost);
        stream
            .microphone
            .then_some((u64::from(lost), u64::from(expected)))
    }

    pub(crate) fn rebaseline(&mut self) {
        for stream in &mut self.streams {
            stream.last = None;
            stream.jitter_micros = 0;
        }
    }

    pub(crate) fn stats(&self) -> UplinkStats {
        let jitter = |audio: bool| {
            self.streams
                .iter()
                .filter(|stream| stream.audio == audio)
                .map(|stream| stream.jitter_micros)
                .max()
                .unwrap_or(0)
        };
        UplinkStats {
            audio_jitter_micros: jitter(true),
            video_jitter_micros: jitter(false),
            ..self.stats
        }
    }
}
