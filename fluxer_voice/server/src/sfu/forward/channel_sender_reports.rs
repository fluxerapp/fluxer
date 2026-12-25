// SPDX-License-Identifier: AGPL-3.0-or-later

use super::{
    Channel, EGRESS_STREAM_IDLE_GRACE, PublisherSinkEpoch, SessionHandle, SessionKey, TrackSource,
    egress_stream_is_active,
};
use crate::sfu::ingress_report::{
    PublisherClockAnchor, PublisherSenderReport, clock_rate_for_source, signed_micros,
};
use crate::sfu::session::Session;
use bytes::Bytes;
use fluxer_voice_protocol::rtp::rtcp::{SenderReportInput, build_sender_report, ntp_to_micros};
use std::ops::Bound;
use std::time::{Duration, Instant};

fn sender_report_rtp_advance(
    last_packet_at: Instant,
    now: Instant,
    uplink: Duration,
    clock_rate_hz: u32,
) -> u32 {
    let elapsed_nanos = (now.saturating_duration_since(last_packet_at) + uplink).as_nanos();
    let elapsed_ticks = elapsed_nanos * u128::from(clock_rate_hz) / 1_000_000_000;
    u32::try_from(elapsed_ticks).unwrap_or(u32::MAX)
}

fn ticks(micros: i128, clock_rate_hz: u32) -> u32 {
    let ticks = micros * i128::from(clock_rate_hz);
    let ticks = if ticks >= 0 {
        (ticks + 500_000) / 1_000_000
    } else {
        (ticks - 500_000) / 1_000_000
    };
    u32::try_from(ticks.rem_euclid(1 << 32)).expect("wrapped RTP ticks fit u32")
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct PublisherClock {
    pub(super) anchor: PublisherClockAnchor,
}

impl PublisherClock {
    pub(super) fn rtp_time_at(
        self,
        report: PublisherSenderReport,
        at: Instant,
        clock_rate_hz: u32,
    ) -> u32 {
        let since_anchor = signed_micros(at, self.anchor.arrival);
        let report_after_anchor = i128::from(ntp_to_micros(report.ntp_time))
            - i128::from(ntp_to_micros(self.anchor.ntp_time));
        let uplink = i128::try_from(self.anchor.uplink.as_micros()).expect("an uplink fits i128");
        report.rtp_time.wrapping_add(ticks(
            since_anchor + uplink - report_after_anchor,
            clock_rate_hz,
        ))
    }
}

const SENDER_REPORT_SOURCES: [TrackSource; 4] = [
    TrackSource::Mic,
    TrackSource::Camera,
    TrackSource::ScreenVideo,
    TrackSource::ScreenAudio,
];

pub(super) struct SenderReportSweep {
    publisher_upper_sequence: u64,
    publisher_after_sequence: Option<u64>,
    publisher: Option<SenderReportPublisherSweep>,
    source: Option<SenderReportSourceSweep>,
    complete: bool,
}

struct SenderReportPublisherSweep {
    sequence: u64,
    handle: SessionHandle,
    generation: u64,
    key: SessionKey,
    next_source_index: usize,
    publisher_clock: Option<PublisherClock>,
    uplink: Duration,
}

#[derive(Clone, Copy)]
enum SenderReportClock {
    Node { uplink: Duration },
    Publisher(PublisherClock),
}

struct SenderReportSourceSweep {
    publisher_handle: SessionHandle,
    publisher_generation: u64,
    publisher: SessionKey,
    publisher_epoch: PublisherSinkEpoch,
    source: TrackSource,
    input: SenderReportInput,
    clock: SenderReportClock,
    snapshot_at: Instant,
    cached_datagram: Option<(Instant, Bytes)>,
    recipients: SenderReportRecipients,
}

enum SenderReportRecipients {
    Broadcast {
        upper_sequence: u64,
        after_sequence: Option<u64>,
    },
    Explicit {
        upper_key: SessionKey,
        after_key: Option<SessionKey>,
    },
}

enum SenderReportRecipientStep {
    Candidate(SessionKey),
    Skip,
    Exhausted,
}

impl SenderReportSourceSweep {
    fn ticks_since_snapshot(&self, now: Instant) -> u32 {
        ticks(
            signed_micros(now, self.snapshot_at),
            clock_rate_for_source(self.source),
        )
    }
}

impl SenderReportSweep {
    fn new(publisher_upper_sequence: u64) -> Self {
        Self {
            publisher_upper_sequence,
            publisher_after_sequence: None,
            publisher: None,
            source: None,
            complete: false,
        }
    }

    fn finish_source(&mut self) {
        self.source = None;
    }

    fn finish_publisher(&mut self) {
        let publisher = self
            .publisher
            .take()
            .expect("sender report publisher sweep must exist");
        self.publisher_after_sequence = Some(publisher.sequence);
        self.source = None;
    }
}

impl Channel {
    pub(super) fn start_sender_report_sweep(&mut self) {
        if self.maintenance.sender_report_sweep.is_some() {
            return;
        }
        let Some(publisher_upper_sequence) = self.sinks.connected_media.connected_upper_sequence()
        else {
            return;
        };
        self.maintenance.sender_report_sweep =
            Some(SenderReportSweep::new(publisher_upper_sequence));
    }

    pub(super) fn advance_sender_report_sweep(
        &mut self,
        now: Instant,
        ntp_time: u64,
        limit: usize,
    ) -> usize {
        assert!(limit > 0);
        let Some(mut sweep) = self.maintenance.sender_report_sweep.take() else {
            return 0;
        };
        let mut source_validated = false;
        let mut examined = 0usize;
        while examined < limit {
            if sweep.complete {
                break;
            }
            examined += 1;
            if sweep.source.is_none() {
                self.prepare_sender_report_source(&mut sweep, now, ntp_time);
                source_validated = false;
                continue;
            }
            if !source_validated {
                let source = sweep
                    .source
                    .as_ref()
                    .expect("sender report source sweep must exist");
                if !self.sender_report_source_is_current(source) {
                    sweep.finish_source();
                    continue;
                }
                source_validated = true;
            }
            let source = sweep
                .source
                .as_mut()
                .expect("sender report source sweep must exist");
            match self.next_sender_report_recipient(source) {
                SenderReportRecipientStep::Candidate(subscriber) => {
                    self.deliver_sender_report_recipient(source, &subscriber, now, ntp_time);
                }
                SenderReportRecipientStep::Skip => {}
                SenderReportRecipientStep::Exhausted => {
                    sweep.finish_source();
                    source_validated = false;
                }
            }
        }
        if !sweep.complete {
            self.maintenance.sender_report_sweep = Some(sweep);
        }
        examined
    }

    fn prepare_sender_report_source(
        &self,
        sweep: &mut SenderReportSweep,
        now: Instant,
        ntp_time: u64,
    ) {
        let Some(publisher) = sweep.publisher.as_mut() else {
            self.prepare_sender_report_publisher(sweep, now);
            return;
        };
        let Some(source) = SENDER_REPORT_SOURCES
            .get(publisher.next_source_index)
            .copied()
        else {
            sweep.finish_publisher();
            return;
        };
        publisher.next_source_index += 1;
        sweep.source = self.sender_report_source_snapshot(publisher, source, now, ntp_time);
    }

    fn prepare_sender_report_publisher(&self, sweep: &mut SenderReportSweep, now: Instant) {
        let Some((sequence, handle)) = self.sinks.connected_media.connected_after(
            sweep.publisher_after_sequence,
            sweep.publisher_upper_sequence,
        ) else {
            sweep.complete = true;
            return;
        };
        let Some(session) = self.sessions.get_handle(handle) else {
            sweep.publisher_after_sequence = Some(sequence);
            return;
        };
        sweep.publisher = Some(SenderReportPublisherSweep {
            sequence,
            handle,
            generation: session.generation,
            key: session.key.clone(),
            next_source_index: 0,
            publisher_clock: self.publisher_clock(session, now),
            uplink: self.publisher_uplink(&session.key),
        });
    }

    pub(super) fn publisher_uplink(&self, publisher: &SessionKey) -> Duration {
        self.feedback
            .history
            .round_trip(publisher)
            .map_or(Duration::ZERO, |rtt| rtt / 2)
    }

    pub(super) fn publisher_clock(
        &self,
        publisher: &Session,
        now: Instant,
    ) -> Option<PublisherClock> {
        let mut anchor: Option<PublisherClockAnchor> = None;
        for ssrc in publisher.ingress_media_ssrcs() {
            let Some(reception) = self.feedback.ingress_reception.get(&ssrc) else {
                continue;
            };
            if !reception.is_active(now, EGRESS_STREAM_IDLE_GRACE) {
                continue;
            }
            reception.fresh_sender_report(now)?;
            let candidate = reception.clock_anchor()?;
            if anchor.is_none_or(|anchor| candidate.delay_over(anchor) < 0) {
                anchor = Some(candidate);
            }
        }
        Some(PublisherClock { anchor: anchor? })
    }

    fn publisher_sender_report(
        &self,
        ingress_ssrc: u32,
        now: Instant,
    ) -> Option<PublisherSenderReport> {
        self.feedback
            .ingress_reception
            .get(&ingress_ssrc)?
            .fresh_sender_report(now)
    }

    fn sender_report_source_snapshot(
        &self,
        publisher_sweep: &SenderReportPublisherSweep,
        source: TrackSource,
        now: Instant,
        ntp_time: u64,
    ) -> Option<SenderReportSourceSweep> {
        let publisher = self.sessions.get_handle(publisher_sweep.handle)?;
        if publisher.generation != publisher_sweep.generation {
            return None;
        }
        if publisher.key != publisher_sweep.key {
            return None;
        }
        if !publisher.can_publish(source) {
            return None;
        }
        let ssrc = publisher.egress_ssrc_for(source)?;
        let stats = publisher.egress_stream_stats(source)?;
        if !egress_stream_is_active(&stats, now) {
            return None;
        }
        let last_packet_at = stats.last_packet_at?;
        let publisher_epoch = self.publisher_sink_epoch(&publisher.key)?;
        let recipients = self.sender_report_recipients(&publisher.key, source)?;
        let (input, clock) = if let Some(publisher_clock) = publisher_sweep.publisher_clock {
            let rtp_time = if source.is_video() {
                0
            } else {
                let report = self.publisher_sender_report(ssrc, now)?;
                publisher_clock.rtp_time_at(report, now, clock_rate_for_source(source))
            };
            let input = SenderReportInput {
                ssrc,
                ntp_time,
                rtp_time,
                packet_count: stats.packet_count,
                octet_count: stats.octet_count,
            };
            (input, SenderReportClock::Publisher(publisher_clock))
        } else {
            let rtp_time_advance = sender_report_rtp_advance(
                last_packet_at,
                now,
                publisher_sweep.uplink,
                clock_rate_for_source(source),
            );
            let input = SenderReportInput {
                ssrc,
                ntp_time,
                rtp_time: stats.last_rtp_timestamp.wrapping_add(rtp_time_advance),
                packet_count: stats.packet_count,
                octet_count: stats.octet_count,
            };
            (
                input,
                SenderReportClock::Node {
                    uplink: publisher_sweep.uplink,
                },
            )
        };
        Some(SenderReportSourceSweep {
            publisher_handle: publisher_sweep.handle,
            publisher_generation: publisher_sweep.generation,
            publisher: publisher.key.clone(),
            publisher_epoch,
            source,
            input,
            clock,
            snapshot_at: now,
            cached_datagram: None,
            recipients,
        })
    }

    fn sender_report_recipients(
        &self,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> Option<SenderReportRecipients> {
        if source == TrackSource::Mic {
            let upper_sequence = self.sinks.connected_media.receiver_upper_sequence()?;
            return Some(SenderReportRecipients::Broadcast {
                upper_sequence,
                after_sequence: None,
            });
        }
        let upper_key = self
            .sinks
            .wants
            .get(publisher)?
            .last_key_value()
            .map(|(subscriber, _)| subscriber.clone())?;
        Some(SenderReportRecipients::Explicit {
            upper_key,
            after_key: None,
        })
    }

    fn sender_report_source_is_current(&self, source: &SenderReportSourceSweep) -> bool {
        let Some(publisher) = self.sessions.get_handle(source.publisher_handle) else {
            return false;
        };
        if publisher.generation != source.publisher_generation {
            return false;
        }
        if publisher.key != source.publisher {
            return false;
        }
        if !publisher.can_publish(source.source) {
            return false;
        }
        if publisher.egress_ssrc_for(source.source) != Some(source.input.ssrc) {
            return false;
        }
        if !source.publisher_epoch.is_current() {
            return false;
        }
        self.publisher_sink_epoch(&source.publisher)
            .is_some_and(|epoch| epoch == source.publisher_epoch)
    }

    fn next_sender_report_recipient(
        &self,
        source: &mut SenderReportSourceSweep,
    ) -> SenderReportRecipientStep {
        match &mut source.recipients {
            SenderReportRecipients::Broadcast {
                upper_sequence,
                after_sequence,
            } => self.next_broadcast_recipient(*upper_sequence, after_sequence),
            SenderReportRecipients::Explicit {
                upper_key,
                after_key,
            } => self.next_explicit_recipient(&source.publisher, upper_key, after_key),
        }
    }

    fn next_broadcast_recipient(
        &self,
        upper_sequence: u64,
        after_sequence: &mut Option<u64>,
    ) -> SenderReportRecipientStep {
        let Some((sequence, handle)) = self
            .sinks
            .connected_media
            .receiver_after(*after_sequence, upper_sequence)
        else {
            return SenderReportRecipientStep::Exhausted;
        };
        *after_sequence = Some(sequence);
        let Some(subscriber) = self.sessions.get_handle(handle) else {
            return SenderReportRecipientStep::Skip;
        };
        SenderReportRecipientStep::Candidate(subscriber.key.clone())
    }

    fn next_explicit_recipient(
        &self,
        publisher: &SessionKey,
        upper_key: &SessionKey,
        after_key: &mut Option<SessionKey>,
    ) -> SenderReportRecipientStep {
        let Some(subscribers) = self.sinks.wants.get(publisher) else {
            return SenderReportRecipientStep::Exhausted;
        };
        let lower = after_key.as_ref().map_or(Bound::Unbounded, Bound::Excluded);
        let Some((subscriber, _)) = subscribers
            .range((lower, Bound::Included(upper_key)))
            .next()
        else {
            return SenderReportRecipientStep::Exhausted;
        };
        let subscriber = subscriber.clone();
        *after_key = Some(subscriber.clone());
        SenderReportRecipientStep::Candidate(subscriber)
    }

    fn deliver_sender_report_recipient(
        &self,
        source: &mut SenderReportSourceSweep,
        subscriber: &SessionKey,
        now: Instant,
        ntp_time: u64,
    ) {
        if !self.subscriber_wants_source(subscriber, &source.publisher, source.source) {
            return;
        }
        let Some(session) = self.sessions.get(subscriber) else {
            return;
        };
        let Some(handle) = session.quic.as_ref() else {
            return;
        };
        let Some(datagram) = self.sender_report_datagram(source, subscriber, now, ntp_time) else {
            return;
        };
        handle.deliver_sink_rtcp(
            source.publisher.clone(),
            source.publisher_epoch.clone(),
            source.source,
            datagram,
        );
    }

    fn sender_report_datagram(
        &self,
        source: &mut SenderReportSourceSweep,
        subscriber: &SessionKey,
        now: Instant,
        ntp_time: u64,
    ) -> Option<Bytes> {
        if let Some((built_at, datagram)) = &source.cached_datagram
            && *built_at == now
        {
            return Some(datagram.clone());
        }
        let mut input = source.input;
        if !source.source.is_video() {
            input.ntp_time = ntp_time;
            input.rtp_time = input
                .rtp_time
                .wrapping_add(source.ticks_since_snapshot(now));
            let datagram = build_sender_report(&input)
                .expect("sender report snapshot must contain a nonzero SSRC");
            source.cached_datagram = Some((now, datagram.clone()));
            return Some(datagram);
        }
        input.ntp_time = ntp_time;
        match source.clock {
            SenderReportClock::Node { uplink } => {
                let stats = self
                    .sessions
                    .get_handle(source.publisher_handle)?
                    .egress_stream_stats(source.source)?;
                let rtp_time_advance = sender_report_rtp_advance(
                    stats.last_packet_at?,
                    now,
                    uplink,
                    clock_rate_for_source(source.source),
                );
                input.rtp_time = self.sender_report_egress_rtp_time(
                    &source.publisher,
                    subscriber,
                    source.source,
                    stats.last_rtp_timestamp.wrapping_add(rtp_time_advance),
                    rtp_time_advance,
                );
            }
            SenderReportClock::Publisher(clock) => {
                input.rtp_time = self.publisher_clock_egress_report(
                    &source.publisher,
                    subscriber,
                    source.source,
                    clock,
                    now,
                )?;
            }
        }
        Some(
            build_sender_report(&input)
                .expect("sender report snapshot must contain a nonzero SSRC"),
        )
    }

    pub(super) fn publisher_clock_egress_report(
        &self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        source: TrackSource,
        clock: PublisherClock,
        at: Instant,
    ) -> Option<u32> {
        assert!(source.is_video());
        let wants = self.current_sink_wants(publisher, subscriber)?;
        let state = self
            .tracking
            .egress_continuity
            .get(&wants.media_key(source))?;
        let mapping = state.current;
        let report = self.publisher_sender_report(mapping.ingress_ssrc, at)?;
        Some(
            clock
                .rtp_time_at(report, at, clock_rate_for_source(source))
                .wrapping_add(mapping.timestamp_offset),
        )
    }

    pub(super) fn sender_report_egress_rtp_time(
        &self,
        publisher: &SessionKey,
        subscriber: &SessionKey,
        source: TrackSource,
        ingress_rtp_time: u32,
        rtp_time_advance: u32,
    ) -> u32 {
        if !source.is_video() {
            return ingress_rtp_time;
        }
        let Some(wants) = self.current_sink_wants(publisher, subscriber) else {
            return ingress_rtp_time;
        };
        let key = wants.media_key(source);
        let Some(state) = self.tracking.egress_continuity.get(&key) else {
            return ingress_rtp_time;
        };
        state.last_egress_timestamp().wrapping_add(rtp_time_advance)
    }
}
