// SPDX-License-Identifier: AGPL-3.0-or-later

use bytes::Bytes;
use fluxer_voice_protocol::rtp::rtcp::{
    FullIntraRequestEntry, ReceiverReportEntry, SenderReportInput, build_ltr_ack, build_nack,
    build_pli, build_remb,
};
use fluxer_voice_protocol::rtp::rtcp_feedback::{
    RtcpFeedbackRef, RtcpFeedbackScratch, RtcpFeedbackVisit, visit_feedback_with_transport_cc,
};
use fluxer_voice_protocol::rtp::rtcp_transport_cc::{
    TransportCcFeedbackRef, TransportCcPacketStatus,
};

pub const SUBSCRIBER_FEEDBACK_MAX: usize = 64;

pub const SUBSCRIBER_REPORTS_MAX: usize = 31;

const _: () = assert!(SUBSCRIBER_FEEDBACK_MAX > 0);
const _: () = assert!(SUBSCRIBER_REPORTS_MAX > 0);

pub fn publisher_remb(sender_ssrc: u32, media_ssrc: u32, bitrate_bps: u32) -> Option<Bytes> {
    if sender_ssrc == 0 {
        return None;
    }
    if media_ssrc == 0 {
        return None;
    }
    if bitrate_bps == 0 {
        return None;
    }
    build_remb(sender_ssrc, media_ssrc, bitrate_bps).ok()
}

pub fn publisher_nack(sender_ssrc: u32, media_ssrc: u32, lost: &[u16]) -> Option<Bytes> {
    if sender_ssrc == 0 {
        return None;
    }
    if media_ssrc == 0 {
        return None;
    }
    if lost.is_empty() {
        return None;
    }
    build_nack(sender_ssrc, media_ssrc, lost).ok()
}

pub fn keyframe_relay_pli(sender_ssrc: u32, media_ssrc: u32) -> Option<Bytes> {
    if sender_ssrc == 0 {
        return None;
    }
    if media_ssrc == 0 {
        return None;
    }
    build_pli(sender_ssrc, media_ssrc).ok()
}

pub fn ltr_ack_feedback(sender_ssrc: u32, media_ssrc: u32, reference_id: u32) -> Option<Bytes> {
    if sender_ssrc == 0 {
        return None;
    }
    if media_ssrc == 0 {
        return None;
    }
    build_ltr_ack(sender_ssrc, media_ssrc, reference_id, None).ok()
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum RtcpRelayRef<'a> {
    PublisherSenderReport {
        reporter_ssrc: u32,
        ntp_time: u64,
        rtp_time: u32,
    },
    KeyframeNeeded {
        reporter_ssrc: u32,
        media_ssrc: u32,
    },
    Nack {
        reporter_ssrc: u32,
        media_ssrc: u32,
        lost: &'a [u16],
    },
    BandwidthEstimate {
        reporter_ssrc: u32,
        media_ssrc: u32,
        bitrate_bps: u32,
    },
    ReceiverLoss {
        reporter_ssrc: u32,
        media_ssrc: u32,
        worst_fraction_lost: u8,
    },
    TransportCc {
        reporter_ssrc: u32,
        base_sequence: u16,
        packet_status_count: u16,
        reference_time_64ms: u32,
        feedback_count: u8,
        statuses: &'a [TransportCcPacketStatus],
    },
    LtrAck {
        reporter_ssrc: u32,
        media_ssrc: u32,
        reference_id: u32,
    },
}

impl RtcpRelayRef<'_> {
    pub fn reporter_ssrc(&self) -> u32 {
        match self {
            RtcpRelayRef::PublisherSenderReport { reporter_ssrc, .. } => *reporter_ssrc,
            RtcpRelayRef::KeyframeNeeded { reporter_ssrc, .. } => *reporter_ssrc,
            RtcpRelayRef::Nack { reporter_ssrc, .. } => *reporter_ssrc,
            RtcpRelayRef::BandwidthEstimate { reporter_ssrc, .. } => *reporter_ssrc,
            RtcpRelayRef::ReceiverLoss { reporter_ssrc, .. } => *reporter_ssrc,
            RtcpRelayRef::TransportCc { reporter_ssrc, .. } => *reporter_ssrc,
            RtcpRelayRef::LtrAck { reporter_ssrc, .. } => *reporter_ssrc,
        }
    }
}

fn worst_loss_report(reports: &[ReceiverReportEntry]) -> Option<&ReceiverReportEntry> {
    assert!(reports.len() <= SUBSCRIBER_REPORTS_MAX);
    let worst = reports.iter().max_by_key(|report| report.fraction_lost);
    if let Some(report) = worst {
        assert!(
            reports
                .iter()
                .any(|item| item.fraction_lost == report.fraction_lost)
        );
    }
    worst
}

#[derive(Clone, Copy, Default)]
struct PendingRemb {
    media_ssrc: u32,
    bitrate_bps: u32,
}

struct SubscriberFeedbackState {
    emitted: usize,
    compound_reporter: u32,
    pending_remb: [PendingRemb; SUBSCRIBER_FEEDBACK_MAX],
    pending_remb_len: usize,
}

impl SubscriberFeedbackState {
    fn new() -> Self {
        Self {
            emitted: 0,
            compound_reporter: 0,
            pending_remb: [PendingRemb::default(); SUBSCRIBER_FEEDBACK_MAX],
            pending_remb_len: 0,
        }
    }

    fn visit<F>(&mut self, visited: RtcpFeedbackVisit<'_>, visitor: &mut F)
    where
        F: FnMut(RtcpRelayRef<'_>),
    {
        match visited {
            RtcpFeedbackVisit::Feedback(item) => self.visit_feedback(item, visitor),
            RtcpFeedbackVisit::TransportCc(feedback) => self.visit_transport_cc(feedback, visitor),
        }
        assert!(self.emitted <= SUBSCRIBER_FEEDBACK_MAX);
        assert!(self.pending_remb_len <= SUBSCRIBER_FEEDBACK_MAX);
    }

    fn visit_transport_cc<F>(&mut self, feedback: TransportCcFeedbackRef<'_>, visitor: &mut F)
    where
        F: FnMut(RtcpRelayRef<'_>),
    {
        assert!(feedback.sender_ssrc != 0);
        assert_eq!(
            feedback.statuses.len(),
            usize::from(feedback.packet_status_count)
        );
        self.remember_reporter(feedback.sender_ssrc);
        self.emit(
            RtcpRelayRef::TransportCc {
                reporter_ssrc: feedback.sender_ssrc,
                base_sequence: feedback.base_sequence,
                packet_status_count: feedback.packet_status_count,
                reference_time_64ms: feedback.reference_time_64ms,
                feedback_count: feedback.feedback_count,
                statuses: feedback.statuses,
            },
            visitor,
        );
    }

    fn visit_feedback<F>(&mut self, item: RtcpFeedbackRef<'_>, visitor: &mut F)
    where
        F: FnMut(RtcpRelayRef<'_>),
    {
        let reporter_ssrc = feedback_reporter_ssrc(&item);
        if reporter_ssrc != 0 {
            self.remember_reporter(reporter_ssrc);
        }
        match item {
            RtcpFeedbackRef::SenderReport(report) => self.emit_sender_report(report, visitor),
            RtcpFeedbackRef::ReceiverReport {
                reporter_ssrc,
                reports,
            } => self.emit_receiver_report(reporter_ssrc, reports, visitor),
            RtcpFeedbackRef::Remb {
                sender_ssrc,
                media_ssrc,
                bitrate_bps,
            } => self.emit_remb(sender_ssrc, media_ssrc, bitrate_bps, visitor),
            RtcpFeedbackRef::Pli {
                sender_ssrc,
                media_ssrc,
            } => {
                self.emit_keyframe_needed(sender_ssrc, media_ssrc, visitor);
            }
            RtcpFeedbackRef::Fir {
                sender_ssrc,
                entries,
            } => self.emit_fir(sender_ssrc, entries, visitor),
            RtcpFeedbackRef::Nack {
                sender_ssrc,
                media_ssrc,
                lost,
            } => self.emit_nack(sender_ssrc, media_ssrc, lost, visitor),
            RtcpFeedbackRef::LtrAck {
                sender_ssrc,
                media_ssrc,
                reference_rtp_timestamp,
                ..
            } => self.emit_ltr_ack(sender_ssrc, media_ssrc, reference_rtp_timestamp, visitor),
            RtcpFeedbackRef::TransportCc { .. } => {
                unreachable!("transport-cc feedback uses the borrowed transport visit")
            }
        }
    }

    fn emit_sender_report<F>(&mut self, report: SenderReportInput, visitor: &mut F)
    where
        F: FnMut(RtcpRelayRef<'_>),
    {
        assert!(report.ssrc != 0);
        self.emit(
            RtcpRelayRef::PublisherSenderReport {
                reporter_ssrc: report.ssrc,
                ntp_time: report.ntp_time,
                rtp_time: report.rtp_time,
            },
            visitor,
        );
    }

    fn emit_receiver_report<F>(
        &mut self,
        reporter_ssrc: u32,
        reports: &[ReceiverReportEntry],
        visitor: &mut F,
    ) where
        F: FnMut(RtcpRelayRef<'_>),
    {
        assert!(reporter_ssrc != 0);
        assert!(reports.len() <= SUBSCRIBER_REPORTS_MAX);
        let Some(worst) = worst_loss_report(reports) else {
            return;
        };
        self.emit(
            RtcpRelayRef::ReceiverLoss {
                reporter_ssrc,
                media_ssrc: worst.source_ssrc,
                worst_fraction_lost: worst.fraction_lost,
            },
            visitor,
        );
    }

    fn emit_remb<F>(&mut self, sender_ssrc: u32, media_ssrc: u32, bitrate_bps: u32, visitor: &mut F)
    where
        F: FnMut(RtcpRelayRef<'_>),
    {
        assert!(media_ssrc != 0);
        assert!(self.pending_remb_len <= self.pending_remb.len());
        if sender_ssrc != 0 {
            self.emit(
                RtcpRelayRef::BandwidthEstimate {
                    reporter_ssrc: sender_ssrc,
                    media_ssrc,
                    bitrate_bps,
                },
                visitor,
            );
            return;
        }
        if self.pending_remb_len >= self.pending_remb.len() {
            return;
        }
        self.pending_remb[self.pending_remb_len] = PendingRemb {
            media_ssrc,
            bitrate_bps,
        };
        self.pending_remb_len += 1;
    }

    fn emit_fir<F>(&mut self, sender_ssrc: u32, entries: &[FullIntraRequestEntry], visitor: &mut F)
    where
        F: FnMut(RtcpRelayRef<'_>),
    {
        assert!(sender_ssrc != 0);
        assert!(entries.len() <= SUBSCRIBER_FEEDBACK_MAX);
        for entry in entries {
            if !self.emit_keyframe_needed(sender_ssrc, entry.media_ssrc, visitor) {
                break;
            }
        }
    }

    fn emit_keyframe_needed<F>(
        &mut self,
        sender_ssrc: u32,
        media_ssrc: u32,
        visitor: &mut F,
    ) -> bool
    where
        F: FnMut(RtcpRelayRef<'_>),
    {
        assert!(sender_ssrc != 0);
        assert!(media_ssrc != 0);
        self.emit(
            RtcpRelayRef::KeyframeNeeded {
                reporter_ssrc: sender_ssrc,
                media_ssrc,
            },
            visitor,
        )
    }

    fn emit_nack<F>(&mut self, sender_ssrc: u32, media_ssrc: u32, lost: &[u16], visitor: &mut F)
    where
        F: FnMut(RtcpRelayRef<'_>),
    {
        assert!(sender_ssrc != 0);
        assert!(media_ssrc != 0);
        self.emit(
            RtcpRelayRef::Nack {
                reporter_ssrc: sender_ssrc,
                media_ssrc,
                lost,
            },
            visitor,
        );
    }

    fn emit_ltr_ack<F>(
        &mut self,
        sender_ssrc: u32,
        media_ssrc: u32,
        reference_id: u32,
        visitor: &mut F,
    ) where
        F: FnMut(RtcpRelayRef<'_>),
    {
        assert!(sender_ssrc != 0);
        assert!(media_ssrc != 0);
        self.emit(
            RtcpRelayRef::LtrAck {
                reporter_ssrc: sender_ssrc,
                media_ssrc,
                reference_id,
            },
            visitor,
        );
    }

    fn remember_reporter(&mut self, reporter_ssrc: u32) {
        assert!(reporter_ssrc != 0);
        assert!(self.emitted <= SUBSCRIBER_FEEDBACK_MAX);
        if self.compound_reporter != 0 {
            return;
        }
        self.compound_reporter = reporter_ssrc;
    }

    fn emit<F>(&mut self, relay: RtcpRelayRef<'_>, visitor: &mut F) -> bool
    where
        F: FnMut(RtcpRelayRef<'_>),
    {
        assert!(self.emitted <= SUBSCRIBER_FEEDBACK_MAX);
        if self.emitted >= SUBSCRIBER_FEEDBACK_MAX {
            return false;
        }
        visitor(relay);
        self.emitted += 1;
        assert!(self.emitted <= SUBSCRIBER_FEEDBACK_MAX);
        true
    }

    fn flush_pending_remb<F>(&mut self, visitor: &mut F)
    where
        F: FnMut(RtcpRelayRef<'_>),
    {
        assert!(self.pending_remb_len <= self.pending_remb.len());
        assert!(self.emitted <= SUBSCRIBER_FEEDBACK_MAX);
        if self.compound_reporter == 0 {
            return;
        }
        for index in 0..self.pending_remb_len {
            let pending = self.pending_remb[index];
            assert!(pending.media_ssrc != 0);
            if !self.emit(
                RtcpRelayRef::BandwidthEstimate {
                    reporter_ssrc: self.compound_reporter,
                    media_ssrc: pending.media_ssrc,
                    bitrate_bps: pending.bitrate_bps,
                },
                visitor,
            ) {
                break;
            }
        }
    }
}

fn feedback_reporter_ssrc(item: &RtcpFeedbackRef<'_>) -> u32 {
    match item {
        RtcpFeedbackRef::SenderReport(report) => report.ssrc,
        RtcpFeedbackRef::ReceiverReport { reporter_ssrc, .. } => *reporter_ssrc,
        RtcpFeedbackRef::Remb { sender_ssrc, .. } => *sender_ssrc,
        RtcpFeedbackRef::Pli { sender_ssrc, .. } => *sender_ssrc,
        RtcpFeedbackRef::Fir { sender_ssrc, .. } => *sender_ssrc,
        RtcpFeedbackRef::Nack { sender_ssrc, .. } => *sender_ssrc,
        RtcpFeedbackRef::LtrAck { sender_ssrc, .. } => *sender_ssrc,
        RtcpFeedbackRef::TransportCc { .. } => 0,
    }
}

pub fn visit_subscriber_feedback<F>(
    datagram: &[u8],
    scratch: &mut RtcpFeedbackScratch,
    mut visitor: F,
) -> Result<usize, fluxer_voice_protocol::rtp::VoiceRtpError>
where
    F: FnMut(RtcpRelayRef<'_>),
{
    let mut state = SubscriberFeedbackState::new();
    visit_feedback_with_transport_cc(datagram, scratch, |visited| {
        state.visit(visited, &mut visitor);
    })?;
    state.flush_pending_remb(&mut visitor);
    Ok(state.emitted)
}
