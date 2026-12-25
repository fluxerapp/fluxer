// SPDX-License-Identifier: AGPL-3.0-or-later

use super::{
    Channel, ChannelMetrics, EGRESS_STREAM_IDLE_GRACE, PublisherRecoveryTick, SessionHandle,
    SessionKey, tick_publisher_recovery,
};
use crate::sfu::session::VIDEO_LAYERS_MAX;
use crate::sfu::transport_quic::QuicHandle;
use fluxer_voice_protocol::rtp::rtcp::{ReceiverReportEntry, build_receiver_report};
use fluxer_voice_protocol::rtp::rtcp_transport_cc::TransportCcReceiver;
use std::collections::HashMap;
use std::time::Instant;

const RECEIVER_REPORT_ENTRIES_MAX: usize = 4 + VIDEO_LAYERS_MAX * 2;

pub(super) struct ReceiverReportSweep {
    publisher_upper_sequence: u64,
    publisher_after_sequence: Option<u64>,
}

pub(super) struct PublisherFeedbackSweep {
    publisher_upper_sequence: u64,
    publisher_after_sequence: Option<u64>,
}

impl ReceiverReportSweep {
    fn new(publisher_upper_sequence: u64) -> Self {
        Self {
            publisher_upper_sequence,
            publisher_after_sequence: None,
        }
    }
}

impl PublisherFeedbackSweep {
    fn new(publisher_upper_sequence: u64) -> Self {
        Self {
            publisher_upper_sequence,
            publisher_after_sequence: None,
        }
    }
}

impl Channel {
    pub(super) fn start_receiver_report_sweep(&mut self) {
        if self.maintenance.receiver_report_sweep.is_some() {
            return;
        }
        let Some(publisher_upper_sequence) = self.sinks.connected_media.connected_upper_sequence()
        else {
            return;
        };
        self.maintenance.receiver_report_sweep =
            Some(ReceiverReportSweep::new(publisher_upper_sequence));
    }

    pub(super) fn advance_receiver_report_sweep(&mut self, now: Instant, limit: usize) -> usize {
        assert!(limit > 0);
        let Some(mut sweep) = self.maintenance.receiver_report_sweep.take() else {
            return 0;
        };
        let mut examined = 0usize;
        while examined < limit {
            let Some((sequence, publisher_handle)) = self.sinks.connected_media.connected_after(
                sweep.publisher_after_sequence,
                sweep.publisher_upper_sequence,
            ) else {
                return examined;
            };
            sweep.publisher_after_sequence = Some(sequence);
            self.enqueue_receiver_report(publisher_handle, now);
            examined += 1;
        }
        self.maintenance.receiver_report_sweep = Some(sweep);
        examined
    }

    fn enqueue_receiver_report(&mut self, publisher_handle: SessionHandle, now: Instant) {
        let Channel {
            sessions, feedback, ..
        } = self;
        let Some(publisher) = sessions.get_handle(publisher_handle) else {
            return;
        };
        let Some(handle) = publisher.quic.clone() else {
            return;
        };
        let corroborated_loss = feedback
            .downlink_audio_loss
            .get_mut(&publisher.key)
            .map_or(0, |loss| loss.corroborated_loss(now));
        let mut entries = Vec::with_capacity(RECEIVER_REPORT_ENTRIES_MAX);
        for media_ssrc in publisher.ingress_media_ssrcs() {
            let Some(entry) = active_receiver_report_entry(ActiveReceiverReportEntry {
                publisher,
                feedback,
                media_ssrc,
                corroborated_loss,
                now,
            }) else {
                continue;
            };
            assert!(entries.len() < RECEIVER_REPORT_ENTRIES_MAX);
            entries.push(entry);
        }
        if entries.is_empty() {
            return;
        }
        if let Ok(datagram) = build_receiver_report(publisher.base_ssrc, &entries) {
            handle.deliver_rtcp(datagram);
        }
    }

    pub(super) fn start_publisher_feedback_sweep(&mut self) {
        if self.maintenance.publisher_feedback_sweep.is_some() {
            return;
        }
        let Some(publisher_upper_sequence) = self.sinks.connected_media.connected_upper_sequence()
        else {
            return;
        };
        self.maintenance.publisher_feedback_sweep =
            Some(PublisherFeedbackSweep::new(publisher_upper_sequence));
    }

    pub(super) fn advance_publisher_feedback_sweep(
        &mut self,
        now: Instant,
        metrics: &mut ChannelMetrics,
        limit: usize,
    ) -> usize {
        assert!(limit > 0);
        let Some(mut sweep) = self.maintenance.publisher_feedback_sweep.take() else {
            return 0;
        };
        let mut examined = 0usize;
        while examined < limit {
            let Some((sequence, publisher_handle)) = self.sinks.connected_media.connected_after(
                sweep.publisher_after_sequence,
                sweep.publisher_upper_sequence,
            ) else {
                return examined;
            };
            sweep.publisher_after_sequence = Some(sequence);
            examined += 1;
            self.deliver_publisher_feedback(publisher_handle, metrics, now);
        }
        self.maintenance.publisher_feedback_sweep = Some(sweep);
        examined
    }

    fn deliver_publisher_feedback(
        &mut self,
        publisher_handle: SessionHandle,
        metrics: &mut ChannelMetrics,
        now: Instant,
    ) {
        let Channel {
            sessions,
            feedback,
            tracking,
            ..
        } = self;
        let Some(session) = sessions.get_handle(publisher_handle) else {
            return;
        };
        let Some(handle) = session.quic.as_ref() else {
            return;
        };
        deliver_pending_transport_cc_feedback(
            &mut feedback.transport_cc,
            &session.key,
            session.base_ssrc,
            handle,
            now,
        );
        let Some(state) = feedback.nacks.get_mut(&session.key) else {
            return;
        };
        tick_publisher_recovery(PublisherRecoveryTick {
            publisher: &session.key,
            sender_ssrc: session.base_ssrc,
            handle,
            state,
            keyframe_pli_last: &mut tracking.keyframe_pli_last,
            metrics,
            now,
        });
    }
}

struct ActiveReceiverReportEntry<'a> {
    publisher: &'a crate::sfu::session::Session,
    feedback: &'a mut super::ChannelFeedbackCongestion,
    media_ssrc: u32,
    corroborated_loss: u8,
    now: Instant,
}

fn active_receiver_report_entry(
    request: ActiveReceiverReportEntry<'_>,
) -> Option<ReceiverReportEntry> {
    let ActiveReceiverReportEntry {
        publisher,
        feedback,
        media_ssrc,
        corroborated_loss,
        now,
    } = request;
    let source = publisher.source_for_ssrc(media_ssrc)?;
    if !publisher.can_publish(source) {
        return None;
    }
    let reception = feedback.ingress_reception.get_mut(&media_ssrc)?;
    if !reception.is_active(now, EGRESS_STREAM_IDLE_GRACE) {
        return None;
    }
    let mut entry = reception.build_report_entry(now);
    if source.is_audio() {
        entry.fraction_lost = entry.fraction_lost.max(corroborated_loss);
    }
    Some(entry)
}

pub(super) fn deliver_transport_cc_feedback(
    receiver: &mut TransportCcReceiver,
    sender_ssrc: u32,
    handle: &QuicHandle,
    now: Instant,
) {
    let Some(feedback) = receiver.build_feedback(sender_ssrc, now) else {
        return;
    };
    handle.deliver_rtcp(feedback.into_bytes());
}

fn deliver_pending_transport_cc_feedback(
    receivers: &mut HashMap<SessionKey, TransportCcReceiver>,
    publisher: &SessionKey,
    sender_ssrc: u32,
    handle: &QuicHandle,
    now: Instant,
) {
    let Some(receiver) = receivers.get_mut(publisher) else {
        return;
    };
    while receiver.has_feedback() {
        let before = receiver.feedback_len();
        deliver_transport_cc_feedback(receiver, sender_ssrc, handle, now);
        if receiver.feedback_len() >= before {
            return;
        }
    }
}
