// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

pub(super) fn build_publisher_recovery(
    channel: &mut Channel,
    publisher: &SessionKey,
    meta: &IngestMeta,
    now: Instant,
) -> Option<(RtcpDatagram, PublisherNackAction)> {
    let (sender_ssrc, handle) = {
        let session = channel.sessions.get(publisher)?;
        (session.base_ssrc, session.quic.clone()?)
    };
    let mut lost = [0u16; PUBLISHER_NACK_BATCH_MAX];
    let outcome = channel.observe_publisher_sequence(PublisherSequenceObservation {
        publisher,
        media_ssrc: meta.ssrc,
        packet: PublisherPacket {
            sequence: meta.sequence,
            reliable_keyframe: meta.keyframe,
            keyframe_start: meta.keyframe_start,
            marker: meta.marker,
        },
        now,
        lost_sequences: &mut lost,
    });
    match outcome.action {
        PublisherNackAction::None => None,
        PublisherNackAction::Nack => {
            assert!(outcome.lost_len > 0);
            let datagram =
                publisher_nack(sender_ssrc, outcome.media_ssrc, &lost[..outcome.lost_len])?;
            Some((
                RtcpDatagram::nack(handle, datagram, outcome.lost_len),
                outcome.action,
            ))
        }
        PublisherNackAction::KeyframeNeeded(_) => {
            let datagram = keyframe_relay_pli(sender_ssrc, outcome.media_ssrc)?;
            Some((RtcpDatagram::new(handle, datagram), outcome.action))
        }
    }
}

impl Channel {
    pub(super) fn request_bound_publisher_keyframes(
        &mut self,
        publisher: &SessionKey,
        now: Instant,
    ) {
        let Some(subscribers) = self.sinks.wants.get(publisher) else {
            return;
        };
        let mut awaiting = Vec::with_capacity(subscribers.len());
        for subscriber in subscribers.keys() {
            let Some(admissions) = self.video.admitted_video.get(subscriber) else {
                continue;
            };
            if (0..admissions.len())
                .filter_map(|index| admissions.priority_entry(index))
                .any(|admission| !admission.ready && admission.publisher == *publisher)
            {
                awaiting.push(subscriber.clone());
            }
        }
        for subscriber in &awaiting {
            self.ask_pending_admission_keyframes(
                subscriber,
                now,
                PendingKeyframeAsk::Publisher(publisher),
            );
        }
    }

    pub(super) fn request_held_delta_keyframe(
        &mut self,
        continuation: &ForwardFanoutContinuation,
        subscriber_handle: SessionHandle,
        now: Instant,
    ) {
        if !continuation.source.is_video()
            || continuation.recovery_only
            || continuation.meta.keyframe
            || continuation.video_frame_start != Some(true)
        {
            return;
        }
        let Some(subscriber) = self.sessions.get_handle(subscriber_handle) else {
            return;
        };
        let awaiting = self
            .video
            .admitted_video
            .get(&subscriber.key)
            .and_then(|admissions| admissions.get(&continuation.publisher, continuation.source))
            .is_some_and(|admission| !admission.ready);
        if !awaiting {
            return;
        }
        let subscriber = subscriber.key.clone();
        self.ask_pending_admission_keyframes(&subscriber, now, PendingKeyframeAsk::RepeatOnly);
    }
}

pub(super) struct PublisherRecoveryTick<'a> {
    pub(super) publisher: &'a SessionKey,
    pub(super) sender_ssrc: u32,
    pub(super) handle: &'a QuicHandle,
    pub(super) state: &'a mut PublisherNackState,
    pub(super) keyframe_pli_last: &'a mut KeyframePliTracker,
    pub(super) metrics: &'a mut ChannelMetrics,
    pub(super) now: Instant,
}

pub(super) fn tick_publisher_recovery(tick: PublisherRecoveryTick<'_>) {
    let PublisherRecoveryTick {
        publisher,
        sender_ssrc,
        handle,
        state,
        keyframe_pli_last,
        metrics,
        now,
    } = tick;
    let mut lost = [0u16; PUBLISHER_NACK_BATCH_MAX];
    for _ in 0..PUBLISHER_NACK_TICK_OUTCOMES_MAX {
        let outcome = state.next_due(now, &mut lost);
        match outcome.action {
            PublisherNackAction::None => break,
            PublisherNackAction::Nack => {
                if let Some(datagram) =
                    publisher_nack(sender_ssrc, outcome.media_ssrc, &lost[..outcome.lost_len])
                {
                    metrics.record_publisher_nack(outcome.lost_len);
                    handle.deliver_rtcp(datagram);
                }
            }
            PublisherNackAction::KeyframeNeeded(reason) => {
                trace_publisher_recovery_escalation(publisher, outcome.media_ssrc, reason);
                if !keyframe_pli_last.should_relay(outcome.media_ssrc, now) {
                    continue;
                }
                let Some(datagram) = keyframe_relay_pli(sender_ssrc, outcome.media_ssrc) else {
                    continue;
                };
                keyframe_pli_last.record_relay(outcome.media_ssrc, now);
                metrics.record_publisher_recovery_keyframe_request();
                handle.deliver_rtcp(datagram);
            }
        }
    }
}

pub(super) fn trace_publisher_recovery_escalation(
    publisher: &SessionKey,
    media_ssrc: u32,
    reason: PublisherNackEscalation,
) {
    tracing::debug!(
        publisher_user_id = publisher.user_id.as_ref(),
        publisher_session_id = publisher.session_id.as_ref(),
        media_ssrc,
        reason = reason.as_str(),
        "publisher packet recovery escalated to keyframe"
    );
}

pub(super) fn trace_rtx_drop(
    channel: &str,
    publisher: &SessionKey,
    meta: &IngestMeta,
    outcome: &'static str,
) {
    tracing::debug!(
        channel_id = channel,
        publisher_user_id = publisher.user_id.as_ref(),
        publisher_session_id = publisher.session_id.as_ref(),
        rtx_ssrc = meta.ssrc,
        payload_type = meta.payload_type,
        sequence = meta.sequence,
        outcome,
        "rtx packet dropped"
    );
}
