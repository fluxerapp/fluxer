// SPDX-License-Identifier: AGPL-3.0-or-later

use super::{
    Channel, LtrAckOutcome, PublisherMediaKey, PublisherSequenceObservation, SessionKey,
    video_source_for_ssrc,
};
use crate::sfu::nack_rtx::{
    PublisherNackOutcome, PublisherRecoveryRoute, SubscriberRecoveryBatch,
    SubscriberRecoveryOutcome,
};
use std::time::{Duration, Instant};

impl Channel {
    pub(super) fn record_ltr_ack(
        &mut self,
        subscriber: &SessionKey,
        media_ssrc: u32,
        reference_id: u32,
        now: Instant,
    ) -> Option<LtrAckOutcome> {
        let (publisher, source) = {
            let session = self.sessions.get_by_ssrc(media_ssrc)?;
            let source = video_source_for_ssrc(session, media_ssrc)?;
            (session.key.clone(), source)
        };
        if &publisher == subscriber {
            return None;
        }
        if !self.subscriber_wants_source(subscriber, &publisher, source) {
            return None;
        }
        let key = PublisherMediaKey {
            publisher: publisher.clone(),
            source,
        };
        let common_reference =
            self.feedback
                .ltr_acks
                .get_mut(&key)?
                .observe(subscriber, reference_id, now)?;
        Some(LtrAckOutcome {
            publisher,
            reference_id: common_reference,
        })
    }

    pub(super) fn observe_publisher_sequence(
        &mut self,
        observation: PublisherSequenceObservation<'_>,
    ) -> PublisherNackOutcome {
        let PublisherSequenceObservation {
            publisher,
            media_ssrc,
            packet,
            now,
            lost_sequences,
        } = observation;
        self.feedback
            .nacks
            .entry(publisher.clone())
            .or_default()
            .observe_at(media_ssrc, packet, now, lost_sequences)
    }

    pub(super) fn recover_publisher_packet(
        &mut self,
        publisher: &SessionKey,
        media_ssrc: u32,
        sequence: u16,
        now: Instant,
    ) -> PublisherRecoveryRoute {
        let Some(state) = self.feedback.nacks.get_mut(publisher) else {
            return PublisherRecoveryRoute::Broadcast;
        };
        state.recover(media_ssrc, sequence);
        state.take_recovery_route(media_ssrc, sequence, now)
    }

    pub(super) fn record_subscriber_recovery(
        &mut self,
        publisher: &SessionKey,
        batch: SubscriberRecoveryBatch<'_>,
        relay: &mut [u16],
    ) -> SubscriberRecoveryOutcome {
        let Some(state) = self.feedback.nacks.get_mut(publisher) else {
            return SubscriberRecoveryOutcome::default();
        };
        state.record_subscriber_recovery(batch, relay)
    }

    pub(super) fn observe_session_rtt(&mut self, key: &SessionKey, rtt: Duration) {
        self.feedback.history.observe_round_trip(key, rtt);
        if let Some(state) = self.feedback.nacks.get_mut(key) {
            state.set_round_trip_time(rtt);
        }
    }
}
