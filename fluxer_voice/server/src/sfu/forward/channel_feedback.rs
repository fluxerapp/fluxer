// SPDX-License-Identifier: AGPL-3.0-or-later

use super::move_handoff::TAKEOVER_RECEPTION_GRACE;
use super::{
    BWE_ESTIMATE_STALE, Channel, IngestMeta, IngressReceptionObservation, LAYER_RATE_STALE,
    MediaTrackingExpiryPhase, PublisherDownlinkLoss, RtcpDatagram, SessionKey, SubscriberFeedback,
    TrackSource, evict_stale_session_tracking_page, evict_stale_u32_tracking_page,
};
use crate::sfu::ingress_report::PublisherReception;
use crate::sfu::rtcp::keyframe_relay_pli;
use std::time::{Duration, Instant};

const INGRESS_RECEPTION_STALE: Duration = Duration::from_secs(30);

impl Channel {
    pub(super) fn observe_ingress_reception(
        &mut self,
        observation: IngressReceptionObservation,
    ) -> bool {
        let IngressReceptionObservation {
            media_ssrc,
            source,
            sequence,
            timestamp,
            now,
        } = observation;
        if media_ssrc == 0 {
            return false;
        }
        if source == TrackSource::Rtx {
            return false;
        }
        if let Some(reception) = self.feedback.ingress_reception.get_mut(&media_ssrc) {
            let started = !reception.is_active(now, TAKEOVER_RECEPTION_GRACE);
            reception.observe(sequence, timestamp, now);
            return started;
        }
        self.feedback.ingress_reception.insert(
            media_ssrc,
            PublisherReception::new(media_ssrc, source, sequence, timestamp, now),
        );
        true
    }

    pub(super) fn ask_keyframe_for_a_started_stream(
        &mut self,
        publisher: &SessionKey,
        source: TrackSource,
        meta: &IngestMeta,
        frame_start: bool,
        now: Instant,
    ) -> Option<RtcpDatagram> {
        assert!(source.is_video());
        let bound_before_the_stream = self
            .sessions
            .get(publisher)
            .and_then(|session| session.quic_bound_at)
            .filter(|&bound_at| {
                !meta.keyframe && now.saturating_duration_since(bound_at) < TAKEOVER_RECEPTION_GRACE
            });
        let relays = &mut self.tracking.keyframe_pli_last;
        match bound_before_the_stream {
            Some(bound_at) => relays.forget_relay_before(meta.ssrc, bound_at),
            None => relays.forget_relay(meta.ssrc),
        }
        if meta.keyframe && frame_start {
            return None;
        }
        if !self.tracking.keyframe_pli_last.should_relay(meta.ssrc, now) {
            return None;
        }
        if !self.keyframe_awaited(publisher, source, meta.ssrc) {
            return None;
        }
        let session = self.sessions.get(publisher)?;
        let handle = self.publisher_keyframe_handle(session)?;
        let datagram = keyframe_relay_pli(session.base_ssrc, meta.ssrc)?;
        self.tracking.keyframe_pli_last.record_relay(meta.ssrc, now);
        Some(RtcpDatagram::new(handle, datagram))
    }

    pub(super) fn defers_keyframe_request_to_the_stream_start(
        &self,
        media_ssrc: u32,
        now: Instant,
    ) -> bool {
        let receiving = self
            .feedback
            .ingress_reception
            .get(&media_ssrc)
            .is_some_and(|reception| reception.is_active(now, TAKEOVER_RECEPTION_GRACE));
        if receiving {
            return false;
        }
        let Some(session) = self.sessions.get_by_ssrc(media_ssrc) else {
            return false;
        };
        let Some(source) = session
            .source_for_ssrc(media_ssrc)
            .filter(|source| source.is_video())
        else {
            return false;
        };
        self.keyframe_awaited(&session.key, source, media_ssrc)
            || self.watched_by_a_held_arrival(&session.key)
    }

    fn watched_by_a_held_arrival(&self, publisher: &SessionKey) -> bool {
        let Some(moves) = self.tracking.egress_continuity.moves() else {
            return false;
        };
        self.sinks
            .wants
            .get(publisher)
            .is_some_and(|subscribers| subscribers.keys().any(|subscriber| moves.holds(subscriber)))
    }

    fn keyframe_awaited(&self, publisher: &SessionKey, source: TrackSource, ssrc: u32) -> bool {
        if self
            .tracking
            .egress_continuity
            .moves()
            .is_some_and(|moves| moves.awaits_keyframe(ssrc))
        {
            return true;
        }
        let Some(session) = self.sessions.get(publisher) else {
            return false;
        };
        let rid = session
            .has_simulcast(source)
            .then(|| session.layer_rid_for_ssrc(ssrc).map(|(_, rid)| rid))
            .flatten();
        self.video.admitted_video.values().any(|admissions| {
            admissions.get(publisher, source).is_some_and(|admission| {
                !admission.ready && admission.required_rid.as_deref() == rid.as_deref()
            })
        })
    }

    pub(super) fn start_stale_media_tracking_expiry(&mut self, now: Instant) {
        if self.tracking.expiry_phase.is_some() {
            return;
        }
        if now < self.tracking.next_expiry_scan {
            return;
        }
        self.feedback.ingress_reception_expiry_after = None;
        self.tracking.layer_rate_expiry_after = None;
        self.feedback.downlink_expiry_after = None;
        self.tracking.expiry_phase = Some(MediaTrackingExpiryPhase::IngressReception);
        self.tracking.next_expiry_scan = now + LAYER_RATE_STALE;
    }

    pub(super) fn advance_stale_media_tracking_expiry(
        &mut self,
        now: Instant,
        limit: usize,
    ) -> usize {
        assert!(limit > 0);
        match self.tracking.expiry_phase {
            Some(MediaTrackingExpiryPhase::IngressReception) => {
                self.expire_ingress_reception(now, limit)
            }
            Some(MediaTrackingExpiryPhase::LayerRate) => self.expire_layer_rates(now, limit),
            Some(MediaTrackingExpiryPhase::Downlink) => self.expire_downlink(now, limit),
            None => 0,
        }
    }

    fn expire_ingress_reception(&mut self, now: Instant, limit: usize) -> usize {
        let (examined, complete) = evict_stale_u32_tracking_page(
            &mut self.feedback.ingress_reception,
            &mut self.feedback.ingress_reception_expiry_after,
            limit,
            |reception| !reception.is_active(now, INGRESS_RECEPTION_STALE),
        );
        if complete {
            self.tracking.expiry_phase = Some(MediaTrackingExpiryPhase::LayerRate);
        }
        examined
    }

    fn expire_layer_rates(&mut self, now: Instant, limit: usize) -> usize {
        let (examined, complete) = evict_stale_u32_tracking_page(
            &mut self.tracking.layer_rates,
            &mut self.tracking.layer_rate_expiry_after,
            limit,
            |rate| {
                now.checked_duration_since(rate.last_seen)
                    .expect("layer-rate expiry time moved backwards")
                    > LAYER_RATE_STALE
            },
        );
        if complete {
            self.tracking.expiry_phase = Some(MediaTrackingExpiryPhase::Downlink);
        }
        examined
    }

    fn expire_downlink(&mut self, now: Instant, limit: usize) -> usize {
        let (examined, complete) = evict_stale_session_tracking_page(
            &mut self.feedback.downlink,
            &mut self.feedback.downlink_expiry_after,
            limit,
            |estimate| {
                now.checked_duration_since(estimate.last_seen)
                    .expect("downlink estimate expiry time moved backwards")
                    >= BWE_ESTIMATE_STALE
            },
        );
        if complete {
            self.tracking.expiry_phase = None;
        }
        examined
    }

    pub(super) fn observe_publisher_sender_report(
        &mut self,
        publisher: &SessionKey,
        media_ssrc: u32,
        ntp_time: u64,
        rtp_time: u32,
        now: Instant,
    ) {
        let uplink = self.publisher_uplink(publisher);
        if let Some(reception) = self.feedback.ingress_reception.get_mut(&media_ssrc) {
            reception.observe_sender_report(ntp_time, rtp_time, now, uplink);
        }
    }

    pub(super) fn record_downlink_audio_loss(
        &mut self,
        subscriber: &SessionKey,
        feedback: SubscriberFeedback,
        media_ssrc: u32,
        now: Instant,
    ) {
        let SubscriberFeedback::Loss(fraction_lost) = feedback else {
            return;
        };
        assert!(media_ssrc != 0);
        let Some((publisher, source)) =
            self.subscriber_feedback_media_source(subscriber, media_ssrc)
        else {
            return;
        };
        if !source.is_audio() {
            return;
        }
        let Some(session) = self.sessions.get(&publisher) else {
            return;
        };
        if !session_has_audio(session) {
            return;
        }
        self.feedback
            .downlink_audio_loss
            .entry(publisher)
            .or_insert_with(PublisherDownlinkLoss::new)
            .record(subscriber, fraction_lost, now);
    }

    pub(super) fn subscriber_feedback_media_source(
        &self,
        subscriber: &SessionKey,
        media_ssrc: u32,
    ) -> Option<(SessionKey, TrackSource)> {
        let session = self.sessions.get_by_ssrc(media_ssrc)?;
        let source = session.source_for_ssrc(media_ssrc)?;
        if source == TrackSource::Rtx {
            return None;
        }
        if &session.key == subscriber {
            return None;
        }
        if !self.subscriber_wants_source(subscriber, &session.key, source) {
            return None;
        }
        Some((session.key.clone(), source))
    }
}

fn session_has_audio(session: &crate::sfu::session::Session) -> bool {
    if session.ssrcs.audio != 0 {
        return true;
    }
    session.ssrcs.screen_audio != 0
}
