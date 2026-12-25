// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::time::Instant;

use crate::sfu::dave_seal::DaveSealAdmit;
use crate::sfu::session::{Session, TrackSource};
use crate::sfu::session_table::{SessionHandle, SessionTable};

use super::{
    Channel, ChannelGraph, ChannelMetrics, ChannelVideoAllocation, DeferredEgress,
    EgressPacketRequest, EgressPayloadView, FORWARD_FANOUT_PAGE_MAX, ForwardFanoutContinuation,
    ForwardFanoutPage, ForwardFanoutScratch, ForwardingRidQuery, LayerView, PreparedVideoAdmission,
    PreparedVideoAdmissionCancel, PreviousCodecIngress, PublisherEgressParams, RtcpDatagram,
    SessionKey, SessionMediaKey, SubscriberEgressRequest, SubscriberVideoAdmissions,
    VideoAdmissionDecision, VideoAdmissionPacket, build_egress_packet,
    cancel_prepared_video_admission, forwarding_rid_for, prepare_video_admission_packet,
    publisher_egress_params, recovery_video_admission, sink_media_epoch_of,
    subscriber_egress_media,
};

impl ChannelGraph {
    pub(crate) fn continue_forward_payload_fanout(
        &mut self,
        continuation: ForwardFanoutContinuation,
        scratch: ForwardFanoutScratch<'_>,
        now: Instant,
    ) -> ForwardFanoutPage {
        self.continue_forward_payload_fanout_with_rtcp(continuation, None, scratch, now)
    }

    pub(super) fn continue_forward_payload_fanout_with_rtcp(
        &mut self,
        mut continuation: ForwardFanoutContinuation,
        publisher_rtcp: Option<RtcpDatagram>,
        scratch: ForwardFanoutScratch<'_>,
        now: Instant,
    ) -> ForwardFanoutPage {
        let ForwardFanoutScratch {
            egress,
            subscribers,
        } = scratch;
        subscribers.clear();
        if !continuation.publisher_epoch.is_current() {
            return stopped_page(publisher_rtcp, egress);
        }
        let Some(entry) = self.channels.get_mut(continuation.channel.as_ref()) else {
            return stopped_page(publisher_rtcp, egress);
        };
        let Some(broadcast_mic) = entry.validate_fanout_continuation(&continuation) else {
            return stopped_page(publisher_rtcp, egress);
        };
        let Some(progress) = entry.traverse_fanout_targets(
            &continuation.range,
            &continuation.publisher,
            subscribers,
        ) else {
            return stopped_page(publisher_rtcp, egress);
        };
        let egress = entry.assemble_fanout_egress(
            &continuation,
            subscribers,
            broadcast_mic,
            &mut self.metrics,
            egress,
            now,
        );
        if !egress.is_empty() && !continuation.egress_recorded {
            entry.record_fanout_egress(&continuation);
            continuation.egress_recorded = true;
        }
        let continuation = entry.advance_fanout(continuation, progress);
        ForwardFanoutPage {
            egress,
            publisher_rtcp,
            continuation,
        }
    }
}

fn stopped_page(
    publisher_rtcp: Option<RtcpDatagram>,
    mut egress: Vec<DeferredEgress>,
) -> ForwardFanoutPage {
    egress.clear();
    ForwardFanoutPage {
        egress,
        publisher_rtcp,
        continuation: None,
    }
}

struct FanoutAdmissionCancel<'a> {
    admitted_video: &'a mut HashMap<SessionKey, SubscriberVideoAdmissions>,
    sessions: &'a SessionTable,
    continuation: &'a ForwardFanoutContinuation,
    subscriber: &'a SessionKey,
    admission: Option<PreparedVideoAdmission>,
}

impl Channel {
    fn validate_fanout_continuation(
        &self,
        continuation: &ForwardFanoutContinuation,
    ) -> Option<bool> {
        let broadcast_mic = continuation.range.is_broadcast();
        let publisher = self.sessions.get_handle(continuation.publisher_handle)?;
        if publisher.key != continuation.publisher {
            return None;
        }
        if publisher.generation != continuation.publisher_generation {
            return None;
        }
        if !publisher.can_publish(continuation.source) {
            return None;
        }
        if self.expected_fanout_params(publisher, continuation) != Some(continuation.params) {
            return None;
        }
        if (continuation.source == TrackSource::Mic) != broadcast_mic {
            return None;
        }
        if !broadcast_mic && self.sinks.layers_pending.contains(&continuation.publisher) {
            return None;
        }
        if !self.current_ingress_rid_matches(publisher, continuation) {
            return None;
        }
        Some(broadcast_mic)
    }

    fn expected_fanout_params(
        &self,
        publisher: &Session,
        continuation: &ForwardFanoutContinuation,
    ) -> Option<PublisherEgressParams> {
        let current = publisher_egress_params(
            publisher,
            continuation.source,
            continuation.ingress_rid.as_deref(),
        )?;
        if !continuation.params.previous_codec {
            return Some(current);
        }
        let previous = self
            .previous_codecs
            .get(&continuation.publisher)?
            .media_ingress(
                continuation.publisher_generation,
                continuation.meta.ssrc,
                continuation.meta.payload_type,
                continuation.ingress_at,
            )?;
        match previous {
            PreviousCodecIngress::Forward(codec) => Some(current.with_previous_codec(Some(codec))),
            PreviousCodecIngress::Drop => None,
        }
    }

    fn current_ingress_rid_matches(
        &self,
        publisher: &Session,
        continuation: &ForwardFanoutContinuation,
    ) -> bool {
        if !continuation.source.is_video() {
            return true;
        }
        let current_rid = publisher
            .has_simulcast(continuation.source)
            .then_some(publisher)
            .and_then(|session| session.layer_rid_for_ssrc(continuation.meta.ssrc))
            .map(|(_, rid)| rid);
        current_rid == continuation.ingress_rid
    }

    fn assemble_fanout_egress(
        &mut self,
        continuation: &ForwardFanoutContinuation,
        subscribers: &mut Vec<SessionHandle>,
        broadcast_mic: bool,
        metrics: &mut ChannelMetrics,
        mut egress: Vec<DeferredEgress>,
        now: Instant,
    ) -> Vec<DeferredEgress> {
        assert!(subscribers.len() <= FORWARD_FANOUT_PAGE_MAX);
        egress.clear();
        for handle in subscribers.drain(..) {
            if let Some(deferred) =
                self.build_fanout_egress(continuation, handle, broadcast_mic, metrics, now)
            {
                assert!(egress.len() < FORWARD_FANOUT_PAGE_MAX);
                egress.push(deferred);
            }
        }
        egress
    }

    fn build_fanout_egress(
        &mut self,
        continuation: &ForwardFanoutContinuation,
        handle: SessionHandle,
        broadcast_mic: bool,
        metrics: &mut ChannelMetrics,
        now: Instant,
    ) -> Option<DeferredEgress> {
        if handle == continuation.publisher_handle {
            return None;
        }
        if continuation.params.previous_codec
            && self.sessions.get_handle(handle).is_none_or(|subscriber| {
                subscriber
                    .subscriber_payload_type(continuation.source, continuation.params.codec)
                    .is_none()
            })
        {
            return None;
        }
        let seal = if continuation.source.sealed_by_call_group() {
            self.admit_dave_seal(
                handle,
                continuation.publisher_handle,
                continuation.seal_generation,
                now,
            )
        } else {
            DaveSealAdmit::PASS
        };
        if seal.sweep
            && let Some(subscriber) = self
                .sessions
                .get_handle(handle)
                .map(|session| session.key.clone())
        {
            self.request_pending_admission_keyframes(&subscriber, now);
        }
        if !seal.forward {
            return None;
        }
        self.commit_fanout_layer_switch(continuation, handle);
        let sessions = &self.sessions;
        let publisher = sessions.get_handle(continuation.publisher_handle)?;
        let subscriber = sessions.get_handle(handle)?;
        let subscriber_wants = self
            .sinks
            .wants
            .get(&continuation.publisher)
            .and_then(|subscribers| subscribers.get(&subscriber.key));
        if !broadcast_mic && !subscriber_wants.is_some_and(|wants| wants.wants(continuation.source))
        {
            return None;
        }
        if !subscriber.can_receive() {
            return None;
        }
        if subscriber_wants
            .is_some_and(|wants| !wants.handles_match(continuation.publisher_handle, handle))
        {
            return None;
        }
        let media_key =
            SessionMediaKey::new(continuation.publisher_handle, handle, continuation.source);
        if !self.forwarding_rid_matches(continuation, publisher, media_key) {
            self.request_held_delta_keyframe(continuation, handle, now);
            return None;
        }
        let ChannelVideoAllocation {
            admitted_video,
            egress,
            next_admission_attempt_id,
            ..
        } = &mut self.video;
        let admission_decision = if continuation.recovery_only {
            recovery_video_admission(
                admitted_video,
                VideoAdmissionPacket {
                    subscriber: &subscriber.key,
                    publisher: &continuation.publisher,
                    source: continuation.source,
                    ingress_rid: continuation.ingress_rid.as_deref(),
                    meta: &continuation.meta,
                    frame_start: false,
                },
            )
        } else if continuation.source.is_video() {
            prepare_video_admission_packet(
                admitted_video,
                next_admission_attempt_id,
                VideoAdmissionPacket {
                    subscriber: &subscriber.key,
                    publisher: &continuation.publisher,
                    source: continuation.source,
                    ingress_rid: continuation.ingress_rid.as_deref(),
                    meta: &continuation.meta,
                    frame_start: continuation
                        .video_frame_start
                        .expect("video frame boundary was observed"),
                },
            )
        } else {
            VideoAdmissionDecision::Admitted
        };
        let admission = match admission_decision {
            VideoAdmissionDecision::Rejected => {
                self.request_held_delta_keyframe(continuation, handle, now);
                return None;
            }
            VideoAdmissionDecision::Admitted => None,
            VideoAdmissionDecision::Pending(prepared) => Some(prepared),
        };
        let Some(subscriber_media) = subscriber_egress_media(SubscriberEgressRequest {
            subscriber,
            source: continuation.source,
            publisher_codec: continuation.params.codec,
            payload: EgressPayloadView::OwnedRef(&continuation.payload),
            red_primary_offset: continuation.red_primary_offset,
            strip_red: continuation.red_primary_offset.is_some()
                && self.feedback.downlink.get(&handle).is_some_and(|downlink| {
                    downlink.audio_red.strips()
                        || downlink.needs_primary_audio(egress.conserve_audio, now)
                }),
        }) else {
            metrics.record_codec_mapping_drop();
            Self::cancel_fanout_admission(FanoutAdmissionCancel {
                admitted_video,
                sessions,
                continuation,
                subscriber: &subscriber.key,
                admission,
            });
            return None;
        };
        let sink_media_epoch = sink_media_epoch_of(subscriber_wants, continuation.source);
        let routed = build_egress_packet(EgressPacketRequest {
            downlink: &mut self.feedback.downlink,
            continuity: &mut self.tracking.egress_continuity,
            ceiling: self.feedback.bitrate_ceiling_bps,
            publisher,
            publisher_epoch: &continuation.publisher_epoch,
            sink_media_epoch: &sink_media_epoch,
            subscriber,
            subscriber_handle: handle,
            media_key,
            source: continuation.source,
            admission,
            meta: &continuation.meta,
            recovery_only: continuation.recovery_only,
            keyframe_start: continuation.meta.keyframe
                && continuation.video_frame_start == Some(true),
            payload: subscriber_media.payload,
            params: continuation.params,
            subscriber_payload_type: subscriber_media.payload_type,
            now,
        });
        let Some(routed) = routed else {
            Self::cancel_fanout_admission(FanoutAdmissionCancel {
                admitted_video,
                sessions,
                continuation,
                subscriber: &subscriber.key,
                admission,
            });
            return None;
        };
        Some(DeferredEgress::new(
            routed.packet,
            routed.subscriber_quic.clone(),
            continuation.ingress_rid.clone(),
        ))
    }

    fn forwarding_rid_matches(
        &self,
        continuation: &ForwardFanoutContinuation,
        publisher: &Session,
        media_key: SessionMediaKey,
    ) -> bool {
        let Some(ingress_rid) = &continuation.ingress_rid else {
            return true;
        };
        let view = self
            .sessions
            .get_handle(media_key.subscriber)
            .map_or(LayerView::Primary, |subscriber| {
                publisher.video_view(continuation.source, subscriber)
            });
        let forwarding = forwarding_rid_for(ForwardingRidQuery {
            layer_switch: &self.video.layer_switch,
            publisher,
            media_key,
            layers_pending: false,
            source: continuation.source,
            view,
        });
        forwarding.as_deref() == Some(ingress_rid.as_ref())
    }

    fn cancel_fanout_admission(request: FanoutAdmissionCancel<'_>) {
        let FanoutAdmissionCancel {
            admitted_video,
            sessions,
            continuation,
            subscriber,
            admission,
        } = request;
        let Some(admission) = admission else {
            return;
        };
        assert!(cancel_prepared_video_admission(
            PreparedVideoAdmissionCancel {
                admitted_video,
                sessions,
                subscriber,
                publisher: &continuation.publisher,
                source: continuation.source,
                attempt_id: admission.attempt_id,
            }
        ));
    }

    fn record_fanout_egress(&mut self, continuation: &ForwardFanoutContinuation) {
        let session = self
            .sessions
            .get_handle_mut(continuation.publisher_handle)
            .expect("validated fanout publisher must remain present");
        session.record_egress(
            continuation.source,
            u32::try_from(continuation.payload.len())
                .expect("bounded forwarded payload length must fit u32"),
            continuation.meta.timestamp,
            continuation.ingress_at,
        );
    }
}
