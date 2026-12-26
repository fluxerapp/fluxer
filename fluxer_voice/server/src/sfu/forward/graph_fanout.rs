// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;
use std::time::Instant;

use fluxer_voice_protocol::media_contract::{
    RTP_AUDIO_RED_PAYLOAD_TYPE, RTP_REPAIRED_RID_EXTENSION_ID, RTP_RID_EXTENSION_ID,
};
use fluxer_voice_protocol::rtp::audio_voice_activity;
use fluxer_voice_protocol::rtp::red::audio_red_primary_offset;
use fluxer_voice_protocol::video_rtp::codec::VideoRtpCodec;

use crate::sfu::ingress_limit::IngressDecision;
use crate::sfu::metrics::IngressDropReason;
use crate::sfu::nack_rtx::{PublisherNackAction, PublisherRecoveryRoute};
use crate::sfu::session::{MediaCodec, Session, TrackSource};

use super::channel_audio_forward::MicAdmission;
use super::{
    Channel, ChannelGraph, ChannelMetrics, DeferredEgressCompletion, EgressPayloadView,
    ForwardFanoutContinuation, ForwardFanoutPage, ForwardFanoutRange, ForwardFanoutScratch,
    ForwardFanoutStart, ForwardPayloadRequest, HistoryPacket, IngestMeta, IngressCharge,
    IngressReceptionObservation, LtrAckAggregator, MediaIngressCharge, MediaRateObservation,
    PreviousCodecIngress, PublisherMediaKey, RtcpDatagram, RtxMediaSource, SessionHandle,
    VideoAdmissionAttemptPhase, audio_red_primary_len, build_publisher_recovery, decapsulate_rtx,
    egress_packet_overhead_bytes, publisher_egress_params, recovered_rtx_media_identity,
    resolve_rtx_media_source, trace_publisher_recovery_escalation, trace_rtx_drop,
};

struct PreparedForwardMediaIngress {
    publisher_handle: SessionHandle,
    publisher_generation: u64,
    publisher_rtcp: Option<RtcpDatagram>,
    ingress_rid: Option<Arc<str>>,
    video_frame_start: Option<bool>,
    broadcast_mic: bool,
    egress_sequence: u16,
    previous_codec: Option<VideoRtpCodec>,
}

enum ForwardMediaIngressPreparation {
    Stopped {
        publisher_rtcp: Option<RtcpDatagram>,
    },
    Admitted(PreparedForwardMediaIngress),
}

fn observe_media_reception(entry: &mut Channel, request: &ForwardPayloadRequest<'_>) -> bool {
    entry.observe_ingress_reception(IngressReceptionObservation {
        media_ssrc: request.meta.ssrc,
        source: request.source,
        sequence: request.meta.sequence,
        timestamp: request.meta.timestamp,
        now: request.now,
    })
}

fn observe_video_publisher_recovery(
    metrics: &mut ChannelMetrics,
    entry: &mut Channel,
    request: &ForwardPayloadRequest<'_>,
) -> Option<RtcpDatagram> {
    if !request.source.is_video() {
        return None;
    }
    build_publisher_recovery(entry, request.publisher, request.meta, request.now).and_then(
        |(rtcp, action)| {
            let relay = match action {
                PublisherNackAction::Nack => {
                    metrics.record_publisher_nack(rtcp.lost_packets);
                    true
                }
                PublisherNackAction::KeyframeNeeded(reason) => {
                    trace_publisher_recovery_escalation(
                        request.publisher,
                        request.meta.ssrc,
                        reason,
                    );
                    let relay = entry
                        .tracking
                        .keyframe_pli_last
                        .should_relay(request.meta.ssrc, request.now);
                    if relay {
                        entry
                            .tracking
                            .keyframe_pli_last
                            .record_relay(request.meta.ssrc, request.now);
                        metrics.record_publisher_recovery_keyframe_request();
                    }
                    relay
                }
                PublisherNackAction::None => false,
            };
            relay.then_some(rtcp)
        },
    )
}

impl ChannelGraph {
    pub(crate) fn begin_forward_payload_fanout(
        &mut self,
        request: ForwardPayloadRequest<'_>,
        scratch: ForwardFanoutScratch<'_>,
    ) -> ForwardFanoutPage {
        let now = request.now;
        let start = self.prepare_forward_fanout(request);
        self.start_prepared_forward_payload_fanout(start, scratch, now)
    }

    pub(crate) fn prepare_forward_fanout(
        &mut self,
        request: ForwardPayloadRequest<'_>,
    ) -> ForwardFanoutStart {
        if request.source == TrackSource::Rtx {
            return self.prepare_forward_rtx_fanout(request);
        }
        self.prepare_forward_payload_fanout(request)
    }

    pub(crate) fn prepare_forward_payload_fanout(
        &mut self,
        request: ForwardPayloadRequest<'_>,
    ) -> ForwardFanoutStart {
        assert!(request.source != TrackSource::Rtx);
        assert!(!request.meta.keyframe_start || request.meta.keyframe);
        let payload_len = request.payload.len();
        let prepared = match self.prepare_forward_media_ingress(&request) {
            ForwardMediaIngressPreparation::Stopped { publisher_rtcp } => {
                return ForwardFanoutStart::stopped(publisher_rtcp, false, payload_len);
            }
            ForwardMediaIngressPreparation::Admitted(prepared) => prepared,
        };
        let ForwardPayloadRequest {
            channel,
            publisher,
            source,
            meta,
            payload,
            now,
        } = request;
        let PreparedForwardMediaIngress {
            publisher_handle,
            publisher_generation,
            publisher_rtcp,
            ingress_rid,
            video_frame_start,
            broadcast_mic,
            egress_sequence,
            previous_codec,
        } = prepared;
        let renumbered;
        let meta = if egress_sequence == meta.sequence {
            meta
        } else {
            renumbered = IngestMeta {
                sequence: egress_sequence,
                ..meta.clone()
            };
            &renumbered
        };
        let entry = self
            .channels
            .get_mut(channel)
            .expect("prepared media ingress retains its channel");
        if meta.keyframe && video_frame_start == Some(true) {
            entry.tracking.keyframe_pli_last.forget_relay(meta.ssrc);
            if previous_codec.is_none()
                && let Some(previous) = entry.previous_codecs.get_mut(publisher)
            {
                previous.supersede(meta.ssrc);
            }
        }
        if source.is_video() {
            let codec = previous_codec.map(MediaCodec::Video).or_else(|| {
                entry
                    .sessions
                    .get_handle(publisher_handle)
                    .and_then(|session| session.codec_for_rid(source, ingress_rid.as_deref()))
            });
            entry.feedback.history.store(
                publisher,
                HistoryPacket::new(meta, payload.clone(), ingress_rid.clone(), codec, now),
            );
        }
        if entry.remote.is_some() {
            entry.link_tap(
                &ForwardPayloadRequest {
                    channel,
                    publisher,
                    source,
                    meta,
                    payload: payload.clone(),
                    now,
                },
                false,
                previous_codec,
            );
        }
        let Some(publisher_epoch) = entry.publisher_sink_epoch(publisher) else {
            return ForwardFanoutStart::stopped(publisher_rtcp, true, payload_len);
        };
        if !broadcast_mic && entry.sinks.layers_pending.contains(publisher) {
            return ForwardFanoutStart::stopped(publisher_rtcp, true, payload_len);
        }
        let Some(params) = entry
            .sessions
            .get_handle(publisher_handle)
            .and_then(|session| publisher_egress_params(session, source, ingress_rid.as_deref()))
            .map(|params| params.with_previous_codec(previous_codec))
        else {
            return ForwardFanoutStart::stopped(publisher_rtcp, true, payload_len);
        };
        let red_primary_offset = match params.opus_payload_type {
            Some(opus_payload_type)
                if meta.payload_type == RTP_AUDIO_RED_PAYLOAD_TYPE
                    && opus_payload_type != RTP_AUDIO_RED_PAYLOAD_TYPE =>
            {
                let inner_payload_type =
                    entry.red_inner_payload_type(publisher, opus_payload_type, payload.as_slice());
                match audio_red_primary_offset(payload.as_slice(), inner_payload_type) {
                    Ok(offset) => Some(offset),
                    Err(_) => {
                        return ForwardFanoutStart::stopped(publisher_rtcp, true, payload_len);
                    }
                }
            }
            _ => None,
        };
        let Some(fanout_start) = entry.fanout_start(publisher, source, broadcast_mic) else {
            return ForwardFanoutStart::stopped(publisher_rtcp, true, payload_len);
        };
        let seal_generation = entry
            .sessions
            .get_handle(publisher_handle)
            .map_or(0, |session| session.dave_seal.packet_generation());
        ForwardFanoutStart {
            continuation: Some(ForwardFanoutContinuation {
                channel: Arc::clone(channel),
                publisher: publisher.clone(),
                publisher_handle,
                publisher_generation,
                publisher_epoch,
                source,
                meta: meta.clone(),
                payload,
                ingress_at: now,
                ingress_rid,
                video_frame_start,
                layer_switch_generation: entry.video.layer_switch_generation,
                params,
                red_primary_offset,
                recovery_only: false,
                range: fanout_start,
                egress_recorded: false,
                seal_generation,
            }),
            publisher_rtcp,
            ingress_admitted: true,
            payload_len,
        }
    }

    pub(crate) fn reject_prepared_forward_payload_fanout(
        &mut self,
        start: &mut ForwardFanoutStart,
        reason: IngressDropReason,
    ) {
        if start.ingress_admitted {
            self.metrics.record_ingress_drop(
                reason,
                u64::try_from(start.payload_len).expect("bounded forward payload length fits u64"),
            );
        }
        start.continuation = None;
        start.ingress_admitted = false;
    }

    pub(crate) fn start_prepared_forward_payload_fanout(
        &mut self,
        start: ForwardFanoutStart,
        scratch: ForwardFanoutScratch<'_>,
        now: Instant,
    ) -> ForwardFanoutPage {
        let ForwardFanoutScratch {
            egress,
            subscribers,
        } = scratch;
        subscribers.clear();
        let ForwardFanoutStart {
            continuation,
            publisher_rtcp,
            ..
        } = start;
        let Some(continuation) = continuation else {
            return ForwardFanoutPage::stopped(egress, publisher_rtcp);
        };
        self.continue_forward_payload_fanout_with_rtcp(
            continuation,
            publisher_rtcp,
            ForwardFanoutScratch {
                egress,
                subscribers,
            },
            now,
        )
    }

    pub(crate) fn record_forward_fanout_overload(
        &mut self,
        request: ForwardPayloadRequest<'_>,
    ) -> Option<RtcpDatagram> {
        let bytes = u64::try_from(request.payload.len())
            .expect("bounded fanout overload payload length fits u64");
        if request.source == TrackSource::Rtx {
            self.metrics.record_rtx_packet();
            self.charge_ingress(IngressCharge {
                channel: request.channel,
                publisher: request.publisher,
                source: TrackSource::Rtx,
                bytes,
                now: request.now,
            });
            self.metrics
                .record_ingress_drop(IngressDropReason::FanoutOverload, bytes);
            self.metrics.record_rtx_drop();
            trace_rtx_drop(
                request.channel,
                request.publisher,
                request.meta,
                "fanout_overload",
            );
            return None;
        }
        self.record_forward_payload_drop(request)
    }

    pub(crate) fn record_forward_payload_drop(
        &mut self,
        request: ForwardPayloadRequest<'_>,
    ) -> Option<RtcpDatagram> {
        assert!(request.source != TrackSource::Rtx);
        let bytes = u64::try_from(request.payload.len())
            .expect("bounded dropped forward payload length fits u64");
        let drops_before = self.metrics.ingress_dropped_packets();
        let prepared = self.prepare_forward_media_ingress(&request);
        if self.metrics.ingress_dropped_packets() == drops_before {
            self.metrics
                .record_ingress_drop(IngressDropReason::FanoutOverload, bytes);
        }
        match prepared {
            ForwardMediaIngressPreparation::Stopped { publisher_rtcp } => publisher_rtcp,
            ForwardMediaIngressPreparation::Admitted(prepared) => prepared.publisher_rtcp,
        }
    }

    fn prepare_forward_media_ingress(
        &mut self,
        request: &ForwardPayloadRequest<'_>,
    ) -> ForwardMediaIngressPreparation {
        assert!(request.source != TrackSource::Rtx);
        let verdict = self.charge_media_ingress(MediaIngressCharge {
            channel: request.channel,
            publisher: request.publisher,
            source: request.source,
            meta: request.meta,
            payload: request.payload.as_slice(),
            now: request.now,
        });
        if !verdict.decision.admitted() {
            self.metrics
                .record_ingress_drop(IngressDropReason::Budget, request.payload.len() as u64);
            let publisher_rtcp = self.observe_locally_dropped_media_ingress(request);
            return ForwardMediaIngressPreparation::Stopped { publisher_rtcp };
        }
        let Some(entry) = self.channels.get_mut(request.channel) else {
            return ForwardMediaIngressPreparation::Stopped {
                publisher_rtcp: None,
            };
        };
        let Some(publisher_handle) = entry.sessions.handle_for_key(request.publisher) else {
            return ForwardMediaIngressPreparation::Stopped {
                publisher_rtcp: None,
            };
        };
        let Some(publisher_generation) = entry
            .sessions
            .get_handle(publisher_handle)
            .filter(|session| session.can_publish(request.source))
            .map(|session| session.generation)
        else {
            return ForwardMediaIngressPreparation::Stopped {
                publisher_rtcp: None,
            };
        };
        if entry
            .sessions
            .get_handle(publisher_handle)
            .is_some_and(|session| session.is_unrequested_backup(request.meta.ssrc))
        {
            self.metrics.record_unrequested_backup_drop();
            self.metrics.record_ingress_drop(
                IngressDropReason::UnrequestedBackup,
                request.payload.len() as u64,
            );
            return ForwardMediaIngressPreparation::Stopped {
                publisher_rtcp: None,
            };
        }
        let previous_codec = entry
            .previous_codecs
            .get(request.publisher)
            .and_then(|previous| {
                previous.media_ingress(
                    publisher_generation,
                    request.meta.ssrc,
                    request.meta.payload_type,
                    request.now,
                )
            });
        if previous_codec == Some(PreviousCodecIngress::Drop) {
            self.metrics.record_previous_codec_drop();
            self.metrics.record_ingress_drop(
                IngressDropReason::PreviousCodec,
                request.payload.len() as u64,
            );
            tracing::debug!(
                channel_id = &**request.channel,
                publisher_user_id = &*request.publisher.user_id,
                publisher_session_id = &*request.publisher.session_id,
                ssrc = request.meta.ssrc,
                payload_type = request.meta.payload_type,
                sequence = request.meta.sequence,
                "previous codec packet dropped"
            );
            return ForwardMediaIngressPreparation::Stopped {
                publisher_rtcp: None,
            };
        }
        let started = observe_media_reception(entry, request);
        if request.source.is_video() && !entry.span_relayed() {
            entry.note_direct_video(
                request.publisher,
                request.meta.ssrc,
                request.meta.keyframe_start,
            );
        }
        let mut egress_sequence = request.meta.sequence;
        if request.source.is_video() {
            let overhead = egress_packet_overhead_bytes(request.meta);
            let observation = MediaRateObservation {
                ssrc: request.meta.ssrc,
                source: request.source,
                bytes: request.payload.len() + overhead,
                overhead,
                now: request.now,
            };
            if request.source == TrackSource::Camera && request.meta.keyframe {
                entry.observe_camera_keyframe(observation, request.meta.timestamp);
            } else {
                entry.observe_media_rate(observation);
            }
        }
        if request.source == TrackSource::Mic {
            let voice = request
                .meta
                .header_extension
                .is_some_and(audio_voice_activity);
            let reason = match entry.mic_forward_admission(request.publisher, voice, request.now) {
                MicAdmission::Admitted => None,
                MicAdmission::NotSpeaking => Some(IngressDropReason::MicBeforeAdmission),
                MicAdmission::Capped => Some(IngressDropReason::MicSpeakerCap),
            };
            let numbering = entry.mic_sequence(request.meta.ssrc);
            if let Some(reason) = reason {
                if let Some(numbering) = numbering {
                    numbering.stop(request.meta.sequence);
                }
                self.metrics
                    .record_ingress_drop(reason, request.payload.len() as u64);
                return ForwardMediaIngressPreparation::Stopped {
                    publisher_rtcp: None,
                };
            }
            if let Some(numbering) = numbering {
                let Some(sequence) = numbering.forward(
                    request.meta.sequence,
                    request.meta.timestamp,
                    request.meta.marker,
                ) else {
                    return ForwardMediaIngressPreparation::Stopped {
                        publisher_rtcp: None,
                    };
                };
                egress_sequence = sequence;
            }
        }
        if request.source.is_audio() {
            let overhead_bytes = egress_packet_overhead_bytes(request.meta);
            let primary_bytes = entry
                .sessions
                .get_handle(publisher_handle)
                .and_then(Session::opus_payload_type)
                .map_or(request.payload.len(), |opus_payload_type| {
                    audio_red_primary_len(
                        request.payload.as_slice(),
                        request.meta.payload_type,
                        entry.red_inner_payload_type(
                            request.publisher,
                            opus_payload_type,
                            request.payload.as_slice(),
                        ),
                    )
                });
            entry.observe_media_rate_with_primary(
                MediaRateObservation {
                    ssrc: request.meta.ssrc,
                    source: request.source,
                    bytes: request.payload.len() + overhead_bytes,
                    overhead: overhead_bytes,
                    now: request.now,
                },
                primary_bytes + overhead_bytes,
            );
            if request.source == TrackSource::Mic {
                entry.refresh_broadcast_mic_reserve(request.publisher, request.now);
            }
        }
        let recovery = observe_video_publisher_recovery(&mut self.metrics, entry, request);
        let publisher_rtcp = if recovery.is_none() && started && request.source.is_video() {
            entry.ask_keyframe_for_a_started_stream(
                request.publisher,
                request.source,
                request.meta,
                verdict.video_frame_start,
                request.now,
            )
        } else {
            recovery
        };
        let ingress_rid = if request.source.is_video() {
            entry
                .sessions
                .get_handle(publisher_handle)
                .filter(|session| session.has_simulcast(request.source))
                .and_then(|session| session.layer_rid_for_ssrc(request.meta.ssrc))
                .map(|(_, rid)| rid)
        } else {
            None
        };
        ForwardMediaIngressPreparation::Admitted(PreparedForwardMediaIngress {
            publisher_handle,
            publisher_generation,
            publisher_rtcp,
            ingress_rid,
            video_frame_start: request
                .source
                .is_video()
                .then_some(verdict.video_frame_start),
            broadcast_mic: request.source == TrackSource::Mic,
            egress_sequence,
            previous_codec: match previous_codec {
                Some(PreviousCodecIngress::Forward(codec)) => Some(codec),
                Some(PreviousCodecIngress::Drop) | None => None,
            },
        })
    }

    fn observe_locally_dropped_media_ingress(
        &mut self,
        request: &ForwardPayloadRequest<'_>,
    ) -> Option<RtcpDatagram> {
        let entry = self.channels.get_mut(request.channel)?;
        let publisher = entry.sessions.get(request.publisher)?;
        if !publisher.can_publish(request.source) {
            return None;
        }
        observe_media_reception(entry, request);
        observe_video_publisher_recovery(&mut self.metrics, entry, request)
    }

    fn prepare_forward_rtx_fanout(
        &mut self,
        request: ForwardPayloadRequest<'_>,
    ) -> ForwardFanoutStart {
        let payload_len = request.payload.len();
        let ForwardPayloadRequest {
            channel,
            publisher,
            meta,
            payload,
            now,
            ..
        } = request;
        self.metrics.record_rtx_packet();
        if self.charge_ingress(IngressCharge {
            channel,
            publisher,
            source: TrackSource::Rtx,
            bytes: payload.len() as u64,
            now,
        }) == IngressDecision::Drop
        {
            self.metrics
                .record_ingress_drop(IngressDropReason::RtxBudget, payload.len() as u64);
            self.metrics.record_rtx_drop();
            trace_rtx_drop(channel, publisher, meta, "ingress_limit");
            return ForwardFanoutStart::stopped(None, false, payload_len);
        }
        let Some(entry) = self.channels.get_mut(channel) else {
            self.metrics.record_rtx_drop();
            trace_rtx_drop(channel, publisher, meta, "missing_channel");
            return ForwardFanoutStart::stopped(None, false, payload_len);
        };
        let Some(publisher_handle) = entry.sessions.handle_for_key(publisher) else {
            return ForwardFanoutStart::stopped(None, false, payload_len);
        };
        let Some((publisher_generation, media_source)) = entry
            .sessions
            .get_handle(publisher_handle)
            .map(|session| {
                let media_source = resolve_rtx_media_source(session, meta);
                (session.generation, media_source)
            })
            .and_then(|(generation, media_source)| match media_source {
                RtxMediaSource::Resolved(source) => Some((generation, source)),
                RtxMediaSource::Ambiguous => {
                    self.metrics.record_rtx_ambiguous();
                    trace_rtx_drop(channel, publisher, meta, "ambiguous_source");
                    None
                }
                RtxMediaSource::Missing => {
                    self.metrics.record_rtx_drop();
                    trace_rtx_drop(channel, publisher, meta, "missing_source");
                    None
                }
            })
        else {
            return ForwardFanoutStart::stopped(None, false, payload_len);
        };
        assert!(media_source.is_video());
        if entry
            .sessions
            .get_handle(publisher_handle)
            .is_some_and(|session| session.is_unrequested_backup(meta.ssrc))
        {
            self.metrics.record_rtx_drop();
            self.metrics.record_unrequested_backup_drop();
            trace_rtx_drop(channel, publisher, meta, "unrequested_backup");
            return ForwardFanoutStart::stopped(None, false, payload_len);
        }
        if entry
            .previous_codecs
            .get(publisher)
            .is_some_and(|previous| {
                previous.accepts(publisher_generation, meta.ssrc, meta.payload_type, now)
            })
        {
            self.metrics.record_rtx_drop();
            self.metrics.record_previous_codec_drop();
            trace_rtx_drop(channel, publisher, meta, "previous_codec");
            return ForwardFanoutStart::stopped(None, false, payload_len);
        }
        if !entry
            .sessions
            .get_handle(publisher_handle)
            .is_some_and(|session| session.can_publish(media_source))
        {
            self.metrics.record_rtx_drop();
            trace_rtx_drop(channel, publisher, meta, "permission_denied");
            return ForwardFanoutStart::stopped(None, false, payload_len);
        }
        let Some((rtx_layer, recovered_media_ssrc)) = entry
            .sessions
            .get_handle(publisher_handle)
            .and_then(|session| recovered_rtx_media_identity(session, media_source, meta.ssrc))
        else {
            self.metrics.record_rtx_drop();
            trace_rtx_drop(channel, publisher, meta, "missing_recovered_media_ssrc");
            return ForwardFanoutStart::stopped(None, false, payload_len);
        };
        let Some((original_sequence, original_payload)) =
            decapsulate_rtx(EgressPayloadView::OwnedRef(&payload))
        else {
            self.metrics.record_rtx_drop();
            trace_rtx_drop(channel, publisher, meta, "malformed_payload");
            return ForwardFanoutStart::stopped(None, false, payload_len);
        };
        let recovered_header_extension = match meta.header_extension {
            Some(extension) => {
                match extension.replace_id(RTP_REPAIRED_RID_EXTENSION_ID, RTP_RID_EXTENSION_ID) {
                    Ok(extension) => Some(extension),
                    Err(_) => {
                        self.metrics.record_rtx_drop();
                        trace_rtx_drop(channel, publisher, meta, "invalid_repaired_rid");
                        return ForwardFanoutStart::stopped(None, false, payload_len);
                    }
                }
            }
            None => None,
        };
        let route =
            entry.recover_publisher_packet(publisher, recovered_media_ssrc, original_sequence, now);
        let recovered = IngestMeta {
            payload_type: meta.payload_type,
            sequence: original_sequence,
            timestamp: meta.timestamp,
            ssrc: recovered_media_ssrc,
            marker: meta.marker,
            csrcs: meta.csrcs,
            header_extension: recovered_header_extension,
            keyframe: false,
            keyframe_start: false,
        };
        let recovered_payload = original_payload.to_owned_payload();
        let recovered_codec = entry
            .sessions
            .get_handle(publisher_handle)
            .and_then(|session| {
                session.codec_for_rid(
                    media_source,
                    rtx_layer.as_ref().map(|(rid, _)| rid.as_ref()),
                )
            });
        entry.feedback.history.store(
            publisher,
            HistoryPacket::new(
                &recovered,
                recovered_payload.clone(),
                rtx_layer.as_ref().map(|(rid, _)| Arc::clone(rid)),
                recovered_codec,
                now,
            ),
        );
        if entry.remote.is_some() {
            entry.link_tap(
                &ForwardPayloadRequest {
                    channel,
                    publisher,
                    source: media_source,
                    meta: &recovered,
                    payload: recovered_payload.clone(),
                    now,
                },
                true,
                None,
            );
        }
        let Some(publisher_epoch) = entry.publisher_sink_epoch(publisher) else {
            return ForwardFanoutStart::stopped(None, false, payload_len);
        };
        if entry.sinks.layers_pending.contains(publisher) {
            return ForwardFanoutStart::stopped(None, false, payload_len);
        }
        let Some(params) = entry
            .sessions
            .get_handle(publisher_handle)
            .and_then(|session| {
                publisher_egress_params(
                    session,
                    media_source,
                    rtx_layer.as_ref().map(|(rid, _)| rid.as_ref()),
                )
            })
        else {
            return ForwardFanoutStart::stopped(None, false, payload_len);
        };
        let seal_generation = entry
            .sessions
            .get_handle(publisher_handle)
            .map_or(0, |session| {
                if media_source.sealed_by_call_group() {
                    session.dave_seal.lane_generation(media_source)
                } else {
                    session.dave_seal.generation()
                }
            });
        let range = match route {
            PublisherRecoveryRoute::Broadcast => {
                let Some(range) = entry.fanout_start(publisher, media_source, false) else {
                    return ForwardFanoutStart::stopped(None, false, payload_len);
                };
                range
            }
            PublisherRecoveryRoute::Targeted(targets) => ForwardFanoutRange::Targeted(targets),
        };
        let continuation = ForwardFanoutContinuation {
            channel: Arc::clone(channel),
            publisher: publisher.clone(),
            publisher_handle,
            publisher_generation,
            publisher_epoch,
            source: media_source,
            meta: recovered,
            payload: recovered_payload,
            ingress_at: now,
            ingress_rid: rtx_layer.map(|(rid, _)| rid),
            video_frame_start: None,
            layer_switch_generation: entry.video.layer_switch_generation,
            params,
            red_primary_offset: None,
            recovery_only: true,
            range,
            egress_recorded: true,
            seal_generation,
        };
        ForwardFanoutStart {
            continuation: Some(continuation),
            publisher_rtcp: None,
            ingress_admitted: true,
            payload_len,
        }
    }

    pub(crate) fn complete_forward_fanout(
        &mut self,
        channel: &str,
        completions: &[DeferredEgressCompletion],
        now: Instant,
    ) {
        if completions.is_empty() {
            return;
        }
        let Some(entry) = self.channels.get_mut(channel) else {
            return;
        };
        let mut request_keyframes = std::mem::take(&mut entry.request_keyframes_scratch);
        request_keyframes.clear();
        for completion in completions {
            assert_eq!(completion.channel.as_ref(), channel);
            let current_transport =
                entry
                    .sessions
                    .get(&completion.subscriber)
                    .is_some_and(|session| {
                        session.generation == completion.subscriber_generation
                            && session
                                .quic
                                .as_ref()
                                .is_some_and(|handle| handle.id() == completion.subscriber_quic_id)
                    });
            if !current_transport {
                continue;
            }
            let Some(admission) = entry
                .video
                .admitted_video
                .get_mut(&completion.subscriber)
                .and_then(|admissions| {
                    admissions
                        .get_mut(&completion.publisher, completion.source)
                        .filter(|admission| !admission.ready)
                })
            else {
                continue;
            };
            if admission.required_rid != completion.admission_required_rid {
                continue;
            }
            let Some(attempt) = admission.attempt else {
                continue;
            };
            if attempt.id != completion.admission_attempt_id
                || attempt.timestamp != completion.admission_timestamp
            {
                continue;
            }
            if completion.activates_admission
                && attempt.phase != VideoAdmissionAttemptPhase::Settling
            {
                continue;
            }
            let epochs_current =
                completion.publisher_epoch.is_current() && completion.sink_media_epoch.is_current();
            if completion.delivered && epochs_current {
                if !completion.activates_admission {
                    continue;
                }
                admission.ready = true;
                admission.last_keyframe_request = None;
                admission.attempt = None;
                entry
                    .feedback
                    .ltr_acks
                    .entry(PublisherMediaKey {
                        publisher: completion.publisher.clone(),
                        source: completion.source,
                    })
                    .or_insert_with(LtrAckAggregator::new)
                    .admit_subscriber(&completion.subscriber);
                continue;
            }
            admission.attempt = None;
            if let Some(handle) = entry
                .sessions
                .get(&completion.subscriber)
                .and_then(|session| session.quic.clone())
            {
                handle.release_sink(completion.publisher.clone(), completion.source);
            }
            request_keyframes.insert(completion.subscriber.clone());
        }
        for subscriber in &request_keyframes {
            entry.request_pending_admission_keyframes(subscriber, now);
        }
        entry.request_keyframes_scratch = request_keyframes;
    }
}
