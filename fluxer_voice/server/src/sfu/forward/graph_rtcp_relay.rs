// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;

const NACK_RTX_ESTIMATED_BYTES_PER_MISS: u64 = 1_200;

pub struct PublisherSenderReportObservation<'a> {
    pub channel: &'a str,
    pub publisher: &'a SessionKey,
    pub ssrc: u32,
    pub ntp_time: u64,
    pub rtp_time: u32,
    pub now: Instant,
}

type HistoryRepair = (TrackSource, ForwardFanoutStart);

enum Unanswered {
    Held,
    OverBudget,
}

impl Channel {
    fn history_packet(
        &self,
        ctx: &NackContext,
        egress_sequence: u16,
        now: Instant,
    ) -> Option<(&EgressContinuity, &HistoryPacket)> {
        let continuity = self.tracking.egress_continuity.get(&ctx.continuity_key)?;
        assert_eq!(continuity.current.ingress_ssrc, ctx.ingress_media_ssrc);
        let ingress = continuity.forwarded_ingress_sequence(egress_sequence)?;
        let packet = self.feedback.history.find(
            &ctx.publisher,
            continuity.current.ingress_ssrc,
            ingress,
            now,
        )?;
        continuity
            .reproduces(&packet.meta, egress_sequence)
            .then_some((continuity, packet))
    }

    fn admits_resend(&self, ctx: &NackContext, egress_sequence: u16, now: Instant) -> bool {
        self.tracking
            .egress_continuity
            .get(&ctx.continuity_key)
            .is_some_and(|continuity| {
                continuity.admits_resend(egress_sequence, now, ctx.subscriber_round_trip)
            })
    }

    fn record_resend(&mut self, ctx: &NackContext, egress_sequence: u16, now: Instant) {
        let continuity = self
            .tracking
            .egress_continuity
            .get_mut(&ctx.continuity_key)
            .expect("a continuity that admitted a resend is still tracked");
        continuity.record_resend(egress_sequence, now);
    }

    fn history_repair(
        &self,
        channel: &Arc<str>,
        publisher: &SessionKey,
        subscriber: SessionHandle,
        packet: HistoryPacket,
        now: Instant,
    ) -> Option<HistoryRepair> {
        let publisher_handle = self.sessions.handle_for_key(publisher)?;
        let session = self.sessions.get_handle(publisher_handle)?;
        let source = session
            .source_for_ssrc(packet.meta.ssrc)
            .filter(|source| source.is_video() && session.can_publish(*source))?;
        let publisher_epoch = self.publisher_sink_epoch(publisher)?;
        if self.sinks.layers_pending.contains(publisher) {
            return None;
        }
        let params = publisher_egress_params(session, source, packet.ingress_rid.as_deref())?;
        let params = match self.previous_codecs.get(publisher).and_then(|previous| {
            previous.media_ingress(
                session.generation,
                packet.meta.ssrc,
                packet.meta.payload_type,
                now,
            )
        }) {
            Some(PreviousCodecIngress::Forward(codec)) => params.with_previous_codec(Some(codec)),
            Some(PreviousCodecIngress::Drop) => return None,
            None => params,
        };
        if packet.codec != Some(params.codec) {
            return None;
        }
        let seal_generation = if source.sealed_by_call_group() {
            session.dave_seal.lane_generation(source)
        } else {
            session.dave_seal.generation()
        };
        let payload_len = packet.payload.len();
        let continuation = ForwardFanoutContinuation {
            channel: Arc::clone(channel),
            publisher: publisher.clone(),
            publisher_handle,
            publisher_generation: session.generation,
            publisher_epoch,
            source,
            meta: IngestMeta {
                keyframe: false,
                keyframe_start: false,
                ..packet.meta
            },
            payload: packet.payload,
            ingress_at: now,
            ingress_rid: packet.ingress_rid,
            video_frame_start: None,
            layer_switch_generation: self.video.layer_switch_generation,
            params,
            red_primary_offset: None,
            recovery_only: true,
            range: ForwardFanoutRange::Targeted(vec![subscriber]),
            egress_recorded: true,
            seal_generation,
        };
        Some((
            source,
            ForwardFanoutStart {
                continuation: Some(continuation),
                publisher_rtcp: None,
                ingress_admitted: true,
                payload_len,
            },
        ))
    }
}

impl ChannelGraph {
    pub fn ingress_media_source_if_permitted(
        &self,
        channel: &str,
        publisher: &SessionKey,
        source: TrackSource,
        meta: &IngestMeta,
    ) -> Option<TrackSource> {
        let entry = self.channels.get(channel)?;
        let session = entry.sessions.get(publisher)?;
        if source != TrackSource::Rtx {
            if !session.can_publish(source) {
                return None;
            }
            return Some(source);
        }
        let RtxMediaSource::Resolved(media_source) = resolve_rtx_media_source(session, meta) else {
            return None;
        };
        if !session.can_publish(media_source) {
            return None;
        }
        Some(media_source)
    }

    pub(crate) fn prepare_subscriber_keyframe_relay(
        &mut self,
        channel: &str,
        subscriber: &SessionKey,
        media_ssrc: u32,
        now: Instant,
    ) -> KeyframeRelayDecision {
        let Some(authorized) =
            self.authorize_subscriber_keyframe_relay(channel, subscriber, media_ssrc)
        else {
            return KeyframeRelayDecision::Denied;
        };
        self.prepare_authorized_keyframe_relay(channel, authorized, now)
    }

    pub(crate) fn authorize_subscriber_keyframe_relay(
        &self,
        channel: &str,
        subscriber: &SessionKey,
        media_ssrc: u32,
    ) -> Option<AuthorizedKeyframeRelay> {
        if media_ssrc == 0 {
            return None;
        }
        let entry = self.channels.get(channel)?;
        let publisher = entry.sessions.get_by_ssrc(media_ssrc)?;
        let source = publisher.source_for_ssrc(media_ssrc)?;
        if !source.is_video() {
            return None;
        }
        if !publisher.can_publish(source) {
            return None;
        }
        let media_ssrc =
            entry.subscriber_keyframe_ssrc(subscriber, publisher, source, media_ssrc)?;
        let handle = publisher.quic.clone()?;
        Some(AuthorizedKeyframeRelay {
            handle,
            sender_ssrc: publisher.base_ssrc,
            media_ssrc,
        })
    }

    pub(crate) fn prepare_authorized_keyframe_relay(
        &mut self,
        channel: &str,
        authorized: AuthorizedKeyframeRelay,
        now: Instant,
    ) -> KeyframeRelayDecision {
        let Some(entry) = self.channels.get_mut(channel) else {
            return KeyframeRelayDecision::Denied;
        };
        if !entry
            .tracking
            .keyframe_pli_last
            .should_relay(authorized.media_ssrc, now)
        {
            return KeyframeRelayDecision::Coalesced;
        }
        let Some(datagram) = keyframe_relay_pli(authorized.sender_ssrc, authorized.media_ssrc)
        else {
            return KeyframeRelayDecision::Denied;
        };
        entry
            .tracking
            .keyframe_pli_last
            .record_relay(authorized.media_ssrc, now);
        KeyframeRelayDecision::Deliver(RtcpDatagram::new(authorized.handle, datagram))
    }

    pub fn observe_session_rtt(&mut self, channel: &str, key: &SessionKey, rtt: Duration) {
        if let Some(entry) = self.channels.get_mut(channel) {
            entry.observe_session_rtt(key, rtt);
        }
    }

    pub fn relay_subscriber_ltr_ack(
        &mut self,
        reporter_ssrc: u32,
        media_ssrc: u32,
        reference_id: u32,
        now: Instant,
    ) -> Option<RtcpDatagram> {
        if reporter_ssrc == 0 || media_ssrc == 0 {
            return None;
        }
        let channel = self.channel_for_ssrc(media_ssrc)?;
        let subscriber = {
            let entry = self.channels.get(channel.as_ref())?;
            entry.sessions.get_by_ssrc(reporter_ssrc)?.key.clone()
        };
        let outcome = {
            let entry = self.channels.get_mut(channel.as_ref())?;
            entry.record_ltr_ack(&subscriber, media_ssrc, reference_id, now)?
        };
        let (publisher_handle, publisher_ssrc) = {
            let entry = self.channels.get(channel.as_ref())?;
            let publisher = entry.sessions.get(&outcome.publisher)?;
            (publisher.quic.clone(), publisher.base_ssrc)
        };
        let handle = publisher_handle?;
        let datagram = ltr_ack_feedback(publisher_ssrc, media_ssrc, outcome.reference_id)?;
        Some(RtcpDatagram::new(handle, datagram))
    }

    pub(crate) fn answer_subscriber_nack(
        &mut self,
        reporter_ssrc: u32,
        media_ssrc: u32,
        lost: &[u16],
        now: Instant,
        repairs: &mut Vec<HistoryRepair>,
    ) -> NackAnswer {
        let mut answer = NackAnswer::default();
        if reporter_ssrc == 0 {
            return answer;
        }
        if media_ssrc == 0 {
            return answer;
        }
        if lost.is_empty() {
            return answer;
        }
        let Some(channel) = self.channel_for_ssrc(media_ssrc) else {
            return answer;
        };
        let Some(ctx) = self.nack_context(channel.as_ref(), reporter_ssrc, media_ssrc) else {
            return answer;
        };
        let mut misses = [0u16; RTCP_NACK_SEQUENCES_MAX];
        let mut miss_len = 0;
        let lost = &lost[..lost.len().min(RTCP_NACK_SEQUENCES_MAX)];
        for (index, &sequence) in lost.iter().enumerate() {
            if lost[..index].contains(&sequence) {
                continue;
            }
            match self.repair_from_history(&channel, &ctx, reporter_ssrc, sequence, now) {
                Ok(Some(repair)) => {
                    repairs.push(repair);
                    answer.accepted = true;
                    continue;
                }
                Err(Unanswered::Held) => {
                    answer.accepted = true;
                    continue;
                }
                Err(Unanswered::OverBudget) => continue,
                Ok(None) => {}
            }
            if let Some(ingress) = ctx.ingress_sequences.ingress_sequence(sequence) {
                misses[miss_len] = ingress;
                miss_len += 1;
            }
        }
        if miss_len == 0 {
            return answer;
        }
        let mut relay_misses = [0u16; RTCP_NACK_SEQUENCES_MAX];
        let Some(entry) = self.channels.get_mut(channel.as_ref()) else {
            return answer;
        };
        let outcome = entry.record_subscriber_recovery(
            &ctx.publisher,
            SubscriberRecoveryBatch {
                media_ssrc: ctx.ingress_media_ssrc,
                sequences: &misses[..miss_len],
                target: ctx.subscriber_handle,
                now,
            },
            &mut relay_misses,
        );
        if outcome.relay_len == 0 {
            answer.accepted |= outcome.accepted;
            return answer;
        }
        let relay_len =
            u64::try_from(outcome.relay_len).expect("bounded NACK relay count must fit u64");
        let estimated_rtx_bytes = relay_len
            .checked_mul(NACK_RTX_ESTIMATED_BYTES_PER_MISS)
            .expect("bounded NACK relay byte estimate must fit u64");
        if self.charge_nack_rtx_egress(channel.as_ref(), reporter_ssrc, estimated_rtx_bytes, now)
            == IngressDecision::Drop
        {
            return answer;
        }
        answer.accepted |= self.relay_nack_upstream(
            &ctx,
            ctx.ingress_media_ssrc,
            &relay_misses[..outcome.relay_len],
        );
        answer
    }

    fn repair_from_history(
        &mut self,
        channel: &Arc<str>,
        ctx: &NackContext,
        reporter_ssrc: u32,
        egress_sequence: u16,
        now: Instant,
    ) -> Result<Option<HistoryRepair>, Unanswered> {
        let Some(entry) = self.channels.get(channel.as_ref()) else {
            return Ok(None);
        };
        let Some((continuity, packet)) = entry.history_packet(ctx, egress_sequence, now) else {
            return Ok(None);
        };
        if packet.meta.keyframe
            && let Some(viewer) = entry.sessions.get_handle(ctx.subscriber_handle)
            && let Some(quic) = viewer.quic.as_ref()
            && quic.writing_keyframe_packet(
                &ctx.publisher,
                continuity.egress_ssrc(),
                packet
                    .meta
                    .timestamp
                    .wrapping_add(continuity.current.timestamp_offset),
                egress_sequence,
            )
        {
            return Err(Unanswered::Held);
        }
        let bytes = u64::try_from(packet.payload.len()).expect("a stored payload length fits u64");
        let Some(repair) = entry.history_repair(
            channel,
            &ctx.publisher,
            ctx.subscriber_handle,
            packet.clone(),
            now,
        ) else {
            return Ok(None);
        };
        if !entry.admits_resend(ctx, egress_sequence, now) {
            return Err(Unanswered::Held);
        }
        if self.charge_nack_rtx_egress(channel, reporter_ssrc, bytes, now) == IngressDecision::Drop
        {
            return Err(Unanswered::OverBudget);
        }
        let Some(entry) = self.channels.get_mut(channel.as_ref()) else {
            return Ok(None);
        };
        entry.record_resend(ctx, egress_sequence, now);
        Ok(Some(repair))
    }

    pub(super) fn nack_context(
        &self,
        channel: &str,
        reporter_ssrc: u32,
        media_ssrc: u32,
    ) -> Option<NackContext> {
        let entry = self.channels.get(channel)?;
        let publisher = entry.sessions.get_by_ssrc(media_ssrc)?;
        let subscriber = entry.sessions.get_by_ssrc(reporter_ssrc)?;
        let subscriber_handle = entry.sessions.handle_for_ssrc(reporter_ssrc)?;
        if subscriber.key == publisher.key {
            return None;
        }
        let source = publisher.source_for_ssrc(media_ssrc)?;
        if !source.is_video() {
            return None;
        }
        if !entry.subscriber_wants_source(&subscriber.key, &publisher.key, source) {
            return None;
        }
        let continuity_key = entry
            .current_sink_wants(&publisher.key, &subscriber.key)?
            .media_key(source);
        let continuity = entry.tracking.egress_continuity.get(&continuity_key)?;
        Some(NackContext {
            publisher: publisher.key.clone(),
            subscriber_handle,
            continuity_key,
            subscriber_round_trip: entry.feedback.history.round_trip(&subscriber.key),
            ingress_media_ssrc: continuity.current.ingress_ssrc,
            ingress_sequences: continuity.sequence_map(),
            publisher_base_ssrc: publisher.base_ssrc,
            publisher_quic: publisher.quic.clone()?,
        })
    }

    pub(super) fn relay_nack_upstream(
        &mut self,
        ctx: &NackContext,
        media_ssrc: u32,
        misses: &[u16],
    ) -> bool {
        let Some(datagram) = publisher_nack(ctx.publisher_base_ssrc, media_ssrc, misses) else {
            return false;
        };
        ctx.publisher_quic.deliver_rtcp(datagram);
        true
    }

    pub fn observe_transport_cc(
        &mut self,
        channel: &str,
        media_ssrc: u32,
        sequence: u16,
        now: Instant,
    ) {
        let Some(entry) = self.channels.get_mut(channel) else {
            return;
        };
        entry.observe_transport_cc(media_ssrc, sequence, now);
    }

    pub fn observe_publisher_sender_report_for(
        &mut self,
        observation: PublisherSenderReportObservation<'_>,
    ) {
        let PublisherSenderReportObservation {
            channel,
            publisher,
            ssrc,
            ntp_time,
            rtp_time,
            now,
        } = observation;
        if ssrc == 0 {
            return;
        }
        let Some(entry) = self.channels.get_mut(channel) else {
            return;
        };
        let Some(session) = entry.sessions.get(publisher) else {
            return;
        };
        let Some(source) = session.source_for_ssrc(ssrc) else {
            return;
        };
        if !session.can_publish(source) {
            return;
        }
        if source == TrackSource::Rtx {
            return;
        }
        entry.observe_publisher_sender_report(publisher, ssrc, ntp_time, rtp_time, now);
    }

    pub fn relay_publisher_bwe_ref_enqueue(
        &mut self,
        relay: &RtcpRelayRef<'_>,
        now: Instant,
    ) -> usize {
        let reporter_ssrc = relay.reporter_ssrc();
        let (feedback, media_ssrc) = match relay {
            RtcpRelayRef::BandwidthEstimate {
                media_ssrc,
                bitrate_bps,
                ..
            } => (SubscriberFeedback::Estimate(*bitrate_bps), *media_ssrc),
            RtcpRelayRef::ReceiverLoss {
                media_ssrc,
                worst_fraction_lost,
                ..
            } => (SubscriberFeedback::Loss(*worst_fraction_lost), *media_ssrc),
            _ => return 0,
        };
        assert!(reporter_ssrc != 0);
        assert!(media_ssrc != 0);
        let Some(channel) = self.channel_for_ssrc(reporter_ssrc) else {
            return 0;
        };
        let (subscriber, subscriber_handle) = {
            let Some(entry) = self.channels.get(&channel) else {
                return 0;
            };
            let Some(handle) = entry.sessions.handle_for_ssrc(reporter_ssrc) else {
                return 0;
            };
            let Some(session) = entry.sessions.get_handle(handle) else {
                return 0;
            };
            if !session.can_receive() {
                return 0;
            }
            (session.key.clone(), handle)
        };
        let bitrate_bps = {
            let Some(entry) = self.channels.get_mut(&channel) else {
                return 0;
            };
            if entry
                .subscriber_feedback_media_source(&subscriber, media_ssrc)
                .is_none()
            {
                return 0;
            }
            entry.record_downlink_audio_loss(&subscriber, feedback, media_ssrc, now);
            let Some(bitrate_bps) =
                entry.observe_subscriber_downlink_feedback(subscriber_handle, feedback, now)
            else {
                return 0;
            };
            bitrate_bps
        };
        self.enqueue_allocated_downlink_estimate(&channel, &subscriber, bitrate_bps, now)
    }

    pub fn observe_subscriber_transport_cc_enqueue(
        &mut self,
        relay: &RtcpRelayRef<'_>,
        now: Instant,
    ) -> usize {
        let RtcpRelayRef::TransportCc {
            reporter_ssrc,
            base_sequence,
            reference_time_64ms,
            feedback_count,
            statuses,
            ..
        } = relay
        else {
            return 0;
        };
        let reporter_ssrc = *reporter_ssrc;
        let base_sequence = *base_sequence;
        let reference_time_64ms = *reference_time_64ms;
        let feedback_count = *feedback_count;
        if reporter_ssrc == 0 {
            return 0;
        }
        let Some(channel) = self.channel_for_ssrc(reporter_ssrc) else {
            return 0;
        };
        let (subscriber, subscriber_handle) = {
            let Some(entry) = self.channels.get(&channel) else {
                return 0;
            };
            let Some(handle) = entry.sessions.handle_for_ssrc(reporter_ssrc) else {
                return 0;
            };
            let Some(session) = entry.sessions.get_handle(handle) else {
                return 0;
            };
            if !session.can_receive() {
                return 0;
            }
            (session.key.clone(), handle)
        };
        let Some(entry) = self.channels.get_mut(&channel) else {
            return 0;
        };
        let Some(bitrate_bps) = entry.observe_downlink_transport_cc(DownlinkTransportCcReport {
            subscriber_handle,
            base_sequence,
            reference_time_64ms,
            feedback_count,
            statuses,
            now,
        }) else {
            return 0;
        };
        self.enqueue_allocated_downlink_estimate(&channel, &subscriber, bitrate_bps, now)
    }

    pub(super) fn enqueue_allocated_downlink_estimate(
        &mut self,
        channel: &str,
        subscriber: &SessionKey,
        bitrate_bps: u32,
        now: Instant,
    ) -> usize {
        let (emitted, changed) = {
            let Some(entry) = self.channels.get_mut(channel) else {
                return 0;
            };
            entry.enqueue_allocated_downlink_estimate(subscriber, bitrate_bps, now)
        };
        for publisher in changed {
            self.refresh_publisher_layer_wants(channel, &publisher);
        }
        self.flush_media_sink_states(channel);
        emitted
    }

    pub fn tick_transport_cc_feedback(
        &mut self,
        channel: &str,
        now: Instant,
        work_limit: usize,
    ) -> usize {
        assert!(work_limit > 0);
        assert!(work_limit <= TRANSPORT_CC_FEEDBACK_WORK_MAX);
        let ChannelGraph {
            channels, metrics, ..
        } = self;
        let Some(channel) = channels.get_mut(channel) else {
            return 0;
        };
        channel.start_publisher_feedback_sweep();
        channel.advance_publisher_feedback_sweep(now, metrics, work_limit)
    }
}
