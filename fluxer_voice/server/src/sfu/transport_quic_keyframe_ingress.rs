// SPDX-License-Identifier: AGPL-3.0-or-later

use super::*;
use crate::migrate::dedupe::UnionVerdict;
use crate::sfu::metrics::{KeyframeOverloadReason, KeyframeStreamDropReason, QuicMediaDropReason};

enum KeyframePacketParseError {
    Framing,
    Packets(KeyframeStreamStats),
}

struct KeyframeRouteBase {
    graph: SharedChannelGraph,
    channel: Arc<str>,
    key: SessionKey,
    stats: KeyframeStreamStats,
}

struct KeyframeRoute {
    base: KeyframeRouteBase,
    source: TrackSource,
}

enum KeyframeRouteOutcome {
    Admitted(KeyframeRoute),
    Unbound(KeyframeStreamStats),
    Stale(KeyframeRouteBase),
    Untrusted(KeyframeRouteBase, UntrustedIngressReason),
    Unpermitted(KeyframeRoute),
}

fn keyframe_packet_is_malformed(parsed: &ParsedIngressRtp, datagram_len: usize) -> bool {
    if parsed.padding_only {
        return true;
    }
    if parsed.transport_cc.is_some() {
        return true;
    }
    if !ingress_rtp_fits_egress(IngressRtpKind::Keyframe, parsed) {
        return true;
    }
    datagram_len > MEDIA_DATAGRAM_LEN_MAX
}

fn parse_keyframe_packets(
    data: Bytes,
    packets: &mut Vec<Bytes>,
    parsed_packets: &mut Vec<ParsedIngressRtp>,
) -> Result<KeyframeStreamStats, KeyframePacketParseError> {
    assert!(packets.is_empty());
    assert!(parsed_packets.is_empty());
    let header =
        parse_keyframe_stream_into(data, packets).map_err(|_| KeyframePacketParseError::Framing)?;
    let packet_count = packets.len();
    let packet_bytes = keyframe_packet_bytes(packets);
    let mut payload_bytes = 0usize;
    for (index, encoded) in packets.iter().enumerate() {
        let mut parsed = match parse_ingress_rtp(encoded.clone(), IngressRtpKind::Keyframe) {
            Ok(parsed) => parsed,
            Err(()) => {
                return Err(KeyframePacketParseError::Packets(KeyframeStreamStats {
                    packets: packet_count,
                    packet_bytes,
                    payload_bytes,
                }));
            }
        };
        let datagram_len = parsed
            .packet_len
            .checked_add(1)
            .expect("bounded keyframe datagram length fits usize");
        if keyframe_packet_is_malformed(&parsed, datagram_len) {
            return Err(KeyframePacketParseError::Packets(KeyframeStreamStats {
                packets: packet_count,
                packet_bytes,
                payload_bytes,
            }));
        }
        assert_eq!(parsed.meta.ssrc, header.ssrc);
        assert_eq!(parsed.meta.timestamp, header.group_id);
        parsed.meta.keyframe_start = index == 0;
        payload_bytes = payload_bytes
            .checked_add(parsed.payload_len)
            .expect("bounded keyframe payload bytes fit usize");
        assert!(parsed_packets.len() < parsed_packets.capacity());
        parsed_packets.push(parsed);
    }
    Ok(KeyframeStreamStats {
        packets: packet_count,
        packet_bytes,
        payload_bytes,
    })
}

fn keyframe_span_request<'a>(
    base: &'a KeyframeRouteBase,
    packet: &'a Bytes,
    parsed: &'a ParsedIngressRtp,
) -> SpanIngressRequest<'a> {
    SpanIngressRequest {
        channel: &base.channel,
        publisher: &base.key,
        rtx: false,
        reliable: true,
        ssrc: parsed.meta.ssrc,
        sequence: parsed.meta.sequence,
        transport_cc: parsed.transport_cc,
        payload: parsed.payload.as_slice(),
        packet,
    }
}

async fn filter_spanned_keyframe_stream(
    route: &mut KeyframeRoute,
    packets: &[Bytes],
    parsed_packets: &mut Vec<ParsedIngressRtp>,
) -> bool {
    if !route.base.graph.any_channel_spanned() {
        return true;
    }
    assert_eq!(packets.len(), parsed_packets.len());
    let ssrc = parsed_packets
        .first()
        .expect("a routed keyframe stream contains a packet")
        .meta
        .ssrc;
    let mut verdicts: Vec<Option<UnionVerdict>> = Vec::with_capacity(parsed_packets.len());
    let mut held = false;
    let mut respan: Option<usize> = None;
    while verdicts.len() < parsed_packets.len() || respan.is_some() {
        {
            let (mut graph, now) = route.base.graph.lock_now();
            let decided_here = graph.span_decider(&route.base.channel, ssrc).is_none();
            if respan.is_some() && !decided_here {
                respan = None;
                held = true;
            } else if held && decided_here {
                held = false;
                respan = Some(0);
            }
            let mut budget = KEYFRAME_GRAPH_BATCH_MAX;
            if let Some(mut cursor) = respan {
                while budget > 0 && cursor < verdicts.len() {
                    if verdicts[cursor] == Some(UnionVerdict::Alternate) {
                        let verdict = graph.span_ingress(
                            keyframe_span_request(
                                &route.base,
                                &packets[cursor],
                                &parsed_packets[cursor],
                            ),
                            now,
                        );
                        held |= verdict == Some(UnionVerdict::Alternate);
                        verdicts[cursor] = verdict;
                        budget -= 1;
                    }
                    cursor += 1;
                }
                respan = (cursor < verdicts.len()).then_some(cursor);
            }
            if respan.is_none() {
                let start = verdicts.len();
                let end = start.saturating_add(budget).min(parsed_packets.len());
                for (packet, parsed) in packets[start..end].iter().zip(&parsed_packets[start..end])
                {
                    let verdict =
                        graph.span_ingress(keyframe_span_request(&route.base, packet, parsed), now);
                    held |= verdict == Some(UnionVerdict::Alternate);
                    verdicts.push(verdict);
                }
            }
        }
        if verdicts.len() < parsed_packets.len() || respan.is_some() {
            tokio::task::yield_now().await;
        }
    }
    let mut kept = verdicts
        .into_iter()
        .map(|verdict| verdict.is_none_or(|verdict| verdict == UnionVerdict::Forward));
    parsed_packets.retain(|_| kept.next().expect("one verdict per packet"));
    route.base.stats = KeyframeStreamStats {
        packets: parsed_packets.len(),
        packet_bytes: parsed_packets.iter().map(|parsed| parsed.packet_len).sum(),
        payload_bytes: parsed_packets.iter().map(|parsed| parsed.payload_len).sum(),
    };
    !parsed_packets.is_empty()
}

impl QuicSession {
    pub(in crate::sfu::transport_quic) fn start_keyframe_read(
        &mut self,
        mut recv: MediaRecvStream,
    ) -> bool {
        let mut buffer = match self
            .reliable_keyframe_capacity
            .try_acquire_read(Arc::clone(&self.keyframe_read_permits))
        {
            Ok(buffer) => buffer,
            Err(KeyframeReadAdmissionError::SessionCapacity) => {
                self.metrics
                    .record_keyframe_overload(KeyframeOverloadReason::ReadSessionSlots);
                self.connection.close(
                    fluxer_voice_protocol::quic::protocol::MEDIA_OVERLOAD_CLOSE_CODE,
                    fluxer_voice_protocol::quic::protocol::MEDIA_OVERLOAD_REASON,
                );
                return false;
            }
            Err(KeyframeReadAdmissionError::ProcessCapacity) => {
                self.metrics
                    .record_keyframe_overload(KeyframeOverloadReason::ReadProcessSlots);
                return true;
            }
        };
        let outcome_tx = self.keyframe_read_outcome_tx.clone();
        let metrics = Arc::clone(&self.metrics);
        let task = async move {
            let read = tokio::time::timeout(KEYFRAME_STREAM_READ_TIMEOUT, async {
                read_keyframe_stream(&mut recv, &mut buffer).await
            })
            .await;
            match read {
                Ok(Ok(())) => match buffer.into_read() {
                    Ok(read) => match outcome_tx.try_send(KeyframeReadOutcome::Ready(read)) {
                        Ok(()) => {}
                        Err(tokio::sync::mpsc::error::TrySendError::Full(_)) => {
                            panic!("keyframe outcome queue exceeds admitted read streams")
                        }
                        Err(tokio::sync::mpsc::error::TrySendError::Closed(_)) => {}
                    },
                    Err(buffer) => {
                        metrics.record_keyframe_overload(KeyframeOverloadReason::ReadCopy);
                        metrics
                            .record_media_drop(QuicMediaDropReason::KeyframeOverload, buffer.len());
                    }
                },
                Ok(Err(KeyframeStreamReadError::Overloaded)) => {
                    metrics.record_keyframe_overload(KeyframeOverloadReason::ReadBuffer);
                    metrics.record_media_drop(QuicMediaDropReason::KeyframeOverload, buffer.len());
                }
                Ok(Err(KeyframeStreamReadError::TimedOut)) | Err(_) => {
                    metrics.record_keyframe_stream_drop(KeyframeStreamDropReason::ReadTimedOut);
                    if buffer.len() > 0 {
                        metrics.record_media_drop(
                            QuicMediaDropReason::KeyframeReadTimedOut,
                            buffer.len(),
                        );
                    }
                }
                Ok(Err(KeyframeStreamReadError::Transport)) => {
                    metrics.record_keyframe_stream_drop(KeyframeStreamDropReason::ReadFailed);
                    if buffer.len() > 0 {
                        metrics.record_media_drop(
                            QuicMediaDropReason::KeyframeReadFailed,
                            buffer.len(),
                        );
                    }
                }
                Ok(Err(KeyframeStreamReadError::Malformed)) => {
                    match outcome_tx.try_send(KeyframeReadOutcome::Malformed(buffer)) {
                        Ok(()) => {}
                        Err(tokio::sync::mpsc::error::TrySendError::Full(_)) => {
                            panic!("keyframe outcome queue exceeds admitted read streams")
                        }
                        Err(tokio::sync::mpsc::error::TrySendError::Closed(_)) => {}
                    }
                }
            }
        };
        self.child_tasks.spawn(task);
        true
    }

    pub(in crate::sfu::transport_quic) async fn handle_malformed_keyframe_read(
        &mut self,
        buffer: KeyframeReadBuffer,
    ) {
        let stream_len = buffer.len();
        drop(buffer);
        self.metrics
            .record_keyframe_stream_drop(KeyframeStreamDropReason::Malformed);
        if self.rejecting_untrusted_ingress {
            self.metrics
                .record_media_drop(QuicMediaDropReason::Untrusted, stream_len);
            return;
        }
        self.reject_untrusted_ingress_item(stream_len, UntrustedIngressReason::Malformed);
    }

    fn restore_keyframe_ingress_scratch(
        &mut self,
        mut packets: Vec<Bytes>,
        mut parsed_packets: Vec<ParsedIngressRtp>,
    ) {
        packets.clear();
        parsed_packets.clear();
        assert!(self.keyframe_packet_scratch.is_empty());
        assert!(self.keyframe_parsed_scratch.is_empty());
        self.keyframe_packet_scratch = packets;
        self.keyframe_parsed_scratch = parsed_packets;
    }

    async fn resolve_keyframe_route(
        &mut self,
        first: &ParsedIngressRtp,
        stats: KeyframeStreamStats,
    ) -> KeyframeRouteOutcome {
        let Some(bound) = self.bound.as_ref() else {
            return KeyframeRouteOutcome::Unbound(stats);
        };
        let base = KeyframeRouteBase {
            graph: Arc::clone(&self.graph),
            channel: Arc::clone(&bound.channel),
            key: bound.key.clone(),
            stats,
        };
        let shared_graph = Arc::clone(&base.graph);
        let graph = shared_graph.lock();
        if !graph.quic_session_is_current(&base.channel, &base.key, self.id) {
            return KeyframeRouteOutcome::Stale(base);
        }
        let Some(route) = resolve_ingress_route(&graph, &base.channel, &base.key, first) else {
            return KeyframeRouteOutcome::Untrusted(base, UntrustedIngressReason::UnknownSsrc);
        };
        if let Err(reason) =
            validate_ingress_rtp(IngressRtpKind::Keyframe, first.packet_len, first, &route)
        {
            return KeyframeRouteOutcome::Untrusted(base, reason);
        }
        let admitted = graph.ingress_media_source_if_permitted(
            &base.channel,
            &base.key,
            route.source,
            &first.meta,
        );
        drop(graph);
        let route = KeyframeRoute {
            base,
            source: route.source,
        };
        let Some(admitted) = admitted else {
            return KeyframeRouteOutcome::Unpermitted(route);
        };
        assert_eq!(admitted, route.source);
        KeyframeRouteOutcome::Admitted(route)
    }

    async fn settle_keyframe_route(
        &mut self,
        outcome: KeyframeRouteOutcome,
        packets: &mut Vec<ParsedIngressRtp>,
    ) -> Option<KeyframeRoute> {
        match outcome {
            KeyframeRouteOutcome::Admitted(route) => Some(route),
            KeyframeRouteOutcome::Unbound(stats) => {
                self.metrics
                    .record_keyframe_stream_drop(KeyframeStreamDropReason::Unbound);
                self.metrics.record_media_drop_batch(
                    QuicMediaDropReason::Unbound,
                    stats.packets,
                    stats.packet_bytes,
                );
                None
            }
            KeyframeRouteOutcome::Stale(base) => {
                self.metrics
                    .record_keyframe_stream_drop(KeyframeStreamDropReason::StaleSession);
                self.reject_stale_transport(base.stats.packet_bytes);
                None
            }
            KeyframeRouteOutcome::Untrusted(base, reason) => {
                self.reject_untrusted_parsed_keyframe_stream(ParsedUntrustedKeyframeRejection {
                    graph: &base.graph,
                    channel: &base.channel,
                    key: &base.key,
                    packets,
                    stats: base.stats,
                    reason,
                })
                .await;
                None
            }
            KeyframeRouteOutcome::Unpermitted(route) => {
                self.reject_unpermitted_parsed_keyframe_stream(
                    ParsedUnpermittedKeyframeRejection {
                        graph: &route.base.graph,
                        channel: &route.base.channel,
                        key: &route.base.key,
                        source: route.source,
                        packets,
                        stats: route.base.stats,
                    },
                )
                .await;
                None
            }
        }
    }

    async fn acquire_keyframe_fanout_buffers(
        &mut self,
        route: &KeyframeRoute,
        packets: &mut Vec<ParsedIngressRtp>,
    ) -> Option<super::super::transport_quic_fanout::ForwardFanoutBufferLease> {
        if self.forward_fanout_lane_admission(route.source, route.base.stats.packets)
            == ForwardFanoutLaneAdmission::Full
        {
            self.reject_keyframe_before_fanout(KeyframeBeforeFanoutRejection {
                graph: &route.base.graph,
                channel: &route.base.channel,
                key: &route.base.key,
                source: route.source,
                packets,
                stats: route.base.stats,
                reason: KeyframeFanoutRejection::LaneFull,
            })
            .await;
            return None;
        }
        let mut buffers = self.take_fanout_buffers();
        if buffers.try_reserve_keyframe_starts(route.base.stats.packets) {
            return Some(buffers);
        }
        drop(buffers);
        self.reject_keyframe_before_fanout(KeyframeBeforeFanoutRejection {
            graph: &route.base.graph,
            channel: &route.base.channel,
            key: &route.base.key,
            source: route.source,
            packets,
            stats: route.base.stats,
            reason: KeyframeFanoutRejection::Allocation,
        })
        .await;
        None
    }

    async fn settle_keyframe_preparation(
        &mut self,
        route: &KeyframeRoute,
        packets: &mut Vec<ParsedIngressRtp>,
        buffers: &mut super::super::transport_quic_fanout::ForwardFanoutBufferLease,
        outcome: KeyframePreparationOutcome,
    ) {
        match outcome {
            KeyframePreparationOutcome::Prepared {
                stream_admitted: true,
            } => {}
            KeyframePreparationOutcome::Prepared {
                stream_admitted: false,
            } => {
                reject_prepared_keyframe_starts(&route.base.graph, buffers).await;
                self.metrics
                    .record_keyframe_stream_drop(KeyframeStreamDropReason::NotAdmitted);
                self.metrics.record_media_drop_batch(
                    QuicMediaDropReason::KeyframeNotAdmitted,
                    route.base.stats.packets,
                    route.base.stats.payload_bytes,
                );
            }
            KeyframePreparationOutcome::Stale => {
                reject_prepared_keyframe_starts(&route.base.graph, buffers).await;
                self.metrics
                    .record_keyframe_stream_drop(KeyframeStreamDropReason::StaleSession);
                self.reject_stale_transport(route.base.stats.packet_bytes);
            }
            KeyframePreparationOutcome::Untrusted(reason) => {
                reject_prepared_keyframe_starts(&route.base.graph, buffers).await;
                self.reject_untrusted_parsed_keyframe_stream(ParsedUntrustedKeyframeRejection {
                    graph: &route.base.graph,
                    channel: &route.base.channel,
                    key: &route.base.key,
                    packets,
                    stats: route.base.stats,
                    reason,
                })
                .await;
            }
            KeyframePreparationOutcome::Unpermitted => {
                reject_prepared_keyframe_starts(&route.base.graph, buffers).await;
                self.reject_unpermitted_parsed_keyframe_stream(
                    ParsedUnpermittedKeyframeRejection {
                        graph: &route.base.graph,
                        channel: &route.base.channel,
                        key: &route.base.key,
                        source: route.source,
                        packets,
                        stats: route.base.stats,
                    },
                )
                .await;
            }
        }
    }

    async fn forward_keyframe_stream(
        &mut self,
        route: KeyframeRoute,
        packets: &mut Vec<ParsedIngressRtp>,
    ) {
        let Some(mut buffers) = self.acquire_keyframe_fanout_buffers(&route, packets).await else {
            return;
        };
        let outcome = prepare_keyframe_starts(KeyframePreparation {
            graph: &route.base.graph,
            channel: &route.base.channel,
            key: &route.base.key,
            source: route.source,
            packets,
            buffers: &mut buffers,
            session_id: self.id,
        })
        .await;
        self.settle_keyframe_preparation(&route, packets, &mut buffers, outcome)
            .await;
        if buffers.keyframe_start_count() == 0 {
            return;
        }
        buffers.reverse_keyframe_starts();
        let lane = self.forward_fanout_lane(route.source);
        let starts = buffers.keyframe_start_count();
        match lane.try_queue(starts, || buffers.pop_keyframe_start()) {
            ForwardFanoutLaneQueue::Queued => {}
            ForwardFanoutLaneQueue::Idle => {
                self.spawn_forward_fanout_lane(
                    route.source,
                    ForwardFanoutStream {
                        graph: route.base.graph,
                        channel: route.base.channel,
                        buffers,
                    },
                    None,
                )
                .await;
            }
            ForwardFanoutLaneQueue::Full => {
                reject_prepared_keyframe_starts(&route.base.graph, &mut buffers).await;
                self.metrics
                    .record_keyframe_stream_drop(KeyframeStreamDropReason::FanoutOverload);
                self.metrics.record_media_drop_batch(
                    QuicMediaDropReason::FanoutOverload,
                    route.base.stats.packets,
                    route.base.stats.payload_bytes,
                );
            }
            ForwardFanoutLaneQueue::Allocation => {
                reject_prepared_keyframe_starts(&route.base.graph, &mut buffers).await;
                self.metrics
                    .record_keyframe_overload(KeyframeOverloadReason::FanoutAllocation);
                self.metrics
                    .record_keyframe_stream_drop(KeyframeStreamDropReason::FanoutOverload);
                self.metrics.record_media_drop_batch(
                    QuicMediaDropReason::FanoutOverload,
                    route.base.stats.packets,
                    route.base.stats.payload_bytes,
                );
            }
        }
    }

    pub(in crate::sfu::transport_quic) async fn handle_keyframe_stream(&mut self, data: Bytes) {
        let stream_len = data.len();
        if self.rejecting_untrusted_ingress {
            self.metrics
                .record_keyframe_stream_drop(KeyframeStreamDropReason::Untrusted);
            self.metrics
                .record_media_drop(QuicMediaDropReason::Untrusted, stream_len);
            return;
        }
        if self.mesh_room() {
            self.metrics
                .record_media_drop(QuicMediaDropReason::MeshRoom, stream_len);
            return;
        }
        let mut packets = std::mem::take(&mut self.keyframe_packet_scratch);
        let mut parsed_packets = std::mem::take(&mut self.keyframe_parsed_scratch);
        let parsed = parse_keyframe_packets(data, &mut packets, &mut parsed_packets);
        let stats = match parsed {
            Ok(stats) => stats,
            Err(KeyframePacketParseError::Framing) => {
                self.metrics
                    .record_keyframe_stream_drop(KeyframeStreamDropReason::Malformed);
                self.restore_keyframe_ingress_scratch(packets, parsed_packets);
                self.reject_untrusted_ingress_item(stream_len, UntrustedIngressReason::Malformed);
                return;
            }
            Err(KeyframePacketParseError::Packets(stats)) => {
                self.metrics
                    .record_media_ingress_batch(stats.packets, stats.packet_bytes);
                self.reject_untrusted_keyframe_packets(
                    &packets,
                    stats,
                    UntrustedIngressReason::Malformed,
                )
                .await;
                self.restore_keyframe_ingress_scratch(packets, parsed_packets);
                return;
            }
        };
        self.metrics
            .record_media_ingress_batch(stats.packets, stats.packet_bytes);
        let first = parsed_packets
            .first()
            .expect("parsed keyframe stream retains at least one packet");
        let route = self.resolve_keyframe_route(first, stats).await;
        if let Some(mut route) = self.settle_keyframe_route(route, &mut parsed_packets).await
            && filter_spanned_keyframe_stream(&mut route, &packets, &mut parsed_packets).await
        {
            self.forward_keyframe_stream(route, &mut parsed_packets)
                .await;
        }
        self.restore_keyframe_ingress_scratch(packets, parsed_packets);
    }

    async fn reject_untrusted_keyframe_packets(
        &mut self,
        packets: &[Bytes],
        stats: KeyframeStreamStats,
        reason: UntrustedIngressReason,
    ) {
        let bound = self
            .bound
            .as_ref()
            .expect("bound QUIC session handles keyframe ingress");
        let channel = Arc::clone(&bound.channel);
        let key = bound.key.clone();
        let shared_graph = Arc::clone(&self.graph);
        if !shared_graph
            .lock()
            .quic_session_is_current(&channel, &key, self.id)
        {
            self.metrics
                .record_keyframe_stream_drop(KeyframeStreamDropReason::StaleSession);
            self.reject_stale_transport(stats.packet_bytes);
            return;
        }
        let mut graph_allows = true;
        let mut within_budget = true;
        let mut start = 0usize;
        while start < packets.len() {
            let end = start
                .checked_add(KEYFRAME_GRAPH_BATCH_MAX)
                .expect("bounded keyframe rejection index fits usize")
                .min(packets.len());
            let now = {
                let (mut graph, now) = shared_graph.lock_now();
                for packet in &packets[start..end] {
                    let packet_bytes =
                        u64::try_from(packet.len()).expect("keyframe packet length fits u64");
                    let decision = graph.charge_unknown_ingress(&channel, &key, packet_bytes, now);
                    graph.record_unknown_ingress_drop(packet_bytes);
                    graph_allows &= decision == crate::sfu::ingress_limit::IngressDecision::Allow;
                }
                now
            };
            for packet in &packets[start..end] {
                within_budget &= self.untrusted_ingress_budget.charge(packet.len(), now);
            }
            start = end;
            if start < packets.len() {
                tokio::task::yield_now().await;
            }
        }
        self.record_untrusted_ingress_reason(reason);
        self.metrics
            .record_keyframe_stream_drop(KeyframeStreamDropReason::Untrusted);
        self.metrics.record_media_drop_batch(
            QuicMediaDropReason::Untrusted,
            stats.packets,
            stats.packet_bytes,
        );
        if !graph_allows {
            self.close_for_untrusted_ingress(reason);
            return;
        }
        if !within_budget {
            self.close_for_untrusted_ingress(reason);
        }
    }

    async fn reject_untrusted_parsed_keyframe_stream(
        &mut self,
        rejection: ParsedUntrustedKeyframeRejection<'_>,
    ) {
        let ParsedUntrustedKeyframeRejection {
            graph,
            channel,
            key,
            packets,
            stats,
            reason,
        } = rejection;
        let mut graph_allows = true;
        let mut within_budget = true;
        while !packets.is_empty() {
            let mut rejected: [Option<ParsedIngressRtp>; KEYFRAME_GRAPH_BATCH_MAX] =
                std::array::from_fn(|index| {
                    assert!(index < KEYFRAME_GRAPH_BATCH_MAX);
                    None
                });
            let mut batch_count = 0usize;
            let now = {
                let (mut graph, now) = graph.lock_now();
                for slot in &mut rejected {
                    let Some(packet) = packets.pop() else {
                        break;
                    };
                    let packet_bytes =
                        u64::try_from(packet.packet_len).expect("keyframe packet length fits u64");
                    let decision = graph.charge_unknown_ingress(channel, key, packet_bytes, now);
                    graph.record_unknown_ingress_drop(packet_bytes);
                    graph_allows &= decision == crate::sfu::ingress_limit::IngressDecision::Allow;
                    *slot = Some(packet);
                    batch_count = batch_count
                        .checked_add(1)
                        .expect("bounded keyframe rejection batch count fits usize");
                }
                now
            };
            for packet in rejected.into_iter().take(batch_count).flatten() {
                within_budget &= self.untrusted_ingress_budget.charge(packet.packet_len, now);
            }
            if !packets.is_empty() {
                tokio::task::yield_now().await;
            }
        }
        self.record_untrusted_ingress_reason(reason);
        self.metrics
            .record_keyframe_stream_drop(KeyframeStreamDropReason::Untrusted);
        self.metrics.record_media_drop_batch(
            QuicMediaDropReason::Untrusted,
            stats.packets,
            stats.packet_bytes,
        );
        if !graph_allows {
            self.close_for_untrusted_ingress(reason);
            return;
        }
        if !within_budget {
            self.close_for_untrusted_ingress(reason);
        }
    }

    async fn reject_unpermitted_parsed_keyframe_stream(
        &mut self,
        rejection: ParsedUnpermittedKeyframeRejection<'_>,
    ) {
        let ParsedUnpermittedKeyframeRejection {
            graph,
            channel,
            key,
            source,
            packets,
            stats,
        } = rejection;
        while !packets.is_empty() {
            let mut rejected: [Option<ParsedIngressRtp>; KEYFRAME_GRAPH_BATCH_MAX] =
                std::array::from_fn(|index| {
                    assert!(index < KEYFRAME_GRAPH_BATCH_MAX);
                    None
                });
            {
                let (mut graph, now) = graph.lock_now();
                for slot in &mut rejected {
                    let Some(packet) = packets.pop() else {
                        break;
                    };
                    charge_rejected_ingress(RejectedIngressCharge {
                        graph: &mut graph,
                        channel,
                        key,
                        source,
                        parsed: &packet,
                        packet_len: packet.packet_len,
                        now,
                    });
                    *slot = Some(packet);
                }
            }
            drop(rejected);
            if !packets.is_empty() {
                tokio::task::yield_now().await;
            }
        }
        self.metrics
            .record_keyframe_stream_drop(KeyframeStreamDropReason::Unpermitted);
        self.metrics.record_media_drop_batch(
            QuicMediaDropReason::UnpermittedSource,
            stats.packets,
            stats.payload_bytes,
        );
    }

    async fn reject_keyframe_before_fanout(
        &mut self,
        rejection: KeyframeBeforeFanoutRejection<'_>,
    ) {
        let KeyframeBeforeFanoutRejection {
            graph,
            channel,
            key,
            source,
            packets,
            stats,
            reason,
        } = rejection;
        packets.reverse();
        while !packets.is_empty() {
            let mut publisher_rtcps: [Option<RtcpDatagram>; KEYFRAME_GRAPH_BATCH_MAX] =
                std::array::from_fn(|index| {
                    assert!(index < KEYFRAME_GRAPH_BATCH_MAX);
                    None
                });
            let mut batch_count = 0usize;
            {
                let (mut graph, now) = graph.lock_now();
                if !graph.quic_session_is_current(channel, key, self.id) {
                    drop(graph);
                    packets.clear();
                    self.metrics
                        .record_keyframe_stream_drop(KeyframeStreamDropReason::StaleSession);
                    self.reject_stale_transport(stats.packet_bytes);
                    return;
                }
                for publisher_rtcp in &mut publisher_rtcps {
                    let Some(packet) = packets.pop() else {
                        break;
                    };
                    assert!(!packet.padding_only);
                    assert!(packet.transport_cc.is_none());
                    *publisher_rtcp = graph.record_forward_fanout_overload(ForwardPayloadRequest {
                        channel,
                        publisher: key,
                        source,
                        meta: &packet.meta,
                        payload: packet.payload,
                        now,
                    });
                    batch_count = batch_count
                        .checked_add(1)
                        .expect("bounded keyframe overload batch count fits usize");
                }
            }
            for publisher_rtcp in publisher_rtcps.into_iter().take(batch_count).flatten() {
                publisher_rtcp.deliver();
            }
            if !packets.is_empty() {
                tokio::task::yield_now().await;
            }
        }
        match reason {
            KeyframeFanoutRejection::LaneFull => {
                self.metrics.record_fanout_overloads(stats.packets);
            }
            KeyframeFanoutRejection::Allocation => self
                .metrics
                .record_keyframe_overload(KeyframeOverloadReason::FanoutAllocation),
        }
        self.metrics
            .record_keyframe_stream_drop(KeyframeStreamDropReason::FanoutOverload);
        self.metrics.record_media_drop_batch(
            QuicMediaDropReason::FanoutOverload,
            stats.packets,
            stats.payload_bytes,
        );
    }
}
