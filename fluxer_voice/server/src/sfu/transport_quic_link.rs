// SPDX-License-Identifier: AGPL-3.0-or-later

use std::sync::Arc;

use bytes::Bytes;
use tokio::sync::mpsc::{Receiver, channel as mpsc_channel};
use tokio::sync::watch;

use super::transport_quic_egress::{EgressItem, EgressRing, lock_egress_ring};
use super::transport_quic_egress_admission::QuicEgressSink;
use super::transport_quic_fanout::{
    ForwardFanoutBufferPool, ForwardFanoutStream, deliver_forward_fanout_to_completion,
};
use super::transport_quic_framing::{IngressRtpKind, ParsedIngressRtp, parse_ingress_rtp};
use super::transport_quic_ingress::{
    PendingMicStart, ValidatedRtp, ValidatedRtpAdmission, admit_validated_rtp,
    resolve_ingress_route, validate_ingress_rtp, voiced_mic_start,
};
use super::transport_quic_keyframe_assembly::KeyframeAssembly;
use super::transport_quic_keyframe_capacity::ReliableKeyframeCapacity;
use super::transport_quic_keyframe_tasks::KeyframeWriteTasks;
use super::{Instant, SessionKey, TrackSource};
use super::{QUIC_EGRESS_SIGNAL_DEPTH, QuicHandle, next_quic_session_id};
use crate::migrate::ingest::SpanOrigin;
use crate::migrate::speakers::SPEAKER_SLOTS;
use crate::sfu::forward::graph_span::{SpanIngressRequest, SpanLinkCopy};
use crate::sfu::forward::{ForwardPayloadRequest, SharedChannelGraph};
use crate::sfu::media_write_epoch::SinkMediaEpochSource;
use crate::sfu::metrics::QuicMetrics;
use fluxer_voice_protocol::media_contract::KEYFRAME_STREAM_LEN_MAX;

type FeedbackRings = Arc<std::sync::Mutex<Vec<std::sync::Weak<std::sync::Mutex<EgressRing>>>>>;

pub(crate) struct LinkFeedbackDrain {
    rings: FeedbackRings,
    signal: Receiver<()>,
}

impl std::fmt::Debug for LinkFeedbackDrain {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkFeedbackDrain")
            .finish_non_exhaustive()
    }
}

impl LinkFeedbackDrain {
    pub(crate) async fn wait(&mut self) -> bool {
        self.signal.recv().await.is_some()
    }

    pub(crate) fn take_rtcp(&self) -> Vec<Bytes> {
        let mut rings = self
            .rings
            .lock()
            .expect("link feedback rings lock poisoned");
        rings.retain(|ring| ring.strong_count() > 0);
        let mut rtcp = Vec::new();
        for ring in rings.iter().filter_map(std::sync::Weak::upgrade) {
            let mut ring = lock_egress_ring(&ring);
            while let Some(queued) = ring
                .realtime
                .pop_front()
                .or_else(|| ring.recovery.pop_front())
                .or_else(|| ring.media.pop_front())
            {
                ring.release_queued_generation(&queued);
                match queued.item {
                    EgressItem::Rtcp(datagram) => rtcp.push(datagram),
                    EgressItem::SinkRtcp(sink) => rtcp.push(sink.datagram),
                    _ => {}
                }
            }
        }
        rtcp
    }
}

#[derive(Clone)]
pub(crate) struct LinkFeedback {
    rings: FeedbackRings,
    signal: tokio::sync::mpsc::Sender<()>,
}

impl std::fmt::Debug for LinkFeedback {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkFeedback")
            .finish_non_exhaustive()
    }
}

impl LinkFeedback {
    pub(crate) fn new() -> (Self, LinkFeedbackDrain) {
        let (signal, drain_signal) = mpsc_channel(QUIC_EGRESS_SIGNAL_DEPTH);
        let rings: FeedbackRings = Arc::default();
        (
            Self {
                rings: Arc::clone(&rings),
                signal,
            },
            LinkFeedbackDrain {
                rings,
                signal: drain_signal,
            },
        )
    }

    pub(crate) fn handle(&self) -> QuicHandle {
        let (shutdown, _) = watch::channel(super::SessionClose::Immediate);
        let (keyframe_admission_tx, _) = mpsc_channel(super::KEYFRAME_ADMISSION_SETTLEMENTS_MAX);
        let capacity = Arc::new(ReliableKeyframeCapacity::new(
            crate::sfu::caps::SfuResourcePolicy::link_handle(),
            KEYFRAME_STREAM_LEN_MAX,
            KEYFRAME_STREAM_LEN_MAX,
        ));
        let ring = Arc::new(std::sync::Mutex::new(EgressRing::new(true)));
        self.rings
            .lock()
            .expect("link feedback rings lock poisoned")
            .push(Arc::downgrade(&ring));
        QuicHandle {
            id: next_quic_session_id(),
            keyframe_stream: false,
            downlink_probes: false,
            shutdown,
            close: super::SessionClose::Immediate,
            media: QuicEgressSink {
                ring,
                keyframe_assembly: Arc::new(std::sync::Mutex::new(KeyframeAssembly::new(capacity))),
                keyframe_writes: Arc::new(std::sync::Mutex::new(KeyframeWriteTasks::default())),
                receive_epoch: SinkMediaEpochSource::new(),
                rtcp_epoch: SinkMediaEpochSource::new(),
                signal: self.signal.clone(),
                keyframe_admission_tx,
                metrics: Arc::new(QuicMetrics::default()),
                fatal_keyframe_overload: Arc::new(std::sync::atomic::AtomicBool::new(false)),
            },
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum LinkIngressOutcome {
    Forwarded,
    Malformed,
    UnknownSsrc,
    WrongOrigin,
    Duplicate,
}

struct RemoteMicStart {
    from: Arc<str>,
    publisher: SessionKey,
    start: PendingMicStart<ParsedIngressRtp>,
}

pub(crate) struct LinkIngress {
    pool: ForwardFanoutBufferPool,
    waiting: Vec<RemoteMicStart>,
    recent_starts: Vec<(u32, Instant)>,
}

impl std::fmt::Debug for LinkIngress {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("LinkIngress")
            .finish_non_exhaustive()
    }
}

impl Default for LinkIngress {
    fn default() -> Self {
        Self::new()
    }
}

impl LinkIngress {
    pub(crate) fn new() -> Self {
        Self {
            pool: ForwardFanoutBufferPool::new(),
            waiting: Vec::new(),
            recent_starts: Vec::new(),
        }
    }

    fn may_defer(&mut self, ssrc: u32, now: Instant) -> bool {
        self.recent_starts.retain(|(_, last)| {
            now.saturating_duration_since(*last) < crate::sfu::forward::SPEAKING_SILENCE_GRACE
        });
        self.waiting.len() < SPEAKER_SLOTS
            && self.recent_starts.len() < SPEAKER_SLOTS
            && !self.recent_starts.iter().any(|(id, _)| *id == ssrc)
    }

    pub(crate) async fn mic_ready(&mut self) -> usize {
        use std::task::Poll;
        let Some((index, due)) = self
            .waiting
            .iter()
            .enumerate()
            .map(|(i, m)| (i, m.start.due))
            .min_by_key(|(_, t)| *t)
        else {
            return std::future::pending().await;
        };
        tokio::select! {
            result = std::future::poll_fn(|cx| {
                for (i, mic) in self.waiting.iter_mut().enumerate() {
                    if std::pin::Pin::new(&mut mic.start.grant).poll(cx).is_ready() {
                        return Poll::Ready(i);
                    }
                }
                Poll::Pending
            }) => result,
            _ = super::transport_quic_pacing::wait_for_media_due(Some(due)) => index,
        }
    }

    pub(crate) async fn drain_mic(
        &mut self,
        graph: &SharedChannelGraph,
        channel: &Arc<str>,
        index: usize,
    ) {
        let mic = self.waiting.swap_remove(index);
        for parsed in mic.start.packets {
            let mut buffers = self.pool.take();
            let page = {
                let (mut guard, now) = graph.lock_now();
                if !mic.start.epoch.is_current()
                    || guard
                        .remote_publisher_for_ssrc(channel, parsed.meta.ssrc)
                        .is_none_or(|(key, node)| key != mic.publisher || node != mic.from)
                    || guard.remote_source_for_ssrc(channel, parsed.meta.ssrc)
                        != Some(TrackSource::Mic)
                    || guard
                        .ingress_media_source_if_permitted(
                            channel,
                            &mic.publisher,
                            TrackSource::Mic,
                            &parsed.meta,
                        )
                        .is_none()
                {
                    break;
                }
                let start = guard.prepare_forward_fanout(ForwardPayloadRequest {
                    channel,
                    publisher: &mic.publisher,
                    source: TrackSource::Mic,
                    meta: &parsed.meta,
                    payload: parsed.payload,
                    now,
                });
                guard.start_prepared_forward_payload_fanout(start, buffers.graph_scratch(), now)
            };
            let mut stream = ForwardFanoutStream {
                graph: Arc::clone(graph),
                channel: Arc::clone(channel),
                buffers,
            };
            deliver_forward_fanout_to_completion(&mut stream, page).await;
        }
    }

    pub(crate) async fn media(
        &mut self,
        graph: &SharedChannelGraph,
        channel: &Arc<str>,
        from: &Arc<str>,
        packet: Bytes,
    ) -> LinkIngressOutcome {
        self.forward(graph, channel, from, packet, IngressRtpKind::Media, false)
            .await
    }

    pub(crate) async fn keyframe(
        &mut self,
        graph: &SharedChannelGraph,
        channel: &Arc<str>,
        from: &Arc<str>,
        packets: Vec<Bytes>,
    ) -> LinkIngressOutcome {
        let mut outcome = LinkIngressOutcome::Forwarded;
        for (index, packet) in packets.into_iter().enumerate() {
            let forwarded = self
                .forward(
                    graph,
                    channel,
                    from,
                    packet,
                    IngressRtpKind::Keyframe,
                    index == 0,
                )
                .await;
            if forwarded != LinkIngressOutcome::Forwarded {
                outcome = forwarded;
                break;
            }
        }
        outcome
    }

    pub(crate) async fn alternate(
        &mut self,
        graph: &SharedChannelGraph,
        channel: &Arc<str>,
        packet: Bytes,
        rtx: bool,
    ) -> LinkIngressOutcome {
        let kind = if rtx {
            IngressRtpKind::Rtx
        } else {
            IngressRtpKind::Media
        };
        self.forward_alternate(graph, channel, packet, kind, false)
            .await
    }

    async fn forward_alternate(
        &mut self,
        graph: &SharedChannelGraph,
        channel: &Arc<str>,
        packet: Bytes,
        kind: IngressRtpKind,
        keyframe_start: bool,
    ) -> LinkIngressOutcome {
        let span_packet = packet.clone();
        let packet_len = packet.len();
        let Ok(mut parsed) = parse_ingress_rtp(packet, kind) else {
            return LinkIngressOutcome::Malformed;
        };
        if parsed.padding_only {
            return LinkIngressOutcome::Malformed;
        }
        parsed.meta.keyframe_start = keyframe_start;
        parsed.transport_cc = None;
        let mut buffers = self.pool.take();
        let page = {
            let (mut guard, now) = graph.lock_now();
            let Some(publisher) = guard.span_alternate_publisher(channel, parsed.meta.ssrc) else {
                return LinkIngressOutcome::UnknownSsrc;
            };
            let Some(route) = resolve_ingress_route(&guard, channel, &publisher, &parsed) else {
                return LinkIngressOutcome::UnknownSsrc;
            };
            if validate_ingress_rtp(kind, parsed.packet_len, &parsed, &route).is_err() {
                return LinkIngressOutcome::Malformed;
            }
            let admitted = guard.span_admit_alternate(
                SpanIngressRequest {
                    channel,
                    publisher: &publisher,
                    rtx: kind == IngressRtpKind::Rtx,
                    reliable: false,
                    ssrc: parsed.meta.ssrc,
                    sequence: parsed.meta.sequence,
                    transport_cc: None,
                    payload: parsed.payload.as_slice(),
                    packet: &span_packet,
                },
                now,
            );
            if !admitted {
                return LinkIngressOutcome::Duplicate;
            }
            let admission = admit_validated_rtp(ValidatedRtpAdmission {
                graph: &mut guard,
                channel,
                key: &publisher,
                source: route.source,
                parsed: &mut parsed,
                packet_len,
                now,
            });
            match admission {
                ValidatedRtp::Unpermitted => return LinkIngressOutcome::WrongOrigin,
                ValidatedRtp::Padding => return LinkIngressOutcome::Malformed,
                ValidatedRtp::Payload(_) => {}
            }
            guard.set_span_origin(channel, SpanOrigin::Alternate);
            let start = guard.prepare_forward_fanout(ForwardPayloadRequest {
                channel,
                publisher: &publisher,
                source: route.source,
                meta: &parsed.meta,
                payload: parsed.payload,
                now,
            });
            guard.set_span_origin(channel, SpanOrigin::Local);
            guard.start_prepared_forward_payload_fanout(start, buffers.graph_scratch(), now)
        };
        let mut stream = ForwardFanoutStream {
            graph: Arc::clone(graph),
            channel: Arc::clone(channel),
            buffers,
        };
        deliver_forward_fanout_to_completion(&mut stream, page).await;
        LinkIngressOutcome::Forwarded
    }

    async fn forward(
        &mut self,
        graph: &SharedChannelGraph,
        channel: &Arc<str>,
        from: &Arc<str>,
        packet: Bytes,
        kind: IngressRtpKind,
        keyframe_start: bool,
    ) -> LinkIngressOutcome {
        let span_packet = packet.clone();
        let Ok(mut parsed) = parse_ingress_rtp(packet, kind) else {
            return LinkIngressOutcome::Malformed;
        };
        if parsed.padding_only {
            return LinkIngressOutcome::Malformed;
        }
        parsed.meta.keyframe_start = keyframe_start;
        if kind == IngressRtpKind::Media
            && let Some(index) = self
                .waiting
                .iter()
                .position(|mic| mic.start.ssrc == parsed.meta.ssrc && mic.from == *from)
        {
            if !self.waiting[index].start.ready(parsed.meta.ssrc) {
                self.waiting[index].start.packets.push(parsed);
                return LinkIngressOutcome::Forwarded;
            }
            self.drain_mic(graph, channel, index).await;
        }
        let mut buffers = self.pool.take();
        let page = 'page: {
            let (mut guard, now) = graph.lock_now();
            let (publisher, source, link_origin) =
                match guard.remote_publisher_for_ssrc(channel, parsed.meta.ssrc) {
                    Some((publisher, node)) => {
                        if node != *from
                            && !guard.remote_publisher_retired_from(channel, &publisher, from, now)
                        {
                            return LinkIngressOutcome::WrongOrigin;
                        }
                        let Some(source) = guard.remote_source_for_ssrc(channel, parsed.meta.ssrc)
                        else {
                            return LinkIngressOutcome::UnknownSsrc;
                        };
                        if kind == IngressRtpKind::Media
                            && source == TrackSource::Mic
                            && node == *from
                            && voiced_mic_start(&parsed)
                            && self.may_defer(parsed.meta.ssrc, now)
                            && guard
                                .ingress_media_source_if_permitted(
                                    channel,
                                    &publisher,
                                    source,
                                    &parsed.meta,
                                )
                                .is_some()
                            && let Some(mut start) = PendingMicStart::reserve(
                                &mut guard,
                                channel,
                                &publisher,
                                parsed.meta.ssrc,
                                true,
                                now,
                            )
                        {
                            self.recent_starts.push((parsed.meta.ssrc, now));
                            start.packets.push(parsed);
                            self.waiting.push(RemoteMicStart {
                                publisher,
                                from: node,
                                start,
                            });
                            return LinkIngressOutcome::Forwarded;
                        }
                        (publisher, source, false)
                    }
                    None => match guard.span_link_copy(channel, from, &mut parsed.meta, now) {
                        SpanLinkCopy::Decided { publisher, source } => (publisher, source, true),
                        SpanLinkCopy::Alternate => break 'page None,
                        SpanLinkCopy::Drop => return LinkIngressOutcome::Duplicate,
                        SpanLinkCopy::NotLocal => return LinkIngressOutcome::UnknownSsrc,
                    },
                };
            if kind == IngressRtpKind::Keyframe && !source.is_video() {
                return LinkIngressOutcome::Malformed;
            }
            if link_origin {
                guard.set_span_origin(channel, SpanOrigin::LinkCopy);
            }
            let start = guard.prepare_forward_fanout(ForwardPayloadRequest {
                channel,
                publisher: &publisher,
                source,
                meta: &parsed.meta,
                payload: parsed.payload,
                now,
            });
            if link_origin {
                guard.set_span_origin(channel, SpanOrigin::Local);
            }
            Some(guard.start_prepared_forward_payload_fanout(start, buffers.graph_scratch(), now))
        };
        let Some(page) = page else {
            drop(buffers);
            return self
                .forward_alternate(graph, channel, span_packet, kind, keyframe_start)
                .await;
        };
        let mut stream = ForwardFanoutStream {
            graph: Arc::clone(graph),
            channel: Arc::clone(channel),
            buffers,
        };
        deliver_forward_fanout_to_completion(&mut stream, page).await;
        LinkIngressOutcome::Forwarded
    }
}
