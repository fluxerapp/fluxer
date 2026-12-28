// SPDX-License-Identifier: AGPL-3.0-or-later

use super::transport_quic_fanout::{
    DispatchedForwardFanout, ForwardFanoutLaneAdmission, ForwardFanoutLaneQueue,
    ForwardFanoutStream,
};
use super::transport_quic_framing::{
    IngressRtpKind, ParsedIngressRtp, ingress_rtp_fits_egress, is_capacity_probe,
    parse_ingress_rtp, rtp_kind_matches_source,
};
use super::transport_quic_keyframe_capacity::{
    KeyframeBufferExtendError, KeyframeReadAdmissionError, KeyframeReadBuffer,
};
use super::transport_quic_session::{KeyframeReadOutcome, KeyframeRequestVerdict, QuicSession};
use super::{
    Arc, Bytes, ChannelGraph, ForwardPayloadRequest, FramingError, IngressCharge, Instant,
    KEYFRAME_STREAM_LEN_MAX, KEYFRAME_STREAM_READ_TIMEOUT, KeyframeRelayDecision,
    KeyframeStreamFrame, MEDIA_DATAGRAM_LEN_MAX, MediaDatagram, MediaRecvStream,
    MediaTransportError, PublisherSenderReportObservation, RTCP_PACKET_LEN_MIN,
    RTP_AUDIO_RED_PAYLOAD_TYPE, RtcpRelayRef, SessionKey, SharedChannelGraph, TrackSource,
    audio_red_primary_offset, decode_media_datagram, parse_keyframe_stream_into,
};
use crate::sfu::forward::egress::EgressPayload;
use crate::sfu::forward::graph_span::SpanIngressRequest;
use crate::sfu::forward::{ChannelGraphGuard, RtcpDatagram};
use crate::sfu::media_write_epoch::PublisherSinkEpoch;
use crate::sfu::metrics::{KeyframeRequestDropReason, QuicMediaDropReason};
use fluxer_voice_protocol::quic::protocol::{
    MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE, MEDIA_SERVER_UNTRUSTED_MEDIA_CLOSE_CODE,
};

#[path = "transport_quic_keyframe_ingress.rs"]
mod keyframe;

mod keyframe_request_clock {
    use super::{Instant, SessionKey};

    pub(super) fn now(_session: &SessionKey) -> Instant {
        crate::clock::now()
    }
}

const KEYFRAME_STREAM_READ_CHUNK_MAX: usize = 16 * 1024;
pub(super) const KEYFRAME_GRAPH_BATCH_MAX: usize = 32;

const _: () = assert!(KEYFRAME_STREAM_READ_CHUNK_MAX > 0);
const _: () = assert!(KEYFRAME_STREAM_READ_CHUNK_MAX < KEYFRAME_STREAM_LEN_MAX);
const _: () = assert!(KEYFRAME_GRAPH_BATCH_MAX > 0);

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum KeyframeStreamReadError {
    TimedOut,
    Transport,
    Malformed,
    Overloaded,
}

#[derive(Clone, Copy)]
enum KeyframeFanoutRejection {
    LaneFull,
    Allocation,
}

async fn read_keyframe_stream(
    recv: &mut MediaRecvStream,
    buffer: &mut super::transport_quic_keyframe_capacity::KeyframeReadBuffer,
) -> Result<(), KeyframeStreamReadError> {
    loop {
        let remaining_with_overflow_probe = KEYFRAME_STREAM_LEN_MAX
            .checked_sub(buffer.len())
            .and_then(|remaining| remaining.checked_add(1))
            .expect("bounded keyframe read length fits usize");
        let chunk_len = remaining_with_overflow_probe.min(KEYFRAME_STREAM_READ_CHUNK_MAX);
        let chunk = match recv.read_chunk(chunk_len).await {
            Ok(chunk) => chunk,
            Err(MediaTransportError::TimedOut) => {
                return Err(KeyframeStreamReadError::TimedOut);
            }
            Err(
                MediaTransportError::Closed
                | MediaTransportError::TransportFailure
                | MediaTransportError::ReadFailure
                | MediaTransportError::WriteFailure,
            ) => return Err(KeyframeStreamReadError::Transport),
        };
        let Some(chunk) = chunk else {
            if buffer.len() == 0 {
                return Err(KeyframeStreamReadError::Malformed);
            }
            return Ok(());
        };
        if chunk.is_empty() {
            return Err(KeyframeStreamReadError::Malformed);
        }
        match buffer.try_extend_from_slice(&chunk) {
            Ok(()) => {}
            Err(KeyframeBufferExtendError::StreamTooLong) => {
                return Err(KeyframeStreamReadError::Malformed);
            }
            Err(
                KeyframeBufferExtendError::ProcessCapacity | KeyframeBufferExtendError::Allocation,
            ) => return Err(KeyframeStreamReadError::Overloaded),
        }
    }
}

#[derive(Clone, Copy)]
pub(super) struct IngressRoute {
    pub(super) source: TrackSource,
    payload_type_matches: bool,
    opus_payload_type: Option<u8>,
}

#[derive(Clone, Copy)]
pub(super) enum UntrustedIngressReason {
    UnknownSsrc,
    KindMismatch,
    UnknownDatagramKind,
    Malformed,
}

struct UntrustedIngress<'a> {
    graph: ChannelGraphGuard<'a>,
    channel: Arc<str>,
    key: SessionKey,
    packet_len: usize,
    now: Instant,
    reason: UntrustedIngressReason,
}

struct ValidatedIngress<'a> {
    graph: ChannelGraphGuard<'a>,
    channel: Arc<str>,
    key: SessionKey,
    source: TrackSource,
    parsed: ParsedIngressRtp,
    packet_len: usize,
    now: Instant,
}

struct PaddingIngress<'a> {
    graph: ChannelGraphGuard<'a>,
    channel: Arc<str>,
    key: SessionKey,
    source: TrackSource,
    parsed: ParsedIngressRtp,
    packet_len: usize,
    now: Instant,
}

enum RtpIngressFollowup {
    Done,
    Queue {
        channel: Arc<str>,
        source: TrackSource,
        start: super::ForwardFanoutStart,
        payload_len: usize,
        ingress_dropped: bool,
    },
    Dispatch(DispatchedForwardFanout),
}

struct PayloadFanoutIngress<'a> {
    graph: ChannelGraphGuard<'a>,
    channel: Arc<str>,
    key: SessionKey,
    source: TrackSource,
    fanout_source: TrackSource,
    parsed: ParsedIngressRtp,
    now: Instant,
}

#[derive(Clone, Copy)]
struct KeyframeStreamStats {
    packets: usize,
    packet_bytes: usize,
    payload_bytes: usize,
}

struct KeyframeBeforeFanoutRejection<'request> {
    graph: &'request SharedChannelGraph,
    channel: &'request Arc<str>,
    key: &'request SessionKey,
    source: TrackSource,
    packets: &'request mut Vec<ParsedIngressRtp>,
    stats: KeyframeStreamStats,
    reason: KeyframeFanoutRejection,
}

struct ParsedUntrustedKeyframeRejection<'request> {
    graph: &'request SharedChannelGraph,
    channel: &'request Arc<str>,
    key: &'request SessionKey,
    packets: &'request mut Vec<ParsedIngressRtp>,
    stats: KeyframeStreamStats,
    reason: UntrustedIngressReason,
}

struct ParsedUnpermittedKeyframeRejection<'request> {
    graph: &'request SharedChannelGraph,
    channel: &'request Arc<str>,
    key: &'request SessionKey,
    source: TrackSource,
    packets: &'request mut Vec<ParsedIngressRtp>,
    stats: KeyframeStreamStats,
}

struct KeyframePreparation<'request> {
    graph: &'request SharedChannelGraph,
    channel: &'request Arc<str>,
    key: &'request SessionKey,
    source: TrackSource,
    packets: &'request mut Vec<ParsedIngressRtp>,
    buffers: &'request mut super::transport_quic_fanout::ForwardFanoutBufferLease,
    session_id: u64,
}

enum KeyframePreparationOutcome {
    Prepared { stream_admitted: bool },
    Stale,
    Untrusted(UntrustedIngressReason),
    Unpermitted,
}

fn keyframe_packet_bytes(packets: &[Bytes]) -> usize {
    packets.iter().fold(0usize, |bytes, packet| {
        bytes
            .checked_add(packet.len())
            .expect("bounded keyframe packet bytes fit usize")
    })
}

async fn prepare_keyframe_starts(request: KeyframePreparation<'_>) -> KeyframePreparationOutcome {
    let KeyframePreparation {
        graph,
        channel,
        key,
        source,
        packets,
        buffers,
        session_id,
    } = request;
    packets.reverse();
    let mut stream_admitted = true;
    let mut inspect = true;
    while !packets.is_empty() {
        let batch = KeyframeBatch {
            graph,
            channel,
            key,
            source,
            session_id,
            inspect: std::mem::take(&mut inspect),
        };
        match batch.prepare(packets, buffers) {
            Ok(batch_admitted) => stream_admitted &= batch_admitted,
            Err(outcome) => return outcome,
        }
        if !packets.is_empty() {
            tokio::task::yield_now().await;
        }
    }
    KeyframePreparationOutcome::Prepared { stream_admitted }
}

struct KeyframeBatch<'request> {
    graph: &'request SharedChannelGraph,
    channel: &'request Arc<str>,
    key: &'request SessionKey,
    source: TrackSource,
    session_id: u64,
    inspect: bool,
}

impl KeyframeBatch<'_> {
    fn prepare(
        &self,
        packets: &mut Vec<ParsedIngressRtp>,
        buffers: &mut super::transport_quic_fanout::ForwardFanoutBufferLease,
    ) -> Result<bool, KeyframePreparationOutcome> {
        let Self {
            graph,
            channel,
            key,
            source,
            session_id,
            inspect,
        } = *self;
        let (mut graph, now) = graph.lock_now();
        if !graph.quic_session_is_current(channel, key, session_id) {
            return Err(KeyframePreparationOutcome::Stale);
        }
        let batch_count = packets.len().min(KEYFRAME_GRAPH_BATCH_MAX);
        for parsed in packets.iter().rev().take(batch_count) {
            let Some(route) = resolve_ingress_route(&graph, channel, key, parsed) else {
                return Err(KeyframePreparationOutcome::Untrusted(
                    UntrustedIngressReason::UnknownSsrc,
                ));
            };
            if route.source != source {
                return Err(KeyframePreparationOutcome::Untrusted(
                    UntrustedIngressReason::KindMismatch,
                ));
            }
            if let Err(reason) =
                validate_ingress_rtp(IngressRtpKind::Keyframe, parsed.packet_len, parsed, &route)
            {
                return Err(KeyframePreparationOutcome::Untrusted(reason));
            }
            let Some(fanout_source) =
                graph.ingress_media_source_if_permitted(channel, key, source, &parsed.meta)
            else {
                return Err(KeyframePreparationOutcome::Unpermitted);
            };
            if fanout_source != source {
                return Err(KeyframePreparationOutcome::Untrusted(
                    UntrustedIngressReason::KindMismatch,
                ));
            }
        }
        if inspect {
            inspect_keyframe_stream(&mut graph, channel, key, packets, now);
        }
        let mut batch_admitted = true;
        for _ in 0..batch_count {
            let Some(parsed) = packets.pop() else {
                unreachable!("validated keyframe batch retains every packet")
            };
            assert!(!parsed.padding_only);
            assert!(parsed.transport_cc.is_none());
            let start = graph.prepare_forward_payload_fanout(ForwardPayloadRequest {
                channel,
                publisher: key,
                source,
                meta: &parsed.meta,
                payload: parsed.payload,
                now,
            });
            batch_admitted &= start.ingress_admitted();
            buffers.push_keyframe_start(start);
        }
        Ok(batch_admitted)
    }
}

fn inspect_keyframe_stream(
    graph: &mut ChannelGraph,
    channel: &str,
    key: &SessionKey,
    packets: &[ParsedIngressRtp],
    now: Instant,
) {
    let Some(first) = packets.last() else {
        return;
    };
    let frame_bytes = packets.iter().fold(0u64, |bytes, parsed| {
        bytes.saturating_add(u64::try_from(parsed.payload_len).unwrap_or(u64::MAX))
    });
    graph.inspect_keyframe_stream_frame(
        channel,
        key,
        KeyframeStreamFrame {
            ssrc: first.meta.ssrc,
            payload_type: first.meta.payload_type,
            timestamp: first.meta.timestamp,
            frame_bytes,
        },
        packets.iter().rev().map(|parsed| parsed.payload.as_slice()),
        now,
    );
}

async fn reject_prepared_keyframe_starts(
    graph: &SharedChannelGraph,
    buffers: &mut super::transport_quic_fanout::ForwardFanoutBufferLease,
) {
    let count = buffers.keyframe_start_count();
    let mut start = 0usize;
    while start < count {
        let end = start
            .checked_add(KEYFRAME_GRAPH_BATCH_MAX)
            .expect("bounded keyframe rejection index fits usize")
            .min(count);
        buffers.reject_keyframe_start_range(&mut graph.lock(), start, end);
        start = end;
        if start < count {
            tokio::task::yield_now().await;
        }
    }
}

struct RejectedIngressCharge<'a> {
    graph: &'a mut ChannelGraph,
    channel: &'a str,
    key: &'a SessionKey,
    source: TrackSource,
    parsed: &'a ParsedIngressRtp,
    packet_len: usize,
    now: Instant,
}

fn charge_rejected_ingress(request: RejectedIngressCharge<'_>) {
    let RejectedIngressCharge {
        graph,
        channel,
        key,
        source,
        parsed,
        packet_len,
        now,
    } = request;
    let bytes = if parsed.padding_only {
        u64::try_from(packet_len).expect("padding ingress packet length fits u64")
    } else {
        u64::try_from(parsed.payload_len).expect("rejected ingress payload length fits u64")
    };
    let charge = IngressCharge {
        channel,
        publisher: key,
        source,
        bytes,
        now,
    };
    if parsed.padding_only {
        graph.charge_padding_probe_ingress(charge);
    } else {
        graph.charge_rejected_publish_ingress(charge);
    }
}

pub(super) struct ValidatedRtpAdmission<'a> {
    pub(super) graph: &'a mut ChannelGraph,
    pub(super) channel: &'a str,
    pub(super) key: &'a SessionKey,
    pub(super) source: TrackSource,
    pub(super) parsed: &'a mut ParsedIngressRtp,
    pub(super) packet_len: usize,
    pub(super) now: Instant,
}

pub(super) enum ValidatedRtp {
    Unpermitted,
    Padding,
    Payload(TrackSource),
}

pub(super) fn admit_validated_rtp(admission: ValidatedRtpAdmission<'_>) -> ValidatedRtp {
    let ValidatedRtpAdmission {
        graph,
        channel,
        key,
        source,
        parsed,
        packet_len,
        now,
    } = admission;
    let Some(fanout_source) =
        graph.ingress_media_source_if_permitted(channel, key, source, &parsed.meta)
    else {
        charge_rejected_ingress(RejectedIngressCharge {
            graph,
            channel,
            key,
            source,
            parsed,
            packet_len,
            now,
        });
        return ValidatedRtp::Unpermitted;
    };
    if parsed.padding_only {
        return ValidatedRtp::Padding;
    }
    if let Some(sequence) = parsed.transport_cc {
        graph.observe_transport_cc(channel, parsed.meta.ssrc, sequence, now);
    }
    if let EgressPayload::Bytes(payload) = &parsed.payload
        && let Some(stripped) =
            graph.strip_unmatched_red(channel, key, source, &parsed.meta, payload)
    {
        parsed.payload_len = stripped.len();
        parsed.payload = EgressPayload::from_bytes(stripped);
    }
    ValidatedRtp::Payload(fanout_source)
}

pub(super) struct ClientRtp<'a> {
    pub(super) graph: &'a mut ChannelGraph,
    pub(super) channel: &'a str,
    pub(super) key: &'a SessionKey,
    pub(super) kind: IngressRtpKind,
    pub(super) packet_len: usize,
    pub(super) parsed: &'a ParsedIngressRtp,
    pub(super) span_packet: Option<&'a Bytes>,
    pub(super) now: Instant,
}

pub(super) enum ClientRtpRoute {
    Untrusted(UntrustedIngressReason),
    Decided,
    Validated(TrackSource),
}

pub(super) fn route_client_rtp(client: ClientRtp<'_>) -> ClientRtpRoute {
    let ClientRtp {
        graph,
        channel,
        key,
        kind,
        packet_len,
        parsed,
        span_packet,
        now,
    } = client;
    let Some(route) = resolve_ingress_route(graph, channel, key, parsed) else {
        return ClientRtpRoute::Untrusted(UntrustedIngressReason::UnknownSsrc);
    };
    if let Err(reason) = validate_ingress_rtp(kind, packet_len, parsed, &route) {
        return ClientRtpRoute::Untrusted(reason);
    }
    if let Some(packet) = span_packet.filter(|_| !parsed.padding_only)
        && graph
            .ingress_media_source_if_permitted(channel, key, route.source, &parsed.meta)
            .is_some()
        && graph.span_drops(
            SpanIngressRequest {
                channel,
                publisher: key,
                rtx: kind == IngressRtpKind::Rtx,
                reliable: false,
                ssrc: parsed.meta.ssrc,
                sequence: parsed.meta.sequence,
                transport_cc: parsed.transport_cc,
                payload: parsed.payload.as_slice(),
                packet,
            },
            now,
        )
    {
        return ClientRtpRoute::Decided;
    }
    ClientRtpRoute::Validated(route.source)
}

pub(super) fn resolve_ingress_route(
    graph: &ChannelGraph,
    channel: &str,
    key: &SessionKey,
    parsed: &ParsedIngressRtp,
) -> Option<IngressRoute> {
    let session = graph.channel_ref(channel)?.sessions.get(key)?;
    let source = session.source_for_ssrc(parsed.meta.ssrc)?;
    let opus_payload_type = if source.is_audio() {
        session.opus_payload_type()
    } else {
        None
    };
    let payload_type_matches =
        session.ingress_payload_type_matches(source, parsed.meta.ssrc, parsed.meta.payload_type)
            || (source.is_video()
                && graph.accepts_previous_codec(
                    channel,
                    key,
                    parsed.meta.ssrc,
                    parsed.meta.payload_type,
                    crate::clock::now(),
                ));
    Some(IngressRoute {
        source,
        payload_type_matches,
        opus_payload_type,
    })
}

pub(super) fn validate_ingress_rtp(
    kind: IngressRtpKind,
    packet_len: usize,
    parsed: &ParsedIngressRtp,
    route: &IngressRoute,
) -> Result<(), UntrustedIngressReason> {
    if !rtp_kind_matches_source(kind, route.source) {
        return Err(UntrustedIngressReason::KindMismatch);
    }
    let capacity_probe = is_capacity_probe(kind, route.source, parsed);
    if !ingress_payload_type_is_valid(route.payload_type_matches, capacity_probe) {
        return Err(UntrustedIngressReason::KindMismatch);
    }
    if !ingress_rtp_fits_egress(kind, parsed) {
        return Err(UntrustedIngressReason::Malformed);
    }
    let datagram_len = packet_len
        .checked_add(1)
        .expect("bounded ingress datagram length fits usize");
    if datagram_len > MEDIA_DATAGRAM_LEN_MAX {
        return Err(UntrustedIngressReason::Malformed);
    }
    if audio_red_is_malformed(parsed, route.opus_payload_type) {
        return Err(UntrustedIngressReason::Malformed);
    }
    Ok(())
}

fn ingress_payload_type_is_valid(payload_type_matches: bool, capacity_probe: bool) -> bool {
    if payload_type_matches {
        return true;
    }
    capacity_probe
}

fn untrusted_ingress_may_continue(
    within_budget: bool,
    decision: crate::sfu::ingress_limit::IngressDecision,
) -> bool {
    if !within_budget {
        return false;
    }
    decision == crate::sfu::ingress_limit::IngressDecision::Allow
}

fn audio_red_is_malformed(parsed: &ParsedIngressRtp, opus_payload_type: Option<u8>) -> bool {
    let Some(opus_payload_type) = opus_payload_type else {
        return false;
    };
    if parsed.meta.payload_type != RTP_AUDIO_RED_PAYLOAD_TYPE {
        return false;
    }
    if opus_payload_type == RTP_AUDIO_RED_PAYLOAD_TYPE {
        return false;
    }
    audio_red_primary_offset(parsed.payload.as_slice(), opus_payload_type).is_err()
}

type NackRepairs = Vec<(TrackSource, super::ForwardFanoutStart)>;

struct RtcpFeedbackContext<'a> {
    graph: &'a mut ChannelGraph,
    channel: &'a str,
    key: &'a SessionKey,
    now: Instant,
    repairs: &'a mut NackRepairs,
}

struct LtrAckRelay<'a> {
    graph: &'a mut ChannelGraph,
    reporter_ssrc: u32,
    media_ssrc: u32,
    reference_id: u32,
    now: Instant,
}

fn dispatch_rtcp_feedback(context: RtcpFeedbackContext<'_>, relay: RtcpRelayRef<'_>) {
    let RtcpFeedbackContext {
        graph,
        channel,
        key,
        now,
        repairs,
    } = context;
    if let RtcpRelayRef::PublisherSenderReport {
        reporter_ssrc,
        ntp_time,
        rtp_time,
    } = relay
    {
        graph.observe_publisher_sender_report_for(PublisherSenderReportObservation {
            channel,
            publisher: key,
            ssrc: reporter_ssrc,
            ntp_time,
            rtp_time,
            now,
        });
        return;
    }
    graph.record_rtcp_feedback(&relay);
    if !graph.reporter_owned_by(channel, key, relay.reporter_ssrc()) {
        graph.record_rtcp_feedback_drop();
        return;
    }
    dispatch_owned_rtcp_feedback(
        RtcpFeedbackContext {
            graph,
            channel,
            key,
            now,
            repairs,
        },
        relay,
    );
}

fn dispatch_owned_rtcp_feedback(context: RtcpFeedbackContext<'_>, relay: RtcpRelayRef<'_>) {
    let RtcpFeedbackContext {
        graph,
        channel,
        key,
        now,
        repairs,
    } = context;
    match &relay {
        RtcpRelayRef::KeyframeNeeded { media_ssrc, .. } => {
            relay_keyframe_feedback(graph, channel, key, now, *media_ssrc);
        }
        RtcpRelayRef::Nack {
            reporter_ssrc,
            media_ssrc,
            lost,
        } => {
            let answer =
                graph.answer_subscriber_nack(*reporter_ssrc, *media_ssrc, lost, now, repairs);
            if !answer.handled() {
                graph.record_rtcp_feedback_drop();
            }
        }
        RtcpRelayRef::BandwidthEstimate { .. } | RtcpRelayRef::ReceiverLoss { .. } => {
            graph.relay_publisher_bwe_ref_enqueue(&relay, now);
        }
        RtcpRelayRef::TransportCc { .. } => {
            graph.observe_subscriber_transport_cc_enqueue(&relay, now);
        }
        RtcpRelayRef::LtrAck {
            reporter_ssrc,
            media_ssrc,
            reference_id,
        } => relay_ltr_ack(LtrAckRelay {
            graph,
            reporter_ssrc: *reporter_ssrc,
            media_ssrc: *media_ssrc,
            reference_id: *reference_id,
            now,
        }),
        RtcpRelayRef::PublisherSenderReport { .. } => {
            unreachable!("publisher sender report handled before feedback dispatch")
        }
    }
}

fn relay_keyframe_feedback(
    graph: &mut ChannelGraph,
    channel: &str,
    key: &SessionKey,
    now: Instant,
    media_ssrc: u32,
) {
    assert!(media_ssrc != 0);
    match graph.prepare_subscriber_keyframe_relay(channel, key, media_ssrc, now) {
        KeyframeRelayDecision::Denied => graph.record_rtcp_feedback_drop(),
        KeyframeRelayDecision::Coalesced => {}
        KeyframeRelayDecision::Deliver(rtcp) => rtcp.deliver(),
    }
}

fn relay_ltr_ack(request: LtrAckRelay<'_>) {
    let LtrAckRelay {
        graph,
        reporter_ssrc,
        media_ssrc,
        reference_id,
        now,
    } = request;
    let Some(rtcp) = graph.relay_subscriber_ltr_ack(reporter_ssrc, media_ssrc, reference_id, now)
    else {
        return;
    };
    rtcp.handle.deliver_rtcp(rtcp.datagram);
}

const MIC_START_PACKETS: usize = 8;
const MIC_START_DELAY: std::time::Duration = std::time::Duration::from_millis(80);

pub(super) struct PendingMicStart<T = (ParsedIngressRtp, Bytes)> {
    pub(super) epoch: PublisherSinkEpoch,
    pub(super) ssrc: u32,
    pub(super) grant: tokio::sync::oneshot::Receiver<()>,
    pub(super) due: Instant,
    pub(super) packets: Vec<T>,
}

pub(super) fn voiced_mic_start(parsed: &ParsedIngressRtp) -> bool {
    parsed.meta.marker
        && parsed
            .meta
            .header_extension
            .is_some_and(fluxer_voice_protocol::rtp::audio_voice_activity)
}

impl<T> PendingMicStart<T> {
    pub(super) fn reserve(
        graph: &mut ChannelGraph,
        channel: &str,
        publisher: &SessionKey,
        ssrc: u32,
        via_link: bool,
        now: Instant,
    ) -> Option<Self> {
        Some(Self {
            epoch: graph
                .channel_ref(channel)?
                .publisher_sink_epoch(publisher)?,
            ssrc,
            grant: graph.watch_mic_start(channel, publisher, via_link)?,
            due: now + MIC_START_DELAY,
            packets: Vec::with_capacity(MIC_START_PACKETS),
        })
    }

    pub(super) async fn wait(slot: &mut Option<Self>) {
        let start = slot.as_mut().expect("pending mic start");
        tokio::select! {
            _ = &mut start.grant => {}
            _ = super::transport_quic_pacing::wait_for_media_due(Some(start.due)) => {}
        }
    }

    pub(super) fn ready(&mut self, ssrc: u32) -> bool {
        !self.epoch.is_current()
            || (self.ssrc == ssrc && self.packets.len() >= MIC_START_PACKETS)
            || crate::clock::now() >= self.due
            || !matches!(
                self.grant.try_recv(),
                Err(tokio::sync::oneshot::error::TryRecvError::Empty)
            )
    }
}

impl QuicSession {
    pub(super) fn mesh_room(&self) -> bool {
        self.bound
            .as_ref()
            .and_then(|bound| bound.mesh.as_ref())
            .is_some_and(|mesh| mesh.load(std::sync::atomic::Ordering::Acquire))
    }

    pub(super) async fn handle_datagram(&mut self, datagram: Bytes) {
        let datagram_len = datagram.len();
        if self.rejecting_untrusted_ingress {
            self.metrics
                .record_media_drop(QuicMediaDropReason::Untrusted, datagram_len);
            return;
        }
        if self.mesh_room() {
            self.metrics
                .record_media_drop(QuicMediaDropReason::MeshRoom, datagram_len);
            return;
        }
        let frame = match decode_media_datagram(datagram) {
            Ok(frame) => frame,
            Err(FramingError::UnknownKind(_)) => {
                self.metrics.record_media_ingress(datagram_len);
                self.reject_untrusted_ingress_item(
                    datagram_len,
                    UntrustedIngressReason::UnknownDatagramKind,
                );
                return;
            }
            Err(_) => {
                self.metrics.record_media_ingress(datagram_len);
                self.reject_untrusted_ingress_item(datagram_len, UntrustedIngressReason::Malformed);
                return;
            }
        };
        self.note_first_datagram();
        match frame {
            MediaDatagram::Media(rtp) => {
                self.ingest_rtp(rtp, IngressRtpKind::Media).await;
                self.ingest_fec_recovered().await;
            }
            MediaDatagram::Rtx(rtp) => {
                self.ingest_rtp(rtp, IngressRtpKind::Rtx).await;
            }
            MediaDatagram::Rtcp(rtcp) => self.ingest_rtcp(&rtcp).await,
            MediaDatagram::Fec(fec) => self.ingest_fec(fec).await,
        }
    }

    fn note_first_datagram(&mut self) {
        if self.datagram_heard {
            return;
        }
        let Some(bound) = self.bound.as_ref() else {
            return;
        };
        self.datagram_heard = true;
        let (mut graph, now) = self.graph.lock_now();
        graph.forget_keyframe_requests_before_first_datagram(
            &bound.channel,
            &bound.key,
            self.id,
            now,
        );
    }

    fn defer_mic_start(&mut self, parsed: &mut ParsedIngressRtp) -> Option<&mut PendingMicStart> {
        if let Some(start) = self.pending_mic.as_ref() {
            if start.ssrc != parsed.meta.ssrc {
                return None;
            }
        } else if !voiced_mic_start(parsed) {
            return None;
        }
        let bound = self.bound.as_ref()?;
        let channel = &bound.channel;
        let key = &bound.key;
        let (mut graph, now) = self.graph.lock_now();
        if (self.pending_mic.is_none()
            && self.last_mic_wait.is_some_and(|last| {
                now.saturating_duration_since(last) < crate::sfu::forward::SPEAKING_SILENCE_GRACE
            }))
            || !graph.quic_session_is_current(channel, key, self.id)
        {
            return None;
        }
        let route = resolve_ingress_route(&graph, channel, key, parsed)?;
        if route.source != TrackSource::Mic
            || validate_ingress_rtp(IngressRtpKind::Media, parsed.packet_len, parsed, &route)
                .is_err()
        {
            return None;
        }
        graph.ingress_media_source_if_permitted(channel, key, route.source, &parsed.meta)?;
        if let Some(start) = self.pending_mic.as_ref() {
            if !start.epoch.is_current() {
                return None;
            }
        } else {
            self.pending_mic = Some(PendingMicStart::reserve(
                &mut graph,
                channel,
                key,
                parsed.meta.ssrc,
                false,
                now,
            )?);
            self.last_mic_wait = Some(now);
        }
        if let Some(sequence) = parsed.transport_cc.take() {
            graph.observe_transport_cc(channel, parsed.meta.ssrc, sequence, now);
        }
        self.pending_mic.as_mut()
    }

    pub(super) async fn drain_mic_start(&mut self) {
        if let Some(pending) = self.pending_mic.take() {
            for (parsed, packet) in pending.packets {
                if !self
                    .process_rtp(
                        parsed,
                        IngressRtpKind::Media,
                        Some(packet),
                        Some(&pending.epoch),
                    )
                    .await
                {
                    break;
                }
            }
        }
    }

    pub(super) async fn ingest_rtp(&mut self, packet: Bytes, kind: IngressRtpKind) -> bool {
        if self.rejecting_untrusted_ingress {
            return false;
        }
        let packet_len = packet.len();
        self.metrics.record_media_ingress(packet_len);
        let span_packet = self.graph.span_copy(&packet);
        let mut parsed = match parse_ingress_rtp(packet, kind) {
            Ok(parsed) => parsed,
            Err(()) => {
                return self
                    .reject_untrusted_ingress_item(packet_len, UntrustedIngressReason::Malformed);
            }
        };
        if self
            .pending_mic
            .as_mut()
            .is_some_and(|pending| pending.ready(parsed.meta.ssrc))
        {
            self.drain_mic_start().await;
        }
        if let Some(span) = span_packet.as_ref()
            && kind == IngressRtpKind::Media
            && !parsed.padding_only
            && !self.rejecting_untrusted_ingress
            && let Some(start) = self.defer_mic_start(&mut parsed)
        {
            start.packets.push((parsed, span.clone()));
            return true;
        }
        self.process_rtp(parsed, kind, span_packet, None).await
    }

    async fn process_rtp(
        &mut self,
        parsed: ParsedIngressRtp,
        kind: IngressRtpKind,
        span_packet: Option<Bytes>,
        mic_epoch: Option<&PublisherSinkEpoch>,
    ) -> bool {
        if self.rejecting_untrusted_ingress {
            return false;
        }
        let packet_len = parsed.packet_len;
        let Some(bound) = self.bound.as_ref() else {
            return false;
        };
        let channel = Arc::clone(&bound.channel);
        let key = bound.key.clone();
        self.fec.store_ingress(kind, &parsed);
        let graph = Arc::clone(&self.graph);
        let followup = {
            let (mut graph, now) = graph.lock_now();
            if !graph.quic_session_is_current(&channel, &key, self.id) {
                drop(graph);
                return self.reject_stale_transport(packet_len);
            }
            if mic_epoch.is_some_and(|epoch| !epoch.is_current()) {
                charge_rejected_ingress(RejectedIngressCharge {
                    graph: &mut graph,
                    channel: &channel,
                    key: &key,
                    source: TrackSource::Mic,
                    parsed: &parsed,
                    packet_len,
                    now,
                });
                return true;
            }
            let route = route_client_rtp(ClientRtp {
                graph: &mut graph,
                channel: &channel,
                key: &key,
                kind,
                packet_len,
                parsed: &parsed,
                span_packet: span_packet.as_ref(),
                now,
            });
            let source = match route {
                ClientRtpRoute::Untrusted(reason) => {
                    return self.reject_untrusted_ingress(UntrustedIngress {
                        graph,
                        channel,
                        key,
                        packet_len,
                        now,
                        reason,
                    });
                }
                ClientRtpRoute::Decided => return true,
                ClientRtpRoute::Validated(source) => source,
            };
            if source.is_video()
                && kind == IngressRtpKind::Media
                && self.video_fec_negotiated()
                && !self.fec.ingress.contains_key(&parsed.meta.ssrc)
            {
                let session = graph
                    .channel_ref(&channel)
                    .and_then(|entry| entry.sessions.get(&key));
                if self.fec.open_ingress(parsed.meta.ssrc, |ssrc| {
                    session
                        .and_then(|session| session.source_for_ssrc(ssrc))
                        .is_some_and(TrackSource::is_video)
                }) {
                    self.fec.store_ingress(kind, &parsed);
                }
            }
            self.forward_validated_rtp(ValidatedIngress {
                graph,
                channel,
                key,
                source,
                parsed,
                packet_len,
                now,
            })
        };
        self.complete_rtp_ingress(followup).await;
        true
    }

    async fn complete_rtp_ingress(&mut self, followup: RtpIngressFollowup) {
        match followup {
            RtpIngressFollowup::Done => {}
            RtpIngressFollowup::Queue {
                channel,
                source,
                start,
                payload_len,
                ingress_dropped,
            } => {
                let queued = self
                    .queue_forward_fanout_start(channel, source, start)
                    .await;
                if matches!(
                    queued,
                    ForwardFanoutLaneQueue::Full | ForwardFanoutLaneQueue::Allocation
                ) {
                    self.metrics.record_fanout_overload();
                    if !ingress_dropped {
                        self.metrics
                            .record_media_drop(QuicMediaDropReason::FanoutOverload, payload_len);
                    }
                }
            }
            RtpIngressFollowup::Dispatch(fanout) => {
                self.dispatch_forward_fanout_page(fanout).await;
            }
        }
    }

    pub(super) fn reject_untrusted_ingress_item(
        &mut self,
        packet_len: usize,
        reason: UntrustedIngressReason,
    ) -> bool {
        let bound = self
            .bound
            .as_ref()
            .expect("bound QUIC session handles media ingress");
        let channel = Arc::clone(&bound.channel);
        let key = bound.key.clone();
        let shared_graph = Arc::clone(&self.graph);
        let (graph, now) = shared_graph.lock_now();
        if !graph.quic_session_is_current(&channel, &key, self.id) {
            drop(graph);
            return self.reject_stale_transport(packet_len);
        }
        self.reject_untrusted_ingress(UntrustedIngress {
            graph,
            channel,
            key,
            packet_len,
            now,
            reason,
        })
    }

    fn reject_untrusted_ingress(&mut self, context: UntrustedIngress<'_>) -> bool {
        let UntrustedIngress {
            mut graph,
            channel,
            key,
            packet_len,
            now,
            reason,
        } = context;
        let packet_bytes = u64::try_from(packet_len).expect("ingress packet length fits u64");
        let decision = graph.charge_unknown_ingress(&channel, &key, packet_bytes, now);
        graph.record_unknown_ingress_drop(packet_bytes);
        drop(graph);
        self.record_untrusted_ingress_reason(reason);
        self.finish_untrusted_ingress(packet_len, now, decision, reason)
    }

    fn forward_validated_rtp(&mut self, context: ValidatedIngress<'_>) -> RtpIngressFollowup {
        let ValidatedIngress {
            mut graph,
            channel,
            key,
            source,
            mut parsed,
            packet_len,
            now,
        } = context;
        let admitted = admit_validated_rtp(ValidatedRtpAdmission {
            graph: &mut graph,
            channel: &channel,
            key: &key,
            source,
            parsed: &mut parsed,
            packet_len,
            now,
        });
        let fanout_source = match admitted {
            ValidatedRtp::Unpermitted => {
                self.metrics
                    .record_media_drop(QuicMediaDropReason::UnpermittedSource, parsed.payload_len);
                return RtpIngressFollowup::Done;
            }
            ValidatedRtp::Padding => {
                self.handle_padding_ingress(PaddingIngress {
                    graph,
                    channel,
                    key,
                    source,
                    parsed,
                    packet_len,
                    now,
                });
                return RtpIngressFollowup::Done;
            }
            ValidatedRtp::Payload(fanout_source) => fanout_source,
        };
        self.forward_payload_rtp(PayloadFanoutIngress {
            graph,
            channel,
            key,
            source,
            fanout_source,
            parsed,
            now,
        })
    }

    fn handle_padding_ingress(&self, context: PaddingIngress<'_>) {
        let PaddingIngress {
            mut graph,
            channel,
            key,
            source,
            parsed,
            packet_len,
            now,
        } = context;
        assert!(parsed.padding_only);
        assert_eq!(parsed.payload_len, 0);
        let packet_bytes =
            u64::try_from(packet_len).expect("padding ingress packet length fits u64");
        let decision = graph.charge_padding_probe_ingress(IngressCharge {
            channel: &channel,
            publisher: &key,
            source,
            bytes: packet_bytes,
            now,
        });
        if decision == crate::sfu::ingress_limit::IngressDecision::Drop {
            self.metrics
                .record_media_drop(QuicMediaDropReason::PaddingBudget, packet_len);
            return;
        }
        if let Some(sequence) = parsed.transport_cc {
            graph.observe_transport_cc(&channel, parsed.meta.ssrc, sequence, now);
        }
    }

    fn forward_payload_rtp(&mut self, context: PayloadFanoutIngress<'_>) -> RtpIngressFollowup {
        let PayloadFanoutIngress {
            mut graph,
            channel,
            key,
            source,
            fanout_source,
            parsed,
            now,
        } = context;
        let admission = self.forward_fanout_lane_admission(fanout_source, 1);
        if admission == ForwardFanoutLaneAdmission::Queue {
            let payload_len = parsed.payload_len;
            let drops_before = graph.ingress_dropped_packets();
            let mut start = graph.prepare_forward_fanout(ForwardPayloadRequest {
                channel: &channel,
                publisher: &key,
                source,
                meta: &parsed.meta,
                payload: parsed.payload,
                now,
            });
            let ingress_dropped = graph.ingress_dropped_packets() > drops_before;
            drop(graph);
            if let Some(publisher_rtcp) = start.take_publisher_rtcp() {
                publisher_rtcp.deliver();
            }
            if ingress_dropped {
                self.metrics
                    .record_media_drop(QuicMediaDropReason::IngressPoliced, payload_len);
            }
            return RtpIngressFollowup::Queue {
                channel,
                source: fanout_source,
                start,
                payload_len,
                ingress_dropped,
            };
        }
        if admission == ForwardFanoutLaneAdmission::Full {
            let payload_len = parsed.payload_len;
            let publisher_rtcp = graph.record_forward_fanout_overload(ForwardPayloadRequest {
                channel: &channel,
                publisher: &key,
                source,
                meta: &parsed.meta,
                payload: parsed.payload,
                now,
            });
            drop(graph);
            if let Some(publisher_rtcp) = publisher_rtcp {
                publisher_rtcp.deliver();
            }
            self.metrics.record_fanout_overload();
            self.metrics
                .record_media_drop(QuicMediaDropReason::FanoutOverload, payload_len);
            return RtpIngressFollowup::Done;
        };
        let mut fanout_buffers = self.take_fanout_buffers();
        let drops_before = graph.ingress_dropped_packets();
        let fanout_page = graph.begin_forward_payload_fanout(
            ForwardPayloadRequest {
                channel: &channel,
                publisher: &key,
                source,
                meta: &parsed.meta,
                payload: parsed.payload,
                now,
            },
            fanout_buffers.graph_scratch(),
        );
        let ingress_dropped = graph.ingress_dropped_packets() > drops_before;
        drop(graph);
        if ingress_dropped {
            self.metrics
                .record_media_drop(QuicMediaDropReason::IngressPoliced, parsed.payload_len);
        }
        RtpIngressFollowup::Dispatch(DispatchedForwardFanout {
            channel,
            source: fanout_source,
            page: fanout_page,
            buffers: fanout_buffers,
        })
    }

    fn record_untrusted_ingress_reason(&self, reason: UntrustedIngressReason) {
        match reason {
            UntrustedIngressReason::UnknownSsrc => self.metrics.record_unknown_ssrc(),
            UntrustedIngressReason::KindMismatch => self.metrics.record_rtp_kind_mismatch(),
            UntrustedIngressReason::UnknownDatagramKind => {
                self.metrics.record_unknown_datagram();
            }
            UntrustedIngressReason::Malformed => self.metrics.record_malformed_datagram(),
        }
    }

    fn close_for_untrusted_ingress(&mut self, reason: UntrustedIngressReason) {
        assert!(!self.rejecting_untrusted_ingress);
        self.rejecting_untrusted_ingress = true;
        let close_reason: &'static [u8] = match reason {
            UntrustedIngressReason::UnknownSsrc => b"unknown ssrc rate exceeded",
            UntrustedIngressReason::KindMismatch => b"rtp kind mismatch rate exceeded",
            UntrustedIngressReason::UnknownDatagramKind => b"unknown datagram kind rate exceeded",
            UntrustedIngressReason::Malformed => b"malformed media rate exceeded",
        };
        self.connection
            .close(MEDIA_SERVER_UNTRUSTED_MEDIA_CLOSE_CODE, close_reason);
    }

    fn finish_untrusted_ingress(
        &mut self,
        packet_len: usize,
        now: Instant,
        decision: crate::sfu::ingress_limit::IngressDecision,
        reason: UntrustedIngressReason,
    ) -> bool {
        self.metrics
            .record_media_drop(QuicMediaDropReason::Untrusted, packet_len);
        let within_budget = self.untrusted_ingress_budget.charge(packet_len, now);
        if untrusted_ingress_may_continue(within_budget, decision) {
            return true;
        }
        self.close_for_untrusted_ingress(reason);
        false
    }

    pub(super) async fn ingest_rtcp(&mut self, packet: &[u8]) {
        let Some((channel, repairs)) = self.dispatch_rtcp(packet) else {
            return;
        };
        for (source, repair) in repairs {
            let queued = self
                .queue_forward_fanout_start(Arc::clone(&channel), source, repair)
                .await;
            if matches!(
                queued,
                ForwardFanoutLaneQueue::Full | ForwardFanoutLaneQueue::Allocation
            ) {
                self.metrics.record_fanout_overload();
            }
        }
    }

    fn dispatch_rtcp(&mut self, packet: &[u8]) -> Option<(Arc<str>, NackRepairs)> {
        self.metrics.record_media_ingress(packet.len());
        if packet.len() < RTCP_PACKET_LEN_MIN {
            self.reject_untrusted_ingress_item(packet.len(), UntrustedIngressReason::Malformed);
            return None;
        }
        let Some(bound) = self.bound.as_ref() else {
            self.metrics
                .record_media_drop(QuicMediaDropReason::Unbound, packet.len());
            return None;
        };
        let channel = Arc::clone(&bound.channel);
        let key = bound.key.clone();
        let framed_len = packet
            .len()
            .checked_add(1)
            .expect("bounded RTCP datagram length fits usize");
        if framed_len > MEDIA_DATAGRAM_LEN_MAX {
            self.metrics.record_rtcp_oversize();
            self.reject_untrusted_ingress_item(packet.len(), UntrustedIngressReason::Malformed);
            return None;
        }
        let graph = Arc::clone(&self.graph);
        let (mut guard, now) = graph.lock_now();
        if !guard.quic_session_is_current(&channel, &key, self.id) {
            drop(guard);
            self.reject_stale_transport(packet.len());
            return None;
        }
        let packet_bytes = u64::try_from(packet.len()).expect("RTCP packet length fits u64");
        if guard.charge_rtcp_feedback(&channel, &key, packet_bytes, now)
            == crate::sfu::ingress_limit::IngressDecision::Drop
        {
            guard.record_rtcp_feedback_drop();
            self.metrics
                .record_media_drop(QuicMediaDropReason::RtcpBudget, packet.len());
            return None;
        }
        let mut repairs = Vec::new();
        let parsed = crate::sfu::rtcp::visit_subscriber_feedback(
            packet,
            &mut self.rtcp_feedback_scratch,
            |relay| {
                dispatch_rtcp_feedback(
                    RtcpFeedbackContext {
                        graph: &mut guard,
                        channel: &channel,
                        key: &key,
                        now,
                        repairs: &mut repairs,
                    },
                    relay,
                );
            },
        );
        if parsed.is_err() {
            guard.record_rtcp_feedback_drop();
            self.reject_untrusted_ingress(UntrustedIngress {
                graph: guard,
                channel,
                key,
                packet_len: packet.len(),
                now,
                reason: UntrustedIngressReason::Malformed,
            });
            return None;
        }
        drop(guard);
        Some((channel, repairs))
    }

    pub(super) async fn handle_request_keyframe(&mut self, ssrc: u32) -> bool {
        let Some(bound) = self.bound.as_ref() else {
            return true;
        };
        let channel = Arc::clone(&bound.channel);
        let key = bound.key.clone();
        if self
            .keyframe_request_budget
            .charge(keyframe_request_clock::now(&key))
            == KeyframeRequestVerdict::Drop
        {
            self.metrics
                .record_keyframe_request_drop(KeyframeRequestDropReason::Budget);
            return true;
        }
        let graph = Arc::clone(&self.graph);
        let (mut guard, now) = graph.lock_now();
        if !guard.quic_session_is_current(&channel, &key, self.id) {
            drop(guard);
            self.reject_stale_transport(0);
            return false;
        }
        let Some(authorized) = guard.authorize_subscriber_keyframe_relay(&channel, &key, ssrc)
        else {
            self.metrics
                .record_keyframe_request_drop(KeyframeRequestDropReason::Unauthorised);
            return true;
        };
        if let KeyframeRelayDecision::Deliver(rtcp) =
            guard.prepare_authorized_keyframe_relay(&channel, authorized, now)
        {
            rtcp.deliver();
        }
        true
    }

    pub(super) fn reject_stale_transport(&mut self, dropped_bytes: usize) -> bool {
        if dropped_bytes > 0 {
            self.metrics
                .record_media_drop(QuicMediaDropReason::StaleSession, dropped_bytes);
        }
        self.rejecting_untrusted_ingress = true;
        self.connection.close(
            MEDIA_SERVER_UNKNOWN_TOKEN_CLOSE_CODE,
            b"stale voice transport",
        );
        false
    }
}
