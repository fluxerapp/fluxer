// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{HashMap, VecDeque};
use std::time::Instant;

use bytes::{BufMut, Bytes, BytesMut};
use fluxer_voice_protocol::media_contract::{
    DATAGRAM_FEC, DATAGRAM_MEDIA, DATAGRAM_RTX, MEDIA_DATAGRAM_KIND_LEN, MEDIA_DATAGRAM_LEN_MAX,
    RTP_VIDEO_FEC_PAYLOAD_TYPE,
};
use fluxer_voice_protocol::rtp::fec::{
    FecController, FecDecoder, FecEncoder, FecMediaPacket, ProtectionMeter,
};
use fluxer_voice_protocol::rtp::packet::{RtpCsrcs, RtpFrame};
use fluxer_voice_protocol::rtp::rtp_header_encode::build_rtp_header_bytes_with_extensions;
use fluxer_voice_protocol::rtp::rtp_header_parse::parse_header_view;
use fluxer_voice_protocol::signalling::VOICE_MEDIA_CAP_VIDEO_FEC;
use fluxer_voice_protocol::time::Micros;

use super::transport_quic_framing::{
    IngressRtpKind, ParsedIngressRtp, ingress_transport_cc_sequence,
};
use super::transport_quic_ingress::UntrustedIngressReason;
use super::transport_quic_session::QuicSession;
use super::{Arc, QuicEgress, TrackSource};
use crate::sfu::forward::DownlinkTransportCcSender;
use crate::sfu::forward::rtp_header::{EgressRtpIdentity, build_egress_rtp_header};
use crate::sfu::session::SessionKey;

pub(super) const FEC_STREAMS_MAX: usize = 32;
const FEC_FRAME_RATE_DEFAULT: f64 = 30.0;
const FEC_FRAME_RATE_SMOOTHING: f64 = 0.9;
const RTP_VIDEO_CLOCK_RATE: u32 = 90_000;

pub(super) fn video_fec_negotiated(media_capabilities: u64) -> bool {
    media_capabilities & VOICE_MEDIA_CAP_VIDEO_FEC != 0
}

pub(super) struct EgressFec {
    publisher: SessionKey,
    source: TrackSource,
    encoder: FecEncoder,
    last_timestamp: Option<u32>,
    frame_rate: f64,
}

impl EgressFec {
    fn new(publisher: &SessionKey, source: TrackSource) -> Self {
        Self {
            publisher: publisher.clone(),
            source,
            encoder: FecEncoder::new(),
            last_timestamp: None,
            frame_rate: FEC_FRAME_RATE_DEFAULT,
        }
    }

    fn observe_frame(&mut self, timestamp: u32) {
        if let Some(last) = self.last_timestamp {
            let step = timestamp.wrapping_sub(last);
            if step == 0 {
                return;
            }
            if step < RTP_VIDEO_CLOCK_RATE {
                let rate = f64::from(RTP_VIDEO_CLOCK_RATE) / f64::from(step);
                self.frame_rate = FEC_FRAME_RATE_SMOOTHING * self.frame_rate
                    + (1.0 - FEC_FRAME_RATE_SMOOTHING) * rate;
            }
        }
        self.last_timestamp = Some(timestamp);
    }
}

struct GeneratedFec {
    sequence: u16,
    timestamp: u32,
    end: usize,
}

pub(super) struct NodeFec {
    epoch: Instant,
    pub(super) ingress: HashMap<u32, FecDecoder>,
    pub(super) recovered: VecDeque<Bytes>,
    egress: HashMap<u32, EgressFec>,
    control: FecController,
    generated: Vec<GeneratedFec>,
    generated_bodies: Vec<u8>,
    sender: Option<DownlinkTransportCcSender>,
    protection: ProtectionMeter,
}

impl NodeFec {
    pub(super) fn new(epoch: Instant) -> Self {
        Self {
            epoch,
            ingress: HashMap::new(),
            recovered: VecDeque::new(),
            egress: HashMap::new(),
            control: FecController::new(),
            generated: Vec::new(),
            generated_bodies: Vec::new(),
            sender: None,
            protection: ProtectionMeter::new(),
        }
    }

    fn micros(&self, now: Instant) -> Micros {
        Micros(
            u64::try_from(now.saturating_duration_since(self.epoch).as_micros())
                .unwrap_or(u64::MAX),
        )
    }

    pub(super) fn open_ingress(&mut self, ssrc: u32, live: impl Fn(u32) -> bool) -> bool {
        if self.ingress.contains_key(&ssrc) {
            return true;
        }
        if self.ingress.len() >= FEC_STREAMS_MAX {
            self.ingress.retain(|ssrc, _| live(*ssrc));
        }
        if self.ingress.len() >= FEC_STREAMS_MAX {
            return false;
        }
        self.ingress.insert(ssrc, FecDecoder::new());
        true
    }

    pub(super) fn forget_sink(&mut self, publisher: &SessionKey, source: TrackSource) {
        self.egress
            .retain(|_, stream| stream.source != source || stream.publisher != *publisher);
        if self.egress.is_empty() {
            self.end_protection();
        }
    }

    pub(super) fn forget_sinks(&mut self) {
        self.egress.clear();
        self.end_protection();
    }

    fn end_protection(&mut self) {
        self.protection = ProtectionMeter::new();
        if let Some(sender) = self.sender.take() {
            sender.clear_protection_share();
        }
    }

    pub(super) fn store_ingress(&mut self, kind: IngressRtpKind, parsed: &ParsedIngressRtp) {
        if kind != IngressRtpKind::Media || parsed.padding_only {
            return;
        }
        let Some(decoder) = self.ingress.get_mut(&parsed.meta.ssrc) else {
            return;
        };
        let ssrc = parsed.meta.ssrc;
        let recovered = &mut self.recovered;
        decoder.on_media(
            &FecMediaPacket {
                sequence: parsed.meta.sequence,
                payload_type: parsed.meta.payload_type,
                marker: parsed.meta.marker,
                timestamp: parsed.meta.timestamp,
                extensions: parsed.meta.header_extension,
                payload: parsed.payload.as_slice(),
            },
            &mut |packet| {
                if let Some(bytes) = rebuild_packet(ssrc, &packet) {
                    recovered.push_back(bytes);
                }
            },
        );
    }

    fn encode_egress(
        &mut self,
        ssrc: u32,
        publisher: &SessionKey,
        source: TrackSource,
        packet: &FecMediaPacket<'_>,
        now: Instant,
    ) {
        if !self.egress.contains_key(&ssrc) && self.egress.len() >= FEC_STREAMS_MAX {
            return;
        }
        let micros = self.micros(now);
        let Self {
            egress: streams,
            control,
            generated,
            generated_bodies,
            ..
        } = self;
        let stream = streams
            .entry(ssrc)
            .and_modify(|stream| {
                if stream.source != source || stream.publisher != *publisher {
                    *stream = EgressFec::new(publisher, source);
                }
            })
            .or_insert_with(|| EgressFec::new(publisher, source));
        stream.observe_frame(packet.timestamp);
        stream
            .encoder
            .set_params(control.params(stream.frame_rate, micros));
        stream.encoder.push(packet, &mut |generated_packet| {
            generated_bodies.extend_from_slice(generated_packet.body);
            generated.push(GeneratedFec {
                sequence: generated_packet.sequence,
                timestamp: generated_packet.timestamp,
                end: generated_bodies.len(),
            });
        });
    }

    fn observe_downlink(&mut self, sender: &DownlinkTransportCcSender, now: Instant) {
        self.control.set_round_trip_time(sender.rtt());
        let (lost, received) = sender.take_feedback_loss();
        if lost + received > 0 {
            let micros = self.micros(now);
            self.control.observe_packets(lost, received, micros);
        }
    }

    fn account(
        &mut self,
        protection: bool,
        len: usize,
        now: Instant,
        sender: &DownlinkTransportCcSender,
    ) {
        let micros = self.micros(now);
        if let Some(share) = self.protection.on_sent(protection, len, micros) {
            sender.set_protection_share(share, now);
        }
    }
}

fn rebuild_packet(
    ssrc: u32,
    packet: &fluxer_voice_protocol::rtp::fec::FecRecovered<'_>,
) -> Option<Bytes> {
    let frame = RtpFrame {
        payload_type: packet.payload_type,
        sequence: packet.sequence,
        timestamp: packet.timestamp,
        ssrc,
        marker: packet.marker,
        header_extension: None,
        payload: Bytes::new(),
    };
    let header =
        build_rtp_header_bytes_with_extensions(&frame, packet.extensions.as_slice()).ok()?;
    let mut bytes = BytesMut::with_capacity(header.len() + packet.payload.len());
    bytes.extend_from_slice(header.as_slice());
    bytes.extend_from_slice(packet.payload);
    Some(bytes.freeze())
}

impl QuicSession {
    pub(super) fn video_fec_negotiated(&self) -> bool {
        video_fec_negotiated(self.media_capabilities)
    }

    pub(super) async fn ingest_fec(&mut self, packet: Bytes) {
        let packet_len = packet.len();
        self.metrics.record_media_ingress(packet_len);
        if !self.video_fec_negotiated() {
            self.reject_untrusted_ingress_item(
                packet_len,
                UntrustedIngressReason::UnknownDatagramKind,
            );
            return;
        }
        let Ok((header, header_len)) = parse_header_view(&packet) else {
            self.reject_untrusted_ingress_item(packet_len, UntrustedIngressReason::Malformed);
            return;
        };
        if header.payload_type != RTP_VIDEO_FEC_PAYLOAD_TYPE
            || header.padding
            || header_len >= packet_len
        {
            self.reject_untrusted_ingress_item(packet_len, UntrustedIngressReason::Malformed);
            return;
        }
        let Some(bound) = self.bound.as_ref() else {
            return;
        };
        let channel = Arc::clone(&bound.channel);
        let key = bound.key.clone();
        let graph = Arc::clone(&self.graph);
        {
            let (mut graph, now) = graph.lock_now();
            if !graph.quic_session_is_current(&channel, &key, self.id) {
                drop(graph);
                self.reject_stale_transport(packet_len);
                return;
            }
            let video = graph
                .channel_ref(&channel)
                .and_then(|entry| entry.sessions.get(&key))
                .and_then(|session| session.source_for_ssrc(header.ssrc))
                .is_some_and(TrackSource::is_video);
            if !video {
                drop(graph);
                self.reject_untrusted_ingress_item(packet_len, UntrustedIngressReason::UnknownSsrc);
                return;
            }
            if let Some(sequence) = ingress_transport_cc_sequence(&header) {
                graph.observe_transport_cc(&channel, header.ssrc, sequence, now);
            }
            let session = graph
                .channel_ref(&channel)
                .and_then(|entry| entry.sessions.get(&key));
            self.fec.open_ingress(header.ssrc, |ssrc| {
                session
                    .and_then(|session| session.source_for_ssrc(ssrc))
                    .is_some_and(TrackSource::is_video)
            });
        }
        let ssrc = header.ssrc;
        let NodeFec {
            ingress, recovered, ..
        } = &mut self.fec;
        let Some(decoder) = ingress.get_mut(&ssrc) else {
            return;
        };
        let decoded = decoder.on_fec(&packet[header_len..], &mut |packet| {
            if let Some(bytes) = rebuild_packet(ssrc, &packet) {
                recovered.push_back(bytes);
            }
        });
        if decoded.is_err() {
            self.reject_untrusted_ingress_item(packet_len, UntrustedIngressReason::Malformed);
            return;
        }
        self.ingest_fec_recovered().await;
    }

    pub(super) async fn ingest_fec_recovered(&mut self) {
        while let Some(packet) = self.fec.recovered.pop_front() {
            if !self.ingest_rtp(packet, IngressRtpKind::Media).await {
                self.fec.recovered.clear();
                return;
            }
        }
    }

    pub(super) fn protect_egress(
        &mut self,
        egress: &QuicEgress,
        sent: &[u8],
        sender: &DownlinkTransportCcSender,
        len_max: Option<usize>,
        now: Instant,
    ) {
        if !self.video_fec_negotiated() || egress.keyframe {
            return;
        }
        let Some((&kind, rtp)) = sent.split_first() else {
            return;
        };
        if kind == DATAGRAM_RTX {
            self.fec.account(true, sent.len(), now, sender);
            return;
        }
        if kind != DATAGRAM_MEDIA || !egress.source.is_video() {
            return;
        }
        let Ok((header, header_len)) = parse_header_view(rtp) else {
            return;
        };
        if header.padding || header_len >= rtp.len() {
            return;
        }
        self.fec.account(false, sent.len(), now, sender);
        self.fec.observe_downlink(sender, now);
        if !self
            .fec
            .sender
            .as_ref()
            .is_some_and(|known| known.same_downlink(sender))
        {
            self.fec.sender = Some(sender.clone());
        }
        let ssrc = header.ssrc;
        self.fec.encode_egress(
            ssrc,
            &egress.publisher,
            egress.source,
            &FecMediaPacket {
                sequence: header.sequence,
                payload_type: header.payload_type,
                marker: header.marker,
                timestamp: header.timestamp,
                extensions: header.header_extension,
                payload: &rtp[header_len..],
            },
            now,
        );
        if self.fec.generated.is_empty() {
            return;
        }
        let mut generated = std::mem::take(&mut self.fec.generated);
        let mut bodies = std::mem::take(&mut self.fec.generated_bodies);
        let mut start = 0;
        for packet in &generated {
            let body = &bodies[start..packet.end];
            self.write_fec(
                ssrc,
                packet.sequence,
                packet.timestamp,
                body,
                sender,
                len_max,
                now,
            );
            start = packet.end;
        }
        generated.clear();
        bodies.clear();
        self.fec.generated = generated;
        self.fec.generated_bodies = bodies;
    }

    #[allow(clippy::too_many_arguments)]
    fn write_fec(
        &mut self,
        ssrc: u32,
        sequence: u16,
        timestamp: u32,
        body: &[u8],
        sender: &DownlinkTransportCcSender,
        len_max: Option<usize>,
        now: Instant,
    ) {
        let Some(mut buffer) = self.datagram_buffers.borrow_mut().acquire() else {
            return;
        };
        let transport_cc = sender.begin_send();
        let Some(header) = build_egress_rtp_header(
            EgressRtpIdentity {
                payload_type: RTP_VIDEO_FEC_PAYLOAD_TYPE,
                sequence,
                timestamp,
                ssrc,
                marker: false,
                csrcs: RtpCsrcs::default(),
            },
            None,
            Some(transport_cc.extension()),
        ) else {
            self.datagram_buffers.borrow_mut().release_unencoded(buffer);
            transport_cc.abort();
            return;
        };
        let encoded_len = MEDIA_DATAGRAM_KIND_LEN + header.as_slice().len() + body.len();
        let ceiling = len_max.map_or(0, |len| len.min(MEDIA_DATAGRAM_LEN_MAX));
        if encoded_len > ceiling || encoded_len > buffer.capacity() {
            self.datagram_buffers.borrow_mut().release_unencoded(buffer);
            transport_cc.abort();
            return;
        }
        buffer.put_u8(DATAGRAM_FEC);
        buffer.extend_from_slice(header.as_slice());
        buffer.extend_from_slice(body);
        let encoded = self.datagram_buffers.borrow_mut().retain_encoded(buffer);
        let rtp_len = encoded.len() - MEDIA_DATAGRAM_KIND_LEN;
        match self.connection.send_datagram(encoded) {
            Ok(()) => {
                transport_cc.commit(now, rtp_len);
                self.metrics.record_media_egress(rtp_len);
                self.fec
                    .account(true, rtp_len + MEDIA_DATAGRAM_KIND_LEN, now, sender);
            }
            Err(_) => transport_cc.abort(),
        }
    }
}
