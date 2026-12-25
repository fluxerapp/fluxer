// SPDX-License-Identifier: AGPL-3.0-or-later

use super::{
    BufMut, Bytes, BytesMut, CONTROL_FRAME_LEN_MAX, ControlMessage, DATAGRAM_MEDIA, DATAGRAM_RTCP,
    DATAGRAM_RTX, EgressPayload, EgressRtpIdentity, IngestMeta, MediaRecvStream,
    MediaTransportError, QuicEgress, RTP_PROBE_PAYLOAD_TYPE, RTP_TRANSPORT_CC_EXTENSION_ID,
    RtpHeaderView, RtpOneByteHeaderExtension, TrackSource,
    VOICE_MEDIA_CAP_RELIABLE_KEYFRAME_STREAM, build_egress_rtp_header, parse_header_view,
    rtp_media_payload_len, transport_cc_sequence, try_decode_control_framed,
};
use crate::sfu::forward::bwe_probe::DownlinkProbePacket;
use crate::sfu::forward::rtp_header::{EgressRtpHeader, egress_rtp_header_len_max};
use fluxer_voice_protocol::rtp::packet::RtpCsrcs;
use fluxer_voice_protocol::signalling::VOICE_MEDIA_CAP_DOWNLINK_PROBES;

const RTP_PADDING_BIT: u8 = 0x20;
use fluxer_voice_protocol::media_contract::{
    MEDIA_DATAGRAM_KIND_LEN, MEDIA_DATAGRAM_LEN_MAX, RTP_REPAIRED_RID_EXTENSION_ID,
    RTP_RID_EXTENSION_ID,
};
use fluxer_voice_protocol::rtp::packet::RTX_ORIGINAL_SEQUENCE_LEN;

pub(super) fn egress_rtp_header(
    egress: &QuicEgress,
    transport_cc: Option<RtpOneByteHeaderExtension>,
) -> Option<EgressRtpHeader> {
    if !egress_has_rtp_payload(egress) {
        return None;
    }
    build_egress_rtp_header(
        EgressRtpIdentity {
            payload_type: egress.payload_type,
            sequence: egress.sequence,
            timestamp: egress.timestamp,
            ssrc: egress.egress_ssrc,
            marker: egress.marker,
            csrcs: egress.csrcs,
        },
        egress.header_extension,
        transport_cc,
    )
}

pub(super) fn write_egress_media_datagram(
    egress: &QuicEgress,
    transport_cc: RtpOneByteHeaderExtension,
    buf: &mut BytesMut,
) -> Option<()> {
    assert!(buf.is_empty());
    if !egress_has_rtp_payload(egress) {
        return None;
    }
    let header = egress_rtp_header(egress, Some(transport_cc))?;
    let payload = egress.payload.as_slice();
    let kind = if egress.source == TrackSource::Rtx {
        DATAGRAM_RTX
    } else {
        DATAGRAM_MEDIA
    };
    let encoded_len = MEDIA_DATAGRAM_KIND_LEN
        .checked_add(header.as_slice().len())
        .and_then(|len| len.checked_add(payload.len()))
        .expect("bounded media datagram length fits usize");
    if encoded_len > MEDIA_DATAGRAM_LEN_MAX {
        return None;
    }
    assert!(encoded_len <= buf.capacity());
    buf.put_u8(kind);
    buf.extend_from_slice(header.as_slice());
    buf.extend_from_slice(payload);
    Some(())
}

pub(super) fn write_egress_rtcp_datagram(datagram: &[u8], buf: &mut BytesMut) {
    assert!(buf.is_empty());
    assert!(!datagram.is_empty());
    let encoded_len = datagram
        .len()
        .checked_add(1)
        .expect("bounded RTCP datagram length fits usize");
    assert!(encoded_len <= buf.capacity());
    buf.put_u8(DATAGRAM_RTCP);
    buf.extend_from_slice(datagram);
}

fn egress_has_rtp_payload(egress: &QuicEgress) -> bool {
    if egress.egress_ssrc == 0 {
        return false;
    }
    egress.payload_len() > 0
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum IngressRtpKind {
    Media,
    Rtx,
    Keyframe,
}

pub(super) struct ParsedIngressRtp {
    pub(super) meta: IngestMeta,
    pub(super) transport_cc: Option<u16>,
    pub(super) payload: EgressPayload,
    pub(super) packet_len: usize,
    pub(super) payload_len: usize,
    pub(super) padding_only: bool,
}
pub(super) fn reliable_keyframe_stream_negotiated(media_capabilities: u64) -> bool {
    media_capabilities & VOICE_MEDIA_CAP_RELIABLE_KEYFRAME_STREAM != 0
}

pub(super) fn downlink_probes_negotiated(media_capabilities: u64) -> bool {
    media_capabilities & VOICE_MEDIA_CAP_DOWNLINK_PROBES != 0
}

pub(super) fn write_egress_probe_datagram(
    probe: &DownlinkProbePacket,
    transport_cc: RtpOneByteHeaderExtension,
    buf: &mut BytesMut,
) -> Option<()> {
    assert!(buf.is_empty());
    let (identity, padding_len) = match probe {
        DownlinkProbePacket::Rtx {
            ssrc,
            payload_type,
            sequence,
            timestamp,
            marker,
            ..
        } => (
            EgressRtpIdentity {
                payload_type: *payload_type,
                sequence: *sequence,
                timestamp: *timestamp,
                ssrc: *ssrc,
                marker: *marker,
                csrcs: RtpCsrcs::default(),
            },
            0,
        ),
        DownlinkProbePacket::Padding {
            ssrc,
            payload_type,
            sequence,
            timestamp,
            padding_len,
        } => (
            EgressRtpIdentity {
                payload_type: *payload_type,
                sequence: *sequence,
                timestamp: *timestamp,
                ssrc: *ssrc,
                marker: false,
                csrcs: RtpCsrcs::default(),
            },
            *padding_len,
        ),
    };
    if identity.ssrc == 0 {
        return None;
    }
    let header = build_egress_rtp_header(identity, None, Some(transport_cc))?;
    let encoded_len = MEDIA_DATAGRAM_KIND_LEN
        .checked_add(header.as_slice().len())
        .and_then(|len| len.checked_add(probe.rtx_payload_len()))
        .expect("bounded probe datagram length fits usize");
    if encoded_len > MEDIA_DATAGRAM_LEN_MAX {
        return None;
    }
    assert!(encoded_len <= buf.capacity());
    buf.put_u8(DATAGRAM_RTX);
    buf.extend_from_slice(header.as_slice());
    match probe {
        DownlinkProbePacket::Rtx {
            original_sequence,
            payload,
            ..
        } => {
            buf.extend_from_slice(&original_sequence.to_be_bytes());
            buf.extend_from_slice(payload.as_slice());
        }
        DownlinkProbePacket::Padding { .. } => {
            assert!(padding_len > 0);
            buf[MEDIA_DATAGRAM_KIND_LEN] |= RTP_PADDING_BIT;
            buf.put_bytes(0, usize::from(padding_len) - 1);
            buf.put_u8(padding_len);
        }
    }
    assert_eq!(buf.len(), encoded_len);
    Some(())
}

pub(super) fn rtp_kind_matches_source(kind: IngressRtpKind, source: TrackSource) -> bool {
    match kind {
        IngressRtpKind::Media => source != TrackSource::Rtx,
        IngressRtpKind::Rtx => source == TrackSource::Rtx,
        IngressRtpKind::Keyframe => source.is_video(),
    }
}

pub(super) fn is_capacity_probe(
    kind: IngressRtpKind,
    source: TrackSource,
    packet: &ParsedIngressRtp,
) -> bool {
    if kind != IngressRtpKind::Media {
        return false;
    }
    if source != TrackSource::Mic {
        return false;
    }
    if !packet.padding_only {
        return false;
    }
    if packet.meta.payload_type != RTP_PROBE_PAYLOAD_TYPE {
        return false;
    }
    packet.transport_cc.is_some()
}

pub(super) fn parse_ingress_rtp(
    packet: Bytes,
    kind: IngressRtpKind,
) -> Result<ParsedIngressRtp, ()> {
    let packet_len = packet.len();
    let (header, header_len) = parse_header_view(&packet).map_err(|_| ())?;
    if header_len > packet_len {
        return Err(());
    }
    let payload_len =
        rtp_media_payload_len(&packet[header_len..], header.padding).map_err(|_| ())?;
    if !rtp_payload_presence_is_valid(payload_len, header.padding) {
        return Err(());
    }
    let payload_end = header_len.checked_add(payload_len).ok_or(())?;
    if payload_end > packet_len {
        return Err(());
    }
    let transport_cc = ingress_transport_cc_sequence(&header);
    let meta = IngestMeta {
        payload_type: header.payload_type,
        sequence: header.sequence,
        timestamp: header.timestamp,
        ssrc: header.ssrc,
        marker: header.marker,
        csrcs: header.csrcs,
        header_extension: header.header_extension,
        keyframe: kind == IngressRtpKind::Keyframe,
        keyframe_start: false,
    };
    let padding_only = if header.padding {
        payload_len == 0
    } else {
        false
    };
    let payload = EgressPayload::from_bytes(packet.slice(header_len..payload_end));
    Ok(ParsedIngressRtp {
        meta,
        transport_cc,
        payload,
        packet_len,
        payload_len,
        padding_only,
    })
}

pub(super) fn ingress_rtp_fits_egress(kind: IngressRtpKind, parsed: &ParsedIngressRtp) -> bool {
    let (header_extension, payload_len) = match kind {
        IngressRtpKind::Media | IngressRtpKind::Keyframe => {
            (parsed.meta.header_extension, parsed.payload_len)
        }
        IngressRtpKind::Rtx => {
            let payload_len = parsed.payload_len.saturating_sub(RTX_ORIGINAL_SEQUENCE_LEN);
            let header_extension = parsed.meta.header_extension.map(|extension| {
                extension
                    .replace_id(RTP_REPAIRED_RID_EXTENSION_ID, RTP_RID_EXTENSION_ID)
                    .unwrap_or(extension)
            });
            (header_extension, payload_len)
        }
    };
    let Some(header_len) = egress_rtp_header_len_max(parsed.meta.csrcs, header_extension) else {
        return false;
    };
    MEDIA_DATAGRAM_KIND_LEN
        .checked_add(header_len)
        .and_then(|len| len.checked_add(payload_len))
        .is_some_and(|len| len <= MEDIA_DATAGRAM_LEN_MAX)
}

fn rtp_payload_presence_is_valid(payload_len: usize, padding: bool) -> bool {
    if payload_len > 0 {
        return true;
    }
    padding
}

pub(super) fn ingress_transport_cc_sequence(header: &RtpHeaderView) -> Option<u16> {
    let extensions = header.header_extension?;
    let extension = extensions.extension_by_id(RTP_TRANSPORT_CC_EXTENSION_ID)?;
    transport_cc_sequence(extension).ok()
}

pub(crate) enum ControlReadOutcome {
    Message(ControlMessage),
    Closed,
    TimedOut,
    TransportFailure,
    MalformedProtocol,
}

pub(crate) async fn read_control_message(
    recv: &mut MediaRecvStream,
    buffer: &mut BytesMut,
) -> ControlReadOutcome {
    loop {
        match try_decode_control_framed(buffer) {
            Ok(Some(message)) => return ControlReadOutcome::Message(message),
            Ok(None) => {}
            Err(_) => return ControlReadOutcome::MalformedProtocol,
        }
        let remaining = match CONTROL_FRAME_LEN_MAX.checked_sub(buffer.len()) {
            Some(remaining) => remaining,
            None => return ControlReadOutcome::MalformedProtocol,
        };
        if remaining == 0 {
            return ControlReadOutcome::MalformedProtocol;
        }
        let chunk = match recv.read_chunk(remaining).await {
            Ok(Some(chunk)) => chunk,
            Ok(None) => {
                if buffer.is_empty() {
                    return ControlReadOutcome::Closed;
                }
                return ControlReadOutcome::MalformedProtocol;
            }
            Err(MediaTransportError::Closed) => return ControlReadOutcome::Closed,
            Err(MediaTransportError::TimedOut) => return ControlReadOutcome::TimedOut,
            Err(
                MediaTransportError::TransportFailure
                | MediaTransportError::ReadFailure
                | MediaTransportError::WriteFailure,
            ) => return ControlReadOutcome::TransportFailure,
        };
        if chunk.is_empty() {
            return ControlReadOutcome::MalformedProtocol;
        }
        buffer.extend_from_slice(&chunk);
        assert!(buffer.len() <= CONTROL_FRAME_LEN_MAX);
    }
}
