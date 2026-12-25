// SPDX-License-Identifier: AGPL-3.0-or-later

use bytes::Bytes;
use fluxer_voice_protocol::quic::protocol::MediaDatagramKind;
use fluxer_voice_protocol::rtp::{
    RtpFrame, RtpOneByteHeaderExtension, VoiceRtpError, build_audio_red,
    build_rtp_header_bytes_with_extensions,
};

use crate::CoreError;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RtpPacketParts {
    pub payload_type: u8,
    pub sequence: u16,
    pub timestamp: u32,
    pub ssrc: u32,
    pub marker: bool,
}

pub fn encode_rtp_packet(
    parts: RtpPacketParts,
    extensions: &[RtpOneByteHeaderExtension],
    payload: &[&[u8]],
    out: &mut Vec<u8>,
) -> Result<(), CoreError> {
    if payload.iter().all(|slice| slice.is_empty()) {
        return Err(VoiceRtpError::EmptyPayload.into());
    }
    let frame = RtpFrame {
        payload_type: parts.payload_type,
        sequence: parts.sequence,
        timestamp: parts.timestamp,
        ssrc: parts.ssrc,
        marker: parts.marker,
        header_extension: None,
        payload: Bytes::new(),
    };
    let header = build_rtp_header_bytes_with_extensions(&frame, extensions)?;
    out.extend_from_slice(header.as_slice());
    for slice in payload {
        out.extend_from_slice(slice);
    }
    Ok(())
}

pub fn encode_media_datagram(
    kind: MediaDatagramKind,
    parts: RtpPacketParts,
    extensions: &[RtpOneByteHeaderExtension],
    payload: &[&[u8]],
    out: &mut Vec<u8>,
) -> Result<(), CoreError> {
    if kind == MediaDatagramKind::Rtcp {
        return Err(VoiceRtpError::Marshal.into());
    }
    let start = out.len();
    out.push(kind.value());
    if let Err(error) = encode_rtp_packet(parts, extensions, payload, out) {
        out.truncate(start);
        return Err(error);
    }
    Ok(())
}

pub fn encode_red_payload(
    inner_payload_type: u8,
    primary: &[u8],
    previous: Option<&[u8]>,
) -> Result<Bytes, CoreError> {
    let primary = Bytes::copy_from_slice(primary);
    let previous = previous.map(Bytes::copy_from_slice);
    Ok(build_audio_red(
        inner_payload_type,
        &primary,
        previous.as_ref(),
    )?)
}
