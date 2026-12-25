// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{
    VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX, VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX,
};
use bytes::Bytes;

use crate::video_rtp::codec::PacketizedVideoPayload;
use crate::video_rtp::depacketizer::{FrameAssembler, FrameSink, ReassemblingDepacketizer};
use crate::video_rtp::depacketizer_payload_arena::{
    DepacketizedVideoPayload, DepacketizerPayloadLane,
};
use crate::video_rtp::error::VideoRtpError;
use crate::video_rtp::rtp::validate_packetizer_payload_len_max;
use crate::video_rtp::temporal::TemporalPicture;

pub const VP9_PACKETS_PER_FRAME_MAX: usize = VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX;
pub const VP9_FRAME_LEN_MAX: usize = VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX;

const VP9_PAYLOAD_HEADER_LEN: usize = 1;
const VP9_LAYERED_PAYLOAD_HEADER_LEN: usize = 3;
const VP9_LAYER_INDICES: u8 = 0x20;
const VP9_TEMPORAL_ID_MAX: u8 = 7;
const VP9_TEMPORAL_ID_SHIFT: u8 = 5;
const VP9_SWITCHING_UP_POINT: u8 = 0x10;
const VP9_INTER_PICTURE_PREDICTED: u8 = 0x40;
const VP9_BEGIN_FRAME: u8 = 0x08;
const VP9_END_FRAME: u8 = 0x04;
const VP9_REFERENCE_INDICES_MAX: usize = 3;
const VP9_FRAME_MARKER: u8 = 0b10;
const VP9_PROFILE_RESERVED: u8 = 0;
const VP9_SCALABILITY_RESERVED_MASK: u8 = 0x07;
const VP9_PICTURE_RESERVED_MASK: u8 = 0x03;

pub(crate) fn packetize_protected_vp9_with_payload_len_max_into(
    plaintext: &[u8],
    frame: &Bytes,
    payload_len_max: usize,
    packet_count_max: usize,
    temporal: Option<TemporalPicture>,
    payloads: &mut Vec<PacketizedVideoPayload>,
) -> Result<(), VideoRtpError> {
    assert!(packet_count_max > 0);
    assert!(payloads.is_empty());
    validate_packetizer_payload_len_max(payload_len_max)?;
    let predicted = validate_frame(plaintext)?;
    validate_frame_len(frame)?;
    let mut layer = [0u8; VP9_LAYERED_PAYLOAD_HEADER_LEN];
    let header_len = write_vp9_layer_indices(temporal, predicted, &mut layer)?;
    let chunk_len = payload_len_max - header_len;
    let packet_count = frame.len().div_ceil(chunk_len);
    let packet_count_max = packet_count_max.min(VP9_PACKETS_PER_FRAME_MAX);
    if packet_count > packet_count_max {
        return Err(VideoRtpError::PacketCountTooLarge {
            count: packet_count,
            limit: packet_count_max,
        });
    }
    payloads.reserve(packet_count);
    for (index, chunk) in frame.chunks(chunk_len).enumerate() {
        let first = index == 0;
        let last = index + 1 == packet_count;
        let mut descriptor = layer;
        descriptor[0] |= if predicted {
            VP9_INTER_PICTURE_PREDICTED
        } else {
            0
        } | if first { VP9_BEGIN_FRAME } else { 0 }
            | if last { VP9_END_FRAME } else { 0 };
        let chunk_start = index
            .checked_mul(chunk_len)
            .ok_or(VideoRtpError::PacketCountOverflow)?;
        let chunk_end = chunk_start
            .checked_add(chunk.len())
            .ok_or(VideoRtpError::PacketCountOverflow)?;
        let payload = PacketizedVideoPayload::new(
            &descriptor[..header_len],
            frame.slice(chunk_start..chunk_end),
        );
        assert_eq!(payload.len(), header_len + chunk.len());
        payloads.push(payload);
    }
    assert_eq!(payloads.len(), packet_count);
    assert!(payloads.len() <= packet_count_max);
    Ok(())
}

fn write_vp9_layer_indices(
    temporal: Option<TemporalPicture>,
    predicted: bool,
    layer: &mut [u8; VP9_LAYERED_PAYLOAD_HEADER_LEN],
) -> Result<usize, VideoRtpError> {
    let Some(temporal) = temporal else {
        return Ok(VP9_PAYLOAD_HEADER_LEN);
    };
    let intra_above_base = !predicted && temporal.temporal_id != 0;
    if temporal.temporal_id > VP9_TEMPORAL_ID_MAX || intra_above_base {
        return Err(VideoRtpError::MalformedPayload);
    }
    *layer = [
        VP9_LAYER_INDICES,
        (temporal.temporal_id << VP9_TEMPORAL_ID_SHIFT) | VP9_SWITCHING_UP_POINT,
        temporal.tl0_pic_idx,
    ];
    Ok(VP9_LAYERED_PAYLOAD_HEADER_LEN)
}

fn validate_frame(frame: &[u8]) -> Result<bool, VideoRtpError> {
    validate_frame_len(frame)?;
    vp9_frame_is_inter_picture_predicted(frame).ok_or(VideoRtpError::MalformedPayload)
}

fn validate_frame_len(frame: &[u8]) -> Result<(), VideoRtpError> {
    if frame.is_empty() {
        return Err(VideoRtpError::EmptyPayload);
    }
    if frame.len() > VP9_FRAME_LEN_MAX {
        return Err(VideoRtpError::PayloadTooLarge {
            len: frame.len(),
            limit: VP9_FRAME_LEN_MAX,
        });
    }
    Ok(())
}

fn vp9_frame_is_inter_picture_predicted(frame: &[u8]) -> Option<bool> {
    let mut bit_offset = 0usize;
    let marker = (read_bit(frame, &mut bit_offset)? << 1) | read_bit(frame, &mut bit_offset)?;
    if marker != VP9_FRAME_MARKER {
        return None;
    }
    let profile_low = read_bit(frame, &mut bit_offset)?;
    let profile_high = read_bit(frame, &mut bit_offset)?;
    let profile = profile_low | (profile_high << 1);
    let profile_reserved = if profile == 3 {
        read_bit(frame, &mut bit_offset)?
    } else {
        VP9_PROFILE_RESERVED
    };
    if profile_reserved != VP9_PROFILE_RESERVED {
        return None;
    }
    if read_bit(frame, &mut bit_offset)? != 0 {
        return Some(true);
    }
    let frame_type = read_bit(frame, &mut bit_offset)?;
    let show_frame = read_bit(frame, &mut bit_offset)?;
    read_bit(frame, &mut bit_offset)?;
    if frame_type == 0 {
        return Some(false);
    }
    let intra_only = show_frame == 0 && read_bit(frame, &mut bit_offset)? != 0;
    Some(!intra_only)
}

fn read_bit(bytes: &[u8], bit_offset: &mut usize) -> Option<u8> {
    let byte = *bytes.get(*bit_offset / 8)?;
    let shift = 7 - (*bit_offset % 8);
    *bit_offset = bit_offset.checked_add(1)?;
    Some((byte >> shift) & 1)
}

struct Vp9Assembler;

impl FrameAssembler for Vp9Assembler {
    fn accumulate(&mut self, sink: &mut FrameSink<'_>, payload: &Bytes) {
        sink.append(payload);
    }
}

pub(crate) struct Vp9PayloadDescriptor {
    pub(crate) payload_offset: usize,
    pub(crate) begins_frame: bool,
    pub(crate) ends_frame: bool,
    pub(crate) predicted: bool,
    pub(crate) temporal_id: Option<u8>,
    pub(crate) switching_up: bool,
}

pub(crate) fn parse_vp9_payload_descriptor(payload: &[u8]) -> Option<Vp9PayloadDescriptor> {
    let descriptor = *payload.first()?;
    let has_picture_id = descriptor & 0x80 != 0;
    let predicted = descriptor & 0x40 != 0;
    let has_layer = descriptor & 0x20 != 0;
    let flexible = descriptor & 0x10 != 0;
    let has_scalability = descriptor & 0x02 != 0;
    let flexible_without_picture_id = flexible && !has_picture_id;
    if flexible_without_picture_id {
        return None;
    }
    let mut offset = 1usize;
    let mut layer_temporal_id = None;
    let mut switching_up = false;
    if has_picture_id {
        let picture_id = *payload.get(offset)?;
        offset += 1;
        if picture_id & 0x80 != 0 {
            payload.get(offset)?;
            offset += 1;
        }
    }
    if has_layer {
        let layer = *payload.get(offset)?;
        offset += 1;
        let temporal_id = layer >> 5;
        layer_temporal_id = Some(temporal_id);
        switching_up = layer & 0x10 != 0;
        if !predicted && temporal_id != 0 {
            return None;
        }
        let base_layer_with_dependency = (layer >> 1) & 0x07 == 0 && layer & 1 != 0;
        if base_layer_with_dependency {
            return None;
        }
        if !flexible {
            payload.get(offset)?;
            offset += 1;
        }
    }
    let has_reference_indices = flexible && predicted;
    if has_reference_indices {
        offset = skip_reference_indices(payload, offset)?;
    }
    if has_scalability {
        offset = skip_scalability_structure(payload, offset)?;
    }
    if offset >= payload.len() {
        return None;
    }
    Some(Vp9PayloadDescriptor {
        payload_offset: offset,
        begins_frame: descriptor & VP9_BEGIN_FRAME != 0,
        ends_frame: descriptor & VP9_END_FRAME != 0,
        predicted,
        temporal_id: layer_temporal_id,
        switching_up,
    })
}

fn skip_reference_indices(payload: &[u8], mut offset: usize) -> Option<usize> {
    for _ in 0..VP9_REFERENCE_INDICES_MAX {
        let reference = *payload.get(offset)?;
        offset += 1;
        if reference >> 1 == 0 {
            return None;
        }
        if reference & 1 == 0 {
            return Some(offset);
        }
    }
    None
}

fn skip_scalability_structure(payload: &[u8], mut offset: usize) -> Option<usize> {
    let structure = *payload.get(offset)?;
    offset += 1;
    if structure & VP9_SCALABILITY_RESERVED_MASK != 0 {
        return None;
    }
    let spatial_layers = usize::from((structure >> 5) & 0x07) + 1;
    if structure & 0x10 != 0 {
        offset = offset.checked_add(spatial_layers.checked_mul(4)?)?;
        payload.get(offset.checked_sub(1)?)?;
    }
    if structure & 0x08 == 0 {
        return Some(offset);
    }
    let picture_count = usize::from(*payload.get(offset)?);
    offset += 1;
    for picture_index in 0..picture_count {
        let picture = *payload.get(offset)?;
        offset += 1;
        let invalid_first_temporal_id = picture_index == 0 && picture >> 5 != 0;
        if invalid_first_temporal_id || picture & VP9_PICTURE_RESERVED_MASK != 0 {
            return None;
        }
        let reference_count = usize::from((picture >> 2) & 0x03);
        for _ in 0..reference_count {
            let reference = *payload.get(offset)?;
            offset += 1;
            if reference == 0 {
                return None;
            }
        }
    }
    Some(offset)
}

pub struct Vp9Depacketizer {
    inner: ReassemblingDepacketizer<Vp9Assembler>,
}

impl Vp9Depacketizer {
    pub fn new(payload_lane: DepacketizerPayloadLane) -> Self {
        Self {
            inner: ReassemblingDepacketizer::new_with_packet_count_max(
                Vp9Assembler,
                payload_lane,
                VP9_FRAME_LEN_MAX,
                VP9_PACKETS_PER_FRAME_MAX,
            ),
        }
    }

    pub fn new_standalone() -> Self {
        Self::new(DepacketizerPayloadLane::standalone())
    }

    pub fn in_progress(&self) -> bool {
        self.inner.in_progress()
    }

    pub fn push(
        &mut self,
        sequence: u16,
        marker: bool,
        payload: &Bytes,
    ) -> Result<Option<DepacketizedVideoPayload>, VideoRtpError> {
        if payload.is_empty() {
            return Err(VideoRtpError::EmptyPayload);
        }
        let descriptor =
            parse_vp9_payload_descriptor(payload).ok_or(VideoRtpError::MalformedPayload)?;
        if descriptor.begins_frame == self.inner.in_progress() {
            return Err(VideoRtpError::MalformedPayload);
        }
        if descriptor.ends_frame != marker {
            return Err(VideoRtpError::MalformedPayload);
        }
        let frame_payload = payload.slice(descriptor.payload_offset..);
        self.inner.push(sequence, marker, &frame_payload)
    }

    pub fn discard(&mut self) {
        self.inner.discard();
    }
}
