// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{
    RTP_HEADER_MIN_LEN, RTP_HEADER_ONE_BYTE_EXTENSION_LEN_MAX,
    RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX, RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX,
    VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX, VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX,
    VOICE_VIDEO_RTP_PAYLOAD_PREFIX_LEN_MAX,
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

pub const VP8_PACKETS_PER_FRAME_MAX: usize = VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX;
pub const VP8_FRAME_LEN_MAX: usize = VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX;

const VP8_PAYLOAD_HEADER_LEN: usize = 1;
pub(crate) const VP8_LAYERED_PAYLOAD_HEADER_LEN: usize = 4;
const VP8_START_OF_PARTITION: u8 = 0x10;
const VP8_PARTITION_ID_MASK: u8 = 0x07;
const VP8_RESERVED_MASK: u8 = 0x48;
const VP8_EXTENSION: u8 = 0x80;
const VP8_EXTENSION_PICTURE_ID: u8 = 0x80;
const VP8_EXTENSION_TL0PICIDX: u8 = 0x40;
const VP8_EXTENSION_TEMPORAL_ID: u8 = 0x20;
const VP8_EXTENSION_KEY_INDEX: u8 = 0x10;
const VP8_EXTENSION_RESERVED_MASK: u8 = 0x0f;
const VP8_TEMPORAL_ID_MAX: u8 = 3;
const VP8_TEMPORAL_ID_SHIFT: u8 = 6;
const VP8_LAYER_SYNC: u8 = 0x20;

const _: () = assert!(
    RTP_HEADER_MIN_LEN
        + 4
        + RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX * (1 + RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX)
        + VP8_LAYERED_PAYLOAD_HEADER_LEN
        <= RTP_HEADER_ONE_BYTE_EXTENSION_LEN_MAX + VOICE_VIDEO_RTP_PAYLOAD_PREFIX_LEN_MAX
);

pub(crate) fn packetize_vp8_with_payload_len_max_into(
    frame: &Bytes,
    payload_len_max: usize,
    packet_count_max: usize,
    temporal: Option<TemporalPicture>,
    payloads: &mut Vec<PacketizedVideoPayload>,
) -> Result<(), VideoRtpError> {
    assert!(packet_count_max > 0);
    assert!(payloads.is_empty());
    validate_packetizer_payload_len_max(payload_len_max)?;
    validate_frame(frame)?;
    let mut descriptor = [0u8; VP8_LAYERED_PAYLOAD_HEADER_LEN];
    let header_len = write_vp8_payload_descriptor(temporal, &mut descriptor)?;
    let chunk_len = payload_len_max - header_len;
    let packet_count = frame.len().div_ceil(chunk_len);
    let packet_count_max = packet_count_max.min(VP8_PACKETS_PER_FRAME_MAX);
    if packet_count > packet_count_max {
        return Err(VideoRtpError::PacketCountTooLarge {
            count: packet_count,
            limit: packet_count_max,
        });
    }
    payloads.reserve(packet_count);
    for (index, chunk) in frame.chunks(chunk_len).enumerate() {
        let mut prefix = descriptor;
        if index == 0 {
            prefix[0] |= VP8_START_OF_PARTITION;
        }
        let chunk_start = index
            .checked_mul(chunk_len)
            .ok_or(VideoRtpError::PacketCountOverflow)?;
        let chunk_end = chunk_start
            .checked_add(chunk.len())
            .ok_or(VideoRtpError::PacketCountOverflow)?;
        let payload =
            PacketizedVideoPayload::new(&prefix[..header_len], frame.slice(chunk_start..chunk_end));
        assert_eq!(payload.len(), header_len + chunk.len());
        payloads.push(payload);
    }
    assert_eq!(payloads.len(), packet_count);
    assert!(payloads.len() <= packet_count_max);
    Ok(())
}

fn write_vp8_payload_descriptor(
    temporal: Option<TemporalPicture>,
    descriptor: &mut [u8; VP8_LAYERED_PAYLOAD_HEADER_LEN],
) -> Result<usize, VideoRtpError> {
    let Some(temporal) = temporal else {
        descriptor[0] = 0;
        return Ok(VP8_PAYLOAD_HEADER_LEN);
    };
    if temporal.temporal_id > VP8_TEMPORAL_ID_MAX {
        return Err(VideoRtpError::MalformedPayload);
    }
    let sync = if temporal.layer_sync {
        VP8_LAYER_SYNC
    } else {
        0
    };
    *descriptor = [
        VP8_EXTENSION,
        VP8_EXTENSION_TL0PICIDX | VP8_EXTENSION_TEMPORAL_ID,
        temporal.tl0_pic_idx,
        (temporal.temporal_id << VP8_TEMPORAL_ID_SHIFT) | sync,
    ];
    Ok(VP8_LAYERED_PAYLOAD_HEADER_LEN)
}

fn validate_frame(frame: &Bytes) -> Result<(), VideoRtpError> {
    if frame.is_empty() {
        return Err(VideoRtpError::EmptyPayload);
    }
    if frame.len() > VP8_FRAME_LEN_MAX {
        return Err(VideoRtpError::PayloadTooLarge {
            len: frame.len(),
            limit: VP8_FRAME_LEN_MAX,
        });
    }
    Ok(())
}

struct Vp8Assembler;

impl FrameAssembler for Vp8Assembler {
    fn accumulate(&mut self, sink: &mut FrameSink<'_>, payload: &Bytes) {
        sink.append(payload);
    }
}

pub(crate) struct Vp8PayloadDescriptor {
    pub(crate) payload_offset: usize,
    pub(crate) starts_partition: bool,
    pub(crate) partition_id: u8,
    pub(crate) temporal_id: Option<u8>,
    pub(crate) layer_sync: bool,
}

pub(crate) fn parse_vp8_payload_descriptor(payload: &[u8]) -> Option<Vp8PayloadDescriptor> {
    let first = *payload.first()?;
    if first & VP8_RESERVED_MASK != 0 {
        return None;
    }
    let mut offset = 1usize;
    let mut temporal_id = None;
    let mut layer_sync = false;
    if first & VP8_EXTENSION != 0 {
        let extension = *payload.get(offset)?;
        offset += 1;
        if extension & VP8_EXTENSION_RESERVED_MASK != 0 {
            return None;
        }
        let tl0_without_temporal_id =
            extension & VP8_EXTENSION_TL0PICIDX != 0 && extension & VP8_EXTENSION_TEMPORAL_ID == 0;
        if tl0_without_temporal_id {
            return None;
        }
        if extension & VP8_EXTENSION_PICTURE_ID != 0 {
            let picture_id = *payload.get(offset)?;
            offset += 1;
            if picture_id & 0x80 != 0 {
                payload.get(offset)?;
                offset += 1;
            }
        }
        if extension & VP8_EXTENSION_TL0PICIDX != 0 {
            payload.get(offset)?;
            offset += 1;
        }
        if extension & (VP8_EXTENSION_TEMPORAL_ID | VP8_EXTENSION_KEY_INDEX) != 0 {
            let layer = *payload.get(offset)?;
            offset += 1;
            if extension & VP8_EXTENSION_TEMPORAL_ID != 0 {
                temporal_id = Some(layer >> VP8_TEMPORAL_ID_SHIFT);
                layer_sync = layer & VP8_LAYER_SYNC != 0;
            }
        }
    }
    if offset >= payload.len() {
        return None;
    }
    Some(Vp8PayloadDescriptor {
        payload_offset: offset,
        starts_partition: first & VP8_START_OF_PARTITION != 0,
        partition_id: first & VP8_PARTITION_ID_MASK,
        temporal_id,
        layer_sync,
    })
}

pub struct Vp8Depacketizer {
    inner: ReassemblingDepacketizer<Vp8Assembler>,
    started_partitions: u8,
}

impl Vp8Depacketizer {
    pub fn new(payload_lane: DepacketizerPayloadLane) -> Self {
        Self {
            inner: ReassemblingDepacketizer::new_with_packet_count_max(
                Vp8Assembler,
                payload_lane,
                VP8_FRAME_LEN_MAX,
                VP8_PACKETS_PER_FRAME_MAX,
            ),
            started_partitions: 0,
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
            parse_vp8_payload_descriptor(payload).ok_or(VideoRtpError::MalformedPayload)?;
        if !self.inner.in_progress() {
            if !descriptor.starts_partition {
                return Err(VideoRtpError::MalformedPayload);
            }
            if descriptor.partition_id != 0 {
                return Err(VideoRtpError::MalformedPayload);
            }
        }
        let partition_bit = 1u8 << descriptor.partition_id;
        if descriptor.starts_partition {
            if self.started_partitions & partition_bit != 0 {
                return Err(VideoRtpError::MalformedPayload);
            }
            self.started_partitions |= partition_bit;
        } else if self.started_partitions & partition_bit == 0 {
            return Err(VideoRtpError::MalformedPayload);
        }
        let frame_payload = payload.slice(descriptor.payload_offset..);
        let result = self.inner.push(sequence, marker, &frame_payload);
        let frame_ended = marker || result.is_err();
        if frame_ended {
            self.started_partitions = 0;
        }
        result
    }

    pub fn finish(&mut self) -> Result<Option<DepacketizedVideoPayload>, VideoRtpError> {
        self.started_partitions = 0;
        self.inner.finish()
    }

    pub fn discard(&mut self) {
        self.started_partitions = 0;
        self.inner.discard();
    }
}
