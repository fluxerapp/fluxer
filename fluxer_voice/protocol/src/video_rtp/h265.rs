// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{
    VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX, VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX,
};
use bytes::Bytes;

use crate::video_rtp::annex_b::{
    AnnexBAggregation, AnnexBNalRange, for_each_annex_b_access_unit_nal,
};
use crate::video_rtp::codec::PacketizedVideoPayload;
use crate::video_rtp::depacketizer::{FrameAssembler, FrameSink, ReassemblingDepacketizer};
use crate::video_rtp::depacketizer_payload_arena::{
    DepacketizedVideoPayload, DepacketizerPayloadLane,
};
use crate::video_rtp::error::VideoRtpError;

pub const H265_PACKETS_PER_AU_MAX: usize = VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX;
pub const H265_ACCESS_UNIT_LEN_MAX: usize = VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX;

const START_CODE: [u8; 4] = [0, 0, 0, 1];
const NAL_HEADER_LEN: usize = 2;
const FU_HEADER_LEN: usize = 1;
const NAL_FORBIDDEN_BIT: u16 = 1 << 15;
const NAL_TYPE_SHIFT: u16 = 9;
const NAL_TYPE_MASK: u16 = 0x3f;
const NAL_LAYER_ID_SHIFT: u16 = 3;
const NAL_LAYER_ID_MASK: u16 = 0x3f;
const NAL_TEMPORAL_ID_MASK: u16 = 0x07;
const NAL_SINGLE_TYPE_MAX: u16 = 47;
const AGGREGATION_PACKET_TYPE: u16 = 48;
const AGGREGATION_PACKET_HEADER_LEN: usize = 2;
const FU_PACKET_TYPE: u16 = 49;
const PACI_PACKET_TYPE: u16 = 50;
const FU_START: u8 = 0x80;
const FU_END: u8 = 0x40;

pub(crate) fn packetize_h265_with_payload_len_max_into(
    access_unit: &Bytes,
    payload_len_max: usize,
    packet_count_max: usize,
    payloads: &mut Vec<PacketizedVideoPayload>,
) -> Result<(), VideoRtpError> {
    assert!(payloads.is_empty());
    let packet_count_max = packet_count_max.min(H265_PACKETS_PER_AU_MAX);
    let mut packetizer = H265Packetizer::new(payload_len_max, packet_count_max);
    for_each_annex_b_access_unit_nal(
        access_unit,
        payload_len_max,
        H265_ACCESS_UNIT_LEN_MAX,
        |nal| packetizer.push(access_unit, nal, payloads),
    )?;
    packetizer.finish(access_unit, payloads)?;
    assert!(!payloads.is_empty());
    assert!(payloads.len() <= packet_count_max);
    Ok(())
}

struct H265Packetizer {
    payload_len_max: usize,
    packet_count_max: usize,
    pending: Option<H265Aggregation>,
}

impl H265Packetizer {
    fn new(payload_len_max: usize, packet_count_max: usize) -> Self {
        Self {
            payload_len_max,
            packet_count_max,
            pending: None,
        }
    }

    fn push(
        &mut self,
        access_unit: &Bytes,
        nal: AnnexBNalRange,
        payloads: &mut Vec<PacketizedVideoPayload>,
    ) -> Result<(), VideoRtpError> {
        let nal_bytes = nal.bytes(access_unit);
        if nal_bytes.len() < NAL_HEADER_LEN {
            return Err(VideoRtpError::MalformedPayload);
        }
        let header = u16::from_be_bytes([nal_bytes[0], nal_bytes[1]]);
        if !nal_header_is_valid(header) {
            return Err(VideoRtpError::MalformedPayload);
        }
        if nal_bytes.len() > self.payload_len_max {
            self.flush(access_unit, payloads)?;
            let nal = access_unit.slice(nal.body_range());
            return packetize_fragmented_nal(
                nal,
                self.payload_len_max,
                self.packet_count_max,
                payloads,
            );
        }
        if !nal_fits_aggregation_packet(nal_bytes.len(), self.payload_len_max) {
            self.flush(access_unit, payloads)?;
            return emit_single_nal(
                access_unit,
                nal.body_range(),
                self.packet_count_max,
                payloads,
            );
        }
        if let Some(mut pending) = self.pending.take() {
            if pending.units.can_append(nal, self.payload_len_max) {
                pending.append(nal, header, self.payload_len_max);
                self.pending = Some(pending);
                return Ok(());
            }
            emit_h265_pending(access_unit, pending, self.packet_count_max, payloads)?;
        }
        self.pending = Some(H265Aggregation::new(nal, header));
        Ok(())
    }

    fn flush(
        &mut self,
        access_unit: &Bytes,
        payloads: &mut Vec<PacketizedVideoPayload>,
    ) -> Result<(), VideoRtpError> {
        let Some(pending) = self.pending.take() else {
            return Ok(());
        };
        emit_h265_pending(access_unit, pending, self.packet_count_max, payloads)
    }

    fn finish(
        mut self,
        access_unit: &Bytes,
        payloads: &mut Vec<PacketizedVideoPayload>,
    ) -> Result<(), VideoRtpError> {
        self.flush(access_unit, payloads)
    }
}

struct H265Aggregation {
    units: AnnexBAggregation,
    minimum_layer_id: u16,
    minimum_temporal_id_plus_one: u16,
}

impl H265Aggregation {
    fn new(nal: AnnexBNalRange, header: u16) -> Self {
        Self {
            units: AnnexBAggregation::new(nal, AGGREGATION_PACKET_HEADER_LEN),
            minimum_layer_id: nal_layer_id(header),
            minimum_temporal_id_plus_one: nal_temporal_id_plus_one(header),
        }
    }

    fn append(&mut self, nal: AnnexBNalRange, header: u16, payload_len_max: usize) {
        self.units.append(nal, payload_len_max);
        self.minimum_layer_id = self.minimum_layer_id.min(nal_layer_id(header));
        self.minimum_temporal_id_plus_one = self
            .minimum_temporal_id_plus_one
            .min(nal_temporal_id_plus_one(header));
    }

    fn header(&self) -> [u8; NAL_HEADER_LEN] {
        let header = (AGGREGATION_PACKET_TYPE << NAL_TYPE_SHIFT)
            | (self.minimum_layer_id << NAL_LAYER_ID_SHIFT)
            | self.minimum_temporal_id_plus_one;
        header.to_be_bytes()
    }
}

fn nal_fits_aggregation_packet(nal_len: usize, payload_len_max: usize) -> bool {
    let Ok(nal_len) = u16::try_from(nal_len) else {
        return false;
    };
    AGGREGATION_PACKET_HEADER_LEN + 2 + usize::from(nal_len) <= payload_len_max
}

fn emit_h265_pending(
    access_unit: &Bytes,
    pending: H265Aggregation,
    packet_count_max: usize,
    payloads: &mut Vec<PacketizedVideoPayload>,
) -> Result<(), VideoRtpError> {
    if pending.units.nal_count() == 1 {
        return emit_single_nal(
            access_unit,
            pending.units.first_body_range(),
            packet_count_max,
            payloads,
        );
    }
    ensure_packet_capacity(payloads.len(), 1, packet_count_max)?;
    let header = pending.header();
    let source = access_unit.slice(pending.units.source_range());
    payloads.push(PacketizedVideoPayload::new_annex_b_aggregate(
        &header,
        source,
        pending.units.nal_count(),
        pending.units.encoded_len(),
    ));
    Ok(())
}

fn emit_single_nal(
    access_unit: &Bytes,
    nal: std::ops::Range<usize>,
    packet_count_max: usize,
    payloads: &mut Vec<PacketizedVideoPayload>,
) -> Result<(), VideoRtpError> {
    ensure_packet_capacity(payloads.len(), 1, packet_count_max)?;
    payloads.push(PacketizedVideoPayload::new(&[], access_unit.slice(nal)));
    Ok(())
}

fn packetize_fragmented_nal(
    nal: Bytes,
    payload_len_max: usize,
    packet_count_max: usize,
    payloads: &mut Vec<PacketizedVideoPayload>,
) -> Result<(), VideoRtpError> {
    assert!(nal.len() > payload_len_max);
    assert!(nal.len() >= NAL_HEADER_LEN);
    let nal_header = u16::from_be_bytes([nal[0], nal[1]]);
    assert!(nal_header_is_valid(nal_header));
    let nal_type = ((nal_header >> NAL_TYPE_SHIFT) & NAL_TYPE_MASK) as u8;
    let fu_payload_header =
        (nal_header & !(NAL_TYPE_MASK << NAL_TYPE_SHIFT)) | (FU_PACKET_TYPE << NAL_TYPE_SHIFT);
    let body = &nal[NAL_HEADER_LEN..];
    let chunk_len = payload_len_max - NAL_HEADER_LEN - FU_HEADER_LEN;
    let chunk_count = body.len().div_ceil(chunk_len);
    ensure_packet_capacity(payloads.len(), chunk_count, packet_count_max)?;
    payloads.reserve(chunk_count);
    for (index, chunk) in body.chunks(chunk_len).enumerate() {
        let mut fragment = nal_type;
        if index == 0 {
            fragment |= FU_START;
        }
        if index + 1 == chunk_count {
            fragment |= FU_END;
        }
        let header = fu_payload_header.to_be_bytes();
        let prefix = [header[0], header[1], fragment];
        let chunk_start = NAL_HEADER_LEN
            .checked_add(
                index
                    .checked_mul(chunk_len)
                    .ok_or(VideoRtpError::PacketCountOverflow)?,
            )
            .ok_or(VideoRtpError::PacketCountOverflow)?;
        let chunk_end = chunk_start
            .checked_add(chunk.len())
            .ok_or(VideoRtpError::PacketCountOverflow)?;
        let payload = PacketizedVideoPayload::new(&prefix, nal.slice(chunk_start..chunk_end));
        assert_eq!(payload.len(), NAL_HEADER_LEN + FU_HEADER_LEN + chunk.len());
        payloads.push(payload);
    }
    Ok(())
}

fn ensure_packet_capacity(
    current: usize,
    additional: usize,
    packet_count_max: usize,
) -> Result<(), VideoRtpError> {
    let total = current
        .checked_add(additional)
        .ok_or(VideoRtpError::PacketCountOverflow)?;
    if total > packet_count_max {
        return Err(VideoRtpError::PacketCountTooLarge {
            count: total,
            limit: packet_count_max,
        });
    }
    Ok(())
}

fn nal_header_is_valid(header: u16) -> bool {
    header & NAL_FORBIDDEN_BIT == 0
        && header & NAL_TEMPORAL_ID_MASK != 0
        && (header >> NAL_TYPE_SHIFT) & NAL_TYPE_MASK <= NAL_SINGLE_TYPE_MAX
}

fn payload_header_is_valid(header: u16) -> bool {
    header & NAL_FORBIDDEN_BIT == 0 && header & NAL_TEMPORAL_ID_MASK != 0
}

struct H265Assembler {
    fragment_header: Option<u16>,
}

impl H265Assembler {
    fn new() -> Self {
        Self {
            fragment_header: None,
        }
    }

    fn push_single(&mut self, sink: &mut FrameSink<'_>, payload: &[u8]) {
        if self.fragment_header.is_some() || payload.len() < NAL_HEADER_LEN {
            sink.poison();
            return;
        }
        let header = u16::from_be_bytes([payload[0], payload[1]]);
        if !nal_header_is_valid(header) {
            sink.poison();
            return;
        }
        sink.append(&START_CODE);
        sink.append(payload);
    }

    fn push_aggregation(&mut self, sink: &mut FrameSink<'_>, payload: &[u8]) {
        if self.fragment_header.is_some() {
            sink.poison();
            return;
        }
        let mut offset = NAL_HEADER_LEN;
        let mut count = 0usize;
        let mut minimum_layer_id = NAL_LAYER_ID_MASK;
        let mut minimum_temporal_id = NAL_TEMPORAL_ID_MASK;
        while offset < payload.len() {
            let Some(length_bytes) = payload.get(offset..offset + 2) else {
                sink.poison();
                return;
            };
            let length = usize::from(u16::from_be_bytes([length_bytes[0], length_bytes[1]]));
            offset += 2;
            let Some(nal) = payload.get(offset..offset + length) else {
                sink.poison();
                return;
            };
            if nal.len() < NAL_HEADER_LEN {
                sink.poison();
                return;
            }
            let header = u16::from_be_bytes([nal[0], nal[1]]);
            if !nal_header_is_valid(header) {
                sink.poison();
                return;
            }
            minimum_layer_id = minimum_layer_id.min(nal_layer_id(header));
            minimum_temporal_id = minimum_temporal_id.min(nal_temporal_id_plus_one(header));
            sink.append(&START_CODE);
            sink.append(nal);
            offset += length;
            count += 1;
        }
        let aggregate_header = u16::from_be_bytes([payload[0], payload[1]]);
        if count < 2
            || nal_layer_id(aggregate_header) != minimum_layer_id
            || nal_temporal_id_plus_one(aggregate_header) != minimum_temporal_id
        {
            sink.poison();
        }
    }

    fn push_fragment(&mut self, sink: &mut FrameSink<'_>, payload: &[u8]) {
        if payload.len() <= NAL_HEADER_LEN + FU_HEADER_LEN {
            sink.poison();
            return;
        }
        let payload_header = u16::from_be_bytes([payload[0], payload[1]]);
        let fragment = payload[2];
        let body = &payload[3..];
        let start = fragment & FU_START != 0;
        let end = fragment & FU_END != 0;
        let nal_type = u16::from(fragment & 0x3f);
        let nal_header =
            (payload_header & !(NAL_TYPE_MASK << NAL_TYPE_SHIFT)) | (nal_type << NAL_TYPE_SHIFT);
        if nal_type > NAL_SINGLE_TYPE_MAX
            || !nal_header_is_valid(nal_header)
            || start && end
            || start == self.fragment_header.is_some()
            || self
                .fragment_header
                .is_some_and(|expected| expected != nal_header)
        {
            sink.poison();
            return;
        }
        if start {
            sink.append(&START_CODE);
            sink.append(&nal_header.to_be_bytes());
        }
        sink.append(body);
        self.fragment_header = (!end).then_some(nal_header);
    }
}

fn nal_layer_id(header: u16) -> u16 {
    (header >> NAL_LAYER_ID_SHIFT) & NAL_LAYER_ID_MASK
}

fn nal_temporal_id_plus_one(header: u16) -> u16 {
    header & NAL_TEMPORAL_ID_MASK
}

impl FrameAssembler for H265Assembler {
    fn accumulate(&mut self, sink: &mut FrameSink<'_>, payload: &Bytes) {
        let Some(header) = payload.get(..NAL_HEADER_LEN) else {
            sink.poison();
            return;
        };
        let header = u16::from_be_bytes([header[0], header[1]]);
        if !payload_header_is_valid(header) {
            sink.poison();
            return;
        }
        let nal_type = (header >> NAL_TYPE_SHIFT) & NAL_TYPE_MASK;
        match nal_type {
            AGGREGATION_PACKET_TYPE => self.push_aggregation(sink, payload),
            FU_PACKET_TYPE => self.push_fragment(sink, payload),
            PACI_PACKET_TYPE => sink.poison(),
            0..=NAL_SINGLE_TYPE_MAX => self.push_single(sink, payload),
            _ => sink.poison(),
        }
    }

    fn reset(&mut self) {
        self.fragment_header = None;
    }

    fn pending(&self) -> bool {
        self.fragment_header.is_some()
    }
}

pub struct H265Depacketizer {
    inner: ReassemblingDepacketizer<H265Assembler>,
}

impl H265Depacketizer {
    pub fn new(payload_lane: DepacketizerPayloadLane) -> Self {
        Self {
            inner: ReassemblingDepacketizer::new_with_packet_count_max(
                H265Assembler::new(),
                payload_lane,
                H265_ACCESS_UNIT_LEN_MAX,
                H265_PACKETS_PER_AU_MAX,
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
        self.inner.push(sequence, marker, payload)
    }

    pub fn finish(&mut self) -> Result<Option<DepacketizedVideoPayload>, VideoRtpError> {
        self.inner.finish()
    }

    pub fn discard(&mut self) {
        self.inner.discard();
    }
}
