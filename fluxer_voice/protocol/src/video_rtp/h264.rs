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

pub const H264_PACKETS_PER_AU_MAX: usize = VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX;
pub const H264_ACCESS_UNIT_LEN_MAX: usize = VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX;

const START_CODE: [u8; 4] = [0, 0, 0, 1];
const NALU_FORBIDDEN_BIT: u8 = 0x80;
const NALU_TYPE_MASK: u8 = 0x1f;
const NALU_REFERENCE_MASK: u8 = 0x60;
const STAP_A_TYPE: u8 = 24;
const STAP_A_HEADER_LEN: usize = 1;
const FU_A_TYPE: u8 = 28;
const FU_HEADER_LEN: usize = 2;
const FU_START: u8 = 0x80;
const FU_END: u8 = 0x40;
const FU_RESERVED: u8 = 0x20;

pub(crate) fn packetize_h264_with_payload_len_max_into(
    access_unit: &Bytes,
    payload_len_max: usize,
    packet_count_max: usize,
    payloads: &mut Vec<PacketizedVideoPayload>,
) -> Result<(), VideoRtpError> {
    assert!(payloads.is_empty());
    let packet_count_max = packet_count_max.min(H264_PACKETS_PER_AU_MAX);
    let mut packetizer = H264Packetizer::new(payload_len_max, packet_count_max);
    for_each_annex_b_access_unit_nal(
        access_unit,
        payload_len_max,
        H264_ACCESS_UNIT_LEN_MAX,
        |nal| packetizer.push(access_unit, nal, payloads),
    )?;
    packetizer.finish(access_unit, payloads)?;
    assert!(!payloads.is_empty());
    assert!(payloads.len() <= packet_count_max);
    Ok(())
}

struct H264Packetizer {
    payload_len_max: usize,
    packet_count_max: usize,
    pending: Option<H264Aggregation>,
}

impl H264Packetizer {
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
        if nal_bytes.len() < 2 || !nal_header_is_valid(nal_bytes[0]) {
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
        if !nal_fits_stap_a(nal_bytes.len(), self.payload_len_max) {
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
                pending.append(nal, nal_bytes[0], self.payload_len_max);
                self.pending = Some(pending);
                return Ok(());
            }
            emit_h264_pending(access_unit, pending, self.packet_count_max, payloads)?;
        }
        self.pending = Some(H264Aggregation::new(nal, nal_bytes[0]));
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
        emit_h264_pending(access_unit, pending, self.packet_count_max, payloads)
    }

    fn finish(
        mut self,
        access_unit: &Bytes,
        payloads: &mut Vec<PacketizedVideoPayload>,
    ) -> Result<(), VideoRtpError> {
        self.flush(access_unit, payloads)
    }
}

struct H264Aggregation {
    units: AnnexBAggregation,
    maximum_reference_idc: u8,
}

impl H264Aggregation {
    fn new(nal: AnnexBNalRange, header: u8) -> Self {
        Self {
            units: AnnexBAggregation::new(nal, STAP_A_HEADER_LEN),
            maximum_reference_idc: header & NALU_REFERENCE_MASK,
        }
    }

    fn append(&mut self, nal: AnnexBNalRange, header: u8, payload_len_max: usize) {
        self.units.append(nal, payload_len_max);
        self.maximum_reference_idc = self.maximum_reference_idc.max(header & NALU_REFERENCE_MASK);
    }
}

fn nal_fits_stap_a(nal_len: usize, payload_len_max: usize) -> bool {
    let Ok(nal_len) = u16::try_from(nal_len) else {
        return false;
    };
    STAP_A_HEADER_LEN + 2 + usize::from(nal_len) <= payload_len_max
}

fn emit_h264_pending(
    access_unit: &Bytes,
    pending: H264Aggregation,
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
    let header = [pending.maximum_reference_idc | STAP_A_TYPE];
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
    let header = nal[0];
    assert!(nal.len() >= 2);
    assert!(nal_header_is_valid(header));
    let body = &nal[1..];
    let chunk_len = payload_len_max - FU_HEADER_LEN;
    if body.is_empty() {
        return Err(VideoRtpError::MalformedPayload);
    }
    let chunk_count = body.len().div_ceil(chunk_len);
    ensure_packet_capacity(payloads.len(), chunk_count, packet_count_max)?;
    payloads.reserve(chunk_count);
    for (index, chunk) in body.chunks(chunk_len).enumerate() {
        let mut fragment = header & NALU_TYPE_MASK;
        if index == 0 {
            fragment |= FU_START;
        }
        if index + 1 == chunk_count {
            fragment |= FU_END;
        }
        let prefix = [(header & NALU_REFERENCE_MASK) | FU_A_TYPE, fragment];
        let chunk_start = 1usize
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
        assert_eq!(payload.len(), FU_HEADER_LEN + chunk.len());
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

fn nal_header_is_valid(header: u8) -> bool {
    if header & NALU_FORBIDDEN_BIT != 0 {
        return false;
    }
    (1..=23).contains(&(header & NALU_TYPE_MASK))
}

struct H264Assembler {
    fragment_header: Option<u8>,
}

impl H264Assembler {
    fn new() -> Self {
        Self {
            fragment_header: None,
        }
    }

    fn push_single(&mut self, sink: &mut FrameSink<'_>, payload: &[u8]) {
        if self.fragment_header.is_some() {
            sink.poison();
            return;
        }
        if payload.len() < 2 {
            sink.poison();
            return;
        }
        if !nal_header_is_valid(payload[0]) {
            sink.poison();
            return;
        }
        sink.append(&START_CODE);
        sink.append(payload);
    }

    fn push_stap_a(&mut self, sink: &mut FrameSink<'_>, payload: &[u8]) {
        if self.fragment_header.is_some() {
            sink.poison();
            return;
        }
        let mut offset = 1usize;
        let mut count = 0usize;
        let mut maximum_reference_idc = 0u8;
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
            if nal.len() < 2 {
                sink.poison();
                return;
            }
            if !nal_header_is_valid(nal[0]) {
                sink.poison();
                return;
            }
            maximum_reference_idc = maximum_reference_idc.max(nal[0] & NALU_REFERENCE_MASK);
            sink.append(&START_CODE);
            sink.append(nal);
            offset += length;
            count += 1;
        }
        if count == 0 {
            sink.poison();
            return;
        }
        if payload[0] & NALU_REFERENCE_MASK != maximum_reference_idc {
            sink.poison();
        }
    }

    fn push_fragment(&mut self, sink: &mut FrameSink<'_>, payload: &[u8]) {
        let Some((&indicator, rest)) = payload.split_first() else {
            sink.poison();
            return;
        };
        let Some((&fragment, body)) = rest.split_first() else {
            sink.poison();
            return;
        };
        let start = fragment & FU_START != 0;
        let end = fragment & FU_END != 0;
        if fragment & FU_RESERVED != 0 {
            sink.poison();
            return;
        }
        if body.is_empty() {
            sink.poison();
            return;
        }
        let nal_type = fragment & NALU_TYPE_MASK;
        let nal_header = (indicator & NALU_REFERENCE_MASK) | nal_type;
        if indicator & NALU_FORBIDDEN_BIT != 0 {
            sink.poison();
            return;
        }
        if !(1..=23).contains(&nal_type) {
            sink.poison();
            return;
        }
        if start {
            if end {
                sink.poison();
                return;
            }
            if self.fragment_header.is_some() {
                sink.poison();
                return;
            }
        } else if self.fragment_header.is_none() {
            sink.poison();
            return;
        }
        let fragment_header_mismatch = self
            .fragment_header
            .is_some_and(|expected| expected != nal_header);
        if fragment_header_mismatch {
            sink.poison();
            return;
        }
        if start {
            sink.append(&START_CODE);
            sink.append(&[nal_header]);
        }
        sink.append(body);
        self.fragment_header = (!end).then_some(nal_header);
    }
}

impl FrameAssembler for H264Assembler {
    fn accumulate(&mut self, sink: &mut FrameSink<'_>, payload: &Bytes) {
        let Some(&header) = payload.first() else {
            sink.poison();
            return;
        };
        if header & NALU_FORBIDDEN_BIT != 0 {
            sink.poison();
            return;
        }
        match header & NALU_TYPE_MASK {
            1..=23 => self.push_single(sink, payload),
            STAP_A_TYPE => self.push_stap_a(sink, payload),
            FU_A_TYPE => self.push_fragment(sink, payload),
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

pub struct H264Depacketizer {
    inner: ReassemblingDepacketizer<H264Assembler>,
}

impl H264Depacketizer {
    pub fn new(payload_lane: DepacketizerPayloadLane) -> Self {
        Self {
            inner: ReassemblingDepacketizer::new_with_packet_count_max(
                H264Assembler::new(),
                payload_lane,
                H264_ACCESS_UNIT_LEN_MAX,
                H264_PACKETS_PER_AU_MAX,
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
