// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{
    VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX, VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX,
};
use bytes::Bytes;

use crate::video_rtp::codec::PacketizedVideoPayload;
use crate::video_rtp::depacketizer_payload_arena::{
    DepacketizedVideoPayload, DepacketizerPayloadFinalizeError, DepacketizerPayloadLane,
    DepacketizerPayloadWriteError, DepacketizerPayloadWriteLease,
};
use crate::video_rtp::error::VideoRtpError;
use crate::video_rtp::rtp::validate_packetizer_payload_len_max;

pub const AV1_PACKETS_PER_TU_MAX: usize = VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX;
pub const AV1_TEMPORAL_UNIT_LEN_MAX: usize = VOICE_VIDEO_PROTOCOL_FRAME_BYTES_MAX;

const AV1_OBUS_PER_TU_MAX: usize = AV1_PACKETS_PER_TU_MAX;
const AGGREGATION_HEADER_Z: u8 = 0x80;
const AGGREGATION_HEADER_Y: u8 = 0x40;
const AGGREGATION_HEADER_W_ONE: u8 = 0x10;
const AGGREGATION_HEADER_W_MASK: u8 = 0x30;
const AGGREGATION_HEADER_W_SHIFT: u8 = 4;
const AGGREGATION_HEADER_N: u8 = 0x08;
const AGGREGATION_HEADER_RESERVED_MASK: u8 = 0x07;
const OBU_FORBIDDEN_BIT: u8 = 0x80;
const OBU_EXTENSION_BIT: u8 = 0x04;
const OBU_HAS_SIZE_BIT: u8 = 0x02;
const OBU_RESERVED_BIT: u8 = 0x01;
const OBU_EXTENSION_RESERVED_MASK: u8 = 0x07;
const OBU_TYPE_MASK: u8 = 0x78;
const OBU_TYPE_SHIFT: u8 = 3;
const OBU_TYPE_SEQUENCE_HEADER: u8 = 1;
const OBU_TYPE_TEMPORAL_DELIMITER: u8 = 2;
const OBU_TYPE_TILE_LIST: u8 = 8;
const OBU_TYPE_PADDING: u8 = 15;

struct ObuElement {
    header: [u8; 2],
    header_len: usize,
    payload_start: usize,
    payload_end: usize,
    sequence_header: bool,
}

impl ObuElement {
    fn len(&self) -> usize {
        assert!(self.header_len > 0);
        assert!(self.header_len <= self.header.len());
        assert!(self.payload_end >= self.payload_start);
        self.header_len
            .checked_add(self.payload_end - self.payload_start)
            .expect("bounded AV1 OBU length fits usize")
    }

    fn packetize_chunk(
        &self,
        temporal_unit: &Bytes,
        offset: usize,
        chunk_len: usize,
        aggregation_header: u8,
    ) -> PacketizedVideoPayload {
        assert!(chunk_len > 0);
        let element_len = self.len();
        assert!(offset < element_len);
        let chunk_end = offset
            .checked_add(chunk_len)
            .expect("bounded AV1 OBU chunk end fits usize");
        assert!(chunk_end <= element_len);
        let mut prefix = [0u8; 3];
        prefix[0] = aggregation_header;
        let mut prefix_len = 1usize;
        if offset < self.header_len {
            let header_end = chunk_end.min(self.header_len);
            let header_len = header_end - offset;
            prefix[prefix_len..prefix_len + header_len]
                .copy_from_slice(&self.header[offset..header_end]);
            prefix_len += header_len;
        }
        let body = if chunk_end > self.header_len {
            let body_offset = offset.saturating_sub(self.header_len);
            let body_offset_end = chunk_end - self.header_len;
            let body_start = self
                .payload_start
                .checked_add(body_offset)
                .expect("bounded AV1 OBU body start fits usize");
            let body_end = self
                .payload_start
                .checked_add(body_offset_end)
                .expect("bounded AV1 OBU body end fits usize");
            assert!(body_end <= self.payload_end);
            temporal_unit.slice(body_start..body_end)
        } else {
            Bytes::new()
        };
        let payload = PacketizedVideoPayload::new(&prefix[..prefix_len], body);
        assert_eq!(payload.len(), 1 + chunk_len);
        payload
    }
}

#[derive(Clone, Copy)]
struct Av1PacketizationPlan {
    obu_count: usize,
    packet_count: usize,
    first_obu_starts_coded_sequence: bool,
}

pub(crate) fn packetize_av1_with_payload_len_max_into(
    temporal_unit: &Bytes,
    payload_len_max: usize,
    packet_count_max: usize,
    payloads: &mut Vec<PacketizedVideoPayload>,
) -> Result<(), VideoRtpError> {
    assert!(packet_count_max > 0);
    assert!(payloads.is_empty());
    validate_packetizer_payload_len_max(payload_len_max)?;
    validate_temporal_unit(temporal_unit)?;
    let packet_count_max = packet_count_max.min(AV1_PACKETS_PER_TU_MAX);
    let chunk_len = payload_len_max - 1;
    let plan = plan_av1_packetization(temporal_unit, chunk_len, packet_count_max)?;
    payloads.reserve(plan.packet_count);
    emit_av1_payloads(temporal_unit, chunk_len, plan, payloads)?;
    assert_eq!(payloads.len(), plan.packet_count);
    assert!(payloads.len() <= packet_count_max);
    Ok(())
}

fn validate_temporal_unit(temporal_unit: &Bytes) -> Result<(), VideoRtpError> {
    if temporal_unit.is_empty() {
        return Err(VideoRtpError::EmptyPayload);
    }
    if temporal_unit.len() > AV1_TEMPORAL_UNIT_LEN_MAX {
        return Err(VideoRtpError::PayloadTooLarge {
            len: temporal_unit.len(),
            limit: AV1_TEMPORAL_UNIT_LEN_MAX,
        });
    }
    Ok(())
}

fn plan_av1_packetization(
    temporal_unit: &Bytes,
    chunk_len: usize,
    packet_count_max: usize,
) -> Result<Av1PacketizationPlan, VideoRtpError> {
    assert!(chunk_len > 0);
    assert!(packet_count_max > 0);
    let mut offset = 0usize;
    let mut obu_count = 0usize;
    let mut packet_count = 0usize;
    let mut first_obu_starts_coded_sequence = false;
    while offset != temporal_unit.len() {
        if obu_count == AV1_OBUS_PER_TU_MAX {
            return Err(VideoRtpError::PacketizationUnitCountTooLarge {
                count: obu_count + 1,
                limit: AV1_OBUS_PER_TU_MAX,
            });
        }
        let (element, next_offset) = parse_obu(temporal_unit, offset)?;
        offset = next_offset;
        obu_count += 1;
        let Some(element) = element else {
            continue;
        };
        if packet_count == 0 && element.sequence_header {
            first_obu_starts_coded_sequence = true;
        }
        let element_packet_count = element.len().div_ceil(chunk_len);
        packet_count = packet_count
            .checked_add(element_packet_count)
            .ok_or(VideoRtpError::PacketCountOverflow)?;
        if packet_count > packet_count_max {
            return Err(VideoRtpError::PacketCountTooLarge {
                count: packet_count,
                limit: packet_count_max,
            });
        }
    }
    if packet_count == 0 {
        return Err(VideoRtpError::MalformedPayload);
    }
    assert!(obu_count <= AV1_OBUS_PER_TU_MAX);
    assert!(packet_count <= packet_count_max);
    Ok(Av1PacketizationPlan {
        obu_count,
        packet_count,
        first_obu_starts_coded_sequence,
    })
}

fn emit_av1_payloads(
    temporal_unit: &Bytes,
    chunk_len: usize,
    plan: Av1PacketizationPlan,
    payloads: &mut Vec<PacketizedVideoPayload>,
) -> Result<(), VideoRtpError> {
    assert!(chunk_len > 0);
    assert!(payloads.is_empty());
    let mut offset = 0usize;
    for _ in 0..plan.obu_count {
        if offset == temporal_unit.len() {
            break;
        }
        let (element, next_offset) = parse_obu(temporal_unit, offset)?;
        offset = next_offset;
        let Some(element) = element else {
            continue;
        };
        let first_packet_starts_coded_sequence = first_payload_starts_coded_sequence(
            plan.first_obu_starts_coded_sequence,
            payloads.is_empty(),
        );
        packetize_obu_element(
            &element,
            temporal_unit,
            chunk_len,
            first_packet_starts_coded_sequence,
            payloads,
        );
    }
    assert_eq!(offset, temporal_unit.len());
    assert_eq!(payloads.len(), plan.packet_count);
    Ok(())
}

fn first_payload_starts_coded_sequence(new_coded_sequence: bool, payloads_empty: bool) -> bool {
    if !new_coded_sequence {
        return false;
    }
    payloads_empty
}

fn parse_obu(
    temporal_unit: &Bytes,
    offset: usize,
) -> Result<(Option<ObuElement>, usize), VideoRtpError> {
    let header = *temporal_unit
        .get(offset)
        .ok_or(VideoRtpError::MalformedPayload)?;
    let header_len =
        obu_header_len(&temporal_unit[offset..]).ok_or(VideoRtpError::MalformedPayload)?;
    let header_end = offset
        .checked_add(header_len)
        .filter(|end| *end <= temporal_unit.len())
        .ok_or(VideoRtpError::MalformedPayload)?;
    let (payload_start, payload_end) = obu_payload_range(temporal_unit, header, header_end)?;
    let obu_type = (header & OBU_TYPE_MASK) >> OBU_TYPE_SHIFT;
    let ignored = obu_type_is_ignored(obu_type);
    if ignored {
        return Ok((None, payload_end));
    }
    let mut normalized_header = [0u8; 2];
    normalized_header[0] = header & !OBU_HAS_SIZE_BIT;
    if header_len == 2 {
        normalized_header[1] = temporal_unit[offset + 1];
    }
    Ok((
        Some(ObuElement {
            header: normalized_header,
            header_len,
            payload_start,
            payload_end,
            sequence_header: obu_type == OBU_TYPE_SEQUENCE_HEADER,
        }),
        payload_end,
    ))
}

fn obu_payload_range(
    temporal_unit: &Bytes,
    header: u8,
    header_end: usize,
) -> Result<(usize, usize), VideoRtpError> {
    if header & OBU_HAS_SIZE_BIT == 0 {
        return Ok((header_end, temporal_unit.len()));
    }
    let (payload_len, encoded_len) =
        read_leb128(&temporal_unit[header_end..]).ok_or(VideoRtpError::MalformedPayload)?;
    let payload_len = usize::try_from(payload_len).map_err(|_| VideoRtpError::MalformedPayload)?;
    let payload_start = header_end
        .checked_add(encoded_len)
        .ok_or(VideoRtpError::MalformedPayload)?;
    let payload_end = payload_start
        .checked_add(payload_len)
        .filter(|end| *end <= temporal_unit.len())
        .ok_or(VideoRtpError::MalformedPayload)?;
    Ok((payload_start, payload_end))
}

fn obu_header_len(obu: &[u8]) -> Option<usize> {
    let header = *obu.first()?;
    if header & (OBU_FORBIDDEN_BIT | OBU_RESERVED_BIT) != 0 {
        return None;
    }
    if header & OBU_EXTENSION_BIT == 0 {
        return Some(1);
    }
    let extension = *obu.get(1)?;
    if extension & OBU_EXTENSION_RESERVED_MASK != 0 {
        return None;
    }
    Some(2)
}

fn obu_type_is_ignored(obu_type: u8) -> bool {
    matches!(
        obu_type,
        0 | OBU_TYPE_TEMPORAL_DELIMITER | OBU_TYPE_TILE_LIST | 9..=OBU_TYPE_PADDING
    )
}

fn packetize_obu_element(
    element: &ObuElement,
    temporal_unit: &Bytes,
    chunk_len: usize,
    first_packet_starts_coded_sequence: bool,
    payloads: &mut Vec<PacketizedVideoPayload>,
) {
    assert!(chunk_len > 0);
    let element_len = element.len();
    let chunk_count = element_len.div_ceil(chunk_len);
    for index in 0..chunk_count {
        let chunk_offset = index
            .checked_mul(chunk_len)
            .expect("bounded AV1 OBU chunk offset fits usize");
        let packet_chunk_len = (element_len - chunk_offset).min(chunk_len);
        let mut header = AGGREGATION_HEADER_W_ONE;
        if index != 0 {
            header |= AGGREGATION_HEADER_Z;
        }
        if index + 1 != chunk_count {
            header |= AGGREGATION_HEADER_Y;
        }
        if packet_starts_coded_sequence(index, first_packet_starts_coded_sequence) {
            header |= AGGREGATION_HEADER_N;
        }
        let payload =
            element.packetize_chunk(temporal_unit, chunk_offset, packet_chunk_len, header);
        payloads.push(payload);
    }
    assert!(chunk_count > 0);
}

fn packet_starts_coded_sequence(
    packet_index: usize,
    first_packet_starts_coded_sequence: bool,
) -> bool {
    if !first_packet_starts_coded_sequence {
        return false;
    }
    packet_index == 0
}

pub struct Av1Depacketizer {
    payload_lane: DepacketizerPayloadLane,
    payload: Option<DepacketizerPayloadWriteLease>,
    current_element_start: Option<usize>,
    open_fragment: bool,
    started: bool,
    poisoned: bool,
    expected_sequence: Option<u16>,
    packet_count: usize,
    input_element_bytes: usize,
    obu_count: usize,
    kept_obu_count: usize,
}

#[derive(Clone, Copy)]
struct Av1AggregationPlan {
    continuation: bool,
    continues: bool,
    element_count: u8,
}

impl Av1Depacketizer {
    pub fn new(payload_lane: DepacketizerPayloadLane) -> Self {
        Self {
            payload_lane,
            payload: None,
            current_element_start: None,
            open_fragment: false,
            started: false,
            poisoned: false,
            expected_sequence: None,
            packet_count: 0,
            input_element_bytes: 0,
            obu_count: 0,
            kept_obu_count: 0,
        }
    }

    pub fn new_standalone() -> Self {
        Self::new(DepacketizerPayloadLane::standalone())
    }

    pub fn in_progress(&self) -> bool {
        self.started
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
        if !self.started {
            self.acquire_payload_storage()?;
        }
        if self.packet_count == AV1_PACKETS_PER_TU_MAX {
            self.reset();
            return Err(VideoRtpError::PacketCountTooLarge {
                count: AV1_PACKETS_PER_TU_MAX + 1,
                limit: AV1_PACKETS_PER_TU_MAX,
            });
        }
        self.packet_count += 1;
        assert!(self.packet_count <= AV1_PACKETS_PER_TU_MAX);
        if self
            .expected_sequence
            .is_some_and(|expected| sequence != expected)
        {
            self.poisoned = true;
        }
        self.expected_sequence = Some(sequence.wrapping_add(1));
        self.started = true;
        if !self.poisoned
            && let Err(error) = self.accumulate(payload)
        {
            self.reset();
            return Err(error.into());
        }
        if !marker {
            return Ok(None);
        }
        self.take_completed_temporal_unit()
    }

    pub fn finish(&mut self) -> Result<Option<DepacketizedVideoPayload>, VideoRtpError> {
        if !self.started {
            return Ok(None);
        }
        self.take_completed_temporal_unit()
    }

    pub fn discard(&mut self) {
        self.reset();
    }

    fn accumulate(&mut self, payload: &Bytes) -> Result<(), DepacketizerPayloadWriteError> {
        let Some(plan) = self.aggregation_plan(payload[0]) else {
            return Ok(());
        };
        self.accumulate_packet_body(&payload[1..], plan)
    }

    fn aggregation_plan(&mut self, header: u8) -> Option<Av1AggregationPlan> {
        if header & AGGREGATION_HEADER_RESERVED_MASK != 0 {
            self.poisoned = true;
            return None;
        }
        let continuation = header & AGGREGATION_HEADER_Z != 0;
        let continues = header & AGGREGATION_HEADER_Y != 0;
        if header & AGGREGATION_HEADER_N != 0 {
            if continuation {
                self.poisoned = true;
                return None;
            }
            if self.packet_count != 1 {
                self.poisoned = true;
                return None;
            }
        }
        let element_count = (header & AGGREGATION_HEADER_W_MASK) >> AGGREGATION_HEADER_W_SHIFT;
        Some(Av1AggregationPlan {
            continuation,
            continues,
            element_count,
        })
    }

    fn accumulate_packet_body(
        &mut self,
        body: &[u8],
        plan: Av1AggregationPlan,
    ) -> Result<(), DepacketizerPayloadWriteError> {
        let mut offset = 0usize;
        let mut index = 0usize;
        while offset < body.len() {
            let final_without_length =
                plan.element_count != 0 && index + 1 == usize::from(plan.element_count);
            let Some((length, header_len)) = element_length(body, offset, final_without_length)
            else {
                self.poisoned = true;
                return Ok(());
            };
            offset += header_len;
            let Some(element_end) = offset.checked_add(length) else {
                self.poisoned = true;
                return Ok(());
            };
            let Some(element) = body.get(offset..element_end) else {
                self.poisoned = true;
                return Ok(());
            };
            if index == 0 && plan.continuation {
                self.append_fragment(element)?;
            } else {
                self.begin_element(element)?;
            }
            if self.poisoned {
                return Ok(());
            }
            offset = element_end;
            index += 1;
            let has_more_elements = if plan.element_count == 0 {
                offset < body.len()
            } else {
                index < usize::from(plan.element_count)
            };
            let element_continues = !has_more_elements && plan.continues;
            if element_continues {
                self.open_fragment = true;
            } else {
                self.open_fragment = false;
                self.finish_element()?;
                if self.poisoned {
                    return Ok(());
                }
            }
            if plan.element_count != 0 && index == usize::from(plan.element_count) {
                break;
            }
        }
        self.finish_packet_body(body.len(), offset, index, plan);
        Ok(())
    }

    fn finish_packet_body(
        &mut self,
        body_len: usize,
        offset: usize,
        index: usize,
        plan: Av1AggregationPlan,
    ) {
        if offset != body_len {
            self.poisoned = true;
            return;
        }
        if index == 0 {
            self.poisoned = true;
            return;
        }
        let element_count_mismatch =
            plan.element_count != 0 && index != usize::from(plan.element_count);
        if element_count_mismatch {
            self.poisoned = true;
            return;
        }
        assert_eq!(self.open_fragment, plan.continues);
    }

    fn begin_element(&mut self, element: &[u8]) -> Result<(), DepacketizerPayloadWriteError> {
        if self.open_fragment {
            self.poisoned = true;
            return Ok(());
        }
        if element.is_empty() {
            self.poisoned = true;
            return Ok(());
        }
        if self.current_element_start.is_some() {
            self.poisoned = true;
            return Ok(());
        }
        if self.obu_count == AV1_OBUS_PER_TU_MAX {
            self.poisoned = true;
            return Ok(());
        }
        self.accept_input_element_bytes(element.len())?;
        let payload = self.payload_mut();
        let element_start = payload.len();
        payload.append(element)?;
        self.current_element_start = Some(element_start);
        self.obu_count += 1;
        assert!(self.obu_count <= AV1_OBUS_PER_TU_MAX);
        Ok(())
    }

    fn append_fragment(&mut self, element: &[u8]) -> Result<(), DepacketizerPayloadWriteError> {
        if !self.open_fragment {
            self.poisoned = true;
            return Ok(());
        }
        if element.is_empty() {
            self.poisoned = true;
            return Ok(());
        }
        if self.current_element_start.is_none() {
            self.poisoned = true;
            return Ok(());
        };
        self.accept_input_element_bytes(element.len())?;
        self.payload_mut().append(element)?;
        Ok(())
    }

    fn accept_input_element_bytes(
        &mut self,
        element_len: usize,
    ) -> Result<(), DepacketizerPayloadWriteError> {
        assert!(element_len > 0);
        let input_element_bytes = self.input_element_bytes.checked_add(element_len).ok_or(
            DepacketizerPayloadWriteError::Finalize(
                DepacketizerPayloadFinalizeError::PayloadTooLarge {
                    offered: usize::MAX,
                    limit: AV1_TEMPORAL_UNIT_LEN_MAX,
                },
            ),
        )?;
        if input_element_bytes > AV1_TEMPORAL_UNIT_LEN_MAX {
            return Err(DepacketizerPayloadWriteError::Finalize(
                DepacketizerPayloadFinalizeError::PayloadTooLarge {
                    offered: input_element_bytes,
                    limit: AV1_TEMPORAL_UNIT_LEN_MAX,
                },
            ));
        }
        self.input_element_bytes = input_element_bytes;
        Ok(())
    }

    fn finish_element(&mut self) -> Result<(), DepacketizerPayloadWriteError> {
        let Some(element_start) = self.current_element_start.take() else {
            self.poisoned = true;
            return Ok(());
        };
        let parts = {
            let payload = self
                .payload
                .as_ref()
                .expect("started AV1 depacketizer owns payload storage");
            let obu = &payload.bytes()[element_start..];
            serialized_obu_parts(obu)
        };
        let Some(parts) = parts else {
            self.poisoned = true;
            return Ok(());
        };
        let Some(parts) = parts else {
            self.payload_mut().truncate(element_start);
            return Ok(());
        };
        self.normalize_element(element_start, parts)?;
        self.kept_obu_count += 1;
        assert!(self.kept_obu_count <= self.obu_count);
        Ok(())
    }

    fn normalize_element(
        &mut self,
        element_start: usize,
        parts: SerializedObuParts,
    ) -> Result<(), DepacketizerPayloadWriteError> {
        let payload = self.payload_mut();
        let raw_end = payload.len();
        let source_start = element_start
            .checked_add(parts.payload_start)
            .expect("bounded AV1 source start fits usize");
        assert!(source_start <= raw_end);
        let extension = if parts.header_len == 2 {
            Some(payload.bytes()[element_start + 1])
        } else {
            None
        };
        let payload_len = raw_end - source_start;
        assert_eq!(payload_len, parts.payload_len);
        let payload_len = u32::try_from(payload_len).map_err(|_| {
            DepacketizerPayloadWriteError::Finalize(
                DepacketizerPayloadFinalizeError::PayloadTooLarge {
                    offered: payload_len,
                    limit: AV1_TEMPORAL_UNIT_LEN_MAX,
                },
            )
        })?;
        let (encoded_len, encoded) = encode_leb128(payload_len);
        let destination_start = element_start
            .checked_add(parts.header_len)
            .and_then(|start| start.checked_add(encoded_len))
            .expect("bounded AV1 destination start fits usize");
        let final_end = destination_start
            .checked_add(parts.payload_len)
            .expect("bounded AV1 normalized element end fits usize");
        if final_end > raw_end {
            payload.resize(final_end)?;
        }
        payload.copy_within(source_start..raw_end, destination_start);
        payload.write_at(element_start, &[parts.header | OBU_HAS_SIZE_BIT]);
        if let Some(extension) = extension {
            payload.write_at(element_start + 1, &[extension]);
        }
        payload.write_at(element_start + parts.header_len, &encoded[..encoded_len]);
        payload.truncate(final_end);
        Ok(())
    }

    fn take_completed_temporal_unit(
        &mut self,
    ) -> Result<Option<DepacketizedVideoPayload>, VideoRtpError> {
        let invalid = self.poisoned
            || self.open_fragment
            || self.current_element_start.is_some()
            || self.kept_obu_count == 0;
        if invalid {
            self.reset();
            return Ok(None);
        }
        let payload = self
            .payload
            .take()
            .expect("completed AV1 depacketizer owns payload storage");
        self.reset_state();
        let payload = payload.finish().map_err(VideoRtpError::from)?;
        assert!(!payload.is_empty());
        assert!(payload.len() <= AV1_TEMPORAL_UNIT_LEN_MAX);
        Ok(Some(payload))
    }

    fn reset(&mut self) {
        self.payload = None;
        self.reset_state();
    }

    fn reset_state(&mut self) {
        self.open_fragment = false;
        self.started = false;
        self.poisoned = false;
        self.expected_sequence = None;
        self.packet_count = 0;
        self.input_element_bytes = 0;
        self.obu_count = 0;
        self.kept_obu_count = 0;
        self.current_element_start = None;
    }

    fn acquire_payload_storage(&mut self) -> Result<(), VideoRtpError> {
        if self.payload.is_some() {
            return Ok(());
        }
        self.payload = Some(
            self.payload_lane
                .try_acquire()
                .map_err(VideoRtpError::from)?,
        );
        Ok(())
    }

    fn payload_mut(&mut self) -> &mut DepacketizerPayloadWriteLease {
        self.payload
            .as_mut()
            .expect("started AV1 depacketizer owns payload storage")
    }
}

pub fn av1_frame_without_last_obu_size(frame: &[u8], out: &mut Vec<u8>) -> bool {
    out.clear();
    let Some(last) = last_obu(frame) else {
        return false;
    };
    let header_end = last.start + last.header_len;
    out.reserve(frame.len());
    out.extend_from_slice(&frame[..header_end]);
    out[last.start] &= !OBU_HAS_SIZE_BIT;
    out.extend_from_slice(&frame[last.payload_start..]);
    assert!(out.len() <= frame.len());
    true
}

pub fn av1_frame_with_last_obu_size(frame: &mut Vec<u8>) -> bool {
    let Some(last) = last_obu(frame) else {
        return false;
    };
    if frame[last.start] & OBU_HAS_SIZE_BIT != 0 {
        return true;
    }
    let header_end = last.start + last.header_len;
    assert_eq!(header_end, last.payload_start);
    let Ok(payload_len) = u32::try_from(frame.len() - header_end) else {
        return false;
    };
    let (encoded_len, encoded) = encode_leb128(payload_len);
    frame[last.start] |= OBU_HAS_SIZE_BIT;
    frame.splice(
        header_end..header_end,
        encoded[..encoded_len].iter().copied(),
    );
    true
}

struct LastObu {
    start: usize,
    header_len: usize,
    payload_start: usize,
}

fn last_obu(frame: &[u8]) -> Option<LastObu> {
    let mut start = 0usize;
    while start < frame.len() {
        let header = frame[start];
        let header_len = obu_header_len(&frame[start..])?;
        let header_end = start
            .checked_add(header_len)
            .filter(|end| *end <= frame.len())?;
        if header & OBU_HAS_SIZE_BIT == 0 {
            return Some(LastObu {
                start,
                header_len,
                payload_start: header_end,
            });
        }
        let (payload_len, encoded_len) = read_leb128(&frame[header_end..])?;
        let payload_start = header_end + encoded_len;
        let payload_end = payload_start
            .checked_add(usize::try_from(payload_len).ok()?)
            .filter(|end| *end <= frame.len())?;
        if payload_end == frame.len() {
            return Some(LastObu {
                start,
                header_len,
                payload_start,
            });
        }
        assert!(payload_end > start);
        start = payload_end;
    }
    None
}

fn element_length(
    body: &[u8],
    offset: usize,
    final_without_length: bool,
) -> Option<(usize, usize)> {
    if final_without_length {
        return Some((body.len().checked_sub(offset)?, 0));
    }
    let (length, encoded_len) = read_leb128(body.get(offset..)?)?;
    Some((usize::try_from(length).ok()?, encoded_len))
}

#[derive(Clone, Copy)]
struct SerializedObuParts {
    header: u8,
    header_len: usize,
    payload_start: usize,
    payload_len: usize,
}

fn serialized_obu_parts(obu: &[u8]) -> Option<Option<SerializedObuParts>> {
    let header = *obu.first()?;
    let header_len = obu_header_len(obu)?;
    let obu_type = (header & OBU_TYPE_MASK) >> OBU_TYPE_SHIFT;
    if obu_type_is_ignored(obu_type) {
        return Some(None);
    }
    let (payload_start, payload_len) = if header & OBU_HAS_SIZE_BIT != 0 {
        let (payload_len, encoded_len) = read_leb128(&obu[header_len..])?;
        let payload_len = usize::try_from(payload_len).ok()?;
        let payload_start = header_len.checked_add(encoded_len)?;
        if payload_start.checked_add(payload_len)? != obu.len() {
            return None;
        }
        (payload_start, payload_len)
    } else {
        (header_len, obu.len().checked_sub(header_len)?)
    };
    Some(Some(SerializedObuParts {
        header,
        header_len,
        payload_start,
        payload_len,
    }))
}

fn read_leb128(bytes: &[u8]) -> Option<(u64, usize)> {
    let mut value = 0u64;
    let mut shift = 0u32;
    for (index, byte) in bytes.iter().copied().take(8).enumerate() {
        value |= u64::from(byte & 0x7f) << shift;
        if byte & 0x80 == 0 {
            return Some((value, index + 1));
        }
        shift += 7;
    }
    None
}

fn encode_leb128(mut value: u32) -> (usize, [u8; 5]) {
    let mut output = [0u8; 5];
    let mut len = 0usize;
    loop {
        let mut byte = (value & 0x7f) as u8;
        value >>= 7;
        if value != 0 {
            byte |= 0x80;
        }
        output[len] = byte;
        len += 1;
        if value == 0 {
            assert!(len <= output.len());
            return (len, output);
        }
    }
}
