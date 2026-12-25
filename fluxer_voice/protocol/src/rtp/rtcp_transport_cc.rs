// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Instant;

use crate::media_contract::RTCP_TRANSPORT_CC_STATUS_MAX;
use bytes::{BufMut, Bytes, BytesMut};

use crate::rtp::VoiceRtpError;
use crate::rtp::rtcp::RtcpPacketKind;

pub const RTCP_TRANSPORT_CC_FLUSH_THRESHOLD: usize = RTCP_TRANSPORT_CC_STATUS_MAX - 64;
pub const CAMERA_FEEDBACK_PACKETS: usize = 6;
pub const CAMERA_FEEDBACK_INTERVAL_US: u32 = 12_000;

pub const TRANSPORT_CC_REORDER_WINDOW_MAX_US: i64 = 100_000;

pub const TRANSPORT_CC_REORDER_WINDOW_HOLD_US: i64 = 10_000_000;

pub const TRANSPORT_CC_REREPORT_WINDOW_US: i64 = 500_000;

const TRANSPORT_CC_REPORTED_MAX: usize = 4 * RTCP_TRANSPORT_CC_STATUS_MAX;

const _: () = assert!(RTCP_TRANSPORT_CC_FLUSH_THRESHOLD < RTCP_TRANSPORT_CC_STATUS_MAX);
const _: () = assert!(TRANSPORT_CC_REREPORT_WINDOW_US > TRANSPORT_CC_REORDER_WINDOW_MAX_US);

const RTCP_PADDING_MASK: u8 = 0x20;
const RTCP_PT_RTPFB: u8 = RtcpPacketKind::TransportCc.packet_type();
const RTCP_FMT_TCC: u8 = RtcpPacketKind::TransportCc
    .format()
    .expect("transport CC declares an RTCP format");
const TRANSPORT_CC_SYMBOL_NOT_RECEIVED: u8 = 0;
const TRANSPORT_CC_SYMBOL_SMALL_DELTA: u8 = 1;
const TRANSPORT_CC_SYMBOL_LARGE_DELTA: u8 = 2;
const TRANSPORT_CC_SYMBOL_RESERVED: u8 = 3;
const TRANSPORT_CC_RUN_LENGTH_MAX: usize = 0x1FFF;
const TRANSPORT_CC_RUN_LENGTH_MASK: u16 = 0x1FFF;
const TRANSPORT_CC_STATUS_VECTOR_PREFIX: u16 = 0x8000;
const TRANSPORT_CC_TWO_BIT_VECTOR_FLAG: u16 = 0x4000;
const TRANSPORT_CC_TWO_BIT_VECTOR_PREFIX: u16 =
    TRANSPORT_CC_STATUS_VECTOR_PREFIX | TRANSPORT_CC_TWO_BIT_VECTOR_FLAG;
const TRANSPORT_CC_ONE_BIT_VECTOR_STATUS_MAX: usize = 14;
const TRANSPORT_CC_TWO_BIT_VECTOR_STATUS_MAX: usize = 7;
const TRANSPORT_CC_DELTA_US_MAX: i64 = i16::MAX as i64 * 250;
const TRANSPORT_CC_DELTA_US_MIN: i64 = i16::MIN as i64 * 250;
const TRANSPORT_CC_FIXED_LEN: usize = 20;
const TRANSPORT_CC_ALIGNMENT_PADDING_MAX: usize = 3;

pub struct TransportCcFeedbackRequest<'a> {
    pub sender_ssrc: u32,
    pub base_sequence: u16,
    pub reference_time_64ms: u32,
    pub feedback_count: u8,
    pub statuses: &'a [TransportCcPacketStatus],
}

#[must_use]
pub struct TransportCcFeedbackPacket {
    encoded: Bytes,
}

impl TransportCcFeedbackPacket {
    pub fn into_bytes(self) -> Bytes {
        assert!(self.encoded.len() >= crate::rtp::rtcp::RTCP_PACKET_LEN_MIN);
        assert!(self.encoded.len().is_multiple_of(4));
        self.encoded
    }
}

pub fn build_transport_cc_feedback(
    request: TransportCcFeedbackRequest<'_>,
) -> Result<Bytes, VoiceRtpError> {
    validate_transport_cc_request(&request)?;
    let mut symbols = [0u8; RTCP_TRANSPORT_CC_STATUS_MAX];
    let mut delta_units = [0i16; RTCP_TRANSPORT_CC_STATUS_MAX];
    classify_transport_cc_statuses(&request, &mut symbols, &mut delta_units)?;
    let mut out = transport_cc_header(&request);
    encode_transport_cc_status_chunks(&mut out, &symbols[..request.statuses.len()]);
    append_transport_cc_deltas(
        &mut out,
        &symbols[..request.statuses.len()],
        &delta_units[..request.statuses.len()],
    );
    finish_transport_cc_packet(out)
}

fn validate_transport_cc_request(
    request: &TransportCcFeedbackRequest<'_>,
) -> Result<(), VoiceRtpError> {
    if request.sender_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    if request.statuses.is_empty() {
        return Err(VoiceRtpError::EmptyPayload);
    }
    if request.statuses.len() > RTCP_TRANSPORT_CC_STATUS_MAX {
        return Err(VoiceRtpError::TooManyTransportCcStatuses {
            len: request.statuses.len(),
            limit: RTCP_TRANSPORT_CC_STATUS_MAX,
        });
    }
    if request.reference_time_64ms > 0x00FF_FFFF {
        return Err(VoiceRtpError::Marshal);
    }
    assert!(!request.statuses.is_empty());
    assert!(request.statuses.len() <= RTCP_TRANSPORT_CC_STATUS_MAX);
    Ok(())
}

fn classify_transport_cc_statuses(
    request: &TransportCcFeedbackRequest<'_>,
    symbols: &mut [u8; RTCP_TRANSPORT_CC_STATUS_MAX],
    delta_units: &mut [i16; RTCP_TRANSPORT_CC_STATUS_MAX],
) -> Result<(), VoiceRtpError> {
    assert!(!request.statuses.is_empty());
    assert!(request.statuses.len() <= symbols.len());
    for (index, status) in request.statuses.iter().enumerate() {
        let sequence_offset = u16::try_from(index).expect("bounded transport-cc index fits u16");
        let expected_sequence = request.base_sequence.wrapping_add(sequence_offset);
        if status.sequence != expected_sequence {
            return Err(VoiceRtpError::Marshal);
        }
        if !status.received {
            continue;
        }
        let units = transport_cc_delta_units(status.delta_us)?;
        delta_units[index] = units;
        symbols[index] = transport_cc_delta_symbol(units);
    }
    Ok(())
}

fn transport_cc_header(request: &TransportCcFeedbackRequest<'_>) -> BytesMut {
    assert!(!request.statuses.is_empty());
    assert!(request.statuses.len() <= RTCP_TRANSPORT_CC_STATUS_MAX);
    let capacity = request
        .statuses
        .len()
        .checked_mul(4)
        .and_then(|len| len.checked_add(24))
        .expect("bounded transport-cc capacity fits usize");
    let mut out = BytesMut::with_capacity(capacity);
    out.resize(TRANSPORT_CC_FIXED_LEN, 0);
    out[0] = 0x80 | RTCP_FMT_TCC;
    out[1] = RTCP_PT_RTPFB;
    out[4..8].copy_from_slice(&request.sender_ssrc.to_be_bytes());
    out[12..14].copy_from_slice(&request.base_sequence.to_be_bytes());
    let status_count =
        u16::try_from(request.statuses.len()).expect("bounded transport-cc count fits u16");
    out[14..16].copy_from_slice(&status_count.to_be_bytes());
    let ref_time = request.reference_time_64ms.to_be_bytes();
    out[16..19].copy_from_slice(&ref_time[1..4]);
    out[19] = request.feedback_count;
    assert_eq!(out.len(), TRANSPORT_CC_FIXED_LEN);
    assert!(out.capacity() >= capacity);
    out
}

fn append_transport_cc_deltas(out: &mut BytesMut, symbols: &[u8], delta_units: &[i16]) {
    assert_eq!(symbols.len(), delta_units.len());
    assert!(symbols.len() <= RTCP_TRANSPORT_CC_STATUS_MAX);
    for index in 0..symbols.len() {
        match symbols[index] {
            TRANSPORT_CC_SYMBOL_NOT_RECEIVED => {}
            TRANSPORT_CC_SYMBOL_SMALL_DELTA => out.put_u8(
                u8::try_from(delta_units[index])
                    .expect("small transport-cc delta is an unsigned byte"),
            ),
            TRANSPORT_CC_SYMBOL_LARGE_DELTA => out.put_i16(delta_units[index]),
            _ => unreachable!("transport-cc builder emitted a reserved status symbol"),
        }
    }
}

fn finish_transport_cc_packet(mut out: BytesMut) -> Result<Bytes, VoiceRtpError> {
    assert!(out.len() >= TRANSPORT_CC_FIXED_LEN);
    let padding = (4 - out.len() % 4) % 4;
    if padding > 0 {
        for _ in 0..padding {
            out.put_u8(0);
        }
        let last = out.len() - 1;
        out[last] = u8::try_from(padding).expect("RTCP alignment padding fits u8");
        out[0] |= RTCP_PADDING_MASK;
    }
    let words_less_one = out.len() / 4 - 1;
    let packet_len_limit = (usize::from(u16::MAX) + 1) * 4;
    let encoded_words =
        u16::try_from(words_less_one).map_err(|_| VoiceRtpError::PayloadTooLarge {
            len: out.len(),
            limit: packet_len_limit,
        })?;
    out[2..4].copy_from_slice(&encoded_words.to_be_bytes());
    assert!(out.len().is_multiple_of(4));
    assert!(out.len() <= packet_len_limit);
    Ok(out.freeze())
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub struct TransportCcPacketStatus {
    pub sequence: u16,
    pub received: bool,
    pub delta_us: i32,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct TransportCcFeedbackRef<'a> {
    pub sender_ssrc: u32,
    pub base_sequence: u16,
    pub packet_status_count: u16,
    pub reference_time_64ms: u32,
    pub feedback_count: u8,
    pub statuses: &'a [TransportCcPacketStatus],
}

#[derive(Debug, Clone)]
pub struct TransportCcReceiver {
    pending: [TransportCcPending; RTCP_TRANSPORT_CC_STATUS_MAX],
    pending_len: usize,
    pending_camera_end: usize,
    base_instant: Option<Instant>,
    base_arrival_us: u64,
    next_sequence: u16,
    initialized: bool,
    feedback_count: u8,
    dropped_observations: u64,
    reorder_window_us: i64,
    last_reorder_us: Option<i64>,
    reported: Box<[TransportCcPending]>,
    reported_len: usize,
    reported_next: usize,
    rereport_len: usize,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
struct TransportCcPending {
    sequence: u16,
    received: bool,
    arrival_us: i64,
    overtaken_us: i64,
    reported_us: i64,
}

impl TransportCcReceiver {
    pub fn new() -> Self {
        Self {
            pending: [TransportCcPending::default(); RTCP_TRANSPORT_CC_STATUS_MAX],
            pending_len: 0,
            pending_camera_end: 0,
            base_instant: None,
            base_arrival_us: 0,
            next_sequence: 0,
            initialized: false,
            feedback_count: 0,
            dropped_observations: 0,
            reorder_window_us: 0,
            last_reorder_us: None,
            reported: vec![TransportCcPending::default(); TRANSPORT_CC_REPORTED_MAX]
                .into_boxed_slice(),
            reported_len: 0,
            reported_next: 0,
            rereport_len: 0,
        }
    }

    pub fn observe(&mut self, sequence: u16, arrival: Instant) {
        let base = *self.base_instant.get_or_insert(arrival);
        let elapsed = arrival
            .checked_duration_since(base)
            .expect("transport-cc arrival times are monotonic");
        let arrival_us = u64::try_from(elapsed.as_micros())
            .expect("transport-cc receiver lifetime microseconds fit u64");
        self.observe_at_us(sequence, arrival_us);
    }

    pub fn observe_uplink(&mut self, sequence: u16, arrival: Instant, camera: bool) {
        self.observe(sequence, arrival);
        if camera {
            let distance = usize::from(self.next_sequence.wrapping_sub(sequence));
            if (1..=self.pending_len).contains(&distance) {
                let index = self.pending_len - distance;
                self.pending_camera_end = self.pending_camera_end.max(index + 1);
            }
        }
    }

    pub fn observe_at_us(&mut self, sequence: u16, arrival_us: u64) {
        if !self.initialized {
            self.initialized = true;
            self.next_sequence = sequence;
            self.base_arrival_us = arrival_us;
        }
        let mut diff = sequence.wrapping_sub(self.next_sequence);
        if diff >= 0x8000 {
            self.observe_pending(sequence, arrival_us);
            return;
        }
        let required = self
            .pending_len
            .checked_add(usize::from(diff))
            .and_then(|len| len.checked_add(1))
            .expect("bounded transport-cc pending length fits usize");
        if required > RTCP_TRANSPORT_CC_STATUS_MAX {
            if self.pending_len != 0 {
                self.dropped_observations = self
                    .dropped_observations
                    .checked_add(1)
                    .expect("transport-cc dropped observation count overflow");
                return;
            }
            self.next_sequence = sequence;
            self.reported_len = 0;
            self.rereport_len = 0;
            diff = 0;
        }
        let relative_us = self.relative_arrival_us(arrival_us);
        for _ in 0..usize::from(diff) {
            assert!(self.push_pending(self.next_sequence, false, 0, relative_us));
            self.next_sequence = self.next_sequence.wrapping_add(1);
        }
        assert!(self.push_pending(sequence, true, relative_us, relative_us));
        self.next_sequence = sequence.wrapping_add(1);
    }

    fn observe_pending(&mut self, sequence: u16, arrival_us: u64) {
        let relative_us = self.relative_arrival_us(arrival_us);
        let distance = usize::from(self.next_sequence.wrapping_sub(sequence));
        if distance == 0 {
            return;
        }
        if distance > self.pending_len {
            self.observe_reported(distance - self.pending_len, sequence, relative_us);
            return;
        }
        let index = self.pending_len - distance;
        assert_eq!(self.pending[index].sequence, sequence);
        if self.pending[index].received {
            return;
        }
        let overtaken_us = self.pending[index].overtaken_us;
        self.pending[index].received = true;
        self.pending[index].arrival_us = relative_us;
        self.widen_reorder_window(relative_us - overtaken_us, relative_us);
    }

    fn observe_reported(&mut self, age: usize, sequence: u16, relative_us: i64) {
        assert!(age > 0);
        if age > self.reported_len {
            return;
        }
        let slot = self.reported_slot(age);
        let entry = &mut self.reported[slot];
        assert_eq!(entry.sequence, sequence);
        if entry.received {
            return;
        }
        entry.received = true;
        entry.arrival_us = relative_us;
        let overtaken_us = entry.overtaken_us;
        let reported_us = entry.reported_us;
        self.widen_reorder_window(relative_us - overtaken_us, relative_us);
        if relative_us - reported_us <= TRANSPORT_CC_REREPORT_WINDOW_US {
            self.rereport_len = self.rereport_len.max(age);
        }
        assert!(self.rereport_len <= self.reported_len);
    }

    fn reported_slot(&self, age: usize) -> usize {
        assert!(age > 0 && age <= self.reported_len);
        (self.reported_next + TRANSPORT_CC_REPORTED_MAX - age) % TRANSPORT_CC_REPORTED_MAX
    }

    fn push_reported(&mut self, entry: TransportCcPending) {
        assert_eq!(self.rereport_len, 0);
        self.reported[self.reported_next] = entry;
        self.reported_next = (self.reported_next + 1) % TRANSPORT_CC_REPORTED_MAX;
        self.reported_len = (self.reported_len + 1).min(TRANSPORT_CC_REPORTED_MAX);
    }

    fn widen_reorder_window(&mut self, reorder_us: i64, now_us: i64) {
        assert!(reorder_us >= 0);
        let wanted = reorder_us
            .saturating_add(reorder_us / 4)
            .min(TRANSPORT_CC_REORDER_WINDOW_MAX_US);
        self.reorder_window_us = self.reorder_window_us.max(wanted);
        self.last_reorder_us = Some(now_us);
    }

    pub fn reorder_window_us(&self) -> i64 {
        self.reorder_window_us
    }

    pub fn pending_len(&self) -> usize {
        self.pending_len
    }

    pub fn rereport_len(&self) -> usize {
        self.rereport_len
    }

    pub fn feedback_len(&self) -> usize {
        self.pending_len + self.rereport_len
    }

    pub fn has_feedback(&self) -> bool {
        self.feedback_len() != 0
    }

    pub fn wants_flush(&self) -> bool {
        self.pending_len >= RTCP_TRANSPORT_CC_FLUSH_THRESHOLD
    }

    pub fn camera_feedback_due(&self) -> bool {
        if self.pending_camera_end == 0 || self.pending_len < CAMERA_FEEDBACK_PACKETS {
            return false;
        }
        if self.reported_len == 0 {
            return true;
        }
        let last = self.reported[self.reported_slot(1)].reported_us;
        self.pending[self.pending_len - 1]
            .arrival_us
            .saturating_sub(last)
            >= i64::from(CAMERA_FEEDBACK_INTERVAL_US)
    }

    pub fn dropped_observations(&self) -> u64 {
        self.dropped_observations
    }

    pub fn build_feedback(
        &mut self,
        sender_ssrc: u32,
        now: Instant,
    ) -> Option<TransportCcFeedbackPacket> {
        let base = self.base_instant?;
        let elapsed = now.saturating_duration_since(base);
        let now_us = u64::try_from(elapsed.as_micros())
            .expect("transport-cc receiver lifetime microseconds fit u64");
        self.build_feedback_at_us(sender_ssrc, now_us)
    }

    pub fn build_feedback_at_us(
        &mut self,
        sender_ssrc: u32,
        now_us: u64,
    ) -> Option<TransportCcFeedbackPacket> {
        if !self.has_feedback() {
            return None;
        }
        assert!(sender_ssrc != 0);
        let now_us = i64::try_from(now_us.saturating_sub(self.base_arrival_us))
            .expect("transport-cc receiver lifetime microseconds fit i64");
        self.expire_reorder_window(now_us);
        let span = self.rereport_len;
        let rereported_max = span.min(RTCP_TRANSPORT_CC_STATUS_MAX);
        let ready = (rereported_max + self.settled_len(now_us)).min(RTCP_TRANSPORT_CC_STATUS_MAX);
        if ready == 0 {
            return None;
        }
        let batch = |index: usize| {
            if index < rereported_max {
                self.reported[self.reported_slot(span - index)]
            } else {
                self.pending[index - rereported_max]
            }
        };
        let mut statuses = [TransportCcPacketStatus::default(); RTCP_TRANSPORT_CC_STATUS_MAX];
        let first_received = (0..ready)
            .map(batch)
            .find(|item| item.received)
            .expect("non-empty transport-cc batch contains an observed packet")
            .arrival_us;
        let reference_time_64ms_full = first_received / 64_000;
        let reference_time_64ms = u32::try_from(reference_time_64ms_full & 0x00FF_FFFF)
            .expect("masked transport-cc reference time fits u32");
        let mut previous_arrival_us = reference_time_64ms_full
            .checked_mul(64_000)
            .expect("transport-cc reference time multiplication fits i64");
        let mut split = ready;
        for (index, pending) in (0..ready).map(batch).enumerate() {
            statuses[index] = TransportCcPacketStatus {
                sequence: pending.sequence,
                received: pending.received,
                delta_us: 0,
            };
            if pending.received {
                let delta_us = pending
                    .arrival_us
                    .checked_sub(previous_arrival_us)
                    .expect("transport-cc arrival times are monotonic");
                if !(TRANSPORT_CC_DELTA_US_MIN..=TRANSPORT_CC_DELTA_US_MAX).contains(&delta_us) {
                    split = index;
                    break;
                }
                statuses[index].delta_us = i32::try_from(delta_us)
                    .expect("representable transport-cc arrival delta fits i32");
                previous_arrival_us = pending.arrival_us;
            }
        }
        assert!(split != 0);
        let base_sequence = batch(0).sequence;
        let feedback = build_transport_cc_feedback(TransportCcFeedbackRequest {
            sender_ssrc,
            base_sequence,
            reference_time_64ms,
            feedback_count: self.feedback_count,
            statuses: &statuses[..split],
        })
        .expect("validated transport-cc receiver batch must encode");
        let rereported = split.min(rereported_max);
        self.rereport_len = span - rereported;
        while self.rereport_len > 0
            && !self.reported[self.reported_slot(self.rereport_len)].received
        {
            self.rereport_len -= 1;
        }
        let consumed = split - rereported;
        assert!(consumed == 0 || self.rereport_len == 0);
        for index in 0..consumed {
            self.push_reported(TransportCcPending {
                reported_us: now_us,
                ..self.pending[index]
            });
        }
        self.pending.copy_within(consumed..self.pending_len, 0);
        self.pending_len -= consumed;
        self.pending_camera_end = self.pending_camera_end.saturating_sub(consumed);
        self.feedback_count = self.feedback_count.wrapping_add(1);
        Some(TransportCcFeedbackPacket { encoded: feedback })
    }

    fn expire_reorder_window(&mut self, now_us: i64) {
        if self
            .last_reorder_us
            .is_some_and(|last| now_us - last >= TRANSPORT_CC_REORDER_WINDOW_HOLD_US)
        {
            self.reorder_window_us = 0;
            self.last_reorder_us = None;
        }
    }

    fn settled_len(&self, now_us: i64) -> usize {
        if self.wants_flush() {
            return self.pending_len;
        }
        self.pending[..self.pending_len]
            .iter()
            .position(|pending| {
                !pending.received && now_us - pending.overtaken_us < self.reorder_window_us
            })
            .unwrap_or(self.pending_len)
    }

    fn push_pending(
        &mut self,
        sequence: u16,
        received: bool,
        arrival_us: i64,
        overtaken_us: i64,
    ) -> bool {
        if self.pending_len >= RTCP_TRANSPORT_CC_STATUS_MAX {
            return false;
        }
        self.pending[self.pending_len] = TransportCcPending {
            sequence,
            received,
            arrival_us,
            overtaken_us,
            reported_us: 0,
        };
        self.pending_len += 1;
        true
    }

    fn relative_arrival_us(&self, arrival_us: u64) -> i64 {
        assert!(self.initialized);
        let elapsed = arrival_us
            .checked_sub(self.base_arrival_us)
            .expect("transport-cc arrival times are monotonic");
        let micros =
            i64::try_from(elapsed).expect("transport-cc receiver lifetime microseconds fit i64");
        micros / 250 * 250
    }
}

impl Default for TransportCcReceiver {
    fn default() -> Self {
        Self::new()
    }
}

#[derive(Debug, Clone)]
pub(crate) struct TransportCcFeedbackScratch {
    statuses: [TransportCcPacketStatus; RTCP_TRANSPORT_CC_STATUS_MAX],
    symbols: [u8; RTCP_TRANSPORT_CC_STATUS_MAX],
}

impl Default for TransportCcFeedbackScratch {
    fn default() -> Self {
        Self {
            statuses: [TransportCcPacketStatus::default(); RTCP_TRANSPORT_CC_STATUS_MAX],
            symbols: [0; RTCP_TRANSPORT_CC_STATUS_MAX],
        }
    }
}

pub(crate) fn parse_transport_cc_packet<'a>(
    packet: &[u8],
    scratch: &'a mut TransportCcFeedbackScratch,
) -> Result<TransportCcFeedbackRef<'a>, VoiceRtpError> {
    if packet.len() < TRANSPORT_CC_FIXED_LEN {
        return Err(VoiceRtpError::Unmarshal);
    }
    let sender_ssrc = read_u32(packet, 4);
    if sender_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    if read_u32(packet, 8) != 0 {
        return Err(VoiceRtpError::Unmarshal);
    }
    let packet_status_count = read_u16(packet, 14);
    let status_count = usize::from(packet_status_count);
    if status_count == 0 {
        return Err(VoiceRtpError::Unmarshal);
    }
    if status_count > RTCP_TRANSPORT_CC_STATUS_MAX {
        return Err(VoiceRtpError::TooManyTransportCcStatuses {
            len: status_count,
            limit: RTCP_TRANSPORT_CC_STATUS_MAX,
        });
    }
    let offset = parse_transport_cc_symbols(packet, &mut scratch.symbols, status_count)?;
    let base_sequence = read_u16(packet, 12);
    let offset = parse_transport_cc_statuses(
        packet,
        &scratch.symbols,
        &mut scratch.statuses,
        status_count,
        base_sequence,
        offset,
    )?;
    let alignment_padding = &packet[offset..];
    if alignment_padding.len() > TRANSPORT_CC_ALIGNMENT_PADDING_MAX {
        return Err(VoiceRtpError::Unmarshal);
    }
    if alignment_padding.iter().any(|byte| *byte != 0) {
        return Err(VoiceRtpError::Unmarshal);
    }
    assert_eq!(scratch.statuses[..status_count].len(), status_count);
    assert!(offset <= packet.len());
    Ok(TransportCcFeedbackRef {
        sender_ssrc,
        base_sequence,
        packet_status_count,
        reference_time_64ms: read_u24(packet, 16),
        feedback_count: packet[19],
        statuses: &scratch.statuses[..status_count],
    })
}

fn parse_transport_cc_symbols(
    packet: &[u8],
    symbols: &mut [u8; RTCP_TRANSPORT_CC_STATUS_MAX],
    status_count: usize,
) -> Result<usize, VoiceRtpError> {
    assert!(packet.len() >= TRANSPORT_CC_FIXED_LEN);
    assert!(status_count <= symbols.len());
    let mut offset = TRANSPORT_CC_FIXED_LEN;
    let mut status_len = 0usize;
    while status_len < status_count {
        let chunk_end = offset.checked_add(2).ok_or(VoiceRtpError::Unmarshal)?;
        if chunk_end > packet.len() {
            return Err(VoiceRtpError::Unmarshal);
        }
        let chunk = read_u16(packet, offset);
        offset = chunk_end;
        push_transport_cc_chunk_symbols(chunk, symbols, &mut status_len, status_count)?;
    }
    assert_eq!(status_len, status_count);
    assert!(offset <= packet.len());
    Ok(offset)
}

fn parse_transport_cc_statuses(
    packet: &[u8],
    symbols: &[u8; RTCP_TRANSPORT_CC_STATUS_MAX],
    statuses: &mut [TransportCcPacketStatus; RTCP_TRANSPORT_CC_STATUS_MAX],
    status_count: usize,
    base_sequence: u16,
    mut offset: usize,
) -> Result<usize, VoiceRtpError> {
    assert!(status_count <= symbols.len());
    assert!(offset <= packet.len());
    for index in 0..status_count {
        let symbol = symbols[index];
        let sequence_offset = u16::try_from(index).expect("bounded transport-cc index fits u16");
        let sequence = base_sequence.wrapping_add(sequence_offset);
        let mut status = TransportCcPacketStatus {
            sequence,
            received: false,
            delta_us: 0,
        };
        match symbol {
            TRANSPORT_CC_SYMBOL_NOT_RECEIVED => {}
            TRANSPORT_CC_SYMBOL_SMALL_DELTA => {
                if offset >= packet.len() {
                    return Err(VoiceRtpError::Unmarshal);
                }
                status.received = true;
                status.delta_us = i32::from(packet[offset]) * 250;
                offset += 1;
            }
            TRANSPORT_CC_SYMBOL_LARGE_DELTA => {
                let delta_end = offset.checked_add(2).ok_or(VoiceRtpError::Unmarshal)?;
                if delta_end > packet.len() {
                    return Err(VoiceRtpError::Unmarshal);
                }
                status.received = true;
                status.delta_us =
                    i32::from(i16::from_be_bytes([packet[offset], packet[offset + 1]])) * 250;
                offset = delta_end;
            }
            TRANSPORT_CC_SYMBOL_RESERVED => return Err(VoiceRtpError::Unmarshal),
            _ => unreachable!("transport-cc symbols are two bits"),
        }
        statuses[index] = status;
    }
    assert!(offset <= packet.len());
    assert_eq!(statuses[..status_count].len(), status_count);
    Ok(offset)
}

fn push_transport_cc_chunk_symbols(
    chunk: u16,
    symbols: &mut [u8; RTCP_TRANSPORT_CC_STATUS_MAX],
    status_len: &mut usize,
    status_count: usize,
) -> Result<(), VoiceRtpError> {
    if *status_len > status_count {
        return Err(VoiceRtpError::Unmarshal);
    }
    let remaining = status_count - *status_len;
    if remaining == 0 {
        return Ok(());
    }
    if chunk & TRANSPORT_CC_STATUS_VECTOR_PREFIX == 0 {
        let symbol = u8::try_from((chunk >> 13) & 0x03).expect("two-bit symbol fits u8");
        let run_len = usize::from(chunk & TRANSPORT_CC_RUN_LENGTH_MASK);
        if symbol == TRANSPORT_CC_SYMBOL_RESERVED {
            return Err(VoiceRtpError::Unmarshal);
        }
        if run_len == 0 {
            return Err(VoiceRtpError::Unmarshal);
        }
        if run_len > remaining {
            return Err(VoiceRtpError::Unmarshal);
        }
        let run_end = status_len
            .checked_add(run_len)
            .expect("bounded transport-cc run end fits usize");
        for slot in &mut symbols[*status_len..run_end] {
            *slot = symbol;
        }
        *status_len = run_end;
        return Ok(());
    }
    if chunk & TRANSPORT_CC_TWO_BIT_VECTOR_FLAG == 0 {
        let count = TRANSPORT_CC_ONE_BIT_VECTOR_STATUS_MAX.min(remaining);
        for index in 0..count {
            let bit = (chunk >> (13 - index)) & 0x01;
            symbols[*status_len + index] = u8::try_from(bit).expect("one-bit symbol fits u8");
        }
        *status_len += count;
        return Ok(());
    }
    let count = TRANSPORT_CC_TWO_BIT_VECTOR_STATUS_MAX.min(remaining);
    for index in 0..count {
        let shift = 12 - index * 2;
        let symbol = u8::try_from((chunk >> shift) & 0x03).expect("two-bit symbol fits u8");
        if symbol == TRANSPORT_CC_SYMBOL_RESERVED {
            return Err(VoiceRtpError::Unmarshal);
        }
        symbols[*status_len + index] = symbol;
    }
    *status_len += count;
    Ok(())
}

fn encode_transport_cc_status_chunks(out: &mut BytesMut, symbols: &[u8]) {
    assert!(!symbols.is_empty());
    assert!(symbols.len() <= RTCP_TRANSPORT_CC_STATUS_MAX);
    let mut index = 0usize;
    while index < symbols.len() {
        let remaining = &symbols[index..];
        let run_len = transport_cc_run_length(remaining);
        let one_bit_vector_len = transport_cc_one_bit_vector_len(remaining);
        let two_bit_vector_len = remaining.len().min(TRANSPORT_CC_TWO_BIT_VECTOR_STATUS_MAX);
        if let (true, true) = (
            one_bit_vector_len > run_len,
            one_bit_vector_len >= two_bit_vector_len,
        ) {
            out.put_u16(encode_transport_cc_one_bit_vector(
                &remaining[..one_bit_vector_len],
            ));
            index += one_bit_vector_len;
            continue;
        }
        if two_bit_vector_len > run_len {
            out.put_u16(encode_transport_cc_two_bit_vector(
                &remaining[..two_bit_vector_len],
            ));
            index += two_bit_vector_len;
            continue;
        }
        out.put_u16(encode_transport_cc_run_length(remaining[0], run_len));
        index += run_len;
    }
    assert_eq!(index, symbols.len());
}

fn transport_cc_run_length(symbols: &[u8]) -> usize {
    assert!(!symbols.is_empty());
    let symbol = symbols[0];
    let mut run_len = 1usize;
    while run_len < symbols.len() {
        if run_len >= TRANSPORT_CC_RUN_LENGTH_MAX {
            break;
        }
        if symbols[run_len] != symbol {
            break;
        }
        run_len += 1;
    }
    run_len
}

fn transport_cc_one_bit_vector_len(symbols: &[u8]) -> usize {
    assert!(!symbols.is_empty());
    let vector_len = symbols.len().min(TRANSPORT_CC_ONE_BIT_VECTOR_STATUS_MAX);
    if symbols[..vector_len]
        .iter()
        .any(|symbol| *symbol > TRANSPORT_CC_SYMBOL_SMALL_DELTA)
    {
        return 0;
    }
    vector_len
}

fn encode_transport_cc_run_length(symbol: u8, run_len: usize) -> u16 {
    assert!(symbol < TRANSPORT_CC_SYMBOL_RESERVED);
    assert!(run_len > 0);
    assert!(run_len <= TRANSPORT_CC_RUN_LENGTH_MAX);
    let encoded_run = u16::try_from(run_len).expect("bounded transport-cc run length fits u16");
    (u16::from(symbol) << 13) | encoded_run
}

fn encode_transport_cc_one_bit_vector(symbols: &[u8]) -> u16 {
    assert!(!symbols.is_empty());
    assert!(symbols.len() <= TRANSPORT_CC_ONE_BIT_VECTOR_STATUS_MAX);
    let mut chunk = TRANSPORT_CC_STATUS_VECTOR_PREFIX;
    for (index, symbol) in symbols.iter().enumerate() {
        assert!(*symbol <= TRANSPORT_CC_SYMBOL_SMALL_DELTA);
        chunk |= u16::from(*symbol) << (13 - index);
    }
    chunk
}

fn encode_transport_cc_two_bit_vector(symbols: &[u8]) -> u16 {
    assert!(!symbols.is_empty());
    assert!(symbols.len() <= TRANSPORT_CC_TWO_BIT_VECTOR_STATUS_MAX);
    let mut chunk = TRANSPORT_CC_TWO_BIT_VECTOR_PREFIX;
    for (index, symbol) in symbols.iter().enumerate() {
        assert!(*symbol < TRANSPORT_CC_SYMBOL_RESERVED);
        let shift = 12 - index * 2;
        chunk |= u16::from(*symbol) << shift;
    }
    chunk
}

fn transport_cc_delta_symbol(delta_units: i16) -> u8 {
    if delta_units < 0 {
        return TRANSPORT_CC_SYMBOL_LARGE_DELTA;
    }
    if delta_units > i16::from(u8::MAX) {
        return TRANSPORT_CC_SYMBOL_LARGE_DELTA;
    }
    TRANSPORT_CC_SYMBOL_SMALL_DELTA
}

fn transport_cc_delta_units(delta_us: i32) -> Result<i16, VoiceRtpError> {
    if delta_us % 250 != 0 {
        return Err(VoiceRtpError::Marshal);
    }
    let units = delta_us / 250;
    if units < i32::from(i16::MIN) {
        return Err(VoiceRtpError::Marshal);
    }
    if units > i32::from(i16::MAX) {
        return Err(VoiceRtpError::Marshal);
    }
    i16::try_from(units).map_err(|_| VoiceRtpError::Marshal)
}

fn read_u16(packet: &[u8], offset: usize) -> u16 {
    u16::from_be_bytes([packet[offset], packet[offset + 1]])
}

fn read_u24(packet: &[u8], offset: usize) -> u32 {
    u32::from_be_bytes([0, packet[offset], packet[offset + 1], packet[offset + 2]])
}

fn read_u32(packet: &[u8], offset: usize) -> u32 {
    u32::from_be_bytes([
        packet[offset],
        packet[offset + 1],
        packet[offset + 2],
        packet[offset + 3],
    ])
}
