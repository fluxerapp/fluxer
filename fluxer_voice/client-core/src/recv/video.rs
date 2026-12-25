// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, VecDeque};
use std::time::Duration;

use bytes::Bytes;
use fluxer_voice_protocol::media_contract::{
    RTP_AV1_DEPENDENCY_DESCRIPTOR_EXTENSION_ID, VOICE_KEYFRAME_STREAM_PACKETS_MAX,
    VOICE_VIDEO_CODECS, VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX,
};
use fluxer_voice_protocol::rtp::RtpFrame;
use fluxer_voice_protocol::video_rtp::av1_dependency_descriptor::AV1_DD_TEMPLATE_ID_KEY;
use fluxer_voice_protocol::video_rtp::av1_dependency_reader::{
    AV1_DD_FRAME_FDIFFS_MAX, Av1DependencyStructure, read_av1_dependency_descriptor,
};
use fluxer_voice_protocol::video_rtp::codec::{VideoRtpCodec, VideoRtpDepacketizer};
use fluxer_voice_protocol::video_rtp::depacketizer_payload_arena::DepacketizerPayloadLane;

use super::budget::{DecodeSample, DecodeTiming};
use super::timing::RenderTiming;
use crate::clock::{Micros, deadline_after};
use crate::session::{ReceiveReport, RemoteVideoGrant};
use crate::transport::KEYFRAME_STREAMS_CONCURRENT_MAX;

pub const VIDEO_ASSEMBLER_FRAMES_MAX: usize = 64;

pub const VIDEO_ASSEMBLER_PACKETS_MAX: usize = VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX;

pub const VIDEO_FRAME_RATE_MAX: u32 = crate::send::SCREEN_FRAMERATE_MAX;

pub const VIDEO_REORDER_FRAMES_MAX: usize = 128;

pub const VIDEO_REORDER_BYTES_MAX: usize = 8 * 1024 * 1024;

pub const KEYFRAME_REQUEST_INTERVAL: Duration = Duration::from_millis(500);

pub const VIDEO_UNREPAIRED_WAIT_MIN: Duration = Duration::from_millis(200);

pub const VIDEO_UNREPAIRED_ROUND_TRIPS: u32 = 4;

const RTP_TIMESTAMP_HALF_RANGE: u32 = 0x8000_0000;

const _: () = assert!(VOICE_KEYFRAME_STREAM_PACKETS_MAX <= VIDEO_ASSEMBLER_PACKETS_MAX);
const _: () = assert!(
    VIDEO_REORDER_FRAMES_MAX as u128 * 1_000
        >= super::timing::RECOVERY_DELAY_MAX.as_millis() * VIDEO_FRAME_RATE_MAX as u128
);

pub(crate) fn codec_for_payload_type(payload_type: u8) -> Option<VideoRtpCodec> {
    let reference = VOICE_VIDEO_CODECS
        .iter()
        .find(|codec| codec.payload_type == payload_type)?;
    VideoRtpCodec::from_internal_name(reference.internal_name)
}

pub(crate) fn media_payload_type_for_rtx(rtx_payload_type: u8) -> Option<u8> {
    VOICE_VIDEO_CODECS
        .iter()
        .find(|codec| codec.rtx_payload_type == rtx_payload_type)
        .map(|codec| codec.payload_type)
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct VideoPacket {
    pub(crate) sequence: u16,
    pub(crate) timestamp: u32,
    pub(crate) marker: bool,
    pub(crate) keyframe: bool,
    pub(crate) retransmitted: bool,
    pub(crate) dependency: Dependency,
    pub(crate) payload: Bytes,
}

const TEMPORAL_ID_INTACT: u8 = u8::MAX;
const AV1_DECODED_FRAMES: usize = 64;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub(crate) enum Dependency {
    #[default]
    Chain,
    Layered {
        temporal_id: u8,
        sync: bool,
        switch_up: bool,
        tl0_pic_idx: u8,
    },
    Reference(bool),
    Explicit(Av1References),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct Av1References {
    number: u16,
    temporal_id: u8,
    len: u8,
    diffs: [u16; AV1_DD_FRAME_FDIFFS_MAX],
}

impl Dependency {
    fn merge(self, other: Self) -> Self {
        match (self, other) {
            (Self::Reference(first), Self::Reference(second)) => Self::Reference(first || second),
            (Self::Chain, other) => other,
            (kept, _) => kept,
        }
    }

    fn breaks_chain(self) -> bool {
        match self {
            Self::Chain | Self::Reference(_) => true,
            Self::Layered { temporal_id, .. } => temporal_id == 0,
            Self::Explicit(references) => references.temporal_id == 0,
        }
    }
}

fn vp8_dependency(payload: &[u8]) -> Dependency {
    let Some(&descriptor) = payload.first() else {
        return Dependency::Chain;
    };
    if descriptor & VP8_DESCRIPTOR_EXTENDED == 0 {
        return Dependency::Chain;
    }
    let Some(&extension) = payload.get(1) else {
        return Dependency::Chain;
    };
    let mut offset = 2;
    if extension & VP8_EXTENSION_PICTURE_ID != 0 {
        let Some(&picture_id) = payload.get(offset) else {
            return Dependency::Chain;
        };
        offset += if picture_id & VP8_PICTURE_ID_LONG != 0 {
            2
        } else {
            1
        };
    }
    if extension & VP8_EXTENSION_TL0PICIDX == 0 || extension & VP8_EXTENSION_TID == 0 {
        return Dependency::Chain;
    }
    let (Some(&tl0_pic_idx), Some(&layer)) = (payload.get(offset), payload.get(offset + 1)) else {
        return Dependency::Chain;
    };
    Dependency::Layered {
        temporal_id: layer >> 6,
        sync: layer & VP8_LAYER_SYNC != 0,
        switch_up: false,
        tl0_pic_idx,
    }
}

fn vp9_dependency(payload: &[u8]) -> Dependency {
    let Some(&descriptor) = payload.first() else {
        return Dependency::Chain;
    };
    if descriptor & VP9_DESCRIPTOR_LAYER_INDICES == 0 || descriptor & VP9_DESCRIPTOR_FLEXIBLE != 0 {
        return Dependency::Chain;
    }
    let mut offset = 1;
    if descriptor & VP9_DESCRIPTOR_PICTURE_ID != 0 {
        let Some(&picture_id) = payload.get(offset) else {
            return Dependency::Chain;
        };
        offset += if picture_id & VP9_PICTURE_ID_LONG != 0 {
            2
        } else {
            1
        };
    }
    let (Some(&layer), Some(&tl0_pic_idx)) = (payload.get(offset), payload.get(offset + 1)) else {
        return Dependency::Chain;
    };
    if (layer >> 1) & VP9_LAYER_SPATIAL_ID_MASK != 0 {
        return Dependency::Chain;
    }
    Dependency::Layered {
        temporal_id: layer >> 5,
        sync: false,
        switch_up: layer & VP9_LAYER_SWITCHING_UP_POINT != 0,
        tl0_pic_idx,
    }
}

fn h264_dependency(payload: &[u8]) -> Dependency {
    payload.first().map_or(Dependency::Chain, |header| {
        Dependency::Reference(header & H264_NAL_REF_IDC_MASK != 0)
    })
}

const H264_NAL_TYPE_MASK: u8 = 0x1F;
const H264_NAL_TYPE_IDR: u8 = 5;
const H264_NAL_TYPE_STAP_A: u8 = 24;
const H264_NAL_TYPE_FU_A: u8 = 28;
const H265_NAL_TYPE_IRAP: std::ops::RangeInclusive<u8> = 16..=21;
const H265_NAL_TYPE_AP: u8 = 48;
const H265_NAL_TYPE_FU: u8 = 49;
const VP8_DESCRIPTOR_EXTENDED: u8 = 0x80;
const VP8_DESCRIPTOR_START: u8 = 0x10;
const VP8_DESCRIPTOR_PARTITION_MASK: u8 = 0x07;
const VP8_EXTENSION_PICTURE_ID: u8 = 0x80;
const VP8_EXTENSION_TL0PICIDX: u8 = 0x40;
const VP8_EXTENSION_TID_OR_KEYIDX: u8 = 0x30;
const VP8_PICTURE_ID_LONG: u8 = 0x80;
const VP8_FRAME_TAG_INTER: u8 = 0x01;
const VP8_EXTENSION_TID: u8 = 0x20;
const VP8_LAYER_SYNC: u8 = 0x20;
const H264_NAL_REF_IDC_MASK: u8 = 0x60;
const VP9_DESCRIPTOR_FLEXIBLE: u8 = 0x10;
const AV1_DD_TEMPLATE_ID_MASK: u8 = 0x3F;
const VP9_DESCRIPTOR_PICTURE_ID: u8 = 0x80;
const VP9_DESCRIPTOR_INTER_PICTURE_PREDICTED: u8 = 0x40;
const VP9_DESCRIPTOR_LAYER_INDICES: u8 = 0x20;
const VP9_PICTURE_ID_LONG: u8 = 0x80;
const VP9_LAYER_SPATIAL_ID_MASK: u8 = 0x07;
const VP9_LAYER_SWITCHING_UP_POINT: u8 = 0x10;

pub(crate) fn packet_marks_keyframe(codec: VideoRtpCodec, frame: &RtpFrame) -> bool {
    let payload = frame.payload.as_ref();
    match codec {
        VideoRtpCodec::Av1 => frame
            .header_extension
            .and_then(|set| set.extension_by_id(RTP_AV1_DEPENDENCY_DESCRIPTOR_EXTENSION_ID))
            .and_then(|descriptor| descriptor.value_slice().first().copied())
            .is_some_and(|byte| byte & AV1_DD_TEMPLATE_ID_MASK == AV1_DD_TEMPLATE_ID_KEY),
        VideoRtpCodec::H264 => h264_marks_keyframe(payload),
        VideoRtpCodec::H265 => h265_marks_keyframe(payload),
        VideoRtpCodec::Vp8 => vp8_marks_keyframe(payload),
        VideoRtpCodec::Vp9 => vp9_marks_keyframe(payload),
    }
}

fn h264_marks_keyframe(payload: &[u8]) -> bool {
    let Some(&header) = payload.first() else {
        return false;
    };
    match header & H264_NAL_TYPE_MASK {
        H264_NAL_TYPE_IDR => true,
        H264_NAL_TYPE_FU_A => payload
            .get(1)
            .is_some_and(|fu| fu & H264_NAL_TYPE_MASK == H264_NAL_TYPE_IDR),
        H264_NAL_TYPE_STAP_A => aggregated_nal_headers(&payload[1..])
            .any(|nal| nal[0] & H264_NAL_TYPE_MASK == H264_NAL_TYPE_IDR),
        _ => false,
    }
}

fn h265_marks_keyframe(payload: &[u8]) -> bool {
    let Some(&header) = payload.first() else {
        return false;
    };
    match (header >> 1) & 0x3F {
        H265_NAL_TYPE_AP => aggregated_nal_headers(payload.get(2..).unwrap_or_default())
            .any(|nal| H265_NAL_TYPE_IRAP.contains(&((nal[0] >> 1) & 0x3F))),
        H265_NAL_TYPE_FU => payload
            .get(2)
            .is_some_and(|fu| H265_NAL_TYPE_IRAP.contains(&(fu & 0x3F))),
        nal_type => H265_NAL_TYPE_IRAP.contains(&nal_type),
    }
}

fn aggregated_nal_headers(mut units: &[u8]) -> impl Iterator<Item = &[u8]> {
    std::iter::from_fn(move || {
        let [high, low, rest @ ..] = units else {
            return None;
        };
        let len = usize::from(u16::from_be_bytes([*high, *low]));
        if len == 0 || len > rest.len() {
            return None;
        }
        let (unit, tail) = rest.split_at(len);
        units = tail;
        Some(unit)
    })
    .take(VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX)
}

fn vp9_marks_keyframe(payload: &[u8]) -> bool {
    let Some(&descriptor) = payload.first() else {
        return false;
    };
    if descriptor & VP9_DESCRIPTOR_INTER_PICTURE_PREDICTED != 0 {
        return false;
    }
    if descriptor & VP9_DESCRIPTOR_LAYER_INDICES == 0 {
        return true;
    }
    let mut offset = 1;
    if descriptor & VP9_DESCRIPTOR_PICTURE_ID != 0 {
        let Some(&picture_id) = payload.get(offset) else {
            return false;
        };
        offset += if picture_id & VP9_PICTURE_ID_LONG != 0 {
            2
        } else {
            1
        };
    }
    payload
        .get(offset)
        .is_some_and(|layer| (layer >> 1) & VP9_LAYER_SPATIAL_ID_MASK == 0)
}

fn vp8_marks_keyframe(payload: &[u8]) -> bool {
    let Some(&descriptor) = payload.first() else {
        return false;
    };
    if descriptor & VP8_DESCRIPTOR_START == 0 || descriptor & VP8_DESCRIPTOR_PARTITION_MASK != 0 {
        return false;
    }
    let mut offset = 1;
    if descriptor & VP8_DESCRIPTOR_EXTENDED != 0 {
        let Some(&extension) = payload.get(offset) else {
            return false;
        };
        offset += 1;
        if extension & VP8_EXTENSION_PICTURE_ID != 0 {
            let Some(&picture_id) = payload.get(offset) else {
                return false;
            };
            offset += if picture_id & VP8_PICTURE_ID_LONG != 0 {
                2
            } else {
                1
            };
        }
        if extension & VP8_EXTENSION_TL0PICIDX != 0 {
            offset += 1;
        }
        if extension & VP8_EXTENSION_TID_OR_KEYIDX != 0 {
            offset += 1;
        }
    }
    payload
        .get(offset)
        .is_some_and(|tag| tag & VP8_FRAME_TAG_INTER == 0)
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct AssembledFrame {
    pub(crate) timestamp: u32,
    pub(crate) keyframe: bool,
    pub(crate) first_sequence: u16,
    pub(crate) last_sequence: u16,
    pub(crate) dependency: Dependency,
    pub(crate) repaired: bool,
    pub(crate) data: Bytes,
}

const FRAME_BOUNDARIES_MAX: usize = VIDEO_ASSEMBLER_FRAMES_MAX + VIDEO_REORDER_FRAMES_MAX;
const BOUNDARY_WORDS: usize = (u16::MAX as usize + 1) / 64;

struct BoundarySet {
    order: VecDeque<u16>,
    bits: Box<[u64; BOUNDARY_WORDS]>,
}

impl Default for BoundarySet {
    fn default() -> Self {
        Self {
            order: VecDeque::with_capacity(FRAME_BOUNDARIES_MAX),
            bits: Box::new([0; BOUNDARY_WORDS]),
        }
    }
}

impl BoundarySet {
    fn word_and_bit(sequence: u16) -> (usize, u64) {
        (usize::from(sequence >> 6), 1u64 << (sequence & 63))
    }

    fn contains(&self, sequence: u16) -> bool {
        let (word, bit) = Self::word_and_bit(sequence);
        self.bits[word] & bit != 0
    }

    fn insert(&mut self, sequence: u16) {
        if self.contains(sequence) {
            return;
        }
        if self.order.len() == FRAME_BOUNDARIES_MAX
            && let Some(oldest) = self.order.pop_front()
        {
            let (word, bit) = Self::word_and_bit(oldest);
            self.bits[word] &= !bit;
        }
        self.order.push_back(sequence);
        let (word, bit) = Self::word_and_bit(sequence);
        self.bits[word] |= bit;
        assert!(self.order.len() <= FRAME_BOUNDARIES_MAX);
    }

    fn clear(&mut self) {
        for sequence in self.order.drain(..) {
            let (word, bit) = Self::word_and_bit(sequence);
            self.bits[word] &= !bit;
        }
    }
}

struct PendingFrame {
    timestamp: u32,
    packets: BTreeMap<u16, VideoPacket>,
    end_sequence: Option<u16>,
    span: u16,
    dependency: Dependency,
}

impl PendingFrame {
    fn first_sequence(&self) -> Option<u16> {
        self.end_sequence.map(|end| end.wrapping_sub(self.span))
    }

    fn contiguous(&self) -> bool {
        self.end_sequence.is_some() && usize::from(self.span) + 1 == self.packets.len()
    }

    fn recompute_span(&mut self) {
        let Some(end) = self.end_sequence else {
            return;
        };
        self.span = self
            .packets
            .keys()
            .map(|sequence| end.wrapping_sub(*sequence))
            .max()
            .unwrap_or(0);
    }

    fn ordered(self) -> Vec<VideoPacket> {
        let end = self
            .end_sequence
            .expect("a complete frame has an end sequence");
        let mut ordered: Vec<VideoPacket> = self.packets.into_values().collect();
        ordered.sort_by_key(|packet| std::cmp::Reverse(end.wrapping_sub(packet.sequence)));
        ordered
    }
}

#[derive(Default)]
pub(crate) struct FrameAssembler {
    frames: VecDeque<PendingFrame>,
    boundaries: BoundarySet,
    packets: usize,
}

impl FrameAssembler {
    pub(crate) fn insert(&mut self, packet: VideoPacket) -> Vec<Vec<VideoPacket>> {
        let index = match self
            .frames
            .iter()
            .position(|frame| frame.timestamp == packet.timestamp)
        {
            Some(index) => index,
            None => {
                self.frames.push_back(PendingFrame {
                    timestamp: packet.timestamp,
                    packets: BTreeMap::new(),
                    end_sequence: None,
                    span: 0,
                    dependency: Dependency::Chain,
                });
                self.evict_overflow(1);
                self.frames.len() - 1
            }
        };
        let frame = &mut self.frames[index];
        if !frame.packets.contains_key(&packet.sequence) {
            if frame.packets.len() >= VOICE_KEYFRAME_STREAM_PACKETS_MAX {
                self.remove(index);
                return Vec::new();
            }
            self.packets += 1;
        }
        let sequence = packet.sequence;
        let marker = packet.marker;
        frame.dependency = frame.dependency.merge(packet.dependency);
        frame.packets.insert(sequence, packet);
        if marker {
            frame.end_sequence = Some(sequence);
            frame.recompute_span();
        } else if let Some(end) = frame.end_sequence {
            frame.span = frame.span.max(end.wrapping_sub(sequence));
        }
        if marker {
            self.note_boundary(sequence);
        }
        let completed = self.take_complete();
        self.evict_overflow(0);
        assert!(self.frames.len() <= VIDEO_ASSEMBLER_FRAMES_MAX);
        assert!(self.packets <= VIDEO_ASSEMBLER_PACKETS_MAX);
        completed
    }

    pub(crate) fn note_boundary(&mut self, end_sequence: u16) {
        self.boundaries.insert(end_sequence);
    }

    pub(crate) fn take_complete(&mut self) -> Vec<Vec<VideoPacket>> {
        let mut completed = Vec::new();
        let mut index = 0;
        while index < self.frames.len() {
            let frame = &self.frames[index];
            if frame.contiguous()
                && frame
                    .first_sequence()
                    .is_some_and(|first| self.boundaries.contains(first.wrapping_sub(1)))
            {
                completed.push(self.remove(index).ordered());
                continue;
            }
            index += 1;
        }
        completed
    }

    pub(crate) fn buffered_packets(&self) -> usize {
        self.packets
    }

    fn frame_holding(&self, sequence: u16) -> Option<(u16, Dependency)> {
        self.frames
            .iter()
            .find(|frame| frame.packets.contains_key(&sequence))
            .and_then(|frame| Some((frame.end_sequence?, frame.dependency)))
    }

    fn discard_through(&mut self, timestamp: u32) {
        while let Some(index) = self
            .frames
            .iter()
            .position(|frame| !timestamp_after(frame.timestamp, timestamp))
        {
            self.remove(index);
        }
    }

    pub(crate) fn clear(&mut self) {
        self.frames.clear();
        self.boundaries.clear();
        self.packets = 0;
    }

    fn remove(&mut self, index: usize) -> PendingFrame {
        let frame = self
            .frames
            .remove(index)
            .expect("assembler frame index is in range");
        self.packets -= frame.packets.len();
        frame
    }

    fn evict_overflow(&mut self, keep_last: usize) {
        while self.frames.len() > keep_last
            && (self.frames.len() > VIDEO_ASSEMBLER_FRAMES_MAX
                || self.packets > VIDEO_ASSEMBLER_PACKETS_MAX)
        {
            self.remove(0);
        }
    }
}

struct Buffered {
    frame: AssembledFrame,
    extended_timestamp: i64,
    arrival: Micros,
}

#[derive(Default)]
pub(crate) struct ReorderBuffer {
    entries: VecDeque<Buffered>,
    bytes: usize,
    last_timestamp: Option<u32>,
    extended_timestamp: i64,
}

impl ReorderBuffer {
    pub(crate) fn push(
        &mut self,
        frame: AssembledFrame,
        arrival: Micros,
        dropped: &mut u64,
    ) -> Option<i64> {
        let extended_timestamp = match self.last_timestamp {
            Some(last) => self.extended_timestamp + signed_timestamp_delta(frame.timestamp, last),
            None => i64::from(frame.timestamp),
        };
        if frame.keyframe && self.is_full() {
            let before = self.entries.len();
            self.entries
                .retain(|entry| entry.extended_timestamp > extended_timestamp);
            self.bytes = self
                .entries
                .iter()
                .map(|entry| entry.frame.data.len())
                .sum();
            while self.is_full() {
                let newest = self
                    .entries
                    .pop_back()
                    .expect("a full buffer contains frames");
                self.bytes -= newest.frame.data.len();
            }
            *dropped += (before - self.entries.len()) as u64;
        }
        if self.is_full() {
            return None;
        }
        let index = self
            .entries
            .iter()
            .position(|entry| entry.extended_timestamp > extended_timestamp)
            .unwrap_or(self.entries.len());
        self.last_timestamp = Some(frame.timestamp);
        self.extended_timestamp = extended_timestamp;
        self.bytes += frame.data.len();
        self.entries.insert(
            index,
            Buffered {
                frame,
                extended_timestamp,
                arrival,
            },
        );
        assert!(self.entries.len() <= VIDEO_REORDER_FRAMES_MAX);
        Some(extended_timestamp)
    }

    fn front(&self) -> Option<&Buffered> {
        self.entries.front()
    }

    fn pop_front(&mut self) -> Option<Buffered> {
        let entry = self.entries.pop_front()?;
        self.bytes -= entry.frame.data.len();
        Some(entry)
    }

    fn is_full(&self) -> bool {
        self.entries.len() >= VIDEO_REORDER_FRAMES_MAX || self.bytes >= VIDEO_REORDER_BYTES_MAX
    }

    fn crowded(&self) -> bool {
        self.entries.len() * 4 >= VIDEO_REORDER_FRAMES_MAX * 3
            || self.bytes * 4 >= VIDEO_REORDER_BYTES_MAX * 3
    }

    pub(crate) fn len(&self) -> usize {
        self.entries.len()
    }

    pub(crate) fn reset(&mut self) {
        self.entries.clear();
        self.bytes = 0;
        self.last_timestamp = None;
        self.extended_timestamp = 0;
    }
}

fn unrepaired_wait(rtt: Option<Duration>) -> Duration {
    rtt.unwrap_or(super::nack::NACK_ROUND_TRIP_TIME)
        .saturating_mul(VIDEO_UNREPAIRED_ROUND_TRIPS)
        .max(VIDEO_UNREPAIRED_WAIT_MIN)
        .min(fluxer_voice_protocol::rtp::retransmit_history(rtt))
}

fn signed_timestamp_delta(next: u32, previous: u32) -> i64 {
    let forward = next.wrapping_sub(previous);
    if forward < RTP_TIMESTAMP_HALF_RANGE {
        i64::from(forward)
    } else {
        i64::from(forward) - (1i64 << 32)
    }
}

fn timestamp_after(timestamp: u32, other: u32) -> bool {
    signed_timestamp_delta(timestamp, other) > 0
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum GapOutcome {
    Passed,
    Wait,
    Lost,
}

pub(crate) fn given_up_gap_outcome(
    released_last_sequence: u16,
    given_up_through: u16,
    frames_buffered: bool,
    keyframe_incoming: bool,
) -> GapOutcome {
    let forward = given_up_through.wrapping_sub(released_last_sequence);
    if forward == 0 || forward >= 0x8000 {
        GapOutcome::Passed
    } else if frames_buffered || keyframe_incoming {
        GapOutcome::Wait
    } else {
        GapOutcome::Lost
    }
}

#[derive(Debug, Clone, Copy)]
struct Released {
    timestamp: u32,
    extended_timestamp: i64,
    last_sequence: u16,
    skipped: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Head {
    Release,
    Hold(Micros),
    Stale,
    BeforeKeyframe,
    Skip,
    Lost,
    WaitUntil(Micros),
    AwaitKeyframe,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct LayeredState {
    base: Option<u8>,
    intact: u8,
}

impl Default for LayeredState {
    fn default() -> Self {
        Self {
            base: None,
            intact: TEMPORAL_ID_INTACT,
        }
    }
}

#[derive(Debug, Clone, Copy)]
struct DecodedNumbers {
    numbers: [u64; AV1_DECODED_FRAMES],
    len: usize,
    next: usize,
    newest: Option<u64>,
}

impl Default for DecodedNumbers {
    fn default() -> Self {
        Self {
            numbers: [0; AV1_DECODED_FRAMES],
            len: 0,
            next: 0,
            newest: None,
        }
    }
}

impl DecodedNumbers {
    fn extend(&self, number: u16) -> Option<u64> {
        let newest = self.newest?;
        let forward = number.wrapping_sub(newest as u16);
        Some(if forward < 0x8000 {
            newest + u64::from(forward)
        } else {
            newest.checked_sub(u64::from(forward.wrapping_neg()))?
        })
    }

    fn contains(&self, extended: u64) -> bool {
        self.numbers[..self.len].contains(&extended)
    }

    fn insert(&mut self, number: u16) {
        let extended = self.extend(number).unwrap_or((1 << 16) + u64::from(number));
        self.numbers[self.next] = extended;
        self.next = (self.next + 1) % AV1_DECODED_FRAMES;
        self.len = (self.len + 1).min(AV1_DECODED_FRAMES);
        if self.newest.is_none_or(|newest| extended > newest) {
            self.newest = Some(extended);
        }
    }

    fn references_decoded(&self, references: &Av1References) -> bool {
        let Some(number) = self.extend(references.number) else {
            return false;
        };
        references.diffs[..usize::from(references.len)]
            .iter()
            .all(|diff| {
                number
                    .checked_sub(u64::from(*diff))
                    .is_some_and(|referenced| self.contains(referenced))
            })
    }
}

pub(crate) struct VideoStream {
    lane: DepacketizerPayloadLane,
    depacketizer: Option<VideoRtpDepacketizer>,
    assembler: FrameAssembler,
    reorder: ReorderBuffer,
    needs_keyframe: bool,
    keyframe_held: bool,
    keyframe_wanted: bool,
    released: Option<Released>,
    last_keyframe: Option<u16>,
    last_keyframe_request: Option<Micros>,
    incoming_keyframes: VecDeque<u32>,
    last_heard: Micros,
    repair_window: Duration,
    unrepaired_wait: Duration,
    unrepaired: Option<(u16, u16)>,
    given_up: Option<u16>,
    timing: RenderTiming,
    av1_structure: Option<Box<Av1DependencyStructure>>,
    layered: LayeredState,
    decoded: DecodedNumbers,
    skipped: u64,
}

impl VideoStream {
    pub(crate) fn new(lane: DepacketizerPayloadLane, now: Micros) -> Self {
        Self {
            lane,
            depacketizer: None,
            assembler: FrameAssembler::default(),
            reorder: ReorderBuffer::default(),
            needs_keyframe: true,
            keyframe_held: false,
            keyframe_wanted: false,
            released: None,
            last_keyframe: None,
            last_keyframe_request: None,
            incoming_keyframes: VecDeque::with_capacity(KEYFRAME_STREAMS_CONCURRENT_MAX),
            last_heard: now,
            repair_window: super::nack::repair_window(None),
            unrepaired_wait: unrepaired_wait(None),
            unrepaired: None,
            given_up: None,
            timing: RenderTiming::default(),
            av1_structure: None,
            layered: LayeredState::default(),
            decoded: DecodedNumbers::default(),
            skipped: 0,
        }
    }

    pub(crate) fn set_round_trip_time(&mut self, rtt: Option<Duration>) {
        self.repair_window = super::nack::repair_window(rtt);
        self.unrepaired_wait = unrepaired_wait(rtt);
    }

    pub(crate) fn set_unrepaired(&mut self, unrepaired: Option<(u16, u16)>) {
        self.unrepaired = unrepaired;
    }

    pub(crate) fn gap_given_up(&mut self, through: u16) {
        self.given_up = Some(through);
        self.settle_given_up();
    }

    fn settle_given_up(&mut self) {
        let Some(through) = self.given_up else {
            return;
        };
        let Some(released) = self.released.filter(|_| !self.needs_keyframe) else {
            self.given_up = None;
            return;
        };
        match given_up_gap_outcome(
            released.last_sequence,
            through,
            self.reorder.front().is_some(),
            self.keyframe_incoming(),
        ) {
            GapOutcome::Passed => self.given_up = None,
            GapOutcome::Wait => {}
            GapOutcome::Lost => {
                self.given_up = None;
                self.declare_loss();
            }
        }
    }

    pub(crate) fn take_skipped(&mut self) -> u64 {
        std::mem::take(&mut self.skipped)
    }

    pub(crate) fn accounted_through(&self) -> Option<u16> {
        self.released
            .filter(|_| !self.needs_keyframe)
            .map(|released| released.last_sequence)
    }

    pub(crate) fn describe(&mut self, codec: VideoRtpCodec, frame: &RtpFrame) -> Dependency {
        self.select_codec(codec);
        let payload = frame.payload.as_ref();
        match codec {
            VideoRtpCodec::Vp8 => vp8_dependency(payload),
            VideoRtpCodec::Vp9 => vp9_dependency(payload),
            VideoRtpCodec::H264 => h264_dependency(payload),
            VideoRtpCodec::H265 => Dependency::Chain,
            VideoRtpCodec::Av1 => self.av1_dependency(frame),
        }
    }

    fn av1_dependency(&mut self, frame: &RtpFrame) -> Dependency {
        let Some(value) = frame
            .header_extension
            .and_then(|set| set.extension_by_id(RTP_AV1_DEPENDENCY_DESCRIPTOR_EXTENSION_ID))
        else {
            return Dependency::Chain;
        };
        let Some((descriptor, attached)) =
            read_av1_dependency_descriptor(value.value_slice(), self.av1_structure.as_deref())
        else {
            return Dependency::Chain;
        };
        if let Some(structure) = attached {
            self.av1_structure = Some(Box::new(structure));
        }
        let diffs = descriptor.frame_diffs();
        let mut references = Av1References {
            number: descriptor.frame_number,
            temporal_id: descriptor.temporal_id,
            len: diffs.len() as u8,
            diffs: [0; AV1_DD_FRAME_FDIFFS_MAX],
        };
        references.diffs[..diffs.len()].copy_from_slice(diffs);
        Dependency::Explicit(references)
    }

    pub(crate) fn last_heard(&self) -> Micros {
        self.last_heard
    }

    pub(crate) fn codec(&self) -> Option<VideoRtpCodec> {
        self.depacketizer.as_ref().map(VideoRtpDepacketizer::codec)
    }

    pub(crate) fn buffered_packets(&self) -> usize {
        self.assembler.buffered_packets()
    }

    pub(crate) fn buffered_frames(&self) -> usize {
        self.reorder.len()
    }

    pub(crate) fn declare_loss(&mut self) {
        self.needs_keyframe = true;
        self.keyframe_wanted = !self.keyframe_held;
    }

    pub(crate) fn keyframe_unopened(&mut self, last_sequence: u16, keyed: bool) {
        if self.last_keyframe != Some(last_sequence) {
            return;
        }
        self.keyframe_held = !keyed;
        self.declare_loss();
    }

    pub(crate) fn keyframe_held(&self) -> bool {
        self.keyframe_held
    }

    pub(crate) fn release_held_keyframe(&mut self) {
        if !self.keyframe_held {
            return;
        }
        self.keyframe_held = false;
        if self.needs_keyframe {
            self.keyframe_wanted = true;
            self.last_keyframe_request = None;
        }
    }

    pub(crate) fn keyframe_request_refused(&mut self) {
        self.keyframe_wanted = !self.keyframe_held && self.needs_keyframe;
    }

    pub(crate) fn keyframe_stream_opened(&mut self, group_id: u32) {
        if self.incoming_keyframes.contains(&group_id) {
            return;
        }
        if self.incoming_keyframes.len() == KEYFRAME_STREAMS_CONCURRENT_MAX {
            self.incoming_keyframes.pop_front();
        }
        self.incoming_keyframes.push_back(group_id);
        assert!(self.incoming_keyframes.len() <= KEYFRAME_STREAMS_CONCURRENT_MAX);
    }

    pub(crate) fn keyframe_stream_ended(&mut self, group_id: u32, arrived: bool) {
        if !self.forget_incoming(group_id) || arrived {
            return;
        }
        if self.keyframe_after_released(group_id) {
            self.declare_loss();
        }
        self.settle_given_up();
    }

    pub(crate) fn keyframe_stream_retired(&mut self, group_id: u32) {
        if !self.forget_incoming(group_id) {
            return;
        }
        if self.keyframe_after_released(group_id) {
            self.keyframe_wanted = !self.keyframe_held;
        }
        self.settle_given_up();
    }

    fn forget_incoming(&mut self, group_id: u32) -> bool {
        let Some(index) = self
            .incoming_keyframes
            .iter()
            .position(|&incoming| incoming == group_id)
        else {
            return false;
        };
        self.incoming_keyframes.remove(index);
        true
    }

    fn keyframe_after_released(&self, group_id: u32) -> bool {
        self.released
            .is_none_or(|released| timestamp_after(group_id, released.timestamp))
    }

    pub(crate) fn incoming_keyframe(&self) -> Option<u32> {
        self.incoming_keyframes
            .iter()
            .rev()
            .copied()
            .find(|&group_id| self.keyframe_after_released(group_id))
    }

    fn keyframe_incoming(&self) -> bool {
        self.incoming_keyframes
            .iter()
            .any(|&group_id| self.keyframe_after_released(group_id))
    }

    fn keyframe_incoming_for(&self, timestamp: u32) -> bool {
        self.incoming_keyframes.iter().any(|&group_id| {
            self.keyframe_after_released(group_id) && !timestamp_after(group_id, timestamp)
        })
    }

    pub(crate) fn take_keyframe_request(&mut self, now: Micros) -> bool {
        if !self.keyframe_wanted || self.keyframe_incoming() {
            return false;
        }
        if self
            .last_keyframe_request
            .is_some_and(|last| now < deadline_after(last, KEYFRAME_REQUEST_INTERVAL))
        {
            return false;
        }
        self.keyframe_wanted = false;
        self.last_keyframe_request = Some(now);
        true
    }

    fn select_codec(&mut self, codec: VideoRtpCodec) {
        if self.codec() == Some(codec) {
            return;
        }
        self.depacketizer = Some(VideoRtpDepacketizer::new(codec, self.lane.clone()));
        self.assembler.clear();
        self.reorder.reset();
        self.released = None;
        self.last_keyframe = None;
        self.needs_keyframe = true;
        self.av1_structure = None;
        self.layered = LayeredState::default();
        self.decoded = DecodedNumbers::default();
    }

    pub(crate) fn insert(
        &mut self,
        codec: VideoRtpCodec,
        packet: VideoPacket,
        now: Micros,
        dropped: &mut u64,
        out: &mut impl FnMut(AssembledFrame),
    ) {
        self.last_heard = self.last_heard.max(now);
        self.select_codec(codec);
        let completed = self.assembler.insert(packet);
        if completed.is_empty() {
            return;
        }
        self.drain(now, dropped, out);
        self.enqueue_completed(completed, now, dropped);
        self.drain(now, dropped, out);
    }

    pub(crate) fn insert_keyframe(
        &mut self,
        codec: VideoRtpCodec,
        packets: &[VideoPacket],
        now: Micros,
        dropped: &mut u64,
        out: &mut impl FnMut(AssembledFrame),
    ) -> bool {
        self.last_heard = self.last_heard.max(now);
        self.select_codec(codec);
        let Some(last) = packets.last() else {
            return false;
        };
        self.enqueue(packets, true, now, dropped);
        self.assembler.note_boundary(last.sequence);
        let completed = self.assembler.take_complete();
        self.enqueue_completed(completed, now, dropped);
        self.drain(now, dropped, out);
        self.last_keyframe == Some(last.sequence)
    }

    fn enqueue_completed(
        &mut self,
        completed: Vec<Vec<VideoPacket>>,
        now: Micros,
        dropped: &mut u64,
    ) {
        for packets in completed {
            let keyframe = packets.iter().any(|packet| packet.keyframe);
            self.enqueue(&packets, keyframe, now, dropped);
        }
    }

    fn enqueue(&mut self, packets: &[VideoPacket], keyframe: bool, now: Micros, dropped: &mut u64) {
        let Some(frame) = self.depacketize(packets, keyframe) else {
            *dropped += 1;
            self.declare_loss();
            return;
        };
        if !self.buffer(frame, now, dropped) {
            *dropped += 1;
            self.reorder.reset();
            self.released = None;
            self.declare_loss();
        }
    }

    fn buffer(&mut self, frame: AssembledFrame, now: Micros, dropped: &mut u64) -> bool {
        let (keyframe, repaired) = (frame.keyframe, frame.repaired);
        let Some(extended_timestamp) = self.reorder.push(frame, now, dropped) else {
            return false;
        };
        if !keyframe && !repaired {
            self.timing.record(now, extended_timestamp, false);
        }
        true
    }

    fn depacketize(&mut self, packets: &[VideoPacket], keyframe: bool) -> Option<AssembledFrame> {
        let first = packets.first()?;
        let last = packets.last()?;
        let depacketizer = self.depacketizer.as_mut()?;
        depacketizer.discard();
        let mut assembled = None;
        for (index, packet) in packets.iter().enumerate() {
            let marker = index + 1 == packets.len();
            match depacketizer.push(packet.sequence, marker, &packet.payload) {
                Ok(Some(frame)) if marker => assembled = Some(frame),
                Ok(None) if !marker => {}
                Ok(_) | Err(_) => {
                    depacketizer.discard();
                    return None;
                }
            }
        }
        let data = assembled?.copy_to_bytes();
        let dependency = packets.iter().fold(Dependency::Chain, |merged, packet| {
            merged.merge(packet.dependency)
        });
        Some(AssembledFrame {
            timestamp: first.timestamp,
            keyframe,
            first_sequence: first.sequence,
            last_sequence: last.sequence,
            dependency,
            repaired: packets.iter().any(|packet| packet.retransmitted),
            data,
        })
    }

    pub(crate) fn due(&self) -> Option<Micros> {
        let reorder = self.pending_head().and_then(|head| match head {
            Head::WaitUntil(at) | Head::Hold(at) => Some(at),
            Head::AwaitKeyframe => None,
            Head::Release | Head::Stale | Head::BeforeKeyframe | Head::Skip | Head::Lost => {
                Some(Micros::ZERO)
            }
        });
        let request = (self.keyframe_wanted && !self.keyframe_incoming()).then(|| {
            self.last_keyframe_request.map_or(Micros::ZERO, |last| {
                deadline_after(last, KEYFRAME_REQUEST_INTERVAL)
            })
        });
        reorder.into_iter().chain(request).min()
    }

    fn head(&self, now: Micros) -> Option<Head> {
        match self.pending_head()? {
            Head::WaitUntil(at) if now >= at => {
                let front = self.reorder.front().expect("a waiting head is buffered");
                let skippable = self
                    .released
                    .is_some_and(|released| self.later_decodable(released).is_some());
                Some(if skippable || !front.frame.dependency.breaks_chain() {
                    Head::Skip
                } else {
                    Head::Lost
                })
            }
            Head::Hold(at) if now >= at => Some(Head::Release),
            head => Some(head),
        }
    }

    fn frame_starting_at(&self, sequence: u16) -> Option<(u16, Dependency)> {
        self.reorder
            .entries
            .iter()
            .find(|entry| entry.frame.first_sequence == sequence)
            .map(|entry| (entry.frame.last_sequence, entry.frame.dependency))
            .or_else(|| self.assembler.frame_holding(sequence))
    }

    fn walk_gap(&self, after: u16, first: u16, mut visit: impl FnMut(Dependency)) -> bool {
        let span = first.wrapping_sub(after);
        let mut cursor = after;
        for _ in 0..=VIDEO_ASSEMBLER_FRAMES_MAX + VIDEO_REORDER_FRAMES_MAX {
            let next = cursor.wrapping_add(1);
            if next == first {
                return true;
            }
            let Some((end, dependency)) = self.frame_starting_at(next) else {
                return false;
            };
            if end.wrapping_sub(after) >= span {
                return false;
            }
            visit(dependency);
            cursor = end;
        }
        false
    }

    fn intact_across(&self, released: Released, frame: &AssembledFrame) -> u8 {
        let mut intact = self.layered.intact;
        let covered = self.walk_gap(released.last_sequence, frame.first_sequence, |dependency| {
            intact = intact.min(match dependency {
                Dependency::Layered { temporal_id, .. } => temporal_id.saturating_sub(1),
                _ => 0,
            });
        });
        if covered { intact } else { 0 }
    }

    fn decodable(&self, released: Released, frame: &AssembledFrame) -> bool {
        let contiguous = frame.first_sequence == released.last_sequence.wrapping_add(1);
        if contiguous && !released.skipped {
            return true;
        }
        match frame.dependency {
            Dependency::Chain => contiguous,
            Dependency::Reference(_) => contiguous || self.gap_holds_no_reference(released, frame),
            Dependency::Layered {
                temporal_id: 0,
                tl0_pic_idx,
                ..
            } => self.layered.base == Some(tl0_pic_idx.wrapping_sub(1)),
            Dependency::Layered {
                temporal_id,
                sync,
                tl0_pic_idx,
                ..
            } => {
                self.layered.base == Some(tl0_pic_idx)
                    && (sync || self.intact_across(released, frame) >= temporal_id)
            }
            Dependency::Explicit(references) => self.decoded.references_decoded(&references),
        }
    }

    fn gap_holds_no_reference(&self, released: Released, frame: &AssembledFrame) -> bool {
        let mut reference = false;
        let covered = self.walk_gap(released.last_sequence, frame.first_sequence, |dependency| {
            reference |= dependency != Dependency::Reference(false);
        });
        covered && !reference
    }

    fn later_decodable(&self, released: Released) -> Option<i64> {
        self.reorder
            .entries
            .iter()
            .skip(1)
            .find(|entry| {
                let direct = match entry.frame.dependency {
                    Dependency::Layered {
                        temporal_id, sync, ..
                    } => temporal_id == 0 || sync,
                    Dependency::Explicit(_) => true,
                    Dependency::Chain | Dependency::Reference(_) => false,
                };
                direct && !entry.frame.keyframe && self.decodable(released, &entry.frame)
            })
            .map(|entry| entry.extended_timestamp)
    }

    fn repair_deadline(&self, released: Released, entry: &Buffered) -> Micros {
        let first = released.last_sequence.wrapping_add(1);
        let span = entry.frame.first_sequence.wrapping_sub(first);
        let unrepaired = self.unrepaired.is_some_and(|(from, through)| {
            from.wrapping_sub(first) < span
                || first.wrapping_sub(from) <= through.wrapping_sub(from)
        });
        let wait = if unrepaired {
            self.unrepaired_wait
        } else {
            self.repair_window
        };
        deadline_after(entry.arrival, wait)
    }

    fn release(&self, entry: &Buffered) -> Head {
        if self.reorder.crowded() {
            return Head::Release;
        }
        self.timing
            .release_at(self.last_heard, entry.extended_timestamp)
            .map_or(Head::Release, Head::Hold)
    }

    fn pending_head(&self) -> Option<Head> {
        let entry = self.reorder.front()?;
        if self
            .released
            .is_some_and(|released| entry.extended_timestamp <= released.extended_timestamp)
        {
            return Some(Head::Stale);
        }
        if entry.frame.keyframe {
            return Some(self.release(entry));
        }
        let keyed_later = self
            .reorder
            .entries
            .iter()
            .skip(1)
            .any(|later| later.frame.keyframe);
        let awaited = self.keyframe_incoming_for(entry.frame.timestamp);
        let Some(released) = self.released.filter(|_| !self.needs_keyframe) else {
            if keyed_later {
                return Some(Head::Stale);
            }
            return Some(if awaited {
                Head::AwaitKeyframe
            } else {
                Head::BeforeKeyframe
            });
        };
        if self.decodable(released, &entry.frame) {
            return Some(self.release(entry));
        }
        if keyed_later {
            return Some(Head::Stale);
        }
        let repaired_by = self.repair_deadline(released, entry);
        if let Some(later) = self.later_decodable(released) {
            let render_at = self.timing.render_at(self.last_heard, later);
            return Some(Head::WaitUntil(
                render_at.map_or(repaired_by, |render_at| render_at.min(repaired_by)),
            ));
        }
        if self.reorder.is_full() {
            Some(Head::Lost)
        } else if awaited {
            Some(Head::AwaitKeyframe)
        } else {
            Some(Head::WaitUntil(repaired_by))
        }
    }

    pub(crate) fn drain(
        &mut self,
        now: Micros,
        dropped: &mut u64,
        out: &mut impl FnMut(AssembledFrame),
    ) {
        while let Some(head) = self.head(now) {
            if let Head::WaitUntil(_) | Head::Hold(_) | Head::AwaitKeyframe = head {
                break;
            }
            let released = self.released;
            let entry = self.reorder.pop_front().expect("the head is buffered");
            match head {
                Head::Release => {
                    if entry.frame.repaired && !entry.frame.keyframe {
                        self.timing
                            .record(entry.arrival, entry.extended_timestamp, true);
                    }
                    self.timing.released(now, entry.extended_timestamp);
                    self.note_release(released, &entry.frame);
                    if entry.frame.keyframe {
                        self.needs_keyframe = false;
                        self.keyframe_wanted = false;
                        self.keyframe_held = false;
                        self.last_keyframe = Some(entry.frame.last_sequence);
                    }
                    let jumped = !entry.frame.keyframe
                        && released.is_some_and(|released| {
                            entry.frame.first_sequence != released.last_sequence.wrapping_add(1)
                        });
                    self.released = Some(Released {
                        timestamp: entry.frame.timestamp,
                        extended_timestamp: entry.extended_timestamp,
                        last_sequence: entry.frame.last_sequence,
                        skipped: jumped,
                    });
                    self.incoming_keyframes
                        .retain(|&group_id| timestamp_after(group_id, entry.frame.timestamp));
                    out(entry.frame);
                }
                Head::Stale => *dropped += 1,
                Head::BeforeKeyframe => {
                    *dropped += 1;
                    if !self.keyframe_held
                        && self
                            .last_keyframe_request
                            .is_none_or(|last| entry.arrival > last)
                    {
                        self.keyframe_wanted = true;
                    }
                }
                Head::Skip => {
                    *dropped += 1;
                    self.skipped += 1;
                    self.note_skip(released, &entry.frame);
                    self.released = Some(Released {
                        timestamp: entry.frame.timestamp,
                        extended_timestamp: entry.extended_timestamp,
                        last_sequence: entry.frame.last_sequence,
                        skipped: true,
                    });
                }
                Head::Lost => {
                    *dropped += 1;
                    self.declare_loss();
                }
                Head::WaitUntil(_) | Head::Hold(_) | Head::AwaitKeyframe => {
                    unreachable!("waiting heads stay buffered")
                }
            }
        }
        self.settle_given_up();
    }

    pub(crate) fn needs_keyframe(&self) -> bool {
        self.needs_keyframe
    }

    fn note_release(&mut self, released: Option<Released>, frame: &AssembledFrame) {
        if frame.keyframe {
            self.layered = LayeredState::default();
            self.decoded = DecodedNumbers::default();
        }
        match frame.dependency {
            Dependency::Layered {
                temporal_id,
                tl0_pic_idx,
                ..
            } if frame.keyframe || temporal_id == 0 => {
                self.layered = LayeredState {
                    base: Some(tl0_pic_idx),
                    intact: TEMPORAL_ID_INTACT,
                };
            }
            Dependency::Layered {
                switch_up: true, ..
            } => self.layered.intact = TEMPORAL_ID_INTACT,
            Dependency::Layered { .. } => {
                if let Some(released) = released {
                    self.layered.intact = self.intact_across(released, frame);
                }
            }
            Dependency::Explicit(references) => self.decoded.insert(references.number),
            Dependency::Chain | Dependency::Reference(_) => {}
        }
        self.assembler.discard_through(frame.timestamp);
    }

    fn note_skip(&mut self, released: Option<Released>, frame: &AssembledFrame) {
        if let Dependency::Layered { temporal_id, .. } = frame.dependency {
            let across = released.map_or(0, |released| self.intact_across(released, frame));
            self.layered.intact = across.min(temporal_id.saturating_sub(1));
        }
        self.assembler.discard_through(frame.timestamp);
    }
}

pub const DECODED_SIZE_TOLERANCE_PERCENT: u64 = 5;

#[must_use]
pub fn exceeds_grant(width: u32, height: u32, grant: &RemoteVideoGrant) -> bool {
    if grant.max_width == 0 || grant.max_height == 0 {
        return false;
    }
    let limit = |edge: u32| u64::from(edge) * (100 + DECODED_SIZE_TOLERANCE_PERCENT);
    let long_limit = limit(grant.max_width.max(grant.max_height));
    let short_limit = limit(grant.max_width.min(grant.max_height));
    u64::from(width.max(height)) * 100 > long_limit
        || u64::from(width.min(height)) * 100 > short_limit
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum DecodedVerdict {
    Render,
    Restored,
    Refused,
    StillRefused,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct DecodedVideo {
    pub(crate) ssrc: u32,
    grant: Option<RemoteVideoGrant>,
    refused: bool,
    frames: u64,
    oversized: u64,
    dropped: u64,
    width_max: u32,
    height_max: u32,
    budget: DecodeSample,
}

impl DecodedVideo {
    pub(crate) fn new(ssrc: u32) -> Self {
        Self {
            ssrc,
            grant: None,
            refused: false,
            frames: 0,
            oversized: 0,
            dropped: 0,
            width_max: 0,
            height_max: 0,
            budget: DecodeSample::default(),
        }
    }

    pub(crate) fn sample_decoded(&mut self, width: u32, height: u32, timing: DecodeTiming) {
        self.budget.decoded(width, height, timing);
    }

    pub(crate) fn take_budget_sample(&mut self) -> DecodeSample {
        std::mem::take(&mut self.budget)
    }

    pub(crate) fn grant(&self) -> Option<RemoteVideoGrant> {
        self.grant
    }

    pub(crate) fn set_grant(&mut self, grant: Option<RemoteVideoGrant>) {
        self.grant = grant;
    }

    pub(crate) const fn published(&self) -> bool {
        self.grant.is_some()
    }

    pub(crate) fn decoded(&mut self, width: u32, height: u32) -> DecodedVerdict {
        self.frames += 1;
        self.width_max = self.width_max.max(width);
        self.height_max = self.height_max.max(height);
        let over = self
            .grant
            .is_some_and(|grant| exceeds_grant(width, height, &grant));
        let verdict = match (over, self.refused) {
            (true, false) => DecodedVerdict::Refused,
            (true, true) => DecodedVerdict::StillRefused,
            (false, true) => DecodedVerdict::Restored,
            (false, false) => DecodedVerdict::Render,
        };
        if over {
            self.oversized += 1;
        }
        self.refused = over;
        assert!(self.oversized <= self.frames);
        verdict
    }

    pub(crate) fn frames_dropped(&mut self, frames: u32) {
        self.dropped = self.dropped.saturating_add(u64::from(frames));
        self.budget.dropped(frames);
    }

    pub(crate) fn take_report(&mut self, interval: Duration) -> Option<ReceiveReport> {
        let report = (self.frames > 0 || self.dropped > 0).then(|| {
            let interval_us = u64::try_from(interval.as_micros())
                .unwrap_or(u64::MAX)
                .max(1);
            let fps = self.frames.saturating_mul(1_000_000).div_ceil(interval_us);
            ReceiveReport {
                ssrc: self.ssrc,
                decoded_width: self.width_max,
                decoded_height: self.height_max,
                decoded_fps: u32::try_from(fps).unwrap_or(u32::MAX),
                frames_dropped: self.oversized.saturating_add(self.dropped),
            }
        });
        self.reset_window();
        report
    }

    pub(crate) fn reset_window(&mut self) {
        self.frames = 0;
        self.oversized = 0;
        self.dropped = 0;
        self.width_max = 0;
        self.height_max = 0;
    }
}
