// SPDX-License-Identifier: AGPL-3.0-or-later

pub mod av1_obu;
mod bits;
pub mod dave_trailer;
pub mod h264;
pub mod h265;
pub mod keyframe_kind;
mod layout;
pub mod nonce;
pub mod temporal;
pub mod vp8;
mod vp9;

use crate::qos::VOICE_QOS_DIMENSION_MAX;
use crate::video_rtp::codec::VideoRtpCodec;

pub use dave_trailer::{ClearRange, ClearRanges, DaveTrailer, parse_dave_trailer};
pub use keyframe_kind::{KeyframeKind, packet_keyframe_kind};
pub use nonce::{DaveNonceOrder, NonceOrder, dave_nonce_serial_newer};
pub use temporal::{
    Layering, TemporalReach, TemporalSwitchUp, packet_layering, packet_temporal_switch_up,
};

use av1_obu::ObuLayout;
use dave_trailer::leb128_size;
use h264::PpsCover;
use layout::{PacketWalker, UnitSink};

pub const VIDEO_INSPECT_CLEAR_BYTES_MAX: usize = 4_096;
pub const VIDEO_INSPECT_TAIL_BYTES: usize = 128;
pub const VIDEO_INSPECT_UNITS_MAX: usize = 64;
pub const VIDEO_INSPECT_UNIT_HEAD_BYTES: usize = 64;
const START_CODE: [u8; 4] = [0, 0, 0, 1];

const _: () = assert!(VIDEO_INSPECT_TAIL_BYTES > dave_trailer::DAVE_SUPPLEMENTAL_BYTES_MAX);

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub struct Resolution {
    pub width: u32,
    pub height: u32,
}

impl Resolution {
    pub fn checked(width: u64, height: u64) -> Option<Self> {
        let dimension = 1..=u64::from(VOICE_QOS_DIMENSION_MAX);
        (dimension.contains(&width) && dimension.contains(&height)).then(|| Self {
            width: u32::try_from(width).expect("bounded width"),
            height: u32::try_from(height).expect("bounded height"),
        })
    }

    pub const fn pixels(self) -> u64 {
        self.width as u64 * self.height as u64
    }

    pub const fn long_edge(self) -> u32 {
        if self.width > self.height {
            self.width
        } else {
            self.height
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum DaveConformance {
    Passthrough,
    Conformant,
    OpaqueFallback,
    Nonconformant,
    Hidden,
}

impl DaveConformance {
    pub const ALL: &'static [Self] = &[
        Self::Passthrough,
        Self::Conformant,
        Self::OpaqueFallback,
        Self::Nonconformant,
        Self::Hidden,
    ];

    pub const fn wire_value(self) -> &'static str {
        match self {
            Self::Passthrough => "passthrough",
            Self::Conformant => "conformant",
            Self::OpaqueFallback => "opaque_fallback",
            Self::Nonconformant => "nonconformant",
            Self::Hidden => "hidden",
        }
    }

    pub const fn readable(self) -> bool {
        matches!(self, Self::Passthrough | Self::Conformant)
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub enum ResolutionReading {
    Verified(Resolution),
    BilledMaximum {
        resolution: Resolution,
        pixels: u64,
        long_edge: u32,
    },
    Opaque,
    Hidden,
}

impl ResolutionReading {
    pub const fn billed(self) -> Option<(u64, u32)> {
        match self {
            Self::Verified(resolution) => Some((resolution.pixels(), resolution.long_edge())),
            Self::BilledMaximum {
                pixels, long_edge, ..
            } => Some((pixels, long_edge)),
            Self::Opaque | Self::Hidden => None,
        }
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct TrailerSummary {
    pub nonce: u32,
    pub supplemental_bytes: u8,
    pub clear_ranges: u8,
    pub clear_bytes: u64,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct FrameInspection {
    pub conformance: DaveConformance,
    pub trailer: Option<TrailerSummary>,
    pub nonce_order: Option<NonceOrder>,
    pub keyframe: KeyframeKind,
    pub resolution: ResolutionReading,
    pub layering: Layering,
    pub frame_bytes: usize,
    pub clear_bytes_scanned: usize,
}

pub fn parse_dave_frame_trailer(frame: &[u8]) -> Option<DaveTrailer> {
    let tail = &frame[frame.len().saturating_sub(VIDEO_INSPECT_TAIL_BYTES)..];
    parse_dave_trailer(tail, frame.len())
}

#[derive(Clone, Copy)]
struct TailWindow {
    bytes: [u8; VIDEO_INSPECT_TAIL_BYTES],
    filled: usize,
}

impl TailWindow {
    const fn new() -> Self {
        Self {
            bytes: [0; VIDEO_INSPECT_TAIL_BYTES],
            filled: 0,
        }
    }

    fn push(&mut self, input: &[u8]) {
        if input.len() >= VIDEO_INSPECT_TAIL_BYTES {
            self.bytes
                .copy_from_slice(&input[input.len() - VIDEO_INSPECT_TAIL_BYTES..]);
        } else {
            self.bytes.copy_within(input.len().., 0);
            self.bytes[VIDEO_INSPECT_TAIL_BYTES - input.len()..].copy_from_slice(input);
        }
        self.filled = (self.filled + input.len()).min(VIDEO_INSPECT_TAIL_BYTES);
    }

    fn suffix(&self, len: usize) -> &[u8] {
        &self.bytes[VIDEO_INSPECT_TAIL_BYTES - len.min(self.filled)..]
    }
}

#[derive(Clone, Copy)]
struct UnitRecord {
    start: usize,
    header: [u8; 2],
    len: usize,
    obu: Option<ObuLayout>,
}

#[derive(Clone, Copy)]
struct OpenUnit {
    start: usize,
    len: usize,
    head: [u8; VIDEO_INSPECT_UNIT_HEAD_BYTES],
    head_len: usize,
}

impl OpenUnit {
    fn head(&self) -> &[u8] {
        &self.head[..self.head_len]
    }
}

pub struct InspectScratch {
    codec: VideoRtpCodec,
    prefix: [u8; VIDEO_INSPECT_CLEAR_BYTES_MAX],
    prefix_len: usize,
    total: usize,
    tail: TailWindow,
    kept_tail: TailWindow,
    kept_payload: usize,
    av1_kept_bytes: usize,
    av1_last_size_bytes: usize,
    units: [Option<UnitRecord>; VIDEO_INSPECT_UNITS_MAX],
    unit_count: usize,
    units_overflow: bool,
    open: Option<OpenUnit>,
    pending: Option<OpenUnit>,
    expected: ClearRanges,
    expected_fallback: bool,
    expected_unknown: bool,
    expected_inconsistent: bool,
    parameter_set_beyond_budget: bool,
    malformed: bool,
    keyframe_seen: bool,
    vcl_seen: bool,
    layering: Layering,
    vp9_declared: Option<(bool, Option<u8>)>,
    vp8_declared: Option<u8>,
}

impl Default for InspectScratch {
    fn default() -> Self {
        Self::new()
    }
}

impl InspectScratch {
    pub const fn new() -> Self {
        Self {
            codec: VideoRtpCodec::Vp8,
            prefix: [0; VIDEO_INSPECT_CLEAR_BYTES_MAX],
            prefix_len: 0,
            total: 0,
            tail: TailWindow::new(),
            kept_tail: TailWindow::new(),
            kept_payload: 0,
            av1_kept_bytes: 0,
            av1_last_size_bytes: 0,
            units: [None; VIDEO_INSPECT_UNITS_MAX],
            unit_count: 0,
            units_overflow: false,
            open: None,
            pending: None,
            expected: ClearRanges::new(),
            expected_fallback: false,
            expected_unknown: false,
            expected_inconsistent: false,
            parameter_set_beyond_budget: false,
            malformed: false,
            keyframe_seen: false,
            vcl_seen: false,
            layering: Layering::Unknown,
            vp9_declared: None,
            vp8_declared: None,
        }
    }

    fn reset(&mut self, codec: VideoRtpCodec) {
        self.codec = codec;
        self.prefix_len = 0;
        self.total = 0;
        self.tail = TailWindow::new();
        self.kept_tail = TailWindow::new();
        self.kept_payload = 0;
        self.av1_kept_bytes = 0;
        self.av1_last_size_bytes = 0;
        self.units = [None; VIDEO_INSPECT_UNITS_MAX];
        self.unit_count = 0;
        self.units_overflow = false;
        self.open = None;
        self.pending = None;
        self.expected.clear();
        self.expected_fallback = false;
        self.expected_unknown = false;
        self.expected_inconsistent = false;
        self.parameter_set_beyond_budget = false;
        self.malformed = false;
        self.keyframe_seen = false;
        self.vcl_seen = false;
        self.layering = Layering::Unknown;
        self.vp9_declared = None;
        self.vp8_declared = None;
    }

    fn append(&mut self, bytes: &[u8]) {
        let take = (VIDEO_INSPECT_CLEAR_BYTES_MAX - self.prefix_len).min(bytes.len());
        self.prefix[self.prefix_len..self.prefix_len + take].copy_from_slice(&bytes[..take]);
        self.prefix_len += take;
        self.total = self.total.saturating_add(bytes.len());
        self.tail.push(bytes);
    }

    fn record(&mut self, record: UnitRecord) -> bool {
        match self.units.get_mut(self.unit_count) {
            Some(slot) => {
                *slot = Some(record);
                self.unit_count += 1;
                true
            }
            None => {
                self.units_overflow = true;
                false
            }
        }
    }

    fn records(&self) -> impl Iterator<Item = UnitRecord> + '_ {
        self.units[..self.unit_count].iter().flatten().copied()
    }

    fn prefix_slice(&self, start: usize, end: usize) -> Option<&[u8]> {
        (end <= self.prefix_len && start <= end).then(|| &self.prefix[start..end])
    }

    fn add_expected(&mut self, offset: usize, len: usize) {
        if !self.expected_fallback && !self.expected.add_outbound(offset as u64, len as u64) {
            self.expected_fallback = true;
        }
    }

    fn finalize_nal(&mut self, nal: OpenUnit, nal_len: usize) {
        if self.expected_fallback {
            return;
        }
        let header_len = if self.codec == VideoRtpCodec::H264 {
            1
        } else {
            2
        };
        if nal_len < header_len || nal.head_len < header_len {
            self.expected_fallback = true;
            return;
        }
        match self.codec {
            VideoRtpCodec::H264 if h264::is_vcl(h264::nal_type(nal.head[0])) => {
                let payload_len = nal_len - 1;
                let payload = &nal.head()[1..nal.head_len.min(nal_len)];
                match h264::bytes_covering_pps(payload, payload_len) {
                    PpsCover::Bytes(covered) if covered <= payload_len => {
                        self.add_expected(nal.start, START_CODE.len() + 1 + covered);
                    }
                    PpsCover::Bytes(_) | PpsCover::Fail => self.expected_fallback = true,
                    PpsCover::NeedMore => self.expected_unknown = true,
                }
            }
            VideoRtpCodec::H265 if h265::is_vcl(h265::nal_type(nal.head[0])) => {
                self.add_expected(nal.start, START_CODE.len() + 2);
            }
            _ => self.add_expected(nal.start, START_CODE.len() + nal_len),
        }
    }

    fn end_h26x(&mut self, open: OpenUnit) {
        let header = [open.head[0], open.head.get(1).copied().unwrap_or(0)];
        let (parameter_set, vcl) = match self.codec {
            VideoRtpCodec::H264 => {
                let nal_type = h264::nal_type(header[0]);
                if nal_type == h264::H264_NAL_IDR {
                    self.keyframe_seen = true;
                }
                (h264::is_parameter_set(nal_type), h264::is_vcl(nal_type))
            }
            _ => {
                let nal_type = h265::nal_type(header[0]);
                if h265::is_irap(nal_type) {
                    self.keyframe_seen = true;
                }
                (h265::is_parameter_set(nal_type), h265::is_vcl(nal_type))
            }
        };
        if vcl && !self.vcl_seen {
            self.vcl_seen = true;
            self.layering = match self.codec {
                VideoRtpCodec::H264 => Layering::ReferenceIdc(h264::nal_ref_idc(header[0])),
                _ => h265::temporal_id(header).map_or(Layering::Unknown, Layering::TemporalId),
            };
        }
        let recorded = self.record(UnitRecord {
            start: open.start,
            header,
            len: open.len,
            obu: None,
        });
        let end = open.start + START_CODE.len() + open.len;
        if parameter_set && (!recorded || end > VIDEO_INSPECT_CLEAR_BYTES_MAX) {
            self.parameter_set_beyond_budget = true;
        }
        if let Some(previous) = self.pending.replace(open) {
            self.finalize_nal(previous, previous.len);
        }
    }

    fn end_av1(&mut self, open: OpenUnit) {
        let Some(obu_layout) = av1_obu::obu_layout(open.head(), open.len) else {
            self.malformed = true;
            return;
        };
        let obu_type = av1_obu::obu_type(obu_layout.header);
        if av1_obu::is_dropped_by_receivers(obu_type) {
            return;
        }
        if obu_type == av1_obu::AV1_OBU_SEQUENCE_HEADER {
            self.keyframe_seen = true;
        }
        if self.layering == Layering::Unknown
            && let Some(extension) = obu_layout.extension
        {
            self.layering = Layering::TemporalId(av1_obu::temporal_id(extension));
        }
        self.record(UnitRecord {
            start: open.start,
            header: [obu_layout.header, obu_layout.extension.unwrap_or(0)],
            len: open.len,
            obu: Some(obu_layout),
        });
        let size_bytes = leb128_size(obu_layout.payload_len as u64);
        self.av1_kept_bytes = self
            .av1_kept_bytes
            .saturating_add(obu_layout.header_len + obu_layout.payload_len + size_bytes);
        self.av1_last_size_bytes = size_bytes;
        self.kept_tail = self.tail;
        self.kept_payload = obu_layout.payload_len;
    }

    fn frame_len(&self) -> usize {
        match self.codec {
            VideoRtpCodec::Av1 => self.av1_kept_bytes - self.av1_last_size_bytes,
            _ => self.total,
        }
    }

    fn trailer_tail(&self) -> &[u8] {
        match self.codec {
            VideoRtpCodec::Av1 => self.kept_tail.suffix(self.kept_payload),
            _ => self.tail.suffix(self.total),
        }
    }

    fn expected_ranges(&mut self, body_len: usize) -> Option<ClearRanges> {
        match self.codec {
            VideoRtpCodec::H264 | VideoRtpCodec::H265 => {
                if let Some(last) = self.pending {
                    match body_len.checked_sub(last.start + START_CODE.len()) {
                        Some(nal_len) if nal_len <= last.len => self.finalize_nal(last, nal_len),
                        _ => self.expected_inconsistent = true,
                    }
                }
            }
            VideoRtpCodec::Vp8 => match self.prefix.first().copied() {
                Some(first) if vp8::is_keyframe(first) => {
                    if body_len < vp8::VP8_KEYFRAME_CLEAR_BYTES {
                        self.expected_fallback = true;
                    } else {
                        self.add_expected(0, vp8::VP8_KEYFRAME_CLEAR_BYTES);
                    }
                }
                _ => self.add_expected(0, vp8::VP8_DELTA_FRAME_CLEAR_BYTES),
            },
            VideoRtpCodec::Vp9 => {}
            VideoRtpCodec::Av1 => self.expected_av1(body_len),
        }
        if self.expected_inconsistent || self.expected_unknown {
            return None;
        }
        Some(if self.expected_fallback {
            ClearRanges::new()
        } else {
            self.expected
        })
    }

    fn expected_av1(&mut self, body_len: usize) {
        if self.units_overflow {
            self.expected_unknown = true;
            return;
        }
        let count = self.unit_count;
        let mut offset = 0usize;
        for index in 0..count {
            let Some(obu_layout) = self.units[index].and_then(|record| record.obu) else {
                continue;
            };
            let last = index + 1 == count;
            if last {
                if offset + obu_layout.header_len > body_len {
                    self.expected_inconsistent = true;
                    return;
                }
                self.add_expected(offset, obu_layout.header_len);
            } else {
                let clear = obu_layout.header_len + leb128_size(obu_layout.payload_len as u64);
                self.add_expected(offset, clear);
                offset += clear + obu_layout.payload_len;
            }
        }
    }
}

impl UnitSink for InspectScratch {
    fn begin_unit(&mut self, header: &[u8]) {
        if self.open.is_some() {
            self.malformed = true;
            return;
        }
        let start = self.total;
        let mut open = OpenUnit {
            start,
            len: 0,
            head: [0; VIDEO_INSPECT_UNIT_HEAD_BYTES],
            head_len: 0,
        };
        match self.codec {
            VideoRtpCodec::Av1 => self.tail = TailWindow::new(),
            _ => self.append(&START_CODE),
        }
        self.append(header);
        open.head[..header.len()].copy_from_slice(header);
        open.head_len = header.len();
        open.len = header.len();
        self.open = Some(open);
    }

    fn unit_bytes(&mut self, bytes: &[u8]) {
        self.append(bytes);
        if let Some(open) = self.open.as_mut() {
            let take = (VIDEO_INSPECT_UNIT_HEAD_BYTES - open.head_len).min(bytes.len());
            open.head[open.head_len..open.head_len + take].copy_from_slice(&bytes[..take]);
            open.head_len += take;
            open.len += bytes.len();
        } else {
            self.malformed = true;
        }
    }

    fn end_unit(&mut self) {
        let Some(open) = self.open.take() else {
            self.malformed = true;
            return;
        };
        match self.codec {
            VideoRtpCodec::Av1 => self.end_av1(open),
            _ => self.end_h26x(open),
        }
    }

    fn frame_bytes(&mut self, bytes: &[u8]) {
        self.append(bytes);
    }

    fn malformed(&mut self) {
        self.malformed = true;
    }

    fn declared_vp9(&mut self, predicted: bool, temporal_id: Option<u8>) {
        self.vp9_declared = Some((predicted, temporal_id));
    }

    fn declared_vp8(&mut self, temporal_id: Option<u8>) {
        self.vp8_declared = temporal_id;
    }
}

#[derive(Clone)]
pub struct VideoInspector {
    codec: VideoRtpCodec,
    h264_sps: [Option<Resolution>; h264::H264_SPS_IDS],
    h264_pps: [Option<u8>; h264::H264_PPS_IDS],
    h265_sps: [Option<Resolution>; h265::H265_SPS_IDS],
    h265_pps: [Option<u8>; h265::H265_PPS_IDS],
    last_resolution: Option<Resolution>,
    nonces: DaveNonceOrder,
}

impl VideoInspector {
    pub const fn new(codec: VideoRtpCodec) -> Self {
        Self {
            codec,
            h264_sps: [None; h264::H264_SPS_IDS],
            h264_pps: [None; h264::H264_PPS_IDS],
            h265_sps: [None; h265::H265_SPS_IDS],
            h265_pps: [None; h265::H265_PPS_IDS],
            last_resolution: None,
            nonces: DaveNonceOrder::new(),
        }
    }

    pub const fn codec(&self) -> VideoRtpCodec {
        self.codec
    }

    pub const fn nonces(&self) -> &DaveNonceOrder {
        &self.nonces
    }

    pub fn inspect<'a>(
        &mut self,
        scratch: &mut InspectScratch,
        payloads: impl IntoIterator<Item = &'a [u8]>,
    ) -> FrameInspection {
        scratch.reset(self.codec);
        let mut walker = PacketWalker::default();
        for payload in payloads {
            walker.push(self.codec, payload, scratch);
            if scratch.malformed {
                break;
            }
        }
        walker.finish(scratch);
        let frame_bytes = scratch.frame_len();
        let trailer = if scratch.malformed {
            None
        } else {
            parse_dave_trailer(scratch.trailer_tail(), frame_bytes)
        };
        let nonce_order = trailer.map(|trailer| self.nonces.observe(trailer.nonce));
        let mut conformance = match (scratch.malformed, &trailer) {
            (true, _) => DaveConformance::Nonconformant,
            (false, None) => DaveConformance::Passthrough,
            (false, Some(trailer)) => match scratch.expected_ranges(trailer.body_len) {
                _ if scratch.expected_inconsistent => DaveConformance::Nonconformant,
                _ if trailer.ranges.is_empty() && self.codec != VideoRtpCodec::Vp9 => {
                    DaveConformance::OpaqueFallback
                }
                None => DaveConformance::Hidden,
                Some(expected) if expected == trailer.ranges => DaveConformance::Conformant,
                Some(_) => DaveConformance::Nonconformant,
            },
        };
        let resolution = if conformance.readable() {
            self.read_resolution(scratch, conformance)
        } else {
            ResolutionReading::Opaque
        };
        if resolution == ResolutionReading::Hidden {
            conformance = DaveConformance::Hidden;
        }
        FrameInspection {
            conformance,
            trailer: trailer.map(|trailer| TrailerSummary {
                nonce: trailer.nonce,
                supplemental_bytes: trailer.supplemental_bytes,
                clear_ranges: u8::try_from(trailer.ranges.as_slice().len()).unwrap_or(u8::MAX),
                clear_bytes: trailer.ranges.clear_bytes(),
            }),
            nonce_order,
            keyframe: self.keyframe_kind(scratch, conformance),
            resolution,
            layering: match (self.codec, scratch.vp9_declared, scratch.vp8_declared) {
                (VideoRtpCodec::Vp9, Some((_, Some(temporal_id))), _)
                | (VideoRtpCodec::Vp8, _, Some(temporal_id)) => Layering::TemporalId(temporal_id),
                _ => scratch.layering,
            },
            frame_bytes,
            clear_bytes_scanned: scratch.prefix_len,
        }
    }

    fn keyframe_kind(
        &self,
        scratch: &InspectScratch,
        conformance: DaveConformance,
    ) -> KeyframeKind {
        match self.codec {
            VideoRtpCodec::Vp8 => match scratch.prefix.first() {
                Some(&first) if scratch.prefix_len > 0 && vp8::is_keyframe(first) => {
                    KeyframeKind::Key
                }
                Some(_) if scratch.prefix_len > 0 => KeyframeKind::Delta,
                _ => KeyframeKind::Unknown,
            },
            VideoRtpCodec::Vp9 => {
                let parsed = (conformance == DaveConformance::Passthrough)
                    .then(|| vp9::parse_uncompressed_header(&scratch.prefix[..scratch.prefix_len]))
                    .flatten();
                match (parsed, scratch.vp9_declared) {
                    (Some(header), _) if header.keyframe => KeyframeKind::Key,
                    (Some(_), _) => KeyframeKind::Delta,
                    (None, Some((false, _))) => KeyframeKind::Key,
                    (None, Some((true, _))) => KeyframeKind::Delta,
                    (None, None) => KeyframeKind::Unknown,
                }
            }
            VideoRtpCodec::H264 | VideoRtpCodec::H265 => {
                if scratch.keyframe_seen {
                    KeyframeKind::Key
                } else if scratch.vcl_seen {
                    KeyframeKind::Delta
                } else {
                    KeyframeKind::Unknown
                }
            }
            VideoRtpCodec::Av1 => {
                if scratch.keyframe_seen {
                    KeyframeKind::Key
                } else {
                    KeyframeKind::Unknown
                }
            }
        }
    }

    fn read_resolution(
        &mut self,
        scratch: &InspectScratch,
        conformance: DaveConformance,
    ) -> ResolutionReading {
        let passthrough = conformance == DaveConformance::Passthrough;
        let reading = match self.codec {
            VideoRtpCodec::Vp8 => self.read_vp8(scratch),
            VideoRtpCodec::Vp9 if passthrough => self.read_vp9(scratch),
            VideoRtpCodec::Av1 if passthrough => self.read_av1(scratch),
            VideoRtpCodec::Vp9 | VideoRtpCodec::Av1 => Some(ResolutionReading::Opaque),
            VideoRtpCodec::H264 => self.read_h264(scratch),
            VideoRtpCodec::H265 => self.read_h265(scratch, passthrough),
        };
        reading.unwrap_or(ResolutionReading::Hidden)
    }

    fn remember(&mut self, resolution: Option<Resolution>) -> Option<ResolutionReading> {
        if resolution.is_some() {
            self.last_resolution = resolution;
        }
        self.last_resolution.map(ResolutionReading::Verified)
    }

    fn read_vp8(&mut self, scratch: &InspectScratch) -> Option<ResolutionReading> {
        let frame = &scratch.prefix[..scratch.prefix_len];
        if vp8::is_keyframe(*frame.first()?) {
            let resolution = vp8::keyframe_resolution(frame)?;
            return self.remember(Some(resolution));
        }
        self.remember(None)
    }

    fn read_vp9(&mut self, scratch: &InspectScratch) -> Option<ResolutionReading> {
        let header = vp9::parse_uncompressed_header(&scratch.prefix[..scratch.prefix_len])?;
        if header.keyframe {
            return self.remember(Some(header.resolution?));
        }
        self.remember(None)
    }

    fn read_av1(&mut self, scratch: &InspectScratch) -> Option<ResolutionReading> {
        for record in scratch.records() {
            let Some(obu_layout) = record.obu else {
                continue;
            };
            if av1_obu::obu_type(obu_layout.header) != av1_obu::AV1_OBU_SEQUENCE_HEADER {
                continue;
            }
            let start = record.start + obu_layout.header_len + obu_layout.inline_size_len;
            let payload = scratch.prefix_slice(start, start + obu_layout.payload_len)?;
            let resolution = av1_obu::sequence_header_resolution(payload)?;
            return self.remember(Some(resolution));
        }
        if scratch.units_overflow {
            return None;
        }
        self.remember(None)
    }

    fn nal_rbsp(scratch: &InspectScratch, record: UnitRecord, header_len: usize) -> Option<&[u8]> {
        let start = record.start + START_CODE.len() + header_len;
        let end = (record.start + START_CODE.len() + record.len).min(scratch.prefix_len);
        scratch.prefix_slice(start, end)
    }

    fn read_h264(&mut self, scratch: &InspectScratch) -> Option<ResolutionReading> {
        if scratch.parameter_set_beyond_budget {
            self.forget_parameter_sets();
            return None;
        }
        let mut resolved = None;
        let mut vcl_seen = false;
        for record in scratch.records() {
            let nal_type = h264::nal_type(record.header[0]);
            if h264::is_parameter_set(nal_type) {
                let learned = Self::nal_rbsp(scratch, record, 1).and_then(|rbsp| {
                    if nal_type == h264::H264_NAL_SPS {
                        let sps = h264::parse_sps(rbsp)?;
                        self.h264_sps[usize::from(sps.id)] = Some(sps.resolution);
                    } else {
                        let (pps, sps) = h264::parse_pps(rbsp)?;
                        self.h264_pps[usize::from(pps)] = Some(sps);
                    }
                    Some(())
                });
                if learned.is_none() {
                    self.forget_parameter_sets();
                    return None;
                }
            } else if h264::is_vcl(nal_type) && !vcl_seen {
                vcl_seen = true;
                resolved = Self::nal_rbsp(scratch, record, 1)
                    .and_then(h264::slice_pps_id)
                    .and_then(|pps| self.h264_pps[usize::from(pps)])
                    .and_then(|sps| self.h264_sps[usize::from(sps)]);
            }
        }
        resolved.map(ResolutionReading::Verified)
    }

    fn read_h265(
        &mut self,
        scratch: &InspectScratch,
        passthrough: bool,
    ) -> Option<ResolutionReading> {
        if scratch.parameter_set_beyond_budget {
            self.forget_parameter_sets();
            return None;
        }
        let mut resolved = None;
        let mut vcl_seen = false;
        for record in scratch.records() {
            let nal_type = h265::nal_type(record.header[0]);
            if matches!(nal_type, h265::H265_NAL_SPS | h265::H265_NAL_PPS) {
                let learned = Self::nal_rbsp(scratch, record, 2).and_then(|rbsp| {
                    if nal_type == h265::H265_NAL_SPS {
                        let sps = h265::parse_sps(rbsp)?;
                        self.h265_sps[usize::from(sps.id)] = Some(sps.resolution);
                    } else {
                        let (pps, sps) = h265::parse_pps(rbsp)?;
                        self.h265_pps[usize::from(pps)] = Some(sps);
                    }
                    Some(())
                });
                if learned.is_none() {
                    self.forget_parameter_sets();
                    return None;
                }
            } else if passthrough && h265::is_vcl(nal_type) && !vcl_seen {
                vcl_seen = true;
                resolved = Self::nal_rbsp(scratch, record, 2)
                    .and_then(|rbsp| h265::slice_pps_id(nal_type, rbsp))
                    .and_then(|pps| self.h265_pps[usize::from(pps)])
                    .and_then(|sps| self.h265_sps[usize::from(sps)])
                    .map(ResolutionReading::Verified);
            }
        }
        if passthrough {
            return resolved;
        }
        self.h265_billed()
    }

    fn forget_parameter_sets(&mut self) {
        self.h264_sps = [None; h264::H264_SPS_IDS];
        self.h264_pps = [None; h264::H264_PPS_IDS];
        self.h265_sps = [None; h265::H265_SPS_IDS];
        self.h265_pps = [None; h265::H265_PPS_IDS];
    }

    fn h265_billed(&self) -> Option<ResolutionReading> {
        let reachable = self
            .h265_pps
            .iter()
            .flatten()
            .filter_map(|sps| self.h265_sps[usize::from(*sps)]);
        let resolution = reachable
            .clone()
            .max_by_key(|resolution| (resolution.pixels(), resolution.long_edge()))?;
        let pixels = reachable.clone().map(Resolution::pixels).max()?;
        let long_edge = reachable.map(Resolution::long_edge).max()?;
        Some(ResolutionReading::BilledMaximum {
            resolution,
            pixels,
            long_edge,
        })
    }
}
