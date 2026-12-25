// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{
    VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX, VOICE_VIDEO_RTP_PAYLOAD_PREFIX_LEN_MAX,
};
use bytes::{BufMut, Bytes, BytesMut};

use crate::video_rtp::annex_b::{ANNEX_B_AGGREGATE_NAL_COUNT_MAX, for_each_annex_b_nal};
use crate::video_rtp::av1::{Av1Depacketizer, packetize_av1_with_payload_len_max_into};
use crate::video_rtp::depacketizer_payload_arena::{
    DepacketizedVideoPayload, DepacketizerPayloadLane,
};
use crate::video_rtp::error::VideoRtpError;
use crate::video_rtp::h264::{H264Depacketizer, packetize_h264_with_payload_len_max_into};
use crate::video_rtp::h265::{H265Depacketizer, packetize_h265_with_payload_len_max_into};
use crate::video_rtp::temporal::TemporalPicture;
use crate::video_rtp::vp8::{
    VP8_LAYERED_PAYLOAD_HEADER_LEN, Vp8Depacketizer, packetize_vp8_with_payload_len_max_into,
};
use crate::video_rtp::vp9::{Vp9Depacketizer, packetize_protected_vp9_with_payload_len_max_into};

const PACKETIZED_PREFIX_LEN_MAX: usize = VP8_LAYERED_PAYLOAD_HEADER_LEN;

const _: () = assert!(PACKETIZED_PREFIX_LEN_MAX >= VOICE_VIDEO_RTP_PAYLOAD_PREFIX_LEN_MAX);

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[repr(u8)]
pub enum VideoRtpCodec {
    Vp8 = 1,
    Vp9 = 2,
    H264 = 3,
    H265 = 4,
    Av1 = 5,
}

const _: () = {
    let mut index = 0;
    while index < VideoRtpCodec::COUNT {
        assert!(VideoRtpCodec::ALL[index] as usize == VideoRtpCodec::Vp8 as usize + index);
        index += 1;
    }
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VideoPayloadKind {
    AnnexB,
    Vpx,
    Obu,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PacketizedVideoPayload {
    prefix: [u8; PACKETIZED_PREFIX_LEN_MAX],
    prefix_len: u8,
    aggregate_nal_count: u8,
    encoded_len: u16,
    body: Bytes,
}

impl PacketizedVideoPayload {
    fn empty() -> Self {
        Self {
            prefix: [0u8; PACKETIZED_PREFIX_LEN_MAX],
            prefix_len: 0,
            aggregate_nal_count: 0,
            encoded_len: 0,
            body: Bytes::new(),
        }
    }

    pub(crate) fn new(prefix: &[u8], body: Bytes) -> Self {
        assert!(prefix.len() <= PACKETIZED_PREFIX_LEN_MAX);
        assert!(!prefix.is_empty() || !body.is_empty());
        let encoded_len = prefix
            .len()
            .checked_add(body.len())
            .expect("bounded packetized video payload length fits usize");
        let mut inline_prefix = [0u8; PACKETIZED_PREFIX_LEN_MAX];
        inline_prefix[..prefix.len()].copy_from_slice(prefix);
        let payload = Self {
            prefix: inline_prefix,
            prefix_len: u8::try_from(prefix.len()).expect("inline prefix length fits u8"),
            aggregate_nal_count: 0,
            encoded_len: u16::try_from(encoded_len)
                .expect("bounded packetized video payload length fits u16"),
            body,
        };
        assert!(!payload.is_empty());
        assert!(usize::from(payload.prefix_len) <= PACKETIZED_PREFIX_LEN_MAX);
        payload
    }

    pub(crate) fn new_annex_b_aggregate(
        header: &[u8],
        source: Bytes,
        nal_count: usize,
        encoded_len: usize,
    ) -> Self {
        assert!((1..=2).contains(&header.len()));
        assert!((2..=ANNEX_B_AGGREGATE_NAL_COUNT_MAX).contains(&nal_count));
        assert!(!source.is_empty());
        let mut prefix = [0u8; PACKETIZED_PREFIX_LEN_MAX];
        prefix[..header.len()].copy_from_slice(header);
        Self {
            prefix,
            prefix_len: u8::try_from(header.len()).expect("aggregate header length fits u8"),
            aggregate_nal_count: u8::try_from(nal_count)
                .expect("bounded aggregate NAL count fits u8"),
            encoded_len: u16::try_from(encoded_len)
                .expect("bounded aggregate payload length fits u16"),
            body: source,
        }
    }

    pub fn len(&self) -> usize {
        usize::from(self.encoded_len)
    }

    pub fn is_empty(&self) -> bool {
        self.encoded_len == 0
    }

    pub fn write_to(&self, output: &mut BytesMut) {
        let initial_len = output.len();
        self.write_fragments(|fragment| output.put_slice(fragment));
        assert_eq!(output.len() - initial_len, self.len());
    }

    pub fn copy_to_slice(&self, output: &mut [u8]) {
        assert_eq!(output.len(), self.len());
        let mut offset = 0usize;
        self.write_fragments(|fragment| {
            let end = offset + fragment.len();
            output[offset..end].copy_from_slice(fragment);
            offset = end;
        });
        assert_eq!(offset, output.len());
    }

    pub fn into_bytes(self) -> Bytes {
        if self.prefix_len == 0 && self.aggregate_nal_count == 0 {
            assert!(!self.body.is_empty());
            return self.body;
        }
        let payload_len = self.len();
        let mut payload = BytesMut::with_capacity(payload_len);
        self.write_to(&mut payload);
        assert_eq!(payload.len(), payload_len);
        payload.freeze()
    }

    fn write_fragments(&self, mut write: impl FnMut(&[u8])) {
        let prefix_len = usize::from(self.prefix_len);
        assert!(prefix_len <= self.prefix.len());
        write(&self.prefix[..prefix_len]);
        if self.aggregate_nal_count == 0 {
            write(&self.body);
            return;
        }
        let mut nal_count = 0usize;
        let mut encoded_len = prefix_len;
        for_each_annex_b_nal(&self.body, |nal| {
            let nal = nal.bytes(&self.body);
            let nal_len = u16::try_from(nal.len())
                .expect("validated aggregate NAL length fits u16")
                .to_be_bytes();
            write(&nal_len);
            write(nal);
            nal_count += 1;
            encoded_len += 2 + nal.len();
            Ok(())
        })
        .expect("stored Annex-B aggregate remains structurally valid");
        assert_eq!(nal_count, usize::from(self.aggregate_nal_count));
        assert_eq!(encoded_len, self.len());
    }
}

impl VideoRtpCodec {
    pub const COUNT: usize = 5;
    pub const ALL: [Self; Self::COUNT] = [Self::Vp8, Self::Vp9, Self::H264, Self::H265, Self::Av1];
    const ID_MIN: u8 = Self::Vp8 as u8;
    const ID_MAX: u8 = Self::Av1 as u8;

    pub const fn index(self) -> usize {
        (self as usize) - (Self::ID_MIN as usize)
    }

    pub const fn from_id(id: u8) -> Option<Self> {
        if id < Self::ID_MIN || id > Self::ID_MAX {
            return None;
        }
        Some(Self::ALL[(id - Self::ID_MIN) as usize])
    }

    pub fn from_protocol_name(name: &str) -> Option<Self> {
        match name {
            "VP8" => Some(Self::Vp8),
            "VP9" => Some(Self::Vp9),
            "H264" => Some(Self::H264),
            "H265" => Some(Self::H265),
            "AV1" => Some(Self::Av1),
            _ => None,
        }
    }

    pub fn from_internal_name(name: &str) -> Option<Self> {
        match name {
            "vp8" => Some(Self::Vp8),
            "vp9" => Some(Self::Vp9),
            "h264" => Some(Self::H264),
            "h265" => Some(Self::H265),
            "av1" => Some(Self::Av1),
            _ => None,
        }
    }

    pub const fn wire_name(self) -> &'static str {
        match self {
            Self::Vp8 => "VP8",
            Self::Vp9 => "VP9",
            Self::H264 => "H264",
            Self::H265 => "H265",
            Self::Av1 => "AV1",
        }
    }

    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Vp8 => "vp8",
            Self::Vp9 => "vp9",
            Self::H264 => "h264",
            Self::H265 => "h265",
            Self::Av1 => "av1",
        }
    }

    pub const fn payload_kind(self) -> VideoPayloadKind {
        match self {
            Self::H264 | Self::H265 => VideoPayloadKind::AnnexB,
            Self::Vp8 | Self::Vp9 => VideoPayloadKind::Vpx,
            Self::Av1 => VideoPayloadKind::Obu,
        }
    }
}

pub struct VideoPacketizationScratch {
    payloads: Vec<PacketizedVideoPayload>,
    packet_count_max: usize,
    remaining: usize,
}

impl VideoPacketizationScratch {
    pub fn new(packet_count_max: usize) -> Self {
        assert!(packet_count_max > 0);
        assert!(packet_count_max <= VOICE_VIDEO_RTP_PACKETS_PER_FRAME_MAX);
        Self {
            payloads: Vec::with_capacity(packet_count_max),
            packet_count_max,
            remaining: 0,
        }
    }

    pub fn packetize(
        &mut self,
        codec: VideoRtpCodec,
        access_unit: &Bytes,
        payload_len_max: usize,
    ) -> Result<(), VideoRtpError> {
        self.packetize_protected(codec, access_unit, access_unit, payload_len_max)
    }

    #[doc = "Packetizes `access_unit` after frame encryption, with the codec fields of the payload"]
    #[doc = "descriptor read from `plaintext`, the same access unit before encryption."]
    pub fn packetize_protected(
        &mut self,
        codec: VideoRtpCodec,
        plaintext: &[u8],
        access_unit: &Bytes,
        payload_len_max: usize,
    ) -> Result<(), VideoRtpError> {
        self.packetize_layered(codec, plaintext, access_unit, payload_len_max, None)
    }

    pub fn packetize_layered(
        &mut self,
        codec: VideoRtpCodec,
        plaintext: &[u8],
        access_unit: &Bytes,
        payload_len_max: usize,
        temporal: Option<TemporalPicture>,
    ) -> Result<(), VideoRtpError> {
        assert!(self.payloads.is_empty());
        assert_eq!(self.remaining, 0);
        let capacity = self.payloads.capacity();
        assert!(capacity >= self.packet_count_max);
        let result = match codec {
            VideoRtpCodec::Vp8 => packetize_vp8_with_payload_len_max_into(
                access_unit,
                payload_len_max,
                self.packet_count_max,
                temporal,
                &mut self.payloads,
            ),
            VideoRtpCodec::Vp9 => packetize_protected_vp9_with_payload_len_max_into(
                plaintext,
                access_unit,
                payload_len_max,
                self.packet_count_max,
                temporal,
                &mut self.payloads,
            ),
            VideoRtpCodec::H264 => packetize_h264_with_payload_len_max_into(
                access_unit,
                payload_len_max,
                self.packet_count_max,
                &mut self.payloads,
            ),
            VideoRtpCodec::H265 => packetize_h265_with_payload_len_max_into(
                access_unit,
                payload_len_max,
                self.packet_count_max,
                &mut self.payloads,
            ),
            VideoRtpCodec::Av1 => packetize_av1_with_payload_len_max_into(
                access_unit,
                payload_len_max,
                self.packet_count_max,
                &mut self.payloads,
            ),
        };
        if let Err(error) = result {
            self.payloads.clear();
            assert_eq!(self.payloads.capacity(), capacity);
            return Err(error);
        }
        assert!(!self.payloads.is_empty());
        assert!(self.payloads.len() <= self.packet_count_max);
        assert_eq!(self.payloads.capacity(), capacity);
        self.remaining = self.payloads.len();
        Ok(())
    }

    pub fn packet_count(&self) -> usize {
        assert_eq!(self.remaining, self.payloads.len());
        self.payloads.len()
    }

    pub fn take_packet(&mut self, index: usize) -> PacketizedVideoPayload {
        assert!(index < self.payloads.len());
        assert!(self.remaining > 0);
        let payload = std::mem::replace(&mut self.payloads[index], PacketizedVideoPayload::empty());
        assert!(!payload.is_empty());
        self.remaining = self
            .remaining
            .checked_sub(1)
            .expect("packetization scratch remaining count is positive");
        payload
    }

    pub fn finish_frame(&mut self) {
        assert_eq!(self.remaining, 0);
        self.payloads.clear();
        assert!(self.payloads.is_empty());
        assert!(self.payloads.capacity() >= self.packet_count_max);
    }

    pub fn discard_frame(&mut self) {
        assert!(self.remaining <= self.payloads.len());
        self.payloads.clear();
        self.remaining = 0;
        assert!(self.payloads.is_empty());
        assert!(self.payloads.capacity() >= self.packet_count_max);
    }
}

pub enum VideoRtpDepacketizer {
    Vp8(Vp8Depacketizer),
    Vp9(Vp9Depacketizer),
    H264(H264Depacketizer),
    H265(H265Depacketizer),
    Av1(Av1Depacketizer),
}

impl VideoRtpDepacketizer {
    pub fn new(codec: VideoRtpCodec, payload_lane: DepacketizerPayloadLane) -> Self {
        match codec {
            VideoRtpCodec::Vp8 => Self::Vp8(Vp8Depacketizer::new(payload_lane)),
            VideoRtpCodec::Vp9 => Self::Vp9(Vp9Depacketizer::new(payload_lane)),
            VideoRtpCodec::H264 => Self::H264(H264Depacketizer::new(payload_lane)),
            VideoRtpCodec::H265 => Self::H265(H265Depacketizer::new(payload_lane)),
            VideoRtpCodec::Av1 => Self::Av1(Av1Depacketizer::new(payload_lane)),
        }
    }

    pub fn new_standalone(codec: VideoRtpCodec) -> Self {
        Self::new(codec, DepacketizerPayloadLane::standalone())
    }

    pub fn codec(&self) -> VideoRtpCodec {
        match self {
            Self::Vp8(_) => VideoRtpCodec::Vp8,
            Self::Vp9(_) => VideoRtpCodec::Vp9,
            Self::H264(_) => VideoRtpCodec::H264,
            Self::H265(_) => VideoRtpCodec::H265,
            Self::Av1(_) => VideoRtpCodec::Av1,
        }
    }

    pub fn in_progress(&self) -> bool {
        match self {
            Self::Vp8(inner) => inner.in_progress(),
            Self::Vp9(inner) => inner.in_progress(),
            Self::H264(inner) => inner.in_progress(),
            Self::H265(inner) => inner.in_progress(),
            Self::Av1(inner) => inner.in_progress(),
        }
    }

    pub fn discard(&mut self) {
        match self {
            Self::Vp8(inner) => inner.discard(),
            Self::Vp9(inner) => inner.discard(),
            Self::H264(inner) => inner.discard(),
            Self::H265(inner) => inner.discard(),
            Self::Av1(inner) => inner.discard(),
        }
    }

    pub fn push(
        &mut self,
        sequence: u16,
        marker: bool,
        payload: &Bytes,
    ) -> Result<Option<DepacketizedVideoPayload>, VideoRtpError> {
        match self {
            Self::Vp8(inner) => inner.push(sequence, marker, payload),
            Self::Vp9(inner) => inner.push(sequence, marker, payload),
            Self::H264(inner) => inner.push(sequence, marker, payload),
            Self::H265(inner) => inner.push(sequence, marker, payload),
            Self::Av1(inner) => inner.push(sequence, marker, payload),
        }
    }
}
