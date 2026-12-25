// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::video_rtp::codec::VideoRtpCodec;
use crate::video_rtp::vp8::parse_vp8_payload_descriptor;
use crate::video_rtp::vp9::parse_vp9_payload_descriptor;

use super::layout::aggregated_units;
use super::{av1_obu, h264, h265, vp8};

const H264_STAP_A: u8 = 24;
const H264_FU_A: u8 = 28;
const H265_AP: u8 = 48;
const H265_FU: u8 = 49;
const FU_START: u8 = 0x80;
const AV1_Z: u8 = 0x80;
const AV1_W_MASK: u8 = 0x30;
const AV1_W_SHIFT: u8 = 4;
const AV1_ELEMENT_LENGTH_BYTES_MAX: usize = 8;

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub enum KeyframeKind {
    Key,
    Delta,
    Unknown,
}

impl KeyframeKind {
    fn combine(self, other: Self) -> Self {
        match (self, other) {
            (Self::Key, _) | (_, Self::Key) => Self::Key,
            (Self::Delta, _) | (_, Self::Delta) => Self::Delta,
            _ => Self::Unknown,
        }
    }
}

pub fn packet_keyframe_kind(codec: VideoRtpCodec, payload: &[u8]) -> KeyframeKind {
    let kind = match codec {
        VideoRtpCodec::Vp8 => vp8_kind(payload),
        VideoRtpCodec::Vp9 => parse_vp9_payload_descriptor(payload)
            .filter(|descriptor| descriptor.begins_frame)
            .map(|descriptor| {
                if descriptor.predicted {
                    KeyframeKind::Delta
                } else {
                    KeyframeKind::Key
                }
            }),
        VideoRtpCodec::H264 => h264_kind(payload),
        VideoRtpCodec::H265 => h265_kind(payload),
        VideoRtpCodec::Av1 => av1_kind(payload),
    };
    kind.unwrap_or(KeyframeKind::Unknown)
}

fn vp8_kind(payload: &[u8]) -> Option<KeyframeKind> {
    let descriptor = parse_vp8_payload_descriptor(payload)?;
    if !descriptor.starts_partition || descriptor.partition_id != 0 {
        return None;
    }
    let first = *payload.get(descriptor.payload_offset)?;
    Some(if vp8::is_keyframe(first) {
        KeyframeKind::Key
    } else {
        KeyframeKind::Delta
    })
}

fn h264_nal(nal_type: u8) -> KeyframeKind {
    match nal_type {
        h264::H264_NAL_IDR => KeyframeKind::Key,
        h264::H264_NAL_SLICE => KeyframeKind::Delta,
        _ => KeyframeKind::Unknown,
    }
}

fn h264_kind(payload: &[u8]) -> Option<KeyframeKind> {
    let header = *payload.first()?;
    Some(match h264::nal_type(header) {
        H264_STAP_A => aggregated_units(&payload[1..])
            .map_while(|unit| unit.and_then(|unit| unit.first().copied()))
            .fold(KeyframeKind::Unknown, |kind, header| {
                kind.combine(h264_nal(h264::nal_type(header)))
            }),
        H264_FU_A => h264_nal(h264::nal_type(*payload.get(1)?)),
        nal_type => h264_nal(nal_type),
    })
}

fn h265_nal(nal_type: u8) -> KeyframeKind {
    if h265::is_irap(nal_type) {
        KeyframeKind::Key
    } else if h265::is_vcl(nal_type) {
        KeyframeKind::Delta
    } else {
        KeyframeKind::Unknown
    }
}

fn h265_kind(payload: &[u8]) -> Option<KeyframeKind> {
    let header = *payload.first()?;
    payload.get(1)?;
    Some(match h265::nal_type(header) {
        H265_AP => aggregated_units(&payload[2..])
            .map_while(|unit| unit.and_then(|unit| unit.first().copied()))
            .fold(KeyframeKind::Unknown, |kind, header| {
                kind.combine(h265_nal(h265::nal_type(header)))
            }),
        H265_FU => {
            let fragment = *payload.get(2)?;
            if fragment & FU_START == 0 && !h265::is_vcl(fragment & 0x3f) {
                KeyframeKind::Unknown
            } else {
                h265_nal(fragment & 0x3f)
            }
        }
        nal_type => h265_nal(nal_type),
    })
}

pub(crate) fn av1_starting_obu_headers(
    payload: &[u8],
) -> impl Iterator<Item = (u8, Option<u8>)> + '_ {
    let aggregation = payload.first().copied().unwrap_or(0);
    let continuation = aggregation & AV1_Z != 0;
    let count = usize::from((aggregation & AV1_W_MASK) >> AV1_W_SHIFT);
    let body = payload.get(1..).unwrap_or(&[]);
    let mut offset = 0usize;
    let mut index = 0usize;
    std::iter::from_fn(move || {
        while offset < body.len() {
            let last_without_length = count != 0 && index + 1 == count;
            let length = if last_without_length {
                body.len() - offset
            } else {
                let bytes = &body[offset..body.len().min(offset + AV1_ELEMENT_LENGTH_BYTES_MAX)];
                let (length, used) = super::dave_trailer::read_leb128(bytes)?;
                offset += used;
                usize::try_from(length).ok()?
            };
            let element = body.get(offset..offset.checked_add(length)?)?;
            offset += length;
            let starts = !(index == 0 && continuation);
            index += 1;
            if count != 0 && index > count {
                return None;
            }
            if starts {
                let header = *element.first()?;
                let extension = av1_obu::has_extension(header)
                    .then(|| element.get(1).copied())
                    .flatten();
                return Some((header, extension));
            }
        }
        None
    })
}

fn av1_kind(payload: &[u8]) -> Option<KeyframeKind> {
    let sequence_header = av1_starting_obu_headers(payload)
        .any(|(header, _)| av1_obu::obu_type(header) == av1_obu::AV1_OBU_SEQUENCE_HEADER);
    Some(if sequence_header {
        KeyframeKind::Key
    } else {
        KeyframeKind::Unknown
    })
}
