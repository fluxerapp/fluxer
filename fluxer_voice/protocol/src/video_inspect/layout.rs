// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::video_rtp::codec::VideoRtpCodec;
use crate::video_rtp::vp8::parse_vp8_payload_descriptor;
use crate::video_rtp::vp9::parse_vp9_payload_descriptor;

use super::dave_trailer::read_leb128;

const H264_FORBIDDEN_BIT: u8 = 0x80;
const H264_REFERENCE_MASK: u8 = 0x60;
const H264_TYPE_MASK: u8 = 0x1f;
const H264_STAP_A: u8 = 24;
const H264_FU_A: u8 = 28;
const H26X_LENGTH_BYTES: usize = 2;
const FU_START: u8 = 0x80;
const FU_END: u8 = 0x40;
const H264_FU_RESERVED: u8 = 0x20;
const H265_FORBIDDEN_BIT: u8 = 0x80;
const H265_SINGLE_MAX: u8 = 47;
const H265_AP: u8 = 48;
const H265_FU: u8 = 49;
const H265_FU_TYPE_MASK: u8 = 0x3f;
const AV1_Z: u8 = 0x80;
const AV1_Y: u8 = 0x40;
const AV1_W_MASK: u8 = 0x30;
const AV1_W_SHIFT: u8 = 4;
const AV1_N: u8 = 0x08;
const AV1_RESERVED_MASK: u8 = 0x07;
const AV1_ELEMENT_LENGTH_BYTES_MAX: usize = 8;

pub(crate) trait UnitSink {
    fn begin_unit(&mut self, header: &[u8]);
    fn unit_bytes(&mut self, bytes: &[u8]);
    fn end_unit(&mut self);
    fn frame_bytes(&mut self, bytes: &[u8]);
    fn malformed(&mut self);
    fn declared_vp9(&mut self, predicted: bool, temporal_id: Option<u8>);
    fn declared_vp8(&mut self, temporal_id: Option<u8>);
}

#[derive(Clone, Copy, Debug, Default)]
pub(crate) struct PacketWalker {
    h264_fragment: Option<u8>,
    h265_fragment: Option<[u8; 2]>,
    av1_open: bool,
    packets: usize,
}

impl PacketWalker {
    pub(crate) fn push(&mut self, codec: VideoRtpCodec, payload: &[u8], sink: &mut impl UnitSink) {
        self.packets += 1;
        let parsed = match codec {
            VideoRtpCodec::Vp8 => push_vp8(payload, self.packets == 1, sink),
            VideoRtpCodec::Vp9 => push_vp9(payload, self.packets == 1, sink),
            VideoRtpCodec::H264 => self.push_h264(payload, sink),
            VideoRtpCodec::H265 => self.push_h265(payload, sink),
            VideoRtpCodec::Av1 => self.push_av1(payload, sink),
        };
        if parsed.is_none() {
            sink.malformed();
        }
    }

    pub(crate) fn finish(&mut self, sink: &mut impl UnitSink) {
        if self.packets == 0
            || self.h264_fragment.is_some()
            || self.h265_fragment.is_some()
            || self.av1_open
        {
            sink.malformed();
        }
    }

    fn push_h264(&mut self, payload: &[u8], sink: &mut impl UnitSink) -> Option<()> {
        let header = *payload.first()?;
        if header & H264_FORBIDDEN_BIT != 0 {
            return None;
        }
        match header & H264_TYPE_MASK {
            1..=23 => {
                if self.h264_fragment.is_some() || payload.len() < 2 {
                    return None;
                }
                sink.begin_unit(&payload[..1]);
                sink.unit_bytes(&payload[1..]);
                sink.end_unit();
                Some(())
            }
            H264_STAP_A => {
                if self.h264_fragment.is_some() {
                    return None;
                }
                let mut highest_reference = 0;
                let mut count = 0;
                for nal in aggregated_units(&payload[1..]) {
                    let nal = nal?;
                    if nal.len() < 2 || nal[0] & H264_FORBIDDEN_BIT != 0 {
                        return None;
                    }
                    if !(1..=23).contains(&(nal[0] & H264_TYPE_MASK)) {
                        return None;
                    }
                    highest_reference = u8::max(highest_reference, nal[0] & H264_REFERENCE_MASK);
                    sink.begin_unit(&nal[..1]);
                    sink.unit_bytes(&nal[1..]);
                    sink.end_unit();
                    count += 1;
                }
                (count > 0 && header & H264_REFERENCE_MASK == highest_reference).then_some(())
            }
            H264_FU_A => {
                let fragment = *payload.get(1)?;
                let body = payload.get(2..).filter(|body| !body.is_empty())?;
                let nal_type = fragment & H264_TYPE_MASK;
                let start = fragment & FU_START != 0;
                let end = fragment & FU_END != 0;
                if fragment & H264_FU_RESERVED != 0 || !(1..=23).contains(&nal_type) {
                    return None;
                }
                let nal_header = (header & H264_REFERENCE_MASK) | nal_type;
                if start {
                    if end || self.h264_fragment.is_some() {
                        return None;
                    }
                    sink.begin_unit(&[nal_header]);
                } else if self.h264_fragment != Some(nal_header) {
                    return None;
                }
                sink.unit_bytes(body);
                if end {
                    sink.end_unit();
                    self.h264_fragment = None;
                } else {
                    self.h264_fragment = Some(nal_header);
                }
                Some(())
            }
            _ => None,
        }
    }

    fn push_h265(&mut self, payload: &[u8], sink: &mut impl UnitSink) -> Option<()> {
        let header: [u8; 2] = payload.get(..2)?.try_into().ok()?;
        if header[0] & H265_FORBIDDEN_BIT != 0 {
            return None;
        }
        match (header[0] >> 1) & 0x3f {
            0..=H265_SINGLE_MAX => {
                if self.h265_fragment.is_some() || payload.len() < 3 {
                    return None;
                }
                sink.begin_unit(&header);
                sink.unit_bytes(&payload[2..]);
                sink.end_unit();
                Some(())
            }
            H265_AP => {
                if self.h265_fragment.is_some() {
                    return None;
                }
                let mut count = 0;
                for nal in aggregated_units(&payload[2..]) {
                    let nal = nal?;
                    if nal.len() < 3 || nal[0] & H265_FORBIDDEN_BIT != 0 {
                        return None;
                    }
                    if (nal[0] >> 1) & 0x3f > H265_SINGLE_MAX {
                        return None;
                    }
                    sink.begin_unit(&nal[..2]);
                    sink.unit_bytes(&nal[2..]);
                    sink.end_unit();
                    count += 1;
                }
                (count > 0).then_some(())
            }
            H265_FU => {
                let fragment = *payload.get(2)?;
                let body = payload.get(3..).filter(|body| !body.is_empty())?;
                let nal_type = fragment & H265_FU_TYPE_MASK;
                if nal_type > H265_SINGLE_MAX {
                    return None;
                }
                let nal_header = [(header[0] & 0x81) | (nal_type << 1), header[1]];
                let start = fragment & FU_START != 0;
                let end = fragment & FU_END != 0;
                if start {
                    if end || self.h265_fragment.is_some() {
                        return None;
                    }
                    sink.begin_unit(&nal_header);
                } else if self.h265_fragment != Some(nal_header) {
                    return None;
                }
                sink.unit_bytes(body);
                if end {
                    sink.end_unit();
                    self.h265_fragment = None;
                } else {
                    self.h265_fragment = Some(nal_header);
                }
                Some(())
            }
            _ => None,
        }
    }

    fn push_av1(&mut self, payload: &[u8], sink: &mut impl UnitSink) -> Option<()> {
        let aggregation = *payload.first()?;
        if aggregation & AV1_RESERVED_MASK != 0 {
            return None;
        }
        let continuation = aggregation & AV1_Z != 0;
        let continues = aggregation & AV1_Y != 0;
        if aggregation & AV1_N != 0 && (continuation || self.packets != 1) {
            return None;
        }
        if continuation != self.av1_open {
            return None;
        }
        let count = usize::from((aggregation & AV1_W_MASK) >> AV1_W_SHIFT);
        let body = &payload[1..];
        let mut offset = 0;
        let mut index = 0;
        while offset < body.len() {
            let last_without_length = count != 0 && index + 1 == count;
            let length = if last_without_length {
                body.len() - offset
            } else {
                let bytes = &body[offset..body.len().min(offset + AV1_ELEMENT_LENGTH_BYTES_MAX)];
                let (length, used) = read_leb128(bytes)?;
                offset += used;
                usize::try_from(length).ok()?
            };
            let end = offset.checked_add(length)?;
            let element = body
                .get(offset..end)
                .filter(|element| !element.is_empty())?;
            if !(index == 0 && continuation) {
                if self.av1_open {
                    return None;
                }
                sink.begin_unit(&[]);
            }
            sink.unit_bytes(element);
            offset = end;
            index += 1;
            let more = if count == 0 {
                offset < body.len()
            } else {
                index < count
            };
            if !more && continues {
                self.av1_open = true;
            } else {
                self.av1_open = false;
                sink.end_unit();
            }
            if count != 0 && index == count {
                break;
            }
        }
        (offset == body.len() && index > 0 && (count == 0 || index == count)).then_some(())
    }
}

fn push_vp8(payload: &[u8], first: bool, sink: &mut impl UnitSink) -> Option<()> {
    let descriptor = parse_vp8_payload_descriptor(payload)?;
    if first {
        sink.declared_vp8(descriptor.temporal_id);
    }
    sink.frame_bytes(&payload[descriptor.payload_offset..]);
    Some(())
}

fn push_vp9(payload: &[u8], first: bool, sink: &mut impl UnitSink) -> Option<()> {
    let descriptor = parse_vp9_payload_descriptor(payload)?;
    if first {
        if !descriptor.begins_frame {
            return None;
        }
        sink.declared_vp9(descriptor.predicted, descriptor.temporal_id);
    }
    sink.frame_bytes(&payload[descriptor.payload_offset..]);
    Some(())
}

pub(crate) fn aggregated_units(body: &[u8]) -> impl Iterator<Item = Option<&[u8]>> {
    let mut offset = 0;
    let mut failed = false;
    std::iter::from_fn(move || {
        if failed || offset >= body.len() {
            return None;
        }
        let unit = body
            .get(offset..offset + H26X_LENGTH_BYTES)
            .map(|length| usize::from(u16::from_be_bytes([length[0], length[1]])))
            .and_then(|length| {
                let start = offset + H26X_LENGTH_BYTES;
                body.get(start..start + length)
                    .map(|unit| (unit, start + length))
            });
        match unit {
            Some((unit, next)) => {
                offset = next;
                Some(Some(unit))
            }
            None => {
                failed = true;
                Some(None)
            }
        }
    })
}
