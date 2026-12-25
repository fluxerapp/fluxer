// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{RTP_HEADER_MIN_LEN, RTP_ONE_BYTE_EXTENSION_PROFILE, RTP_VERSION};
use crate::rtp::VoiceRtpError;
use crate::rtp::packet::{
    RTP_CSRC_COUNT_MAX, RTP_TWO_BYTE_EXTENSION_PROFILE, RtpCsrcs, RtpHeaderView,
    RtpOneByteHeaderExtension, validate_rtp_payload_type,
};

const RTP_TWO_BYTE_EXTENSION_PROFILE_MASK: u16 = 0xFFF0;

fn parsed_header_len(packet: &[u8]) -> Result<usize, VoiceRtpError> {
    if packet.len() < RTP_HEADER_MIN_LEN {
        return Err(VoiceRtpError::PacketTooShort {
            len: packet.len(),
            need: RTP_HEADER_MIN_LEN,
        });
    }
    if packet[0] >> 6 != RTP_VERSION {
        return Err(VoiceRtpError::Unmarshal);
    }
    let cc = usize::from(packet[0] & 0x0F);
    let extension = packet[0] & 0x10 != 0;
    let mut offset = RTP_HEADER_MIN_LEN + cc * 4;
    if offset > packet.len() {
        return Err(VoiceRtpError::Unmarshal);
    }
    if !extension {
        return Ok(offset);
    }
    if offset + 4 > packet.len() {
        return Err(VoiceRtpError::Unmarshal);
    }
    let profile = u16::from_be_bytes([packet[offset], packet[offset + 1]]);
    let ext_words = u16::from_be_bytes([packet[offset + 2], packet[offset + 3]]) as usize;
    offset += 4;
    let ext_len = ext_words * 4;
    let Some(ext_end) = offset.checked_add(ext_len) else {
        return Err(VoiceRtpError::Unmarshal);
    };
    if ext_end > packet.len() {
        return Err(VoiceRtpError::Unmarshal);
    }
    let bounded = if profile == RTP_ONE_BYTE_EXTENSION_PROFILE {
        one_byte_extension_is_bounded(packet, offset, ext_end)
    } else if profile & RTP_TWO_BYTE_EXTENSION_PROFILE_MASK == RTP_TWO_BYTE_EXTENSION_PROFILE {
        two_byte_extension_is_bounded(packet, offset, ext_end)
    } else {
        true
    };
    if !bounded {
        return Err(VoiceRtpError::Unmarshal);
    }
    Ok(ext_end)
}

fn one_byte_extension_is_bounded(packet: &[u8], mut offset: usize, end: usize) -> bool {
    assert!(end <= packet.len());
    while offset < end {
        let b = packet[offset];
        offset += 1;
        if b == 0x00 {
            continue;
        }
        if b >> 4 == 0x0F {
            break;
        }
        let len = usize::from((b & 0x0F) + 1);
        let Some(next) = offset.checked_add(len) else {
            return false;
        };
        if next > end {
            return false;
        }
        offset = next;
    }
    true
}

fn two_byte_extension_is_bounded(packet: &[u8], mut offset: usize, end: usize) -> bool {
    assert!(end <= packet.len());
    while offset < end {
        let b = packet[offset];
        offset += 1;
        if b == 0x00 {
            continue;
        }
        if offset >= end {
            return false;
        }
        let len = usize::from(packet[offset]);
        offset += 1;
        let Some(next) = offset.checked_add(len) else {
            return false;
        };
        if next > end {
            return false;
        }
        offset = next;
    }
    true
}

pub fn parse_header_view(packet: &[u8]) -> Result<(RtpHeaderView, usize), VoiceRtpError> {
    let header_len = parsed_header_len(packet)?;
    assert!(header_len >= RTP_HEADER_MIN_LEN);
    assert!(header_len <= packet.len());
    let payload_type = packet[1] & 0x7F;
    validate_rtp_payload_type(payload_type)?;
    let ssrc = u32::from_be_bytes([packet[8], packet[9], packet[10], packet[11]]);
    if ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    Ok((
        RtpHeaderView {
            payload_type,
            sequence: u16::from_be_bytes([packet[2], packet[3]]),
            timestamp: u32::from_be_bytes([packet[4], packet[5], packet[6], packet[7]]),
            ssrc,
            marker: packet[1] & 0x80 != 0,
            padding: packet[0] & 0x20 != 0,
            csrcs: parse_csrcs(packet),
            header_extension: parse_one_byte_header_extension_at(packet, header_len)?,
        },
        header_len,
    ))
}

fn parse_csrcs(packet: &[u8]) -> RtpCsrcs {
    assert!(packet.len() >= RTP_HEADER_MIN_LEN);
    let count = usize::from(packet[0] & 0x0F);
    assert!(count <= RTP_CSRC_COUNT_MAX);
    let end = RTP_HEADER_MIN_LEN + count * size_of::<u32>();
    assert!(end <= packet.len());
    let mut values = [0u32; RTP_CSRC_COUNT_MAX];
    for (index, value) in values[..count].iter_mut().enumerate() {
        let offset = RTP_HEADER_MIN_LEN + index * size_of::<u32>();
        *value = u32::from_be_bytes([
            packet[offset],
            packet[offset + 1],
            packet[offset + 2],
            packet[offset + 3],
        ]);
    }
    RtpCsrcs::new(&values[..count]).expect("RTP CSRC count is encoded in four bits")
}

fn parse_one_byte_header_extension_at(
    packet: &[u8],
    header_len: usize,
) -> Result<Option<RtpOneByteHeaderExtension>, VoiceRtpError> {
    assert!(header_len >= RTP_HEADER_MIN_LEN);
    assert!(header_len <= packet.len());
    if packet[0] & 0x10 == 0 {
        return Ok(None);
    }
    let cc = usize::from(packet[0] & 0x0F);
    let offset = RTP_HEADER_MIN_LEN + cc * 4;
    if offset + 4 > header_len {
        return Err(VoiceRtpError::Unmarshal);
    }
    let profile = u16::from_be_bytes([packet[offset], packet[offset + 1]]);
    if profile != RTP_ONE_BYTE_EXTENSION_PROFILE {
        return Ok(None);
    }
    parse_first_one_byte_extension(packet, offset + 4, header_len)
}

fn parse_first_one_byte_extension(
    packet: &[u8],
    mut offset: usize,
    end: usize,
) -> Result<Option<RtpOneByteHeaderExtension>, VoiceRtpError> {
    assert!(offset <= end);
    assert!(end <= packet.len());
    let mut extensions: Option<RtpOneByteHeaderExtension> = None;
    while offset < end {
        let b = packet[offset];
        offset += 1;
        if b == 0x00 {
            continue;
        }
        let id = b >> 4;
        if id == 0x0F {
            break;
        }
        let len = usize::from((b & 0x0F) + 1);
        let next = offset.checked_add(len).ok_or(VoiceRtpError::Unmarshal)?;
        if next > end {
            return Err(VoiceRtpError::Unmarshal);
        }
        let extension = RtpOneByteHeaderExtension::new(id, &packet[offset..next])?;
        extensions = Some(match extensions {
            Some(current) => current.append(extension)?,
            None => extension,
        });
        offset = next;
    }
    Ok(extensions)
}
