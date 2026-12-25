// SPDX-License-Identifier: AGPL-3.0-or-later

use super::Resolution;
use super::bits::BitReader;
use super::dave_trailer::read_leb128;

pub const AV1_OBU_SEQUENCE_HEADER: u8 = 1;
pub const AV1_OBU_TEMPORAL_DELIMITER: u8 = 2;
pub const AV1_OBU_TILE_LIST: u8 = 8;
pub const AV1_OBU_PADDING: u8 = 15;
const OBU_FORBIDDEN_BIT: u8 = 0x80;
const OBU_EXTENSION_BIT: u8 = 0x04;
const OBU_HAS_SIZE_BIT: u8 = 0x02;
const OBU_TYPE_MASK: u8 = 0x78;
const OBU_TYPE_SHIFT: u8 = 3;
const OBU_SIZE_LEB128_BYTES_MAX: usize = 8;

pub(crate) const fn obu_type(header: u8) -> u8 {
    (header & OBU_TYPE_MASK) >> OBU_TYPE_SHIFT
}

pub(crate) const fn has_extension(header: u8) -> bool {
    header & OBU_EXTENSION_BIT != 0
}

pub(crate) const fn header_len(header: u8) -> usize {
    if has_extension(header) { 2 } else { 1 }
}

pub(crate) const fn is_dropped_by_receivers(obu_type: u8) -> bool {
    matches!(
        obu_type,
        AV1_OBU_TEMPORAL_DELIMITER | AV1_OBU_TILE_LIST | AV1_OBU_PADDING
    )
}

pub(crate) const fn temporal_id(extension: u8) -> u8 {
    extension >> 5
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct ObuLayout {
    pub(crate) header: u8,
    pub(crate) extension: Option<u8>,
    pub(crate) header_len: usize,
    pub(crate) inline_size_len: usize,
    pub(crate) payload_len: usize,
}

pub(crate) fn obu_layout(head: &[u8], element_len: usize) -> Option<ObuLayout> {
    let header = *head.first()?;
    if header & OBU_FORBIDDEN_BIT != 0 {
        return None;
    }
    let header_len = header_len(header);
    let extension = if has_extension(header) {
        Some(*head.get(1)?)
    } else {
        None
    };
    if element_len < header_len {
        return None;
    }
    if header & OBU_HAS_SIZE_BIT == 0 {
        return Some(ObuLayout {
            header,
            extension,
            header_len,
            inline_size_len: 0,
            payload_len: element_len - header_len,
        });
    }
    let size_bytes = head.get(header_len..)?;
    let (payload_len, inline_size_len) =
        read_leb128(&size_bytes[..size_bytes.len().min(OBU_SIZE_LEB128_BYTES_MAX)])?;
    let payload_len = usize::try_from(payload_len).ok()?;
    if header_len + inline_size_len + payload_len != element_len {
        return None;
    }
    Some(ObuLayout {
        header,
        extension,
        header_len,
        inline_size_len,
        payload_len,
    })
}

pub(crate) fn sequence_header_resolution(payload: &[u8]) -> Option<Resolution> {
    let mut bits = BitReader::plain(payload);
    bits.skip(4)?;
    if bits.flag()? {
        bits.skip(5)?;
    } else {
        let timing_info = bits.flag()?;
        let mut decoder_model_info = false;
        let mut buffer_delay_bits = 0;
        if timing_info {
            bits.skip(64)?;
            if bits.flag()? {
                bits.uvlc()?;
            }
            decoder_model_info = bits.flag()?;
            if decoder_model_info {
                buffer_delay_bits = bits.bits(5)? + 1;
                bits.skip(32 + 5 + 5)?;
            }
        }
        let initial_display_delay = bits.flag()?;
        let operating_points = bits.bits(5)? + 1;
        for _ in 0..operating_points {
            bits.skip(12)?;
            if bits.bits(5)? > 7 {
                bits.skip(1)?;
            }
            if decoder_model_info && bits.flag()? {
                bits.skip(2 * buffer_delay_bits + 1)?;
            }
            if initial_display_delay && bits.flag()? {
                bits.skip(4)?;
            }
        }
    }
    let width_bits = bits.bits(4)? + 1;
    let height_bits = bits.bits(4)? + 1;
    let width = u64::from(bits.bits(width_bits)?) + 1;
    let height = u64::from(bits.bits(height_bits)?) + 1;
    Resolution::checked(width, height)
}
