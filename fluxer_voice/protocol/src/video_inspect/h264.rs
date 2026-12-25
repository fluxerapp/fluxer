// SPDX-License-Identifier: AGPL-3.0-or-later

use super::Resolution;
use super::bits::BitReader;

pub const H264_NAL_SLICE: u8 = 1;
pub const H264_NAL_IDR: u8 = 5;
pub const H264_NAL_SEI: u8 = 6;
pub const H264_NAL_SPS: u8 = 7;
pub const H264_NAL_PPS: u8 = 8;
pub const H264_NAL_AUD: u8 = 9;
pub const H264_SPS_IDS: usize = 32;
pub const H264_PPS_IDS: usize = 256;
const HIGH_PROFILES: [u32; 9] = [100, 110, 122, 244, 44, 83, 86, 118, 128];
const PLAIN_PROFILES: [u32; 3] = [66, 77, 88];
const MACROBLOCK: u64 = 16;
const EMULATION_PREVENTION_BYTE: u8 = 0x03;
const PPS_COVER_VALUES: u32 = 3;
const PPS_COVER_ZERO_BITS_MAX: u32 = 32;

pub(crate) const fn nal_type(header: u8) -> u8 {
    header & 0x1f
}

pub(crate) const fn nal_ref_idc(header: u8) -> u8 {
    (header >> 5) & 0x03
}

pub(crate) const fn is_vcl(nal_type: u8) -> bool {
    matches!(nal_type, H264_NAL_SLICE | H264_NAL_IDR)
}

pub(crate) const fn is_parameter_set(nal_type: u8) -> bool {
    matches!(nal_type, H264_NAL_SPS | H264_NAL_PPS)
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct H264Sps {
    pub(crate) id: u8,
    pub(crate) resolution: Resolution,
}

pub(crate) fn parse_sps(rbsp: &[u8]) -> Option<H264Sps> {
    let mut bits = BitReader::rbsp(rbsp);
    let profile_idc = bits.bits(8)?;
    bits.skip(16)?;
    let id = bits.ue_max(H264_SPS_IDS as u32 - 1)?;
    let mut chroma_format_idc = 1;
    let mut separate_colour_plane = false;
    let high = HIGH_PROFILES.contains(&profile_idc);
    if !high && !PLAIN_PROFILES.contains(&profile_idc) {
        return None;
    }
    if high {
        chroma_format_idc = bits.ue_max(3)?;
        if chroma_format_idc == 3 {
            separate_colour_plane = bits.flag()?;
        }
        bits.ue_max(6)?;
        bits.ue_max(6)?;
        bits.skip(1)?;
        if bits.flag()? {
            let lists = if chroma_format_idc == 3 { 12 } else { 8 };
            for index in 0..lists {
                if bits.flag()? {
                    skip_scaling_list(&mut bits, if index < 6 { 16 } else { 64 })?;
                }
            }
        }
    }
    bits.ue_max(12)?;
    match bits.ue_max(2)? {
        0 => {
            bits.ue_max(12)?;
        }
        1 => {
            bits.skip(1)?;
            bits.se()?;
            bits.se()?;
            for _ in 0..bits.ue_max(255)? {
                bits.se()?;
            }
        }
        _ => {}
    }
    bits.ue_max(32)?;
    bits.skip(1)?;
    let width_mbs = u64::from(bits.ue_max(1_023)?) + 1;
    let height_map_units = u64::from(bits.ue_max(1_023)?) + 1;
    let frame_mbs_only = bits.flag()?;
    if !frame_mbs_only {
        bits.skip(1)?;
    }
    bits.skip(1)?;
    let crop = if bits.flag()? {
        [bits.ue()?, bits.ue()?, bits.ue()?, bits.ue()?].map(u64::from)
    } else {
        [0; 4]
    };
    let field_factor = if frame_mbs_only { 1 } else { 2 };
    let (crop_x, crop_y) = if separate_colour_plane || chroma_format_idc == 0 {
        (1, field_factor)
    } else {
        let sub_width = if chroma_format_idc == 3 { 1 } else { 2 };
        let sub_height = if chroma_format_idc == 1 { 2 } else { 1 };
        (sub_width, sub_height * field_factor)
    };
    let coded_width = MACROBLOCK * width_mbs;
    let coded_height = MACROBLOCK * field_factor * height_map_units;
    let width = coded_width.checked_sub(crop_x * (crop[0] + crop[1]))?;
    let height = coded_height.checked_sub(crop_y * (crop[2] + crop[3]))?;
    Some(H264Sps {
        id: u8::try_from(id).ok()?,
        resolution: Resolution::checked(width, height)?,
    })
}

fn skip_scaling_list(bits: &mut BitReader<'_>, size: usize) -> Option<()> {
    let mut last = 8i64;
    let mut next = 8i64;
    for _ in 0..size {
        if next != 0 {
            let delta = bits.se()?;
            if !(-128..=127).contains(&delta) {
                return None;
            }
            next = (last + delta + 256) % 256;
        }
        if next != 0 {
            last = next;
        }
    }
    Some(())
}

pub(crate) fn parse_pps(rbsp: &[u8]) -> Option<(u8, u8)> {
    let mut bits = BitReader::rbsp(rbsp);
    let pps = bits.ue_max(H264_PPS_IDS as u32 - 1)?;
    let sps = bits.ue_max(H264_SPS_IDS as u32 - 1)?;
    Some((u8::try_from(pps).ok()?, u8::try_from(sps).ok()?))
}

pub(crate) fn slice_pps_id(rbsp: &[u8]) -> Option<u8> {
    let mut bits = BitReader::rbsp(rbsp);
    bits.ue()?;
    bits.ue_max(9)?;
    u8::try_from(bits.ue_max(H264_PPS_IDS as u32 - 1)?).ok()
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) enum PpsCover {
    Bytes(usize),
    Fail,
    NeedMore,
}

pub(crate) fn bytes_covering_pps(payload: &[u8], size_remaining: usize) -> PpsCover {
    let mut bit_index = 0usize;
    let mut zero_bits = 0u32;
    let mut parsed = 0u32;
    while bit_index < size_remaining * 8 && parsed < PPS_COVER_VALUES {
        let bit = bit_index % 8;
        let byte_index = bit_index / 8;
        let Some(&byte) = payload.get(byte_index) else {
            return PpsCover::NeedMore;
        };
        if bit == 0
            && byte_index >= 2
            && byte == EMULATION_PREVENTION_BYTE
            && payload[byte_index - 1] == 0
            && payload[byte_index - 2] == 0
        {
            bit_index += 8;
            continue;
        }
        if byte & (1 << (7 - bit)) == 0 {
            zero_bits += 1;
            bit_index += 1;
            if zero_bits >= PPS_COVER_ZERO_BITS_MAX {
                return PpsCover::Fail;
            }
        } else {
            parsed += 1;
            bit_index += 1 + zero_bits as usize;
            zero_bits = 0;
        }
    }
    let covered = bit_index / 8 + 1;
    if covered > usize::from(u16::MAX) {
        PpsCover::Fail
    } else {
        PpsCover::Bytes(covered)
    }
}
