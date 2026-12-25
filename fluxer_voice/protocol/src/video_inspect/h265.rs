// SPDX-License-Identifier: AGPL-3.0-or-later

use super::Resolution;
use super::bits::BitReader;

pub const H265_NAL_VPS: u8 = 32;
pub const H265_NAL_SPS: u8 = 33;
pub const H265_NAL_PPS: u8 = 34;
pub const H265_NAL_VCL_CUTOFF: u8 = 32;
pub const H265_NAL_IRAP_FIRST: u8 = 16;
pub const H265_NAL_IRAP_LAST: u8 = 21;
pub const H265_SPS_IDS: usize = 16;
pub const H265_PPS_IDS: usize = 64;
const PROFILE_BITS: u32 = 88;
const LEVEL_BITS: u32 = 8;
const SUB_LAYERS_MAX: u32 = 8;

pub(crate) const fn nal_type(header: u8) -> u8 {
    (header >> 1) & 0x3f
}

pub(crate) const fn temporal_id(header: [u8; 2]) -> Option<u8> {
    match header[1] & 0x07 {
        0 => None,
        plus_one => Some(plus_one - 1),
    }
}

pub(crate) const fn is_vcl(nal_type: u8) -> bool {
    nal_type < H265_NAL_VCL_CUTOFF
}

pub(crate) const fn is_irap(nal_type: u8) -> bool {
    nal_type >= H265_NAL_IRAP_FIRST && nal_type <= H265_NAL_IRAP_LAST
}

pub(crate) const fn is_parameter_set(nal_type: u8) -> bool {
    matches!(nal_type, H265_NAL_VPS | H265_NAL_SPS | H265_NAL_PPS)
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct H265Sps {
    pub(crate) id: u8,
    pub(crate) resolution: Resolution,
}

pub(crate) fn parse_sps(rbsp: &[u8]) -> Option<H265Sps> {
    let mut bits = BitReader::rbsp(rbsp);
    bits.skip(4)?;
    let sub_layers = bits.bits(3)?;
    if sub_layers >= SUB_LAYERS_MAX - 1 {
        return None;
    }
    bits.skip(1)?;
    skip_profile_tier_level(&mut bits, sub_layers)?;
    let id = bits.ue_max(H265_SPS_IDS as u32 - 1)?;
    let chroma_format_idc = bits.ue_max(3)?;
    let separate_colour_plane = chroma_format_idc == 3 && bits.flag()?;
    let coded_width = u64::from(bits.ue()?);
    let coded_height = u64::from(bits.ue()?);
    let window = if bits.flag()? {
        [bits.ue()?, bits.ue()?, bits.ue()?, bits.ue()?].map(u64::from)
    } else {
        [0; 4]
    };
    let (sub_width, sub_height) = match (separate_colour_plane, chroma_format_idc) {
        (false, 1) => (2, 2),
        (false, 2) => (2, 1),
        _ => (1, 1),
    };
    let width = coded_width.checked_sub(sub_width * (window[0] + window[1]))?;
    let height = coded_height.checked_sub(sub_height * (window[2] + window[3]))?;
    Some(H265Sps {
        id: u8::try_from(id).ok()?,
        resolution: Resolution::checked(width, height)?,
    })
}

fn skip_profile_tier_level(bits: &mut BitReader<'_>, sub_layers: u32) -> Option<()> {
    bits.skip(PROFILE_BITS + LEVEL_BITS)?;
    let mut present = [(false, false); SUB_LAYERS_MAX as usize];
    for flags in present.iter_mut().take(sub_layers as usize) {
        *flags = (bits.flag()?, bits.flag()?);
    }
    if sub_layers > 0 {
        bits.skip(2 * (SUB_LAYERS_MAX - sub_layers))?;
    }
    for &(profile, level) in present.iter().take(sub_layers as usize) {
        if profile {
            bits.skip(PROFILE_BITS)?;
        }
        if level {
            bits.skip(LEVEL_BITS)?;
        }
    }
    Some(())
}

pub(crate) fn parse_pps(rbsp: &[u8]) -> Option<(u8, u8)> {
    let mut bits = BitReader::rbsp(rbsp);
    let pps = bits.ue_max(H265_PPS_IDS as u32 - 1)?;
    let sps = bits.ue_max(H265_SPS_IDS as u32 - 1)?;
    Some((u8::try_from(pps).ok()?, u8::try_from(sps).ok()?))
}

pub(crate) fn slice_pps_id(nal_type: u8, rbsp: &[u8]) -> Option<u8> {
    let mut bits = BitReader::rbsp(rbsp);
    bits.skip(1)?;
    if (H265_NAL_IRAP_FIRST..=23).contains(&nal_type) {
        bits.skip(1)?;
    }
    u8::try_from(bits.ue_max(H265_PPS_IDS as u32 - 1)?).ok()
}
