// SPDX-License-Identifier: AGPL-3.0-or-later

use super::Resolution;
use super::bits::BitReader;

const FRAME_MARKER: u32 = 0b10;
const SYNC_CODE: u32 = 0x49_83_42;
const COLOR_SPACE_RGB: u32 = 7;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub(crate) struct Vp9Header {
    pub(crate) keyframe: bool,
    pub(crate) resolution: Option<Resolution>,
}

pub(crate) fn parse_uncompressed_header(frame: &[u8]) -> Option<Vp9Header> {
    let mut bits = BitReader::plain(frame);
    if bits.bits(2)? != FRAME_MARKER {
        return None;
    }
    let profile = bits.bits(1)? | (bits.bits(1)? << 1);
    if profile == 3 && bits.flag()? {
        return None;
    }
    if bits.flag()? {
        return Some(Vp9Header {
            keyframe: false,
            resolution: None,
        });
    }
    let keyframe = !bits.flag()?;
    bits.skip(2)?;
    if !keyframe {
        return Some(Vp9Header {
            keyframe,
            resolution: None,
        });
    }
    if bits.bits(24)? != SYNC_CODE {
        return None;
    }
    if profile >= 2 {
        bits.skip(1)?;
    }
    let color_space = bits.bits(3)?;
    if color_space != COLOR_SPACE_RGB {
        bits.skip(1)?;
        if profile == 1 || profile == 3 {
            bits.skip(2)?;
            if bits.flag()? {
                return None;
            }
        }
    } else if profile == 1 || profile == 3 {
        if bits.flag()? {
            return None;
        }
    } else {
        return None;
    }
    let width = u64::from(bits.bits(16)?) + 1;
    let height = u64::from(bits.bits(16)?) + 1;
    Some(Vp9Header {
        keyframe,
        resolution: Resolution::checked(width, height),
    })
}
