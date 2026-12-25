// SPDX-License-Identifier: AGPL-3.0-or-later

use super::Resolution;

pub const VP8_KEYFRAME_CLEAR_BYTES: usize = 10;
pub const VP8_DELTA_FRAME_CLEAR_BYTES: usize = 1;
const VP8_START_CODE: [u8; 3] = [0x9d, 0x01, 0x2a];
const VP8_DIMENSION_MASK: u16 = 0x3fff;

pub(crate) const fn is_keyframe(first: u8) -> bool {
    first & 0x01 == 0
}

pub(crate) fn keyframe_resolution(frame: &[u8]) -> Option<Resolution> {
    let header = frame.get(..VP8_KEYFRAME_CLEAR_BYTES)?;
    if !is_keyframe(header[0]) || header[3..6] != VP8_START_CODE {
        return None;
    }
    let width = u16::from_le_bytes([header[6], header[7]]) & VP8_DIMENSION_MASK;
    let height = u16::from_le_bytes([header[8], header[9]]) & VP8_DIMENSION_MASK;
    Resolution::checked(u64::from(width), u64::from(height))
}
