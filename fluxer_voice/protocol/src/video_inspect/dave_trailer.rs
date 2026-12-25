// SPDX-License-Identifier: AGPL-3.0-or-later

pub const DAVE_MAGIC_MARKER: [u8; 2] = [0xfa, 0xfa];
pub const DAVE_TAG_BYTES: usize = 16;
pub const DAVE_TRANSFORM_PADDING_BYTES: usize = 64;
pub const DAVE_SUPPLEMENTAL_BYTES_MIN: usize = DAVE_TAG_BYTES + 1 + DAVE_MAGIC_MARKER.len();
pub const DAVE_SUPPLEMENTAL_BYTES_MAX: usize =
    DAVE_SUPPLEMENTAL_BYTES_MIN + DAVE_TRANSFORM_PADDING_BYTES;
pub const DAVE_TRUNCATED_NONCE_LEB128_BYTES_MAX: usize = 5;
pub const DAVE_OUTBOUND_CLEAR_RANGES_MAX: usize =
    (DAVE_TRANSFORM_PADDING_BYTES - DAVE_TRUNCATED_NONCE_LEB128_BYTES_MAX) / 2;
pub const DAVE_INBOUND_CLEAR_RANGES_MAX: usize = DAVE_TRANSFORM_PADDING_BYTES / 2;
const LEB128_BYTES_MAX: usize = 10;

const _: () = assert!(DAVE_OUTBOUND_CLEAR_RANGES_MAX == 29);
const _: () = assert!(DAVE_SUPPLEMENTAL_BYTES_MAX == 83);

#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub struct ClearRange {
    pub offset: u32,
    pub len: u32,
}

impl ClearRange {
    pub const fn end(self) -> u64 {
        self.offset as u64 + self.len as u64
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct ClearRanges {
    ranges: [ClearRange; DAVE_INBOUND_CLEAR_RANGES_MAX],
    len: u8,
}

impl Default for ClearRanges {
    fn default() -> Self {
        Self::new()
    }
}

impl ClearRanges {
    pub const fn new() -> Self {
        Self {
            ranges: [ClearRange { offset: 0, len: 0 }; DAVE_INBOUND_CLEAR_RANGES_MAX],
            len: 0,
        }
    }

    pub fn as_slice(&self) -> &[ClearRange] {
        &self.ranges[..usize::from(self.len)]
    }

    pub const fn is_empty(&self) -> bool {
        self.len == 0
    }

    pub fn clear(&mut self) {
        self.len = 0;
    }

    pub fn clear_bytes(&self) -> u64 {
        self.as_slice()
            .iter()
            .map(|range| u64::from(range.len))
            .sum()
    }

    fn push_raw(&mut self, range: ClearRange) -> bool {
        let Some(slot) = self.ranges.get_mut(usize::from(self.len)) else {
            return false;
        };
        *slot = range;
        self.len += 1;
        true
    }

    pub(crate) fn add_outbound(&mut self, offset: u64, len: u64) -> bool {
        let (Ok(offset), Ok(len)) = (u32::try_from(offset), u32::try_from(len)) else {
            return false;
        };
        if let Some(last) = self.as_slice().last().copied()
            && last.end() == u64::from(offset)
        {
            let Some(merged) = last.len.checked_add(len) else {
                return false;
            };
            self.ranges[usize::from(self.len) - 1].len = merged;
            return true;
        }
        if usize::from(self.len) >= DAVE_OUTBOUND_CLEAR_RANGES_MAX {
            return false;
        }
        self.push_raw(ClearRange { offset, len })
    }

    pub fn contains(&self, offset: u64, len: u64) -> bool {
        len == 0
            || self
                .as_slice()
                .iter()
                .any(|range| u64::from(range.offset) <= offset && offset + len <= range.end())
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct DaveTrailer {
    pub supplemental_bytes: u8,
    pub nonce: u32,
    pub tag: [u8; DAVE_TAG_BYTES],
    pub ranges: ClearRanges,
    pub body_len: usize,
}

pub fn parse_dave_trailer(tail: &[u8], frame_len: usize) -> Option<DaveTrailer> {
    if frame_len < DAVE_SUPPLEMENTAL_BYTES_MIN || tail.len() > frame_len {
        return None;
    }
    let marker_at = tail.len().checked_sub(DAVE_MAGIC_MARKER.len())?;
    if tail[marker_at..] != DAVE_MAGIC_MARKER {
        return None;
    }
    let size_at = marker_at.checked_sub(1)?;
    let supplemental = usize::from(tail[size_at]);
    if supplemental > frame_len
        || !(DAVE_SUPPLEMENTAL_BYTES_MIN..=DAVE_SUPPLEMENTAL_BYTES_MAX).contains(&supplemental)
    {
        return None;
    }
    let body_len = frame_len - supplemental;
    if body_len == 0 {
        return None;
    }
    let start = tail.len().checked_sub(supplemental)?;
    let supplemental_bytes = &tail[start..size_at];
    let mut tag = [0u8; DAVE_TAG_BYTES];
    tag.copy_from_slice(&supplemental_bytes[..DAVE_TAG_BYTES]);
    let mut rest = &supplemental_bytes[DAVE_TAG_BYTES..];
    let (nonce, nonce_len) = read_leb128(rest)?;
    if nonce_len > DAVE_TRUNCATED_NONCE_LEB128_BYTES_MAX
        || nonce_len != leb128_size(nonce)
        || nonce > u64::from(u32::MAX)
    {
        return None;
    }
    rest = &rest[nonce_len..];
    let mut ranges = ClearRanges::new();
    while !rest.is_empty() {
        let (offset, offset_len) = read_canonical(rest)?;
        rest = &rest[offset_len..];
        let (len, len_len) = read_canonical(rest)?;
        rest = &rest[len_len..];
        let range = ClearRange {
            offset: u32::try_from(offset).ok()?,
            len: u32::try_from(len).ok()?,
        };
        if !ranges.push_raw(range) {
            return None;
        }
    }
    if !ranges_valid(ranges.as_slice(), body_len) {
        return None;
    }
    Some(DaveTrailer {
        supplemental_bytes: u8::try_from(supplemental).ok()?,
        nonce: u32::try_from(nonce).ok()?,
        tag,
        ranges,
        body_len,
    })
}

fn ranges_valid(ranges: &[ClearRange], body_len: usize) -> bool {
    for (index, range) in ranges.iter().enumerate() {
        if range.len == 0 {
            return false;
        }
        let next = ranges.get(index + 1);
        let max_end = next.map_or(body_len as u64, |next| u64::from(next.offset));
        if range.end() > max_end || (next.is_some() && range.end() == max_end) {
            return false;
        }
    }
    true
}

fn read_canonical(bytes: &[u8]) -> Option<(u64, usize)> {
    read_leb128(bytes).filter(|(value, len)| *len == leb128_size(*value))
}

pub(crate) fn read_leb128(bytes: &[u8]) -> Option<(u64, usize)> {
    let mut value = 0u64;
    for (index, &byte) in bytes.iter().take(LEB128_BYTES_MAX - 1).enumerate() {
        value |= u64::from(byte & 0x7f) << (7 * index);
        if byte & 0x80 == 0 {
            return Some((value, index + 1));
        }
    }
    let last = *bytes.get(LEB128_BYTES_MAX - 1)?;
    (last <= 1).then(|| (value | u64::from(last) << 63, LEB128_BYTES_MAX))
}

pub(crate) const fn leb128_size(mut value: u64) -> usize {
    let mut size = 1;
    while value >= 0x80 {
        size += 1;
        value >>= 7;
    }
    size
}
