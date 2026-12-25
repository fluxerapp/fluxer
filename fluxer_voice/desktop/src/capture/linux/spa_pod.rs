// SPDX-License-Identifier: AGPL-3.0-or-later

use super::formats::modifier_from_spa;

pub const SPA_TYPE_LONG: u32 = 5;
pub const SPA_TYPE_OBJECT: u32 = 15;
pub const SPA_TYPE_CHOICE: u32 = 19;
pub const SPA_CHOICE_NONE: u32 = 0;
pub const SPA_CHOICE_ENUM: u32 = 3;
pub const SPA_POD_PROP_FLAG_MANDATORY: u32 = 1 << 3;
pub const SPA_POD_PROP_FLAG_DONT_FIXATE: u32 = 1 << 4;
pub const SPA_FORMAT_VIDEO_MODIFIER: u32 = 0x0002_0002;
pub const OFFERED_MODIFIERS_MAX: usize = 256;

const POD_HEADER_BYTES: usize = 8;
const OBJECT_BODY_BYTES: usize = 8;
const PROP_HEADER_BYTES: usize = 8;
const CHOICE_BODY_BYTES: usize = 16;
const LONG_BYTES: usize = 8;
const POD_ALIGN: usize = 8;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ModifierState {
    Absent,
    Fixed(u64),
    Unfixed(Vec<u64>),
}

fn read_u32(bytes: &[u8], offset: usize) -> Option<u32> {
    let end = offset.checked_add(4)?;
    Some(u32::from_ne_bytes(bytes.get(offset..end)?.try_into().ok()?))
}

fn read_i64(bytes: &[u8], offset: usize) -> Option<i64> {
    let end = offset.checked_add(LONG_BYTES)?;
    Some(i64::from_ne_bytes(bytes.get(offset..end)?.try_into().ok()?))
}

fn round_up(value: usize) -> Option<usize> {
    Some(value.checked_add(POD_ALIGN - 1)? & !(POD_ALIGN - 1))
}

fn choice_values(body: &[u8]) -> Option<(u32, Vec<u64>)> {
    let choice_type = read_u32(body, 0)?;
    let child_size = usize::try_from(read_u32(body, 8)?).ok()?;
    let child_type = read_u32(body, 12)?;
    if child_type != SPA_TYPE_LONG || child_size != LONG_BYTES {
        return None;
    }
    let values_bytes = body.len().checked_sub(CHOICE_BODY_BYTES)?;
    let count = (values_bytes / LONG_BYTES).min(OFFERED_MODIFIERS_MAX);
    if count == 0 {
        return None;
    }
    let mut values = Vec::with_capacity(count);
    for index in 0..count {
        let value = read_i64(body, CHOICE_BODY_BYTES + index * LONG_BYTES)?;
        let modifier = modifier_from_spa(value);
        if !values.contains(&modifier) {
            values.push(modifier);
        }
    }
    Some((choice_type, values))
}

fn property_state(flags: u32, value_type: u32, body: &[u8]) -> Option<ModifierState> {
    match value_type {
        SPA_TYPE_LONG if body.len() >= LONG_BYTES => {
            Some(ModifierState::Fixed(modifier_from_spa(read_i64(body, 0)?)))
        }
        SPA_TYPE_CHOICE => {
            let (choice_type, values) = choice_values(body)?;
            if flags & SPA_POD_PROP_FLAG_DONT_FIXATE != 0 {
                return match choice_type {
                    SPA_CHOICE_NONE | SPA_CHOICE_ENUM => Some(ModifierState::Unfixed(values)),
                    _ => None,
                };
            }
            match choice_type {
                SPA_CHOICE_NONE => Some(ModifierState::Fixed(values[0])),
                _ => None,
            }
        }
        _ => None,
    }
}

pub fn modifier_state(pod: &[u8]) -> Option<ModifierState> {
    let size = usize::try_from(read_u32(pod, 0)?).ok()?;
    if read_u32(pod, 4)? != SPA_TYPE_OBJECT || size < OBJECT_BODY_BYTES {
        return None;
    }
    let end = POD_HEADER_BYTES.checked_add(size)?;
    if end > pod.len() {
        return None;
    }
    let mut offset = POD_HEADER_BYTES + OBJECT_BODY_BYTES;
    let mut state = ModifierState::Absent;
    while offset + PROP_HEADER_BYTES + POD_HEADER_BYTES <= end {
        let key = read_u32(pod, offset)?;
        let flags = read_u32(pod, offset + 4)?;
        let value_size = usize::try_from(read_u32(pod, offset + PROP_HEADER_BYTES)?).ok()?;
        let value_type = read_u32(pod, offset + PROP_HEADER_BYTES + 4)?;
        let body_start = offset + PROP_HEADER_BYTES + POD_HEADER_BYTES;
        let body_end = body_start.checked_add(value_size)?;
        if body_end > end {
            return None;
        }
        if key == SPA_FORMAT_VIDEO_MODIFIER {
            if state != ModifierState::Absent {
                return None;
            }
            state = property_state(flags, value_type, &pod[body_start..body_end])?;
        }
        offset =
            offset.checked_add(round_up(PROP_HEADER_BYTES + POD_HEADER_BYTES + value_size)?)?;
    }
    Some(state)
}
