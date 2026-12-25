// SPDX-License-Identifier: AGPL-3.0-or-later

use fluxer_voice_client_core::VideoRtpCodec;
use fluxer_voice_protocol::media_contract::VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX;

const ANNEXB_START_CODE_LEN: usize = 4;
const H264_FORBIDDEN_BIT: u8 = 0x80;
const H264_NAL_TYPE_MASK: u8 = 0x1f;
const H264_IDR_SLICE_TYPE: u8 = 5;
const H265_FORBIDDEN_BIT: u16 = 1 << 15;
const H265_NAL_TYPE_SHIFT: u16 = 9;
const H265_NAL_TYPE_MASK: u16 = 0x3f;
const H265_TEMPORAL_ID_MASK: u16 = 0x07;
const H265_IRAP_TYPE_MIN: u16 = 16;
const H265_IRAP_TYPE_MAX: u16 = 23;
const ANNEXB_NAL_UNIT_COUNT_MAX: usize = VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX / 3 + 1;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AnnexBError {
    Malformed,
    LimitExceeded,
}

pub fn validate_access_unit(input: &[u8], limit: usize) -> Result<usize, AnnexBError> {
    if input.is_empty() {
        return Err(AnnexBError::Malformed);
    }
    if input.len() > limit || input.len() > VOICE_VIDEO_ACCESS_UNIT_BYTES_MAX {
        return Err(AnnexBError::LimitExceeded);
    }
    let Some((first_start, first_len)) = next_start_code(input, 0) else {
        return Err(AnnexBError::Malformed);
    };
    if input[..first_start].iter().any(|byte| *byte != 0) {
        return Err(AnnexBError::Malformed);
    }
    let mut canonical_len = checked_len(0, ANNEXB_START_CODE_LEN, limit)?;
    let mut body_start = first_start + first_len;
    let mut exhausted = false;
    for _ in 0..ANNEXB_NAL_UNIT_COUNT_MAX {
        let Some((next_start, next_len)) = next_start_code(input, body_start) else {
            exhausted = true;
            break;
        };
        let nal_len = next_start - body_start;
        if nal_len < 2 {
            return Err(AnnexBError::Malformed);
        }
        canonical_len = checked_len(canonical_len, nal_len, limit)?;
        canonical_len = checked_len(canonical_len, ANNEXB_START_CODE_LEN, limit)?;
        body_start = next_start + next_len;
    }
    assert!(exhausted);
    let final_nal_len = input.len() - body_start;
    if final_nal_len < 2 {
        return Err(AnnexBError::Malformed);
    }
    canonical_len = checked_len(canonical_len, final_nal_len, limit)?;
    assert!(canonical_len > 0 && canonical_len <= limit);
    Ok(canonical_len)
}

fn checked_len(len: usize, added: usize, limit: usize) -> Result<usize, AnnexBError> {
    let len = len.checked_add(added).ok_or(AnnexBError::LimitExceeded)?;
    if len > limit {
        return Err(AnnexBError::LimitExceeded);
    }
    Ok(len)
}

fn next_start_code(input: &[u8], from: usize) -> Option<(usize, usize)> {
    assert!(from <= input.len());
    (from..input.len()).find_map(|index| {
        let len = start_code_len(input, index);
        (len > 0).then_some((index, len))
    })
}

fn start_code_len(input: &[u8], index: usize) -> usize {
    match input.get(index..) {
        Some([0, 0, 0, 1, ..]) => 4,
        Some([0, 0, 1, ..]) => 3,
        _ => 0,
    }
}

pub fn access_unit_is_keyframe(codec: VideoRtpCodec, access_unit: &[u8]) -> bool {
    assert!(!access_unit.is_empty());
    let Some((first, first_len)) = next_start_code(access_unit, 0) else {
        return nal_is_keyframe(codec, access_unit);
    };
    let mut nal_start = first + first_len;
    for _ in 0..ANNEXB_NAL_UNIT_COUNT_MAX {
        let Some((boundary, code_len)) = next_start_code(access_unit, nal_start) else {
            break;
        };
        if nal_start < boundary && nal_is_keyframe(codec, &access_unit[nal_start..boundary]) {
            return true;
        }
        nal_start = boundary + code_len;
    }
    nal_start < access_unit.len() && nal_is_keyframe(codec, &access_unit[nal_start..])
}

fn nal_is_keyframe(codec: VideoRtpCodec, nal: &[u8]) -> bool {
    match codec {
        VideoRtpCodec::H264 => nal.first().is_some_and(|header| {
            header & H264_FORBIDDEN_BIT == 0 && header & H264_NAL_TYPE_MASK == H264_IDR_SLICE_TYPE
        }),
        VideoRtpCodec::H265 => nal.get(..2).is_some_and(|header| {
            let header = u16::from_be_bytes([header[0], header[1]]);
            let nal_type = (header >> H265_NAL_TYPE_SHIFT) & H265_NAL_TYPE_MASK;
            header & H265_FORBIDDEN_BIT == 0
                && header & H265_TEMPORAL_ID_MASK != 0
                && (H265_IRAP_TYPE_MIN..=H265_IRAP_TYPE_MAX).contains(&nal_type)
        }),
        VideoRtpCodec::Vp8 | VideoRtpCodec::Vp9 | VideoRtpCodec::Av1 => false,
    }
}
