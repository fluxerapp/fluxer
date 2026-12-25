// SPDX-License-Identifier: AGPL-3.0-or-later

use std::ops::Range;

use bytes::Bytes;

use crate::video_rtp::error::VideoRtpError;
use crate::video_rtp::rtp::validate_packetizer_payload_len_max;

pub(crate) const ANNEX_B_AGGREGATE_NAL_COUNT_MAX: usize = 16;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct AnnexBNalRange {
    start_code_start: usize,
    body_start: usize,
    body_end: usize,
}

impl AnnexBNalRange {
    pub(crate) fn len(self) -> usize {
        self.body_end - self.body_start
    }

    pub(crate) fn bytes(self, data: &[u8]) -> &[u8] {
        assert!(self.body_start < self.body_end);
        assert!(self.body_end <= data.len());
        &data[self.body_start..self.body_end]
    }

    pub(crate) fn body_range(self) -> Range<usize> {
        self.body_start..self.body_end
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) struct AnnexBAggregation {
    first: AnnexBNalRange,
    body_end: usize,
    encoded_len: usize,
    nal_count: usize,
}

impl AnnexBAggregation {
    pub(crate) fn new(first: AnnexBNalRange, header_len: usize) -> Self {
        assert!((1..=2).contains(&header_len));
        assert!(first.start_code_start <= first.body_start);
        assert!(first.len() > 0);
        assert!(u16::try_from(first.len()).is_ok());
        let encoded_len = header_len
            .checked_add(2)
            .and_then(|len| len.checked_add(first.len()))
            .expect("bounded Annex-B aggregate length fits usize");
        Self {
            first,
            body_end: first.body_end,
            encoded_len,
            nal_count: 1,
        }
    }

    pub(crate) fn can_append(self, nal: AnnexBNalRange, payload_len_max: usize) -> bool {
        assert!(self.first.start_code_start < self.first.body_start);
        assert!(self.body_end <= nal.start_code_start);
        if self.nal_count >= ANNEX_B_AGGREGATE_NAL_COUNT_MAX {
            return false;
        }
        let Ok(nal_len) = u16::try_from(nal.len()) else {
            return false;
        };
        self.encoded_len
            .checked_add(2 + usize::from(nal_len))
            .is_some_and(|encoded_len| encoded_len <= payload_len_max)
    }

    pub(crate) fn append(&mut self, nal: AnnexBNalRange, payload_len_max: usize) {
        assert!(self.can_append(nal, payload_len_max));
        self.body_end = nal.body_end;
        self.encoded_len = self
            .encoded_len
            .checked_add(2 + nal.len())
            .expect("bounded Annex-B aggregate length fits usize");
        self.nal_count += 1;
        assert!(self.nal_count <= ANNEX_B_AGGREGATE_NAL_COUNT_MAX);
        assert!(self.encoded_len <= payload_len_max);
    }

    pub(crate) fn first_body_range(self) -> Range<usize> {
        self.first.body_range()
    }

    pub(crate) fn source_range(self) -> Range<usize> {
        self.first.start_code_start..self.body_end
    }

    pub(crate) fn encoded_len(self) -> usize {
        self.encoded_len
    }

    pub(crate) fn nal_count(self) -> usize {
        self.nal_count
    }
}

pub(crate) fn for_each_annex_b_access_unit_nal(
    access_unit: &Bytes,
    payload_len_max: usize,
    access_unit_len_max: usize,
    consume: impl FnMut(AnnexBNalRange) -> Result<(), VideoRtpError>,
) -> Result<(), VideoRtpError> {
    validate_packetizer_payload_len_max(payload_len_max)?;
    if access_unit.is_empty() {
        return Err(VideoRtpError::EmptyPayload);
    }
    if access_unit.len() > access_unit_len_max {
        return Err(VideoRtpError::PayloadTooLarge {
            len: access_unit.len(),
            limit: access_unit_len_max,
        });
    }
    for_each_annex_b_nal(access_unit, consume)
}

pub(crate) fn for_each_annex_b_nal(
    data: &[u8],
    mut consume: impl FnMut(AnnexBNalRange) -> Result<(), VideoRtpError>,
) -> Result<(), VideoRtpError> {
    let Some((first_boundary, first_code_len)) = find_start_code(data, 0) else {
        return consume(AnnexBNalRange {
            start_code_start: 0,
            body_start: 0,
            body_end: data.len(),
        });
    };
    if data[..first_boundary].iter().any(|byte| *byte != 0) {
        return Err(VideoRtpError::MalformedPayload);
    }
    let mut start_code_start = first_boundary;
    let mut body_start = first_boundary + first_code_len;
    loop {
        let Some((next_boundary, next_code_len)) = find_start_code(data, body_start) else {
            let body_end = trim_trailing_zero_bytes(data, body_start, data.len());
            consume(validated_nal_range(start_code_start, body_start, body_end)?)?;
            return Ok(());
        };
        let body_end = trim_trailing_zero_bytes(data, body_start, next_boundary);
        consume(validated_nal_range(start_code_start, body_start, body_end)?)?;
        start_code_start = next_boundary;
        body_start = next_boundary + next_code_len;
    }
}

fn validated_nal_range(
    start_code_start: usize,
    body_start: usize,
    body_end: usize,
) -> Result<AnnexBNalRange, VideoRtpError> {
    if body_start == body_end {
        return Err(VideoRtpError::MalformedPayload);
    }
    Ok(AnnexBNalRange {
        start_code_start,
        body_start,
        body_end,
    })
}

fn trim_trailing_zero_bytes(data: &[u8], start: usize, mut end: usize) -> usize {
    while end > start && data[end - 1] == 0 {
        end -= 1;
    }
    end
}

fn find_start_code(input: &[u8], mut index: usize) -> Option<(usize, usize)> {
    while index + 3 <= input.len() {
        if input[index] == 0 && input[index + 1] == 0 {
            if input[index + 2] == 1 {
                return Some((index, 3));
            }
            if index + 4 <= input.len() && input[index + 2] == 0 && input[index + 3] == 1 {
                return Some((index, 4));
            }
        }
        index += 1;
    }
    None
}
