// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{
    AUDIO_RED_BLOCK_LEN_MAX, AUDIO_RED_PAYLOAD_LEN_MAX, AUDIO_RED_TIMESTAMP_OFFSET,
    RTP_AUDIO_RED_PAYLOAD_TYPE, RTP_DYNAMIC_PAYLOAD_TYPE_MIN, RTP_PAYLOAD_TYPE_MAX,
    RTP_PROBE_PAYLOAD_TYPE,
};
use bytes::{BufMut, Bytes, BytesMut};

use crate::rtp::VoiceRtpError;
const RED_FOLLOW_BIT: u8 = 0x80;
const RED_PAYLOAD_TYPE_MASK: u8 = 0x7F;
const RED_TIMESTAMP_OFFSET_MAX: u16 = 0x3FFF;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AudioRedPayload {
    pub primary: Bytes,
    pub redundant: Option<Bytes>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct AudioRedLayout {
    primary_offset: usize,
    redundant: Option<(usize, usize)>,
}

#[derive(Debug, Clone, Copy)]
pub(crate) struct BorrowedAudioRedPayload<'a> {
    inner_payload_type: u8,
    primary: &'a [u8],
    redundant: Option<&'a [u8]>,
    encoded_len: usize,
}

impl<'a> BorrowedAudioRedPayload<'a> {
    pub(crate) fn new(
        inner_payload_type: u8,
        primary: &'a [u8],
        redundant: Option<&'a [u8]>,
    ) -> Result<Self, VoiceRtpError> {
        validate_inner_payload_type(inner_payload_type)?;
        validate_primary(primary)?;
        if let Some(redundant) = redundant {
            validate_redundant(redundant)?;
        }
        let header_len = if redundant.is_some() { 5 } else { 1 };
        let redundant_len = redundant.map_or(0, <[u8]>::len);
        let encoded_len = header_len + redundant_len + primary.len();
        if encoded_len > AUDIO_RED_PAYLOAD_LEN_MAX {
            return Err(VoiceRtpError::PayloadTooLarge {
                len: encoded_len,
                limit: AUDIO_RED_PAYLOAD_LEN_MAX,
            });
        }
        assert!(encoded_len >= 2);
        assert!(encoded_len <= AUDIO_RED_PAYLOAD_LEN_MAX);
        Ok(Self {
            inner_payload_type,
            primary,
            redundant,
            encoded_len,
        })
    }

    pub(crate) fn encoded_len(&self) -> usize {
        self.encoded_len
    }

    pub(crate) fn write_to(self, encoded: &mut BytesMut) {
        assert!(!self.primary.is_empty());
        assert!(self.encoded_len <= AUDIO_RED_PAYLOAD_LEN_MAX);
        let initial_len = encoded.len();
        if let Some(redundant) = self.redundant {
            let block_len = u16::try_from(redundant.len())
                .expect("validated redundant audio block length must fit u16");
            encoded.put_u8(RED_FOLLOW_BIT | self.inner_payload_type);
            encoded.put_u8((AUDIO_RED_TIMESTAMP_OFFSET >> 6) as u8);
            encoded.put_u8(
                ((AUDIO_RED_TIMESTAMP_OFFSET & 0x3F) << 2) as u8 | ((block_len >> 8) & 0x03) as u8,
            );
            encoded.put_u8(block_len as u8);
            encoded.put_u8(self.inner_payload_type);
            encoded.put_slice(redundant);
        } else {
            encoded.put_u8(self.inner_payload_type);
        }
        encoded.put_slice(self.primary);
        assert_eq!(encoded.len() - initial_len, self.encoded_len);
    }
}

pub fn build_audio_red(
    inner_payload_type: u8,
    primary: &Bytes,
    previous: Option<&Bytes>,
) -> Result<Bytes, VoiceRtpError> {
    let redundant = previous.map(|previous| previous.as_ref());
    let payload = BorrowedAudioRedPayload::new(inner_payload_type, primary.as_ref(), redundant)?;
    let mut encoded = BytesMut::with_capacity(payload.encoded_len());
    payload.write_to(&mut encoded);
    assert_eq!(encoded.len(), payload.encoded_len());
    Ok(encoded.freeze())
}

pub fn parse_audio_red(
    payload: Bytes,
    expected_inner_payload_type: u8,
) -> Result<AudioRedPayload, VoiceRtpError> {
    let layout = parse_audio_red_layout(&payload, expected_inner_payload_type)?;
    Ok(AudioRedPayload {
        primary: payload.slice(layout.primary_offset..),
        redundant: layout
            .redundant
            .map(|(start, end)| payload.slice(start..end)),
    })
}

pub fn split_audio_red(
    payload: &[u8],
    expected_inner_payload_type: u8,
) -> Result<(&[u8], Option<&[u8]>), VoiceRtpError> {
    let layout = parse_audio_red_layout(payload, expected_inner_payload_type)?;
    Ok((
        &payload[layout.primary_offset..],
        layout.redundant.map(|(start, end)| &payload[start..end]),
    ))
}

pub fn audio_red_inner_payload_type(payload: &[u8]) -> Option<u8> {
    payload.first().map(|first| first & RED_PAYLOAD_TYPE_MASK)
}

pub fn audio_red_primary_offset(
    payload: &[u8],
    expected_inner_payload_type: u8,
) -> Result<usize, VoiceRtpError> {
    parse_audio_red_layout(payload, expected_inner_payload_type).map(|layout| layout.primary_offset)
}

fn parse_audio_red_layout(
    payload: &[u8],
    expected_inner_payload_type: u8,
) -> Result<AudioRedLayout, VoiceRtpError> {
    validate_inner_payload_type(expected_inner_payload_type)?;
    if payload.len() < 2 {
        return Err(VoiceRtpError::PacketTooShort {
            len: payload.len(),
            need: 2,
        });
    }
    if payload.len() > AUDIO_RED_PAYLOAD_LEN_MAX {
        return Err(VoiceRtpError::PayloadTooLarge {
            len: payload.len(),
            limit: AUDIO_RED_PAYLOAD_LEN_MAX,
        });
    }
    let first = payload[0];
    validate_payload_type(first & RED_PAYLOAD_TYPE_MASK, expected_inner_payload_type)?;
    if first & RED_FOLLOW_BIT == 0 {
        return Ok(AudioRedLayout {
            primary_offset: 1,
            redundant: None,
        });
    }
    if payload.len() < 6 {
        return Err(VoiceRtpError::PacketTooShort {
            len: payload.len(),
            need: 6,
        });
    }
    let offset = (u16::from(payload[1]) << 6) | u16::from(payload[2] >> 2);
    if offset != AUDIO_RED_TIMESTAMP_OFFSET {
        return Err(VoiceRtpError::RedTimestampOffset { offset });
    }
    assert!(offset <= RED_TIMESTAMP_OFFSET_MAX);
    let redundant_len = (usize::from(payload[2] & 0x03) << 8) | usize::from(payload[3]);
    if redundant_len == 0 || redundant_len > AUDIO_RED_BLOCK_LEN_MAX {
        return Err(VoiceRtpError::RedBlockLength { len: redundant_len });
    }
    let primary_header = payload[4];
    if primary_header & RED_FOLLOW_BIT != 0 {
        return Err(VoiceRtpError::RedBlockCount);
    }
    validate_payload_type(
        primary_header & RED_PAYLOAD_TYPE_MASK,
        expected_inner_payload_type,
    )?;
    let primary_offset = 5 + redundant_len;
    if payload.len() <= primary_offset {
        return Err(VoiceRtpError::PacketTooShort {
            len: payload.len(),
            need: primary_offset + 1,
        });
    }
    Ok(AudioRedLayout {
        primary_offset,
        redundant: Some((5, primary_offset)),
    })
}

fn validate_primary(block: &[u8]) -> Result<(), VoiceRtpError> {
    if block.is_empty() {
        return Err(VoiceRtpError::EmptyPayload);
    }
    Ok(())
}

fn validate_redundant(block: &[u8]) -> Result<(), VoiceRtpError> {
    validate_primary(block)?;
    if block.len() > AUDIO_RED_BLOCK_LEN_MAX {
        return Err(VoiceRtpError::RedBlockLength { len: block.len() });
    }
    Ok(())
}

fn validate_inner_payload_type(payload_type: u8) -> Result<(), VoiceRtpError> {
    if !(RTP_DYNAMIC_PAYLOAD_TYPE_MIN..=RTP_PAYLOAD_TYPE_MAX).contains(&payload_type) {
        return Err(VoiceRtpError::RedBlockPayloadType { payload_type });
    }
    if payload_type == RTP_PROBE_PAYLOAD_TYPE {
        return Err(VoiceRtpError::RedBlockPayloadType { payload_type });
    }
    if payload_type == RTP_AUDIO_RED_PAYLOAD_TYPE {
        return Err(VoiceRtpError::RedBlockPayloadType { payload_type });
    }
    Ok(())
}

fn validate_payload_type(
    payload_type: u8,
    expected_inner_payload_type: u8,
) -> Result<(), VoiceRtpError> {
    if payload_type != expected_inner_payload_type {
        return Err(VoiceRtpError::RedBlockPayloadType { payload_type });
    }
    Ok(())
}
