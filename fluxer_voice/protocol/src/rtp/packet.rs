// SPDX-License-Identifier: AGPL-3.0-or-later

pub use crate::media_contract::{RTP_CSRC_COUNT_MAX, RTP_HEADER_ONE_BYTE_EXTENSION_LEN_MAX};
use crate::media_contract::{
    RTP_HEADER_MIN_LEN, RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX, RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX,
    RTP_PAYLOAD_TYPE_MAX,
};
use bytes::{Buf, Bytes};

use crate::rtp::VoiceRtpError;

pub const RTP_TWO_BYTE_EXTENSION_PROFILE: u16 = 0x1000;

pub const RTP_ONE_BYTE_EXTENSION_ID_MIN: u8 = 1;

pub const RTP_ONE_BYTE_EXTENSION_ID_MAX: u8 = 14;

pub const RTP_MEDIA_PAYLOAD_LEN_MAX: usize = 64 * 1024;

pub const RTX_ORIGINAL_SEQUENCE_LEN: usize = 2;

pub const RTP_PROTOCOL_CASE_NAME: &str = "rtp-v2";

#[derive(Clone, Copy, Debug, Eq, Hash, Ord, PartialEq, PartialOrd)]
pub struct RtpProtocolBound {
    pub case_name: &'static str,
    pub value: u64,
    pub unit: &'static str,
}

pub const RTP_PROTOCOL_BOUNDS: &[RtpProtocolBound] = &[
    RtpProtocolBound {
        case_name: "header-minimum",
        value: RTP_HEADER_MIN_LEN as u64,
        unit: "bytes",
    },
    RtpProtocolBound {
        case_name: "csrc-count-maximum",
        value: RTP_CSRC_COUNT_MAX as u64,
        unit: "entries",
    },
    RtpProtocolBound {
        case_name: "header-extensions-maximum",
        value: RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX as u64,
        unit: "entries",
    },
    RtpProtocolBound {
        case_name: "media-payload-maximum",
        value: RTP_MEDIA_PAYLOAD_LEN_MAX as u64,
        unit: "bytes",
    },
];

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct RtpFrame {
    pub payload_type: u8,
    pub sequence: u16,
    pub timestamp: u32,
    pub ssrc: u32,
    pub marker: bool,
    pub header_extension: Option<RtpOneByteHeaderExtension>,
    pub payload: Bytes,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RtpHeaderView {
    pub payload_type: u8,
    pub sequence: u16,
    pub timestamp: u32,
    pub ssrc: u32,
    pub marker: bool,
    pub padding: bool,
    pub csrcs: RtpCsrcs,
    pub header_extension: Option<RtpOneByteHeaderExtension>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RtpCsrcs {
    values: [u32; RTP_CSRC_COUNT_MAX],
    len: u8,
}

impl RtpCsrcs {
    pub const EMPTY: Self = Self {
        values: [0; RTP_CSRC_COUNT_MAX],
        len: 0,
    };

    pub fn new(values: &[u32]) -> Result<Self, VoiceRtpError> {
        if values.len() > RTP_CSRC_COUNT_MAX {
            return Err(VoiceRtpError::TooManyRtpCsrcs {
                len: values.len(),
                limit: RTP_CSRC_COUNT_MAX,
            });
        }
        let mut csrcs = Self::EMPTY;
        csrcs.values[..values.len()].copy_from_slice(values);
        csrcs.len = u8::try_from(values.len()).expect("bounded RTP CSRC count must fit u8");
        assert_eq!(csrcs.as_slice(), values);
        assert!(csrcs.len() <= RTP_CSRC_COUNT_MAX);
        Ok(csrcs)
    }

    pub fn as_slice(&self) -> &[u32] {
        let len = usize::from(self.len);
        assert!(len <= RTP_CSRC_COUNT_MAX);
        assert!(len <= self.values.len());
        &self.values[..len]
    }

    pub fn len(&self) -> usize {
        usize::from(self.len)
    }

    pub fn is_empty(&self) -> bool {
        self.len == 0
    }
}

impl Default for RtpCsrcs {
    fn default() -> Self {
        Self::EMPTY
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct RtpOneByteHeaderExtension {
    pub id: u8,
    pub(super) len: u8,
    pub(super) value: [u8; RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX],
    pub(super) additional: [RtpOneByteHeaderExtensionValue; RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX - 1],
    pub(super) additional_len: u8,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct RtpOneByteHeaderExtensionValue {
    pub(super) id: u8,
    pub(super) len: u8,
    pub(super) value: [u8; RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX],
}

impl RtpOneByteHeaderExtensionValue {
    pub(super) const EMPTY: Self = Self {
        id: 0,
        len: 0,
        value: [0; RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX],
    };
}

pub fn validate_rtp_payload_type(payload_type: u8) -> Result<(), VoiceRtpError> {
    if payload_type == 0 {
        return Err(VoiceRtpError::PayloadTypeZero);
    }
    if payload_type > RTP_PAYLOAD_TYPE_MAX {
        return Err(VoiceRtpError::PayloadTypeOutOfRange { payload_type });
    }
    assert!(payload_type > 0);
    assert!(payload_type <= RTP_PAYLOAD_TYPE_MAX);
    Ok(())
}

pub fn rtp_media_payload_len(payload: &[u8], padding: bool) -> Result<usize, VoiceRtpError> {
    if !padding {
        return Ok(payload.len());
    }
    let Some(&padding_len) = payload.last() else {
        return Err(VoiceRtpError::Unmarshal);
    };
    let padding_len = usize::from(padding_len);
    if padding_len == 0 {
        return Err(VoiceRtpError::Unmarshal);
    }
    if padding_len > payload.len() {
        return Err(VoiceRtpError::Unmarshal);
    }
    let media_len = payload.len() - padding_len;
    assert!(media_len < payload.len());
    assert!(padding_len <= payload.len());
    Ok(media_len)
}

pub fn restore_rtx_frame(
    frame: &RtpFrame,
    media_ssrc: u32,
    media_payload_type: u8,
) -> Result<RtpFrame, VoiceRtpError> {
    if media_ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    validate_rtp_payload_type(media_payload_type)?;
    if frame.payload.len() < RTX_ORIGINAL_SEQUENCE_LEN {
        return Err(VoiceRtpError::PacketTooShort {
            len: frame.payload.len(),
            need: RTX_ORIGINAL_SEQUENCE_LEN,
        });
    }
    if frame.payload.len() == RTX_ORIGINAL_SEQUENCE_LEN {
        return Err(VoiceRtpError::EmptyPayload);
    }
    assert!(media_ssrc != 0);
    assert!(frame.payload.len() > RTX_ORIGINAL_SEQUENCE_LEN);
    let mut cursor = frame.payload.clone();
    let sequence = cursor.get_u16();
    Ok(RtpFrame {
        payload_type: media_payload_type,
        sequence,
        timestamp: frame.timestamp,
        ssrc: media_ssrc,
        marker: frame.marker,
        header_extension: frame.header_extension,
        payload: frame.payload.slice(RTX_ORIGINAL_SEQUENCE_LEN..),
    })
}
