// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::video_rtp::depacketizer_payload_arena::{
    DepacketizerPayloadAdmissionError, DepacketizerPayloadFinalizeError,
    DepacketizerPayloadWriteError,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum VideoRtpError {
    EmptyPayload,
    InvalidPayloadLimit {
        len: usize,
        minimum: usize,
        maximum: usize,
    },
    PayloadTooLarge {
        len: usize,
        limit: usize,
    },
    PacketCountTooLarge {
        count: usize,
        limit: usize,
    },
    PacketizationUnitCountTooLarge {
        count: usize,
        limit: usize,
    },
    DepacketizerPayloadAdmission(DepacketizerPayloadAdmissionError),
    DepacketizerPayloadFinalize(DepacketizerPayloadFinalizeError),
    PacketCountOverflow,
    MalformedPayload,
}

impl core::fmt::Display for VideoRtpError {
    fn fmt(&self, formatter: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        match self {
            Self::EmptyPayload => formatter.write_str("video RTP payload must be non-empty"),
            Self::InvalidPayloadLimit {
                len,
                minimum,
                maximum,
            } => write!(
                formatter,
                "video RTP payload limit {len} is outside {minimum}..={maximum}"
            ),
            Self::PayloadTooLarge { len, limit } => {
                write!(formatter, "video RTP payload length {len} exceeds {limit}")
            }
            Self::PacketCountTooLarge { count, limit } => {
                write!(formatter, "video RTP packet count {count} exceeds {limit}")
            }
            Self::PacketizationUnitCountTooLarge { count, limit } => write!(
                formatter,
                "video RTP packetization unit count {count} exceeds {limit}"
            ),
            Self::DepacketizerPayloadAdmission(error) => write!(formatter, "{error}"),
            Self::DepacketizerPayloadFinalize(error) => write!(formatter, "{error}"),
            Self::PacketCountOverflow => formatter.write_str("video RTP packet count overflowed"),
            Self::MalformedPayload => formatter.write_str("video RTP payload is malformed"),
        }
    }
}

impl std::error::Error for VideoRtpError {}

impl From<DepacketizerPayloadAdmissionError> for VideoRtpError {
    fn from(error: DepacketizerPayloadAdmissionError) -> Self {
        Self::DepacketizerPayloadAdmission(error)
    }
}

impl From<DepacketizerPayloadFinalizeError> for VideoRtpError {
    fn from(error: DepacketizerPayloadFinalizeError) -> Self {
        Self::DepacketizerPayloadFinalize(error)
    }
}

impl From<DepacketizerPayloadWriteError> for VideoRtpError {
    fn from(error: DepacketizerPayloadWriteError) -> Self {
        match error {
            DepacketizerPayloadWriteError::Admission(error) => {
                Self::DepacketizerPayloadAdmission(error)
            }
            DepacketizerPayloadWriteError::Finalize(error) => {
                Self::DepacketizerPayloadFinalize(error)
            }
        }
    }
}
