// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::media_contract::{
    RTP_HEADER_MIN_LEN, RTP_ONE_BYTE_EXTENSION_PROFILE, RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX,
    RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX, RTP_PAYLOAD_TYPE_MAX, RTP_VERSION,
};

use crate::rtp::VoiceRtpError;
use crate::rtp::packet::{
    RTP_CSRC_COUNT_MAX, RTP_HEADER_ONE_BYTE_EXTENSION_LEN_MAX, RtpCsrcs, RtpFrame,
    RtpOneByteHeaderExtension, validate_rtp_payload_type,
};

pub struct RtpHeaderBytes {
    bytes: [u8; RTP_HEADER_ONE_BYTE_EXTENSION_LEN_MAX],
    len: usize,
}

impl RtpHeaderBytes {
    pub fn as_slice(&self) -> &[u8] {
        &self.bytes[..self.len]
    }

    pub fn len(&self) -> usize {
        self.len
    }

    pub fn is_empty(&self) -> bool {
        self.len == 0
    }
}
pub fn build_rtp_header_bytes_with_extensions(
    frame: &RtpFrame,
    extensions: &[RtpOneByteHeaderExtension],
) -> Result<RtpHeaderBytes, VoiceRtpError> {
    build_rtp_header_bytes_with_csrcs_and_extensions(frame, RtpCsrcs::EMPTY, extensions)
}

pub fn build_rtp_header_bytes_with_csrcs_and_extensions(
    frame: &RtpFrame,
    csrcs: RtpCsrcs,
    extensions: &[RtpOneByteHeaderExtension],
) -> Result<RtpHeaderBytes, VoiceRtpError> {
    validate_rtp_payload_type(frame.payload_type)?;
    if frame.ssrc == 0 {
        return Err(VoiceRtpError::SsrcZero);
    }
    let fixed_header_len = RTP_HEADER_MIN_LEN + csrcs.len() * size_of::<u32>();
    let mut out = RtpHeaderBytes {
        bytes: [0u8; RTP_HEADER_ONE_BYTE_EXTENSION_LEN_MAX],
        len: fixed_header_len,
    };
    write_fixed_header(
        frame,
        csrcs,
        !extensions.is_empty(),
        &mut out.bytes[..fixed_header_len],
    );
    if !extensions.is_empty() {
        write_one_byte_extension_headers(extensions, &mut out)?;
    }
    assert!(out.len >= RTP_HEADER_MIN_LEN);
    assert!(out.len <= RTP_HEADER_ONE_BYTE_EXTENSION_LEN_MAX);
    Ok(out)
}

fn write_fixed_header(frame: &RtpFrame, csrcs: RtpCsrcs, has_extension: bool, out: &mut [u8]) {
    assert_eq!(out.len(), RTP_HEADER_MIN_LEN + csrcs.len() * 4);
    assert!(csrcs.len() <= RTP_CSRC_COUNT_MAX);
    assert!(frame.payload_type != 0);
    assert!(frame.payload_type <= RTP_PAYLOAD_TYPE_MAX);
    assert!(frame.ssrc != 0);
    out[0] =
        (RTP_VERSION << 6) | u8::try_from(csrcs.len()).expect("bounded RTP CSRC count must fit u8");
    if has_extension {
        out[0] |= 0x10;
    }
    out[1] = frame.payload_type & 0x7F;
    if frame.marker {
        out[1] |= 0x80;
    }
    out[2..4].copy_from_slice(&frame.sequence.to_be_bytes());
    out[4..8].copy_from_slice(&frame.timestamp.to_be_bytes());
    out[8..12].copy_from_slice(&frame.ssrc.to_be_bytes());
    for (index, csrc) in csrcs.as_slice().iter().enumerate() {
        let offset = RTP_HEADER_MIN_LEN + index * size_of::<u32>();
        out[offset..offset + size_of::<u32>()].copy_from_slice(&csrc.to_be_bytes());
    }
    assert_eq!(out[0] >> 6, RTP_VERSION);
    assert_eq!(usize::from(out[0] & 0x0F), csrcs.len());
    assert_eq!(out[1] & 0x7F, frame.payload_type);
}

fn write_one_byte_extension_headers(
    extensions: &[RtpOneByteHeaderExtension],
    out: &mut RtpHeaderBytes,
) -> Result<(), VoiceRtpError> {
    let mut ids = 0u16;
    let mut extension_count = 0usize;
    let mut extension_payload_len = 0usize;
    for extensions in extensions {
        for index in 0..extensions.extension_count() {
            extension_count += 1;
            if extension_count > RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX {
                return Err(VoiceRtpError::TooManyRtpHeaderExtensions {
                    len: extension_count,
                    limit: RTP_ONE_BYTE_HEADER_EXTENSIONS_MAX,
                });
            }
            let extension = extensions
                .extension_at(index)
                .expect("bounded RTP extension index");
            let bit = 1u16 << extension.id;
            if ids & bit != 0 {
                return Err(VoiceRtpError::DuplicateRtpHeaderExtensionId { id: extension.id });
            }
            ids |= bit;
            let value_len = extension.value_len();
            if value_len == 0 || value_len > RTP_ONE_BYTE_EXTENSION_VALUE_LEN_MAX {
                return Err(VoiceRtpError::RtpHeaderExtensionLen { len: value_len });
            }
            extension_payload_len += 1 + value_len;
        }
    }
    let extension_words = extension_payload_len.div_ceil(4);
    let extension_len = extension_words * 4;
    let fixed_header_len = out.len;
    let header_len = fixed_header_len + 4 + extension_len;
    if header_len > RTP_HEADER_ONE_BYTE_EXTENSION_LEN_MAX {
        return Err(VoiceRtpError::RtpHeaderExtensionLen {
            len: extension_payload_len,
        });
    }
    out.bytes[fixed_header_len..fixed_header_len + 2]
        .copy_from_slice(&RTP_ONE_BYTE_EXTENSION_PROFILE.to_be_bytes());
    out.bytes[fixed_header_len + 2..fixed_header_len + 4].copy_from_slice(
        &u16::try_from(extension_words)
            .expect("bounded RTP extension word count must fit u16")
            .to_be_bytes(),
    );
    let mut offset = fixed_header_len + 4;
    for extensions in extensions {
        for index in 0..extensions.extension_count() {
            let extension = extensions
                .extension_at(index)
                .expect("bounded RTP extension index");
            let value_len = extension.value_len();
            out.bytes[offset] = (extension.id << 4) | ((extension.len - 1) & 0x0F);
            offset += 1;
            out.bytes[offset..offset + value_len].copy_from_slice(extension.value_slice());
            offset += value_len;
        }
    }
    out.len = header_len;
    assert_eq!(out.len % 4, 0);
    assert!(out.len > RTP_HEADER_MIN_LEN);
    Ok(())
}
