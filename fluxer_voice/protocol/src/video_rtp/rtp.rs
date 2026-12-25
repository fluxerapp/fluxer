// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::video_rtp::error::VideoRtpError;

pub const RTP_PAYLOAD_LEN_MAX: usize = 1400;
pub const RTP_PACKETIZER_PAYLOAD_LEN_MIN: usize = 64;

pub fn validate_packetizer_payload_len_max(payload_len_max: usize) -> Result<(), VideoRtpError> {
    if !(RTP_PACKETIZER_PAYLOAD_LEN_MIN..=RTP_PAYLOAD_LEN_MAX).contains(&payload_len_max) {
        return Err(VideoRtpError::InvalidPayloadLimit {
            len: payload_len_max,
            minimum: RTP_PACKETIZER_PAYLOAD_LEN_MIN,
            maximum: RTP_PAYLOAD_LEN_MAX,
        });
    }
    Ok(())
}
