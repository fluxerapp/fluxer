// SPDX-License-Identifier: AGPL-3.0-or-later

use bytes::BytesMut;
use fluxer_voice_protocol::quic::framing::{
    CONTROL_FRAME_LEN_MAX, ControlMessage, FramingError, try_decode_control_framed,
};

pub(crate) struct ControlReader {
    buffer: BytesMut,
}

impl ControlReader {
    pub(crate) fn new() -> Self {
        Self {
            buffer: BytesMut::with_capacity(CONTROL_FRAME_LEN_MAX),
        }
    }

    pub(crate) fn extend(&mut self, chunk: &[u8]) -> Result<usize, FramingError> {
        assert!(self.buffer.len() <= CONTROL_FRAME_LEN_MAX);
        let available = CONTROL_FRAME_LEN_MAX - self.buffer.len();
        if available == 0 {
            return Err(FramingError::FrameTooLarge {
                len: self.buffer.len(),
                limit: CONTROL_FRAME_LEN_MAX,
            });
        }
        let taken = available.min(chunk.len());
        self.buffer.extend_from_slice(&chunk[..taken]);
        Ok(taken)
    }

    pub(crate) fn next_message(&mut self) -> Result<Option<ControlMessage>, FramingError> {
        try_decode_control_framed(&mut self.buffer)
    }

    pub(crate) fn clear(&mut self) {
        self.buffer.clear();
    }
}
