// SPDX-License-Identifier: AGPL-3.0-or-later

use bytes::{Buf, BufMut, BytesMut};
use serde::Serialize;
use serde::de::DeserializeOwned;

use super::LinkWireError;

pub const LINK_FRAME_PREFIX_BYTES: usize = 4;
pub const LINK_CONTROL_FRAME_BYTES_MAX: usize = 4 * 1024 * 1024 + 64 * 1024;
pub const LINK_SNAPSHOT_BYTES_MAX: u64 = 64 * 1024 * 1024;
pub const LINK_STREAM_SNAPSHOT: u8 = 0x10;
pub const LINK_STREAM_KEYFRAME: u8 = 0x11;
pub const LINK_SNAPSHOT_HEADER_BYTES: usize = 1 + 4 + 2 + 8;
pub const LINK_KEYFRAME_HEADER_BYTES: usize = 1 + 4 + 4 + 4;
pub const LINK_DECODE_DEPTH_MAX: usize = 32;

pub fn link_encode<T: Serialize>(message: &T) -> Result<Vec<u8>, LinkWireError> {
    rmp_serde::to_vec_named(message).map_err(LinkWireError::malformed)
}

pub fn link_decode<T: DeserializeOwned>(bytes: &[u8]) -> Result<T, LinkWireError> {
    let mut deserializer = rmp_serde::Deserializer::new(std::io::Cursor::new(bytes));
    deserializer.set_max_depth(LINK_DECODE_DEPTH_MAX);
    let value = T::deserialize(&mut deserializer).map_err(LinkWireError::malformed)?;
    if deserializer.position() == bytes.len() as u64 {
        Ok(value)
    } else {
        Err(LinkWireError::Malformed("trailing bytes".to_owned()))
    }
}

pub fn link_frame<T: Serialize>(message: &T) -> Result<Vec<u8>, LinkWireError> {
    let body = link_encode(message)?;
    if body.len() > LINK_CONTROL_FRAME_BYTES_MAX {
        return Err(LinkWireError::TooLarge(body.len() as u64));
    }
    let mut frame = Vec::with_capacity(LINK_FRAME_PREFIX_BYTES + body.len());
    frame.put_u32(u32::try_from(body.len()).expect("the frame bound fits in u32"));
    frame.extend_from_slice(&body);
    Ok(frame)
}

#[derive(Default)]
pub struct LinkFrameDecoder {
    buffer: BytesMut,
}

impl LinkFrameDecoder {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn buffered_len(&self) -> usize {
        self.buffer.len()
    }

    pub fn extend_from_slice(&mut self, chunk: &[u8]) -> Result<(), LinkWireError> {
        let bound = LINK_FRAME_PREFIX_BYTES + LINK_CONTROL_FRAME_BYTES_MAX;
        if self.buffer.len() + chunk.len() > 2 * bound {
            return Err(LinkWireError::TooLarge(
                (self.buffer.len() + chunk.len()) as u64,
            ));
        }
        self.buffer.extend_from_slice(chunk);
        Ok(())
    }

    pub fn next_frame<T: DeserializeOwned>(&mut self) -> Result<Option<T>, LinkWireError> {
        if self.buffer.len() < LINK_FRAME_PREFIX_BYTES {
            return Ok(None);
        }
        let len = u32::from_be_bytes(
            self.buffer[..LINK_FRAME_PREFIX_BYTES]
                .try_into()
                .expect("the prefix is four bytes"),
        ) as usize;
        if len > LINK_CONTROL_FRAME_BYTES_MAX {
            return Err(LinkWireError::TooLarge(len as u64));
        }
        if self.buffer.len() < LINK_FRAME_PREFIX_BYTES + len {
            return Ok(None);
        }
        self.buffer.advance(LINK_FRAME_PREFIX_BYTES);
        let body = self.buffer.split_to(len);
        link_decode(&body).map(Some)
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct LinkSnapshotHeader {
    pub room_tag: u32,
    pub schema: u16,
    pub len: u64,
}

impl LinkSnapshotHeader {
    pub fn encode(self) -> [u8; LINK_SNAPSHOT_HEADER_BYTES] {
        let mut out = [0u8; LINK_SNAPSHOT_HEADER_BYTES];
        out[0] = LINK_STREAM_SNAPSHOT;
        out[1..5].copy_from_slice(&self.room_tag.to_be_bytes());
        out[5..7].copy_from_slice(&self.schema.to_be_bytes());
        out[7..15].copy_from_slice(&self.len.to_be_bytes());
        out
    }

    pub fn decode(bytes: &[u8]) -> Result<Self, LinkWireError> {
        let header: &[u8; LINK_SNAPSHOT_HEADER_BYTES] = bytes
            .get(..LINK_SNAPSHOT_HEADER_BYTES)
            .and_then(|slice| slice.try_into().ok())
            .ok_or(LinkWireError::OutOfRange("snapshot_header"))?;
        if header[0] != LINK_STREAM_SNAPSHOT {
            return Err(LinkWireError::OutOfRange("stream_kind"));
        }
        let mut cursor = &header[1..];
        let decoded = Self {
            room_tag: cursor.get_u32(),
            schema: cursor.get_u16(),
            len: cursor.get_u64(),
        };
        if decoded.room_tag == 0 {
            return Err(LinkWireError::OutOfRange("room_tag"));
        }
        if decoded.len == 0 || decoded.len > LINK_SNAPSHOT_BYTES_MAX {
            return Err(LinkWireError::TooLarge(decoded.len));
        }
        if !super::snapshot::snapshot_schema_accepted(decoded.schema) {
            return Err(LinkWireError::Schema(decoded.schema));
        }
        Ok(decoded)
    }
}

#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
pub struct LinkKeyframeHeader {
    pub room_tag: u32,
    pub ssrc: u32,
    pub group_id: u32,
}

impl LinkKeyframeHeader {
    pub fn encode(self) -> [u8; LINK_KEYFRAME_HEADER_BYTES] {
        let mut out = [0u8; LINK_KEYFRAME_HEADER_BYTES];
        out[0] = LINK_STREAM_KEYFRAME;
        out[1..5].copy_from_slice(&self.room_tag.to_be_bytes());
        out[5..9].copy_from_slice(&self.ssrc.to_be_bytes());
        out[9..13].copy_from_slice(&self.group_id.to_be_bytes());
        out
    }

    pub fn decode(bytes: &[u8]) -> Result<Self, LinkWireError> {
        let header: &[u8; LINK_KEYFRAME_HEADER_BYTES] = bytes
            .get(..LINK_KEYFRAME_HEADER_BYTES)
            .and_then(|slice| slice.try_into().ok())
            .ok_or(LinkWireError::OutOfRange("keyframe_header"))?;
        if header[0] != LINK_STREAM_KEYFRAME {
            return Err(LinkWireError::OutOfRange("stream_kind"));
        }
        let mut cursor = &header[1..];
        let decoded = Self {
            room_tag: cursor.get_u32(),
            ssrc: cursor.get_u32(),
            group_id: cursor.get_u32(),
        };
        if decoded.room_tag == 0 || decoded.ssrc == 0 {
            return Err(LinkWireError::OutOfRange("keyframe_header"));
        }
        Ok(decoded)
    }
}
