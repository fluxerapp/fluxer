// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::signalling::VoiceOpcode;

pub const VOICE_GATEWAY_FRAME_BYTES_MAX: usize = 256 * 1024;
pub const VOICE_MLS_FRAME_BYTES_MAX: usize = 4 * 1024 * 1024;
pub const VOICE_COMMIT_WELCOME_BYTES_MAX: usize = VOICE_MLS_FRAME_BYTES_MAX - 1;
pub const VOICE_COMMIT_WELCOME_FRAME_BYTES_MAX: usize = VOICE_GATEWAY_FRAME_BYTES_MAX - 1;
pub const VOICE_COMMIT_WELCOME_CHUNK_HEADER_BYTES: usize = 5;
pub const VOICE_COMMIT_WELCOME_CHUNK_BYTES_MAX: usize =
    VOICE_GATEWAY_FRAME_BYTES_MAX - 1 - VOICE_COMMIT_WELCOME_CHUNK_HEADER_BYTES;
pub const VOICE_COMMIT_WELCOME_CHUNKS_MAX: usize =
    VOICE_COMMIT_WELCOME_BYTES_MAX.div_ceil(VOICE_COMMIT_WELCOME_CHUNK_BYTES_MAX);

const _: () = assert!(VOICE_COMMIT_WELCOME_CHUNKS_MAX <= u8::MAX as usize);
const _: () = assert!(VOICE_COMMIT_WELCOME_BYTES_MAX <= u32::MAX as usize);

#[derive(Clone, Copy, Debug, PartialEq, Eq, thiserror::Error)]
pub enum CommitWelcomeChunkError {
    #[error("a commit welcome chunk broke its layout or order")]
    Malformed,
    #[error("a chunked commit welcome is over its size limit")]
    TooLarge,
}

#[doc = "The client frames for one op 28 payload: a single op 28 frame when it fits, op 48 chunks otherwise, or None when the payload is over the op 28 limit."]
pub fn commit_welcome_frames(payload: &[u8]) -> Option<Vec<Vec<u8>>> {
    if payload.len() > VOICE_COMMIT_WELCOME_BYTES_MAX {
        return None;
    }
    if payload.len() <= VOICE_COMMIT_WELCOME_FRAME_BYTES_MAX {
        let mut frame = Vec::with_capacity(1 + payload.len());
        frame.push(VoiceOpcode::MlsCommitWelcome.value());
        frame.extend_from_slice(payload);
        return Some(vec![frame]);
    }
    let total = u32::try_from(payload.len()).ok()?.to_be_bytes();
    let frames = payload
        .chunks(VOICE_COMMIT_WELCOME_CHUNK_BYTES_MAX)
        .enumerate()
        .map(|(index, part)| {
            let mut frame =
                Vec::with_capacity(1 + VOICE_COMMIT_WELCOME_CHUNK_HEADER_BYTES + part.len());
            frame.push(VoiceOpcode::MlsCommitWelcomeChunk.value());
            frame.push(u8::try_from(index).expect("a commit welcome has at most 17 chunks"));
            frame.extend_from_slice(&total);
            frame.extend_from_slice(part);
            frame
        })
        .collect();
    Some(frames)
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct CommitWelcomeChunk<'a> {
    pub index: usize,
    pub total: usize,
    pub part: &'a [u8],
}

impl<'a> CommitWelcomeChunk<'a> {
    #[doc = "Parses an op 48 payload: one index byte, the 4-byte big-endian total, then the part. Every part but the last is full."]
    pub fn parse(body: &'a [u8]) -> Result<Self, CommitWelcomeChunkError> {
        let (&index, rest) = body
            .split_first()
            .ok_or(CommitWelcomeChunkError::Malformed)?;
        let (total, part) = rest
            .split_first_chunk::<4>()
            .ok_or(CommitWelcomeChunkError::Malformed)?;
        let total = usize::try_from(u32::from_be_bytes(*total))
            .map_err(|_| CommitWelcomeChunkError::TooLarge)?;
        if total > VOICE_COMMIT_WELCOME_BYTES_MAX {
            return Err(CommitWelcomeChunkError::TooLarge);
        }
        if total <= VOICE_COMMIT_WELCOME_FRAME_BYTES_MAX {
            return Err(CommitWelcomeChunkError::Malformed);
        }
        let index = usize::from(index);
        let offset = index * VOICE_COMMIT_WELCOME_CHUNK_BYTES_MAX;
        if offset >= total
            || part.len() != (total - offset).min(VOICE_COMMIT_WELCOME_CHUNK_BYTES_MAX)
        {
            return Err(CommitWelcomeChunkError::Malformed);
        }
        Ok(Self { index, total, part })
    }
}

#[doc = "Joins op 48 chunks, in order, into one op 28 client frame. Each part is held at its exact size until the last arrives, so the assembly never holds more than the bytes received, and the parts are joined once without a realloc."]
#[derive(Debug, Default)]
pub struct CommitWelcomeAssembly {
    parts: Vec<Vec<u8>>,
    received: usize,
    total: usize,
}

impl CommitWelcomeAssembly {
    pub fn push(
        &mut self,
        chunk: CommitWelcomeChunk<'_>,
    ) -> Result<Option<Vec<u8>>, CommitWelcomeChunkError> {
        if self.total == 0 {
            if chunk.index != 0 {
                return Err(CommitWelcomeChunkError::Malformed);
            }
            self.total = chunk.total;
            self.received = 0;
            self.parts =
                Vec::with_capacity(chunk.total.div_ceil(VOICE_COMMIT_WELCOME_CHUNK_BYTES_MAX));
        } else if chunk.total != self.total
            || chunk.index * VOICE_COMMIT_WELCOME_CHUNK_BYTES_MAX != self.received
        {
            return Err(CommitWelcomeChunkError::Malformed);
        }
        self.parts.push(chunk.part.to_vec());
        self.received += chunk.part.len();
        if self.received < self.total {
            return Ok(None);
        }
        let mut frame = Vec::with_capacity(1 + self.total);
        frame.push(VoiceOpcode::MlsCommitWelcome.value());
        for part in std::mem::take(&mut self.parts) {
            frame.extend_from_slice(&part);
        }
        self.total = 0;
        self.received = 0;
        Ok(Some(frame))
    }

    #[doc = "The payload bytes of the op 28 being joined, 0 when none is."]
    pub const fn total(&self) -> usize {
        self.total
    }
}
