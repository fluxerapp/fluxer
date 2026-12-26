// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;
use std::time::Duration;

use bytes::Bytes;
use fluxer_voice_protocol::media_contract::KEYFRAME_STREAM_LEN_MAX;
use fluxer_voice_protocol::quic::framing::{
    KeyframeStreamHeader, parse_keyframe_stream, read_keyframe_stream_header,
};

use crate::clock::{Micros, deadline_after};

pub const KEYFRAME_STREAMS_CONCURRENT_MAX: usize = 8;

pub const KEYFRAME_STREAM_READ_TIMEOUT: Duration = Duration::from_secs(5);

pub const KEYFRAME_STREAMS_STOPPED_MAX: usize = 64;

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) enum KeyframeChunkOutcome {
    Buffered,
    Opened(KeyframeStreamHeader),
    Received(KeyframeStreamHeader, Vec<Bytes>),
    Invalid(Option<KeyframeStreamHeader>),
    Refused(Option<KeyframeStreamHeader>),
    Ignored,
}

struct InboundStream {
    id: u32,
    deadline: Micros,
    header: Option<KeyframeStreamHeader>,
    bytes: Vec<u8>,
}

pub(crate) struct InboundKeyframeStreams {
    streams: Vec<InboundStream>,
    stopped: VecDeque<u32>,
}

impl InboundKeyframeStreams {
    pub(crate) fn new() -> Self {
        Self {
            streams: Vec::with_capacity(KEYFRAME_STREAMS_CONCURRENT_MAX),
            stopped: VecDeque::with_capacity(KEYFRAME_STREAMS_STOPPED_MAX),
        }
    }

    fn remember_stopped(&mut self, id: u32) {
        if self.stopped.len() == KEYFRAME_STREAMS_STOPPED_MAX {
            self.stopped.pop_front();
        }
        self.stopped.push_back(id);
        assert!(self.stopped.len() <= KEYFRAME_STREAMS_STOPPED_MAX);
    }

    pub(crate) fn refuse(&mut self, id: u32, fin: bool) -> bool {
        if self.stopped.contains(&id) {
            return false;
        }
        if !fin {
            self.remember_stopped(id);
        }
        true
    }

    pub(crate) fn on_chunk(
        &mut self,
        id: u32,
        chunk: &[u8],
        fin: bool,
        now: Micros,
    ) -> KeyframeChunkOutcome {
        if self.stopped.contains(&id) {
            return KeyframeChunkOutcome::Ignored;
        }
        let index = match self.streams.iter().position(|stream| stream.id == id) {
            Some(index) => index,
            None => {
                if self.streams.len() >= KEYFRAME_STREAMS_CONCURRENT_MAX {
                    if !fin {
                        self.remember_stopped(id);
                    }
                    return KeyframeChunkOutcome::Refused(None);
                }
                self.streams.push(InboundStream {
                    id,
                    deadline: deadline_after(now, KEYFRAME_STREAM_READ_TIMEOUT),
                    header: None,
                    bytes: Vec::new(),
                });
                self.streams.len() - 1
            }
        };
        assert!(self.streams.len() <= KEYFRAME_STREAMS_CONCURRENT_MAX);
        let stream = &mut self.streams[index];
        let len = stream.bytes.len().saturating_add(chunk.len());
        if len > KEYFRAME_STREAM_LEN_MAX {
            let header = self.streams.swap_remove(index).header;
            if !fin {
                self.remember_stopped(id);
            }
            return KeyframeChunkOutcome::Refused(header);
        }
        stream.bytes.extend_from_slice(chunk);
        if !fin {
            if stream.header.is_some() {
                return KeyframeChunkOutcome::Buffered;
            }
            let Ok(header) = read_keyframe_stream_header(&mut stream.bytes.as_slice()) else {
                return KeyframeChunkOutcome::Buffered;
            };
            stream.header = Some(header);
            return KeyframeChunkOutcome::Opened(header);
        }
        let stream = self.streams.swap_remove(index);
        match parse_keyframe_stream(Bytes::from(stream.bytes)) {
            Ok((header, packets)) => KeyframeChunkOutcome::Received(header, packets),
            Err(_) => KeyframeChunkOutcome::Invalid(stream.header),
        }
    }

    pub(crate) fn expire(
        &mut self,
        now: Micros,
        expired: &mut impl FnMut(u32, Option<KeyframeStreamHeader>),
    ) {
        let mut index = 0;
        while index < self.streams.len() {
            if self.streams[index].deadline > now {
                index += 1;
                continue;
            }
            let stream = self.streams.remove(index);
            self.remember_stopped(stream.id);
            expired(stream.id, stream.header);
        }
    }

    pub(crate) fn contains(&self, header: KeyframeStreamHeader) -> bool {
        self.streams
            .iter()
            .any(|stream| stream.header == Some(header))
    }

    pub(crate) fn drain(&mut self) -> impl Iterator<Item = Option<KeyframeStreamHeader>> {
        self.stopped.clear();
        self.streams.drain(..).map(|stream| stream.header)
    }

    pub(crate) fn next_deadline(&self) -> Option<Micros> {
        self.streams.iter().map(|stream| stream.deadline).min()
    }

    pub(crate) fn clear(&mut self) {
        self.streams.clear();
        self.stopped.clear();
    }
}
