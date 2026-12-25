// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;

use zeroize::Zeroizing;

use super::datagram_priority::{
    DatagramClass, next_datagram_class, paced_admits, paced_lendable, realtime_admits,
};
use super::keyframe::KEYFRAME_STREAMS_CONCURRENT_MAX;
use super::{SendError, Transmit};

pub const CONTROL_TRANSMITS_MAX: usize = 16;

pub const DATAGRAM_TRANSMITS_MAX: usize = 64;

pub const KEYFRAME_SEND_STREAMS_MAX: usize = 4;

pub const KEYFRAME_CHUNK_BYTES_MAX: usize = 64 * 1024;

pub const KEYFRAME_STREAM_SEND_ORDER: i64 = 1_000_000;

const STOP_TRANSMITS_MAX: usize = KEYFRAME_STREAMS_CONCURRENT_MAX * 2;

pub(crate) struct BoundedRing<T> {
    items: VecDeque<T>,
    capacity: usize,
}

impl<T> BoundedRing<T> {
    pub(crate) fn new(capacity: usize) -> Self {
        assert!(capacity > 0);
        Self {
            items: VecDeque::with_capacity(capacity),
            capacity,
        }
    }

    pub(crate) fn push(&mut self, item: T) -> Result<(), T> {
        if self.items.len() >= self.capacity {
            return Err(item);
        }
        self.items.push_back(item);
        assert!(self.items.len() <= self.capacity);
        Ok(())
    }

    pub(crate) fn pop(&mut self) -> Option<T> {
        self.items.pop_front()
    }

    pub(crate) fn len(&self) -> usize {
        self.items.len()
    }

    pub(crate) fn clear(&mut self) {
        self.items.clear();
    }

    fn contains(&self, item: &T) -> bool
    where
        T: PartialEq,
    {
        self.items.contains(item)
    }
}

enum Lent {
    Control(Zeroizing<Vec<u8>>),
    StopKeyframeStream(u32),
    Datagram(Vec<u8>, DatagramClass),
    OpenKeyframeStream(u32),
    KeyframeChunk {
        id: u32,
        start: usize,
        end: usize,
        fin: bool,
    },
    Close {
        code: u32,
        reason: &'static [u8],
    },
}

struct OutboundKeyframe {
    id: u32,
    ssrc: u32,
    bytes: Vec<u8>,
    opened: bool,
    written: usize,
}

impl OutboundKeyframe {
    fn replaceable(&self, lent_open: Option<u32>) -> bool {
        !self.opened && lent_open != Some(self.id)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum SendFailure {
    Ignored,
    DatagramDropped,
    Retained,
}

pub(crate) struct TransmitQueue {
    control: BoundedRing<Zeroizing<Vec<u8>>>,
    stops: BoundedRing<u32>,
    pub(crate) realtime: BoundedRing<Vec<u8>>,
    pub(crate) paced: BoundedRing<Vec<u8>>,
    keyframes: VecDeque<OutboundKeyframe>,
    next_keyframe_id: u32,
    close: Option<(u32, &'static [u8])>,
    lent: Option<Lent>,
    retain_lent: bool,
    finished: bool,
    host_datagram_room: Option<usize>,
}

impl TransmitQueue {
    pub(crate) fn new() -> Self {
        Self {
            control: BoundedRing::new(CONTROL_TRANSMITS_MAX),
            stops: BoundedRing::new(STOP_TRANSMITS_MAX),
            realtime: BoundedRing::new(DATAGRAM_TRANSMITS_MAX),
            paced: BoundedRing::new(DATAGRAM_TRANSMITS_MAX),
            keyframes: VecDeque::with_capacity(KEYFRAME_SEND_STREAMS_MAX),
            next_keyframe_id: 0,
            close: None,
            lent: None,
            retain_lent: false,
            finished: false,
            host_datagram_room: None,
        }
    }

    pub(crate) fn set_host_datagram_room(&mut self, room: Option<usize>) {
        self.host_datagram_room = room;
    }

    pub(crate) fn push_control(&mut self, bytes: Zeroizing<Vec<u8>>) -> bool {
        assert!(!bytes.is_empty());
        !self.finished && self.close.is_none() && self.control.push(bytes).is_ok()
    }

    pub(crate) fn push_datagram(&mut self, bytes: Vec<u8>) -> bool {
        assert!(!bytes.is_empty());
        !self.finished && self.close.is_none() && self.realtime.push(bytes).is_ok()
    }

    pub(crate) fn push_audio(&mut self, bytes: Vec<u8>) -> Result<(), Vec<u8>> {
        assert!(!bytes.is_empty());
        self.realtime.push(bytes)
    }

    pub(crate) fn push_paced(&mut self, bytes: Vec<u8>) -> Result<(), Vec<u8>> {
        assert!(!bytes.is_empty());
        if !self.datagram_room() {
            return Err(bytes);
        }
        self.paced.push(bytes)
    }

    pub(crate) fn push_stop(&mut self, id: u32) -> bool {
        if self.finished || self.close.is_some() {
            return false;
        }
        if self.stops.contains(&id) {
            return true;
        }
        self.stops.push(id).is_ok()
    }

    fn open(&self) -> bool {
        !self.finished && self.close.is_none()
    }

    pub(crate) fn datagram_room(&self) -> bool {
        paced_admits(
            self.open(),
            self.realtime.len(),
            self.paced.len(),
            DATAGRAM_TRANSMITS_MAX,
            self.host_datagram_room,
        )
    }

    pub(crate) fn realtime_room(&self) -> bool {
        realtime_admits(self.open(), self.realtime.len(), DATAGRAM_TRANSMITS_MAX)
    }

    pub(crate) fn accepts_keyframe(&self, ssrc: u32) -> bool {
        !self.finished
            && self.close.is_none()
            && (self.keyframes.len() < KEYFRAME_SEND_STREAMS_MAX
                || self
                    .keyframes
                    .iter()
                    .any(|stream| stream.ssrc == ssrc && stream.replaceable(self.lent_open())))
    }

    fn lent_open(&self) -> Option<u32> {
        match self.lent {
            Some(Lent::OpenKeyframeStream(id)) => Some(id),
            _ => None,
        }
    }

    pub(crate) fn push_keyframe(&mut self, ssrc: u32, bytes: Vec<u8>) -> bool {
        assert!(ssrc != 0);
        assert!(!bytes.is_empty());
        if !self.accepts_keyframe(ssrc) {
            return false;
        }
        let lent_open = self.lent_open();
        self.keyframes
            .retain(|stream| stream.ssrc != ssrc || !stream.replaceable(lent_open));
        let id = self.next_keyframe_id;
        self.next_keyframe_id = id.wrapping_add(1);
        self.keyframes.push_back(OutboundKeyframe {
            id,
            ssrc,
            bytes,
            opened: false,
            written: 0,
        });
        assert!(self.keyframes.len() <= KEYFRAME_SEND_STREAMS_MAX);
        true
    }

    pub(crate) fn close(&mut self, code: u32, reason: &'static [u8]) {
        self.drop_pending();
        if !self.finished {
            self.close = Some((code, reason));
        }
    }

    pub(crate) fn closed(&self) -> bool {
        self.finished && self.close.is_none()
    }

    pub(crate) fn reset_connection(&mut self) {
        assert!(!self.finished && self.close.is_none());
        self.drop_pending();
    }

    pub(crate) fn finish(&mut self) {
        self.drop_pending();
        self.close = None;
        self.finished = true;
    }

    pub(crate) fn poll(&mut self) -> Option<Transmit<'_>> {
        if self.retain_lent {
            self.retain_lent = false;
        } else {
            self.commit_lent();
            self.lent = self.next_pending();
            if matches!(self.lent, Some(Lent::Datagram(..))) {
                self.host_datagram_room =
                    self.host_datagram_room.map(|room| room.saturating_sub(1));
            }
        }
        Some(match self.lent.as_ref()? {
            Lent::Control(bytes) => Transmit::Control(bytes),
            Lent::StopKeyframeStream(id) => Transmit::StopKeyframeStream { id: *id },
            Lent::Datagram(bytes, class) => Transmit::Datagram {
                bytes,
                class: *class,
            },
            Lent::OpenKeyframeStream(id) => Transmit::OpenKeyframeStream {
                id: *id,
                send_order: KEYFRAME_STREAM_SEND_ORDER,
            },
            Lent::KeyframeChunk {
                id,
                start,
                end,
                fin,
            } => {
                let stream = self
                    .keyframes
                    .front()
                    .expect("a lent keyframe chunk belongs to the front stream");
                assert_eq!(stream.id, *id);
                Transmit::KeyframeChunk {
                    id: *id,
                    bytes: &stream.bytes[*start..*end],
                    fin: *fin,
                }
            }
            Lent::Close { code, reason } => Transmit::Close {
                code: *code,
                reason,
            },
        })
    }

    fn commit_lent(&mut self) {
        match self.lent.take() {
            Some(Lent::OpenKeyframeStream(id)) => {
                let stream = self
                    .keyframes
                    .front_mut()
                    .expect("an opened keyframe stream is the front stream");
                assert_eq!(stream.id, id);
                stream.opened = true;
            }
            Some(Lent::KeyframeChunk { id, end, fin, .. }) => {
                let stream = self
                    .keyframes
                    .front_mut()
                    .expect("a written keyframe chunk belongs to the front stream");
                assert_eq!(stream.id, id);
                stream.written = end;
                if fin {
                    self.keyframes.pop_front();
                }
            }
            _ => {}
        }
    }

    pub(crate) fn report_failure(&mut self, error: SendError) -> SendFailure {
        match (&self.lent, error) {
            (None | Some(Lent::Close { .. }), _) => SendFailure::Ignored,
            (Some(Lent::Datagram(..)), SendError::Full) => {
                self.lent = None;
                SendFailure::DatagramDropped
            }
            (
                Some(
                    Lent::Control(_)
                    | Lent::StopKeyframeStream(_)
                    | Lent::OpenKeyframeStream(_)
                    | Lent::KeyframeChunk { .. },
                ),
                SendError::Full,
            ) => {
                self.retain_lent = true;
                SendFailure::Retained
            }
            (Some(Lent::OpenKeyframeStream(_) | Lent::KeyframeChunk { .. }), SendError::Closed) => {
                self.lent = None;
                self.keyframes.pop_front();
                SendFailure::Ignored
            }
            (
                Some(Lent::Datagram(..) | Lent::Control(_) | Lent::StopKeyframeStream(_)),
                SendError::Closed,
            ) => {
                self.lent = None;
                SendFailure::Ignored
            }
        }
    }

    fn next_pending(&mut self) -> Option<Lent> {
        if self.finished {
            return None;
        }
        if let Some((code, reason)) = self.close.take() {
            self.finished = true;
            return Some(Lent::Close { code, reason });
        }
        if let Some(bytes) = self.control.pop() {
            return Some(Lent::Control(bytes));
        }
        if let Some(id) = self.stops.pop() {
            return Some(Lent::StopKeyframeStream(id));
        }
        match next_datagram_class(self.realtime.len(), self.paced.len()) {
            Some(DatagramClass::Realtime) => {
                let datagram = self.realtime.pop().expect("a realtime datagram waits");
                return Some(Lent::Datagram(datagram, DatagramClass::Realtime));
            }
            Some(DatagramClass::Paced) if paced_lendable(self.host_datagram_room) => {
                let datagram = self.paced.pop().expect("a paced datagram waits");
                return Some(Lent::Datagram(datagram, DatagramClass::Paced));
            }
            Some(DatagramClass::Paced) | None => {}
        }
        let stream = self.keyframes.front()?;
        if !stream.opened {
            return Some(Lent::OpenKeyframeStream(stream.id));
        }
        let end = stream
            .bytes
            .len()
            .min(stream.written + KEYFRAME_CHUNK_BYTES_MAX);
        Some(Lent::KeyframeChunk {
            id: stream.id,
            start: stream.written,
            end,
            fin: end == stream.bytes.len(),
        })
    }

    pub(crate) fn drop_pending(&mut self) {
        self.control.clear();
        self.stops.clear();
        self.realtime.clear();
        self.paced.clear();
        self.keyframes.clear();
        self.lent = None;
        self.retain_lent = false;
    }
}
