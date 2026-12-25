// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;

use bytes::{Bytes, BytesMut};
use fluxer_voice_protocol::media_contract::MEDIA_DATAGRAM_LEN_MAX;

use super::QUIC_EGRESS_DRAIN_PACKETS_MAX;

pub(super) struct DatagramBufferPool {
    free: Vec<BytesMut>,
    in_flight: VecDeque<Bytes>,
}

impl DatagramBufferPool {
    pub(super) fn new() -> Self {
        let mut free = Vec::with_capacity(QUIC_EGRESS_DRAIN_PACKETS_MAX);
        for _ in 0..QUIC_EGRESS_DRAIN_PACKETS_MAX {
            free.push(BytesMut::with_capacity(MEDIA_DATAGRAM_LEN_MAX));
        }
        Self {
            free,
            in_flight: VecDeque::with_capacity(QUIC_EGRESS_DRAIN_PACKETS_MAX),
        }
    }

    pub(super) fn reclaim(&mut self) {
        let pending = self.in_flight.len();
        for _ in 0..pending {
            let encoded = self
                .in_flight
                .pop_front()
                .expect("bounded datagram reclamation retains its observed entry");
            match encoded.try_into_mut() {
                Ok(mut buffer) => {
                    buffer.clear();
                    assert!(buffer.capacity() >= MEDIA_DATAGRAM_LEN_MAX);
                    self.free.push(buffer);
                }
                Err(encoded) => self.in_flight.push_back(encoded),
            }
        }
        self.assert_capacity();
    }

    pub(super) fn acquire(&mut self) -> Option<BytesMut> {
        let buffer = self.free.pop()?;
        assert!(buffer.is_empty());
        assert!(buffer.capacity() >= MEDIA_DATAGRAM_LEN_MAX);
        Some(buffer)
    }

    pub(super) fn release_unencoded(&mut self, mut buffer: BytesMut) {
        buffer.clear();
        assert!(buffer.capacity() >= MEDIA_DATAGRAM_LEN_MAX);
        self.free.push(buffer);
        self.assert_capacity();
    }

    pub(super) fn retain_encoded(&mut self, buffer: BytesMut) -> Bytes {
        assert!(!buffer.is_empty());
        assert!(buffer.len() <= MEDIA_DATAGRAM_LEN_MAX);
        let encoded = buffer.freeze();
        self.in_flight.push_back(encoded.clone());
        self.assert_capacity();
        encoded
    }

    fn assert_capacity(&self) {
        let owned = self
            .free
            .len()
            .checked_add(self.in_flight.len())
            .expect("bounded datagram pool ownership fits usize");
        assert_eq!(owned, QUIC_EGRESS_DRAIN_PACKETS_MAX);
    }
}
