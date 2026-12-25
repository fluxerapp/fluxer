// SPDX-License-Identifier: AGPL-3.0-or-later

use bytes::Bytes;
use fluxer_voice_protocol::media_contract::{
    AUDIO_PAYLOAD_TYPE, AUDIO_RED_TIMESTAMP_OFFSET, RTP_AUDIO_RED_PAYLOAD_TYPE,
};
use fluxer_voice_protocol::rtp::{JitterPacket, parse_audio_red};

use crate::clock::Micros;

const AUDIO_SEEN_WINDOW: u16 = 64;

#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct AudioArrival {
    pub(crate) sequence: u16,
    pub(crate) timestamp: u32,
    pub(crate) marker: bool,
    pub(crate) voice_activity: Option<bool>,
    pub(crate) payload: Bytes,
}

pub(crate) struct AudioStream {
    newest: Option<u16>,
    seen: u64,
    span: u32,
    last_arrival: Micros,
    lost: u64,
    restart: Option<u16>,
}

fn split_red(payload_type: u8, payload: Bytes) -> Option<(Bytes, Option<Bytes>)> {
    let (primary, redundant) = if payload_type == RTP_AUDIO_RED_PAYLOAD_TYPE {
        let red = parse_audio_red(payload, AUDIO_PAYLOAD_TYPE).ok()?;
        (red.primary, red.redundant)
    } else {
        (payload, None)
    };
    if primary.is_empty() {
        return None;
    }
    Some((primary, redundant.filter(|bytes| !bytes.is_empty())))
}

impl AudioStream {
    pub(crate) fn new(now: Micros) -> Self {
        Self {
            newest: None,
            seen: 0,
            span: 0,
            last_arrival: now,
            lost: 0,
            restart: None,
        }
    }

    pub(crate) fn accepts(payload_type: u8) -> bool {
        payload_type == AUDIO_PAYLOAD_TYPE || payload_type == RTP_AUDIO_RED_PAYLOAD_TYPE
    }

    pub(crate) fn last_arrival(&self) -> Micros {
        self.last_arrival
    }

    pub(crate) fn newest(&self) -> Option<u16> {
        self.newest
    }

    pub(crate) fn take_lost(&mut self) -> u64 {
        core::mem::take(&mut self.lost)
    }

    pub(crate) fn push(
        &mut self,
        packet: JitterPacket,
        voice_activity: Option<bool>,
        arrival: Micros,
        malformed: &mut u64,
        out: &mut impl FnMut(AudioArrival),
    ) {
        assert!(Self::accepts(packet.payload_type));
        self.last_arrival = self.last_arrival.max(arrival);
        let Some((primary, redundant)) = split_red(packet.payload_type, packet.payload) else {
            *malformed += 1;
            return;
        };
        let previous = packet.sequence.wrapping_sub(1);
        if self.behind_window(packet.sequence) {
            if self.restart != Some(previous) {
                self.restart = Some(packet.sequence);
                return;
            }
            self.newest = Some(previous);
            self.seen = 0;
            self.span = 0;
        }
        self.restart = None;
        if let Some(payload) = redundant
            && self.newest.is_some()
            && !self.seen(previous)
        {
            self.mark(previous);
            out(AudioArrival {
                sequence: previous,
                timestamp: packet
                    .timestamp
                    .wrapping_sub(u32::from(AUDIO_RED_TIMESTAMP_OFFSET)),
                marker: false,
                voice_activity: None,
                payload,
            });
        }
        if self.seen(packet.sequence) {
            return;
        }
        self.mark(packet.sequence);
        out(AudioArrival {
            sequence: packet.sequence,
            timestamp: packet.timestamp,
            marker: packet.marker,
            voice_activity,
            payload: primary,
        });
    }

    fn behind(&self, sequence: u16) -> Option<i32> {
        let newest = self.newest?;
        Some(-i32::from(sequence.wrapping_sub(newest).cast_signed()))
    }

    fn behind_window(&self, sequence: u16) -> bool {
        self.behind(sequence)
            .is_some_and(|behind| behind >= i32::from(AUDIO_SEEN_WINDOW))
    }

    fn seen(&self, sequence: u16) -> bool {
        match self.behind(sequence) {
            None => false,
            Some(behind) if behind < 0 => false,
            Some(behind) if behind >= i32::from(AUDIO_SEEN_WINDOW) => true,
            Some(behind) => self.seen & (1 << behind) != 0,
        }
    }

    fn mark(&mut self, sequence: u16) {
        let window = u32::from(AUDIO_SEEN_WINDOW);
        let Some(behind) = self.behind(sequence) else {
            self.newest = Some(sequence);
            self.seen = 1;
            self.span = 1;
            return;
        };
        if behind >= 0 {
            if behind < i32::from(AUDIO_SEEN_WINDOW) {
                self.seen |= 1 << behind;
            }
            return;
        }
        let ahead = behind.unsigned_abs();
        let tracked = if self.span >= window {
            u64::MAX
        } else {
            (1 << self.span) - 1
        };
        let (leaving, kept) = if ahead >= window {
            (u64::MAX, 0)
        } else {
            (u64::MAX << (window - ahead), self.seen << ahead)
        };
        self.lost += u64::from((!self.seen & tracked & leaving).count_ones());
        self.seen = kept | 1;
        self.span = (self.span + ahead).min(window);
        self.newest = Some(sequence);
    }
}
