// SPDX-License-Identifier: AGPL-3.0-or-later

use std::time::Duration;

use crate::Micros;
use crate::voice::{OPUS_PACKET_BYTES_MAX, VoiceGate};

use super::{AUDIO_FRAME_TIMESTAMP_STEP, OPUS_DTX_FRAME_BYTES_MAX};

pub const PREROLL_PACKETS: usize = 3;

pub const DTX_TAIL: Duration = Duration::from_millis(100);

pub const OPUS_SILENCE_FRAME: [u8; 3] = [0xF8, 0xFF, 0xFE];

const OPUS_TOC_CODE_MASK: u8 = 0x03;

#[derive(Clone, Copy)]
pub(crate) struct HeldPacket {
    pub(crate) timestamp: u32,
    pub(crate) level_dbov: u8,
    len: usize,
    bytes: [u8; OPUS_PACKET_BYTES_MAX],
}

impl HeldPacket {
    const EMPTY: Self = Self {
        timestamp: 0,
        level_dbov: 0,
        len: 0,
        bytes: [0; OPUS_PACKET_BYTES_MAX],
    };

    pub(crate) fn opus(&self) -> &[u8] {
        &self.bytes[..self.len]
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Current {
    Held,
    Frame { voice: bool },
    Dtx(u8),
    Silence,
}

pub(crate) struct VoiceSend {
    ring: [HeldPacket; PREROLL_PACKETS],
    ring_start: usize,
    ring_len: usize,
    dtx: bool,
    open: bool,
    closed_at: Option<Micros>,
    previous_dtx_frame: bool,
    last_sent_dtx: bool,
    update_sent: bool,
    last_sent: Option<u32>,
}

impl VoiceSend {
    pub(crate) fn new() -> Self {
        Self {
            ring: [HeldPacket::EMPTY; PREROLL_PACKETS],
            ring_start: 0,
            ring_len: 0,
            dtx: false,
            open: false,
            closed_at: None,
            previous_dtx_frame: false,
            last_sent_dtx: true,
            update_sent: false,
            last_sent: None,
        }
    }

    pub(crate) fn set_dtx(&mut self, dtx: bool) {
        self.dtx = dtx;
    }

    pub(crate) fn dtx(&self) -> bool {
        self.dtx
    }

    pub(crate) fn skip(&mut self) {
        self.ring_len = 0;
        self.open = false;
        self.closed_at = None;
        self.previous_dtx_frame = false;
        self.last_sent_dtx = true;
        self.update_sent = false;
    }

    pub(crate) fn preroll(&self, index: usize) -> &HeldPacket {
        assert!(index < self.ring_len);
        &self.ring[(self.ring_start + index) % PREROLL_PACKETS]
    }

    pub(crate) fn clear_preroll(&mut self) {
        self.ring_len = 0;
    }

    pub(crate) fn marker(&self, timestamp: u32) -> bool {
        self.last_sent != Some(timestamp.wrapping_sub(AUDIO_FRAME_TIMESTAMP_STEP))
    }

    pub(crate) fn on_sent(&mut self, timestamp: u32, dtx: bool) {
        self.last_sent = Some(timestamp);
        self.last_sent_dtx = dtx;
    }

    pub(crate) fn plan(
        &mut self,
        gate: VoiceGate,
        opus: &[u8],
        timestamp: u32,
        level_dbov: u8,
        now: Micros,
    ) -> (usize, Current) {
        let dtx_frame = opus.len() <= OPUS_DTX_FRAME_BYTES_MAX;
        let previous_dtx_frame = core::mem::replace(&mut self.previous_dtx_frame, dtx_frame);
        if gate.is_open() {
            let preroll = if gate == VoiceGate::Onset {
                self.ring_len
            } else {
                self.ring_len = 0;
                0
            };
            self.open = true;
            self.closed_at = None;
            self.update_sent = false;
            return (preroll, Current::Frame { voice: true });
        }
        if self.open {
            self.open = false;
            self.closed_at = Some(now);
        }
        let in_tail = self.closed_at.is_some_and(|closed| {
            now.checked_duration_since(closed)
                .is_none_or(|elapsed| elapsed < DTX_TAIL)
        });
        let current = if !self.dtx {
            if in_tail {
                Current::Silence
            } else {
                Current::Held
            }
        } else if in_tail || (!dtx_frame && previous_dtx_frame) {
            Current::Frame { voice: false }
        } else if self.last_sent_dtx {
            Current::Held
        } else if dtx_frame {
            Current::Frame { voice: false }
        } else if self.update_sent {
            Current::Held
        } else {
            Current::Dtx(opus[0] & !OPUS_TOC_CODE_MASK)
        };
        if current != Current::Held {
            self.update_sent = self.dtx && !in_tail && !dtx_frame && previous_dtx_frame;
        }
        if current != Current::Held || dtx_frame {
            self.ring_len = 0;
        } else {
            self.hold(opus, timestamp, level_dbov);
        }
        (0, current)
    }

    fn hold(&mut self, opus: &[u8], timestamp: u32, level_dbov: u8) {
        let index = if self.ring_len == PREROLL_PACKETS {
            let oldest = self.ring_start;
            self.ring_start = (self.ring_start + 1) % PREROLL_PACKETS;
            oldest
        } else {
            self.ring_len += 1;
            (self.ring_start + self.ring_len - 1) % PREROLL_PACKETS
        };
        let slot = &mut self.ring[index];
        slot.timestamp = timestamp;
        slot.level_dbov = level_dbov;
        slot.len = opus.len();
        slot.bytes[..opus.len()].copy_from_slice(opus);
    }
}
