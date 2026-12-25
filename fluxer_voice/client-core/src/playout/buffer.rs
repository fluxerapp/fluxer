// SPDX-License-Identifier: AGPL-3.0-or-later

pub const PLAYOUT_PACKET_SLOTS: usize = 128;

pub const OPUS_PACKET_BYTES_MAX: usize = 1275;

pub(crate) const DTX_PAYLOAD_BYTES_MAX: usize = 2;

const TIMESTAMP_HALF_RANGE: i64 = 1 << 31;

const TIMESTAMP_RANGE: i64 = 1 << 32;

pub(crate) fn extend_timestamp(newest: Option<i64>, timestamp: u32) -> i64 {
    let Some(newest) = newest else {
        return i64::from(timestamp);
    };
    let mut delta = i64::from(timestamp) - newest.rem_euclid(TIMESTAMP_RANGE);
    if delta < -TIMESTAMP_HALF_RANGE {
        delta += TIMESTAMP_RANGE;
    } else if delta >= TIMESTAMP_HALF_RANGE {
        delta -= TIMESTAMP_RANGE;
    }
    newest + delta
}

#[derive(Clone)]
pub(crate) struct Packet {
    pub(crate) timestamp: i64,
    pub(crate) samples: usize,
    pub(crate) redundant: bool,
    pub(crate) voice: Option<bool>,
    len: usize,
    data: [u8; OPUS_PACKET_BYTES_MAX],
}

impl Packet {
    pub(crate) fn payload(&self) -> &[u8] {
        &self.data[..self.len]
    }

    pub(crate) fn is_dtx(&self) -> bool {
        self.len <= DTX_PAYLOAD_BYTES_MAX
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Stored {
    New,
    Replaced,
    Duplicate,
    Late,
    Overflow,
}

pub(crate) struct PacketBuffer {
    slots: Vec<Packet>,
    used: Vec<bool>,
    count: usize,
}

impl PacketBuffer {
    pub(crate) fn new() -> Self {
        Self {
            slots: vec![
                Packet {
                    timestamp: 0,
                    samples: 0,
                    redundant: false,
                    voice: None,
                    len: 0,
                    data: [0; OPUS_PACKET_BYTES_MAX],
                };
                PLAYOUT_PACKET_SLOTS
            ],
            used: vec![false; PLAYOUT_PACKET_SLOTS],
            count: 0,
        }
    }

    pub(crate) fn len(&self) -> usize {
        self.count
    }

    pub(crate) fn insert(
        &mut self,
        timestamp: i64,
        samples: usize,
        payload: &[u8],
        voice: Option<bool>,
        redundant: bool,
        played_until: Option<i64>,
    ) -> Stored {
        assert!(!payload.is_empty() && payload.len() <= OPUS_PACKET_BYTES_MAX);
        assert!(samples > 0);
        let late = match played_until {
            Some(next) => timestamp < next,
            None => false,
        };
        if late {
            return Stored::Late;
        }
        if let Some(index) = self.find(timestamp) {
            if redundant || !self.slots[index].redundant {
                return Stored::Duplicate;
            }
            self.write(index, timestamp, samples, payload, voice, redundant);
            return Stored::Replaced;
        }
        if self.count < PLAYOUT_PACKET_SLOTS {
            self.store(timestamp, samples, payload, voice, redundant);
            return Stored::New;
        }
        let oldest = self.head().expect("a full buffer has a head");
        if redundant && timestamp < self.slots[oldest].timestamp {
            return Stored::Overflow;
        }
        self.remove(oldest);
        self.store(timestamp, samples, payload, voice, redundant);
        Stored::Overflow
    }

    fn store(
        &mut self,
        timestamp: i64,
        samples: usize,
        payload: &[u8],
        voice: Option<bool>,
        redundant: bool,
    ) {
        assert!(self.count < PLAYOUT_PACKET_SLOTS);
        let mut free = 0;
        while self.used[free] {
            free += 1;
        }
        self.write(free, timestamp, samples, payload, voice, redundant);
        self.used[free] = true;
        self.count += 1;
    }

    fn write(
        &mut self,
        index: usize,
        timestamp: i64,
        samples: usize,
        payload: &[u8],
        voice: Option<bool>,
        redundant: bool,
    ) {
        let slot = &mut self.slots[index];
        slot.timestamp = timestamp;
        slot.samples = samples;
        slot.voice = voice;
        slot.redundant = redundant;
        slot.len = payload.len();
        slot.data[..payload.len()].copy_from_slice(payload);
    }

    pub(crate) fn get(&self, index: usize) -> &Packet {
        assert!(self.used[index]);
        &self.slots[index]
    }

    pub(crate) fn find(&self, timestamp: i64) -> Option<usize> {
        let mut index = 0;
        while index < PLAYOUT_PACKET_SLOTS {
            if self.used[index] && self.slots[index].timestamp == timestamp {
                return Some(index);
            }
            index += 1;
        }
        None
    }

    pub(crate) fn head(&self) -> Option<usize> {
        let mut head: Option<usize> = None;
        let mut index = 0;
        while index < PLAYOUT_PACKET_SLOTS {
            if self.used[index] {
                head = match head {
                    Some(oldest) if self.slots[oldest].timestamp <= self.slots[index].timestamp => {
                        Some(oldest)
                    }
                    _ => Some(index),
                };
            }
            index += 1;
        }
        head
    }

    pub(crate) fn remove(&mut self, index: usize) {
        assert!(self.used[index]);
        self.used[index] = false;
        self.count -= 1;
    }

    pub(crate) fn discard_before(&mut self, timestamp: i64) -> usize {
        let mut discarded = 0;
        let mut index = 0;
        while index < PLAYOUT_PACKET_SLOTS {
            if self.used[index] && self.slots[index].timestamp < timestamp {
                self.remove(index);
                discarded += 1;
            }
            index += 1;
        }
        discarded
    }

    pub(crate) fn span_from(&self, timestamp: i64) -> i64 {
        let mut end: Option<i64> = None;
        let mut index = 0;
        while index < PLAYOUT_PACKET_SLOTS {
            if self.used[index] {
                let slot = &self.slots[index];
                let slot_end =
                    slot.timestamp + i64::try_from(slot.samples).expect("a frame fits i64");
                end = match end {
                    Some(latest) if latest > slot_end => Some(latest),
                    _ => Some(slot_end),
                };
            }
            index += 1;
        }
        match end {
            Some(end) => (end - timestamp).max(0),
            None => 0,
        }
    }
}
