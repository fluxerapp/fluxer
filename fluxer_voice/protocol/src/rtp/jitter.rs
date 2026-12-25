// SPDX-License-Identifier: AGPL-3.0-or-later

use bytes::Bytes;

use crate::rtp::VoiceRtpError;

pub const JITTER_CAP_PACKETS_MAX: usize = 1024;

const SEQ_RANGE: i64 = 1 << 16;

const SEQ_HALF_RANGE: i64 = 1 << 15;

const JITTER_HEAP_LEVELS_MAX: usize = 11;

const _: () = assert!(1usize << (JITTER_HEAP_LEVELS_MAX - 1) >= JITTER_CAP_PACKETS_MAX);

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct JitterPacket {
    pub payload_type: u8,
    pub sequence: u16,
    pub timestamp: u32,
    pub marker: bool,
    pub payload: Bytes,
}

pub struct JitterBuffer {
    capacity: usize,
    slots: Vec<JitterSlot>,
    unwrapper: SequenceUnwrapper,
    base_extended: Option<i64>,
    next_pop: u64,
}

struct JitterSlot {
    key: u64,
    packet: JitterPacket,
}

#[derive(Debug, Clone, Copy, Default)]
struct SequenceUnwrapper {
    last_extended: Option<i64>,
}

impl SequenceUnwrapper {
    fn unwrap(&mut self, sequence: u16) -> i64 {
        let sequence = i64::from(sequence);
        let Some(last) = self.last_extended else {
            self.last_extended = Some(sequence);
            return sequence;
        };
        let last_low = last.rem_euclid(SEQ_RANGE);
        let mut delta = sequence - last_low;
        if delta < -SEQ_HALF_RANGE {
            delta += SEQ_RANGE;
        } else if delta >= SEQ_HALF_RANGE {
            delta -= SEQ_RANGE;
        }
        let extended = last + delta;
        if extended > last {
            self.last_extended = Some(extended);
        }
        extended
    }
}

impl JitterBuffer {
    pub fn new(capacity: usize) -> Result<Self, VoiceRtpError> {
        if capacity == 0 {
            return Err(VoiceRtpError::JitterCapacity { capacity });
        }
        if capacity > JITTER_CAP_PACKETS_MAX {
            return Err(VoiceRtpError::JitterCapacity { capacity });
        }
        assert!(capacity > 0);
        assert!(capacity <= JITTER_CAP_PACKETS_MAX);
        Ok(Self {
            capacity,
            slots: Vec::with_capacity(capacity),
            unwrapper: SequenceUnwrapper::default(),
            base_extended: None,
            next_pop: 0,
        })
    }

    pub fn push(&mut self, packet: JitterPacket) {
        assert!(self.slots.len() <= self.capacity);
        assert!(self.slots.capacity() >= self.capacity);
        let key = self.key_for(packet.sequence);
        if key < self.next_pop {
            return;
        }
        if let Some(slot) = self.slots.iter_mut().find(|slot| slot.key == key) {
            slot.packet = packet;
            return;
        }
        if self.slots.len() == self.capacity {
            let oldest_key = self.slots[0].key;
            if key < oldest_key {
                self.next_pop = key
                    .checked_add(1)
                    .expect("bounded jitter sequence key fits u64");
                return;
            }
            self.evict_oldest();
        }
        self.push_slot(JitterSlot { key, packet });
        assert!(self.slots.len() <= self.capacity);
        assert!(self.slots.capacity() >= self.capacity);
    }

    #[must_use]
    pub fn len(&self) -> usize {
        assert!(self.slots.len() <= self.capacity);
        self.slots.len()
    }

    #[must_use]
    pub fn is_empty(&self) -> bool {
        self.slots.is_empty()
    }

    pub fn reset(&mut self) {
        assert!(self.slots.len() <= self.capacity);
        assert!(self.slots.capacity() >= self.capacity);
        self.slots.clear();
        self.unwrapper = SequenceUnwrapper::default();
        self.base_extended = None;
        self.next_pop = 0;
        assert!(self.slots.is_empty());
        assert!(self.slots.capacity() >= self.capacity);
    }

    fn pop(&mut self) -> Option<JitterPacket> {
        assert!(self.slots.len() <= self.capacity);
        let slot = self.pop_oldest()?;
        assert!(slot.key >= self.next_pop);
        assert!(slot.key < u64::MAX);
        self.next_pop = slot
            .key
            .checked_add(1)
            .expect("bounded jitter sequence key fits u64");
        Some(slot.packet)
    }

    pub fn pop_ready(&mut self, hold_depth: usize) -> Option<JitterPacket> {
        assert!(self.slots.len() <= self.capacity);
        assert!(hold_depth < self.capacity);
        if self.slots.len() <= hold_depth {
            return None;
        }
        self.pop()
    }

    fn evict_oldest(&mut self) {
        assert!(!self.slots.is_empty());
        let slot = self
            .pop_oldest()
            .expect("non-empty jitter heap has an oldest packet");
        assert!(slot.key >= self.next_pop);
        assert!(slot.key < u64::MAX);
        self.next_pop = slot
            .key
            .checked_add(1)
            .expect("bounded jitter sequence key fits u64");
    }

    fn push_slot(&mut self, slot: JitterSlot) {
        assert!(self.slots.len() < self.capacity);
        self.slots.push(slot);
        let mut index = self.slots.len() - 1;
        for _ in 0..JITTER_HEAP_LEVELS_MAX {
            if index == 0 {
                break;
            }
            let parent = (index - 1) / 2;
            if self.slots[parent].key <= self.slots[index].key {
                break;
            }
            self.slots.swap(parent, index);
            index = parent;
        }
        assert!(self.slots.len() <= self.capacity);
    }

    fn pop_oldest(&mut self) -> Option<JitterSlot> {
        let last = self.slots.pop()?;
        if self.slots.is_empty() {
            return Some(last);
        }
        let oldest = std::mem::replace(&mut self.slots[0], last);
        let mut index = 0usize;
        for _ in 0..JITTER_HEAP_LEVELS_MAX {
            let left = index * 2 + 1;
            if left >= self.slots.len() {
                break;
            }
            let right = left + 1;
            let child = if right < self.slots.len() {
                if self.slots[right].key < self.slots[left].key {
                    right
                } else {
                    left
                }
            } else {
                left
            };
            if self.slots[index].key <= self.slots[child].key {
                break;
            }
            self.slots.swap(index, child);
            index = child;
        }
        Some(oldest)
    }

    fn key_for(&mut self, sequence: u16) -> u64 {
        let extended = self.unwrapper.unwrap(sequence);
        let base = match self.base_extended {
            Some(base) => base,
            None => {
                let base = extended - SEQ_HALF_RANGE;
                self.base_extended = Some(base);
                base
            }
        };
        let anchored = extended - base;
        assert!(anchored >= 0);
        u64::try_from(anchored).expect("non-negative jitter sequence key fits u64")
    }
}
