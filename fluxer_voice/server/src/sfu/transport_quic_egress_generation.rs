// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::collections::hash_map::Entry;

use crate::sfu::session::{SessionKey, TrackSource};

use super::QUIC_SINK_GENERATIONS_MAX;

#[derive(Clone, PartialEq, Eq, Hash)]
pub(super) struct SinkGenerationKey {
    publisher: SessionKey,
    source: TrackSource,
}

impl SinkGenerationKey {
    fn new(publisher: &SessionKey, source: TrackSource) -> Self {
        Self {
            publisher: publisher.clone(),
            source,
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) struct SinkGeneration {
    pub(super) slot: usize,
    pub(super) generation: u64,
}

#[derive(Default)]
struct SinkGenerationSlot {
    generation: u64,
    references: usize,
    key: Option<SinkGenerationKey>,
}

pub(super) struct SinkGenerations {
    entries: HashMap<SinkGenerationKey, usize>,
    slots: Vec<SinkGenerationSlot>,
    free_slots: Vec<usize>,
}

impl SinkGenerations {
    pub(super) fn new() -> Self {
        Self {
            entries: HashMap::with_capacity(QUIC_SINK_GENERATIONS_MAX),
            slots: Vec::with_capacity(QUIC_SINK_GENERATIONS_MAX),
            free_slots: Vec::with_capacity(QUIC_SINK_GENERATIONS_MAX),
        }
    }

    pub(super) fn acquire(
        &mut self,
        publisher: &SessionKey,
        source: TrackSource,
    ) -> SinkGeneration {
        let registered = self.entries.len();
        let vacant = match self
            .entries
            .entry(SinkGenerationKey::new(publisher, source))
        {
            Entry::Occupied(occupied) => {
                let slot_index = *occupied.get();
                let slot = &mut self.slots[slot_index];
                assert!(slot.references > 0);
                slot.references = slot
                    .references
                    .checked_add(1)
                    .expect("sink generation reference count exhausted");
                return SinkGeneration {
                    slot: slot_index,
                    generation: slot.generation,
                };
            }
            Entry::Vacant(vacant) => vacant,
        };
        assert!(registered < QUIC_SINK_GENERATIONS_MAX);
        let slot_index = if let Some(slot_index) = self.free_slots.pop() {
            slot_index
        } else {
            assert!(self.slots.len() < QUIC_SINK_GENERATIONS_MAX);
            self.slots.push(SinkGenerationSlot::default());
            self.slots.len() - 1
        };
        let slot = &mut self.slots[slot_index];
        assert_eq!(slot.references, 0);
        assert!(slot.key.is_none());
        slot.generation = 0;
        slot.references = 1;
        slot.key = Some(vacant.key().clone());
        vacant.insert(slot_index);
        SinkGeneration {
            slot: slot_index,
            generation: slot.generation,
        }
    }

    pub(super) fn is_current(&self, sink_generation: SinkGeneration) -> bool {
        assert!(sink_generation.slot < self.slots.len());
        let slot = &self.slots[sink_generation.slot];
        assert!(slot.references > 0);
        sink_generation.generation == slot.generation
    }

    pub(super) fn release(
        &mut self,
        publisher: &SessionKey,
        source: TrackSource,
        sink_generation: SinkGeneration,
    ) {
        assert!(sink_generation.slot < self.slots.len());
        let slot = &mut self.slots[sink_generation.slot];
        let key = slot
            .key
            .as_ref()
            .expect("referenced sink generation is registered");
        assert!(key.publisher == *publisher && key.source == source);
        assert!(slot.references > 0);
        assert!(sink_generation.generation <= slot.generation);
        slot.references = slot
            .references
            .checked_sub(1)
            .expect("sink generation reference count underflow");
        if slot.references > 0 {
            return;
        }
        let key = slot
            .key
            .take()
            .expect("referenced sink generation is registered");
        assert_eq!(self.entries.remove(&key), Some(sink_generation.slot));
        assert!(self.free_slots.len() < QUIC_SINK_GENERATIONS_MAX);
        self.free_slots.push(sink_generation.slot);
    }

    pub(super) fn advance_sink(&mut self, publisher: &SessionKey, source: TrackSource) {
        self.advance_exact(publisher, source);
        if source.is_video() {
            self.advance_exact(publisher, TrackSource::Rtx);
        }
    }

    pub(super) fn advance_all(&mut self) {
        for slot_index in self.entries.values().copied() {
            let slot = &mut self.slots[slot_index];
            assert!(slot.references > 0);
            slot.generation = slot
                .generation
                .checked_add(1)
                .expect("sink generation exhausted");
        }
    }

    fn advance_exact(&mut self, publisher: &SessionKey, source: TrackSource) {
        let key = SinkGenerationKey::new(publisher, source);
        let Some(slot_index) = self.entries.get(&key).copied() else {
            return;
        };
        let slot = &mut self.slots[slot_index];
        assert!(slot.references > 0);
        slot.generation = slot
            .generation
            .checked_add(1)
            .expect("sink generation exhausted");
    }
}
