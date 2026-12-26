// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::sync::Arc;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::rtp::{retransmit_history, retransmit_history_packets};

use super::{EgressPayload, IngestMeta, MediaCodec, SessionKey};

const SEQUENCE_HALF_RANGE: u16 = 0x8000;
const TIMESTAMP_HALF_RANGE: u32 = 0x8000_0000;
const RESEND_LEDGER_SLOTS: usize = 256;
const RESEND_ROUND_TRIP_MARGIN: Duration = Duration::from_millis(5);

const _: () = assert!(RESEND_LEDGER_SLOTS.is_power_of_two());
const _: () = assert!(RESEND_LEDGER_SLOTS <= 1 << 16);

#[derive(Clone, Default)]
pub(super) struct ResendLedger {
    slots: Vec<Option<(u16, Instant)>>,
}

impl ResendLedger {
    fn slot(sequence: u16) -> usize {
        usize::from(sequence) % RESEND_LEDGER_SLOTS
    }

    pub(super) fn admits(&self, sequence: u16, now: Instant, round_trip: Option<Duration>) -> bool {
        let Some(&Some((resent, resent_at))) = self.slots.get(Self::slot(sequence)) else {
            return true;
        };
        if resent != sequence {
            return true;
        }
        let guard = round_trip.unwrap_or(Duration::ZERO) + RESEND_ROUND_TRIP_MARGIN;
        now.saturating_duration_since(resent_at) >= guard
    }

    pub(super) fn record(&mut self, sequence: u16, now: Instant) {
        if self.slots.is_empty() {
            self.slots = vec![None; RESEND_LEDGER_SLOTS];
        }
        assert_eq!(self.slots.len(), RESEND_LEDGER_SLOTS);
        self.slots[Self::slot(sequence)] = Some((sequence, now));
        assert!(!self.admits(sequence, now, None));
    }
}

#[derive(Clone)]
pub(super) struct HistoryPacket {
    pub(super) meta: IngestMeta,
    pub(super) payload: EgressPayload,
    pub(super) ingress_rid: Option<Arc<str>>,
    pub(super) codec: Option<MediaCodec>,
    stored_at: Instant,
}

impl HistoryPacket {
    pub(super) fn new(
        meta: &IngestMeta,
        payload: EgressPayload,
        ingress_rid: Option<Arc<str>>,
        codec: Option<MediaCodec>,
        stored_at: Instant,
    ) -> Self {
        Self {
            meta: meta.clone(),
            payload,
            ingress_rid,
            codec,
            stored_at,
        }
    }
}

#[derive(Clone, Default)]
struct Slot {
    extended: u64,
    packet: Option<HistoryPacket>,
}

struct LayerRing {
    ssrc: u32,
    slots: Vec<Slot>,
    newest: Option<(u64, u32)>,
}

fn extend_sequence(newest: Option<u64>, sequence: u16) -> u64 {
    let Some(newest) = newest else {
        return (1 << 16) + u64::from(sequence);
    };
    let forward = sequence.wrapping_sub(newest as u16);
    if forward < SEQUENCE_HALF_RANGE {
        newest + u64::from(forward)
    } else {
        newest.saturating_sub(u64::from(forward.wrapping_neg()))
    }
}

fn timestamp_after(value: u32, reference: u32) -> bool {
    let forward = value.wrapping_sub(reference);
    forward != 0 && forward < TIMESTAMP_HALF_RANGE
}

impl LayerRing {
    fn with_capacity(ssrc: u32, capacity: usize) -> Self {
        assert!(capacity > 0);
        Self {
            ssrc,
            slots: vec![Slot::default(); capacity],
            newest: None,
        }
    }

    fn capacity(&self) -> usize {
        self.slots.len()
    }

    fn slot(&self, extended: u64) -> usize {
        usize::try_from(extended % self.capacity() as u64).expect("a ring slot fits usize")
    }

    fn clear(&mut self) {
        self.slots.fill(Slot::default());
        self.newest = None;
    }

    fn store(&mut self, packet: HistoryPacket) {
        let extended = extend_sequence(self.newest.map(|(newest, _)| newest), packet.meta.sequence);
        let capacity = self.capacity() as u64;
        if let Some((newest, newest_timestamp)) = self.newest {
            let restarted = extended > newest + capacity
                || (extended < newest && timestamp_after(packet.meta.timestamp, newest_timestamp));
            if restarted {
                self.clear();
                return self.store(packet);
            }
            if extended + capacity <= newest {
                return;
            }
        }
        if self.newest.is_none_or(|(newest, _)| extended > newest) {
            self.newest = Some((extended, packet.meta.timestamp));
        }
        let slot = self.slot(extended);
        self.slots[slot] = Slot {
            extended,
            packet: Some(packet),
        };
    }

    fn find(&self, sequence: u16, now: Instant, age: Duration) -> Option<&HistoryPacket> {
        let (newest, _) = self.newest?;
        let extended = extend_sequence(Some(newest), sequence);
        if extended > newest || newest - extended >= self.capacity() as u64 {
            return None;
        }
        let slot = &self.slots[self.slot(extended)];
        let packet = slot.packet.as_ref()?;
        let fresh = now
            .checked_duration_since(packet.stored_at)
            .is_some_and(|elapsed| elapsed <= age);
        (slot.extended == extended && fresh).then_some(packet)
    }

    fn resized(&self, capacity: usize) -> Self {
        let mut ring = Self::with_capacity(self.ssrc, capacity);
        let Some((newest, timestamp)) = self.newest else {
            return ring;
        };
        ring.newest = Some((newest, timestamp));
        let kept = (capacity.min(self.capacity()) as u64).min(newest + 1);
        for extended in newest + 1 - kept..=newest {
            let slot = &self.slots[self.slot(extended)];
            if slot.extended == extended && slot.packet.is_some() {
                let index = ring.slot(extended);
                ring.slots[index] = slot.clone();
            }
        }
        ring
    }
}

pub(super) struct PacketHistory {
    publishers: HashMap<SessionKey, Vec<LayerRing>>,
    round_trips: HashMap<SessionKey, Duration>,
    age: Duration,
}

impl Default for PacketHistory {
    fn default() -> Self {
        Self {
            publishers: HashMap::new(),
            round_trips: HashMap::new(),
            age: retransmit_history(None),
        }
    }
}

impl PacketHistory {
    pub(super) fn round_trip(&self, session: &SessionKey) -> Option<Duration> {
        self.round_trips.get(session).copied()
    }

    pub(super) fn observe_round_trip(&mut self, session: &SessionKey, rtt: Duration) {
        if let Some(known) = self.round_trips.get_mut(session) {
            *known = rtt;
        } else {
            self.round_trips.insert(session.clone(), rtt);
        }
    }

    pub(super) fn forget(&mut self, session: &SessionKey) {
        self.publishers.remove(session);
        self.round_trips.remove(session);
    }

    pub(super) fn forget_publisher(&mut self, publisher: &SessionKey) {
        self.publishers.remove(publisher);
    }

    pub(super) fn begin_sizing(&mut self, live: impl Fn(&SessionKey) -> bool) {
        self.round_trips.retain(|session, _| live(session));
        self.publishers.retain(|session, _| live(session));
        self.age = retransmit_history(self.round_trips.values().copied().max());
    }

    pub(super) fn reserve(&mut self, publisher: &SessionKey, layers: &[(u32, u32)]) {
        if layers.is_empty() {
            self.publishers.remove(publisher);
            return;
        }
        let age = self.age;
        let rings = match self.publishers.get_mut(publisher) {
            Some(rings) => rings,
            None => self.publishers.entry(publisher.clone()).or_default(),
        };
        rings.retain(|ring| layers.iter().any(|(ssrc, _)| *ssrc == ring.ssrc));
        for &(ssrc, ceiling_bps) in layers {
            let wanted = retransmit_history_packets(u64::from(ceiling_bps), age);
            match rings.iter_mut().find(|ring| ring.ssrc == ssrc) {
                Some(ring) => {
                    let capacity = ring.capacity();
                    if wanted > capacity || wanted.saturating_mul(4) < capacity {
                        *ring = ring.resized(wanted);
                    }
                }
                None => rings.push(LayerRing::with_capacity(ssrc, wanted)),
            }
        }
    }

    pub(super) fn store(&mut self, publisher: &SessionKey, packet: HistoryPacket) {
        let Some(rings) = self.publishers.get_mut(publisher) else {
            return;
        };
        if let Some(ring) = rings.iter_mut().find(|ring| ring.ssrc == packet.meta.ssrc) {
            ring.store(packet);
        }
    }

    pub(super) fn find(
        &self,
        publisher: &SessionKey,
        ssrc: u32,
        sequence: u16,
        now: Instant,
    ) -> Option<&HistoryPacket> {
        self.publishers
            .get(publisher)?
            .iter()
            .find(|ring| ring.ssrc == ssrc)?
            .find(sequence, now, self.age)
    }
}
