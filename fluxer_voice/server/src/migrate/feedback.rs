// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, HashMap, VecDeque};
use std::hash::Hash;
use std::time::{Duration, Instant};

use bytes::Bytes;
use fluxer_voice_protocol::link::LINK_RETRANSMIT_BUFFER_MS;
use fluxer_voice_protocol::link::room::{Feedback, RoomMessage};
use fluxer_voice_protocol::media_contract::RTCP_NACK_SEQUENCES_MAX;

use crate::sfu::forward::{BWE_ESTIMATE_STALE, KEYFRAME_PLI_COALESCE_INTERVAL, REMB_EMIT_INTERVAL};

pub const RETRANSMIT_WINDOW: Duration = Duration::from_millis(LINK_RETRANSMIT_BUFFER_MS as u64);
pub const RETRANSMIT_PACKETS_MAX: usize = 8_192;
const LOSS_TRACKED_MAX: usize = 1_024;

#[derive(Debug, Default)]
pub struct LinkKeyframeRequests {
    last: HashMap<u32, Instant>,
}

impl LinkKeyframeRequests {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn request(&mut self, ssrc: u32, full: bool, now: Instant) -> Option<RoomMessage> {
        assert!(ssrc != 0);
        if let Some(last) = self.last.get(&ssrc)
            && now.saturating_duration_since(*last) < KEYFRAME_PLI_COALESCE_INTERVAL
        {
            return None;
        }
        self.last.insert(ssrc, now);
        Some(RoomMessage::Feedback {
            ssrc,
            kind: if full { Feedback::Fir } else { Feedback::Pli },
        })
    }

    pub fn keyframe_arrived(&mut self, ssrc: u32) {
        self.last.remove(&ssrc);
    }

    pub fn forget(&mut self, ssrc: u32) {
        self.last.remove(&ssrc);
    }

    pub fn prune(&mut self, now: Instant) {
        self.last.retain(|_, last| {
            now.saturating_duration_since(*last) < KEYFRAME_PLI_COALESCE_INTERVAL
        });
    }
}

#[derive(Debug)]
struct RembEntry<S> {
    senders: HashMap<S, (u32, Instant)>,
    sent: Option<(u32, Instant)>,
}

impl<S> Default for RembEntry<S> {
    fn default() -> Self {
        Self {
            senders: HashMap::new(),
            sent: None,
        }
    }
}

#[derive(Debug)]
pub struct LinkRembs<S> {
    entries: HashMap<u32, RembEntry<S>>,
}

impl<S> Default for LinkRembs<S> {
    fn default() -> Self {
        Self {
            entries: HashMap::new(),
        }
    }
}

impl<S: Eq + Hash> LinkRembs<S> {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn observe(
        &mut self,
        media_ssrc: u32,
        sender: S,
        bitrate_bps: u32,
        now: Instant,
    ) -> Option<u32> {
        assert!(bitrate_bps > 0);
        let entry = self.entries.entry(media_ssrc).or_default();
        entry.senders.insert(sender, (bitrate_bps, now));
        entry
            .senders
            .retain(|_, (_, at)| now.saturating_duration_since(*at) < BWE_ESTIMATE_STALE);
        let aggregate = entry
            .senders
            .values()
            .map(|(bitrate, _)| *bitrate)
            .max()
            .expect("the observed sender is fresh");
        if entry.sent.is_some_and(|(sent, at)| {
            sent == aggregate && now.saturating_duration_since(at) < REMB_EMIT_INTERVAL
        }) {
            return None;
        }
        entry.sent = Some((aggregate, now));
        Some(aggregate)
    }

    pub fn forget(&mut self, media_ssrc: u32) {
        self.entries.remove(&media_ssrc);
    }

    pub fn forget_sender(&mut self, sender: &S) {
        for entry in self.entries.values_mut() {
            entry.senders.remove(sender);
        }
    }

    pub fn prune(&mut self, now: Instant) {
        self.entries.retain(|_, entry| {
            entry
                .senders
                .retain(|_, (_, at)| now.saturating_duration_since(*at) < BWE_ESTIMATE_STALE);
            !entry.senders.is_empty()
                || entry
                    .sent
                    .is_some_and(|(_, at)| now.saturating_duration_since(at) < REMB_EMIT_INTERVAL)
        });
    }
}

#[derive(Debug)]
struct StoredPacket {
    at: Instant,
    packet: Bytes,
}

#[derive(Debug, Default)]
pub struct RetransmitBuffer {
    first: u16,
    slots: VecDeque<Option<StoredPacket>>,
    stored: usize,
}

const _: () = assert!(RETRANSMIT_PACKETS_MAX <= 0x8000);

impl RetransmitBuffer {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn len(&self) -> usize {
        self.stored
    }

    pub fn is_empty(&self) -> bool {
        self.stored == 0
    }

    fn pop_front(&mut self) {
        if let Some(Some(_)) = self.slots.pop_front() {
            self.stored -= 1;
        }
        self.first = self.first.wrapping_add(1);
    }

    fn expire(&mut self, now: Instant) {
        while let Some(front) = self.slots.front() {
            let keep = front
                .as_ref()
                .is_some_and(|stored| now.saturating_duration_since(stored.at) < RETRANSMIT_WINDOW);
            if keep && self.slots.len() <= RETRANSMIT_PACKETS_MAX {
                break;
            }
            self.pop_front();
        }
    }

    fn clear_at(&mut self, sequence: u16) {
        self.slots.clear();
        self.stored = 0;
        self.first = sequence;
    }

    pub fn store(&mut self, sequence: u16, packet: Bytes, now: Instant) {
        self.expire(now);
        if self.slots.is_empty() {
            self.first = sequence;
        }
        let ahead = usize::from(sequence.wrapping_sub(self.first));
        if ahead >= 0x8000 {
            let behind = usize::from(self.first.wrapping_sub(sequence));
            if behind + self.slots.len() > RETRANSMIT_PACKETS_MAX {
                self.clear_at(sequence);
            } else {
                for _ in 0..behind {
                    self.slots.push_front(None);
                }
                self.first = sequence;
            }
        } else if ahead >= RETRANSMIT_PACKETS_MAX {
            let excess = ahead + 1 - RETRANSMIT_PACKETS_MAX;
            if excess >= self.slots.len() {
                self.clear_at(sequence);
            } else {
                for _ in 0..excess {
                    self.pop_front();
                }
            }
        }
        let index = usize::from(sequence.wrapping_sub(self.first));
        while self.slots.len() <= index {
            self.slots.push_back(None);
        }
        let slot = &mut self.slots[index];
        if slot.is_none() {
            self.stored += 1;
        }
        *slot = Some(StoredPacket { at: now, packet });
        self.expire(now);
    }

    pub fn get(&mut self, sequence: u16, now: Instant) -> Option<Bytes> {
        self.expire(now);
        let index = usize::from(sequence.wrapping_sub(self.first));
        self.slots
            .get(index)?
            .as_ref()
            .map(|stored| stored.packet.clone())
    }
}

#[derive(Debug, Default, Eq, PartialEq)]
pub struct NackPlan {
    pub answered: Vec<Bytes>,
    pub relay: Option<RoomMessage>,
}

#[derive(Debug, Default)]
pub struct NackRouter {
    history: HashMap<u32, RetransmitBuffer>,
}

impl NackRouter {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn record(&mut self, ssrc: u32, sequence: u16, packet: Bytes, now: Instant) {
        self.history
            .entry(ssrc)
            .or_default()
            .store(sequence, packet, now);
    }

    pub fn retain(&mut self, mut keep: impl FnMut(u32) -> bool) {
        self.history.retain(|ssrc, _| keep(*ssrc));
    }

    pub fn prune(&mut self, now: Instant) {
        self.history.retain(|_, history| {
            history.expire(now);
            !history.is_empty()
        });
    }

    pub fn tracks(&self, ssrc: u32) -> bool {
        self.history.contains_key(&ssrc)
    }

    pub fn holds(&mut self, ssrc: u32, sequence: u16, now: Instant) -> bool {
        self.history
            .get_mut(&ssrc)
            .is_some_and(|history| history.get(sequence, now).is_some())
    }

    pub fn answer(&mut self, ssrc: u32, sequences: &[u16], now: Instant) -> NackPlan {
        let mut answered = Vec::new();
        let mut missing = Vec::new();
        let history = self.history.get_mut(&ssrc);
        match history {
            Some(history) => {
                for sequence in sequences {
                    match history.get(*sequence, now) {
                        Some(packet) => answered.push(packet),
                        None => missing.push(*sequence),
                    }
                }
            }
            None => missing.extend_from_slice(sequences),
        }
        missing.truncate(RTCP_NACK_SEQUENCES_MAX);
        let relay = (!missing.is_empty()).then(|| RoomMessage::Feedback {
            ssrc,
            kind: Feedback::Nack(missing),
        });
        NackPlan { answered, relay }
    }
}

#[derive(Debug, Default)]
pub struct LinkLossDetector {
    highest: Option<u16>,
    missing: BTreeMap<u16, Instant>,
}

impl LinkLossDetector {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn observe(&mut self, sequence: u16, now: Instant) -> Vec<u16> {
        self.missing.remove(&sequence);
        self.missing
            .retain(|_, since| now.saturating_duration_since(*since) < RETRANSMIT_WINDOW);
        let Some(highest) = self.highest else {
            self.highest = Some(sequence);
            return Vec::new();
        };
        let ahead = sequence.wrapping_sub(highest);
        if ahead == 0 || ahead >= 0x8000 {
            return Vec::new();
        }
        self.highest = Some(sequence);
        let gap = usize::from(ahead - 1);
        if gap == 0 {
            return Vec::new();
        }
        let gap = gap.min(LOSS_TRACKED_MAX);
        let mut lost = Vec::with_capacity(gap.min(RTCP_NACK_SEQUENCES_MAX));
        for back in (1..=gap).rev() {
            let lost_sequence = sequence.wrapping_sub(back as u16);
            self.missing.insert(lost_sequence, now);
            if lost.len() < RTCP_NACK_SEQUENCES_MAX {
                lost.push(lost_sequence);
            }
        }
        while self.missing.len() > LOSS_TRACKED_MAX {
            self.missing.pop_first();
        }
        lost
    }

    pub fn outstanding(&self) -> usize {
        self.missing.len()
    }
}
