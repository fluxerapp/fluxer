// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::HashMap;
use std::sync::Arc;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::link::room::DedupeWindow;
use fluxer_voice_protocol::link::{
    LINK_DEDUPE_WINDOW_PACKETS, LINK_DEDUPE_WINDOW_PACKETS_MAX, link_dedupe_window_packets,
};

const RATE_PERIOD: Duration = Duration::from_secs(1);
const WORD_BITS: u64 = u64::BITS as u64;

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum DedupeVerdict {
    Fresh,
    Duplicate,
    Stale,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum IngestRoute {
    Decide,
    Alternate,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum UnionVerdict {
    Forward,
    Duplicate,
    Stale,
    Alternate,
}

fn unwrap_sequence(highest: u64, sequence: u16) -> u64 {
    let candidate = (highest & !0xffff) | u64::from(sequence);
    let below = candidate.checked_sub(0x1_0000);
    let above = candidate + 0x1_0000;
    let distance = |value: u64| value.abs_diff(highest);
    let mut best = candidate;
    if let Some(below) = below
        && distance(below) < distance(best)
    {
        best = below;
    }
    if distance(above) < distance(best) {
        best = above;
    }
    best
}

#[derive(Clone, Debug)]
struct RateMeter {
    period_start: Option<Instant>,
    count: u32,
    last_rate: u32,
}

impl RateMeter {
    const fn new() -> Self {
        Self {
            period_start: None,
            count: 0,
            last_rate: 0,
        }
    }

    fn observe(&mut self, now: Instant) -> u32 {
        let start = *self.period_start.get_or_insert(now);
        let elapsed = now.saturating_duration_since(start);
        if elapsed >= RATE_PERIOD {
            let millis = u64::try_from(elapsed.as_millis())
                .unwrap_or(u64::MAX)
                .max(1);
            let rate = u64::from(self.count) * 1_000 / millis;
            self.last_rate = u32::try_from(rate).unwrap_or(u32::MAX);
            self.period_start = Some(now);
            self.count = 0;
        }
        self.count = self.count.saturating_add(1);
        self.last_rate.max(self.count)
    }
}

#[derive(Clone, Debug)]
pub struct SequenceWindow {
    highest: Option<u64>,
    words: Vec<u64>,
    depth: u64,
    rate: RateMeter,
}

impl Default for SequenceWindow {
    fn default() -> Self {
        Self::new()
    }
}

impl SequenceWindow {
    pub fn new() -> Self {
        let packets = u64::from(LINK_DEDUPE_WINDOW_PACKETS);
        Self {
            highest: None,
            words: vec![0; (packets / WORD_BITS) as usize],
            depth: packets,
            rate: RateMeter::new(),
        }
    }

    pub fn packets(&self) -> u64 {
        self.words.len() as u64 * WORD_BITS
    }

    pub fn highest(&self) -> Option<u64> {
        self.highest
    }

    fn bit(&self, back: u64) -> bool {
        assert!(back < self.packets());
        self.words[(back / WORD_BITS) as usize] & (1 << (back % WORD_BITS)) != 0
    }

    fn set(&mut self, back: u64) {
        assert!(back < self.packets());
        self.words[(back / WORD_BITS) as usize] |= 1 << (back % WORD_BITS);
    }

    fn shift(&mut self, by: u64) {
        let packets = self.packets();
        if by >= packets {
            self.words.fill(0);
            return;
        }
        let word_shift = (by / WORD_BITS) as usize;
        let bit_shift = (by % WORD_BITS) as u32;
        let len = self.words.len();
        for index in (0..len).rev() {
            let source = index.checked_sub(word_shift);
            let high = source.map_or(0, |source| self.words[source]);
            let low = source
                .and_then(|source| source.checked_sub(1))
                .map_or(0, |source| self.words[source]);
            self.words[index] = if bit_shift == 0 {
                high
            } else {
                (high << bit_shift) | (low >> (WORD_BITS as u32 - bit_shift))
            };
        }
    }

    fn grow(&mut self, packets_per_second: u32) {
        let wanted = u64::from(link_dedupe_window_packets(packets_per_second));
        if wanted <= self.packets() {
            return;
        }
        assert!(wanted <= u64::from(LINK_DEDUPE_WINDOW_PACKETS_MAX));
        assert!(wanted.is_power_of_two());
        self.words.resize((wanted / WORD_BITS) as usize, 0);
    }

    pub fn admit(&mut self, sequence: u16, now: Instant) -> DedupeVerdict {
        let rate = self.rate.observe(now);
        self.grow(rate);
        self.note(sequence)
    }

    pub fn merge(&mut self, window: &DedupeWindow) {
        let Some(span) = window.packets().checked_sub(1) else {
            return;
        };
        let oldest = window.highest_ext_seq.saturating_sub(span);
        for ext_seq in oldest..=window.highest_ext_seq {
            if window.contains(ext_seq) {
                self.note(ext_seq as u16);
            }
        }
    }

    fn note(&mut self, sequence: u16) -> DedupeVerdict {
        let Some(highest) = self.highest else {
            self.highest = Some(u64::from(sequence) + 0x1_0000);
            self.set(0);
            return DedupeVerdict::Fresh;
        };
        let extended = unwrap_sequence(highest, sequence);
        if extended > highest {
            let ahead = extended - highest;
            self.shift(ahead);
            self.depth = self.depth.saturating_add(ahead).min(self.packets());
            self.highest = Some(extended);
            self.set(0);
            return DedupeVerdict::Fresh;
        }
        let back = highest - extended;
        if back >= self.depth {
            return DedupeVerdict::Stale;
        }
        if self.bit(back) {
            return DedupeVerdict::Duplicate;
        }
        self.set(back);
        DedupeVerdict::Fresh
    }

    pub fn export(&self, ssrc: u32) -> Option<DedupeWindow> {
        let highest = self.highest?;
        let bytes = (self.packets() / 8) as usize;
        let mut seen = vec![0u8; bytes];
        for back in 0..self.depth.min(self.packets()) {
            if self.bit(back) {
                seen[(back / 8) as usize] |= 1 << (back % 8);
            }
        }
        Some(DedupeWindow {
            ssrc,
            highest_ext_seq: highest,
            seen,
        })
    }

    pub fn import(window: &DedupeWindow) -> Self {
        let packets = window.packets();
        assert!(packets.is_power_of_two());
        assert!(packets >= u64::from(LINK_DEDUPE_WINDOW_PACKETS));
        let mut imported = Self {
            highest: Some(window.highest_ext_seq),
            words: vec![0; (packets / WORD_BITS).max(1) as usize],
            depth: packets,
            rate: RateMeter::new(),
        };
        for back in 0..packets {
            if window.contains(window.highest_ext_seq.saturating_sub(back))
                && back <= window.highest_ext_seq
            {
                imported.set(back);
            }
        }
        imported
    }
}

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct UnionCounters {
    pub forwarded: u64,
    pub duplicates: u64,
    pub stale: u64,
    pub alternates: u64,
}

#[derive(Debug, Default)]
pub struct UnionIngest {
    windows: HashMap<u32, SequenceWindow>,
    deferred: HashMap<u32, Arc<str>>,
    counters: UnionCounters,
}

impl UnionIngest {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn counters(&self) -> UnionCounters {
        self.counters
    }

    pub fn route(&self, ssrc: u32) -> IngestRoute {
        if self.deferred.contains_key(&ssrc) {
            IngestRoute::Alternate
        } else {
            IngestRoute::Decide
        }
    }

    pub fn decider_for(&self, ssrc: u32) -> Option<&Arc<str>> {
        self.deferred.get(&ssrc)
    }

    pub fn defer_to(&mut self, ssrc: u32, decider: Arc<str>) -> Option<DedupeWindow> {
        assert!(ssrc != 0);
        let window = self
            .windows
            .remove(&ssrc)
            .and_then(|window| window.export(ssrc));
        self.deferred.insert(ssrc, decider);
        window
    }

    pub fn decide(&mut self, window: Option<&DedupeWindow>, ssrc: u32) {
        assert!(ssrc != 0);
        assert!(window.is_none_or(|window| window.ssrc == ssrc));
        self.deferred.remove(&ssrc);
        let imported = window.map_or_else(SequenceWindow::new, SequenceWindow::import);
        self.windows.insert(ssrc, imported);
    }

    pub fn take_decision(&mut self, window: Option<&DedupeWindow>, ssrc: u32) {
        assert!(ssrc != 0);
        assert!(window.is_none_or(|window| window.ssrc == ssrc));
        if self.deferred.contains_key(&ssrc) || !self.windows.contains_key(&ssrc) {
            self.decide(window, ssrc);
            return;
        }
        if let Some(window) = window {
            self.windows
                .get_mut(&ssrc)
                .expect("a deciding ssrc keeps its window")
                .merge(window);
        }
    }

    pub fn forget(&mut self, ssrc: u32) {
        self.windows.remove(&ssrc);
        self.deferred.remove(&ssrc);
    }

    pub fn admit(&mut self, ssrc: u32, sequence: u16, now: Instant) -> UnionVerdict {
        if self.deferred.contains_key(&ssrc) {
            self.counters.alternates += 1;
            return UnionVerdict::Alternate;
        }
        let verdict = self.windows.entry(ssrc).or_default().admit(sequence, now);
        match verdict {
            DedupeVerdict::Fresh => {
                self.counters.forwarded += 1;
                UnionVerdict::Forward
            }
            DedupeVerdict::Duplicate => {
                self.counters.duplicates += 1;
                UnionVerdict::Duplicate
            }
            DedupeVerdict::Stale => {
                self.counters.stale += 1;
                UnionVerdict::Stale
            }
        }
    }
}
