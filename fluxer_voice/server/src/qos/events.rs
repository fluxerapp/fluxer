// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::VecDeque;

use serde::Serialize;

use crate::qos::mode::Level;

pub const EVENT_RING_ENTRIES: usize = 4_096;
pub const EVENTS_PAGE_MAX: usize = 500;

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash, PartialOrd, Ord, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Reason {
    Entitlement,
    Channel,
    Community,
    Staff,
    NodeBusy,
    Network,
    OverLimit,
    Restored,
}

impl Reason {
    pub const ALL: [Self; 8] = [
        Self::Entitlement,
        Self::Channel,
        Self::Community,
        Self::Staff,
        Self::NodeBusy,
        Self::Network,
        Self::OverLimit,
        Self::Restored,
    ];

    pub fn label(self) -> &'static str {
        match self {
            Self::Entitlement => "entitlement",
            Self::Channel => "channel",
            Self::Community => "community",
            Self::Staff => "staff",
            Self::NodeBusy => "node_busy",
            Self::Network => "network",
            Self::OverLimit => "over_limit",
            Self::Restored => "restored",
        }
    }

    pub fn parse(value: &str) -> Option<Self> {
        Self::ALL.into_iter().find(|reason| reason.label() == value)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum EventKind {
    Ladder,
    Strike,
    Attestation,
    Action,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct Measured {
    pub bps: u64,
    pub fps: u32,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub pixels: Option<u64>,
}

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct EventLimits {
    pub max_bitrate_bps: u64,
    pub max_framerate: u32,
    pub max_pixels: u64,
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct QosEvent {
    pub seq: u64,
    pub kind: EventKind,
    pub room: String,
    pub user_id: String,
    pub source: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub from: Option<Level>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub to: Option<Level>,
    pub reason: &'static str,
    pub applied: bool,
    pub measured: Measured,
    pub limits: EventLimits,
    pub at: u64,
}

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct EventDraft {
    pub kind: EventKind,
    pub room: String,
    pub user_id: u64,
    pub source: &'static str,
    pub from: Option<Level>,
    pub to: Option<Level>,
    pub reason: &'static str,
    pub applied: bool,
    pub measured: Measured,
    pub limits: EventLimits,
    pub at: u64,
}

#[derive(Debug)]
pub struct EventRing {
    entries: VecDeque<QosEvent>,
    first_seq: u64,
    next_seq: u64,
    capacity: usize,
}

impl Default for EventRing {
    fn default() -> Self {
        Self::with_capacity(EVENT_RING_ENTRIES)
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize)]
pub struct EventPage {
    pub events: Vec<QosEvent>,
    pub next_seq: u64,
    pub oldest_seq: u64,
    pub truncated: bool,
}

impl EventRing {
    pub fn with_capacity(capacity: usize) -> Self {
        Self::starting_at(capacity, 1)
    }

    pub fn starting_at(capacity: usize, first_seq: u64) -> Self {
        assert!(capacity > 0 && first_seq > 0);
        Self {
            entries: VecDeque::with_capacity(capacity),
            first_seq,
            next_seq: first_seq,
            capacity,
        }
    }

    pub fn push(&mut self, draft: EventDraft) -> u64 {
        let seq = self.next_seq;
        self.next_seq += 1;
        if self.entries.len() == self.capacity {
            self.entries.pop_front();
        }
        self.entries.push_back(QosEvent {
            seq,
            kind: draft.kind,
            room: draft.room,
            user_id: draft.user_id.to_string(),
            source: draft.source,
            from: draft.from,
            to: draft.to,
            reason: draft.reason,
            applied: draft.applied,
            measured: draft.measured,
            limits: draft.limits,
            at: draft.at,
        });
        seq
    }

    pub fn last_seq(&self) -> u64 {
        self.next_seq - 1
    }

    pub fn since(&self, since_seq: u64, limit: usize) -> EventPage {
        let limit = limit.clamp(1, EVENTS_PAGE_MAX);
        let oldest_seq = self
            .entries
            .front()
            .map_or(self.next_seq, |event| event.seq);
        let events: Vec<QosEvent> = self
            .entries
            .iter()
            .filter(|event| event.seq > since_seq)
            .take(limit)
            .cloned()
            .collect();
        let next_seq = events
            .last()
            .map_or(since_seq.max(oldest_seq.saturating_sub(1)), |event| {
                event.seq
            });
        let from_earlier_boot = since_seq != 0 && since_seq.saturating_add(1) < self.first_seq;
        let evicted = since_seq.max(self.first_seq - 1).saturating_add(1) < oldest_seq;
        EventPage {
            truncated: from_earlier_boot || evicted,
            events,
            next_seq,
            oldest_seq,
        }
    }
}
