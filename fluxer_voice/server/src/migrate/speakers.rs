// SPDX-License-Identifier: AGPL-3.0-or-later

use std::cmp::Reverse;
use std::collections::{BTreeMap, BTreeSet};
use std::time::{Duration, Instant};

use fluxer_voice_protocol::link::room::RoomMessage;
use fluxer_voice_protocol::link::snapshot::{ForwardSet, LINK_FORWARD_SPEAKERS_MAX, PeerSnapshot};
use fluxer_voice_protocol::qos::QosClaim;

use crate::sfu::forward::SPEAKING_SILENCE_GRACE;
use crate::sfu::qos::QosClass;

pub const SPEAKING_VOICE: u8 = 1;
pub const SPEAKING_SOUNDSHARE: u8 = 2;
pub const SPEAKING_PRIORITY: u8 = 4;
pub const SPEAKER_SLOTS: usize = LINK_FORWARD_SPEAKERS_MAX;
const SPEAKER_AGEING_STEP: Duration = Duration::from_secs(10);

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct SpeakingEdge {
    pub flags: u8,
    pub class: u8,
    pub at: Instant,
}

impl SpeakingEdge {
    pub const fn speaking(&self) -> bool {
        self.flags & (SPEAKING_VOICE | SPEAKING_SOUNDSHARE) != 0
    }

    pub const fn priority(&self) -> bool {
        self.flags & SPEAKING_PRIORITY != 0
    }
}

pub fn replicated_class(peer: &PeerSnapshot) -> u8 {
    let claimed = peer
        .qos
        .as_ref()
        .and_then(|qos| serde_json::from_str::<serde_json::Value>(&qos.claim).ok())
        .and_then(|value| QosClaim::from_value(&value).ok())
        .map(|claim| claim.c.value());
    QosClass::clamped(claimed.unwrap_or(QosClass::STANDARD.get())).get()
}

#[derive(Clone, Copy, Debug)]
struct Waiter {
    order: u64,
    class: u8,
    since: Instant,
}

#[derive(Debug, Default)]
pub struct HomeSpeakers {
    forwarded: BTreeSet<String>,
    priority: BTreeSet<String>,
    waiting: BTreeMap<String, Waiter>,
    trailing: BTreeMap<String, Instant>,
    next_order: u64,
    version: u64,
    sent: Option<ForwardSet>,
}

impl HomeSpeakers {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn seeded(
        set: &ForwardSet,
        waiting: impl IntoIterator<Item = String>,
        now: Instant,
    ) -> Self {
        let mut speakers = Self {
            forwarded: set.speakers.iter().cloned().collect(),
            priority: set.priority.iter().cloned().collect(),
            version: set.version,
            ..Self::default()
        };
        speakers.sent = (set.version > 0).then(|| ForwardSet {
            version: set.version,
            speakers: speakers.forwarded.iter().cloned().collect(),
            priority: speakers.priority.iter().cloned().collect(),
        });
        for conn in waiting {
            if speakers.forwarded.contains(&conn) || speakers.priority.contains(&conn) {
                continue;
            }
            speakers.next_order += 1;
            let order = speakers.next_order;
            speakers.waiting.entry(conn).or_insert(Waiter {
                order,
                class: 0,
                since: now,
            });
        }
        speakers
    }

    pub fn current(&self) -> Option<&ForwardSet> {
        self.sent.as_ref()
    }

    pub fn edge(&mut self, conn: &str, edge: SpeakingEdge, now: Instant) -> Option<RoomMessage> {
        if !edge.speaking() {
            self.waiting.remove(conn);
            if self.forwarded.contains(conn) || self.priority.contains(conn) {
                self.trailing
                    .entry(conn.to_owned())
                    .or_insert(now + SPEAKING_SILENCE_GRACE);
                return None;
            }
            return self.publish(now);
        }
        self.trailing.remove(conn);
        if edge.priority() {
            self.waiting.remove(conn);
            self.forwarded.remove(conn);
            self.priority.insert(conn.to_owned());
            return self.publish(now);
        }
        self.priority.remove(conn);
        if self.forwarded.contains(conn) {
            return self.publish(now);
        }
        if let Some(waiter) = self.waiting.get_mut(conn) {
            waiter.class = edge.class;
            return self.publish(now);
        }
        self.next_order += 1;
        self.waiting.insert(
            conn.to_owned(),
            Waiter {
                order: self.next_order,
                class: edge.class,
                since: edge.at,
            },
        );
        self.publish(now)
    }

    pub fn leave(&mut self, conn: &str) {
        self.trailing.remove(conn);
        self.forwarded.remove(conn);
        self.priority.remove(conn);
        self.waiting.remove(conn);
    }

    fn rank(waiter: &Waiter, now: Instant) -> (i64, Reverse<Instant>, Reverse<u64>) {
        let waited = now.saturating_duration_since(waiter.since);
        let steps =
            i64::try_from(waited.as_secs() / SPEAKER_AGEING_STEP.as_secs()).unwrap_or(i64::MAX);
        (
            i64::from(waiter.class).saturating_add(steps),
            Reverse(waiter.since),
            Reverse(waiter.order),
        )
    }

    fn refill(&mut self, now: Instant) {
        while self.forwarded.len() < SPEAKER_SLOTS {
            let Some(next) = self
                .waiting
                .iter()
                .max_by_key(|(_, waiter)| Self::rank(waiter, now))
                .map(|(conn, _)| conn.clone())
            else {
                break;
            };
            self.waiting.remove(&next);
            self.forwarded.insert(next);
        }
    }

    pub fn tick(&mut self, now: Instant) -> Option<RoomMessage> {
        let silent: Vec<String> = self
            .trailing
            .iter()
            .filter(|(_, until)| **until <= now)
            .map(|(conn, _)| conn.clone())
            .collect();
        for conn in silent {
            self.trailing.remove(&conn);
            self.forwarded.remove(&conn);
            self.priority.remove(&conn);
        }
        self.publish(now)
    }

    fn publish(&mut self, now: Instant) -> Option<RoomMessage> {
        self.refill(now);
        let set = ForwardSet {
            version: self.version + 1,
            speakers: self.forwarded.iter().cloned().collect(),
            priority: self.priority.iter().cloned().collect(),
        };
        if self
            .sent
            .as_ref()
            .is_some_and(|sent| sent.speakers == set.speakers && sent.priority == set.priority)
        {
            return None;
        }
        self.version += 1;
        self.sent = Some(set.clone());
        Some(RoomMessage::ForwardSet(set))
    }
}

#[derive(Debug, Default)]
pub struct SatelliteSpeakers {
    home: ForwardSet,
    home_epoch: u64,
    provisional: BTreeSet<String>,
}

impl SatelliteSpeakers {
    pub fn new(home_epoch: u64, home: ForwardSet) -> Self {
        Self {
            home,
            home_epoch,
            provisional: BTreeSet::new(),
        }
    }

    pub fn current(&self) -> &ForwardSet {
        &self.home
    }

    pub fn provisional(&self) -> impl Iterator<Item = &String> {
        self.provisional.iter()
    }

    pub fn apply(&mut self, home_epoch: u64, set: ForwardSet) -> bool {
        if (home_epoch, set.version) <= (self.home_epoch, self.home.version) {
            return false;
        }
        self.home = set;
        self.home_epoch = home_epoch;
        self.provisional.clear();
        true
    }

    pub fn edge(&mut self, conn: &str, edge: SpeakingEdge) -> bool {
        if !edge.speaking() {
            self.provisional.remove(conn);
            return self.forwards(conn);
        }
        if self.forwards(conn) {
            return true;
        }
        let free = self.home.speakers.len() + self.provisional.len() < SPEAKER_SLOTS;
        if edge.priority() || free {
            self.provisional.insert(conn.to_owned());
            return true;
        }
        false
    }

    pub fn leave(&mut self, conn: &str) {
        self.provisional.remove(conn);
    }

    pub fn forwards(&self, conn: &str) -> bool {
        self.provisional.contains(conn)
            || self.home.speakers.iter().any(|speaker| speaker == conn)
            || self.home.priority.iter().any(|speaker| speaker == conn)
    }
}
