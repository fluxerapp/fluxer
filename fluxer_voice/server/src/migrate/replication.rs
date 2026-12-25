// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, VecDeque};
use std::sync::Arc;
use std::time::{Duration, Instant};

use fluxer_voice_protocol::link::LINK_REPLICATION_ACK_MS;

pub const REPLICATION_ACK: Duration = Duration::from_millis(LINK_REPLICATION_ACK_MS as u64);

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ReplicaState {
    Active,
    Lagging,
    Resyncing { snapshot_seq: u64 },
}

#[derive(Debug)]
struct Replica {
    acked: u64,
    sent: VecDeque<(u64, Instant)>,
    state: ReplicaState,
}

impl Replica {
    const fn gates(&self, seq: u64) -> bool {
        matches!(self.state, ReplicaState::Active) && self.acked < seq
    }
}

#[derive(Debug)]
struct Held<D> {
    seq: u64,
    delivery: D,
}

#[derive(Debug, Eq, PartialEq)]
pub struct Polled<D> {
    pub released: Vec<D>,
    pub lagging: Vec<Arc<str>>,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum AckRefusal {
    UnknownSatellite,
    AheadOfHome,
}

#[derive(Debug)]
pub struct Replicator<D> {
    last_seq: u64,
    satellites: BTreeMap<Arc<str>, Replica>,
    held: VecDeque<Held<D>>,
}

impl<D> Default for Replicator<D> {
    fn default() -> Self {
        Self::new(0)
    }
}

impl<D> Replicator<D> {
    pub fn new(last_seq: u64) -> Self {
        Self {
            last_seq,
            satellites: BTreeMap::new(),
            held: VecDeque::new(),
        }
    }

    pub const fn last_seq(&self) -> u64 {
        self.last_seq
    }

    pub fn is_replicating(&self) -> bool {
        !self.satellites.is_empty()
    }

    pub fn satellites(&self) -> impl Iterator<Item = (&Arc<str>, ReplicaState)> {
        self.satellites
            .iter()
            .map(|(node, replica)| (node, replica.state))
    }

    pub fn state(&self, node: &str) -> Option<ReplicaState> {
        self.satellites.get(node).map(|replica| replica.state)
    }

    pub fn attach(&mut self, node: Arc<str>, snapshot_seq: u64) {
        assert!(snapshot_seq <= self.last_seq);
        self.satellites.insert(
            node,
            Replica {
                acked: snapshot_seq,
                sent: VecDeque::new(),
                state: ReplicaState::Resyncing { snapshot_seq },
            },
        );
    }

    pub fn detach(&mut self, node: &str) -> Vec<D> {
        self.satellites.remove(node);
        self.release()
    }

    pub fn begin_resync(&mut self, node: &str) -> Option<u64> {
        self.begin_resync_at(node, self.last_seq)
    }

    pub fn begin_resync_at(&mut self, node: &str, snapshot_seq: u64) -> Option<u64> {
        assert!(snapshot_seq <= self.last_seq);
        let replica = self.satellites.get_mut(node)?;
        replica.acked = snapshot_seq;
        replica.sent.clear();
        replica.state = ReplicaState::Resyncing { snapshot_seq };
        Some(snapshot_seq)
    }

    pub fn replicate(&mut self, now: Instant) -> u64 {
        self.last_seq += 1;
        let seq = self.last_seq;
        for replica in self.satellites.values_mut() {
            if replica.state == ReplicaState::Active {
                replica.sent.push_back((seq, now));
            }
        }
        seq
    }

    fn gated(&self, seq: u64) -> bool {
        self.satellites.values().any(|replica| replica.gates(seq))
    }

    pub fn deliver(&mut self, seq: u64, delivery: D) -> Option<D> {
        assert!(seq <= self.last_seq);
        if self.held.is_empty() && !self.gated(seq) {
            return Some(delivery);
        }
        self.held.push_back(Held { seq, delivery });
        None
    }

    pub fn ack(&mut self, node: &str, seq: u64, now: Instant) -> Result<Vec<D>, AckRefusal> {
        let last_seq = self.last_seq;
        let replica = self
            .satellites
            .get_mut(node)
            .ok_or(AckRefusal::UnknownSatellite)?;
        if seq > last_seq {
            return Err(AckRefusal::AheadOfHome);
        }
        match replica.state {
            ReplicaState::Lagging => return Ok(Vec::new()),
            ReplicaState::Resyncing { snapshot_seq } if seq < snapshot_seq => {
                return Ok(Vec::new());
            }
            ReplicaState::Resyncing { .. } => {
                replica.state = ReplicaState::Active;
                replica.acked = seq;
                replica.sent = (seq + 1..=last_seq).map(|pending| (pending, now)).collect();
                return Ok(self.release());
            }
            ReplicaState::Active => {}
        }
        replica.acked = replica.acked.max(seq);
        while replica
            .sent
            .front()
            .is_some_and(|(sent, _)| *sent <= replica.acked)
        {
            replica.sent.pop_front();
        }
        Ok(self.release())
    }

    pub fn poll(&mut self, now: Instant) -> Polled<D> {
        let mut lagging = Vec::new();
        for (node, replica) in &mut self.satellites {
            if replica.state != ReplicaState::Active {
                continue;
            }
            let late = replica.sent.front().is_some_and(|(_, sent_at)| {
                now.saturating_duration_since(*sent_at) >= REPLICATION_ACK
            });
            if late {
                replica.state = ReplicaState::Lagging;
                replica.sent.clear();
                lagging.push(Arc::clone(node));
            }
        }
        Polled {
            released: self.release(),
            lagging,
        }
    }

    pub fn next_deadline(&self) -> Option<Instant> {
        self.satellites
            .values()
            .filter(|replica| replica.state == ReplicaState::Active)
            .filter_map(|replica| replica.sent.front().map(|(_, at)| *at + REPLICATION_ACK))
            .min()
    }

    fn release(&mut self) -> Vec<D> {
        let mut released = Vec::new();
        while let Some(front) = self.held.front() {
            if self.gated(front.seq) {
                break;
            }
            released.push(self.held.pop_front().expect("front exists").delivery);
        }
        released
    }

    pub fn poll_released(&mut self) -> Vec<D> {
        self.release()
    }

    pub fn withhold(&mut self) -> Vec<D> {
        self.held.drain(..).map(|held| held.delivery).collect()
    }

    pub fn mark_lagging(&mut self, node: &str) -> bool {
        let Some(replica) = self.satellites.get_mut(node) else {
            return false;
        };
        replica.state = ReplicaState::Lagging;
        replica.sent.clear();
        true
    }

    pub fn floor(&self) -> Option<u64> {
        self.satellites
            .values()
            .filter(|replica| replica.state != ReplicaState::Lagging)
            .map(|replica| replica.acked)
            .min()
    }

    pub fn acked(&self, node: &str) -> Option<u64> {
        self.satellites.get(node).map(|replica| replica.acked)
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ApplyVerdict {
    Apply,
    Repeat,
    Gap { expected: u64 },
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct ReplicaCursor {
    applied: u64,
}

impl ReplicaCursor {
    pub const fn new(snapshot_seq: u64) -> Self {
        Self {
            applied: snapshot_seq,
        }
    }

    pub const fn applied(&self) -> u64 {
        self.applied
    }

    pub fn check(&self, seq: u64) -> ApplyVerdict {
        if seq <= self.applied {
            return ApplyVerdict::Repeat;
        }
        if seq != self.applied + 1 {
            return ApplyVerdict::Gap {
                expected: self.applied + 1,
            };
        }
        ApplyVerdict::Apply
    }

    pub fn applied_through(&mut self, seq: u64) {
        assert_eq!(seq, self.applied + 1);
        self.applied = seq;
    }
}
