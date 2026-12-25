// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeSet;
use std::time::Duration;

use fluxer_voice_dave::server::{
    PENDING_KEY_PACKAGE_CAP, PeerKey, PeerView, TRANSITION_READY_TIMEOUT,
};
use tokio::time::Instant;

use super::join_wave::{
    JOIN_BATCH_MAX, JOIN_GATHER_MAX_MS, JOIN_QUIET_MS, wave_quiet_first, wave_settles,
};
use crate::migrate::legacy::{Change, CommitCost, commit_rounds};

pub const LEGACY_GATHER: Duration = Duration::from_secs(1);
pub const LEGACY_PAIR_WAIT: Duration = Duration::from_secs(10);
pub const CHUNK_KEY_WAIT: Duration = TRANSITION_READY_TIMEOUT;
pub const HELD_CHANGES_MAX: usize = 4_096;
pub const JOIN_QUIET: Duration = Duration::from_millis(JOIN_QUIET_MS);
pub const JOIN_GATHER_MAX: Duration = Duration::from_millis(JOIN_GATHER_MAX_MS);
const _: () = assert!(JOIN_BATCH_MAX == PENDING_KEY_PACKAGE_CAP);
const _: () = assert!(JOIN_GATHER_MAX.as_millis() == TRANSITION_READY_TIMEOUT.as_millis());

#[derive(Clone, Debug, PartialEq, Eq)]
pub struct HeldLeave {
    pub key: PeerKey,
    pub user_id: u64,
    pub conn: String,
    pub view: PeerView,
}

#[derive(Debug)]
struct Unit {
    leave: Option<HeldLeave>,
    join: Option<PeerKey>,
    left_at: Instant,
    ready_at: Instant,
    paired_ready: Duration,
    order: u64,
}

impl Unit {
    fn changes(&self) -> usize {
        usize::from(self.leave.is_some()) + usize::from(self.join.is_some())
    }
}

#[derive(Debug, Default, PartialEq, Eq)]
pub struct Chunk {
    pub leaves: Vec<HeldLeave>,
    pub joins: Vec<PeerKey>,
}

impl Chunk {
    pub fn is_empty(&self) -> bool {
        self.leaves.is_empty() && self.joins.is_empty()
    }

    pub fn len(&self) -> usize {
        self.leaves.len() + self.joins.len()
    }
}

#[derive(Debug)]
struct Open {
    joins: Vec<PeerKey>,
    until: Instant,
}

#[derive(Debug)]
struct Wave {
    joins: Vec<PeerKey>,
    first: Instant,
    last: Instant,
}

#[derive(Debug, Default)]
pub struct CommitPacing {
    cost: CommitCost,
    round: Option<(Instant, usize)>,
    marked: BTreeSet<(u64, String)>,
    units: Vec<Unit>,
    open: Option<Open>,
    wave: Option<Wave>,
    order: u64,
}

impl CommitPacing {
    pub fn mark(&mut self, user_id: u64, conn: &str) {
        self.marked.insert((user_id, conn.to_owned()));
    }

    pub fn take_mark(&mut self, user_id: u64, conn: &str) -> bool {
        self.marked.remove(&(user_id, conn.to_owned()))
    }

    pub fn left(&mut self, leave: HeldLeave, pair: bool, now: Instant) -> Result<(), HeldLeave> {
        if self.held() >= HELD_CHANGES_MAX {
            return Err(leave);
        }
        let wait = if pair {
            LEGACY_PAIR_WAIT
        } else {
            Duration::ZERO
        };
        self.order += 1;
        self.units.push(Unit {
            leave: Some(leave),
            join: None,
            left_at: now,
            ready_at: now + wait,
            paired_ready: wait,
            order: self.order,
        });
        Ok(())
    }

    pub fn joined(&mut self, key: &str, user_id: u64, conn: &str, now: Instant) -> bool {
        let waiting = |unit: &&mut Unit| {
            unit.join.is_none()
                && unit
                    .leave
                    .as_ref()
                    .is_some_and(|leave| leave.user_id == user_id)
        };
        let by_conn = self
            .units
            .iter_mut()
            .filter(waiting)
            .find(|unit| unit.leave.as_ref().is_some_and(|leave| leave.conn == conn))
            .map(|unit| unit.order);
        let chosen = by_conn.or_else(|| {
            self.units
                .iter_mut()
                .filter(waiting)
                .map(|unit| unit.order)
                .min()
        });
        let Some(order) = chosen else {
            return false;
        };
        let unit = self
            .units
            .iter_mut()
            .find(|unit| unit.order == order)
            .expect("the chosen unit is held");
        unit.join = Some(key.to_owned());
        unit.ready_at = now;
        true
    }

    pub fn claim(&mut self, key: &str) -> Option<HeldLeave> {
        let index = self.units.iter().position(|unit| {
            unit.join.is_none() && unit.leave.as_ref().is_some_and(|leave| leave.key == key)
        })?;
        self.units.remove(index).leave
    }

    pub fn forget_join(&mut self, key: &str) -> bool {
        let Some(unit) = self
            .units
            .iter_mut()
            .find(|unit| unit.join.as_deref() == Some(key))
        else {
            return false;
        };
        unit.join = None;
        unit.ready_at = unit.left_at + unit.paired_ready;
        true
    }

    pub fn holds_join(&self, key: &str) -> bool {
        self.units
            .iter()
            .any(|unit| unit.join.as_deref() == Some(key))
    }

    pub fn held(&self) -> usize {
        self.units.iter().map(Unit::changes).sum()
    }

    pub fn is_idle(&self) -> bool {
        self.units.is_empty() && self.open.is_none() && self.wave.is_none()
    }

    pub fn wave_joined(&mut self, key: &str, now: Instant) -> bool {
        match self.wave.as_mut() {
            Some(wave) => {
                if !wave.joins.iter().any(|joined| joined == key) {
                    wave.joins.push(key.to_owned());
                }
                wave.last = now;
                false
            }
            None => {
                self.wave = Some(Wave {
                    joins: vec![key.to_owned()],
                    first: now,
                    last: now,
                });
                true
            }
        }
    }

    pub fn wave_open(&self) -> bool {
        self.wave.is_some()
    }

    pub fn wave_settled(
        &self,
        keyed: impl Fn(&str) -> bool,
        pending: impl Fn(&str) -> bool,
        now: Instant,
    ) -> bool {
        self.wave.as_ref().is_some_and(|wave| {
            wave_settles(
                millis(now.saturating_duration_since(wave.first)),
                millis(now.saturating_duration_since(wave.last)),
                wave.joins.iter().all(|key| keyed(key)),
                wave.joins.iter().filter(|key| pending(key)).count(),
            )
        })
    }

    pub fn close_wave(&mut self) -> bool {
        self.wave.take().is_some()
    }

    pub fn forget_wave(&mut self, key: &str) {
        if let Some(wave) = self.wave.as_mut() {
            wave.joins.retain(|joined| joined != key);
        }
    }

    pub fn holding(&self) -> bool {
        self.open.is_some() || self.wave.is_some()
    }

    pub fn round_started(&mut self, members: usize, now: Instant) {
        self.round = Some((now, members));
    }

    pub fn committed(&mut self, now: Instant) {
        if let Some((at, members)) = self.round.take() {
            self.cost
                .measured(members, now.saturating_duration_since(at));
        }
    }

    pub fn cost(&self) -> &CommitCost {
        &self.cost
    }

    pub fn per_round(&self, members: usize) -> usize {
        self.cost.changes_per_round(members)
    }

    pub fn next(&mut self, members: usize, now: Instant) -> Option<Chunk> {
        let mut ready: Vec<&Unit> = self
            .units
            .iter()
            .filter(|unit| unit.ready_at <= now)
            .collect();
        let oldest = ready.iter().map(|unit| unit.ready_at).min()?;
        let changes: usize = ready.iter().map(|unit| unit.changes()).sum();
        if now < oldest + LEGACY_GATHER && changes < self.per_round(members) {
            return None;
        }
        ready.sort_by_key(|unit| (unit.ready_at, unit.order));
        let ids: Vec<String> = ready.iter().map(|unit| unit.order.to_string()).collect();
        let mut listed = Vec::with_capacity(changes);
        for (unit, id) in ready.iter().zip(&ids) {
            if unit.leave.is_some() {
                listed.push(Change::Remove(id.as_str()));
            }
            if unit.join.is_some() {
                listed.push(Change::Join(id.as_str()));
            }
        }
        let first: BTreeSet<u64> = commit_rounds(&listed, members, &self.cost)
            .into_iter()
            .next()
            .unwrap_or_default()
            .into_iter()
            .filter_map(|change| match change {
                Change::Join(id) | Change::Remove(id) => id.parse().ok(),
            })
            .collect();
        let mut taken: Vec<Unit> = Vec::with_capacity(first.len());
        let mut kept = Vec::with_capacity(self.units.len());
        for unit in self.units.drain(..) {
            if first.contains(&unit.order) {
                taken.push(unit);
            } else {
                kept.push(unit);
            }
        }
        self.units = kept;
        taken.sort_by_key(|unit| (unit.ready_at, unit.order));
        let mut chunk = Chunk::default();
        for unit in taken {
            chunk.leaves.extend(unit.leave);
            chunk.joins.extend(unit.join);
        }
        Some(chunk)
    }

    pub fn flush(&mut self) -> Chunk {
        let mut units = std::mem::take(&mut self.units);
        units.sort_by_key(|unit| unit.order);
        let mut chunk = Chunk::default();
        for unit in units {
            chunk.leaves.extend(unit.leave);
            chunk.joins.extend(unit.join);
        }
        chunk
    }

    pub fn open_chunk(&mut self, joins: Vec<PeerKey>, now: Instant) {
        self.open = Some(Open {
            joins,
            until: now + CHUNK_KEY_WAIT,
        });
    }

    pub fn chunk_open(&self) -> bool {
        self.open.is_some()
    }

    pub fn chunk_settled(&self, keyed: impl Fn(&str) -> bool, now: Instant) -> bool {
        self.open
            .as_ref()
            .is_some_and(|open| now >= open.until || open.joins.iter().all(|key| keyed(key)))
    }

    pub fn close_chunk(&mut self) -> bool {
        self.open.take().is_some()
    }

    pub fn forget_open(&mut self, key: &str) {
        if let Some(open) = self.open.as_mut() {
            open.joins.retain(|joined| joined != key);
        }
    }

    pub fn deadline(&self, now: Instant) -> Option<Instant> {
        let open = self.open.as_ref().map(|open| open.until);
        let wave = self.wave.as_ref().map(|wave| {
            let quiet_first = wave_quiet_first(
                millis(now.saturating_duration_since(wave.first)),
                millis(now.saturating_duration_since(wave.last)),
            );
            if quiet_first {
                wave.last + JOIN_QUIET
            } else {
                wave.first + JOIN_GATHER_MAX
            }
        });
        let gathered = self
            .units
            .iter()
            .map(|unit| unit.ready_at)
            .filter(|at| *at <= now)
            .min()
            .map(|at| at + LEGACY_GATHER);
        let waiting = self
            .units
            .iter()
            .map(|unit| unit.ready_at)
            .filter(|at| *at > now)
            .min();
        [open, wave, gathered, waiting]
            .into_iter()
            .flatten()
            .filter(|at| *at > now)
            .min()
    }
}

fn millis(elapsed: Duration) -> u64 {
    u64::try_from(elapsed.as_millis()).unwrap_or(u64::MAX)
}
