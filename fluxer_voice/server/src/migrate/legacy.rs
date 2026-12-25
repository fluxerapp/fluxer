// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, VecDeque};
use std::time::{Duration, Instant};

use fluxer_voice_protocol::link::snapshot::{LadderLevel, PeerGrants, PeerQos, StrikeEntry};
use fluxer_voice_protocol::migrate::control::SourceKey;

pub const RESTORE_WINDOW: Duration = Duration::from_secs(60);
pub const RESTORES_PER_ROOM_MAX: usize = 4_096;
pub const COMMIT_DEADLINE: Duration = Duration::from_secs(10);
pub const COMMIT_BUDGET_SHARE_PERCENT: u32 = 50;
pub const COMMIT_COST_FLOOR: Duration = Duration::from_micros(200);
pub const CLOSES_PER_SECOND_DEFAULT: u32 = 10;
pub const CLOSES_PER_SECOND_MAX: u32 = 50;
pub const CLOSE_JITTER_MAX: Duration = Duration::from_secs(2);

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Restore {
    pub user_id: String,
    pub conn: String,
    pub grants: PeerGrants,
    pub qos: Option<PeerQos>,
    pub published: Vec<SourceKey>,
    pub ladder: Vec<LadderLevel>,
    pub strikes: Vec<StrikeEntry>,
}

#[derive(Debug)]
struct Pending {
    restore: Restore,
    until: Instant,
    order: u64,
}

#[derive(Debug, Default)]
pub struct PendingRestores {
    by_user: BTreeMap<String, Vec<Pending>>,
    order: u64,
}

impl PendingRestores {
    pub fn len(&self) -> usize {
        self.by_user.values().map(Vec::len).sum()
    }

    pub fn is_empty(&self) -> bool {
        self.by_user.is_empty()
    }

    pub fn hold(&mut self, restore: Restore, now: Instant) -> bool {
        self.expire(now);
        if self.len() >= RESTORES_PER_ROOM_MAX {
            return false;
        }
        self.order += 1;
        let entries = self.by_user.entry(restore.user_id.clone()).or_default();
        entries.retain(|pending| pending.restore.conn != restore.conn);
        entries.push(Pending {
            restore,
            until: now + RESTORE_WINDOW,
            order: self.order,
        });
        true
    }

    fn chosen(&self, user_id: &str, conn: &str) -> Option<usize> {
        let entries = self.by_user.get(user_id)?;
        entries
            .iter()
            .position(|pending| pending.restore.conn == conn)
            .or_else(|| {
                entries
                    .iter()
                    .enumerate()
                    .min_by_key(|(_, pending)| pending.order)
                    .map(|(index, _)| index)
            })
    }

    pub fn peek(&mut self, user_id: &str, conn: &str, now: Instant) -> Option<&Restore> {
        self.expire(now);
        let index = self.chosen(user_id, conn)?;
        self.by_user
            .get(user_id)
            .map(|entries| &entries[index].restore)
    }

    pub fn take(&mut self, user_id: &str, conn: &str, now: Instant) -> Option<Restore> {
        self.expire(now);
        let index = self.chosen(user_id, conn)?;
        let entries = self.by_user.get_mut(user_id)?;
        let restore = entries.remove(index).restore;
        if entries.is_empty() {
            self.by_user.remove(user_id);
        }
        Some(restore)
    }

    pub fn expire(&mut self, now: Instant) -> usize {
        let mut expired = 0;
        self.by_user.retain(|_, entries| {
            let before = entries.len();
            entries.retain(|pending| pending.until > now);
            expired += before - entries.len();
            !entries.is_empty()
        });
        expired
    }

    pub fn next_expiry(&self) -> Option<Instant> {
        self.by_user
            .values()
            .flatten()
            .map(|pending| pending.until)
            .min()
    }
}

#[derive(Debug)]
pub struct CommitCost {
    per_member_nanos: u64,
}

impl Default for CommitCost {
    fn default() -> Self {
        Self {
            per_member_nanos: u64::try_from(COMMIT_COST_FLOOR.as_nanos()).unwrap_or(u64::MAX),
        }
    }
}

impl CommitCost {
    pub fn measured(&mut self, members: usize, took: Duration) {
        let members = u64::try_from(members.max(1)).unwrap_or(u64::MAX);
        let per_member = u64::try_from(took.as_nanos())
            .unwrap_or(u64::MAX)
            .div_ceil(members);
        self.per_member_nanos = (self.per_member_nanos * 7 + per_member).div_ceil(8);
    }

    pub fn per_member(&self) -> Duration {
        Duration::from_nanos(self.per_member_nanos)
    }

    pub fn changes_per_round(&self, members: usize) -> usize {
        let budget = COMMIT_DEADLINE.as_nanos() * u128::from(COMMIT_BUDGET_SHARE_PERCENT) / 100;
        let round = u128::from(self.per_member_nanos.max(1))
            * u128::try_from(members.max(1)).unwrap_or(u128::MAX);
        let headroom = budget.saturating_sub(round);
        let per_change = u128::from(self.per_member_nanos.max(1)) * 2;
        usize::try_from(headroom / per_change)
            .unwrap_or(usize::MAX)
            .max(1)
    }
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum Change<'a> {
    Join(&'a str),
    Remove(&'a str),
}

pub fn commit_rounds<'a>(
    changes: &[Change<'a>],
    members: usize,
    cost: &CommitCost,
) -> Vec<Vec<Change<'a>>> {
    let per_round = cost.changes_per_round(members);
    let mut units: Vec<Vec<Change<'a>>> = Vec::new();
    let mut open: BTreeMap<&'a str, usize> = BTreeMap::new();
    for change in changes {
        let conn = match change {
            Change::Join(conn) | Change::Remove(conn) => *conn,
        };
        match open.remove(conn) {
            Some(unit) => units[unit].push(*change),
            None => {
                open.insert(conn, units.len());
                units.push(vec![*change]);
            }
        }
    }
    let mut rounds: Vec<Vec<Change<'a>>> = Vec::new();
    for unit in units {
        match rounds.last_mut() {
            Some(round) if round.len() + unit.len() <= per_round.max(unit.len()) => {
                round.extend(unit);
            }
            _ => rounds.push(unit),
        }
    }
    rounds
}

pub const ADMIT_WINDOW: Duration = Duration::from_secs(1);
pub const CLOSES_OUTSTANDING_MAX: usize = 65_536;

pub fn close_rate(admitted_per_second: u32, outstanding: usize, current: u32) -> u32 {
    let keeping_up =
        outstanding <= usize::try_from(current.saturating_mul(2)).unwrap_or(usize::MAX);
    let rate = if keeping_up {
        admitted_per_second.saturating_add(CLOSES_PER_SECOND_DEFAULT)
    } else {
        admitted_per_second
    };
    rate.clamp(1, CLOSES_PER_SECOND_MAX)
}

#[derive(Debug)]
struct Outstanding {
    room: String,
    user_id: String,
    conn: String,
    closed_at: Instant,
}

#[derive(Debug, Default)]
pub struct RejoinWatch {
    outstanding: VecDeque<Outstanding>,
    admitted: VecDeque<Instant>,
    fed_at: Option<Instant>,
}

impl RejoinWatch {
    pub fn closed(&mut self, room: &str, user_id: &str, conn: &str, now: Instant) {
        if self.outstanding.len() >= CLOSES_OUTSTANDING_MAX {
            self.outstanding.pop_front();
        }
        self.outstanding.push_back(Outstanding {
            room: room.to_owned(),
            user_id: user_id.to_owned(),
            conn: conn.to_owned(),
            closed_at: now,
        });
    }

    pub fn outstanding(&self) -> usize {
        self.outstanding.len()
    }

    pub fn rooms(&self) -> impl Iterator<Item = &str> {
        self.outstanding.iter().map(|out| out.room.as_str())
    }

    pub fn observe<'a>(
        &mut self,
        mut present: impl FnMut(&str) -> Vec<(&'a str, &'a str, &'a str)>,
        local: &str,
        now: Instant,
    ) -> usize {
        let mut admitted = 0;
        self.outstanding.retain(|out| {
            if now.saturating_duration_since(out.closed_at) >= RESTORE_WINDOW {
                return false;
            }
            let rejoined = present(&out.room)
                .into_iter()
                .any(|(user_id, conn, owner)| {
                    user_id == out.user_id && (conn != out.conn || owner != local)
                });
            if rejoined {
                admitted += 1;
            }
            !rejoined
        });
        for _ in 0..admitted {
            self.admitted.push_back(now);
        }
        while self
            .admitted
            .front()
            .is_some_and(|at| now.saturating_duration_since(*at) >= ADMIT_WINDOW)
        {
            self.admitted.pop_front();
        }
        admitted
    }

    pub fn feedback(&mut self, pacer: &mut ClosePacer, now: Instant) -> bool {
        if self.outstanding.is_empty() && pacer.is_empty() {
            self.fed_at = None;
            return false;
        }
        match self.fed_at {
            Some(at) if now.saturating_duration_since(at) >= ADMIT_WINDOW => {}
            Some(_) => return false,
            None => {
                self.fed_at = Some(now);
                return false;
            }
        }
        self.fed_at = Some(now);
        let admitted = u32::try_from(self.admitted.len()).unwrap_or(u32::MAX);
        pacer.feedback(close_rate(
            admitted,
            self.outstanding.len(),
            pacer.per_second(),
        ));
        true
    }
}

#[derive(Debug)]
pub struct ClosePacer {
    per_second: u32,
    tokens: f64,
    refilled: Instant,
    queue: VecDeque<(String, Instant)>,
}

impl ClosePacer {
    pub fn new(per_second: u32, now: Instant) -> Self {
        let per_second = per_second.clamp(1, CLOSES_PER_SECOND_MAX);
        Self {
            per_second,
            tokens: f64::from(per_second),
            refilled: now,
            queue: VecDeque::new(),
        }
    }

    pub const fn per_second(&self) -> u32 {
        self.per_second
    }

    pub fn feedback(&mut self, admitted_per_second: u32) {
        self.per_second = admitted_per_second.clamp(1, CLOSES_PER_SECOND_MAX);
        self.tokens = self.tokens.min(f64::from(self.per_second));
    }

    pub fn len(&self) -> usize {
        self.queue.len()
    }

    pub fn is_empty(&self) -> bool {
        self.queue.is_empty()
    }

    pub fn enqueue(&mut self, conn: String, jitter_seed: u64, now: Instant) {
        let jitter_ms = jitter_seed % (CLOSE_JITTER_MAX.as_millis() as u64 + 1);
        self.queue
            .push_back((conn, now + Duration::from_millis(jitter_ms)));
    }

    fn refill(&mut self, now: Instant) {
        let elapsed = now.saturating_duration_since(self.refilled).as_secs_f64();
        self.refilled = now;
        self.tokens =
            (self.tokens + elapsed * f64::from(self.per_second)).min(f64::from(self.per_second));
    }

    pub fn due(&mut self, now: Instant) -> Vec<String> {
        self.refill(now);
        let mut due = Vec::new();
        let mut waiting = VecDeque::with_capacity(self.queue.len());
        while let Some((conn, at)) = self.queue.pop_front() {
            if at <= now && self.tokens >= 1.0 {
                self.tokens -= 1.0;
                due.push(conn);
            } else {
                waiting.push_back((conn, at));
            }
        }
        self.queue = waiting;
        due
    }
}
