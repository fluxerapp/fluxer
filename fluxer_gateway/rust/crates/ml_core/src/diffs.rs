// SPDX-License-Identifier: AGPL-3.0-or-later

use core::hash::Hash;

use foldhash::fast::FixedState;
use hashbrown::{Equivalent, HashMap};

use crate::fragments::Revs;
use crate::ids::{ChannelId, Slot};
use crate::ranges::Range;

pub const JOIN_GAP: usize = 2;

const SEEN_COST: usize = 32;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Cell {
    Group(u64, u32),
    Member(Slot, Revs),
    Unknown,
}

#[derive(Clone, PartialEq, Eq, Debug, Default)]
pub struct Snap {
    pub head: Vec<u64>,
    pub ops: Vec<Vec<Cell>>,
}

impl Snap {
    pub fn complete(&self) -> bool {
        !self.ops.iter().flatten().any(|cell| *cell == Cell::Unknown)
    }

    fn cost(&self) -> usize {
        let cells = self
            .ops
            .iter()
            .map(Vec::len)
            .fold(0usize, usize::saturating_add);
        self.head
            .len()
            .saturating_mul(8)
            .saturating_add(cells.saturating_mul(core::mem::size_of::<Cell>()))
            .saturating_add(self.ops.len().saturating_mul(24))
            .saturating_add(96)
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct Run {
    pub op: usize,
    pub from: usize,
    pub to: usize,
}

pub fn runs(old: &Snap, new: &Snap) -> Option<Vec<Run>> {
    if old.ops.len() != new.ops.len() {
        return None;
    }
    let mut out: Vec<Run> = Vec::new();
    for (op, (before, after)) in old.ops.iter().zip(&new.ops).enumerate() {
        let mut open: Option<Run> = None;
        for at in 0..before.len().max(after.len()) {
            if before.get(at) == after.get(at) {
                continue;
            }
            open = match open {
                Some(run) if at.saturating_sub(run.to) <= JOIN_GAP.saturating_add(1) => {
                    Some(Run { to: at, ..run })
                }
                Some(run) => {
                    out.push(run);
                    Some(Run {
                        op,
                        from: at,
                        to: at,
                    })
                }
                None => Some(Run {
                    op,
                    from: at,
                    to: at,
                }),
            };
        }
        out.extend(open);
    }
    Some(out)
}

pub fn run_rows(runs: &[Run]) -> usize {
    runs.iter()
        .map(|run| run.to.saturating_sub(run.from).saturating_add(1))
        .fold(0usize, usize::saturating_add)
}

type Key = (ChannelId, Box<[Range]>);

#[derive(Hash)]
struct KeyRef<'a>(ChannelId, &'a [Range]);

impl Equivalent<Key> for KeyRef<'_> {
    fn equivalent(&self, key: &Key) -> bool {
        self.0 == key.0 && self.1 == key.1.as_ref()
    }
}

#[derive(Debug)]
struct Base {
    generation: u64,
    chain: u32,
    snap: Snap,
}

#[derive(Debug)]
pub struct Diffs<P> {
    keyframe_every: u32,
    seen: HashMap<P, u64, FixedState>,
    bases: HashMap<Key, Base, FixedState>,
    bytes: usize,
    budget: usize,
    next: u64,
}

pub struct Split<P> {
    pub full: Vec<P>,
    pub diff: Vec<P>,
}

impl<P: Copy + Eq + Hash> Diffs<P> {
    pub fn new(keyframe_every: u32, budget: usize, seed: u64) -> Diffs<P> {
        Diffs {
            keyframe_every,
            seen: HashMap::with_hasher(FixedState::with_seed(seed.rotate_left(29))),
            bases: HashMap::with_hasher(FixedState::with_seed(seed.rotate_left(41))),
            bytes: 0,
            budget,
            next: 1,
        }
    }

    pub fn enabled(&self) -> bool {
        self.keyframe_every > 0
    }

    pub fn base(&self, channel: ChannelId, ranges: &[Range]) -> Option<&Snap> {
        self.bases
            .get(&KeyRef(channel, ranges))
            .map(|base| &base.snap)
    }

    pub fn split(&self, channel: ChannelId, ranges: &[Range], pids: &[P]) -> Split<P> {
        let current = self
            .bases
            .get(&KeyRef(channel, ranges))
            .filter(|base| base.chain < self.keyframe_every)
            .map(|base| base.generation);
        let mut split = Split {
            full: Vec::new(),
            diff: Vec::new(),
        };
        for pid in pids {
            match current {
                Some(generation) if self.seen.get(pid) == Some(&generation) => {
                    split.diff.push(*pid)
                }
                _ => split.full.push(*pid),
            }
        }
        split
    }

    pub fn record(&mut self, channel: ChannelId, ranges: &[Range], snap: Snap, split: &Split<P>) {
        let previous = self.bases.remove(&KeyRef(channel, ranges));
        if let Some(old) = &previous {
            self.bytes = self.bytes.saturating_sub(old.snap.cost());
        }
        let (generation, chain) = match previous {
            Some(old) if old.snap == snap => (
                old.generation,
                if split.diff.is_empty() { 0 } else { old.chain },
            ),
            Some(old) if !split.diff.is_empty() => (self.fresh(), old.chain.saturating_add(1)),
            _ => (self.fresh(), 0),
        };
        let added = snap.cost();
        if added > self.budget {
            self.forget_all(split.full.iter().chain(&split.diff));
            return;
        }
        if self.bytes.saturating_add(added) > self.budget {
            self.bases.clear();
            self.bytes = 0;
        }
        self.bytes = self.bytes.saturating_add(added);
        self.bases.insert(
            (channel, ranges.into()),
            Base {
                generation,
                chain,
                snap,
            },
        );
        for pid in split.full.iter().chain(&split.diff) {
            self.seen.insert(*pid, generation);
        }
    }

    fn fresh(&mut self) -> u64 {
        let generation = self.next;
        self.next = self.next.saturating_add(1);
        generation
    }

    pub fn forget(&mut self, pid: P) {
        self.seen.remove(&pid);
    }

    pub fn forget_all<'p>(&mut self, pids: impl IntoIterator<Item = &'p P>)
    where
        P: 'p,
    {
        for pid in pids {
            self.seen.remove(pid);
        }
    }

    pub fn restart(&mut self, keyframe_every: u32) {
        self.reset();
        self.keyframe_every = keyframe_every;
    }

    pub fn reset(&mut self) {
        self.seen.clear();
        self.bases.clear();
        self.bytes = 0;
    }

    pub fn bytes(&self) -> usize {
        self.bytes
            .saturating_add(self.seen.len().saturating_mul(SEEN_COST))
    }

    pub fn check(&self) -> Result<(), String> {
        let sum = self
            .bases
            .values()
            .map(|base| base.snap.cost())
            .fold(0usize, usize::saturating_add);
        if sum != self.bytes || self.bytes > self.budget {
            return Err(format!(
                "diff bases bytes {} sum {sum} budget {}",
                self.bytes, self.budget
            ));
        }
        if self
            .bases
            .values()
            .any(|base| base.chain > self.keyframe_every)
        {
            return Err("a diff base chain runs past the keyframe interval".into());
        }
        Ok(())
    }
}
