// SPDX-License-Identifier: AGPL-3.0-or-later

use core::hash::Hash;
use std::sync::Arc;

use foldhash::fast::FixedState;
use hashbrown::HashMap;

use crate::ids::ChannelId;
use crate::render;

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Verdict {
    Holds,
    Waits,
    Sends,
}

#[derive(Debug)]
pub struct Held<P> {
    on: bool,
    by_pid: HashMap<P, (ChannelId, Arc<[u64]>), FixedState>,
}

impl<P: Copy + Eq + Hash> Held<P> {
    pub fn new(seed: u64) -> Held<P> {
        Held {
            on: false,
            by_pid: HashMap::with_hasher(FixedState::with_seed(seed.rotate_left(29))),
        }
    }

    pub fn enabled(&self) -> bool {
        self.on
    }

    pub fn set(&mut self, on: bool) {
        self.on = on;
        self.by_pid.clear();
    }

    pub fn missing(
        &mut self,
        pids: &[P],
        channel: ChannelId,
        stamp: &Arc<[u64]>,
        counts_wait: bool,
    ) -> (Vec<P>, bool) {
        let mut out = Vec::new();
        let mut waited = false;
        let mut seen: HashMap<usize, Verdict, FixedState> =
            HashMap::with_hasher(FixedState::with_seed(0));
        for pid in pids {
            let verdict = match self.by_pid.get_mut(pid) {
                Some((held, kept)) if *held == channel => {
                    let key = Arc::as_ptr(kept).cast::<u64>() as usize;
                    let verdict = match seen.get(&key) {
                        Some(found) => *found,
                        None => {
                            let found =
                                if Arc::ptr_eq(kept, stamp) || kept.as_ref() == stamp.as_ref() {
                                    Verdict::Holds
                                } else if counts_wait && render::same_rows(kept, stamp) {
                                    Verdict::Waits
                                } else {
                                    Verdict::Sends
                                };
                            seen.insert(key, found);
                            found
                        }
                    };
                    if verdict == Verdict::Holds && !Arc::ptr_eq(kept, stamp) {
                        *kept = Arc::clone(stamp);
                    }
                    verdict
                }
                _ => Verdict::Sends,
            };
            match verdict {
                Verdict::Holds => {}
                Verdict::Waits => waited = true,
                Verdict::Sends => out.push(*pid),
            }
        }
        (out, waited)
    }

    pub fn record<'p>(
        &mut self,
        pids: impl IntoIterator<Item = &'p P>,
        channel: ChannelId,
        stamp: &Arc<[u64]>,
    ) where
        P: 'p,
    {
        if !self.on {
            return;
        }
        for pid in pids {
            self.by_pid.insert(*pid, (channel, Arc::clone(stamp)));
        }
    }

    pub fn forget(&mut self, pid: &P) {
        self.by_pid.remove(pid);
    }

    pub fn forget_all<'p>(&mut self, pids: impl IntoIterator<Item = &'p P>)
    where
        P: 'p,
    {
        for pid in pids {
            self.by_pid.remove(pid);
        }
    }

    pub fn clear(&mut self) {
        self.by_pid.clear();
    }

    pub fn len(&self) -> usize {
        self.by_pid.len()
    }

    pub fn is_empty(&self) -> bool {
        self.by_pid.is_empty()
    }
}
