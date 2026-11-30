// SPDX-License-Identifier: AGPL-3.0-or-later

use core::hash::Hash;
use std::sync::Arc;

use foldhash::fast::FixedState;
use hashbrown::HashMap;

use crate::ids::ChannelId;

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

    pub fn missing(&mut self, pids: &[P], channel: ChannelId, stamp: &Arc<[u64]>) -> Vec<P> {
        let mut out = Vec::new();
        for pid in pids {
            let holds = match self.by_pid.get_mut(pid) {
                Some((held, kept)) if *held == channel => {
                    if Arc::ptr_eq(kept, stamp) {
                        true
                    } else if kept.as_ref() == stamp.as_ref() {
                        *kept = Arc::clone(stamp);
                        true
                    } else {
                        false
                    }
                }
                _ => false,
            };
            if !holds {
                out.push(*pid);
            }
        }
        out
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
