// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeMap;
use std::time::Duration;

use super::early::EARLY_KEY_PACKAGE_SWEEP;
use super::{DaveEffect, DaveGroup, DaveResult, PeerKey, Roster, removal, transition};

pub const REPLACEMENT_SWEEP: Duration = EARLY_KEY_PACKAGE_SWEEP;

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct Replacements {
    pub(crate) awaiting: BTreeMap<PeerKey, u64>,
    pub(crate) sweep: u64,
    pub(crate) armed: bool,
}

impl Replacements {
    pub fn awaiting(&self, key: &str) -> bool {
        self.awaiting.contains_key(key)
    }

    pub fn len(&self) -> usize {
        self.awaiting.len()
    }

    pub fn is_empty(&self) -> bool {
        self.awaiting.is_empty()
    }

    fn defer(&mut self, key: &str) -> bool {
        self.awaiting.insert(key.to_owned(), self.sweep);
        let arm = !self.armed;
        self.armed = true;
        arm
    }

    pub(crate) fn release(&mut self, key: &str) {
        self.awaiting.remove(key);
    }

    pub(crate) fn clear(&mut self) {
        self.awaiting.clear();
    }

    fn sweep(&mut self) -> (bool, bool) {
        let before = self.awaiting.len();
        let sweep = self.sweep;
        self.awaiting.retain(|_, deferred| *deferred == sweep);
        self.sweep += 1;
        self.armed = !self.awaiting.is_empty();
        (self.awaiting.len() != before, self.armed)
    }
}

pub fn only_deferred_removals(room: &DaveGroup) -> bool {
    room.pending_removals
        .keys()
        .all(|key| room.replacements.awaiting(key))
}

pub fn defer(key: &str, room: &mut DaveGroup, out: &mut Vec<DaveEffect>) {
    if room.replacements.defer(key) {
        out.push(DaveEffect::ArmReplacementTimer {
            after: REPLACEMENT_SWEEP,
        });
    }
}

pub fn expire(room: &mut DaveGroup, roster: &Roster, out: &mut Vec<DaveEffect>) -> DaveResult {
    let (released, rearm) = room.replacements.sweep();
    if rearm {
        out.push(DaveEffect::ArmReplacementTimer {
            after: REPLACEMENT_SWEEP,
        });
    }
    if !released {
        return Ok(());
    }
    if room.group_ready && roster.len() < 2 {
        return transition::reset_after_peer_change_during_commit(room, roster, out);
    }
    removal::drive_pending(room, roster, out)
}
