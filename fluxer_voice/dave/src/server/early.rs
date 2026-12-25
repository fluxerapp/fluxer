// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};
use std::time::Duration;

use super::peers::{PeerView, Roster, dave_peer};
use super::{
    DaveEffect, DaveGroup, DaveResult, PENDING_KEY_PACKAGE_BYTES_MAX, PENDING_KEY_PACKAGE_CAP,
    Payload, PeerKey, key_package,
};

pub const EARLY_KEY_PACKAGE_CAP: usize = PENDING_KEY_PACKAGE_CAP;
pub const EARLY_KEY_PACKAGE_BYTES_MAX: usize = PENDING_KEY_PACKAGE_BYTES_MAX;
pub const EARLY_KEY_PACKAGE_SWEEP: Duration = Duration::from_secs(5);

#[derive(Clone, Copy, Debug, Default, Eq, PartialEq)]
pub struct EarlyOutcomes {
    pub held: u64,
    pub used: u64,
    pub expired: u64,
    pub refused: u64,
    pub mismatched: u64,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub(crate) struct Slot {
    pub(crate) user_id: String,
    pub(crate) session_id: String,
    pub(crate) protocol_version: u16,
    pub(crate) key_package: Payload,
    pub(crate) sweep: u64,
}

#[derive(Clone, Debug, Default, Eq, PartialEq)]
pub struct EarlyKeyPackages {
    pub(crate) slots: BTreeMap<PeerKey, Slot>,
    pub(crate) prompted: BTreeSet<PeerKey>,
    pub(crate) due: Vec<PeerKey>,
    pub(crate) bytes: usize,
    pub(crate) sweep: u64,
    pub(crate) armed: bool,
    pub(crate) outcomes: EarlyOutcomes,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Hold {
    Held { arm: bool },
    Kept,
    Refused,
}

impl EarlyKeyPackages {
    pub fn len(&self) -> usize {
        self.slots.len()
    }

    pub fn is_empty(&self) -> bool {
        self.slots.is_empty()
    }

    pub fn bytes(&self) -> usize {
        self.bytes
    }

    pub fn holds(&self, key: &str) -> bool {
        self.slots.contains_key(key)
    }

    pub fn was_prompted(&self, key: &str) -> bool {
        self.prompted.contains(key)
    }

    pub fn outcomes(&self) -> EarlyOutcomes {
        self.outcomes
    }

    pub(crate) fn prompted(&mut self, key: &str) {
        if !self.prompted.contains(key) {
            self.prompted.insert(key.to_owned());
        }
        self.mark_due(key);
    }

    fn mark_due(&mut self, key: &str) {
        if self.slots.contains_key(key) && !self.due.iter().any(|due| due == key) {
            self.due.push(key.to_owned());
        }
        assert!(self.due.len() <= self.slots.len());
    }

    pub(crate) fn forget(&mut self, key: &str) {
        self.remove(key);
        self.prompted.remove(key);
    }

    fn remove(&mut self, key: &str) -> Option<Slot> {
        let slot = self.slots.remove(key)?;
        self.bytes -= slot.key_package.len();
        self.due.retain(|due| due != key);
        Some(slot)
    }

    fn hold(&mut self, key: &str, key_package: &[u8], peer: &PeerView, version: u16) -> Hold {
        if key_package.is_empty()
            || key_package.len() > EARLY_KEY_PACKAGE_BYTES_MAX
            || peer.dave_protocol_version != version
        {
            self.outcomes.refused += 1;
            return Hold::Refused;
        }
        if let Some(held) = self.slots.get(key) {
            if held.key_package[..] == *key_package {
                return Hold::Kept;
            }
            self.remove(key);
        }
        if self.slots.len() >= EARLY_KEY_PACKAGE_CAP
            || self.bytes + key_package.len() > EARLY_KEY_PACKAGE_BYTES_MAX
        {
            self.outcomes.refused += 1;
            return Hold::Refused;
        }
        self.slots.insert(
            key.to_owned(),
            Slot {
                user_id: peer.user_id.clone(),
                session_id: peer.session_id.clone(),
                protocol_version: version,
                key_package: Payload::from(key_package),
                sweep: self.sweep,
            },
        );
        self.bytes += key_package.len();
        self.outcomes.held += 1;
        assert!(self.slots.len() <= EARLY_KEY_PACKAGE_CAP);
        assert!(self.bytes <= EARLY_KEY_PACKAGE_BYTES_MAX);
        let arm = !self.armed;
        self.armed = true;
        Hold::Held { arm }
    }

    fn sweep(&mut self) -> bool {
        let stale: Vec<PeerKey> = self
            .slots
            .iter()
            .filter(|(_, slot)| slot.sweep != self.sweep)
            .map(|(key, _)| key.clone())
            .collect();
        for key in stale {
            self.remove(&key);
            self.outcomes.expired += 1;
        }
        self.sweep += 1;
        self.armed = !self.slots.is_empty();
        self.armed
    }
}

pub fn early_key_package(
    key: &str,
    key_package: &[u8],
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    let version = room.protocol_version;
    let answer = room
        .early
        .as_ref()
        .is_none_or(|early| early.was_prompted(key) && dave_peer(key, roster, version));
    if answer {
        return key_package::key_package(key, key_package, roster, room, out);
    }
    let (Some(early), Some(peer)) = (room.early.as_mut(), roster.get(key)) else {
        return Ok(());
    };
    match early.hold(key, key_package, peer, version) {
        Hold::Held { arm } => {
            if arm {
                out.push(DaveEffect::ArmEarlyKeyPackageTimer {
                    after: EARLY_KEY_PACKAGE_SWEEP,
                });
            }
            if early.was_prompted(key) {
                early.mark_due(key);
            }
        }
        Hold::Kept | Hold::Refused => {}
    }
    Ok(())
}

pub fn joined(key: &str, room: &mut DaveGroup) {
    if let Some(early) = room.early.as_mut()
        && early.was_prompted(key)
    {
        early.mark_due(key);
    }
}

pub fn left(key: &str, room: &mut DaveGroup) {
    if let Some(early) = room.early.as_mut() {
        early.forget(key);
    }
}

pub fn expire(room: &mut DaveGroup, out: &mut Vec<DaveEffect>) {
    let Some(early) = room.early.as_mut() else {
        return;
    };
    if early.sweep() {
        out.push(DaveEffect::ArmEarlyKeyPackageTimer {
            after: EARLY_KEY_PACKAGE_SWEEP,
        });
    }
}

pub fn drain(roster: &Roster, room: &mut DaveGroup, out: &mut Vec<DaveEffect>) -> DaveResult {
    let mut visited: BTreeSet<PeerKey> = BTreeSet::new();
    loop {
        let Some(early) = room.early.as_mut() else {
            return Ok(());
        };
        let Some(key) = early.due.pop() else {
            return Ok(());
        };
        if !visited.insert(key.clone()) || !dave_peer(&key, roster, room.protocol_version) {
            continue;
        }
        let Some(slot) = early.remove(&key) else {
            continue;
        };
        let matches = roster.get(&key).is_some_and(|peer| {
            peer.user_id == slot.user_id
                && peer.session_id == slot.session_id
                && peer.dave_protocol_version == slot.protocol_version
        }) && slot.protocol_version == room.protocol_version;
        if !matches {
            early.outcomes.mismatched += 1;
            continue;
        }
        early.outcomes.used += 1;
        key_package::key_package(&key, &slot.key_package, roster, room, out)?;
    }
}
