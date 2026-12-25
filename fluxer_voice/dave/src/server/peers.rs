// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};

pub type PeerKey = String;

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct PeerView {
    pub user_id: String,
    pub session_id: String,
    pub roster_pending: bool,
    pub dave_protocol_version: u16,
}

pub type Roster = BTreeMap<PeerKey, PeerView>;

pub fn candidate_map(candidates: &[PeerKey]) -> Option<BTreeSet<PeerKey>> {
    let map: BTreeSet<PeerKey> = candidates.iter().cloned().collect();
    (map.len() == candidates.len()).then_some(map)
}

pub fn dave_peer(key: &str, roster: &Roster, protocol_version: u16) -> bool {
    roster
        .get(key)
        .is_some_and(|peer| !peer.roster_pending && peer.dave_protocol_version == protocol_version)
}

pub fn dave_peers(roster: &Roster, protocol_version: u16) -> Vec<PeerKey> {
    roster
        .keys()
        .filter(|key| dave_peer(key, roster, protocol_version))
        .cloned()
        .collect()
}

pub fn take_pending_candidates<V>(
    pending_keys: &BTreeMap<PeerKey, V>,
    roster: &Roster,
    limit: usize,
    protocol_version: u16,
) -> Vec<PeerKey> {
    pending_keys
        .keys()
        .filter(|key| dave_peer(key, roster, protocol_version))
        .take(limit)
        .cloned()
        .collect()
}

fn unjoined<V, J>(
    key: &str,
    group_members: &BTreeSet<PeerKey>,
    pending_keys: &BTreeMap<PeerKey, V>,
    round_joiners: &BTreeMap<PeerKey, J>,
) -> bool {
    !group_members.contains(key)
        && !pending_keys.contains_key(key)
        && !round_joiners.contains_key(key)
}

pub fn select_unjoined<V, J>(
    roster: &Roster,
    group_members: &BTreeSet<PeerKey>,
    pending_keys: &BTreeMap<PeerKey, V>,
    round_joiners: &BTreeMap<PeerKey, J>,
    limit: usize,
) -> Vec<PeerKey> {
    roster
        .keys()
        .filter(|key| unjoined(key, group_members, pending_keys, round_joiners))
        .take(limit)
        .cloned()
        .collect()
}

pub fn current_unjoined<V, J>(
    keys: &[PeerKey],
    roster: &Roster,
    group_members: &BTreeSet<PeerKey>,
    pending_keys: &BTreeMap<PeerKey, V>,
    round_joiners: &BTreeMap<PeerKey, J>,
) -> Vec<PeerKey> {
    keys.iter()
        .filter(|key| {
            roster.contains_key(key.as_str())
                && unjoined(key, group_members, pending_keys, round_joiners)
        })
        .cloned()
        .collect()
}

pub fn unjoined_limit<V, J>(
    group_members: &BTreeSet<PeerKey>,
    pending_keys: &BTreeMap<PeerKey, V>,
    round_joiners: &BTreeMap<PeerKey, J>,
    active_count: usize,
    cap: usize,
) -> Option<usize> {
    let round_extra = round_joiners
        .keys()
        .filter(|key| !group_members.contains(*key) && !pending_keys.contains_key(*key))
        .count();
    let known = group_members.len() + pending_keys.len() + round_extra;
    let outstanding = pending_keys.len() + round_extra;
    let available = cap.saturating_sub(outstanding);
    (known < active_count && available > 0).then_some(available)
}
