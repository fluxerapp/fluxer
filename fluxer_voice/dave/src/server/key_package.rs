// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};

use super::commit;
use super::peers::{self, Roster, candidate_map, dave_peer};
use super::proposal::{self, RoundRefs};
use super::state::PendingKeyPackage;
use super::{
    BOOTSTRAP_CANDIDATE_CAP, COMMIT_TIMEOUT, DaveEffect, DaveFault, DaveFrame, DaveGroup,
    DaveResult, PENDING_KEY_PACKAGE_BYTES_MAX, PENDING_KEY_PACKAGE_CAP, Payload, PeerKey,
    ROUND_PROPOSAL_BYTES_MAX, deliver, membership, prompt, transition,
};
use crate::sys::safe::{LeafKeys, key_package_leaf_keys};

enum KeyPackageStatus {
    Member,
    Replay,
    Conflict,
    New,
}

pub fn prompt(
    key: &str,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if prompt::key_package_allowed(key, roster, room) {
        joiner_prepare_effects(key, roster, room, out);
    }
    Ok(())
}

pub fn prepare_joiners(
    keys: &[PeerKey],
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) {
    for key in keys {
        joiner_prepare_effects(key, roster, room, out);
    }
}

fn joiner_prepare_effects(
    key: &str,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) {
    let transition_id = transition::ensure(room);
    commit::prepare_joiner(key, transition_id, roster, room, out);
    if !room.package.is_empty()
        && let Some(early) = room.early.as_mut()
    {
        early.prompted(key);
    }
}

pub fn announce_reset(key: &str, roster: &Roster, room: &mut DaveGroup, out: &mut Vec<DaveEffect>) {
    if room.group_ready
        || room.round.bootstrap_by.is_some()
        || !dave_peer(key, roster, room.protocol_version)
    {
        return;
    }
    let transition_id = transition::ensure(room);
    deliver(out, key, commit::prepare_frame(room, transition_id));
}

pub fn key_package(
    key: &str,
    key_package: &[u8],
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if key_package.is_empty() {
        if commit::commit_in_flight(room) {
            return Ok(());
        }
        return reject_joiner(key, roster, room, out);
    }
    if !key_package_allowed(key, roster, room) {
        return Ok(());
    }
    match key_package_status(key, key_package, room) {
        KeyPackageStatus::Member | KeyPackageStatus::Replay => Ok(()),
        KeyPackageStatus::Conflict => {
            if commit::commit_in_flight(room) {
                return Ok(());
            }
            drop_pending_key_package(key, room);
            accept_key_package(key, key_package, roster, room, out)
        }
        KeyPackageStatus::New => accept_key_package(key, key_package, roster, room, out),
    }
}

fn key_package_allowed(key: &str, roster: &Roster, room: &DaveGroup) -> bool {
    dave_peer(key, roster, room.protocol_version)
        && !transition::commit_timeout_exhausted(room)
        && room.sender.is_some()
}

fn key_package_status(key: &str, key_package: &[u8], room: &DaveGroup) -> KeyPackageStatus {
    if room.group_members.contains(key) {
        return KeyPackageStatus::Member;
    }
    match room.pending_keys.get(key) {
        Some(pending) if pending.package[..] == *key_package => KeyPackageStatus::Replay,
        Some(_) => KeyPackageStatus::Conflict,
        None => KeyPackageStatus::New,
    }
}

fn drop_pending_key_package(key: &str, room: &mut DaveGroup) {
    room.pending_keys.remove(key);
    room.round.bootstrap_proposals.remove(key);
}

fn accept_key_package(
    key: &str,
    key_package: &[u8],
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    let Some(proposal) = proposal::sign_add_proposal(key, key_package, roster, room)?
        .filter(commit::add_fits_a_round)
    else {
        return reject_joiner(key, roster, room, out);
    };
    let Some(leaf_keys) = key_package_leaf_keys(key_package)
        .filter(|leaf_keys| leaf_keys_claimable(key, leaf_keys, room))
    else {
        return reject_joiner(key, roster, room, out);
    };
    let pending = PendingKeyPackage {
        package: Payload::from(key_package),
        leaf_keys: Some(leaf_keys),
    };
    if !store_pending_key_package(key, pending, proposal, room) {
        drop_pending_key_package(key, room);
        return deliver_next_pending_key(room, roster, out);
    }
    continue_key_package(key, roster, room, out)
}

pub(crate) fn leaf_keys_claimable(key: &str, leaf_keys: &LeafKeys, room: &DaveGroup) -> bool {
    let pending_holder = room.pending_keys.iter().any(|(other, pending)| {
        other != key
            && pending
                .leaf_keys
                .as_ref()
                .is_none_or(|held| held.shares_a_key_with(leaf_keys))
    });
    let joiner_holder = room
        .round
        .joiners
        .iter()
        .any(|(other, joiner)| other != key && joiner.leaf_keys.shares_a_key_with(leaf_keys));
    !pending_holder && !joiner_holder && leaf_holders_departing(leaf_keys, room)
}

pub(crate) fn leaf_holders_departing(leaf_keys: &LeafKeys, room: &DaveGroup) -> bool {
    room.leaves.holders(leaf_keys).all(|identity| {
        room.pending_removals
            .values()
            .any(|removed| removed == identity)
    })
}

fn bounded_binary_map(map: &BTreeMap<PeerKey, Payload>, bytes_max: usize) -> bool {
    map.len() <= PENDING_KEY_PACKAGE_CAP
        && map.values().map(|value| value.len()).sum::<usize>() <= bytes_max
}

fn insert_fits<V>(
    map: &BTreeMap<PeerKey, V>,
    key: &str,
    value_len: usize,
    len_of: impl Fn(&V) -> usize,
    bytes_max: usize,
) -> bool {
    let replaced = map.get(key).map(&len_of);
    let count = map.len() + usize::from(replaced.is_none());
    let bytes = map.values().map(&len_of).sum::<usize>() - replaced.unwrap_or(0) + value_len;
    count <= PENDING_KEY_PACKAGE_CAP && bytes <= bytes_max
}

fn store_pending_key_package(
    key: &str,
    pending: PendingKeyPackage,
    proposal: Payload,
    room: &mut DaveGroup,
) -> bool {
    if !insert_fits(
        &room.pending_keys,
        key,
        pending.package.len(),
        |held| held.package.len(),
        PENDING_KEY_PACKAGE_BYTES_MAX,
    ) {
        return false;
    }
    if !room.group_ready {
        if !insert_fits(
            &room.round.bootstrap_proposals,
            key,
            proposal.len(),
            |held| held.len(),
            ROUND_PROPOSAL_BYTES_MAX,
        ) {
            return false;
        }
        room.round
            .bootstrap_proposals
            .insert(key.to_owned(), proposal);
    }
    room.pending_keys.insert(key.to_owned(), pending);
    true
}

fn continue_key_package(
    key: &str,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if bootstrap_commit_in_flight(room) {
        return extend_bootstrap_round(key, roster, room, out);
    }
    if !room.group_ready && room.round.bootstrap_by.is_none() {
        return membership::drive_membership(room, roster, out);
    }
    deliver_next_pending_key(room, roster, out)
}

fn bootstrap_commit_in_flight(room: &DaveGroup) -> bool {
    !room.group_ready && room.round.bootstrap_by.is_some() && commit::commit_in_flight(room)
}

fn start_bootstrap_round(
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if room.rounds_held {
        return Ok(());
    }
    let candidates = peers::take_pending_candidates(
        &room.pending_keys,
        roster,
        BOOTSTRAP_CANDIDATE_CAP,
        room.protocol_version,
    );
    if candidates.len() < 2 {
        return Ok(());
    }
    create_bootstrap_round(candidates, room, out)
}

fn create_bootstrap_round(
    candidates: Vec<PeerKey>,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    let proposals = proposal::bootstrap_proposals(&candidates, room)?;
    let refs = proposal::bootstrap_reference_state(&proposals)?;
    let round_proposals: BTreeMap<PeerKey, Payload> = proposals
        .iter()
        .map(|proposal| (proposal.target.clone(), proposal.proposal.clone()))
        .collect();
    let candidate_set = candidate_map(&candidates).ok_or(DaveFault::RoundStateInvalid)?;
    let proposal_count = candidates.len() - 1;
    if round_proposals.len() != candidates.len()
        || !bounded_binary_map(&round_proposals, ROUND_PROPOSAL_BYTES_MAX)
        || !proposal::bootstrap_reference_state_valid(&candidate_set, &refs, proposal_count)
    {
        return Err(DaveFault::RoundStateInvalid);
    }
    let mut effects = Vec::with_capacity(candidates.len() + 1);
    proposal::bootstrap_candidate_effects(&candidates, &proposals, &refs, room, &mut effects)?;
    let transition_id = transition::ensure(room);
    room.round.bootstrap_by = Some(candidates[0].clone());
    room.round.bootstrap_proposals = round_proposals;
    update_bootstrap_round(room, candidates, candidate_set, refs, proposal_count);
    out.append(&mut effects);
    out.push(DaveEffect::ArmCommitTimer {
        transition_id,
        after: COMMIT_TIMEOUT,
    });
    Ok(())
}

fn update_bootstrap_round(
    room: &mut DaveGroup,
    proposal_order: Vec<PeerKey>,
    candidates: BTreeSet<PeerKey>,
    refs: RoundRefs,
    proposal_count: usize,
) {
    room.round.bootstrap_proposal_order = proposal_order;
    room.round.commit_candidates = candidates;
    room.round.proposal_refs = refs.proposal_refs;
    room.round.log_issued();
    room.round.welcome_refs = refs.welcome_refs;
    room.round.candidate_excluded_refs = refs.excluded;
    room.round.proposal_count = proposal_count;
}

fn extend_bootstrap_round(
    key: &str,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    let candidates = &room.round.commit_candidates;
    if candidates.contains(key) || candidates.len() >= BOOTSTRAP_CANDIDATE_CAP {
        return Ok(());
    }
    if !dave_peer(key, roster, room.protocol_version) {
        return Err(DaveFault::RoundStateInvalid);
    }
    let candidates = candidates.clone();
    let extension = proposal::bootstrap_extension_payloads(key, &candidates, room)?;
    let (extended, refs, proposal_count) =
        proposal::bootstrap_extension_state(key, &candidates, &extension, room)?;
    let transition_id = room
        .transition
        .epoch_id
        .ok_or(DaveFault::RoundStateInvalid)?;
    let existing = room.round.bootstrap_proposal_order.clone();
    let mut order = existing.clone();
    order.push(key.to_owned());
    update_bootstrap_round(room, order, extended, refs, proposal_count);
    let mut effects = Vec::with_capacity(existing.len() + 3);
    commit::prepare_joiner(key, transition_id, roster, room, &mut effects);
    deliver(
        &mut effects,
        key,
        DaveFrame::Proposals(extension.new_candidate_payload),
    );
    commit::round_proposal_effects(&existing, &extension.late_proposal, &mut effects)?;
    out.append(&mut effects);
    Ok(())
}

fn reject_joiner(
    joiner: &str,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    drop_pending_key_package(joiner, room);
    if bootstrap_key_package_retry_allowed(joiner, roster, room) {
        retry_bootstrap_key_package(joiner, roster, room, out)
    } else {
        deliver_next_pending_key(room, roster, out)
    }
}

fn bootstrap_key_package_retry_allowed(joiner: &str, roster: &Roster, room: &DaveGroup) -> bool {
    !transition::commit_timeout_exhausted(room)
        && dave_peer(joiner, roster, room.protocol_version)
        && !room.group_ready
        && !commit::commit_in_flight(room)
        && !room.group_members.contains(joiner)
        && !room.pending_keys.contains_key(joiner)
        && !room.key_package_retries.contains(joiner)
}

fn retry_bootstrap_key_package(
    joiner: &str,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    let mut retries = room.key_package_retries.clone();
    retries.insert(joiner.to_owned());
    transition::cancel_round_timers(room, out);
    transition::reset_unestablished_group(room);
    room.key_package_retries = retries;
    membership::drive_membership(room, roster, out)
}

pub fn deliver_next_pending_key(
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if !commit::idle(room) {
        return Ok(());
    }
    if !room.group_ready {
        return start_bootstrap_round(roster, room, out);
    }
    commit::start_round(room, roster, out)
}
