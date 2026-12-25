// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::{BTreeMap, BTreeSet};

use super::peers::{Roster, candidate_map, dave_peer};
use super::reference_set::ReferenceSet;
use super::state::{CommittedBy, Round, RoundJoiner, mls_identity};
use super::{
    COMMIT_PARSES_PER_PEER_MAX, COMMIT_TIMEOUT, DaveClose, DaveEffect, DaveFault, DaveFrame,
    DaveGroup, DaveResult, FOREIGN_COMMITS_PER_PEER_MAX, PENDING_KEY_PACKAGE_CAP,
    PROPOSAL_HISTORY_BYTES_MAX, Payload, PeerKey, ROTATION_INTERVAL, ROUND_PROPOSAL_BYTES_MAX,
    ROUND_PROPOSALS_MAX, TRANSITION_BLOB_BYTES_MAX, deliver, key_package, proposal, removal,
    replacement, transition, valid_proposals_payload,
};
use crate::identity::{derive_user_id, encode_composite_identity};
use crate::sys::safe::{
    CommitHeader, CommitWelcomeFrame, LeafKeys, parse_group_commit_welcome, peek_commit_header,
    welcomes_for_members,
};

const MERGED_HEADER_BYTES_MAX: usize = 5;

pub fn commit_in_flight(room: &DaveGroup) -> bool {
    !room.round.commit_candidates.is_empty()
}

pub fn idle(room: &DaveGroup) -> bool {
    room.transition.pending.is_none()
        && room.round.commit_candidates.is_empty()
        && room.round.joiners.is_empty()
        && room.round.removals.is_empty()
        && !room.round.rotation
}

fn rotation_state_idle(room: &DaveGroup) -> bool {
    idle(room) && room.pending_removals.is_empty() && room.pending_keys.is_empty()
}

pub fn rotation_effects_if_idle(room: &DaveGroup, out: &mut Vec<DaveEffect>) {
    if rotation_state_idle(room) {
        out.push(DaveEffect::ArmRotationTimer {
            after: ROTATION_INTERVAL,
        });
    }
}

pub fn prepare_frame(room: &DaveGroup, transition_id: u16) -> DaveFrame {
    DaveFrame::PrepareEpoch {
        transition_id,
        epoch: room.epoch + 1,
        protocol_version: room.protocol_version,
    }
}

pub fn prepare_joiner(
    key: &str,
    transition_id: u16,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) {
    let prepare = prepare_frame(room, transition_id);
    if prepared(room, key, &prepare) {
        return;
    }
    if !room.package.is_empty() {
        deliver(
            out,
            key,
            DaveFrame::ExternalSenderPackage(room.package.clone()),
        );
    }
    if dave_peer(key, roster, room.protocol_version) {
        room.transition
            .prepared
            .insert(key.to_owned(), prepare.clone());
    }
    deliver(out, key, prepare);
}

fn prepared(room: &DaveGroup, key: &str, prepare: &DaveFrame) -> bool {
    room.transition.prepared.get(key) == Some(prepare)
}

pub fn round_proposal_effects(
    recipients: &[PeerKey],
    proposal: &Payload,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if !valid_proposals_payload(proposal) {
        return Err(DaveFault::RoundStateInvalid);
    }
    for key in recipients {
        deliver(out, key, DaveFrame::Proposals(proposal.clone()));
    }
    Ok(())
}

pub fn round_prepare_recipients(room: &DaveGroup) -> DaveResult<BTreeSet<PeerKey>> {
    if !room.group_ready {
        return Err(DaveFault::RoundStateInvalid);
    }
    let mut recipients = room.group_members.clone();
    for joiner in room.round.joiners.keys() {
        if !recipients.insert(joiner.clone()) {
            return Err(DaveFault::RoundStateInvalid);
        }
    }
    Ok(recipients)
}

fn online_members(room: &DaveGroup, roster: &Roster) -> Vec<PeerKey> {
    room.group_members
        .iter()
        .filter(|key| dave_peer(key, roster, room.protocol_version))
        .cloned()
        .collect()
}

#[derive(Default)]
struct Batch {
    sets: Vec<Payload>,
    bytes: usize,
    removals: BTreeSet<PeerKey>,
    joiners: BTreeMap<PeerKey, RoundJoiner>,
}

pub fn add_fits_a_round(proposal: &Payload) -> bool {
    Batch::default().fits(proposal)
}

impl Batch {
    fn fits(&self, proposal: &Payload) -> bool {
        self.sets.len() < ROUND_PROPOSALS_MAX
            && self.bytes + proposal.len() + MERGED_HEADER_BYTES_MAX <= ROUND_PROPOSAL_BYTES_MAX
    }

    fn push(&mut self, proposal: Payload) {
        self.bytes += proposal.len();
        self.sets.push(proposal);
    }
}

pub fn start_round(room: &mut DaveGroup, roster: &Roster, out: &mut Vec<DaveEffect>) -> DaveResult {
    if room.rounds_held || !room.group_ready || !idle(room) {
        return Ok(());
    }
    let members = &room.group_members;
    room.pending_keys.retain(|key, _| !members.contains(key));
    if room.pending_removals.is_empty() && room.pending_keys.is_empty() {
        return Ok(());
    }
    if waiting_for_replacements(room, roster) {
        return Ok(());
    }
    let candidates = online_members(room, roster);
    if candidates.is_empty() {
        return transition::reset_after_peer_change_during_commit(room, roster, out);
    }
    let mut batch = Batch::default();
    collect_removals(room, &mut batch)?;
    collect_joiners(room, roster, &mut batch)?;
    if batch.sets.is_empty() {
        return Ok(());
    }
    create_round(candidates, batch, room, roster, out)
}

fn waiting_for_replacements(room: &DaveGroup, roster: &Roster) -> bool {
    !room.pending_removals.is_empty()
        && replacement::only_deferred_removals(room)
        && !room
            .pending_keys
            .keys()
            .any(|key| dave_peer(key, roster, room.protocol_version))
}

fn collect_removals(room: &DaveGroup, batch: &mut Batch) -> DaveResult {
    for (key, identity) in &room.pending_removals {
        let proposal = removal::removal_proposal(identity, room)?;
        if !batch.fits(&proposal) {
            break;
        }
        batch.push(proposal);
        batch.removals.insert(key.clone());
    }
    Ok(())
}

fn collect_joiners(room: &mut DaveGroup, roster: &Roster, batch: &mut Batch) -> DaveResult {
    if batch.removals.len() < room.pending_removals.len() {
        return Ok(());
    }
    let keys: Vec<PeerKey> = room
        .pending_keys
        .keys()
        .filter(|key| dave_peer(key, roster, room.protocol_version))
        .cloned()
        .collect();
    for key in keys {
        if batch.joiners.len() == PENDING_KEY_PACKAGE_CAP {
            break;
        }
        let pending = room
            .pending_keys
            .get(&key)
            .ok_or(DaveFault::RoundStateInvalid)?;
        let key_package = pending.package.clone();
        let leaf_keys = pending.leaf_keys.clone().filter(|leaf_keys| {
            key_package::leaf_holders_departing(leaf_keys, room)
                && !batch
                    .joiners
                    .values()
                    .any(|joiner| joiner.leaf_keys.shares_a_key_with(leaf_keys))
        });
        let add = match leaf_keys {
            Some(_) => proposal::sign_add_proposal(&key, &key_package, roster, room)?,
            None => None,
        };
        let (Some(add), Some(leaf_keys)) = (add, leaf_keys) else {
            room.pending_keys.remove(&key);
            continue;
        };
        if !batch.fits(&add) {
            break;
        }
        let metadata = proposal::proposal_with_metadata(&key, add, room)?;
        if metadata.proposal_refs.len() != 1 || metadata.welcome_refs.len() != 1 {
            return Err(DaveFault::ReferenceSetInvalid);
        }
        let peer = roster.get(&key).ok_or(DaveFault::RoundStateInvalid)?;
        batch.joiners.insert(
            key,
            RoundJoiner {
                identity: mls_identity(&peer.user_id, &peer.session_id),
                proposal_refs: metadata.proposal_refs,
                welcome_refs: metadata.welcome_refs,
                leaf_keys,
            },
        );
        batch.push(metadata.proposal);
    }
    Ok(())
}

fn joiner_refs(
    joiners: &BTreeMap<PeerKey, RoundJoiner>,
) -> DaveResult<(ReferenceSet, ReferenceSet)> {
    let mut proposal_refs = ReferenceSet::default();
    let mut welcome_refs = ReferenceSet::default();
    for joiner in joiners.values() {
        proposal_refs = proposal_refs
            .merge(&joiner.proposal_refs)
            .map_err(|_| DaveFault::ReferenceSetInvalid)?;
        welcome_refs = welcome_refs
            .merge(&joiner.welcome_refs)
            .map_err(|_| DaveFault::ReferenceSetInvalid)?;
    }
    Ok((proposal_refs, welcome_refs))
}

fn create_round(
    candidates: Vec<PeerKey>,
    batch: Batch,
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    let sets: Vec<&[u8]> = batch.sets.iter().map(|set| &set[..]).collect();
    let merged = proposal::require_merged_proposals(&sets, ROUND_PROPOSALS_MAX, room)?;
    let metadata = proposal::proposal_with_metadata("", merged, room)?;
    let (added_proposals, added_welcomes) = joiner_refs(&batch.joiners)?;
    let removal_refs = metadata
        .proposal_refs
        .without(&added_proposals)
        .map_err(|_| DaveFault::ReferenceSetInvalid)?;
    if metadata.proposal_refs.len() != batch.sets.len()
        || removal_refs.len() != batch.removals.len()
        || metadata.welcome_refs != added_welcomes
    {
        return Err(DaveFault::ReferenceSetInvalid);
    }
    let transition_id = transition::ensure(room);
    room.round.commit_candidates =
        candidate_map(&candidates).ok_or(DaveFault::RoundStateInvalid)?;
    room.round.joiners = batch.joiners;
    room.round.removals = batch.removals;
    room.round.proposal_refs = metadata.proposal_refs;
    room.round.log_issued();
    room.round.welcome_refs = metadata.welcome_refs;
    room.round.candidate_excluded_refs.clear();
    room.round.proposal_count = batch.sets.len();
    let mut effects = Vec::new();
    let joiners: Vec<PeerKey> = room.round.joiners.keys().cloned().collect();
    for joiner in &joiners {
        prepare_joiner(joiner, transition_id, roster, room, &mut effects);
    }
    start(
        &candidates,
        transition_id,
        &metadata.proposal,
        room,
        roster,
        &mut effects,
    )?;
    out.append(&mut effects);
    Ok(())
}

pub fn rotate(room: &mut DaveGroup, roster: &Roster, out: &mut Vec<DaveEffect>) -> DaveResult {
    if !rotation_allowed(room) {
        return Ok(());
    }
    let candidates = online_members(room, roster);
    if candidates.is_empty() {
        return rearm_rotation(out);
    }
    let Some(proposals) = room.require_sender()?.empty_proposals() else {
        return rearm_rotation(out);
    };
    start_rotation_round(candidates, Payload::from(proposals), room, roster, out)
}

fn rotation_allowed(room: &DaveGroup) -> bool {
    room.sender.is_some() && room.group_ready && room.active_count >= 2 && rotation_state_idle(room)
}

fn rearm_rotation(out: &mut Vec<DaveEffect>) -> DaveResult {
    out.push(DaveEffect::ArmRotationTimer {
        after: ROTATION_INTERVAL,
    });
    Ok(())
}

fn start_rotation_round(
    candidates: Vec<PeerKey>,
    proposals: Payload,
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    let metadata = proposal::proposal_with_metadata("", proposals, room)?;
    if !metadata.proposal_refs.is_empty() || !metadata.welcome_refs.is_empty() {
        return Err(DaveFault::RoundStateInvalid);
    }
    let transition_id = transition::ensure(room);
    room.round.commit_candidates =
        candidate_map(&candidates).ok_or(DaveFault::RoundStateInvalid)?;
    room.round.proposal_refs = ReferenceSet::default();
    room.round.welcome_refs = ReferenceSet::default();
    room.round.candidate_excluded_refs.clear();
    room.round.proposal_count = 0;
    room.round.rotation = true;
    start(
        &candidates,
        transition_id,
        &metadata.proposal,
        room,
        roster,
        out,
    )
}

pub fn start(
    candidates: &[PeerKey],
    transition_id: u16,
    proposal: &Payload,
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    let recipients = round_prepare_recipients(room)?;
    let candidate_set = candidate_map(candidates).ok_or(DaveFault::RoundStateInvalid)?;
    let valid = transition_id > 0
        && !recipients.is_empty()
        && !candidates.is_empty()
        && valid_proposals_payload(proposal)
        && candidate_set.is_subset(&room.group_members)
        && room.transition.epoch_id == Some(transition_id)
        && room.round.commit_candidates == candidate_set;
    if !valid {
        return Err(DaveFault::RoundStateInvalid);
    }
    out.push(DaveEffect::CancelRotationTimer);
    for key in recipients
        .iter()
        .filter(|key| dave_peer(key, roster, room.protocol_version))
    {
        let prepare = prepare_frame(room, transition_id);
        if !prepared(room, key, &prepare) {
            deliver(out, key, prepare);
        }
    }
    round_proposal_effects(&online_members(room, roster), proposal, out)?;
    room.round.proposal_bytes = proposal.len();
    room.round.commit_deadline_extended = false;
    out.push(DaveEffect::RoundStarted {
        proposals: room.round.proposal_count,
    });
    out.push(DaveEffect::ArmCommitTimer {
        transition_id,
        after: COMMIT_TIMEOUT,
    });
    Ok(())
}

pub fn member_left_during_commit(
    key: &str,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    let transition_id = room
        .transition
        .epoch_id
        .ok_or(DaveFault::RoundStateInvalid)?;
    let mut updates = Vec::with_capacity(2);
    if let Some(joiner) = room.round.joiners.remove(key) {
        updates.push(revoke_joiner(&joiner, room)?);
    }
    if !room.round.joiners.is_empty()
        && !room.round.removals.contains(key)
        && let Some(identity) = room.pending_removals.get(key).cloned()
    {
        updates.push(append_removal(key, &identity, room)?);
    }
    if room.round.joiners.is_empty() && room.round.removals.is_empty() {
        room.round.rotation = true;
    }
    let left_candidate = room.round.commit_candidates.remove(key);
    let mut new_candidates = Vec::new();
    if left_candidate && room.round.commit_candidates.is_empty() {
        new_candidates = online_members(room, roster);
        if new_candidates.is_empty() {
            return transition::reset_after_peer_change_during_commit(room, roster, out);
        }
        room.round.commit_candidates =
            candidate_map(&new_candidates).ok_or(DaveFault::RoundStateInvalid)?;
        if updates.is_empty() {
            updates.push(proposal::revoke_payload(&ReferenceSet::default())?);
        }
    }
    if updates.is_empty() {
        return Ok(());
    }
    let update_bytes: usize = updates.iter().map(|update| update.len()).sum();
    let Some(sent) = room
        .round
        .proposal_bytes
        .checked_add(update_bytes)
        .filter(|sent| *sent <= PROPOSAL_HISTORY_BYTES_MAX)
    else {
        return transition::reset_after_peer_change_during_commit(room, roster, out);
    };
    room.round.proposal_bytes = sent;
    let prepare = prepare_frame(room, transition_id);
    for candidate in &new_candidates {
        if !prepared(room, candidate, &prepare) {
            deliver(out, candidate, prepare.clone());
        }
    }
    let members = online_members(room, roster);
    for update in &updates {
        round_proposal_effects(&members, update, out)?;
    }
    if new_candidates.is_empty() && room.round.commit_deadline_extended {
        return Ok(());
    }
    room.round.commit_deadline_extended = true;
    out.push(DaveEffect::ArmCommitTimer {
        transition_id,
        after: COMMIT_TIMEOUT,
    });
    Ok(())
}

fn revoke_joiner(joiner: &RoundJoiner, room: &mut DaveGroup) -> DaveResult<Payload> {
    let round = &mut room.round;
    round.proposal_refs = round
        .proposal_refs
        .without(&joiner.proposal_refs)
        .map_err(|_| DaveFault::ReferenceSetInvalid)?;
    round.welcome_refs = round
        .welcome_refs
        .without(&joiner.welcome_refs)
        .map_err(|_| DaveFault::ReferenceSetInvalid)?;
    round.proposal_count = round
        .proposal_count
        .checked_sub(1)
        .ok_or(DaveFault::RoundStateInvalid)?;
    proposal::revoke_payload(&joiner.proposal_refs)
}

fn append_removal(key: &str, identity: &str, room: &mut DaveGroup) -> DaveResult<Payload> {
    let removal = removal::removal_proposal(identity, room)?;
    let metadata = proposal::proposal_with_metadata(key, removal, room)?;
    if metadata.proposal_refs.len() != 1 || !metadata.welcome_refs.is_empty() {
        return Err(DaveFault::ReferenceSetInvalid);
    }
    room.round.proposal_refs = room
        .round
        .proposal_refs
        .merge(&metadata.proposal_refs)
        .map_err(|_| DaveFault::ReferenceSetInvalid)?;
    room.round.log_issued();
    room.round.proposal_count += 1;
    room.round.removals.insert(key.to_owned());
    Ok(metadata.proposal)
}

enum CommitRoute {
    Parse,
    Drop,
    Close,
}

pub fn commit_welcome_payload(
    committer: &str,
    payload: &[u8],
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    let route = match peek_commit_header(payload) {
        Some(header) => route_commit(committer, &header, roster, room),
        None => CommitRoute::Parse,
    };
    let route = match route {
        CommitRoute::Parse if !admit_parse(committer, room) => CommitRoute::Close,
        route => route,
    };
    match route {
        CommitRoute::Drop => Ok(()),
        CommitRoute::Close => {
            close_malformed(committer, out);
            Ok(())
        }
        CommitRoute::Parse => match parse_group_commit_welcome(room.protocol_version, payload) {
            Some(frame) => commit_welcome(committer, &frame, roster, room, out),
            None => {
                close_malformed(committer, out);
                Ok(())
            }
        },
    }
}

fn close_malformed(committer: &str, out: &mut Vec<DaveEffect>) {
    out.push(DaveEffect::Close {
        to: committer.to_owned(),
        close: DaveClose::MalformedCommitWelcome,
    });
}

fn admit_parse(committer: &str, room: &mut DaveGroup) -> bool {
    let parses = room
        .commit_parses
        .window(room.epoch, room.transition.epoch_id)
        .parses
        .entry(committer.to_owned())
        .or_default();
    *parses += 1;
    *parses <= COMMIT_PARSES_PER_PEER_MAX
}

fn route_commit(
    committer: &str,
    header: &CommitHeader,
    roster: &Roster,
    room: &mut DaveGroup,
) -> CommitRoute {
    let current = header.group_id == room.group_id && header.epoch == room.epoch;
    if current && !room.round.issued_all(&header.proposal_refs) {
        return route_foreign(committer, room);
    }
    let candidate = current
        && dave_peer(committer, roster, room.protocol_version)
        && room.sender.is_some()
        && room.round.commit_candidates.contains(committer)
        && sender_valid(committer, header.sender_leaf_index, roster, room)
        && built_for_round(committer, &header.proposal_refs, room)
        && first_parse_of_round(committer, &header.proposal_refs, room);
    if candidate {
        return CommitRoute::Parse;
    }
    room.late_commits += 1;
    CommitRoute::Drop
}

fn route_foreign(committer: &str, room: &mut DaveGroup) -> CommitRoute {
    let seen = {
        let seen = room
            .commit_parses
            .window(room.epoch, room.transition.epoch_id)
            .foreign
            .entry(committer.to_owned())
            .or_default();
        *seen += 1;
        *seen
    };
    if seen == 1 {
        return CommitRoute::Parse;
    }
    room.foreign_commits += 1;
    if seen >= FOREIGN_COMMITS_PER_PEER_MAX {
        CommitRoute::Close
    } else {
        CommitRoute::Drop
    }
}

fn built_for_round(committer: &str, proposal_refs: &[u8], room: &DaveGroup) -> bool {
    expected_reference_sets(committer, room)
        .map_or(true, |(expected, _)| expected.as_bytes() == proposal_refs)
}

fn first_parse_of_round(committer: &str, proposal_refs: &[u8], room: &mut DaveGroup) -> bool {
    let parsed = &mut room
        .commit_parses
        .window(room.epoch, room.transition.epoch_id)
        .candidates;
    if parsed
        .get(committer)
        .is_some_and(|refs| refs.as_slice() == proposal_refs)
    {
        return false;
    }
    parsed.insert(committer.to_owned(), proposal_refs.to_vec());
    true
}

pub fn commit_welcome(
    committer: &str,
    frame: &CommitWelcomeFrame,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if frame.group_id == room.group_id
        && frame.epoch == room.epoch
        && !room.round.issued_all(&frame.proposal_refs)
    {
        room.foreign_commits += 1;
        return Ok(());
    }
    let eligible = dave_peer(committer, roster, room.protocol_version)
        && room.sender.is_some()
        && room.round.commit_candidates.contains(committer);
    if !eligible || !bootstrap_leaf_keys_known(room) {
        return Ok(());
    }
    if !commit_frame_valid(committer, frame, roster, room)? {
        close_malformed(committer, out);
        return Ok(());
    }
    if room.transition.epoch_id.is_none() || !context_valid(room) {
        return Ok(());
    }
    let Some(welcomes) = member_welcomes(committer, frame, room)? else {
        return Ok(());
    };
    accept(committer, frame, welcomes, roster, room, out)
}

type MemberWelcome = (PeerKey, Vec<u8>);

fn member_welcomes(
    committer: &str,
    frame: &CommitWelcomeFrame,
    room: &DaveGroup,
) -> DaveResult<Option<Vec<MemberWelcome>>> {
    let recipients = welcome_recipients(committer, room);
    if recipients.is_empty() {
        return Ok(Some(Vec::new()));
    }
    let refs = recipients
        .iter()
        .map(|key| recipient_welcome_ref(key, room))
        .collect::<DaveResult<Vec<&[u8]>>>()?;
    let Some(welcomes) = welcomes_for_members(room.protocol_version, &frame.welcome, &refs) else {
        return Ok(None);
    };
    Ok(Some(recipients.into_iter().zip(welcomes).collect()))
}

fn recipient_welcome_ref<'a>(key: &str, room: &'a DaveGroup) -> DaveResult<&'a [u8]> {
    let refs = if room.group_ready {
        &room
            .round
            .joiners
            .get(key)
            .ok_or(DaveFault::RoundStateInvalid)?
            .welcome_refs
    } else {
        &room
            .round
            .candidate_excluded_refs
            .get(key)
            .ok_or(DaveFault::RoundStateInvalid)?
            .1
    };
    proposal::single_reference(refs)
}

fn commit_frame_valid(
    committer: &str,
    frame: &CommitWelcomeFrame,
    roster: &Roster,
    room: &DaveGroup,
) -> DaveResult<bool> {
    let framing_valid = !frame.commit.is_empty()
        && frame.commit.len() <= TRANSITION_BLOB_BYTES_MAX
        && frame.welcome.len() <= TRANSITION_BLOB_BYTES_MAX
        && !frame.welcome.is_empty() == welcome_expected(room)
        && frame.group_id == room.group_id
        && frame.epoch == room.epoch
        && sender_valid(committer, frame.sender_leaf_index, roster, room)
        && path_leaf_valid(committer, frame, roster, room)
        && usize::try_from(frame.proposal_count) == Ok(room.round.proposal_count);
    if !framing_valid {
        return Ok(false);
    }
    let (proposal_refs, welcome_refs) = expected_reference_sets(committer, room)?;
    Ok(frame.proposal_refs == proposal_refs.as_bytes()
        && frame.welcome_refs == welcome_refs.as_bytes())
}

fn welcome_expected(room: &DaveGroup) -> bool {
    if room.group_ready {
        !room.round.joiners.is_empty()
    } else {
        room.round.commit_candidates.len() > 1
    }
}

fn expected_reference_sets(
    committer: &str,
    room: &DaveGroup,
) -> DaveResult<(ReferenceSet, ReferenceSet)> {
    let round = &room.round;
    if room.group_ready {
        if !round.candidate_excluded_refs.is_empty() {
            return Err(DaveFault::RoundStateInvalid);
        }
        return Ok((round.proposal_refs.clone(), round.welcome_refs.clone()));
    }
    let (excluded_proposals, excluded_welcomes) = round
        .candidate_excluded_refs
        .get(committer)
        .ok_or(DaveFault::RoundStateInvalid)?;
    let proposal_refs = round
        .proposal_refs
        .without(excluded_proposals)
        .map_err(|_| DaveFault::ReferenceSetInvalid)?;
    let welcome_refs = round
        .welcome_refs
        .without(excluded_welcomes)
        .map_err(|_| DaveFault::ReferenceSetInvalid)?;
    Ok((proposal_refs, welcome_refs))
}

fn sender_valid(
    committer: &str,
    sender_leaf_index: u64,
    roster: &Roster,
    room: &DaveGroup,
) -> bool {
    if !room.group_ready {
        return sender_leaf_index == 0;
    }
    roster
        .get(committer)
        .and_then(|peer| {
            room.leaves
                .leaf(&mls_identity(&peer.user_id, &peer.session_id))
        })
        .is_some_and(|leaf| u64::from(leaf) == sender_leaf_index)
}

fn path_leaf_valid(
    committer: &str,
    frame: &CommitWelcomeFrame,
    roster: &Roster,
    room: &DaveGroup,
) -> bool {
    let Some(path) = &frame.path_leaf else {
        return true;
    };
    let Some(peer) = roster.get(committer) else {
        return false;
    };
    let Ok(identity) = encode_composite_identity(&peer.user_id, &peer.session_id) else {
        return false;
    };
    path.valid
        && path.user_id == derive_user_id(identity.as_bytes())
        && committer_leaf_keys(committer, roster, room)
            .is_some_and(|keys| keys.signature_key == path.keys.signature_key)
}

fn bootstrap_leaf_keys_known(room: &DaveGroup) -> bool {
    room.group_ready
        || room.round.bootstrap_proposal_order.iter().all(|key| {
            room.pending_keys
                .get(key)
                .is_some_and(|pending| pending.leaf_keys.is_some())
        })
}

fn committer_leaf_keys(committer: &str, roster: &Roster, room: &DaveGroup) -> Option<LeafKeys> {
    if room.group_ready {
        let peer = roster.get(committer)?;
        return room
            .leaves
            .keys(&mls_identity(&peer.user_id, &peer.session_id))
            .cloned();
    }
    room.pending_keys.get(committer)?.leaf_keys.clone()
}

fn context_valid(room: &DaveGroup) -> bool {
    let round = &room.round;
    let contexts = [
        !room.group_ready && round.bootstrap_by.is_some(),
        room.group_ready && (!round.joiners.is_empty() || !round.removals.is_empty()),
        room.group_ready && round.rotation,
    ];
    contexts.iter().filter(|context| **context).count() == 1 && commit_in_flight(room)
}

fn accept(
    committer: &str,
    frame: &CommitWelcomeFrame,
    welcomes: Vec<MemberWelcome>,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    let transition_id = room
        .transition
        .epoch_id
        .ok_or(DaveFault::RoundStateInvalid)?;
    let candidates: Vec<PeerKey> = room.round.commit_candidates.iter().cloned().collect();
    let established = room.group_ready;
    let announce = announce_recipients(committer, room);
    if announce.is_empty() && welcomes.is_empty() {
        return Err(DaveFault::RoundStateInvalid);
    }
    let announce_payload = transition_payload(transition_id, &frame.commit)?;
    let welcomes = welcomes
        .into_iter()
        .map(|(key, welcome)| Ok((key, transition_payload(transition_id, &welcome)?)))
        .collect::<DaveResult<Vec<(PeerKey, Payload)>>>()?;
    out.push(DaveEffect::CancelCommitTimer);
    commit_pending_removals(room)?;
    room.epoch += 1;
    room.outcomes.accepted += 1;
    apply_accepted_membership(committer, &candidates, roster, room, out)?;
    apply_committer_path(committer, frame, roster, room)?;
    for key in candidates.iter().chain(welcomes.iter().map(|(key, _)| key)) {
        room.key_package_retries.remove(key);
    }
    for key in welcomes
        .iter()
        .map(|(key, _)| key.as_str())
        .chain([committer])
    {
        room.pending_keys.remove(key);
    }
    room.round = Round::default();
    room.transition.epoch_id = None;
    room.transition.committed_id = Some(transition_id);
    let recipients = commit_recipients(committer, &announce, &welcomes, roster, room);
    let voters = commit_voters(established, &announce, &recipients);
    room.transition.record_commit(CommittedBy::new(
        transition_id,
        committer.to_owned(),
        recipients,
        voters,
    ));
    lane_effects(
        &announce,
        &DaveFrame::AnnounceCommit(announce_payload),
        roster,
        room,
        out,
    );
    let welcomed: BTreeSet<PeerKey> = welcomes.iter().map(|(key, _)| key.clone()).collect();
    for (key, payload) in welcomes {
        lane_effects(&[key], &DaveFrame::Welcome(payload), roster, room, out);
    }
    transition::finish_commit_delivery(transition_id, welcomed, room, roster, out)
}

fn apply_committer_path(
    committer: &str,
    frame: &CommitWelcomeFrame,
    roster: &Roster,
    room: &mut DaveGroup,
) -> DaveResult {
    let Some(path) = &frame.path_leaf else {
        return Ok(());
    };
    let peer = roster.get(committer).ok_or(DaveFault::RoundStateInvalid)?;
    let identity = mls_identity(&peer.user_id, &peer.session_id);
    if !room.leaves.set_keys(&identity, path.keys.clone()) {
        return Err(DaveFault::LeafMirrorInvalid);
    }
    Ok(())
}

fn lane_effects(
    recipients: &[PeerKey],
    frame: &DaveFrame,
    roster: &Roster,
    room: &DaveGroup,
    out: &mut Vec<DaveEffect>,
) {
    for key in recipients
        .iter()
        .filter(|key| dave_peer(key, roster, room.protocol_version))
    {
        deliver(out, key, frame.clone());
    }
}

fn commit_recipients(
    committer: &str,
    announce: &[PeerKey],
    welcomes: &[(PeerKey, Payload)],
    roster: &Roster,
    room: &DaveGroup,
) -> BTreeSet<PeerKey> {
    announce
        .iter()
        .chain(welcomes.iter().map(|(key, _)| key))
        .filter(|key| key.as_str() != committer && dave_peer(key, roster, room.protocol_version))
        .cloned()
        .collect()
}

fn commit_voters(
    established: bool,
    announce: &[PeerKey],
    recipients: &BTreeSet<PeerKey>,
) -> BTreeSet<PeerKey> {
    if !established {
        return recipients.clone();
    }
    announce
        .iter()
        .filter(|key| recipients.contains(*key))
        .cloned()
        .collect()
}

fn announce_recipients(committer: &str, room: &DaveGroup) -> Vec<PeerKey> {
    if room.group_ready {
        room.group_members.iter().cloned().collect()
    } else {
        vec![committer.to_owned()]
    }
}

fn welcome_recipients(committer: &str, room: &DaveGroup) -> Vec<PeerKey> {
    if room.group_ready {
        room.round.joiners.keys().cloned().collect()
    } else {
        room.round
            .commit_candidates
            .iter()
            .filter(|key| key.as_str() != committer)
            .cloned()
            .collect()
    }
}

fn transition_payload(transition_id: u16, blob: &[u8]) -> DaveResult<Payload> {
    if blob.is_empty() || blob.len() > TRANSITION_BLOB_BYTES_MAX {
        return Err(DaveFault::RoundStateInvalid);
    }
    let mut payload = Vec::with_capacity(blob.len() + 2);
    payload.extend_from_slice(&transition_id.to_be_bytes());
    payload.extend_from_slice(blob);
    Ok(Payload::from(payload))
}

fn commit_pending_removals(room: &mut DaveGroup) -> DaveResult {
    for key in std::mem::take(&mut room.round.removals) {
        let identity = room
            .pending_removals
            .remove(&key)
            .ok_or(DaveFault::RoundStateInvalid)?;
        room.leaves
            .release(&identity)
            .ok_or(DaveFault::LeafMirrorInvalid)?;
        room.group_members.remove(&key);
        room.replacements.release(&key);
    }
    Ok(())
}

fn apply_accepted_membership(
    committer: &str,
    candidates: &[PeerKey],
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if room.group_ready {
        return apply_accepted_additions(roster, room, out);
    }
    let order = accepted_bootstrap_member_order(committer, candidates, room)?;
    let keys = order
        .iter()
        .map(|key| {
            room.pending_keys
                .get(key)
                .and_then(|pending| pending.leaf_keys.clone())
                .ok_or(DaveFault::RoundStateInvalid)
        })
        .collect::<DaveResult<Vec<LeafKeys>>>()?;
    room.group_ready = true;
    room.group_members = candidates.iter().cloned().collect();
    room.leaves.clear();
    for (key, leaf_keys) in order.iter().zip(keys) {
        commit_tree_member(key, leaf_keys, roster, room);
        out.push(DaveEffect::Keyed { key: key.clone() });
    }
    Ok(())
}

fn accepted_bootstrap_member_order(
    committer: &str,
    candidates: &[PeerKey],
    room: &DaveGroup,
) -> DaveResult<Vec<PeerKey>> {
    let proposal_order = &room.round.bootstrap_proposal_order;
    let mut sorted = proposal_order.clone();
    sorted.sort();
    if sorted != candidates || !proposal_order.iter().any(|key| key == committer) {
        return Err(DaveFault::RoundStateInvalid);
    }
    let mut order = Vec::with_capacity(proposal_order.len());
    order.push(committer.to_owned());
    order.extend(
        proposal_order
            .iter()
            .filter(|key| key.as_str() != committer)
            .cloned(),
    );
    Ok(order)
}

fn apply_accepted_additions(
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    for (key, joiner) in &room.round.joiners {
        if !dave_peer(key, roster, room.protocol_version) {
            return Err(DaveFault::RoundStateInvalid);
        }
        room.leaves.add(&joiner.identity);
        room.leaves
            .set_keys(&joiner.identity, joiner.leaf_keys.clone());
        room.group_members.insert(key.clone());
        out.push(DaveEffect::Keyed { key: key.clone() });
    }
    Ok(())
}

fn commit_tree_member(key: &str, leaf_keys: LeafKeys, roster: &Roster, room: &mut DaveGroup) {
    if let Some(peer) = roster.get(key) {
        let identity = mls_identity(&peer.user_id, &peer.session_id);
        room.leaves.add(&identity);
        room.leaves.set_keys(&identity, leaf_keys);
    }
}
