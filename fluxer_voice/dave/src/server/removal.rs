// SPDX-License-Identifier: AGPL-3.0-or-later

use super::commit;
use super::peers::{PeerView, Roster, dave_peer};
use super::replica::SignKind;
use super::state::mls_identity;
use super::{
    DaveClose, DaveEffect, DaveFault, DaveGroup, DaveResult, INITIAL_TRANSITION_ID,
    INVALID_COMMIT_REPORT_LIMIT, Payload, PeerKey, TRANSITION_ID_MAX, membership, replacement,
    transition,
};

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Departure {
    Left,
    Replaced,
}

pub fn remove_peer(
    key: &str,
    leaver: &PeerView,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    depart(key, leaver, Departure::Left, roster, room, out)
}

pub fn replace_peer(
    key: &str,
    replaced: &PeerView,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    depart(key, replaced, Departure::Replaced, roster, room, out)
}

fn depart(
    key: &str,
    leaver: &PeerView,
    departure: Departure,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if roster.contains_key(key) {
        return Err(DaveFault::RoundStateInvalid);
    }
    room.transition.prepared.remove(key);
    room.replacements.release(key);
    if leaver.roster_pending || leaver.dave_protocol_version != room.protocol_version {
        return Ok(());
    }
    room.active_count = room
        .active_count
        .checked_sub(1)
        .ok_or(DaveFault::RoundStateInvalid)?;
    let was_ready = room.group_ready;
    let identity = mls_identity(&leaver.user_id, &leaver.session_id);
    clear_peer_transient_state(key, room);
    if commit::commit_in_flight(room) && (!was_ready || roster.len() < 2) {
        return transition::reset_after_peer_change_during_commit(room, roster, out);
    }
    queue_member_removal(key, &identity, room)?;
    let deferred = departure == Departure::Replaced && removal_awaits_round(key, room);
    if commit::commit_in_flight(room) {
        commit::member_left_during_commit(key, roster, room, out)?;
        if deferred && removal_awaits_round(key, room) {
            replacement::defer(key, room, out);
        }
        return Ok(());
    }
    if deferred {
        replacement::defer(key, room, out);
    } else {
        maybe_reset_sole_member(was_ready, roster, room, out);
    }
    on_peer_left(key, roster, room, out)?;
    membership::drive_membership(room, roster, out)?;
    drive_pending(room, roster, out)
}

fn removal_awaits_round(key: &str, room: &DaveGroup) -> bool {
    room.group_ready
        && room.pending_removals.contains_key(key)
        && !room.round.removals.contains(key)
}

fn clear_peer_transient_state(key: &str, room: &mut DaveGroup) {
    room.pending_keys.remove(key);
    room.key_package_retries.remove(key);
    room.invalid_commit_reports.remove(key);
    room.transition.forget_reports(key);
    room.round.bootstrap_proposals.remove(key);
    room.round.timeout_failures = 0;
}

fn queue_member_removal(key: &str, identity: &str, room: &mut DaveGroup) -> DaveResult {
    if room.pending_removals.contains_key(key) {
        return Ok(());
    }
    if room.group_ready && room.group_members.contains(key) {
        if !room.leaves.contains(identity) {
            return Err(DaveFault::LeafMirrorInvalid);
        }
        room.pending_removals
            .insert(key.to_owned(), identity.to_owned());
        room.group_members.remove(key);
        room.pending_keys.remove(key);
    } else {
        room.leaves.forget(identity);
        room.group_members.remove(key);
    }
    Ok(())
}

fn maybe_reset_sole_member(
    was_ready: bool,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) {
    if was_ready && roster.len() == 1 {
        transition::cancel_round_timers(room, out);
        transition::reset_unestablished_group(room);
    }
}

fn on_peer_left(
    key: &str,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if !room.group_ready && room.round.bootstrap_by.as_deref() == Some(key) {
        room.round.bootstrap_by = None;
        membership::drive_membership(room, roster, out)?;
    }
    if room.transition.pending.is_none() {
        return Ok(());
    }
    transition::remove_pending_key(key, room);
    transition::finish_if_ready(room, roster, out)
}

pub fn drive_pending(
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if !pending_removal_allowed(room) {
        return Ok(());
    }
    commit::start_round(room, roster, out)
}

pub fn pending_removal_allowed(room: &DaveGroup) -> bool {
    room.group_ready && commit::idle(room) && !room.pending_removals.is_empty()
}

pub fn removal_proposal(identity: &str, room: &DaveGroup) -> DaveResult<Payload> {
    let leaf = room
        .leaves
        .leaf(identity)
        .ok_or(DaveFault::RemoveProposalFailed)?;
    room.signed(SignKind::Remove, |sender| {
        sender.remove_proposal(room.group_id, room.epoch, leaf)
    })?
    .ok_or(DaveFault::RemoveProposalFailed)
}

#[derive(Clone, Debug, Eq, PartialEq)]
enum Verdict {
    Reporter,
    Readmit,
    Committer(PeerKey),
}

pub fn invalid_commit_welcome(
    key: &str,
    transition_id: u16,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if !reportable(key, transition_id, roster, room) {
        return Ok(());
    }
    match verdict(key, transition_id, room) {
        Verdict::Committer(committer) => {
            blame_committer(&committer, transition_id, roster, room, out)?;
            readmit(key, Charge::None, roster, room, out)
        }
        Verdict::Readmit => readmit(key, Charge::None, roster, room, out),
        Verdict::Reporter if invalid_commit_report_allowed(key, transition_id, roster, room) => {
            readmit(key, Charge::Reporter(transition_id), roster, room, out)
        }
        Verdict::Reporter => {
            room.outcomes.invalid += 1;
            out.push(DaveEffect::Close {
                to: key.to_owned(),
                close: DaveClose::InvalidCommitLimit,
            });
            Ok(())
        }
    }
}

fn verdict(key: &str, transition_id: u16, room: &mut DaveGroup) -> Verdict {
    let Some(committed_by) = room.transition.committed_by_mut(transition_id) else {
        return Verdict::Reporter;
    };
    if !committed_by.recipients.contains(key) || committed_by.ready.contains(key) {
        return Verdict::Reporter;
    }
    if committed_by.blamed {
        return Verdict::Readmit;
    }
    committed_by.reporters.insert(key.to_owned());
    if !committed_by.voters.contains(key) || !committed_by.reporters_outvote_the_committer() {
        return Verdict::Reporter;
    }
    committed_by.blamed = true;
    Verdict::Committer(committed_by.committer.clone())
}

fn blame_committer(
    committer: &str,
    transition_id: u16,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    refund_reporters(transition_id, room);
    if !dave_peer(committer, roster, room.protocol_version) {
        return Ok(());
    }
    if invalid_commit_report_count(committer, room) < INVALID_COMMIT_REPORT_LIMIT {
        return readmit(committer, Charge::Committer, roster, room, out);
    }
    room.outcomes.invalid += 1;
    out.push(DaveEffect::Close {
        to: committer.to_owned(),
        close: DaveClose::InvalidCommitLimit,
    });
    Ok(())
}

fn refund_reporters(transition_id: u16, room: &mut DaveGroup) {
    let Some(committed_by) = room.transition.committed_by_mut(transition_id) else {
        return;
    };
    for key in std::mem::take(&mut committed_by.charged) {
        match room.invalid_commit_reports.get(&key).copied() {
            Some(reports) if reports > 1 => {
                room.invalid_commit_reports.insert(key, reports - 1);
            }
            _ => {
                room.invalid_commit_reports.remove(&key);
            }
        }
    }
}

fn invalid_commit_report_allowed(
    key: &str,
    transition_id: u16,
    roster: &Roster,
    room: &DaveGroup,
) -> bool {
    reportable(key, transition_id, roster, room)
        && invalid_commit_report_count(key, room) < INVALID_COMMIT_REPORT_LIMIT
}

fn reportable(key: &str, transition_id: u16, roster: &Roster, room: &DaveGroup) -> bool {
    dave_peer(key, roster, room.protocol_version)
        && reported_transition_committed(transition_id, room)
}

fn reported_transition_committed(transition_id: u16, room: &DaveGroup) -> bool {
    room.transition
        .committed_id
        .is_some_and(|committed| transition_not_after(transition_id, committed))
}

fn transition_not_after(transition_id: u16, committed: u16) -> bool {
    if transition_id == INITIAL_TRANSITION_ID {
        return true;
    }
    if committed == INITIAL_TRANSITION_ID {
        return false;
    }
    let span = u32::from(TRANSITION_ID_MAX);
    let back = (u32::from(committed) + span - u32::from(transition_id)) % span;
    back < span / 2
}

fn invalid_commit_report_count(key: &str, room: &DaveGroup) -> u32 {
    room.invalid_commit_reports.get(key).copied().unwrap_or(0)
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
enum Charge {
    None,
    Reporter(u16),
    Committer,
}

fn readmit(
    key: &str,
    charge: Charge,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if room.pending_removals.contains_key(key) {
        return Ok(());
    }
    let peer = roster.get(key).ok_or(DaveFault::RoundStateInvalid)?;
    let identity = mls_identity(&peer.user_id, &peer.session_id);
    if !room.leaves.contains(&identity) {
        return Ok(());
    }
    if charge != Charge::None {
        room.outcomes.invalid += 1;
        let reports = invalid_commit_report_count(key, room) + 1;
        room.invalid_commit_reports.insert(key.to_owned(), reports);
    }
    if let Charge::Reporter(transition_id) = charge
        && let Some(committed_by) = room.transition.committed_by_mut(transition_id)
        && committed_by.reporters.contains(key)
    {
        committed_by.charged.insert(key.to_owned());
    }
    room.pending_removals.insert(key.to_owned(), identity);
    room.group_members.remove(key);
    room.pending_keys.remove(key);
    on_peer_left(key, roster, room, out)?;
    drive_pending(room, roster, out)
}
