// SPDX-License-Identifier: AGPL-3.0-or-later

use std::collections::BTreeSet;

use super::peers::dave_peer;
use super::state::{PendingTransition, Round};
use super::{
    COMMIT_TIMEOUT_FAILURE_LIMIT, DaveEffect, DaveFault, DaveFrame, DaveGroup, DaveResult,
    INITIAL_TRANSITION_ID, PeerKey, Roster, TRANSITION_ID_MAX, TRANSITION_READY_TIMEOUT, commit,
    deliver, key_package, membership, removal,
};

pub fn ensure(room: &mut DaveGroup) -> u16 {
    if let Some(id) = room.transition.epoch_id {
        return id;
    }
    let id = if !room.group_ready && room.epoch == 0 {
        INITIAL_TRANSITION_ID
    } else {
        allocate_id(room)
    };
    room.transition.epoch_id = Some(id);
    room.transition.prepared.clear();
    id
}

fn allocate_id(room: &mut DaveGroup) -> u16 {
    let id = match room.transition.next_id {
        TRANSITION_ID_MAX => 1,
        current => current + 1,
    };
    room.transition.next_id = id;
    id
}

pub fn commit_timeout_exhausted(room: &DaveGroup) -> bool {
    room.round.timeout_failures >= COMMIT_TIMEOUT_FAILURE_LIMIT
}

pub fn cancel_pending(room: &mut DaveGroup) -> bool {
    room.transition.pending.take().is_some()
}

pub fn reset_unestablished_group(room: &mut DaveGroup) {
    room.outcomes.resets += 1;
    room.epoch = 0;
    room.leaves.clear();
    room.group_ready = false;
    room.group_members.clear();
    room.pending_keys.clear();
    room.key_package_retries.clear();
    room.pending_removals.clear();
    room.replacements.clear();
    room.round = Round {
        timeout_failures: room.round.timeout_failures,
        ..Round::default()
    };
    room.transition.pending = None;
    room.transition.committed_id = None;
    room.transition.committed_by.clear();
    room.transition.epoch_id = Some(allocate_id(room));
    room.transition.prepared.clear();
}

pub fn cancel_round_timers(room: &mut DaveGroup, out: &mut Vec<DaveEffect>) {
    let transition_cancelled = cancel_pending(room);
    out.push(DaveEffect::CancelCommitTimer);
    out.push(DaveEffect::CancelRotationTimer);
    if transition_cancelled {
        out.push(DaveEffect::CancelTransitionTimer);
    }
}

pub fn reset_after_peer_change_during_commit(
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    cancel_round_timers(room, out);
    reset_unestablished_group(room);
    membership::drive_membership(room, roster, out)
}

pub fn advance(room: &mut DaveGroup, roster: &Roster, out: &mut Vec<DaveEffect>) -> DaveResult {
    removal::drive_pending(room, roster, out)?;
    key_package::deliver_next_pending_key(room, roster, out)?;
    membership::prompt_key_packages(room, roster, out)?;
    commit::rotation_effects_if_idle(room, out);
    Ok(())
}

pub fn finish_commit_delivery(
    transition_id: u16,
    joiners: BTreeSet<PeerKey>,
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if transition_id == INITIAL_TRANSITION_ID {
        advance(room, roster, out)
    } else {
        start(transition_id, joiners, room, roster, out)
    }
}

fn start(
    transition_id: u16,
    joiners: BTreeSet<PeerKey>,
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if transition_id == INITIAL_TRANSITION_ID || room.transition.pending.is_some() {
        return Err(DaveFault::RoundStateInvalid);
    }
    let required = room.group_members.clone();
    let joiners: BTreeSet<PeerKey> = joiners.intersection(&required).cloned().collect();
    room.transition.pending = Some(PendingTransition {
        id: transition_id,
        outstanding: required.clone(),
        required,
        joiners,
    });
    if room.group_members.is_empty() {
        return finish(room, roster, out);
    }
    out.push(DaveEffect::ArmTransitionTimer {
        transition_id,
        after: TRANSITION_READY_TIMEOUT,
    });
    Ok(())
}

fn finish(room: &mut DaveGroup, roster: &Roster, out: &mut Vec<DaveEffect>) -> DaveResult {
    let Some(pending) = room.transition.pending.take() else {
        return Ok(());
    };
    out.push(DaveEffect::CancelTransitionTimer);
    let execute = DaveFrame::ExecuteTransition {
        transition_id: pending.id,
    };
    for key in &pending.required {
        deliver(out, key, execute.clone());
    }
    advance(room, roster, out)
}

pub fn finish_if_ready(
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    let Some(pending) = &mut room.transition.pending else {
        return Ok(());
    };
    assert!(pending.outstanding.is_subset(&pending.required));
    assert!(pending.joiners.is_subset(&pending.required));
    let incumbent_outstanding = pending
        .outstanding
        .iter()
        .any(|key| !pending.joiners.contains(key));
    if incumbent_outstanding {
        return Ok(());
    }
    let released: Vec<PeerKey> = pending
        .required
        .iter()
        .filter(|key| !pending.outstanding.contains(*key))
        .cloned()
        .collect();
    let execute = DaveFrame::ExecuteTransition {
        transition_id: pending.id,
    };
    for key in &released {
        pending.required.remove(key);
        pending.joiners.remove(key);
    }
    let done = pending.required.is_empty();
    for key in &released {
        deliver(out, key, execute.clone());
    }
    if done {
        room.transition.pending = None;
        out.push(DaveEffect::CancelTransitionTimer);
        return advance(room, roster, out);
    }
    Ok(())
}

pub fn remove_pending_key(key: &str, room: &mut DaveGroup) {
    if let Some(pending) = &mut room.transition.pending
        && pending.required.remove(key)
    {
        pending.outstanding.remove(key);
        pending.joiners.remove(key);
    }
}

pub fn expire(
    transition_id: u16,
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    match &room.transition.pending {
        Some(pending) if pending.id == transition_id => finish(room, roster, out),
        _ => Ok(()),
    }
}

pub fn expire_commit(
    transition_id: u16,
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if room.transition.epoch_id != Some(transition_id) || !commit::commit_in_flight(room) {
        return Ok(());
    }
    let failures = room.round.timeout_failures + 1;
    if failures > COMMIT_TIMEOUT_FAILURE_LIMIT {
        return Err(DaveFault::RoundStateInvalid);
    }
    room.outcomes.timeouts += 1;
    if failures < COMMIT_TIMEOUT_FAILURE_LIMIT {
        reset_after_peer_change_during_commit(room, roster, out)?;
    }
    room.round.timeout_failures = failures;
    Ok(())
}

pub fn transition_ready(
    key: &str,
    transition_id: u16,
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if !dave_peer(key, roster, room.protocol_version) {
        return Ok(());
    }
    if let Some(committed_by) = room.transition.committed_by_mut(transition_id)
        && committed_by.recipients.contains(key)
    {
        committed_by.ready.insert(key.to_owned());
    }
    let acknowledged = match &mut room.transition.pending {
        Some(pending) if pending.id == transition_id => pending.outstanding.remove(key),
        _ => false,
    };
    if acknowledged {
        finish_if_ready(room, roster, out)
    } else {
        Ok(())
    }
}
