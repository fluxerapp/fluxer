// SPDX-License-Identifier: AGPL-3.0-or-later

use super::peers::{self, Roster, dave_peer};
use super::{
    BOOTSTRAP_CANDIDATE_CAP, DaveEffect, DaveGroup, DaveResult, PeerKey, commit, key_package,
    removal, transition,
};

pub fn add_peer(
    key: &str,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if !dave_peer(key, roster, room.protocol_version) {
        return Ok(());
    }
    let group_was_ready = room.group_ready;
    let was_exhausted = transition::commit_timeout_exhausted(room);
    room.active_count += 1;
    room.round.timeout_failures = 0;
    if was_exhausted && commit::commit_in_flight(room) {
        transition::reset_after_peer_change_during_commit(room, roster, out)?;
    } else {
        drive_membership(room, roster, out)?;
    }
    if group_was_ready {
        key_package::prompt(key, roster, room, out)?;
    }
    Ok(())
}

pub fn drive(
    key: &str,
    roster: &Roster,
    room: &mut DaveGroup,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if !dave_peer(key, roster, room.protocol_version) {
        return Ok(());
    }
    key_package::prompt(key, roster, room, out)?;
    drive_membership(room, roster, out)
}

pub fn drive_membership(
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if !can_drive_membership(room) {
        return Ok(());
    }
    let keys = peers::dave_peers(roster, room.protocol_version);
    let Some(creator) = keys.first().cloned() else {
        return Ok(());
    };
    room.round.bootstrap_by = Some(creator);
    key_package::prepare_joiners(&keys, roster, room, out);
    key_package::deliver_next_pending_key(room, roster, out)
}

fn can_drive_membership(room: &DaveGroup) -> bool {
    !transition::commit_timeout_exhausted(room)
        && room.sender.is_some()
        && room.transition.pending.is_none()
        && room.active_count >= 2
        && !room.group_ready
        && room.round.bootstrap_by.is_none()
}

pub fn complete_unjoined_selection(
    keys: &[PeerKey],
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    removal::drive_pending(room, roster, out)?;
    key_package::deliver_next_pending_key(room, roster, out)?;
    if commit::idle(room) {
        let current = peers::current_unjoined(
            keys,
            roster,
            &room.group_members,
            &room.pending_keys,
            &room.round.joiners,
        );
        key_package::prepare_joiners(&current, roster, room, out);
    }
    commit::rotation_effects_if_idle(room, out);
    Ok(())
}

pub fn prompt_key_packages(
    room: &mut DaveGroup,
    roster: &Roster,
    out: &mut Vec<DaveEffect>,
) -> DaveResult {
    if !room.group_ready {
        return Ok(());
    }
    let Some(limit) = peers::unjoined_limit(
        &room.group_members,
        &room.pending_keys,
        &room.round.joiners,
        room.active_count,
        BOOTSTRAP_CANDIDATE_CAP,
    ) else {
        return Ok(());
    };
    let keys = peers::select_unjoined(
        roster,
        &room.group_members,
        &room.pending_keys,
        &room.round.joiners,
        limit,
    );
    complete_unjoined_selection(&keys, room, roster, out)
}
