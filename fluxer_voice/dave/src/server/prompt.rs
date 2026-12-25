// SPDX-License-Identifier: AGPL-3.0-or-later

use super::peers::{Roster, dave_peer};
use super::{COMMIT_TIMEOUT_FAILURE_LIMIT, DaveGroup};

pub fn key_package_allowed(key: &str, roster: &Roster, room: &DaveGroup) -> bool {
    room.round.timeout_failures < COMMIT_TIMEOUT_FAILURE_LIMIT
        && dave_peer(key, roster, room.protocol_version)
        && !room.group_members.contains(key)
        && !room.pending_keys.contains_key(key)
        && state_allowed(key, room)
}

fn state_allowed(key: &str, room: &DaveGroup) -> bool {
    if room.group_ready {
        established_state_allowed(key, room)
    } else {
        bootstrap_state_allowed(key, room)
    }
}

fn no_round_work(room: &DaveGroup) -> bool {
    room.transition.pending.is_none() && room.round.removals.is_empty() && !room.round.rotation
}

fn established_state_allowed(key: &str, room: &DaveGroup) -> bool {
    no_round_work(room)
        && room.round.commit_candidates.is_empty()
        && !room.round.joiners.contains_key(key)
}

fn bootstrap_state_allowed(key: &str, room: &DaveGroup) -> bool {
    room.round.bootstrap_by.is_some()
        && room.transition.epoch_id.is_some()
        && no_round_work(room)
        && room.round.joiners.is_empty()
        && !room.round.commit_candidates.contains(key)
}
