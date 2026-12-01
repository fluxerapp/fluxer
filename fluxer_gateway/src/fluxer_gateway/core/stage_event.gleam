// SPDX-License-Identifier: AGPL-3.0-or-later

import gleam/string

pub const instance_create = "STAGE_INSTANCE_CREATE"

pub const instance_update = "STAGE_INSTANCE_UPDATE"

pub const instance_delete = "STAGE_INSTANCE_DELETE"

pub const counts_update = "STAGE_COUNTS_UPDATE"

pub const audience_list_update = "STAGE_AUDIENCE_LIST_UPDATE"

pub const join_queued = "VOICE_JOIN_QUEUED"

pub const voice_states_sync = "STAGE_VOICE_STATES_SYNC"

pub fn is_stage(event: String) -> Bool {
  string.starts_with(event, "STAGE_") || event == join_queued
}

pub fn is_instance(event: String) -> Bool {
  event == instance_create
  || event == instance_update
  || event == instance_delete
}

pub fn is_stage_message(kind: Int) -> Bool {
  kind >= 27 && kind <= 31
}
