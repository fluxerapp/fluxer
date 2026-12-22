// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/session.{type SessionRef}
import fluxer_gateway/member_list/sessions.{type SessionTable}

pub type Dispatch {
  Dispatch(
    subscribers: List(Int),
    sessions: SessionTable,
    event: String,
    payload: RawJson,
  )
}

pub type Timer {
  KeepTimer
  ArmTimer
  CancelTimer
}

pub const event_name = "GUILD_MEMBER_LIST_UPDATE"

pub fn to(dispatch: Dispatch) -> List(SessionRef) {
  sessions.refs(dispatch.sessions, dispatch.subscribers)
}

@internal
pub fn later(first: Timer, next: Timer) -> Timer {
  case next {
    KeepTimer -> first
    ArmTimer | CancelTimer -> next
  }
}
