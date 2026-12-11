// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type UserId}
import fluxer_gateway/core/session.{type SessionId, type SessionRef}
import fluxer_gateway/guild/push/engagement.{type Change}
import fluxer_gateway/guild/push/planner
import fluxer_gateway/guild/push/state.{type GuildPush, GuildPush}
import gleam/list

pub type EngagementChange {
  EngagementChange(user: UserId, engaged: Bool)
}

pub fn on_change(
  push: GuildPush,
  changes: List(EngagementChange),
) -> GuildPush {
  list.fold(changes, push, fn(acc, change) {
    record(
      acc,
      engagement.Active(id.user_id_to_int(change.user), change.engaged),
    )
  })
}

pub fn set_session_hold(
  push: GuildPush,
  session: SessionId,
  hold: Bool,
) -> GuildPush {
  record(push, engagement.Hold(session, hold))
}

pub fn session_joined(
  push: GuildPush,
  ref: SessionRef,
  revision revision: Int,
  sessions sessions: Int,
) -> GuildPush {
  record_session(push, engagement.Joined(ref), revision, sessions)
}

pub fn session_rebound(
  push: GuildPush,
  ref: SessionRef,
  revision revision: Int,
  sessions sessions: Int,
) -> GuildPush {
  record_session(push, engagement.Rebound(ref), revision, sessions)
}

pub fn session_left(
  push: GuildPush,
  key: String,
  revision revision: Int,
  sessions sessions: Int,
) -> GuildPush {
  record_session(push, engagement.Left(key), revision, sessions)
}

fn record_session(
  push: GuildPush,
  change: Change,
  revision: Int,
  sessions: Int,
) -> GuildPush {
  let push = record(push, change)
  GuildPush(
    ..push,
    engagement: engagement.settle(push.engagement, revision, sessions),
  )
}

fn record(push: GuildPush, change: Change) -> GuildPush {
  planner.tell(push.planner, planner.Changed(change))
  GuildPush(..push, engagement: engagement.apply(push.engagement, change))
}
