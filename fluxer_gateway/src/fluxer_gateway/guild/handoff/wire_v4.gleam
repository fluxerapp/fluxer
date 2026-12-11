// SPDX-License-Identifier: AGPL-3.0-or-later

import bouncer_proto/message.{type MoveId}
import fluxer_gateway/core/session.{type SessionInbox}
import gleam/erlang/process.{type Subject}
import gleam/option.{type Option}

pub type SessionV1 {
  SessionV1(session_id: String, user_id: Int, inbox: Subject(SessionInbox))
}

pub type EventV1 {
  EventV1(name: String, payload: BitArray)
}

pub type InboxV1 {
  InboxV1(message: BitArray)
}

pub type GuildBulkV2 {
  GuildBulkV2(
    guild_id: Int,
    event_index: Int,
    guild: BitArray,
    roles: BitArray,
    channels: BitArray,
    emojis: BitArray,
    stickers: BitArray,
    member_count: Int,
    members: BitArray,
  )
}

pub type GuildDeltaV3 {
  GuildDeltaV3(
    move: MoveId,
    round: Int,
    changed: GuildBulkV2,
    removed: List(Int),
  )
}

pub type GuildTailV4 {
  GuildTailV4(
    guild_id: Int,
    event_index: Int,
    loaded: Option(GuildBulkV2),
    staged: Option(GuildDeltaV3),
    sessions: List(SessionV1),
    threads: BitArray,
    voice: BitArray,
    delta: List(EventV1),
    table: BitArray,
    stage: BitArray,
  )
}

pub type GuildPrecopyV4 {
  GuildPrecopyV4(bulk: GuildBulkV2, stage: BitArray)
}

pub type GuildDeltaV4 {
  GuildDeltaV4(delta: GuildDeltaV3, stage: BitArray)
}
