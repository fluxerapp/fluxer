// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/guild/handoff/wire_v1.{type EventV1, type SessionV1}
import fluxer_gateway/guild/handoff/wire_v2.{type GuildBulkV2}
import fluxer_gateway/guild/handoff/wire_v3.{type GuildDeltaV3}
import gleam/option.{type Option}

pub const version = 4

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
