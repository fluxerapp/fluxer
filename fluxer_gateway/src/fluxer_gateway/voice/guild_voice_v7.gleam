// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type ChannelId, type GuildId, type UserId}
import fluxer_gateway/core/voice_key.{type ConnectionId, type VoiceKey}
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/geo.{type Geo}
import fluxer_gateway/voice/guild_state.{
  type Recent, type Replaces, type VoiceOverride,
}
import fluxer_gateway/voice/guild_voice_v10.{type FetchV10, type PendingV10}
import fluxer_gateway/voice/store.{type Store}
import fluxer_gateway/voice/virtual_access.{type VirtualAccess}
import gleam/dict.{type Dict}
import gleam/set.{type Set}

pub const voice_arity = 3

pub const state_arity = 14

pub type GuildVoiceV7(registered, predecessor) {
  GuildVoice(state: StateV7, registered: registered, predecessor: predecessor)
}

pub type StateV7 {
  State(
    guild: GuildId,
    states: Store(Entry),
    geo: Dict(ConnectionId, Geo),
    nonces: Dict(ConnectionId, String),
    source_left: Set(ConnectionId),
    pending: Store(PendingV10),
    recent: Store(Recent),
    room_keys: Dict(ChannelId, String),
    access: VirtualAccess,
    overrides: Dict(UserId, VoiceOverride),
    ticking: Bool,
    p2p_suspects: Set(VoiceKey),
    fetches: Dict(String, FetchV10),
    replaces: Replaces,
  )
}
