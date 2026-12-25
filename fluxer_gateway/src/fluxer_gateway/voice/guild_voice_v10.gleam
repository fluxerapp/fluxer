// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/id.{type ChannelId, type GuildId, type UserId}
import fluxer_gateway/core/member.{type Member}
import fluxer_gateway/core/voice_key.{type ConnectionId, type VoiceKey}
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/geo.{type Geo}
import fluxer_gateway/voice/guild_state.{
  type Recent, type Replaces, type Restore, type Update, type VoiceOverride,
}
import fluxer_gateway/voice/p2p.{type Decision}
import fluxer_gateway/voice/store.{type Store}
import fluxer_gateway/voice/token.{
  type Outcome, type Permissions as VoicePermissions, type Request,
}
import fluxer_gateway/voice/virtual_access.{type VirtualAccess}
import gleam/dict.{type Dict}
import gleam/option.{type Option}
import gleam/set.{type Set}

pub const voice_arity = 3

pub const state_arity = 15

pub const reissue_arity = 9

pub type GuildVoiceV10(registered, predecessor) {
  GuildVoice(state: StateV10, registered: registered, predecessor: predecessor)
}

pub type StateV10 {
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
    orphans: Dict(ConnectionId, Int),
  )
}

pub type PendingV10 {
  Pending(
    user: UserId,
    channel: ChannelId,
    session_id: Option(String),
    entry: Entry,
    geo: Geo,
    nonce: Option(String),
    created_at: Int,
    expires_at: Int,
    moved: Bool,
  )
}

pub type FetchV10 {
  Fetch(job: JobV10, request: Request, started_at: Int)
}

pub type JobV10 {
  JoinJob(
    update: Update,
    channel: ChannelId,
    member: Member,
    keys: List(String),
    perms: VoicePermissions,
    nonce: String,
    decision: Decision,
    e2ee: Bool,
  )
  MoveJob(
    update: Update,
    channel: ChannelId,
    member: Member,
    old: Entry,
    perms: VoicePermissions,
    nonce: String,
    decision: Decision,
    e2ee: Bool,
  )
  ReissueJob(
    user: UserId,
    channel: ChannelId,
    session_id: Option(String),
    base: Entry,
    geo: Geo,
    nonce: String,
    moved: Bool,
    suppress: Option(Bool),
    restore: Option(Restore),
  )
}

pub type VoiceMessageV10 {
  TokenReady(job: JobV10, result: Result(Outcome, GatewayError))
}

pub type VoiceRequestV10 {
  VoiceRequest(VoiceMessageV10)
}
