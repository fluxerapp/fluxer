// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/id.{type ChannelId, type GuildId, type UserId}
import fluxer_gateway/core/member.{type Member}
import fluxer_gateway/core/session.{type SessionRef}
import fluxer_gateway/core/voice_key.{type ConnectionId, type VoiceKey}
import fluxer_gateway/voice/client_update.{type ViewerKeys}
import fluxer_gateway/voice/entry.{type Entry, type Flags}
import fluxer_gateway/voice/geo.{type Geo}
import fluxer_gateway/voice/guild_state.{
  type ChannelTarget, type Recent, type VoiceOverride,
}
import fluxer_gateway/voice/guild_voice_v10.{type PendingV10}
import fluxer_gateway/voice/p2p.{type Decision}
import fluxer_gateway/voice/store.{type Store}
import fluxer_gateway/voice/token.{
  type Outcome, type Permissions as VoicePermissions,
}
import fluxer_gateway/voice/virtual_access.{type VirtualAccess}
import gleam/dict.{type Dict}
import gleam/option.{type Option}
import gleam/set.{type Set}

pub const voice_arity = 3

pub const state_arity = 11

pub const fetch_arity = 3

pub const update_arity = 10

pub const job_arity = 8

pub const request_arity = 10

pub type GuildVoiceV3(registered, predecessor) {
  GuildVoice(state: StateV3, registered: registered, predecessor: predecessor)
}

pub type StateV3 {
  State(
    guild: GuildId,
    states: Store(Entry),
    geo: Dict(ConnectionId, Geo),
    pending: Store(PendingV10),
    recent: Store(Recent),
    room_keys: Dict(ChannelId, String),
    access: VirtualAccess,
    overrides: Dict(UserId, VoiceOverride),
    ticking: Bool,
    p2p_suspects: Set(VoiceKey),
    fetches: Dict(String, FetchV3),
  )
}

pub type FetchV3 {
  Fetch(job: JobV3, request: RequestV3, started_at: Int)
}

pub type UpdateV3 {
  Update(
    session: SessionRef,
    channel: ChannelTarget,
    connection_id: Option(ConnectionId),
    flags: Flags,
    viewer_keys: ViewerKeys,
    geo: Geo,
    e2ee_capable: Bool,
    bot: Bool,
    p2p: Option(Bool),
    country_code: Option(String),
  )
}

pub type JobV3 {
  JoinJob(
    update: UpdateV3,
    channel: ChannelId,
    member: Member,
    keys: List(String),
    perms: VoicePermissions,
    nonce: String,
    decision: Decision,
    e2ee: Bool,
  )
  MoveJob(
    update: UpdateV3,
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
  )
}

pub type RequestV3 {
  Request(
    guild: Option(GuildId),
    channel: ChannelId,
    user: UserId,
    connection_id: Option(ConnectionId),
    geo: Geo,
    permissions: Option(VoicePermissions),
    nonce: Option(String),
    region: Option(String),
    decision: Decision,
    country_code: Option(String),
  )
}

pub type VoiceMessageV3 {
  ClientUpdate(UpdateV3)
  TokenReady(job: JobV3, result: Result(Outcome, GatewayError))
}

pub type VoiceRequestV3 {
  VoiceRequest(VoiceMessageV3)
}
