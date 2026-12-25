// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/channel.{type Channel}
import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/id.{type ChannelId, type GuildId, type UserId}
import fluxer_gateway/core/permissions as permission
import fluxer_gateway/core/voice_key
import fluxer_gateway/core/voice_state
import fluxer_gateway/voice/engine
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/guild_state.{type Ctx, type State}
import fluxer_gateway/voice/permission_sync
import fluxer_gateway/voice/store
import fluxer_gateway/voice/token
import fluxer_gateway/voice/virtual_access
import gleam/bool
import gleam/int
import gleam/list
import gleam/option.{None, Some}
import gleam/result
import gleam/set

const camera_user_limit = 25

pub fn check(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel_id: ChannelId,
  channel: Channel,
  is_update: Bool,
) -> Result(Nil, GatewayError) {
  use Nil <- result.try(admit(ctx, state, user, channel_id))
  capacity(ctx, state, user, channel_id, channel, is_update)
}

pub fn admit(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel: ChannelId,
) -> Result(Nil, GatewayError) {
  use <- bool.guard(
    guild_state.is_timed_out(ctx, user),
    Error(error.VoiceMemberTimedOut),
  )
  use <- bool.guard(
    !has_view_and_connect(ctx, state, user, channel),
    Error(error.VoicePermissionDenied),
  )
  Ok(Nil)
}

pub fn push_member_voice(
  ctx: Ctx,
  guild: GuildId,
  channel: ChannelId,
  value: Entry,
  mute: Bool,
  deaf: Bool,
  perms: token.Permissions,
) -> Nil {
  case guild_state.is_stage(ctx, channel) {
    True ->
      permission_sync.enqueue_stage(
        guild,
        channel,
        entry.user(value),
        permission_sync.StageTarget(
          connection: entry.connection_id(value),
          room: None,
          region_id: entry.region_id(value),
          server_id: entry.server_id(value),
        ),
        mute,
        deaf,
        perms,
        permission_sync.Speaker,
      )
    False ->
      permission_sync.enqueue_participant(
        guild,
        channel,
        entry.user(value),
        mute,
        deaf,
        perms,
      )
  }
}

pub fn has_view_and_connect(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel: ChannelId,
) -> Bool {
  virtual_access.has_voice_access(state.access, user, channel)
  || virtual_access.is_move_pending(state.access, user, channel)
  || guild_state.can_view_and_connect(ctx, user, channel)
}

pub fn readmit(
  ctx: Ctx,
  state: State,
  value: Entry,
  channel: ChannelId,
) -> Result(Nil, GatewayError) {
  let user = entry.user(value)
  use Nil <- result.try(
    case
      guild_state.v2_rules(value),
      has_view_and_connect(ctx, state, user, channel)
    {
      True, _ -> admit(ctx, state, user, channel)
      False, True -> Ok(Nil)
      False, False -> Error(error.VoicePermissionDenied)
    },
  )
  case guild_state.age_refused(ctx, value, channel) {
    True -> Error(error.VoiceAgeRestricted)
    False -> Ok(Nil)
  }
}

pub fn rejoin_allowed(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel: ChannelId,
  had_access: Bool,
) -> Bool {
  option.is_some(ctx.member(user))
  && !guild_state.is_timed_out(ctx, user)
  && {
    had_access
    || virtual_access.has_voice_access(state.access, user, channel)
    || guild_state.can_view_and_connect(ctx, user, channel)
  }
}

type Stats {
  Stats(users: set.Set(UserId), camera: Bool, own_connections: Int)
}

fn stats(ctx: Ctx, state: State, user: UserId, channel: ChannelId) -> Stats {
  let active =
    guild_state.channel_entries(state, channel)
    |> list.fold(Stats(set.new(), False, 0), fn(acc, value) {
      let other = entry.user(value)
      Stats(
        users: set.insert(acc.users, other),
        camera: acc.camera || entry.has(value, voice_state.SelfVideo),
        own_connections: case other == user {
          True -> acc.own_connections + 1
          False -> acc.own_connections
        },
      )
    })
  state.pending
  |> store.in_channel(channel)
  |> list.map(fn(pair) { pair.1 })
  |> list.filter(fn(pending) {
    pending.user != user && !guild_state.pending_lapsed(pending, ctx.now_ms)
  })
  |> list.fold(active, fn(acc, pending) {
    Stats(
      ..acc,
      users: set.insert(acc.users, pending.user),
      camera: acc.camera || entry.has(pending.entry, voice_state.SelfVideo),
    )
  })
}

fn capacity(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel_id: ChannelId,
  channel: Channel,
  is_update: Bool,
) -> Result(Nil, GatewayError) {
  let facts = guild_state.channel_facts(channel)
  let stats = stats(ctx, state, user, channel_id)
  use Nil <- result.try(case uncapped_stage(ctx, channel_id) {
    True -> Ok(Nil)
    False ->
      within_user_limit(
        admin_limit(ctx, state, user, channel_id, facts.user_limit),
        camera_capped(state, channel_id),
        stats,
        user,
        is_update,
      )
  })
  let excess =
    connection_excess(
      ctx,
      state,
      user,
      channel_id,
      facts.connection_limit,
      stats,
      is_update,
    )
  case excess > 0 {
    True -> Error(error.VoiceConnectionLimitReached)
    False -> Ok(Nil)
  }
}

pub fn connections_over_limit(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel_id: ChannelId,
  channel: Channel,
) -> Int {
  connection_excess(
    ctx,
    state,
    user,
    channel_id,
    guild_state.channel_facts(channel).connection_limit,
    stats(ctx, state, user, channel_id),
    False,
  )
}

fn connection_excess(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel_id: ChannelId,
  limit: Int,
  stats: Stats,
  is_update: Bool,
) -> Int {
  let active = case is_update && stats.own_connections > 0 {
    True -> stats.own_connections - 1
    False -> stats.own_connections
  }
  active + pending_count(ctx, state, user, channel_id) - limit + 1
}

pub fn check_user_limit(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel_id: ChannelId,
) -> Result(Nil, GatewayError) {
  case ctx.channel(channel_id), uncapped_stage(ctx, channel_id) {
    None, _ -> Error(error.VoiceChannelNotFound)
    Some(_), True -> Ok(Nil)
    Some(channel), False ->
      within_user_limit(
        admin_limit(
          ctx,
          state,
          user,
          channel_id,
          guild_state.channel_facts(channel).user_limit,
        ),
        camera_capped(state, channel_id),
        stats(ctx, state, user, channel_id),
        user,
        False,
      )
  }
}

fn passes_user_limit(ctx: Ctx, user: UserId, channel: ChannelId) -> Bool {
  let granted = guild_state.permissions_of(ctx, user, channel)
  permission.has(granted, permission.MoveMembers)
  || permission.is_stage_moderator(granted)
}

fn admin_limit(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel: ChannelId,
  user_limit: Int,
) -> Int {
  case
    user_limit > 0
    && fluxer_voice_room(state, channel)
    && passes_user_limit(ctx, user, channel)
  {
    True -> 0
    False -> user_limit
  }
}

fn uncapped_stage(ctx: Ctx, channel: ChannelId) -> Bool {
  guild_state.is_stage(ctx, channel) && ctx.stage.uncapped(channel)
}

fn camera_capped(state: State, channel: ChannelId) -> Bool {
  guild_state.room_entries(state, channel)
  |> engine.room_engine
  |> engine.camera_capped
}

fn fluxer_voice_room(state: State, channel: ChannelId) -> Bool {
  engine.room_engine(guild_state.room_entries(state, channel))
  == engine.FluxerVoiceRoom
}

fn within_user_limit(
  user_limit: Int,
  camera_capped: Bool,
  stats: Stats,
  user: UserId,
  is_update: Bool,
) -> Result(Nil, GatewayError) {
  let limit = case user_limit, camera_capped && stats.camera {
    0, False -> 0
    0, True -> camera_user_limit
    limit, False -> limit
    limit, True -> int.min(limit, camera_user_limit)
  }
  let count = set.size(stats.users)
  let adjusted = case set.contains(stats.users, user) || is_update {
    True -> count - 1
    False -> count
  }
  case limit > 0 && adjusted >= limit {
    True -> Error(error.VoiceChannelFull)
    False -> Ok(Nil)
  }
}

fn pending_count(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel: ChannelId,
) -> Int {
  state.pending
  |> store.of_user(user)
  |> list.count(fn(pair) {
    voice_key.channel(pair.0) == channel
    && !guild_state.pending_lapsed(pair.1, ctx.now_ms)
    && !store.has_connection(state.states, voice_key.connection(pair.0))
  })
}

pub fn check_camera(
  state: State,
  user: UserId,
  channel: ChannelId,
  self_video: Bool,
) -> Result(Nil, GatewayError) {
  case self_video && camera_capped(state, channel) {
    False -> Ok(Nil)
    True -> {
      let users =
        guild_state.channel_entries(state, channel)
        |> list.filter(entry.has(_, voice_state.SelfVideo))
        |> list.map(entry.user)
        |> set.from_list
        |> set.insert(user)
      case set.size(users) > camera_user_limit {
        True -> Error(error.VoiceCameraUserLimit)
        False -> Ok(Nil)
      }
    }
  }
}
