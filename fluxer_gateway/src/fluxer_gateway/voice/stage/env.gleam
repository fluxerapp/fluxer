// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/channel.{type Channel}
import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/guild.{type GuildFacts}
import fluxer_gateway/core/id.{type ChannelId, type GuildId, type UserId}
import fluxer_gateway/core/member.{type Member}
import fluxer_gateway/core/permissions.{type Permissions}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/perms
import fluxer_gateway/voice/age_gate
import fluxer_gateway/voice/engine.{type FluxerVoiceGrant, type RoomEngine}
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/guild_state.{type Ctx, type Step}
import fluxer_gateway/voice/stage/model.{
  type Audience, type StageState, type Wake, Audience, StageState,
}
import fluxer_gateway/voice/stage/settings
import fluxer_gateway/voice/token
import gleam/dict
import gleam/erlang/process
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set

pub type Env {
  Env(
    guild: GuildId,
    facts: GuildFacts,
    reader: perms.Reader,
    member: fn(UserId) -> Option(Member),
    channel: fn(ChannelId) -> Option(Channel),
    sessions_of: fn(UserId) -> List(String),
    session_alive: fn(String) -> Bool,
    capable: fn(String) -> Bool,
    stage_states: fn(String) -> Bool,
    speakers: fn(ChannelId) -> List(Entry),
    speaker_users: fn(ChannelId) -> List(UserId),
    occupied: fn(ChannelId) -> Bool,
    speaker_of: fn(ConnectionId) -> Option(Entry),
    awaiting: fn(ConnectionId) -> Bool,
    entries_of: fn(UserId) -> List(Entry),
    entry_nonce: fn(Entry) -> Option(String),
    virtual_access: fn(UserId, ChannelId) -> Bool,
    adult: fn(UserId) -> Option(Bool),
    voice_admission: fn(UserId, ChannelId, List(Bool)) ->
      Result(Nil, GatewayError),
    server_down: fn(String) -> Bool,
    max_video: Int,
    now_ms: Int,
    notify: fn(Msg) -> Nil,
    notify_after: fn(Msg, Int) -> Nil,
  )
}

pub type TokenResult {
  TokenGranted(
    connection: ConnectionId,
    token: String,
    endpoint: String,
    room: Option(String),
    shard: Option(String),
    region_id: Option(String),
    server_id: Option(String),
  )
  FluxerVoiceTokenGranted(grant: FluxerVoiceGrant)
  TokenRefused(connection: ConnectionId, reason: String)
}

pub type Msg {
  Woke(wake: Wake)
  Tokens(
    channel: ChannelId,
    sent: List(ConnectionId),
    result: Result(List(TokenResult), Nil),
  )
  Reissued(
    channel: ChannelId,
    moves: List(Reissue),
    result: Result(List(TokenResult), Nil),
  )
  Loaded(result: Result(List(RawJson), Nil))
  Stale(instances: List(#(ChannelId, Int)))
  Orphaned(session: String)
  MoveGrace(connection: ConnectionId, at: Int)
}

pub type Reissue {
  Reissue(user: UserId, from: ConnectionId, to: ConnectionId, nonce: String)
}

pub type Effect {
  Send(sessions: List(String), event: String, payload: RawJson)
  ToModerators(channel: ChannelId, event: String, payloads: List(RawJson))
  AudienceState(
    channel: ChannelId,
    user: UserId,
    connection: ConnectionId,
    present: Bool,
    payload: RawJson,
  )
  ToViewers(
    channel: ChannelId,
    event: String,
    payload: RawJson,
    active_only: Bool,
  )
  Reject(session: String, reason: GatewayError)
  OnVoice(body: fn(Step, Ctx) -> Step)
}

pub type Run {
  Run(state: StageState, effects: List(Effect))
}

pub fn start(state: StageState) -> Run {
  Run(state, [])
}

pub fn emit(run: Run, effect: Effect) -> Run {
  Run(..run, effects: [effect, ..run.effects])
}

pub fn map(run: Run, f: fn(StageState) -> StageState) -> Run {
  Run(..run, state: f(run.state))
}

pub fn effects(run: Run) -> List(Effect) {
  list.reverse(run.effects)
}

pub fn arm(run: Run, env: Env, wake: Wake, delay: Int) -> Run {
  case set.contains(run.state.armed, wake) {
    True -> run
    False -> {
      env.notify_after(Woke(wake), delay)
      Run(
        ..run,
        state: StageState(..run.state, armed: set.insert(run.state.armed, wake)),
      )
    }
  }
}

pub fn arm_leading(run: Run, env: Env, wake: Wake, interval: Int) -> Run {
  let delay = case dict.get(run.state.flushed, wake) {
    Ok(at) -> int.max(0, at + interval - env.now_ms)
    Error(Nil) -> 0
  }
  arm(run, env, wake, delay)
}

pub fn flushed(run: Run, env: Env, wake: Wake) -> Run {
  Run(
    ..run,
    state: StageState(
      ..run.state,
      flushed: dict.insert(run.state.flushed, wake, env.now_ms),
    ),
  )
}

pub fn disarm(run: Run, wake: Wake) -> Run {
  Run(
    ..run,
    state: StageState(..run.state, armed: set.delete(run.state.armed, wake)),
  )
}

pub fn audience(run: Run, env: Env, channel: ChannelId) -> Audience {
  model.audience(run.state, channel, env.now_ms)
}

pub fn put_audience(run: Run, channel: ChannelId, value: Audience) -> Run {
  map(run, model.set_audience(_, channel, value))
}

pub fn moderator_presence(run: Run, env: Env, channel: ChannelId) -> Run {
  let aud = audience(run, env, channel)
  let here =
    !set.is_empty(aud.moderators)
    || list.any(env.speakers(channel), fn(found) {
      is_moderator(env, entry.user(found), channel)
    })
  case here, aud.moderator_here {
    True, _ ->
      put_audience(
        run,
        channel,
        Audience(
          ..aud,
          moderator_here: True,
          moderator_seen_at: Some(env.now_ms),
        ),
      )
    False, True ->
      put_audience(
        run,
        channel,
        Audience(
          ..aud,
          moderator_here: False,
          moderator_seen_at: Some(env.now_ms),
        ),
      )
      |> arm(env, model.ModeratorGrace(channel), settings.moderator_grace_ms())
    False, False -> run
  }
}

pub fn moderator_presences(run: Run, env: Env) -> Run {
  dict.fold(run.state.instances, run, fn(acc, channel, _) {
    moderator_presence(acc, env, channel)
  })
}

pub fn permissions_of(
  env: Env,
  user: UserId,
  channel: ChannelId,
) -> Permissions {
  perms.permissions(env.reader, user, perms.ChannelScope(channel))
  |> result.unwrap(permissions.none())
}

pub fn is_moderator(env: Env, user: UserId, channel: ChannelId) -> Bool {
  permissions.is_stage_moderator(permissions_of(env, user, channel))
}

pub fn can_join(env: Env, user: UserId, channel: ChannelId) -> Bool {
  let bits = permissions_of(env, user, channel)
  env.virtual_access(user, channel)
  || permissions.has(bits, permissions.ViewChannel)
  && permissions.has(bits, permissions.Connect)
}

pub fn minor_refused(
  env: Env,
  user: UserId,
  channel: ChannelId,
  marked: Bool,
  fluxer_voice: Bool,
) -> Bool {
  fluxer_voice
  && is_minor(env, user, marked)
  && age_gate.restricted(env.facts, env.channel, channel)
}

pub fn is_minor(env: Env, user: UserId, marked: Bool) -> Bool {
  case env.adult(user) {
    Some(adult) -> !adult
    None -> marked
  }
}

pub fn is_timed_out(env: Env, user: UserId) -> Bool {
  case env.member(user) {
    Some(value) -> member.is_timed_out(value, now_ms: env.now_ms)
    None -> False
  }
}

pub fn is_stage_channel(env: Env, channel: ChannelId) -> Bool {
  case env.channel(channel) {
    Some(found) -> channel.is_stage(found)
    None -> False
  }
}

pub fn available(env: Env) -> Bool {
  settings.available(env.facts)
}

pub fn large(env: Env) -> Bool {
  guild.member_count(env.facts) >= settings.large_guild_members()
}

pub fn stage_engine(run: Run, env: Env, channel: ChannelId) -> RoomEngine {
  engine.stage_engine(
    env.speakers(channel),
    model.listening_engine(audience(run, env, channel)),
  )
}

pub fn uncapped(run: Run, env: Env, channel: ChannelId) -> Bool {
  engine.stage_uncapped(stage_engine(run, env, channel))
}

pub fn speaker_slots_used(run: Run, env: Env, channel: ChannelId) -> Int {
  list.length(env.speaker_users(channel)) + audience(run, env, channel).invites
}

pub fn api_spawn(kind: String, fields: List(#(String, Json))) -> Nil {
  process.spawn_unlinked(fn() {
    let _ = token.api_send(kind, fields)
    Nil
  })
  Nil
}

pub fn none_if_empty(text: String) -> Option(String) {
  case text {
    "" -> None
    _ -> Some(text)
  }
}
