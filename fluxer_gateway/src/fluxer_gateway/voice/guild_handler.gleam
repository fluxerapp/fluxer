// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import fluxer_gateway/core/channel.{type Channel}
import fluxer_gateway/core/clock
import fluxer_gateway/core/error.{type GatewayError, type RpcError}
import fluxer_gateway/core/guild.{type GuildFacts}
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/member.{type Member}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/session.{type SessionId, type SessionRef}
import fluxer_gateway/core/voice_key
import fluxer_gateway/core/voice_state.{type VoiceState}
import fluxer_gateway/perms
import fluxer_gateway/voice/client_update
import fluxer_gateway/voice/connection
import fluxer_gateway/voice/count_table
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/guild_rpc
import fluxer_gateway/voice/guild_state.{
  type Ctx, type Request, type Step, State,
}
import fluxer_gateway/voice/guild_voice_v10 as v10
import fluxer_gateway/voice/guild_voice_v3 as v3
import fluxer_gateway/voice/guild_voice_v4 as v4
import fluxer_gateway/voice/guild_voice_v7 as v7
import fluxer_gateway/voice/lifecycle
import fluxer_gateway/voice/member as voice_member
import fluxer_gateway/voice/metrics as voice_metrics
import fluxer_gateway/voice/p2p
import fluxer_gateway/voice/region
import fluxer_gateway/voice/registry
import fluxer_gateway/voice/restore
import fluxer_gateway/voice/server_health
import fluxer_gateway/voice/store.{type Store}
import fluxer_gateway/voice/stream/sync as stream_sync
import fluxer_gateway/voice/token
import fluxer_gateway/voice/virtual_access
import gleam/bool
import gleam/dict
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/erlang/atom.{type Atom}
import gleam/erlang/process.{type Subject}
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set

fn handshake_timeout_ms() -> Int {
  durations.voice().guild_handler_handshake_timeout_ms
}

fn sweep_interval_ms() -> Int {
  durations.voice().guild_handler_sweep_interval_ms
}

fn p2p_check_interval_ms() -> Int {
  durations.voice().guild_handler_p2p_check_interval_ms
}

fn fetch_ttl_ms() -> Int {
  durations.voice().guild_handler_fetch_ttl_ms
}

fn relay_lifetime_ms() -> Int {
  durations.voice().guild_handler_relay_lifetime_ms
}

pub opaque type GuildVoice {
  GuildVoice(
    state: guild_state.State,
    registered: Option(Subject(VoiceRequest)),
    predecessor: Option(Subject(Subject(VoiceRequest))),
  )
}

pub opaque type Successor {
  Successor(Subject(Subject(Result(Subject(VoiceRequest), Nil))))
}

type RelayEvent {
  Arrived(Subject(VoiceRequest))
  Asked(Subject(Result(Subject(VoiceRequest), Nil)))
  OwnerGone
}

pub type VoiceContext {
  VoiceContext(
    facts: GuildFacts,
    reader: perms.Reader,
    member: fn(UserId) -> Option(Member),
    channel: fn(ChannelId) -> Option(Channel),
    sessions_of: fn(UserId) -> List(String),
    adult: fn(UserId) -> Option(Bool),
    self_voice: Subject(VoiceRequest),
    now_ms: Int,
    stage: guild_state.StageView,
  )
}

pub opaque type VoiceRequest {
  VoiceRequest(Request)
}

pub fn is_read_only(request: VoiceRequest) -> Bool {
  let VoiceRequest(inner) = request
  case inner {
    guild_state.CollectStates(..) -> True
    guild_state.ClientUpdate(..)
    | guild_state.SessionClosed(..)
    | guild_state.Signal(..)
    | guild_state.TokenReady(..)
    | guild_state.Rpc(..)
    | guild_state.Sweep
    | guild_state.P2pCheck
    | guild_state.CleanupAccess(..)
    | guild_state.NodePresence(..) -> False
  }
}

pub fn crosses_nodes(request: VoiceRequest) -> Bool {
  let VoiceRequest(inner) = request
  case inner {
    guild_state.NodePresence(..) -> False
    guild_state.ClientUpdate(..)
    | guild_state.SessionClosed(..)
    | guild_state.Signal(..)
    | guild_state.TokenReady(..)
    | guild_state.Rpc(..)
    | guild_state.CollectStates(..)
    | guild_state.Sweep
    | guild_state.P2pCheck
    | guild_state.CleanupAccess(..) -> True
  }
}

pub type VoiceEffect {
  Broadcast(
    event: String,
    payload: RawJson,
    channel: Option(ChannelId),
    source: Entry,
  )
  BroadcastMove(
    event: String,
    payload: RawJson,
    left: RawJson,
    from: ChannelId,
    to: ChannelId,
    source: Entry,
  )
  ParticipantsBroadcast(
    event: String,
    payload: RawJson,
    channel: ChannelId,
    source: Entry,
  )
  JoinBroadcast(
    payload: RawJson,
    channel: ChannelId,
    source: Entry,
    joiner: Option(SessionId),
  )
  SendToSession(session: SessionId, event: String, payload: RawJson)
  PingStreamFor(session: SessionId, key: String)
  SendError(session: SessionId, error: GatewayError)
  VirtualAccessSet(user: UserId, channels: List(ChannelId))
}

pub fn new(facts: GuildFacts) -> GuildVoice {
  GuildVoice(
    state: guild_state.new(guild.id(facts)),
    registered: None,
    predecessor: None,
  )
}

pub fn restored(
  facts: GuildFacts,
  rows: List(BitArray),
  lookup: fn(ChannelId) -> Option(Channel),
  now_ms: Int,
) -> GuildVoice {
  let guild_id = guild.id(facts)
  let found = restore.entries(guild_id, rows, lookup)
  let state =
    list.fold(found, guild_state.new(guild_id), guild_state.put_entry)
    |> guild_state.orphan(
      list.map(found, entry.connection_id),
      now_ms + connection.orphan_grace_ms(),
    )
  GuildVoice(state:, registered: None, predecessor: None)
}

pub fn handoff(voice: GuildVoice) -> #(GuildVoice, Successor) {
  connection.release_all_parked(voice.state.guild)
  let #(link, asks) = start_relay()
  #(
    GuildVoice(
      state: State(..voice.state, ticking: False)
        |> lifecycle.drop_orphan_transitions,
      registered: None,
      predecessor: Some(link),
    ),
    Successor(asks),
  )
}

pub fn await_successor(
  successor: Successor,
  timeout: Int,
) -> Result(Subject(VoiceRequest), Nil) {
  let Successor(asks) = successor
  let reply = process.new_subject()
  process.send(asks, reply)
  process.receive(reply, timeout) |> result.flatten
}

fn start_relay() -> #(
  Subject(Subject(VoiceRequest)),
  Subject(Subject(Result(Subject(VoiceRequest), Nil))),
) {
  let owner = process.self()
  let handshake = process.new_subject()
  process.spawn_unlinked(fn() {
    let link = process.new_subject()
    let asks = process.new_subject()
    let monitor = process.monitor(owner)
    process.send(handshake, #(link, asks))
    process.new_selector()
    |> process.select_map(link, Arrived)
    |> process.select_map(asks, Asked)
    |> process.select_specific_monitor(monitor, fn(_) { OwnerGone })
    |> relay(None, [], relay_lifetime_ms())
  })
  case process.receive(handshake, handshake_timeout_ms()) {
    Ok(pair) -> pair
    Error(Nil) -> #(process.new_subject(), process.new_subject())
  }
}

fn relay(
  events: process.Selector(RelayEvent),
  found: Option(Subject(VoiceRequest)),
  waiting: List(Subject(Result(Subject(VoiceRequest), Nil))),
  remaining: Int,
) -> Nil {
  let started = clock.monotonic_ms()
  case process.selector_receive(events, remaining) {
    Error(Nil) | Ok(OwnerGone) ->
      list.each(waiting, process.send(_, Error(Nil)))
    Ok(Arrived(target)) -> {
      list.each(waiting, process.send(_, Ok(target)))
      relay(events, Some(target), [], left(remaining, started))
    }
    Ok(Asked(reply)) ->
      case found {
        Some(target) -> {
          process.send(reply, Ok(target))
          relay(events, found, waiting, left(remaining, started))
        }
        None ->
          relay(events, found, [reply, ..waiting], left(remaining, started))
      }
  }
}

fn left(remaining: Int, started: Int) -> Int {
  int.max(remaining - { clock.monotonic_ms() - started }, 0)
}

pub fn follows_handoff(request: VoiceRequest) -> Bool {
  let VoiceRequest(inner) = request
  case inner {
    guild_state.ClientUpdate(..)
    | guild_state.SessionClosed(..)
    | guild_state.Signal(..)
    | guild_state.TokenReady(..)
    | guild_state.Rpc(..) -> True
    guild_state.CollectStates(..)
    | guild_state.Sweep
    | guild_state.P2pCheck
    | guild_state.CleanupAccess(..)
    | guild_state.NodePresence(..) -> False
  }
}

pub fn resume(voice: GuildVoice, ctx: VoiceContext) -> GuildVoice {
  let voice =
    GuildVoice(
      ..voice,
      state: voice.state
        |> guild_state.reindex
        |> guild_state.drop_retired_flags,
    )
  list.each(store.values(voice.state.states), count_table.upsert)
  let voice = register(voice, ctx)
  let ictx = internal(ctx)
  case voice.predecessor {
    Some(link) -> process.send(link, ctx.self_voice)
    None -> Nil
  }
  case virtual_access.granted_users(voice.state.access) {
    [] -> Nil
    users -> ictx.notify(guild_state.CleanupAccess(users))
  }
  let fetches =
    dict.map_values(voice.state.fetches, fn(_nonce, fetch) {
      guild_state.spawn_fetch(ictx, fetch.job, fetch.request)
      guild_state.Fetch(..fetch, started_at: ctx.now_ms)
    })
  GuildVoice(
    ..voice,
    predecessor: None,
    state: ensure_ticking(State(..voice.state, fetches:), ictx),
  )
}

pub fn release(voice: GuildVoice) -> Nil {
  count_table.drop_owner(process.self())
  case voice.registered {
    Some(subject) -> unregister(voice.state.guild, subject)
    None -> Nil
  }
}

fn unregister(guild: id.GuildId, subject: Subject(VoiceRequest)) -> Nil {
  let table = registry.guilds_table()
  case registry.exists(table) {
    True -> {
      ets_delete_object(table, #(id.guild_id_to_int(guild), subject))
      Nil
    }
    False -> Nil
  }
}

pub fn voice_states(voice: GuildVoice) -> List(VoiceState) {
  voice.state.states
  |> store.values
  |> list.map(entry.state)
}

pub fn issued_states(voice: GuildVoice) -> List(VoiceState) {
  voice.state.pending
  |> store.values
  |> list.map(fn(pending) { entry.state(pending.entry) })
  |> list.append(voice_states(voice), _)
}

pub fn joining_entries(voice: GuildVoice) -> List(Entry) {
  guild_state.joining_entries(voice.state)
}

pub fn issued_count(voice: GuildVoice) -> Int {
  store.size(voice.state.pending) + store.size(voice.state.states)
}

pub fn channel_users(voice: GuildVoice, channel: ChannelId) -> List(UserId) {
  let joining =
    store.in_channel(voice.state.pending, channel)
    |> list.map(fn(pair) { voice_key.user(pair.0) })
  store.in_channel(voice.state.states, channel)
  |> list.map(fn(pair) { voice_key.user(pair.0) })
  |> list.append(joining)
  |> list.unique
}

pub fn stage_speaker_users(
  voice: GuildVoice,
  channel: ChannelId,
  now: Int,
) -> List(UserId) {
  channel_users(voice, channel)
  |> list.append(lifecycle.rejoining_speakers(voice.state, channel, now))
  |> list.unique
}

pub fn channel_occupied(voice: GuildVoice, channel: ChannelId) -> Bool {
  channel_users(voice, channel) != []
  || list.any(dict.values(voice.state.fetches), fn(fetch) {
    fetch.job.channel == channel
  })
}

pub fn fluxer_voice_room(voice: GuildVoice, channel: ChannelId) -> Bool {
  list.any(speaker_entries(voice, channel), entry.is_fluxer_voice)
  || list.any(store.in_channel(voice.state.pending, channel), fn(pair) {
    entry.is_fluxer_voice({ pair.1 }.entry)
  })
}

pub fn connected_channels(voice: GuildVoice, user: UserId) -> List(ChannelId) {
  store.keys_of_user(voice.state.states, user)
  |> list.map(voice_key.channel)
  |> list.unique
}

pub fn has_virtual_access(
  voice: GuildVoice,
  user: UserId,
  channel: ChannelId,
) -> Bool {
  virtual_access.has_access(voice.state.access, user, channel)
}

pub fn preserve_view(
  voice: GuildVoice,
  user: UserId,
  channel: ChannelId,
) -> GuildVoice {
  GuildVoice(
    ..voice,
    state: State(
      ..voice.state,
      access: virtual_access.grant_view_only(voice.state.access, user, channel),
    ),
  )
}

pub fn virtual_channels(voice: GuildVoice, user: UserId) -> List(ChannelId) {
  virtual_access.channels(voice.state.access, user)
}

pub fn virtual_grants(voice: GuildVoice) -> List(#(UserId, List(ChannelId))) {
  virtual_access.all(voice.state.access)
}

pub fn voice_state_json(voice: GuildVoice, state: VoiceState) -> Json {
  entry.to_json(live_entry(voice, state), entry.Broadcast)
}

pub fn voice_state_json_without_member(
  voice: GuildVoice,
  state: VoiceState,
) -> Json {
  live_entry(voice, state)
  |> entry.set_member(None)
  |> entry.to_json(entry.Broadcast)
}

fn live_entry(voice: GuildVoice, state: VoiceState) -> Entry {
  case guild_state.connected(voice.state, voice_state.connection_id(state)) {
    Ok(live) ->
      case entry.state(live) == state {
        True -> live
        False -> entry.from_state(state)
      }
    Error(Nil) -> entry.from_state(state)
  }
}

pub type Peek {
  PeekUpdate(update: guild_state.Update)
  PeekStage(call: guild_state.StageCall, reply: guild_state.Replier)
  PeekVoiceState(user: UserId, reply: guild_state.Replier)
  PeekChannelStates(channel: ChannelId, reply: guild_state.Replier)
  PeekSwitchRegion(channel: ChannelId)
  PeekMove(
    user: UserId,
    moderator: UserId,
    channel: Option(ChannelId),
    connection: Option(voice_key.ConnectionId),
    reply: guild_state.Replier,
  )
  PeekMemberVoice(user: UserId, mute: Bool, deaf: Bool)
  PeekSessionClosed(session: String)
  PeekOther
}

pub fn peek(request: VoiceRequest) -> Peek {
  let VoiceRequest(inner) = request
  case inner {
    guild_state.ClientUpdate(update) -> PeekUpdate(update)
    guild_state.Rpc(guild_state.Stage(call), reply) -> PeekStage(call, reply)
    guild_state.Rpc(guild_state.GetVoiceState(user), reply) ->
      PeekVoiceState(user, reply)
    guild_state.Rpc(guild_state.ChannelStates(channel), reply) ->
      PeekChannelStates(channel, reply)
    guild_state.Rpc(guild_state.SwitchRegion(channel), _) ->
      PeekSwitchRegion(channel)
    guild_state.Rpc(guild_state.MemberVoice(user, mute, deaf), _) ->
      PeekMemberVoice(user, mute, deaf)
    guild_state.Rpc(
      guild_state.MoveMember(user, moderator, channel, conn),
      reply,
    ) -> PeekMove(user, moderator, channel, conn, reply)
    guild_state.SessionClosed(session) ->
      PeekSessionClosed(guild_state.session_text(session))
    _ -> PeekOther
  }
}

pub fn reply(to: guild_state.Replier, result: Result(Json, RpcError)) -> Nil {
  respond(to, result)
}

pub fn apply(
  voice: GuildVoice,
  ctx: VoiceContext,
  body: fn(Step, Ctx) -> Step,
) -> #(GuildVoice, List(VoiceEffect)) {
  run(voice, ctx, body)
}

pub fn speaker_entries(voice: GuildVoice, channel: ChannelId) -> List(Entry) {
  guild_state.channel_entries(voice.state, channel)
}

pub fn user_entries(voice: GuildVoice, user: UserId) -> List(Entry) {
  guild_state.user_entries(voice.state, user) |> list.map(fn(pair) { pair.1 })
}

pub fn entry_nonce(voice: GuildVoice, found: Entry) -> Option(String) {
  guild_state.nonce_of(voice.state, found)
}

pub fn awaiting_confirm(
  voice: GuildVoice,
  connection: voice_key.ConnectionId,
) -> Bool {
  result.is_ok(guild_state.pending_of(voice.state, connection))
  || list.any(dict.values(voice.state.fetches), fn(fetch) {
    case fetch.job {
      guild_state.ReissueJob(base:, ..) ->
        entry.connection_id(base) == connection
      _ -> False
    }
  })
}

pub fn move_admission(
  voice: GuildVoice,
  user: UserId,
  target: ChannelId,
  capable: List(Bool),
) -> Result(Nil, GatewayError) {
  guild_rpc.move_admission(voice.state, user, target, capable)
}

pub fn entry_of(
  voice: GuildVoice,
  connection: voice_key.ConnectionId,
) -> Option(Entry) {
  guild_state.connected(voice.state, connection) |> option.from_result
}

pub fn decode_op(
  ref: SessionRef,
  op: session.ClientOp,
) -> Result(Option(VoiceRequest), GatewayError) {
  case op {
    session.VoiceStateUpdate(data) ->
      case client_update.session_closed(data) {
        True -> Ok(Some(VoiceRequest(guild_state.SessionClosed(ref))))
        False -> client_update_request(ref, data)
      }
    session.VoiceSignal(data) ->
      client_update.signal(data)
      |> option.from_result
      |> option.map(fn(found) { VoiceRequest(signal(ref, found)) })
      |> Ok
    _ -> Ok(None)
  }
}

fn client_update_request(
  ref: SessionRef,
  data: Dynamic,
) -> Result(Option(VoiceRequest), GatewayError) {
  decode.run(data, client_update.decoder())
  |> result.unwrap(client_update.empty())
  |> update(ref, _)
  |> result.map(fn(request) { Some(VoiceRequest(request)) })
}

fn signal(session: SessionRef, signal: client_update.Signal) -> Request {
  guild_state.Signal(
    session:,
    channel: signal.channel,
    to: signal.to,
    data: signal.data,
  )
}

fn update(
  session: SessionRef,
  update: client_update.Update,
) -> Result(Request, GatewayError) {
  use channel <- result.try(case update.channel {
    Ok(None) -> Ok(guild_state.Leave)
    Ok(Some(channel)) -> Ok(guild_state.Join(channel))
    Error(Nil) -> Error(error.ValidationInvalidSnowflake)
  })
  Ok(
    guild_state.ClientUpdate(guild_state.Update(
      session:,
      channel:,
      connection_id: update.connection_id,
      flags: update.flags,
      viewer_keys: update.viewer_keys,
      geo: update.geo,
      e2ee_capable: update.e2ee_capable,
      bot: update.bot,
      p2p: update.p2p,
      country_code: update.country_code,
      fluxer_voice: update.fluxer_voice,
      client_os: update.client_os,
    )),
  )
}

pub fn handle(
  voice: GuildVoice,
  ctx: VoiceContext,
  request: VoiceRequest,
) -> #(GuildVoice, List(VoiceEffect)) {
  let VoiceRequest(inner) = request
  run(voice, ctx, fn(step, ictx) { dispatch(step, ictx, inner) })
}

pub fn on_member_change(
  voice: GuildVoice,
  ctx: VoiceContext,
  user: UserId,
) -> #(GuildVoice, List(VoiceEffect)) {
  run(voice, ctx, fn(step, ictx) {
    voice_member.on_member_change(step, ictx, user)
  })
}

pub fn on_permissions_change(
  voice: GuildVoice,
  ctx: VoiceContext,
) -> #(GuildVoice, List(VoiceEffect)) {
  run(voice, ctx, voice_member.on_permissions_change)
}

pub fn on_age_restricted(
  voice: GuildVoice,
  ctx: VoiceContext,
) -> #(GuildVoice, List(VoiceEffect)) {
  run(voice, ctx, voice_member.on_age_restricted)
}

pub fn holds_fluxer_voice(voice: GuildVoice) -> Bool {
  list.any(store.values(voice.state.states), entry.is_fluxer_voice)
  || list.any(store.values(voice.state.pending), fn(pending) {
    entry.is_fluxer_voice(pending.entry)
  })
}

pub fn on_afk_channel_change(
  voice: GuildVoice,
  ctx: VoiceContext,
  channels: List(ChannelId),
) -> #(GuildVoice, List(VoiceEffect)) {
  run(voice, ctx, fn(step, ictx) {
    voice_member.on_afk_channel_change(step, ictx, channels)
  })
}

pub fn fluxer_voice_in(voice: GuildVoice, channels: List(ChannelId)) -> Bool {
  list.any(channels, fn(channel) {
    store.in_channel(voice.state.states, channel)
    |> list.any(fn(pair) { entry.is_fluxer_voice(pair.1) })
  })
}

pub fn on_channels_change(
  voice: GuildVoice,
  ctx: VoiceContext,
  channels: List(ChannelId),
) -> #(GuildVoice, List(VoiceEffect)) {
  run(voice, ctx, fn(step, ictx) {
    voice_member.on_channels_change(step, ictx, channels)
  })
}

pub fn on_users_change(
  voice: GuildVoice,
  ctx: VoiceContext,
  users: List(UserId),
) -> #(GuildVoice, List(VoiceEffect)) {
  run(voice, ctx, fn(step, ictx) {
    voice_member.on_users_change(step, ictx, users)
  })
}

pub fn on_channel_delete(
  voice: GuildVoice,
  ctx: VoiceContext,
  channel: ChannelId,
) -> #(GuildVoice, List(VoiceEffect)) {
  run(voice, ctx, fn(step, ictx) {
    step
    |> region.cancel_reissues(ictx, fn(job) {
      guild_state.job_target(job).1 == channel
    })
    |> lifecycle.disconnect_channel(ictx, channel)
  })
}

pub fn on_unavailable(
  voice: GuildVoice,
  ctx: VoiceContext,
  keep: fn(UserId) -> Bool,
) -> #(GuildVoice, List(VoiceEffect)) {
  run(voice, ctx, fn(step, ictx) {
    voice_users(step.state)
    |> list.filter(fn(user) { !keep(user) })
    |> list.fold(step, fn(acc, user) {
      connection.disconnect_user(acc, ictx, user, None)
    })
  })
}

fn voice_users(state: guild_state.State) -> List(UserId) {
  let connected = store.users(state.states)
  let pending = store.users(state.pending)
  let fetching =
    state.fetches
    |> dict.values
    |> list.map(fn(fetch) { guild_state.job_target(fetch.job).0 })
  list.flatten([connected, pending, fetching]) |> list.unique
}

fn internal(ctx: VoiceContext) -> Ctx {
  let target = ctx.self_voice
  guild_state.Ctx(
    facts: ctx.facts,
    reader: ctx.reader,
    member: ctx.member,
    channel: ctx.channel,
    sessions_of: ctx.sessions_of,
    adult: ctx.adult,
    now_ms: ctx.now_ms,
    notify: fn(request) { process.send(target, VoiceRequest(request)) },
    notify_after: fn(request, delay) {
      process.send_after(target, delay, VoiceRequest(request))
      Nil
    },
    stage: ctx.stage,
    server_down: server_health.is_down,
  )
}

fn run(
  voice: GuildVoice,
  ctx: VoiceContext,
  body: fn(Step, Ctx) -> Step,
) -> #(GuildVoice, List(VoiceEffect)) {
  let voice = register(voice, ctx)
  let ictx = internal(ctx)
  let before = voice.state.states
  let step =
    body(guild_state.start(ensure_ticking(voice.state, ictx)), ictx)
    |> stream_sync.reconcile(ictx, before, voice.state.pending)
  let after = step.state.states
  sync_counts(before, after)
  count_effects(step.effects)
  let effects =
    step.effects
    |> list.reverse
    |> list.filter_map(convert)
    |> list.append(
      virtual_access.granted_changes(voice.state.access, step.state.access)
      |> list.map(fn(pair) { VirtualAccessSet(pair.0, pair.1) }),
    )
  #(GuildVoice(..voice, state: step.state), effects)
}

fn ensure_ticking(state: guild_state.State, ctx: Ctx) -> guild_state.State {
  case state.ticking {
    True -> state
    False -> {
      ctx.notify_after(guild_state.Sweep, sweep_interval_ms())
      ctx.notify_after(guild_state.P2pCheck, p2p_check_interval_ms())
      State(..state, ticking: True)
    }
  }
}

fn convert(effect: guild_state.Effect) -> Result(VoiceEffect, Nil) {
  case effect {
    guild_state.Broadcast(event, payload, channel, source) ->
      Ok(Broadcast(event, payload, channel, source))
    guild_state.BroadcastMove(event, payload, left, from, to, source) ->
      Ok(BroadcastMove(event, payload, left, from, to, source))
    guild_state.ParticipantsBroadcast(event, payload, channel, source) ->
      Ok(ParticipantsBroadcast(event, payload, channel, source))
    guild_state.JoinBroadcast(payload, channel, source, joiner) ->
      Ok(JoinBroadcast(
        payload:,
        channel:,
        source:,
        joiner: option.then(joiner, fn(text) {
          session.session_id_from_string(text) |> option.from_result
        }),
      ))
    guild_state.ToSession(target, event, payload) ->
      session.session_id_from_string(target)
      |> result.map(SendToSession(_, event, payload))
    guild_state.PingStream(target, key) ->
      session.session_id_from_string(target)
      |> result.map(PingStreamFor(_, key))
    guild_state.ErrorTo(target, reason) ->
      session.session_id_from_string(target)
      |> result.map(SendError(_, reason))
  }
}

fn count_effects(effects: List(guild_state.Effect)) -> Nil {
  let #(updates, errors) =
    list.fold(effects, #(0, 0), fn(acc, effect) {
      case effect {
        guild_state.ToSession(_, "VOICE_SERVER_UPDATE", _) -> #(
          acc.0 + 1,
          acc.1,
        )
        guild_state.ErrorTo(..) -> #(acc.0, acc.1 + 1)
        guild_state.ToSession(..)
        | guild_state.PingStream(..)
        | guild_state.Broadcast(..)
        | guild_state.BroadcastMove(..)
        | guild_state.ParticipantsBroadcast(..)
        | guild_state.JoinBroadcast(..) -> acc
      }
    })
  voice_metrics.server_updates(voice_metrics.GuildScope, updates)
  voice_metrics.guild_errors(errors)
}

fn sync_counts(before: Store(Entry), after: Store(Entry)) -> Nil {
  case before == after {
    True -> Nil
    False -> {
      let previous = store.to_dict(before)
      let current = store.to_dict(after)
      voice_metrics.transitions(voice_metrics.GuildScope, previous, current)
      dict.each(previous, fn(key, _value) {
        case dict.has_key(current, key) {
          True -> Nil
          False -> count_table.remove(key)
        }
      })
      dict.each(current, fn(key, value) {
        case dict.get(previous, key) {
          Ok(old) if old == value -> Nil
          _ -> count_table.upsert(value)
        }
      })
    }
  }
}

fn dispatch(step: Step, ctx: Ctx, request: Request) -> Step {
  voice_metrics.guild_request(request_kind(request))
  case request {
    guild_state.ClientUpdate(update) ->
      guild_rpc.client_update(step, ctx, update)
    guild_state.SessionClosed(session) ->
      connection.session_closed(step, ctx, session)
    guild_state.Signal(session, channel, to, data) ->
      connection.signal(
        step,
        guild_state.session_text(session),
        channel,
        to,
        data,
      )
    guild_state.TokenReady(job, outcome) ->
      connection.token_ready(step, ctx, job, outcome)
    guild_state.Rpc(call, reply) -> {
      let #(step, result) = guild_rpc.handle(step, ctx, call)
      respond(reply, result)
      step
    }
    guild_state.CollectStates(reply) -> {
      process.send(reply, guild_state.entries(step.state))
      step
    }
    guild_state.Sweep -> {
      ctx.notify_after(guild_state.Sweep, sweep_interval_ms())
      step
      |> guild_state.map_state(lifecycle.sweep(_, ctx.now_ms))
      |> expire_fetches(ctx)
      |> lifecycle.sweep_pending(ctx)
      |> connection.sweep_parked(ctx)
      |> connection.expire_orphans(ctx)
    }
    guild_state.P2pCheck -> {
      ctx.notify_after(guild_state.P2pCheck, p2p_check_interval_ms())
      p2p_check(step, ctx)
    }
    guild_state.CleanupAccess(users) ->
      list.fold(users, step, fn(acc, user) {
        lifecycle.cleanup_access(acc, ctx, user)
      })
    guild_state.NodePresence(conn, held) ->
      connection.node_presence(step, ctx, conn, held)
  }
}

fn request_kind(request: Request) -> voice_metrics.GuildRequest {
  case request {
    guild_state.ClientUpdate(..) | guild_state.SessionClosed(..) ->
      voice_metrics.ClientUpdateRequest
    guild_state.Signal(..) -> voice_metrics.SignalRequest
    guild_state.TokenReady(..) -> voice_metrics.TokenReadyRequest
    guild_state.Rpc(..) -> voice_metrics.RpcRequest
    guild_state.CollectStates(..) -> voice_metrics.CollectRequest
    guild_state.Sweep | guild_state.NodePresence(..) ->
      voice_metrics.SweepRequest
    guild_state.P2pCheck -> voice_metrics.P2pCheckRequest
    guild_state.CleanupAccess(..) -> voice_metrics.CleanupAccessRequest
  }
}

fn expire_fetches(step: Step, ctx: Ctx) -> Step {
  step.state.fetches
  |> dict.values
  |> list.filter(fn(fetch) { ctx.now_ms - fetch.started_at >= fetch_ttl_ms() })
  |> list.fold(step, fn(acc, fetch) {
    connection.token_ready(acc, ctx, fetch.job, Error(error.VoiceTokenFailed))
  })
}

fn p2p_check(step: Step, ctx: Ctx) -> Step {
  let gone =
    step.state.states
    |> store.to_list
    |> list.filter(fn(pair) { p2p.session_gone(pair.1, ctx.sessions_of) })
  let #(confirmed, fresh) =
    list.partition(gone, fn(pair) {
      set.contains(step.state.p2p_suspects, pair.0)
    })
  let step =
    guild_state.map_state(step, fn(state) {
      State(
        ..state,
        p2p_suspects: fresh |> list.map(fn(pair) { pair.0 }) |> set.from_list,
      )
    })
  list.fold(confirmed, step, fn(acc, pair) {
    let #(key, value) = pair
    case store.has_key(acc.state.states, key) {
      True -> lifecycle.remove_one(acc, ctx, key, value)
      False -> acc
    }
  })
}

fn respond(reply: guild_state.Replier, result: Result(Json, RpcError)) -> Nil {
  let guild_state.ReplyTo(subject) = reply
  process.send(subject, result)
}

fn register(voice: GuildVoice, ctx: VoiceContext) -> GuildVoice {
  use <- bool.guard(voice.registered == Some(ctx.self_voice), voice)
  use <- bool.guard(!registry.exists(registry.guilds_table()), voice)
  ets_insert(registry.guilds_table(), #(
    id.guild_id_to_int(voice.state.guild),
    ctx.self_voice,
  ))
  GuildVoice(..voice, registered: Some(ctx.self_voice))
}

@external(erlang, "ets", "insert")
fn ets_insert(table: Atom, row: #(Int, Subject(VoiceRequest))) -> Bool

@external(erlang, "ets", "delete_object")
fn ets_delete_object(table: Atom, row: #(Int, Subject(VoiceRequest))) -> Bool

@external(erlang, "ets", "tab2list")
fn ets_rows(table: Atom) -> List(#(Int, Subject(VoiceRequest)))

pub fn rpc_request(
  call: guild_state.RpcCall,
  reply: Subject(Result(Json, RpcError)),
) -> VoiceRequest {
  VoiceRequest(guild_state.Rpc(call, guild_state.ReplyTo(reply)))
}

pub fn sweep_request() -> VoiceRequest {
  VoiceRequest(guild_state.Sweep)
}

pub fn collect_all(
  timeout: Int,
) -> List(#(process.Pid, Result(List(Entry), Nil))) {
  let table = registry.guilds_table()
  use <- bool.guard(!registry.exists(table), [])
  let deadline = clock.monotonic_ms() + timeout
  ets_rows(table)
  |> list.filter_map(fn(row) {
    case process.subject_owner(row.1) {
      Ok(pid) ->
        case process.is_alive(pid) {
          True -> {
            let reply = process.new_subject()
            process.send(row.1, VoiceRequest(guild_state.CollectStates(reply)))
            Ok(#(pid, reply))
          }
          False -> {
            ets_delete_object(table, row)
            Error(Nil)
          }
        }
      Error(Nil) -> {
        ets_delete_object(table, row)
        Error(Nil)
      }
    }
  })
  |> list.map(fn(pending) {
    let wait = int.max(deadline - clock.monotonic_ms(), 0)
    #(pending.0, process.receive(pending.1, wait))
  })
}

@external(erlang, "gleam_stdlib", "identity")
fn coerce(value: a) -> b

@external(erlang, "erlang", "is_tuple")
fn is_tuple(value: Dynamic) -> Bool

@external(erlang, "erlang", "is_map")
fn is_map(value: Dynamic) -> Bool

@external(erlang, "erlang", "tuple_size")
fn tuple_size(value: Dynamic) -> Int

@external(erlang, "erlang", "element")
fn element(index: Int, value: Dynamic) -> Dynamic

fn is_record(value: Dynamic, tag: String, arity: Int) -> Bool {
  is_tuple(value)
  && tuple_size(value) == arity + 1
  && decode.run(element(1, value), atom.decoder()) == Ok(atom.create(tag))
}

fn checked(value: Dynamic, tag: String, arity: Int) -> Result(a, Nil) {
  case is_record(value, tag, arity) {
    True -> Ok(coerce(value))
    False -> Error(Nil)
  }
}

pub fn downgrade_voice(voice: GuildVoice) -> GuildVoice {
  let state = voice.state
  v3.GuildVoice(
    state: v3.State(
      guild: state.guild,
      states: state.states,
      geo: state.geo,
      pending: downgrade_pending(state.pending),
      recent: state.recent,
      room_keys: state.room_keys,
      access: state.access,
      overrides: state.overrides,
      ticking: state.ticking,
      p2p_suspects: state.p2p_suspects,
      fetches: dict.map_values(state.fetches, fn(_nonce, fetch) {
        v3.Fetch(
          job: downgrade_job(fetch.job),
          request: downgrade_token_request(fetch.request),
          started_at: fetch.started_at,
        )
      }),
    ),
    registered: voice.registered,
    predecessor: voice.predecessor,
  )
  |> coerce
}

pub fn upgrade_voice(voice: GuildVoice) -> Result(GuildVoice, Nil) {
  use
    old: v3.GuildVoiceV3(
      Option(Subject(VoiceRequest)),
      Option(Subject(Subject(VoiceRequest))),
    )
  <- result.try(checked(to_dynamic(voice), "guild_voice", v3.voice_arity))
  use state <- result.map(upgrade_state(to_dynamic(old.state)))
  GuildVoice(state:, registered: old.registered, predecessor: old.predecessor)
}

fn upgrade_state(value: Dynamic) -> Result(guild_state.State, Nil) {
  use old: v3.StateV3 <- result.try(checked(value, "state", v3.state_arity))
  use <- bool.guard(!is_map(to_dynamic(old.fetches)), Error(Nil))
  use fetches <- result.map(
    dict.to_list(old.fetches)
    |> list.try_map(fn(pair) {
      upgrade_fetch(to_dynamic(pair.1))
      |> result.map(fn(fetch) { #(pair.0, fetch) })
    }),
  )
  State(
    guild: old.guild,
    states: old.states,
    geo: old.geo,
    nonces: dict.new(),
    source_left: set.new(),
    pending: upgrade_pending(old.pending),
    recent: old.recent,
    room_keys: old.room_keys,
    access: old.access,
    overrides: old.overrides,
    ticking: old.ticking,
    p2p_suspects: old.p2p_suspects,
    fetches: dict.from_list(fetches),
    replaces: guild_state.no_replaces(),
    orphans: dict.new(),
  )
}

pub fn downgrade_voice_v4(voice: GuildVoice) -> GuildVoice {
  let state = voice.state
  v4.GuildVoice(
    state: v4.State(
      guild: state.guild,
      states: state.states,
      geo: state.geo,
      nonces: state.nonces,
      pending: downgrade_pending(state.pending),
      recent: state.recent,
      room_keys: state.room_keys,
      access: state.access,
      overrides: state.overrides,
      ticking: state.ticking,
      p2p_suspects: state.p2p_suspects,
      fetches: downgrade_fetches(state.fetches),
    ),
    registered: voice.registered,
    predecessor: voice.predecessor,
  )
  |> coerce
}

pub fn upgrade_voice_v4(voice: GuildVoice) -> Result(GuildVoice, Nil) {
  use
    old: v4.GuildVoiceV4(
      Option(Subject(VoiceRequest)),
      Option(Subject(Subject(VoiceRequest))),
    )
  <- result.try(checked(to_dynamic(voice), "guild_voice", v4.voice_arity))
  use state: v4.StateV4 <- result.try(checked(
    to_dynamic(old.state),
    "state",
    v4.state_arity,
  ))
  use <- bool.guard(!is_map(to_dynamic(state.fetches)), Error(Nil))
  Ok(GuildVoice(
    state: State(
      guild: state.guild,
      states: state.states,
      geo: state.geo,
      nonces: state.nonces,
      source_left: set.new(),
      pending: upgrade_pending(state.pending),
      recent: state.recent,
      room_keys: state.room_keys,
      access: state.access,
      overrides: state.overrides,
      ticking: state.ticking,
      p2p_suspects: state.p2p_suspects,
      fetches: upgrade_fetches(state.fetches),
      replaces: guild_state.no_replaces(),
      orphans: dict.new(),
    ),
    registered: old.registered,
    predecessor: old.predecessor,
  ))
}

pub fn downgrade_voice_v7(voice: GuildVoice) -> GuildVoice {
  let state = voice.state
  v7.GuildVoice(
    state: v7.State(
      guild: state.guild,
      states: state.states,
      geo: state.geo,
      nonces: state.nonces,
      source_left: state.source_left,
      pending: downgrade_pending(state.pending),
      recent: state.recent,
      room_keys: state.room_keys,
      access: state.access,
      overrides: state.overrides,
      ticking: state.ticking,
      p2p_suspects: state.p2p_suspects,
      fetches: downgrade_fetches(state.fetches),
      replaces: state.replaces,
    ),
    registered: voice.registered,
    predecessor: voice.predecessor,
  )
  |> coerce
}

pub fn upgrade_voice_v7(voice: GuildVoice) -> Result(GuildVoice, Nil) {
  use
    old: v7.GuildVoiceV7(
      Option(Subject(VoiceRequest)),
      Option(Subject(Subject(VoiceRequest))),
    )
  <- result.try(checked(to_dynamic(voice), "guild_voice", v7.voice_arity))
  use state: v7.StateV7 <- result.try(checked(
    to_dynamic(old.state),
    "state",
    v7.state_arity,
  ))
  Ok(GuildVoice(
    state: State(
      guild: state.guild,
      states: state.states,
      geo: state.geo,
      nonces: state.nonces,
      source_left: state.source_left,
      pending: upgrade_pending(state.pending),
      recent: state.recent,
      room_keys: state.room_keys,
      access: state.access,
      overrides: state.overrides,
      ticking: state.ticking,
      p2p_suspects: state.p2p_suspects,
      fetches: upgrade_fetches(state.fetches),
      replaces: state.replaces,
      orphans: dict.new(),
    ),
    registered: old.registered,
    predecessor: old.predecessor,
  ))
}

pub fn downgrade_voice_v10(voice: GuildVoice) -> GuildVoice {
  let state = voice.state
  v10.GuildVoice(
    state: v10.State(
      guild: state.guild,
      states: state.states,
      geo: state.geo,
      nonces: state.nonces,
      source_left: state.source_left,
      pending: downgrade_pending(state.pending),
      recent: state.recent,
      room_keys: state.room_keys,
      access: state.access,
      overrides: state.overrides,
      ticking: state.ticking,
      p2p_suspects: state.p2p_suspects,
      fetches: downgrade_fetches(state.fetches),
      replaces: state.replaces,
      orphans: state.orphans,
    ),
    registered: voice.registered,
    predecessor: voice.predecessor,
  )
  |> coerce
}

pub fn upgrade_voice_v10(voice: GuildVoice) -> Result(GuildVoice, Nil) {
  use
    old: v10.GuildVoiceV10(
      Option(Subject(VoiceRequest)),
      Option(Subject(Subject(VoiceRequest))),
    )
  <- result.try(checked(to_dynamic(voice), "guild_voice", v10.voice_arity))
  use state: v10.StateV10 <- result.try(checked(
    to_dynamic(old.state),
    "state",
    v10.state_arity,
  ))
  Ok(GuildVoice(
    state: State(
      guild: state.guild,
      states: state.states,
      geo: state.geo,
      nonces: state.nonces,
      source_left: state.source_left,
      pending: upgrade_pending(state.pending),
      recent: state.recent,
      room_keys: state.room_keys,
      access: state.access,
      overrides: state.overrides,
      ticking: state.ticking,
      p2p_suspects: state.p2p_suspects,
      fetches: upgrade_fetches(state.fetches),
      replaces: state.replaces,
      orphans: state.orphans,
    ),
    registered: old.registered,
    predecessor: old.predecessor,
  ))
}

fn downgrade_pending(
  pending: Store(guild_state.Pending),
) -> Store(v10.PendingV10) {
  store.to_list(pending)
  |> list.map(fn(pair) {
    let #(key, found) = pair
    #(
      key,
      v10.Pending(
        user: found.user,
        channel: found.channel,
        session_id: found.session_id,
        entry: found.entry,
        geo: found.geo,
        nonce: found.nonce,
        created_at: found.created_at,
        expires_at: found.expires_at,
        moved: found.moved,
      ),
    )
  })
  |> store.from_list
}

fn upgrade_pending(
  pending: Store(v10.PendingV10),
) -> Store(guild_state.Pending) {
  store.to_list(pending)
  |> list.map(fn(pair) {
    let #(key, found) = pair
    #(
      key,
      guild_state.Pending(
        user: found.user,
        channel: found.channel,
        session_id: found.session_id,
        entry: found.entry,
        geo: found.geo,
        nonce: found.nonce,
        created_at: found.created_at,
        expires_at: found.expires_at,
        moved: found.moved,
        sources: [],
      ),
    )
  })
  |> store.from_list
}

fn downgrade_fetches(
  fetches: dict.Dict(String, guild_state.Fetch),
) -> dict.Dict(String, v10.FetchV10) {
  dict.map_values(fetches, fn(_nonce, fetch) {
    v10.Fetch(
      job: downgrade_job_v10(fetch.job),
      request: fetch.request,
      started_at: fetch.started_at,
    )
  })
}

fn upgrade_fetches(
  fetches: dict.Dict(String, v10.FetchV10),
) -> dict.Dict(String, guild_state.Fetch) {
  dict.map_values(fetches, fn(_nonce, fetch) {
    guild_state.Fetch(
      job: upgrade_job_v10(fetch.job),
      request: fetch.request,
      started_at: fetch.started_at,
    )
  })
}

fn downgrade_job_v10(job: guild_state.Job) -> v10.JobV10 {
  case job {
    guild_state.JoinJob(
      update:,
      channel:,
      member:,
      keys:,
      perms:,
      nonce:,
      decision:,
      e2ee:,
    ) ->
      v10.JoinJob(
        update:,
        channel:,
        member:,
        keys:,
        perms:,
        nonce:,
        decision:,
        e2ee:,
      )
    guild_state.MoveJob(
      update:,
      channel:,
      member:,
      old:,
      perms:,
      nonce:,
      decision:,
      e2ee:,
    ) ->
      v10.MoveJob(
        update:,
        channel:,
        member:,
        old:,
        perms:,
        nonce:,
        decision:,
        e2ee:,
      )
    guild_state.ReissueJob(
      user:,
      channel:,
      session_id:,
      base:,
      geo:,
      nonce:,
      moved:,
      suppress:,
      restore:,
      sources: _,
    ) ->
      v10.ReissueJob(
        user:,
        channel:,
        session_id:,
        base:,
        geo:,
        nonce:,
        moved:,
        suppress:,
        restore:,
      )
  }
}

fn upgrade_job_v10(job: v10.JobV10) -> guild_state.Job {
  case job {
    v10.JoinJob(
      update:,
      channel:,
      member:,
      keys:,
      perms:,
      nonce:,
      decision:,
      e2ee:,
    ) ->
      guild_state.JoinJob(
        update:,
        channel:,
        member:,
        keys:,
        perms:,
        nonce:,
        decision:,
        e2ee:,
      )
    v10.MoveJob(
      update:,
      channel:,
      member:,
      old:,
      perms:,
      nonce:,
      decision:,
      e2ee:,
    ) ->
      guild_state.MoveJob(
        update:,
        channel:,
        member:,
        old:,
        perms:,
        nonce:,
        decision:,
        e2ee:,
      )
    v10.ReissueJob(
      user:,
      channel:,
      session_id:,
      base:,
      geo:,
      nonce:,
      moved:,
      suppress:,
      restore:,
    ) ->
      guild_state.ReissueJob(
        user:,
        channel:,
        session_id:,
        base:,
        geo:,
        nonce:,
        moved:,
        suppress:,
        restore:,
        sources: [],
      )
  }
}

pub fn downgrade_request_v10(request: VoiceRequest) -> VoiceRequest {
  let VoiceRequest(inner) = request
  case inner {
    guild_state.TokenReady(job:, result:) ->
      coerce(v10.VoiceRequest(v10.TokenReady(downgrade_job_v10(job), result)))
    _ -> request
  }
}

pub fn upgrade_request_v10(request: VoiceRequest) -> Result(VoiceRequest, Nil) {
  let value = to_dynamic(request)
  use <- bool.guard(!is_record(value, "voice_request", 1), Error(Nil))
  let inner = element(2, value)
  case is_record(inner, "token_ready", 2) {
    False -> Ok(request)
    True -> {
      let job = element(2, inner)
      case is_record(job, "reissue_job", v10.reissue_arity) {
        False -> Ok(request)
        True ->
          Ok(
            VoiceRequest(guild_state.TokenReady(
              upgrade_job_v10(coerce(job)),
              coerce(element(3, inner)),
            )),
          )
      }
    }
  }
}

pub fn without_orphans(request: VoiceRequest) -> Result(VoiceRequest, Nil) {
  let VoiceRequest(inner) = request
  case inner {
    guild_state.SessionClosed(session) ->
      update(session, client_update.empty())
      |> result.map(VoiceRequest)
      |> result.replace_error(Nil)
    _ -> Ok(request)
  }
}

pub fn needs_replace_epoch(request: VoiceRequest) -> Bool {
  let VoiceRequest(inner) = request
  case inner {
    guild_state.Rpc(call: guild_state.ReplaceServer(..), ..) -> True
    _ -> False
  }
}

fn upgrade_fetch(value: Dynamic) -> Result(guild_state.Fetch, Nil) {
  use old: v3.FetchV3 <- result.try(checked(value, "fetch", v3.fetch_arity))
  use job <- result.try(upgrade_job(to_dynamic(old.job)))
  use request <- result.map(upgrade_token_request(to_dynamic(old.request)))
  guild_state.Fetch(job:, request:, started_at: old.started_at)
}

fn downgrade_update(update: guild_state.Update) -> v3.UpdateV3 {
  v3.Update(
    session: update.session,
    channel: update.channel,
    connection_id: update.connection_id,
    flags: update.flags,
    viewer_keys: update.viewer_keys,
    geo: update.geo,
    e2ee_capable: update.e2ee_capable,
    bot: update.bot,
    p2p: update.p2p,
    country_code: update.country_code,
  )
}

fn upgrade_update(value: Dynamic) -> Result(guild_state.Update, Nil) {
  use old: v3.UpdateV3 <- result.map(checked(value, "update", v3.update_arity))
  guild_state.Update(
    session: old.session,
    channel: old.channel,
    connection_id: old.connection_id,
    flags: old.flags,
    viewer_keys: old.viewer_keys,
    geo: old.geo,
    e2ee_capable: old.e2ee_capable,
    bot: old.bot,
    p2p: old.p2p,
    country_code: old.country_code,
    fluxer_voice: False,
    client_os: None,
  )
}

fn downgrade_job(job: guild_state.Job) -> v3.JobV3 {
  case job {
    guild_state.JoinJob(
      update:,
      channel:,
      member:,
      keys:,
      perms:,
      nonce:,
      decision:,
      e2ee:,
    ) ->
      v3.JoinJob(
        update: downgrade_update(update),
        channel:,
        member:,
        keys:,
        perms:,
        nonce:,
        decision:,
        e2ee:,
      )
    guild_state.MoveJob(
      update:,
      channel:,
      member:,
      old:,
      perms:,
      nonce:,
      decision:,
      e2ee:,
    ) ->
      v3.MoveJob(
        update: downgrade_update(update),
        channel:,
        member:,
        old:,
        perms:,
        nonce:,
        decision:,
        e2ee:,
      )
    guild_state.ReissueJob(
      user:,
      channel:,
      session_id:,
      base:,
      geo:,
      nonce:,
      moved:,
      suppress:,
      restore: _,
      sources: _,
    ) ->
      v3.ReissueJob(
        user:,
        channel:,
        session_id:,
        base:,
        geo:,
        nonce:,
        moved:,
        suppress:,
      )
  }
}

fn upgrade_job(value: Dynamic) -> Result(guild_state.Job, Nil) {
  let job =
    ["join_job", "move_job", "reissue_job"]
    |> list.find_map(fn(tag) { checked(value, tag, v3.job_arity) })
  use old: v3.JobV3 <- result.try(job)
  case old {
    v3.JoinJob(
      update:,
      channel:,
      member:,
      keys:,
      perms:,
      nonce:,
      decision:,
      e2ee:,
    ) -> {
      use update <- result.map(upgrade_update(to_dynamic(update)))
      guild_state.JoinJob(
        update:,
        channel:,
        member:,
        keys:,
        perms:,
        nonce:,
        decision:,
        e2ee:,
      )
    }
    v3.MoveJob(
      update:,
      channel:,
      member:,
      old:,
      perms:,
      nonce:,
      decision:,
      e2ee:,
    ) -> {
      use update <- result.map(upgrade_update(to_dynamic(update)))
      guild_state.MoveJob(
        update:,
        channel:,
        member:,
        old:,
        perms:,
        nonce:,
        decision:,
        e2ee:,
      )
    }
    v3.ReissueJob(
      user:,
      channel:,
      session_id:,
      base:,
      geo:,
      nonce:,
      moved:,
      suppress:,
    ) ->
      Ok(
        guild_state.ReissueJob(
          user:,
          channel:,
          session_id:,
          base:,
          geo:,
          nonce:,
          moved:,
          suppress:,
          restore: None,
          sources: [],
        ),
      )
  }
}

fn downgrade_token_request(request: token.Request) -> v3.RequestV3 {
  v3.Request(
    guild: request.guild,
    channel: request.channel,
    user: request.user,
    connection_id: request.connection_id,
    geo: request.geo,
    permissions: request.permissions,
    nonce: request.nonce,
    region: request.region,
    decision: request.decision,
    country_code: request.country_code,
  )
}

fn upgrade_token_request(value: Dynamic) -> Result(token.Request, Nil) {
  use old: v3.RequestV3 <- result.map(checked(
    value,
    "request",
    v3.request_arity,
  ))
  token.Request(
    guild: old.guild,
    channel: old.channel,
    user: old.user,
    connection_id: old.connection_id,
    geo: old.geo,
    permissions: old.permissions,
    nonce: old.nonce,
    region: old.region,
    decision: old.decision,
    country_code: old.country_code,
    facts: None,
    client_os: None,
  )
}

pub fn downgrade_request(request: VoiceRequest) -> Result(VoiceRequest, Nil) {
  let VoiceRequest(inner) = request
  case inner {
    guild_state.ClientUpdate(update) ->
      Ok(legacy_request(v3.ClientUpdate(downgrade_update(update))))
    guild_state.SessionClosed(session) ->
      case update(session, client_update.empty()) {
        Ok(guild_state.ClientUpdate(update)) ->
          Ok(legacy_request(v3.ClientUpdate(downgrade_update(update))))
        _ -> Error(Nil)
      }
    guild_state.TokenReady(job:, result:) ->
      legacy_result(result)
      |> result.map(fn(found) {
        legacy_request(v3.TokenReady(downgrade_job(job), found))
      })
    guild_state.Rpc(..) -> rpc_for_peer(request)
    guild_state.Signal(..)
    | guild_state.CollectStates(..)
    | guild_state.Sweep
    | guild_state.P2pCheck
    | guild_state.CleanupAccess(..) -> Ok(request)
    guild_state.NodePresence(..) -> Error(Nil)
  }
}

pub fn rpc_for_peer(request: VoiceRequest) -> Result(VoiceRequest, Nil) {
  let VoiceRequest(inner) = request
  case inner {
    guild_state.Rpc(call:, reply:) ->
      guild_state.peer_call(call)
      |> result.map(fn(found) { VoiceRequest(guild_state.Rpc(found, reply)) })
    _ -> Ok(request)
  }
}

pub fn refuse_for_peer(request: VoiceRequest) -> Nil {
  let VoiceRequest(inner) = request
  case inner {
    guild_state.Rpc(reply: guild_state.ReplyTo(subject), ..) ->
      process.send(subject, Error(error.RpcFailed("peer_wire_epoch")))
    _ -> Nil
  }
}

pub fn from_any_peer(request: VoiceRequest) -> VoiceRequest {
  upgrade_request(request)
  |> result.try_recover(fn(_) { upgrade_request_v10(request) })
  |> result.unwrap(request)
}

fn legacy_request(message: v3.VoiceMessageV3) -> VoiceRequest {
  coerce(v3.VoiceRequest(message))
}

fn legacy_result(
  result: Result(token.Outcome, GatewayError),
) -> Result(Result(token.Outcome, GatewayError), Nil) {
  case result {
    Ok(token.Declined(reason)) -> legacy_result(Error(reason))
    Ok(token.Granted(_)) | Ok(token.GrantedP2p(_)) -> Ok(result)
    Ok(token.GrantedFluxerVoice(_)) -> Error(Nil)
    Error(error.VoiceAgeRestricted)
    | Error(error.VoiceEngineUnsupported)
    | Error(error.VoiceEngineUnsupportedBot)
    | Error(error.VoiceEngineUnavailable)
    | Error(error.VoiceNotConfigured)
    | Error(error.VoiceMoveEngineRefused) -> Ok(Error(error.VoiceTokenFailed))
    Error(_) -> Ok(result)
  }
}

pub fn upgrade_request(request: VoiceRequest) -> Result(VoiceRequest, Nil) {
  let value = to_dynamic(request)
  use <- bool.guard(!is_record(value, "voice_request", 1), Error(Nil))
  let inner = element(2, value)
  case
    is_record(inner, "client_update", 1),
    is_record(inner, "token_ready", 2)
  {
    True, _ ->
      upgrade_update(element(2, inner))
      |> result.map(fn(update) {
        VoiceRequest(guild_state.ClientUpdate(update))
      })
    _, True ->
      upgrade_job(element(2, inner))
      |> result.map(fn(job) {
        VoiceRequest(guild_state.TokenReady(job, coerce(element(3, inner))))
      })
    False, False -> Ok(rpc_from_peer(request))
  }
}

fn rpc_from_peer(request: VoiceRequest) -> VoiceRequest {
  let VoiceRequest(inner) = request
  case inner {
    guild_state.Rpc(call:, reply:) ->
      VoiceRequest(guild_state.Rpc(guild_state.from_peer(call), reply))
    _ -> request
  }
}

fn to_dynamic(value: a) -> Dynamic {
  coerce(value)
}
