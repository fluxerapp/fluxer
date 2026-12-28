// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import fluxer_gateway/config/rollout
import fluxer_gateway/core/channel.{type Channel}
import fluxer_gateway/core/error.{type GatewayError, type RpcError}
import fluxer_gateway/core/guild.{type GuildFacts}
import fluxer_gateway/core/id.{type ChannelId, type GuildId, type UserId}
import fluxer_gateway/core/member.{type Member}
import fluxer_gateway/core/permissions.{type Permissions}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/session.{type SessionRef}
import fluxer_gateway/core/voice_key.{type ConnectionId, type VoiceKey}
import fluxer_gateway/core/voice_state
import fluxer_gateway/perms
import fluxer_gateway/voice/age_gate
import fluxer_gateway/voice/api_work
import fluxer_gateway/voice/client_update.{type ViewerKeys}
import fluxer_gateway/voice/engine
import fluxer_gateway/voice/entry.{type Entry, type Flags}
import fluxer_gateway/voice/geo.{type Geo}
import fluxer_gateway/voice/p2p.{type Decision}
import fluxer_gateway/voice/persist
import fluxer_gateway/voice/store.{type Store}
import fluxer_gateway/voice/stream/model as stream
import fluxer_gateway/voice/token.{
  type Outcome, type Permissions as VoicePermissions,
}
import fluxer_gateway/voice/virtual_access.{type VirtualAccess}
import gleam/bool
import gleam/dict.{type Dict}
import gleam/dynamic/decode
import gleam/erlang/process.{type Subject}
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

pub type State {
  State(
    guild: GuildId,
    states: Store(Entry),
    geo: Dict(ConnectionId, Geo),
    nonces: Dict(ConnectionId, String),
    source_left: Set(ConnectionId),
    pending: Store(Pending),
    recent: Store(Recent),
    room_keys: Dict(ChannelId, String),
    access: VirtualAccess,
    overrides: Dict(UserId, VoiceOverride),
    ticking: Bool,
    p2p_suspects: Set(VoiceKey),
    fetches: Dict(String, Fetch),
    replaces: Replaces,
    orphans: Dict(ConnectionId, Int),
  )
}

pub type Replaces {
  Replaces(fences: Dict(ChannelId, Fence), active: Dict(String, Replace))
}

pub type Fence {
  Fence(epoch: Int, server_id: Option(String), raised_at: Int)
}

pub type Replace {
  Replace(
    connection_id: ConnectionId,
    channel: ChannelId,
    user: UserId,
    move_id: Option(String),
    epoch: Int,
  )
}

pub type Fetch {
  Fetch(job: Job, request: token.Request, started_at: Int)
}

pub type VoiceOverride {
  VoiceOverride(mute: Bool, deaf: Bool)
}

pub type Pending {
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
    sources: List(Source),
  )
}

pub type Source {
  Source(channel: ChannelId, connection_id: ConnectionId, nonce: Option(String))
}

pub type Recent {
  Recent(entry: Entry, geo: Geo, disconnected_at: Int)
}

pub type Ctx {
  Ctx(
    facts: GuildFacts,
    reader: perms.Reader,
    member: fn(UserId) -> Option(Member),
    channel: fn(ChannelId) -> Option(Channel),
    sessions_of: fn(UserId) -> List(String),
    adult: fn(UserId) -> Option(Bool),
    now_ms: Int,
    notify: fn(Request) -> Nil,
    notify_after: fn(Request, Int) -> Nil,
    stage: StageView,
    server_down: fn(String) -> Bool,
  )
}

pub type StageView {
  StageView(
    participants: fn(ChannelId) -> Int,
    max_video: Int,
    uncapped: fn(ChannelId) -> Bool,
  )
}

pub fn no_stage() -> StageView {
  StageView(participants: fn(_) { 0 }, max_video: 0, uncapped: fn(_) { False })
}

pub type Effect {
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
    joiner: Option(String),
  )
  ToSession(session: String, event: String, payload: RawJson)
  PingStream(session: String, key: String)
  ErrorTo(session: String, error: GatewayError)
}

pub fn stream_notice(notice: stream.Notice) -> Effect {
  case notice {
    stream.Notice(session:, event:, payload:) ->
      ToSession(session, event, payload)
    stream.AskServer(session:, key:) -> PingStream(session, key)
  }
}

pub type Step {
  Step(state: State, effects: List(Effect))
}

pub type Update {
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
    fluxer_voice: Bool,
    client_os: Option(engine.ClientOs),
  )
}

pub type ChannelTarget {
  Leave
  Join(ChannelId)
}

pub type Job {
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
    sources: List(Source),
  )
}

pub type Restore {
  Restore(channel: ChannelId, had_access: Bool, nonce: Option(String))
}

pub type RpcCall {
  MemberVoice(user: UserId, mute: Bool, deaf: Bool)
  DisconnectIfInChannel(
    user: UserId,
    channel: ChannelId,
    connection_id: Option(ConnectionId),
  )
  DisconnectIfInChannelBound(
    user: UserId,
    channel: ChannelId,
    connection_id: Option(ConnectionId),
    token_nonce: String,
  )
  Confirm(connection_id: Option(ConnectionId), nonce: Option(String))
  ChannelStates(channel: ChannelId)
  MoveMember(
    user: UserId,
    moderator: UserId,
    channel: Option(ChannelId),
    connection_id: Option(ConnectionId),
  )
  GetVoiceState(user: UserId)
  SwitchRegion(channel: ChannelId)
  Stage(call: StageCall)
  ReplaceServer(
    user: UserId,
    channel: ChannelId,
    connection_id: ConnectionId,
    move_id: Option(String),
    epoch: Int,
  )
  ClearStreams(
    user: UserId,
    channel: ChannelId,
    connection_id: ConnectionId,
    stream: Bool,
    video: Bool,
  )
  StreamOp(call: stream.StreamCall)
  ServerMoved(
    user: UserId,
    channel: ChannelId,
    connection_id: ConnectionId,
    region_id: String,
    server_id: String,
    epoch: Int,
  )
}

pub type StageCall {
  InstancePut(
    instance: RawJson,
    actor: Option(UserId),
    promote_actor: Bool,
    update_only: Bool,
  )
  InstanceRemove(
    channel: ChannelId,
    instance_id: Option(Int),
    reason: RemoveReason,
    disconnect_all: Bool,
  )
  StageUpdate(
    channel: ChannelId,
    target: UserId,
    actor: UserId,
    suppress: Option(Bool),
    request: RequestChange,
    actor_can_mute: Bool,
    actor_can_request: Bool,
    actor_is_moderator: Bool,
    target_is_bot: Bool,
  )
  ConfirmJoins(seen: List(Seen))
  LeftBatch(seen: List(Seen))
  SpeakerStates(channel: ChannelId)
  ReissueListeners(channel: ChannelId, server_id: String, limit: Int)
}

pub type RemoveReason {
  Deleted
  AutoClosed
  ChannelDeleted
}

pub type RequestChange {
  KeepRequest
  ClearRequest
  SetRequest(at: Int)
}

pub type Seen {
  Seen(
    user: UserId,
    connection: ConnectionId,
    room: Option(String),
    nonce: Option(String),
  )
}

pub type Replier {
  ReplyTo(Subject(Result(Json, RpcError)))
}

pub type Request {
  ClientUpdate(Update)
  Signal(session: SessionRef, channel: ChannelId, to: String, data: RawJson)
  TokenReady(job: Job, result: Result(Outcome, GatewayError))
  Rpc(call: RpcCall, reply: Replier)
  CollectStates(reply: Subject(List(Entry)))
  SessionClosed(session: SessionRef)
  Sweep
  P2pCheck
  CleanupAccess(users: List(UserId))
  NodePresence(connection: ConnectionId, held: Result(Bool, Nil))
}

pub fn new(guild: GuildId) -> State {
  State(
    guild:,
    states: store.new(),
    geo: dict.new(),
    nonces: dict.new(),
    source_left: set.new(),
    pending: store.new(),
    recent: store.new(),
    room_keys: dict.new(),
    access: virtual_access.new(),
    overrides: dict.new(),
    ticking: False,
    p2p_suspects: set.new(),
    fetches: dict.new(),
    replaces: no_replaces(),
    orphans: dict.new(),
  )
}

pub fn no_replaces() -> Replaces {
  Replaces(fences: dict.new(), active: dict.new())
}

pub fn job_nonce(job: Job) -> String {
  case job {
    JoinJob(nonce:, ..) | MoveJob(nonce:, ..) | ReissueJob(nonce:, ..) -> nonce
  }
}

pub fn with_nonce(job: Job, nonce: String) -> Job {
  case job {
    JoinJob(..) -> JoinJob(..job, nonce:)
    MoveJob(..) -> MoveJob(..job, nonce:)
    ReissueJob(..) -> ReissueJob(..job, nonce:)
  }
}

pub fn job_target(job: Job) -> #(UserId, ChannelId) {
  case job {
    JoinJob(update:, channel:, ..) | MoveJob(update:, channel:, ..) -> #(
      update.session.user,
      channel,
    )
    ReissueJob(user:, channel:, ..) -> #(user, channel)
  }
}

pub fn holds_transition(job: Job) -> Bool {
  case job {
    JoinJob(..) -> False
    MoveJob(..) | ReissueJob(..) -> True
  }
}

pub fn start_fetch(
  step: Step,
  ctx: Ctx,
  job: Job,
  request: token.Request,
) -> Step {
  spawn_fetch(ctx, job, request)
  map_state(step, fn(state) {
    State(
      ..state,
      fetches: dict.insert(
        state.fetches,
        job_nonce(job),
        Fetch(job:, request:, started_at: ctx.now_ms),
      ),
    )
  })
}

pub fn spawn_fetch(ctx: Ctx, job: Job, request: token.Request) -> Nil {
  let stage = is_stage(ctx, request.channel)
  let notify = ctx.notify
  api_work.spawn(fn() {
    let fetched = case job {
      ReissueJob(..) -> token.fetch_reissue(request, stage)
      JoinJob(..) | MoveJob(..) -> token.fetch(request, stage)
    }
    notify(TokenReady(job, fetched))
  })
}

pub fn transition_in_use(
  state: State,
  user: UserId,
  channel: ChannelId,
) -> Bool {
  let target = #(user, channel)
  list.any(store.values(state.pending), fn(pending) {
    #(pending.user, pending.channel) == target
  })
  || list.any(dict.values(state.fetches), fn(fetch) {
    holds_transition(fetch.job) && job_target(fetch.job) == target
  })
}

pub fn transition_in_use_besides(
  state: State,
  user: UserId,
  channel: ChannelId,
  connection_id: ConnectionId,
) -> Bool {
  State(..state, pending: store.delete_connection(state.pending, connection_id))
  |> transition_in_use(user, channel)
}

pub fn start(state: State) -> Step {
  Step(state, [])
}

pub fn emit(step: Step, effect: Effect) -> Step {
  Step(..step, effects: [effect, ..step.effects])
}

pub fn map_state(step: Step, f: fn(State) -> State) -> Step {
  Step(..step, state: f(step.state))
}

pub fn geo_of(state: State, connection_id: ConnectionId) -> Geo {
  dict.get(state.geo, connection_id) |> result.unwrap(geo.unknown())
}

pub fn place(state: State, value: Entry, at: Geo) -> State {
  case entry.key(value) {
    Error(Nil) -> state
    Ok(key) -> {
      let connection_id = voice_key.connection(key)
      let located = case geo.is_known(at) {
        True -> dict.insert(state.geo, connection_id, at)
        False -> dict.delete(state.geo, connection_id)
      }
      State(..state, states: store.put(state.states, key, value), geo: located)
    }
  }
}

pub fn put_entry(state: State, value: Entry) -> State {
  case entry.key(value) {
    Ok(key) -> State(..state, states: store.put(state.states, key, value))
    Error(Nil) -> state
  }
}

pub fn pending_key(pending: Pending) -> VoiceKey {
  voice_key.new(
    channel: pending.channel,
    user: pending.user,
    connection: entry.connection_id(pending.entry),
  )
}

pub fn connected(
  state: State,
  connection_id: ConnectionId,
) -> Result(Entry, Nil) {
  store.by_connection(state.states, connection_id)
  |> result.map(fn(pair) { pair.1 })
}

pub fn pending_of(
  state: State,
  connection_id: ConnectionId,
) -> Result(Pending, Nil) {
  store.by_connection(state.pending, connection_id)
  |> result.map(fn(pair) { pair.1 })
}

pub fn reindex(state: State) -> State {
  State(
    ..state,
    states: store.reindex(state.states),
    pending: store.reindex(state.pending),
    recent: store.reindex(state.recent),
  )
}

pub fn drop_retired_flags(state: State) -> State {
  State(
    ..state,
    states: store.map_values(state.states, fn(_key, found) {
      entry.drop_retired_flags(found)
    }),
    pending: store.map_values(state.pending, fn(_key, found) {
      Pending(..found, entry: entry.drop_retired_flags(found.entry))
    }),
    recent: store.map_values(state.recent, fn(_key, found) {
      Recent(..found, entry: entry.drop_retired_flags(found.entry))
    }),
  )
}

pub fn entries(state: State) -> List(Entry) {
  store.values(state.states)
}

pub fn channel_entries(state: State, channel: ChannelId) -> List(Entry) {
  store.in_channel(state.states, channel)
  |> list.map(fn(pair) { pair.1 })
}

pub fn room_entries(state: State, channel: ChannelId) -> List(Entry) {
  state.pending
  |> store.in_channel(channel)
  |> list.filter_map(fn(pair) {
    let value = { pair.1 }.entry
    case
      store.key_of(state.states, entry.connection_id(value))
      |> result.map(voice_key.channel)
    {
      Ok(held) if held == channel -> Error(Nil)
      _ -> Ok(value)
    }
  })
  |> list.append(channel_entries(state, channel), _)
}

pub fn activation_violation(
  state: State,
  value: Entry,
) -> Result(Nil, GatewayError) {
  case entry.channel(value) {
    Some(channel) -> {
      let conn = entry.connection_id(value)
      [
        value,
        ..channel_entries(state, channel)
        |> list.filter(fn(other) { entry.connection_id(other) != conn })
      ]
      |> engine.invariant_violation
    }
    None -> Ok(Nil)
  }
}

pub fn nonce_of(state: State, value: Entry) -> Option(String) {
  case entry.is_fluxer_voice(value) {
    True ->
      dict.get(state.nonces, entry.connection_id(value)) |> option.from_result
    False -> None
  }
}

pub fn disconnect_if_in_channel(
  user: UserId,
  channel: ChannelId,
  connection_id: Option(ConnectionId),
  token_nonce: Option(String),
) -> RpcCall {
  case token_nonce {
    Some(nonce) if nonce != "" ->
      DisconnectIfInChannelBound(user, channel, connection_id, nonce)
    _ -> DisconnectIfInChannel(user, channel, connection_id)
  }
}

const peer_seen_size = 4

@external(erlang, "erlang", "tuple_size")
fn seen_size(seen: Seen) -> Int

@external(erlang, "erlang", "append_element")
fn append_seen_field(seen: Seen, value: a) -> Seen

fn seen_from_peer(seen: Seen) -> Seen {
  case seen_size(seen) == peer_seen_size {
    True -> append_seen_field(seen, None)
    False -> seen
  }
}

pub fn from_peer(call: RpcCall) -> RpcCall {
  case call {
    Stage(ConfirmJoins(seen)) ->
      Stage(ConfirmJoins(list.map(seen, seen_from_peer)))
    Stage(LeftBatch(seen)) -> Stage(LeftBatch(list.map(seen, seen_from_peer)))
    _ -> call
  }
}

pub fn peer_call(call: RpcCall) -> Result(RpcCall, Nil) {
  case call {
    ClearStreams(..)
    | StreamOp(..)
    | ServerMoved(..)
    | ReplaceServer(..)
    | Stage(ReissueListeners(..)) -> Error(Nil)
    _ -> Ok(unbound(call))
  }
}

pub fn unbound(call: RpcCall) -> RpcCall {
  case call {
    DisconnectIfInChannelBound(user, channel, connection_id, _) ->
      DisconnectIfInChannel(user, channel, connection_id)
    _ -> call
  }
}

pub fn stale_nonce(bound: Option(String), event: Option(String)) -> Bool {
  case bound, event {
    Some(held), Some(seen) -> held != seen
    _, _ -> False
  }
}

pub fn pending_lapsed(pending: Pending, now: Int) -> Bool {
  let grace = case entry.is_fluxer_voice(pending.entry) {
    True -> durations.voice().connection_pending_grace_ms
    False -> 0
  }
  now >= pending.expires_at + grace
}

pub fn pending_nonce(pending: Pending) -> Option(String) {
  case entry.is_fluxer_voice(pending.entry) {
    True -> pending.nonce
    False -> None
  }
}

pub fn bind_nonce(state: State, pending: Pending) -> State {
  let conn = entry.connection_id(pending.entry)
  let nonces = case pending_nonce(pending) {
    Some(nonce) if nonce != "" -> dict.insert(state.nonces, conn, nonce)
    _ -> dict.delete(state.nonces, conn)
  }
  State(..state, nonces:, source_left: set.delete(state.source_left, conn))
}

pub fn orphan(
  state: State,
  connections: List(ConnectionId),
  until: Int,
) -> State {
  let orphans =
    list.fold(connections, state.orphans, fn(acc, conn) {
      dict.insert(acc, conn, until)
    })
  State(..state, orphans:)
}

pub fn adopt_orphan(state: State, conn: ConnectionId) -> State {
  case dict.has_key(state.orphans, conn) {
    True -> State(..state, orphans: dict.delete(state.orphans, conn))
    False -> state
  }
}

pub fn rebind_session(
  state: State,
  conn: ConnectionId,
  from: Option(String),
  to: Option(String),
) -> State {
  let fetches =
    dict.map_values(state.fetches, fn(_nonce, fetch) {
      case fetch.job {
        ReissueJob(session_id:, base:, ..) as job ->
          case session_id == from && entry.connection_id(base) == conn {
            True ->
              Fetch(
                ..fetch,
                job: ReissueJob(
                  ..job,
                  session_id: to,
                  base: entry.with_session(base, to),
                ),
              )
            False -> fetch
          }
        _ -> fetch
      }
    })
  let pending =
    store.map_values(state.pending, fn(key, found) {
      case voice_key.connection(key) == conn && found.session_id == from {
        True ->
          Pending(
            ..found,
            session_id: to,
            entry: entry.with_session(found.entry, to),
          )
        False -> found
      }
    })
  State(..state, fetches:, pending:)
}

pub fn expired_orphans(state: State, now: Int) -> List(ConnectionId) {
  dict.fold(state.orphans, [], fn(acc, conn, until) {
    case until <= now {
      True -> [conn, ..acc]
      False -> acc
    }
  })
}

pub fn mark_source_left(state: State, conn: ConnectionId) -> State {
  State(..state, source_left: set.insert(state.source_left, conn))
}

pub fn forget_source_left(
  state: State,
  connections: List(ConnectionId),
) -> State {
  case set.is_empty(state.source_left) {
    True -> state
    False ->
      State(..state, source_left: set.drop(state.source_left, connections))
  }
}

pub fn source_left_states(
  state: State,
  connections: List(ConnectionId),
) -> List(#(VoiceKey, Entry)) {
  list.filter_map(connections, fn(conn) {
    case set.contains(state.source_left, conn) {
      True -> store.by_connection(state.states, conn)
      False -> Error(Nil)
    }
  })
}

pub fn release_nonces(state: State, connections: List(ConnectionId)) -> State {
  let gone =
    list.filter(connections, fn(conn) {
      dict.has_key(state.nonces, conn) && !holds_connection(state, conn)
    })
  case gone {
    [] -> state
    _ -> State(..state, nonces: dict.drop(state.nonces, gone))
  }
}

pub fn retain_nonces(state: State) -> State {
  State(
    ..state,
    nonces: dict.filter(state.nonces, fn(conn, _nonce) {
      holds_connection(state, conn)
    }),
  )
}

fn holds_connection(state: State, conn: ConnectionId) -> Bool {
  store.has_connection(state.states, conn)
  || store.has_connection(state.pending, conn)
  || store.has_connection(state.recent, conn)
}

pub fn user_entries(state: State, user: UserId) -> List(#(VoiceKey, Entry)) {
  store.of_user(state.states, user)
}

pub fn send_error(step: Step, session: String, reason: GatewayError) -> Step {
  case engine.reports_rejection(reason) {
    True -> emit(step, ErrorTo(session, reason))
    False -> step
  }
}

pub fn send_rejoin_refusal(
  step: Step,
  session: String,
  reason: GatewayError,
) -> Step {
  emit(step, ErrorTo(session, reason))
}

pub fn broadcast(
  step: Step,
  value: Entry,
  old_channel: Option(ChannelId),
) -> Step {
  let target = option.or(entry.channel(value), old_channel)
  let payload = entry.to_raw(value, entry.Broadcast)
  let step = case target {
    Some(_) ->
      emit(step, Broadcast("VOICE_STATE_UPDATE", payload, target, value))
    None -> step
  }
  persist(step.state.guild, value, payload)
  step
}

fn joins_fresh(state: State, pending: Pending) -> Bool {
  entry.is_fluxer_voice(pending.entry)
  && !pending.moved
  && !store.has_connection(state.states, entry.connection_id(pending.entry))
}

fn to_joiner(step: Step, pending: Pending, payload: RawJson) -> Step {
  case pending.session_id {
    Some(session) ->
      emit(step, ToSession(session, "VOICE_STATE_UPDATE", payload))
    None -> step
  }
}

pub fn announce_join(step: Step, ctx: Ctx, pending: Pending) -> Step {
  use <- bool.guard(!joins_fresh(step.state, pending), step)
  let payload = entry.to_raw(pending.entry, entry.Broadcast)
  case is_stage(ctx, pending.channel) {
    True -> step
    False ->
      emit(
        step,
        JoinBroadcast(
          payload:,
          channel: pending.channel,
          source: pending.entry,
          joiner: pending.session_id,
        ),
      )
  }
  |> to_joiner(pending, payload)
}

pub fn reannounce_join(step: Step, ctx: Ctx, pending: Pending) -> Step {
  use <- bool.guard(!joins_fresh(step.state, pending), step)
  let payload = entry.to_raw(pending.entry, entry.Broadcast)
  case is_stage(ctx, pending.channel) {
    True -> to_joiner(step, pending, payload)
    False ->
      emit(
        step,
        Broadcast(
          "VOICE_STATE_UPDATE",
          payload,
          Some(pending.channel),
          pending.entry,
        ),
      )
  }
}

pub fn retract_join(step: Step, ctx: Ctx, pending: Pending) -> Step {
  let gone = entry.disconnected(pending.entry)
  retract(step, ctx, pending, gone, entry.to_raw(gone, entry.Broadcast))
}

pub fn expire_join(step: Step, ctx: Ctx, pending: Pending) -> Step {
  let gone = entry.disconnected(pending.entry)
  retract(step, ctx, pending, gone, entry.expired_raw(gone))
}

fn retract(
  step: Step,
  ctx: Ctx,
  pending: Pending,
  gone: Entry,
  payload: RawJson,
) -> Step {
  use <- bool.guard(!joins_fresh(step.state, pending), step)
  case is_stage(ctx, pending.channel) {
    True -> to_joiner(step, pending, payload)
    False ->
      emit(
        step,
        Broadcast("VOICE_STATE_UPDATE", payload, Some(pending.channel), gone),
      )
  }
}

pub fn joining_entries(state: State) -> List(Entry) {
  state.pending
  |> store.values
  |> list.filter_map(fn(pending) {
    case joins_fresh(state, pending) {
      True -> Ok(pending.entry)
      False -> Error(Nil)
    }
  })
}

pub fn record(step: Step, value: Entry) -> Step {
  persist(step.state.guild, value, entry.to_raw(value, entry.Broadcast))
  step
}

pub fn broadcast_to_participants(
  step: Step,
  value: Entry,
  channel: ChannelId,
) -> Step {
  let payload = entry.to_raw(value, entry.Broadcast)
  let step =
    emit(
      step,
      ParticipantsBroadcast("VOICE_STATE_UPDATE", payload, channel, value),
    )
  persist(step.state.guild, value, payload)
  step
}

pub fn broadcast_move(
  step: Step,
  moved: Entry,
  old_channel: Option(ChannelId),
) -> Step {
  let payload = entry.to_raw(moved, entry.Broadcast)
  let step = case old_channel, entry.channel(moved) {
    Some(from), Some(to) if from != to ->
      emit(
        step,
        BroadcastMove(
          "VOICE_STATE_UPDATE",
          payload,
          entry.to_raw(entry.disconnected(moved), entry.Broadcast),
          from,
          to,
          moved,
        ),
      )
    _, Some(to) ->
      emit(step, Broadcast("VOICE_STATE_UPDATE", payload, Some(to), moved))
    Some(from), None ->
      emit(
        step,
        Broadcast(
          "VOICE_STATE_UPDATE",
          entry.to_raw(entry.disconnected(moved), entry.Broadcast),
          Some(from),
          entry.disconnected(moved),
        ),
      )
    None, None -> step
  }
  persist(step.state.guild, moved, payload)
  step
}

pub fn broadcast_disconnects(
  step: Step,
  removed: List(#(VoiceKey, Entry)),
) -> Step {
  list.fold(removed, step, fn(acc, pair) {
    broadcast(acc, entry.disconnected(pair.1), entry.channel(pair.1))
  })
}

fn persist(guild: GuildId, value: Entry, broadcast: RawJson) -> Nil {
  let connection = entry.connection_id(value)
  let #(kind, fields) = persist_request(guild, value, broadcast)
  case entry.is_fluxer_voice(value) {
    True -> persist.write(guild, connection, kind, fields)
    False -> {
      process.spawn_unlinked(fn() { token.api_send_once(kind, fields) })
      Nil
    }
  }
}

pub fn persist_request(
  guild: GuildId,
  value: Entry,
  broadcast: RawJson,
) -> #(String, List(#(String, Json))) {
  let guild_id = case voice_state.guild(entry.state(value)) == Some(guild) {
    True -> entry.guild_json(value)
    False -> id.json(id.guild_id_to_int(guild))
  }
  let stored = case entry.is_fluxer_voice(value) {
    True -> entry.persisted_from(value, broadcast)
    False -> entry.external_from(value, broadcast)
  }
  case entry.channel(value) {
    None -> #("voice_state_remove", [
      #("guild_id", guild_id),
      #("connection_id", voice_key.connection_json(entry.connection_id(value))),
    ])
    Some(_) -> #("voice_state_upsert", [
      #("guild_id", guild_id),
      #("voice_state", stored),
    ])
  }
}

pub fn spawn_presence_check(
  ctx: Ctx,
  guild: GuildId,
  values: List(Entry),
) -> Nil {
  let asked =
    list.filter_map(values, fn(value) {
      use channel <- result.map(option.to_result(entry.channel(value), Nil))
      let connection = entry.connection_id(value)
      #(
        connection,
        json.object([
          #("channel_id", id.channel_json(channel)),
          #("user_id", id.user_json(entry.user(value))),
          #("connection_id", voice_key.connection_json(connection)),
        ]),
      )
    })
  case asked {
    [] -> Nil
    _ -> {
      let notify = ctx.notify
      let fields = [
        #("guild_id", id.guild_json(guild)),
        #(
          "connections",
          json.preprocessed_array(list.map(asked, fn(pair) { pair.1 })),
        ),
      ]
      api_work.spawn(fn() {
        let answers = case
          token.api_read(
            "voice_participants_present",
            fields,
            decode.at(["present"], decode.list(presence_answer())),
          )
        {
          Ok(Ok(found)) -> dict.from_list(found)
          _ -> dict.new()
        }
        list.each(asked, fn(pair) {
          let held = case dict.get(answers, pair.0) {
            Ok(Some(held)) -> Ok(held)
            _ -> Error(Nil)
          }
          notify(NodePresence(pair.0, held))
        })
      })
    }
  }
}

fn presence_answer() -> decode.Decoder(#(ConnectionId, Option(Bool))) {
  use connection <- decode.field("connection_id", voice_key.decoder())
  use present <- decode.field("present", decode.optional(decode.bool))
  decode.success(#(connection, present))
}

pub fn force_disconnect(
  guild: Option(GuildId),
  channel: ChannelId,
  user: UserId,
  connection_id: ConnectionId,
) -> Result(Nil, Nil) {
  force_disconnect_bound(guild, channel, user, connection_id, None)
}

pub fn force_disconnect_bound(
  guild: Option(GuildId),
  channel: ChannelId,
  user: UserId,
  connection_id: ConnectionId,
  nonce: Option(String),
) -> Result(Nil, Nil) {
  token.api_send(
    "voice_force_disconnect_participant",
    force_disconnect_fields(guild, channel, user, connection_id, nonce),
  )
  |> result.replace_error(Nil)
}

pub fn force_disconnect_fields(
  guild: Option(GuildId),
  channel: ChannelId,
  user: UserId,
  connection_id: ConnectionId,
  nonce: Option(String),
) -> List(#(String, Json)) {
  let base = [
    #("channel_id", id.channel_json(channel)),
    #("user_id", id.user_json(user)),
    #("connection_id", voice_key.connection_json(connection_id)),
  ]
  let with_guild = case guild {
    Some(guild) -> [#("guild_id", id.guild_json(guild)), ..base]
    None -> base
  }
  case nonce {
    Some(nonce) if nonce != "" ->
      list.append(with_guild, [#("token_nonce", json.string(nonce))])
    _ -> with_guild
  }
}

pub fn spawn_force_disconnect_bound(
  guild: GuildId,
  value: Entry,
  nonce: Option(String),
) -> Nil {
  case entry.channel(value) {
    Some(channel) ->
      spawn_force_disconnect_participant(
        guild,
        channel,
        entry.user(value),
        entry.connection_id(value),
        nonce,
      )
    None -> Nil
  }
}

pub fn force_disconnect_expired(
  guild: Option(GuildId),
  channel: ChannelId,
  user: UserId,
  connection_id: ConnectionId,
  nonce: Option(String),
) -> Result(Nil, Nil) {
  token.api_send(
    "voice_force_disconnect_participant",
    list.append(
      force_disconnect_fields(guild, channel, user, connection_id, nonce),
      [#("reason", json.string(session_expired_reason))],
    ),
  )
  |> result.replace_error(Nil)
}

pub fn spawn_force_disconnect_expired(
  guild: Option(GuildId),
  value: Entry,
  nonce: Option(String),
) -> Nil {
  case entry.channel(value) {
    Some(channel) ->
      api_work.spawn(fn() {
        force_disconnect_expired(
          guild,
          channel,
          entry.user(value),
          entry.connection_id(value),
          nonce,
        )
      })
    None -> Nil
  }
}

pub const session_expired_reason = "session_expired"

pub const moved_reason = "moved"

pub fn spawn_evict_sources(
  guild: GuildId,
  user: UserId,
  sources: List(Source),
  moved: Bool,
) -> Nil {
  let reason = case moved {
    True -> [#("reason", json.string(moved_reason))]
    False -> []
  }
  list.each(sources, fn(source) {
    let fields =
      list.append(
        force_disconnect_fields(
          Some(guild),
          source.channel,
          user,
          source.connection_id,
          source.nonce,
        ),
        reason,
      )
    api_work.spawn(fn() {
      token.api_send("voice_force_disconnect_participant", fields)
    })
  })
}

pub fn spawn_force_disconnect_participant(
  guild: GuildId,
  channel: ChannelId,
  user: UserId,
  connection_id: ConnectionId,
  nonce: Option(String),
) -> Nil {
  api_work.spawn(fn() {
    force_disconnect_bound(Some(guild), channel, user, connection_id, nonce)
  })
}

pub fn permissions_of(
  ctx: Ctx,
  user: UserId,
  channel: ChannelId,
) -> Permissions {
  perms.permissions(ctx.reader, user, perms.ChannelScope(channel))
  |> result.unwrap(permissions.none())
}

pub fn can_view_and_connect(
  ctx: Ctx,
  user: UserId,
  channel: ChannelId,
) -> Bool {
  let bits = permissions_of(ctx, user, channel)
  permissions.has(bits, permissions.ViewChannel)
  && permissions.has(bits, permissions.Connect)
}

pub fn has_base_access(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel: ChannelId,
) -> Bool {
  !is_timed_out(ctx, user)
  && {
    virtual_access.has_voice_access(state.access, user, channel)
    || can_view_and_connect(ctx, user, channel)
  }
}

pub fn is_minor(ctx: Ctx, value: Entry) -> Bool {
  case ctx.adult(entry.user(value)) {
    Some(adult) -> !adult
    None -> entry.is_minor(value)
  }
}

pub fn age_refused(ctx: Ctx, value: Entry, channel: ChannelId) -> Bool {
  entry.is_fluxer_voice(value)
  && is_minor(ctx, value)
  && age_gate.restricted(ctx.facts, ctx.channel, channel)
}

pub fn known_minor(ctx: Ctx, value: Entry) -> Entry {
  case ctx.adult(entry.user(value)) {
    Some(adult) -> entry.set_minor(value, !adult)
    None -> value
  }
}

pub fn user_minor(ctx: Ctx, user: UserId) -> Bool {
  ctx.adult(user) == Some(False)
}

pub fn v2_rules(value: Entry) -> Bool {
  rollout.fluxer_voice_enabled() || entry.is_fluxer_voice(value)
}

pub fn is_timed_out(ctx: Ctx, user: UserId) -> Bool {
  case ctx.member(user) {
    Some(value) -> member.is_timed_out(value, now_ms: ctx.now_ms)
    None -> False
  }
}

pub fn voice_permissions(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel: ChannelId,
) -> VoicePermissions {
  permissions_in(ctx, state, user, channel, False)
}

pub fn join_permissions(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel: ChannelId,
  capable: Bool,
) -> VoicePermissions {
  permissions_in(ctx, state, user, channel, capable)
}

fn permissions_in(
  ctx: Ctx,
  state: State,
  user: UserId,
  channel: ChannelId,
  capable: Bool,
) -> VoicePermissions {
  let bits = permissions_of(ctx, user, channel)
  let admin = permissions.has(bits, permissions.Administrator)
  let virtual = virtual_access.has_voice_access(state.access, user, channel)
  case is_stage(ctx, channel) {
    True -> {
      let can_speak = !is_timed_out(ctx, user)
      let can_stream =
        can_speak
        && { admin || permissions.has(bits, permissions.Stream) || virtual }
        && {
          ctx.stage.uncapped(channel)
          || ctx.stage.participants(channel) <= ctx.stage.max_video
        }
      token.Permissions(can_speak:, can_stream:, can_video: can_stream)
    }
    False -> {
      let can_speak =
        !afk_muted(ctx, state, channel, capable)
        && { admin || permissions.has(bits, permissions.Speak) || virtual }
      let can_stream =
        admin || permissions.has(bits, permissions.Stream) || virtual
      token.Permissions(can_speak:, can_stream:, can_video: can_stream)
    }
  }
}

fn afk_muted(
  ctx: Ctx,
  state: State,
  channel: ChannelId,
  capable: Bool,
) -> Bool {
  guild.afk_channel(ctx.facts) == Some(channel)
  && case engine.room_engine(room_entries(state, channel)) {
    engine.FluxerVoiceRoom -> True
    engine.Empty -> capable && rollout.fluxer_voice_enabled()
    engine.Other | engine.Mixed -> False
  }
}

pub fn is_stage(ctx: Ctx, channel: ChannelId) -> Bool {
  case ctx.channel(channel) {
    Some(value) -> channel.is_stage(value)
    None -> False
  }
}

pub fn apply_permissions(flags: Flags, granted: VoicePermissions) -> Flags {
  entry.Flags(
    ..flags,
    suppress: !granted.can_speak,
    self_stream: granted.can_stream && flags.self_stream,
    self_video: granted.can_video && flags.self_video,
  )
}

pub fn member_mute_deaf(state: State, value: Member) -> #(Bool, Bool) {
  case dict.get(state.overrides, member.user_id(value)) {
    Ok(VoiceOverride(mute:, deaf:)) -> #(mute, deaf)
    Error(Nil) -> #(
      entry.member_flag(member.wire(value), "mute"),
      entry.member_flag(member.wire(value), "deaf"),
    )
  }
}

pub fn member_voice(state: State, ctx: Ctx, value: Entry) -> Entry {
  case ctx.member(entry.user(value)) {
    None -> value
    Some(found) -> {
      let #(mute, deaf) = member_mute_deaf(state, found)
      case
        entry.has(value, voice_state.Mute) == mute
        && entry.has(value, voice_state.Deaf) == deaf
      {
        True -> value
        False -> set_member_voice(value, mute, deaf)
      }
    }
  }
}

pub fn set_member_voice(value: Entry, mute: Bool, deaf: Bool) -> Entry {
  value
  |> entry.set_member(
    option.map(entry.member(value), fn(raw) {
      entry.patch_member(raw, mute, deaf)
    }),
  )
  |> entry.set_flag(voice_state.Mute, mute)
  |> entry.set_flag(voice_state.Deaf, deaf)
}

pub fn member_raw(state: State, value: Member) -> RawJson {
  case dict.get(state.overrides, member.user_id(value)) {
    Ok(VoiceOverride(mute:, deaf:)) ->
      entry.patch_member(member.wire(value), mute, deaf)
    Error(Nil) -> member.wire(value)
  }
}

pub type ChannelFacts {
  ChannelFacts(
    user_limit: Int,
    connection_limit: Int,
    rtc_p2p: Bool,
    is_voice: Bool,
    is_stage: Bool,
  )
}

pub fn channel_facts(value: Channel) -> ChannelFacts {
  let limits = channel.voice(value)
  let is_stage = channel.is_stage(value)
  ChannelFacts(
    user_limit: limits.user_limit,
    connection_limit: case is_stage {
      True -> 1
      False -> limits.connection_limit
    },
    rtc_p2p: limits.rtc_p2p && !is_stage,
    is_voice: channel.is_voice_like(channel.kind(value)),
    is_stage:,
  )
}

pub fn pinned(ctx: Ctx, channel: ChannelId) -> Bool {
  case ctx.channel(channel) {
    Some(value) -> channel_facts(value).rtc_p2p
    None -> False
  }
}

pub fn join_decision_for(
  state: State,
  ctx: Ctx,
  agreed: Bool,
  channel: ChannelId,
  user: UserId,
  session: String,
  fluxer_voice: Bool,
) -> Decision {
  let entries = channel_entries(state, channel)
  let mesh =
    fluxer_voice
    && rollout.fluxer_voice_mesh_guild(
      guild.id(ctx.facts),
      guild.features(ctx.facts),
    )
    && pinned(ctx, channel)
    && list.all(entries, entry.is_fluxer_voice)
  case mesh {
    False -> join_decision(state, agreed, channel)
    True ->
      p2p.v2_mesh_decision(
        agreed:,
        others: room_entries(state, channel)
          |> list.filter(fn(value) {
            entry.user(value) != user
            || held_elsewhere(state, ctx, value, session)
          })
          |> list.length,
      )
  }
}

pub fn join_decision(
  state: State,
  agreed: Bool,
  channel: ChannelId,
) -> Decision {
  let pending =
    state.pending
    |> store.in_channel(channel)
    |> list.is_empty
    |> bool.negate
  p2p.join_decision(agreed:, states: channel_entries(state, channel), pending:)
}

pub fn session_text(ref: SessionRef) -> String {
  session.session_id_to_string(ref.id)
}

pub fn held_elsewhere(
  state: State,
  ctx: Ctx,
  value: Entry,
  session: String,
) -> Bool {
  case entry.session_id(value) {
    Some(owner) ->
      owner != session
      && !dict.has_key(state.orphans, entry.connection_id(value))
      && list.contains(ctx.sessions_of(entry.user(value)), owner)
    None -> False
  }
}
