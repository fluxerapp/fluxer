// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/voice/engine.{type RoomEngine, type VoiceClient}
import fluxer_gateway/voice/geo.{type Geo}
import fluxer_gateway/voice/stage/fifo.{type Fifo}
import fluxer_gateway/voice/stage/ranking.{type Ranking}
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

pub type Instance {
  Instance(id: Int, channel: ChannelId, topic: String, raw: RawJson)
}

pub type Request {
  NoRequest
  Raised(at: Int)
  Invited(at: Int)
}

pub type Phase {
  Queued
  Issued(expires_at: Int)
  Confirmed
}

pub type Listener {
  Listener(
    user: UserId,
    connection: ConnectionId,
    session: String,
    nonce: String,
    geo: Geo,
    room: Option(String),
    shard: Option(String),
    region_id: Option(String),
    server_id: Option(String),
    joined_at: Int,
    request: Request,
    self_mute: Bool,
    self_deaf: Bool,
    is_mobile: Bool,
    mute: Bool,
    deaf: Bool,
    phase: Phase,
    moderator: Bool,
    version: Int,
    client: VoiceClient,
    fluxer_voice: Bool,
    minor: Bool,
  )
}

pub type Counts {
  Counts(listeners: Int, speakers: Int, requests: Int, video: Bool)
}

pub type Bucket {
  Bucket(tokens: Int, at: Int)
}

pub type Ticket {
  Ticket(number: Int, expires_at: Int)
}

pub type Line {
  Line(
    issued: Int,
    served: Int,
    credit: Int,
    at: Int,
    swept_at: Int,
    tickets: Dict(UserId, Ticket),
  )
}

pub fn new_line(now: Int) -> Line {
  Line(
    issued: 0,
    served: 0,
    credit: 0,
    at: now,
    swept_at: now,
    tickets: dict.new(),
  )
}

pub type Window {
  Window(
    user: UserId,
    start: Int,
    end: Int,
    sent: Option(List(#(ConnectionId, Int))),
  )
}

pub type Audience {
  Audience(
    listeners: Dict(ConnectionId, Listener),
    by_user: Dict(UserId, ConnectionId),
    confirmed: Int,
    hands: Int,
    invites: Int,
    shards: Dict(String, Int),
    last_speaker_at: Int,
    bucket: Bucket,
    line: Line,
    queue: List(ConnectionId),
    sent: Counts,
    passive_sent: Counts,
    subscribers: Dict(String, List(Window)),
    list_count: Int,
    list_dirty: Bool,
    moderator_dirty: Dict(ConnectionId, Listener),
    requested: Set(UserId),
    recent: Dict(UserId, Recent),
    video_open: Bool,
    watchers: Set(String),
    deferred: Fifo(#(Int, ConnectionId)),
    held: Set(ConnectionId),
    moderator_seen_at: Option(Int),
    moderator_here: Bool,
    tokens_sent_at: Option(Int),
    ranking: Ranking,
    requesting: Set(ConnectionId),
    moderators: Set(ConnectionId),
    engine: RoomEngine,
  )
}

pub type Departure {
  Departed
  Dropped
  MovedToVoice
}

pub type Recent {
  Recent(
    request: Request,
    shard: Option(String),
    left_at: Int,
    instance: Option(Int),
  )
}

pub type Wake {
  TokenFlush(channel: ChannelId)
  DeferredFlush(channel: ChannelId)
  PersistFlush
  CountsFlush
  ListFlush
  ModeratorFlush
  IdleTick
  ModeratorGrace(channel: ChannelId)
  DisconnectWave
}

pub type Leaving {
  Leaving(channel: ChannelId, user: UserId, connection: ConnectionId)
}

pub type MovedRoom {
  ListenerRoom(channel: ChannelId, listener: Listener)
  VoiceRoom(channel: ChannelId, nonce: Option(String))
}

pub type MovedFrom {
  MovedFrom(user: UserId, at: Int, rooms: List(MovedRoom))
}

pub type StageState {
  StageState(
    instances: Dict(ChannelId, Instance),
    audiences: Dict(ChannelId, Audience),
    upserts: Dict(ConnectionId, ChannelId),
    removes: Dict(ConnectionId, UserId),
    armed: Set(Wake),
    flushed: Dict(Wake, Int),
    regrants: Dict(ConnectionId, Int),
    loaded: Bool,
    wave: List(Leaving),
    closing: Set(ChannelId),
    moved: Dict(ConnectionId, MovedFrom),
  )
}

pub fn new() -> StageState {
  StageState(
    instances: dict.new(),
    audiences: dict.new(),
    upserts: dict.new(),
    removes: dict.new(),
    armed: set.new(),
    flushed: dict.new(),
    regrants: dict.new(),
    loaded: False,
    wave: [],
    closing: set.new(),
    moved: dict.new(),
  )
}

pub fn moved_room_channel(room: MovedRoom) -> ChannelId {
  case room {
    ListenerRoom(channel:, ..) | VoiceRoom(channel:, ..) -> channel
  }
}

pub fn take_moved(
  state: StageState,
  connection: ConnectionId,
) -> #(StageState, Option(MovedFrom)) {
  case dict.get(state.moved, connection) {
    Ok(found) -> #(
      StageState(..state, moved: dict.delete(state.moved, connection)),
      Some(found),
    )
    Error(Nil) -> #(state, None)
  }
}

pub fn put_moved(
  state: StageState,
  connection: ConnectionId,
  found: MovedFrom,
) -> StageState {
  StageState(..state, moved: dict.insert(state.moved, connection, found))
}

pub fn regranting(
  state: StageState,
  connection: ConnectionId,
  now: Int,
) -> Bool {
  case dict.get(state.regrants, connection) {
    Ok(until) -> now < until
    Error(Nil) -> False
  }
}

pub fn mark_regrant(
  state: StageState,
  connection: ConnectionId,
  until: Int,
) -> StageState {
  StageState(..state, regrants: dict.insert(state.regrants, connection, until))
}

pub fn settle_regrant(
  state: StageState,
  connection: ConnectionId,
) -> StageState {
  case dict.has_key(state.regrants, connection) {
    True ->
      StageState(..state, regrants: dict.delete(state.regrants, connection))
    False -> state
  }
}

pub fn prune_regrants(state: StageState, now: Int) -> StageState {
  case dict.is_empty(state.regrants) {
    True -> state
    False ->
      StageState(
        ..state,
        regrants: dict.filter(state.regrants, fn(_, until) { now < until }),
      )
  }
}

pub fn is_quiet(state: StageState) -> Bool {
  dict.is_empty(state.instances)
  && list.all(dict.values(state.audiences), fn(audience) {
    dict.is_empty(audience.listeners)
  })
  && list.is_empty(state.wave)
  && dict.is_empty(state.moved)
}

pub fn empty_audience(now: Int) -> Audience {
  Audience(
    listeners: dict.new(),
    by_user: dict.new(),
    confirmed: 0,
    hands: 0,
    invites: 0,
    shards: dict.new(),
    last_speaker_at: now,
    bucket: Bucket(tokens: 0, at: now),
    line: new_line(now),
    queue: [],
    sent: Counts(-1, -1, -1, True),
    passive_sent: Counts(-1, -1, -1, True),
    subscribers: dict.new(),
    list_count: -1,
    list_dirty: False,
    moderator_dirty: dict.new(),
    requested: set.new(),
    recent: dict.new(),
    video_open: True,
    watchers: set.new(),
    deferred: fifo.new(),
    held: set.new(),
    moderator_seen_at: None,
    moderator_here: False,
    tokens_sent_at: None,
    ranking: ranking.new(),
    requesting: set.new(),
    moderators: set.new(),
    engine: engine.Empty,
  )
}

pub fn audience(state: StageState, channel: ChannelId, now: Int) -> Audience {
  case dict.get(state.audiences, channel) {
    Ok(found) -> found
    Error(Nil) -> empty_audience(now)
  }
}

pub fn set_audience(
  state: StageState,
  channel: ChannelId,
  value: Audience,
) -> StageState {
  let idle =
    dict.is_empty(value.listeners)
    && dict.is_empty(value.subscribers)
    && dict.is_empty(value.moderator_dirty)
    && set.is_empty(value.held)
    && set.is_empty(value.watchers)
    && dict.is_empty(value.recent)
    && dict.is_empty(value.line.tickets)
    && !dict.has_key(state.instances, channel)
    && settled(value.sent)
    && settled(value.passive_sent)
  case idle {
    True ->
      StageState(..state, audiences: dict.delete(state.audiences, channel))
    False ->
      StageState(
        ..state,
        audiences: dict.insert(state.audiences, channel, value),
      )
  }
}

fn settled(sent: Counts) -> Bool {
  sent.listeners <= 0 && sent.requests <= 0 && sent.video
}

pub fn instance(state: StageState, channel: ChannelId) -> Option(Instance) {
  dict.get(state.instances, channel) |> option.from_result
}

pub fn is_live(state: StageState, channel: ChannelId) -> Bool {
  dict.has_key(state.instances, channel)
}

pub fn instance_id(state: StageState, channel: ChannelId) -> Option(Int) {
  dict.get(state.instances, channel)
  |> option.from_result
  |> option.map(fn(found) { found.id })
}

pub fn listener(
  state: StageState,
  connection: ConnectionId,
) -> Option(#(ChannelId, Listener)) {
  dict.fold(state.audiences, None, fn(found, channel, audience) {
    case found {
      Some(_) -> found
      None ->
        dict.get(audience.listeners, connection)
        |> option.from_result
        |> option.map(fn(value) { #(channel, value) })
    }
  })
}

pub fn listener_of_user(
  state: StageState,
  user: UserId,
) -> List(#(ChannelId, Listener)) {
  dict.fold(state.audiences, [], fn(acc, channel, audience) {
    case dict.get(audience.by_user, user) {
      Ok(connection) ->
        case dict.get(audience.listeners, connection) {
          Ok(value) -> [#(channel, value), ..acc]
          Error(Nil) -> acc
        }
      Error(Nil) -> acc
    }
  })
}

pub fn total_audience(state: StageState) -> Int {
  dict.fold(state.audiences, 0, fn(acc, _, audience) {
    acc + dict.size(audience.listeners)
  })
}

pub fn drop_queued(audience: Audience, connection: ConnectionId) -> Audience {
  case set.contains(audience.held, connection) {
    True -> Audience(..audience, held: set.delete(audience.held, connection))
    False -> audience
  }
}

pub fn put_listener(audience: Audience, value: Listener) -> Audience {
  let audience = case dict.get(audience.listeners, value.connection) {
    Ok(old) -> uncount(audience, old)
    Error(Nil) -> audience
  }
  let audience = case dict.get(audience.by_user, value.user) {
    Ok(other) if other != value.connection ->
      case dict.get(audience.listeners, other) {
        Ok(old) ->
          Audience(
            ..uncount(audience, old),
            listeners: dict.delete(audience.listeners, other),
          )
        Error(Nil) -> audience
      }
    _ -> audience
  }
  Audience(
    ..count(audience, value),
    listeners: dict.insert(audience.listeners, value.connection, value),
    by_user: dict.insert(audience.by_user, value.user, value.connection),
  )
}

pub fn drop_listener(
  audience: Audience,
  connection: ConnectionId,
) -> #(Audience, Option(Listener)) {
  case dict.get(audience.listeners, connection) {
    Error(Nil) -> #(audience, None)
    Ok(old) -> {
      let by_user = case dict.get(audience.by_user, old.user) {
        Ok(held) if held == connection -> dict.delete(audience.by_user, old.user)
        _ -> audience.by_user
      }
      #(
        Audience(
          ..uncount(audience, old),
          listeners: dict.delete(audience.listeners, connection),
          by_user:,
          requested: set.delete(audience.requested, old.user),
        )
          |> drop_queued(connection),
        Some(old),
      )
    }
  }
}

fn count(audience: Audience, value: Listener) -> Audience {
  adjust(audience, value, 1)
}

fn uncount(audience: Audience, value: Listener) -> Audience {
  adjust(audience, value, -1)
}

fn adjust(audience: Audience, value: Listener, by: Int) -> Audience {
  let confirmed = case value.phase {
    Confirmed -> audience.confirmed + by
    _ -> audience.confirmed
  }
  let #(hands, invites) = case value.request {
    NoRequest -> #(audience.hands, audience.invites)
    Raised(_) -> #(audience.hands + by, audience.invites)
    Invited(_) -> #(audience.hands, audience.invites + by)
  }
  let shards = case value.shard {
    Some(shard) if shard != origin_shard -> {
      let next = { dict.get(audience.shards, shard) |> result.unwrap(0) } + by
      case next > 0 {
        True -> dict.insert(audience.shards, shard, next)
        False -> dict.delete(audience.shards, shard)
      }
    }
    _ -> audience.shards
  }
  let key = rank_key(value)
  let ranking = case value.phase, by > 0 {
    Confirmed, True -> ranking.add(key, audience.ranking)
    Confirmed, False -> ranking.delete(key, audience.ranking)
    _, _ -> audience.ranking
  }
  let requesting = case value.request, by > 0 {
    NoRequest, _ -> audience.requesting
    _, True -> set.insert(audience.requesting, value.connection)
    _, False -> set.delete(audience.requesting, value.connection)
  }
  let moderators = case value.moderator, by > 0 {
    False, _ -> audience.moderators
    True, True -> set.insert(audience.moderators, value.connection)
    True, False -> set.delete(audience.moderators, value.connection)
  }
  Audience(
    ..audience,
    confirmed:,
    hands:,
    invites:,
    shards:,
    ranking:,
    requesting:,
    moderators:,
  )
}

pub fn rerank(audience: Audience) -> Audience {
  let ranking =
    dict.fold(audience.listeners, ranking.new(), fn(acc, _, value) {
      case value.phase {
        Confirmed -> ranking.add(rank_key(value), acc)
        _ -> acc
      }
    })
  Audience(..audience, ranking:)
}

fn rank_key(value: Listener) -> ranking.Key {
  let #(group, at, user) = order_key(value)
  #(group, at, user, value.connection)
}

pub fn requesting(audience: Audience) -> List(Listener) {
  set.fold(audience.requesting, [], fn(acc, connection) {
    case dict.get(audience.listeners, connection) {
      Ok(found) -> [found, ..acc]
      Error(Nil) -> acc
    }
  })
}

pub fn moderator_listeners(audience: Audience) -> List(Listener) {
  set.fold(audience.moderators, [], fn(acc, connection) {
    case dict.get(audience.listeners, connection) {
      Ok(found) -> [found, ..acc]
      Error(Nil) -> acc
    }
  })
}

pub fn session_present(
  audience: Audience,
  user: UserId,
  session: String,
) -> Bool {
  case
    dict.get(audience.by_user, user)
    |> result.try(dict.get(audience.listeners, _))
  {
    Ok(found) -> found.session == session
    Error(Nil) -> False
  }
}

const origin_shard = "0"

pub fn in_origin(value: Listener) -> Bool {
  case value.shard {
    None -> True
    Some(shard) -> shard == origin_shard
  }
}

pub fn suppressed(value: Listener) -> Bool {
  case value.request {
    Invited(_) -> False
    NoRequest | Raised(_) -> True
  }
}

pub fn request_at(value: Listener) -> Option(Int) {
  case value.request {
    NoRequest -> None
    Raised(at) | Invited(at) -> Some(at)
  }
}

pub fn is_visible_to_moderators(value: Listener) -> Bool {
  value.request != NoRequest
}

pub fn order_key(value: Listener) -> #(Int, Int, Int) {
  let user = id.user_id_to_int(value.user)
  case value.moderator {
    True -> #(0, value.joined_at, user)
    False -> #(1, value.joined_at, user)
  }
}

pub type Changes {
  Changes(
    rest: StageState,
    upserted: Dict(ChannelId, List(Listener)),
    removed: Dict(ChannelId, List(ConnectionId)),
  )
}

pub fn changes(base: StageState, now: StageState) -> Changes {
  let upserted =
    dict.fold(now.audiences, dict.new(), fn(acc, channel, current) {
      let before = listeners_of(base, channel)
      case before == current.listeners {
        True -> acc
        False ->
          case
            dict.fold(current.listeners, [], fn(found, conn, value) {
              case dict.get(before, conn) {
                Ok(old) if old == value -> found
                _ -> [value, ..found]
              }
            })
          {
            [] -> acc
            changed -> dict.insert(acc, channel, changed)
          }
      }
    })
  let removed =
    dict.fold(base.audiences, dict.new(), fn(acc, channel, previous) {
      let after = listeners_of(now, channel)
      case previous.listeners == after {
        True -> acc
        False ->
          case
            dict.fold(previous.listeners, [], fn(found, conn, _) {
              case dict.has_key(after, conn) {
                True -> found
                False -> [conn, ..found]
              }
            })
          {
            [] -> acc
            gone -> dict.insert(acc, channel, gone)
          }
      }
    })
  Changes(
    rest: StageState(
      ..now,
      audiences: dict.map_values(now.audiences, fn(_, aud) { strip(aud) }),
    ),
    upserted:,
    removed:,
  )
}

pub fn change_count(found: Changes) -> Int {
  let count = fn(values: Dict(ChannelId, List(a))) {
    dict.fold(values, 0, fn(acc, _, items) { acc + list.length(items) })
  }
  count(found.upserted) + count(found.removed)
}

pub fn apply_changes(staged: StageState, found: Changes) -> StageState {
  let audiences =
    dict.map_values(found.rest.audiences, fn(channel, stripped) {
      let base = case dict.get(staged.audiences, channel) {
        Ok(aud) -> aud
        Error(Nil) -> stripped
      }
      let base =
        dict.get(found.removed, channel)
        |> result.unwrap([])
        |> list.fold(base, fn(acc, conn) { drop_listener(acc, conn).0 })
      let base =
        dict.get(found.upserted, channel)
        |> result.unwrap([])
        |> list.fold(base, put_listener)
      Audience(
        ..stripped,
        listeners: base.listeners,
        by_user: base.by_user,
        confirmed: base.confirmed,
        hands: base.hands,
        invites: base.invites,
        shards: base.shards,
        ranking: base.ranking,
        requesting: base.requesting,
        moderators: base.moderators,
      )
    })
  StageState(..found.rest, audiences:)
}

fn listeners_of(
  state: StageState,
  channel: ChannelId,
) -> Dict(ConnectionId, Listener) {
  case dict.get(state.audiences, channel) {
    Ok(aud) -> aud.listeners
    Error(Nil) -> dict.new()
  }
}

fn strip(aud: Audience) -> Audience {
  Audience(
    ..aud,
    listeners: dict.new(),
    by_user: dict.new(),
    confirmed: 0,
    hands: 0,
    invites: 0,
    shards: dict.new(),
    ranking: ranking.new(),
    requesting: set.new(),
    moderators: set.new(),
  )
}

pub fn listening_engine(audience: Audience) -> RoomEngine {
  case dict.is_empty(audience.listeners) {
    True -> engine.Empty
    False -> audience.engine
  }
}

pub fn granted_on(audience: Audience, fluxer_voice: Bool) -> Audience {
  Audience(..audience, engine: case fluxer_voice {
    True -> engine.FluxerVoiceRoom
    False -> engine.Other
  })
}

const peer_listener_size = 20

const unmarked_listener_size = 22

const peer_audience_size = 29

@external(erlang, "erlang", "tuple_size")
fn tuple_size(value: a) -> Int

@external(erlang, "erlang", "append_element")
fn append_element(value: a, field: b) -> a

@external(erlang, "erlang", "delete_element")
fn delete_element(index: Int, value: a) -> a

pub type Peer {
  BeforeEngine
  BeforeMinor
}

pub fn state_for_peer(state: StageState, peer: Peer) -> StageState {
  StageState(
    ..state,
    audiences: dict.map_values(state.audiences, fn(_, aud) {
      audience_for_peer(aud, peer)
    }),
  )
}

pub fn state_from_peer(state: StageState) -> StageState {
  StageState(
    ..state,
    audiences: dict.map_values(state.audiences, fn(_, aud) {
      audience_from_peer(aud)
    }),
  )
}

pub fn changes_for_peer(found: Changes, peer: Peer) -> Changes {
  Changes(
    ..found,
    rest: state_for_peer(found.rest, peer),
    upserted: dict.map_values(found.upserted, fn(_, values) {
      list.map(values, listener_for_peer(_, peer))
    }),
  )
}

pub fn changes_from_peer(found: Changes) -> Changes {
  Changes(
    ..found,
    rest: state_from_peer(found.rest),
    upserted: dict.map_values(found.upserted, fn(_, values) {
      list.map(values, listener_from_peer)
    }),
  )
}

fn audience_for_peer(aud: Audience, peer: Peer) -> Audience {
  let aud =
    Audience(
      ..aud,
      listeners: dict.map_values(aud.listeners, fn(_, value) {
        listener_for_peer(value, peer)
      }),
      moderator_dirty: dict.map_values(aud.moderator_dirty, fn(_, value) {
        listener_for_peer(value, peer)
      }),
    )
  case peer {
    BeforeEngine -> delete_element(peer_audience_size + 1, aud)
    BeforeMinor -> aud
  }
}

fn audience_from_peer(aud: Audience) -> Audience {
  let aud = case tuple_size(aud) == peer_audience_size {
    True -> append_element(aud, engine.Empty)
    False -> aud
  }
  Audience(
    ..aud,
    listeners: dict.map_values(aud.listeners, fn(_, value) {
      listener_from_peer(value)
    }),
    moderator_dirty: dict.map_values(aud.moderator_dirty, fn(_, value) {
      listener_from_peer(value)
    }),
  )
}

fn listener_for_peer(value: Listener, peer: Peer) -> Listener {
  let value = delete_element(unmarked_listener_size + 1, value)
  case peer {
    BeforeEngine ->
      value
      |> delete_element(peer_listener_size + 2, _)
      |> delete_element(peer_listener_size + 1, _)
    BeforeMinor -> value
  }
}

fn listener_from_peer(value: Listener) -> Listener {
  let value = case tuple_size(value) == peer_listener_size {
    True ->
      value
      |> append_element(engine.unknown_client())
      |> append_element(False)
    False -> value
  }
  case tuple_size(value) == unmarked_listener_size {
    True -> append_element(value, False)
    False -> value
  }
}
