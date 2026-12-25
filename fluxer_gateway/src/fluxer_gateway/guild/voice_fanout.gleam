// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/guild as core_guild
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/session.{type SessionId}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/guild/dispatch
import fluxer_gateway/guild/dispatch/send
import fluxer_gateway/guild/sessions as table
import fluxer_gateway/guild/sessions/entry as session_entry
import fluxer_gateway/guild/stage_view
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import fluxer_gateway/telemetry/metrics
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/guild_handler
import fluxer_gateway/voice/large_guild
import fluxer_gateway/voice/stage/settings
import gleam/dict.{type Dict}
import gleam/erlang/atom.{type Atom}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

const event_name = "VOICE_STATE_UPDATE"

const default_interval_ms = 300

pub opaque type Fanout {
  Fanout(
    held: Dict(ConnectionId, Held),
    scheduled: Bool,
    staged: Dict(ConnectionId, Held),
    stage_scheduled: Bool,
    stage_states: Dict(ConnectionId, Held),
    audience: Dict(ConnectionId, HeldAudience),
  )
}

type HeldAudience {
  HeldAudience(
    user: UserId,
    channel: ChannelId,
    present: Bool,
    payload: RawJson,
    touched: Set(ChannelId),
  )
}

type Held {
  Held(
    source: Entry,
    payload: RawJson,
    touched: Set(ChannelId),
    live: Set(String),
  )
}

@external(erlang, "application", "get_env")
fn get_int_env(app: Atom, key: Atom, default: Int) -> Int

pub fn new() -> Fanout {
  Fanout(
    held: dict.new(),
    scheduled: False,
    staged: dict.new(),
    stage_scheduled: False,
    stage_states: dict.new(),
    audience: dict.new(),
  )
}

pub fn interval_ms() -> Int {
  get_int_env(
    atom.create("fluxer_gateway"),
    atom.create("guild_voice_coalesce_ms"),
    default_interval_ms,
  )
  |> int.clamp(50, 2000)
}

pub fn is_on(state: GuildState) -> Bool {
  large_guild.applies(core_guild.member_count(guild_state.facts(state)))
}

pub fn wants_tick(fanout: Fanout) -> #(Fanout, Bool) {
  case
    fanout.scheduled
    || dict.is_empty(fanout.held)
    && dict.is_empty(fanout.stage_states)
    && dict.is_empty(fanout.audience)
  {
    True -> #(fanout, False)
    False -> #(Fanout(..fanout, scheduled: True), True)
  }
}

pub fn wants_stage_tick(fanout: Fanout) -> #(Fanout, Bool) {
  case fanout.stage_scheduled || dict.is_empty(fanout.staged) {
    True -> #(fanout, False)
    False -> #(Fanout(..fanout, stage_scheduled: True), True)
  }
}

pub fn stage_interval_ms() -> Int {
  settings.watch_coalesce_ms()
}

pub fn broadcast(
  fanout: Fanout,
  state: GuildState,
  payload: RawJson,
  channel: Option(ChannelId),
  source: Entry,
) -> #(Fanout, GuildState) {
  case option.map(channel, stage_view.is_scoped(state, _)) {
    Some(True) ->
      stage_hold(fanout, state, payload, option.values([channel]), source)
    _ -> plain_broadcast(fanout, state, payload, channel, source)
  }
}

fn plain_broadcast(
  fanout: Fanout,
  state: GuildState,
  payload: RawJson,
  channel: Option(ChannelId),
  source: Entry,
) -> #(Fanout, GuildState) {
  case channel, is_on(state) {
    Some(target), True -> {
      let candidates = live_candidates(state, [target], entry.user(source))
      let #(state, recipients) = viewers(state, target, candidates)
      deliver(state, recipients, payload)
      #(hold(fanout, source, payload, [target], keys(recipients)), state)
    }
    Some(target), False ->
      case stage_view.is_stage_channel(state, target) {
        True -> {
          let #(fanout, state) = flush(fanout, state)
          let #(state, recipients) =
            viewers(state, target, table.entries(guild_state.sessions(state)))
          deliver(state, recipients, payload)
          #(fanout, state)
        }
        False -> {
          let #(fanout, state) = flush(fanout, state)
          #(fanout, dispatch.broadcast(state, event_name, payload, channel))
        }
      }
    None, _ -> {
      let #(fanout, state) = flush(fanout, state)
      #(fanout, dispatch.broadcast(state, event_name, payload, channel))
    }
  }
}

pub fn participants(
  fanout: Fanout,
  state: GuildState,
  payload: RawJson,
  channel: ChannelId,
  source: Entry,
) -> #(Fanout, GuildState) {
  case stage_view.is_scoped(state, channel), is_on(state) {
    True, _ -> stage_hold(fanout, state, payload, [channel], source)
    False, False -> broadcast(fanout, state, payload, Some(channel), source)
    False, True -> {
      let candidates = live_candidates(state, [channel], entry.user(source))
      let #(state, recipients) = viewers(state, channel, candidates)
      deliver(state, recipients, payload)
      case dict.has_key(fanout.held, entry.connection_id(source)) {
        True -> #(
          hold(fanout, source, payload, [channel], keys(recipients)),
          state,
        )
        False -> #(fanout, state)
      }
    }
  }
}

pub fn joined(
  fanout: Fanout,
  state: GuildState,
  payload: RawJson,
  channel: ChannelId,
  source: Entry,
  joiner: Option(SessionId),
) -> #(Fanout, GuildState) {
  let others = fn(found: List(session_entry.Entry)) {
    list.filter(found, fn(item) { Some(session_entry.id(item)) != joiner })
  }
  case is_on(state) {
    True -> {
      let candidates = live_candidates(state, [channel], entry.user(source))
      let #(state, viewing) = viewers(state, channel, candidates)
      deliver(state, others(viewing), payload)
      #(hold(fanout, source, payload, [channel], keys(viewing)), state)
    }
    False -> {
      let #(fanout, state) = flush(fanout, state)
      let #(state, viewing) =
        viewers(
          state,
          channel,
          others(table.entries(guild_state.sessions(state))),
        )
      deliver(state, viewing, payload)
      #(fanout, state)
    }
  }
}

pub fn broadcast_move(
  fanout: Fanout,
  state: GuildState,
  payload: RawJson,
  left: RawJson,
  from: ChannelId,
  to: ChannelId,
  source: Entry,
) -> #(Fanout, GuildState) {
  case
    stage_view.is_scoped(state, from) || stage_view.is_scoped(state, to),
    is_on(state)
  {
    True, _ -> stage_move(fanout, state, payload, left, from, to, source)
    False, True -> {
      let candidates = live_candidates(state, [from, to], entry.user(source))
      let #(state, moved) = viewers(state, to, candidates)
      let #(state, stayed) = viewers(state, from, candidates)
      let moved_keys = keys(moved)
      let stayed = without(stayed, moved_keys)
      deliver(state, moved, payload)
      deliver(state, stayed, left)
      let live = set.union(moved_keys, keys(stayed))
      #(hold(fanout, source, payload, [from, to], live), state)
    }
    False, False -> {
      let stage =
        stage_view.is_stage_channel(state, from)
        || stage_view.is_stage_channel(state, to)
      let #(fanout, state) = flush(fanout, state)
      #(fanout, flushed_move(state, stage, payload, left, from, to))
    }
  }
}

fn flushed_move(
  state: GuildState,
  stage: Bool,
  payload: RawJson,
  left: RawJson,
  from: ChannelId,
  to: ChannelId,
) -> GuildState {
  case stage {
    False -> dispatch.broadcast_move(state, event_name, payload, left, from, to)
    True -> {
      let candidates = table.entries(guild_state.sessions(state))
      let #(state, moved) = viewers(state, to, candidates)
      let #(state, stayed) = viewers(state, from, candidates)
      let stayed = without(stayed, keys(moved))
      deliver(state, moved, payload)
      deliver(state, stayed, left)
      state
    }
  }
}

pub fn flush(fanout: Fanout, state: GuildState) -> #(Fanout, GuildState) {
  let #(fanout, state) = flush_audience(fanout, state)
  let #(fanout, state) = flush_voice_states(fanout, state)
  case dict.is_empty(fanout.held) {
    True -> #(Fanout(..fanout, scheduled: False), state)
    False -> {
      let candidates = table.entries(guild_state.sessions(state))
      let find = fn(state, channel) { viewers(state, channel, candidates) }
      let #(state, _) =
        dict.fold(fanout.held, #(state, dict.new()), fn(acc, _, held) {
          let #(state, seen) = acc
          release(state, seen, find, held)
        })
      metrics.counter(
        "gateway_guild_voice_coalesced_total",
        [],
        dict.size(fanout.held),
      )
      #(Fanout(..fanout, held: dict.new(), scheduled: False), state)
    }
  }
}

pub fn flush_stage(fanout: Fanout, state: GuildState) -> #(Fanout, GuildState) {
  case dict.is_empty(fanout.staged) {
    True -> #(Fanout(..fanout, stage_scheduled: False), state)
    False -> {
      let #(state, _) =
        dict.fold(fanout.staged, #(state, dict.new()), fn(acc, _, held) {
          let #(state, seen) = acc
          release(state, seen, scoped_viewers, held)
        })
      metrics.counter(
        "gateway_guild_stage_voice_coalesced_total",
        [],
        dict.size(fanout.staged),
      )
      #(Fanout(..fanout, staged: dict.new(), stage_scheduled: False), state)
    }
  }
}

fn scoped_viewers(
  state: GuildState,
  channel: ChannelId,
) -> #(GuildState, List(session_entry.Entry)) {
  case stage_view.is_scoped(state, channel) {
    True -> viewers(state, channel, stage_view.watchers(state, channel))
    False ->
      viewers(
        state,
        channel,
        table.entries(guild_state.sessions(state))
          |> list.filter(fn(found) { !stage_view.wants_voice_states(found) }),
      )
  }
}

fn voice_state_viewers(
  state: GuildState,
  channel: ChannelId,
) -> #(GuildState, List(session_entry.Entry)) {
  viewers(state, channel, stage_view.voice_state_entries(state))
}

fn stage_for_voice_states(
  fanout: Fanout,
  state: GuildState,
  payload: RawJson,
  channels: List(ChannelId),
  source: Entry,
  live: Set(String),
) -> #(Fanout, GuildState) {
  case is_on(state) {
    True -> {
      let connection = entry.connection_id(source)
      let touched = case dict.get(fanout.stage_states, connection) {
        Ok(previous) -> set.union(previous.touched, set.from_list(channels))
        Error(Nil) -> set.from_list(channels)
      }
      let held = Held(source:, payload:, touched:, live:)
      #(
        Fanout(
          ..fanout,
          stage_states: dict.insert(fanout.stage_states, connection, held),
        ),
        state,
      )
    }
    False -> {
      let held =
        Held(source:, payload:, touched: set.from_list(channels), live:)
      let #(state, _) = release(state, dict.new(), voice_state_viewers, held)
      #(fanout, state)
    }
  }
}

fn flush_voice_states(
  fanout: Fanout,
  state: GuildState,
) -> #(Fanout, GuildState) {
  case dict.is_empty(fanout.stage_states) {
    True -> #(fanout, state)
    False -> {
      let #(state, _) =
        dict.fold(fanout.stage_states, #(state, dict.new()), fn(acc, _, held) {
          let #(state, seen) = acc
          release(state, seen, voice_state_viewers, held)
        })
      #(Fanout(..fanout, stage_states: dict.new()), state)
    }
  }
}

pub fn audience(
  fanout: Fanout,
  state: GuildState,
  channel: ChannelId,
  user: UserId,
  connection: ConnectionId,
  present: Bool,
  payload: RawJson,
) -> #(Fanout, GuildState) {
  case is_on(state) {
    False -> {
      let #(state, found) = voice_state_viewers(state, channel)
      deliver(state, not_of(found, user), payload)
      #(fanout, state)
    }
    True -> {
      let touched = case dict.get(fanout.audience, connection) {
        Ok(previous) -> set.insert(previous.touched, channel)
        Error(Nil) -> set.from_list([channel])
      }
      let held = HeldAudience(user:, channel:, present:, payload:, touched:)
      #(
        Fanout(
          ..fanout,
          audience: dict.insert(fanout.audience, connection, held),
        ),
        state,
      )
    }
  }
}

fn flush_audience(fanout: Fanout, state: GuildState) -> #(Fanout, GuildState) {
  case dict.is_empty(fanout.audience) {
    True -> #(fanout, state)
    False -> {
      let #(state, _) =
        dict.fold(fanout.audience, #(state, dict.new()), fn(acc, _, held) {
          let #(state, seen) = acc
          release_audience(state, seen, held)
        })
      metrics.counter(
        "gateway_guild_stage_audience_coalesced_total",
        [],
        dict.size(fanout.audience),
      )
      #(Fanout(..fanout, audience: dict.new()), state)
    }
  }
}

fn release_audience(
  state: GuildState,
  seen: Dict(ChannelId, List(session_entry.Entry)),
  held: HeldAudience,
) -> #(GuildState, Dict(ChannelId, List(session_entry.Entry))) {
  let #(state, seen, current) = case held.present {
    True -> viewers_of(state, seen, voice_state_viewers, held.channel)
    False -> #(state, seen, [])
  }
  deliver(state, not_of(current, held.user), held.payload)
  let left = case held.present {
    True ->
      raw_json.replace_field(held.payload, "channel_id", raw_json.null())
      |> result.unwrap(held.payload)
    False -> held.payload
  }
  let skip = keys(current)
  set.fold(held.touched, #(state, seen), fn(acc, channel) {
    let #(state, seen) = acc
    case held.present && channel == held.channel {
      True -> acc
      False -> {
        let #(state, seen, found) =
          viewers_of(state, seen, voice_state_viewers, channel)
        deliver(state, not_of(without(found, skip), held.user), left)
        #(state, seen)
      }
    }
  })
}

fn not_of(
  found: List(session_entry.Entry),
  user: UserId,
) -> List(session_entry.Entry) {
  list.filter(found, fn(item) { session_entry.user(item) != user })
}

fn stage_hold(
  fanout: Fanout,
  state: GuildState,
  payload: RawJson,
  channels: List(ChannelId),
  source: Entry,
) -> #(Fanout, GuildState) {
  let own = own_sessions(state, entry.user(source))
  deliver(state, own, payload)
  stage_keep(fanout, source, payload, channels, keys(own))
  |> stage_for_voice_states(state, payload, channels, source, keys(own))
}

fn stage_move(
  fanout: Fanout,
  state: GuildState,
  payload: RawJson,
  left: RawJson,
  from: ChannelId,
  to: ChannelId,
  source: Entry,
) -> #(Fanout, GuildState) {
  let own = own_sessions(state, entry.user(source))
  deliver(state, own, payload)
  let everyone = table.entries(guild_state.sessions(state))
  let #(state, moved) = case stage_view.is_scoped(state, to) {
    True -> #(state, [])
    False -> viewers(state, to, everyone)
  }
  let moved = without(moved, keys(own))
  deliver(state, moved, payload)
  let #(state, stayed) = case stage_view.is_scoped(state, from) {
    True -> #(state, [])
    False -> viewers(state, from, everyone)
  }
  let stayed = without(stayed, set.union(keys(moved), keys(own)))
  deliver(state, stayed, left)
  let live = set.union(keys(own), set.union(keys(moved), keys(stayed)))
  let channels =
    list.filter([from, to], fn(channel) { stage_view.is_scoped(state, channel) })
  stage_keep(fanout, source, payload, channels, live)
  |> stage_for_voice_states(state, payload, channels, source, live)
}

fn stage_keep(
  fanout: Fanout,
  source: Entry,
  payload: RawJson,
  channels: List(ChannelId),
  live: Set(String),
) -> Fanout {
  let connection = entry.connection_id(source)
  let touched = case dict.get(fanout.staged, connection) {
    Ok(previous) -> set.union(previous.touched, set.from_list(channels))
    Error(Nil) -> set.from_list(channels)
  }
  Fanout(
    ..fanout,
    staged: dict.insert(
      fanout.staged,
      connection,
      Held(source:, payload:, touched:, live:),
    ),
  )
}

fn own_sessions(state: GuildState, user: UserId) -> List(session_entry.Entry) {
  let sessions = guild_state.sessions(state)
  table.keys_of(sessions, id.user_id_to_int(user))
  |> list.filter_map(fn(key) {
    table.get_key(sessions, key) |> option.to_result(Nil)
  })
  |> list.filter(stage_view.is_capable)
}

fn release(
  state: GuildState,
  seen: Dict(ChannelId, List(session_entry.Entry)),
  find: fn(GuildState, ChannelId) -> #(GuildState, List(session_entry.Entry)),
  held: Held,
) -> #(GuildState, Dict(ChannelId, List(session_entry.Entry))) {
  let #(state, seen, touched) =
    set.fold(held.touched, #(state, seen, []), fn(acc, channel) {
      let #(state, seen, found) = acc
      let #(state, seen, viewing) = viewers_of(state, seen, find, channel)
      #(state, seen, [#(channel, viewing), ..found])
    })
  case entry.channel(held.source) {
    Some(current) -> {
      let #(state, seen, viewing) = viewers_of(state, seen, find, current)
      let current_keys = keys(viewing)
      deliver(state, without(viewing, held.live), held.payload)
      let others =
        touched
        |> list.filter(fn(pair) { pair.0 != current })
        |> list.flat_map(fn(pair) { pair.1 })
        |> unique
        |> without(set.union(current_keys, held.live))
      deliver(
        state,
        others,
        entry.to_raw(entry.disconnected(held.source), entry.Broadcast),
      )
      #(state, seen)
    }
    None -> {
      let everyone =
        touched
        |> list.flat_map(fn(pair) { pair.1 })
        |> unique
        |> without(held.live)
      deliver(state, everyone, held.payload)
      #(state, seen)
    }
  }
}

fn viewers_of(
  state: GuildState,
  seen: Dict(ChannelId, List(session_entry.Entry)),
  find: fn(GuildState, ChannelId) -> #(GuildState, List(session_entry.Entry)),
  channel: ChannelId,
) -> #(
  GuildState,
  Dict(ChannelId, List(session_entry.Entry)),
  List(session_entry.Entry),
) {
  case dict.get(seen, channel) {
    Ok(found) -> #(state, seen, found)
    Error(Nil) -> {
      let #(state, found) = find(state, channel)
      #(state, dict.insert(seen, channel, found), found)
    }
  }
}

fn viewers(
  state: GuildState,
  channel: ChannelId,
  candidates: List(session_entry.Entry),
) -> #(GuildState, List(session_entry.Entry)) {
  dispatch.viewers(
    state,
    event_name,
    channel,
    stage_view.filter_capable(state, channel, candidates),
  )
}

fn hold(
  fanout: Fanout,
  source: Entry,
  payload: RawJson,
  channels: List(ChannelId),
  live: Set(String),
) -> Fanout {
  let connection = entry.connection_id(source)
  let touched = case dict.get(fanout.held, connection) {
    Ok(previous) -> set.union(previous.touched, set.from_list(channels))
    Error(Nil) -> set.from_list(channels)
  }
  Fanout(
    ..fanout,
    held: dict.insert(
      fanout.held,
      connection,
      Held(source:, payload:, touched:, live:),
    ),
  )
}

fn live_candidates(
  state: GuildState,
  channels: List(ChannelId),
  user: UserId,
) -> List(session_entry.Entry) {
  let voice = guild_state.voice(state)
  let sessions = guild_state.sessions(state)
  channels
  |> list.flat_map(guild_handler.channel_users(voice, _))
  |> list.prepend(user)
  |> list.unique
  |> list.flat_map(fn(found) {
    table.keys_of(sessions, id.user_id_to_int(found))
  })
  |> list.filter_map(fn(key) {
    table.get_key(sessions, key) |> option.to_result(Nil)
  })
}

fn deliver(
  state: GuildState,
  to: List(session_entry.Entry),
  payload: RawJson,
) -> Nil {
  send.deliver(state, list.map(to, session_entry.ref), event_name, payload)
}

fn keys(found: List(session_entry.Entry)) -> Set(String) {
  set.from_list(list.map(found, session_entry.key))
}

fn without(
  found: List(session_entry.Entry),
  skip: Set(String),
) -> List(session_entry.Entry) {
  case set.is_empty(skip) {
    True -> found
    False ->
      list.filter(found, fn(item) {
        !set.contains(skip, session_entry.key(item))
      })
  }
}

fn unique(found: List(session_entry.Entry)) -> List(session_entry.Entry) {
  list.fold(found, #(set.new(), []), fn(acc, item) {
    let key = session_entry.key(item)
    case set.contains(acc.0, key) {
      True -> acc
      False -> #(set.insert(acc.0, key), [item, ..acc.1])
    }
  }).1
}
