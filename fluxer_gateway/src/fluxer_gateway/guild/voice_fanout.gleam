// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/guild as core_guild
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/guild/dispatch
import fluxer_gateway/guild/dispatch/send
import fluxer_gateway/guild/sessions as table
import fluxer_gateway/guild/sessions/entry as session_entry
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import fluxer_gateway/telemetry/metrics
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/guild_handler
import fluxer_gateway/voice/large_guild
import gleam/dict.{type Dict}
import gleam/erlang/atom.{type Atom}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set.{type Set}

const event_name = "VOICE_STATE_UPDATE"

const default_interval_ms = 300

pub opaque type Fanout {
  Fanout(held: Dict(ConnectionId, Held), scheduled: Bool)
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
  Fanout(held: dict.new(), scheduled: False)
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
  case fanout.scheduled || dict.is_empty(fanout.held) {
    True -> #(fanout, False)
    False -> #(Fanout(..fanout, scheduled: True), True)
  }
}

pub fn broadcast(
  fanout: Fanout,
  state: GuildState,
  payload: RawJson,
  channel: Option(ChannelId),
  source: Entry,
) -> #(Fanout, GuildState) {
  case channel, is_on(state) {
    Some(target), True -> {
      let candidates = live_candidates(state, [target], entry.user(source))
      let #(state, reached) =
        dispatch.viewers(state, event_name, target, candidates)
      deliver(state, reached, payload)
      #(hold(fanout, source, payload, [target], keys(reached)), state)
    }
    _, _ -> {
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
  case is_on(state) {
    False -> broadcast(fanout, state, payload, Some(channel), source)
    True -> {
      let candidates = live_candidates(state, [channel], entry.user(source))
      let #(state, reached) =
        dispatch.viewers(state, event_name, channel, candidates)
      deliver(state, reached, payload)
      case dict.has_key(fanout.held, entry.connection_id(source)) {
        True -> #(
          hold(fanout, source, payload, [channel], keys(reached)),
          state,
        )
        False -> #(fanout, state)
      }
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
  case is_on(state) {
    True -> {
      let candidates = live_candidates(state, [from, to], entry.user(source))
      let #(state, moved) = dispatch.viewers(state, event_name, to, candidates)
      let #(state, stayed) =
        dispatch.viewers(state, event_name, from, candidates)
      let moved_keys = keys(moved)
      let stayed = without(stayed, moved_keys)
      deliver(state, moved, payload)
      deliver(state, stayed, left)
      let live = set.union(moved_keys, keys(stayed))
      #(hold(fanout, source, payload, [from, to], live), state)
    }
    False -> {
      let #(fanout, state) = flush(fanout, state)
      #(
        fanout,
        dispatch.broadcast_move(state, event_name, payload, left, from, to),
      )
    }
  }
}

pub fn flush(fanout: Fanout, state: GuildState) -> #(Fanout, GuildState) {
  case dict.is_empty(fanout.held) {
    True -> #(Fanout(..fanout, scheduled: False), state)
    False -> {
      let candidates = table.entries(guild_state.sessions(state))
      let #(state, _) =
        dict.fold(fanout.held, #(state, dict.new()), fn(acc, _, held) {
          let #(state, seen) = acc
          release(state, seen, candidates, held)
        })
      metrics.counter(
        "gateway_guild_voice_coalesced_total",
        [],
        dict.size(fanout.held),
      )
      #(new(), state)
    }
  }
}

fn release(
  state: GuildState,
  seen: Dict(ChannelId, List(session_entry.Entry)),
  candidates: List(session_entry.Entry),
  held: Held,
) -> #(GuildState, Dict(ChannelId, List(session_entry.Entry))) {
  let #(state, seen, touched) =
    set.fold(held.touched, #(state, seen, []), fn(acc, channel) {
      let #(state, seen, found) = acc
      let #(state, seen, viewing) = viewers_of(state, seen, candidates, channel)
      #(state, seen, [#(channel, viewing), ..found])
    })
  case entry.channel(held.source) {
    Some(current) -> {
      let #(state, seen, viewing) = viewers_of(state, seen, candidates, current)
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
  candidates: List(session_entry.Entry),
  channel: ChannelId,
) -> #(
  GuildState,
  Dict(ChannelId, List(session_entry.Entry)),
  List(session_entry.Entry),
) {
  case dict.get(seen, channel) {
    Ok(found) -> #(state, seen, found)
    Error(Nil) -> {
      let #(state, found) =
        dispatch.viewers(state, event_name, channel, candidates)
      #(state, dict.insert(seen, channel, found), found)
    }
  }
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
