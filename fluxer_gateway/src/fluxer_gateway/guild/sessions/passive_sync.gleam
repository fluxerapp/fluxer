// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/cluster/relay
import fluxer_gateway/config/durations
import fluxer_gateway/core/channel
import fluxer_gateway/core/guild as core_guild
import fluxer_gateway/core/id.{type UserId}
import fluxer_gateway/core/packed_ids
import fluxer_gateway/core/raw_json
import fluxer_gateway/core/session.{type SessionInbox, type SessionRef}
import fluxer_gateway/core/voice_key.{type VoiceKey}
import fluxer_gateway/core/voice_state.{type VoiceState}
import fluxer_gateway/guild/data.{type GuildData}
import fluxer_gateway/guild/sessions as table
import fluxer_gateway/guild/sessions/entry.{type Entry}
import fluxer_gateway/guild/sessions/viewable
import fluxer_gateway/guild/stage_view
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import fluxer_gateway/guild/threads as guild_threads
import fluxer_gateway/perms
import fluxer_gateway/voice/guild_handler
import fluxer_gateway/voice/large_guild
import fluxer_gateway/voice/stage/engine as stage_engine
import fluxer_gateway/voice/stage/wire as stage_wire
import gleam/dict.{type Dict}
import gleam/dynamic.{type Dynamic}
import gleam/json
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

pub fn interval_ms() -> Int {
  durations.guild().passive_sync_interval_ms
}

const large_guild_members = 250

const max_shared = 4

type View {
  View(
    channels: Set(Int),
    visible: Dict(Int, Int),
    voice: Dict(VoiceKey, VoiceState),
    counts: List(json.Json),
    shared: List(Shared),
  )
}

type Shared {
  Shared(
    messages: Dict(Int, Int),
    voice: Dict(VoiceKey, VoiceState),
    frame: Option(SessionInbox),
    refs: List(SessionRef),
  )
}

pub fn tick(state: GuildState) -> GuildState {
  case core_guild.member_count(guild_state.facts(state)) > large_guild_members {
    False -> state
    True -> {
      let facts = guild_state.facts(state)
      let gated =
        core_guild.is_unavailable(facts)
        || core_guild.has_feature(facts, "UNAVAILABLE_FOR_EVERYONE")
        || core_guild.has_feature(facts, "UNAVAILABLE_FOR_EVERYONE_BUT_STAFF")
      let passive =
        table.entries(guild_state.sessions(state))
        |> list.filter(fn(found) {
          entry.is_passive(found)
          && {
            !gated || !guild_state.is_unavailable_for(state, entry.user(found))
          }
        })
      case passive {
        [] -> state
        _ -> sync_passive(state, passive)
      }
    }
  }
}

fn sync_passive(state: GuildState, passive: List(Entry)) -> GuildState {
  let messages = last_messages(guild_state.guild_data(state))
  let voice = guild_handler.voice_states(guild_state.voice(state))
  let stages = stage_channels(state)
  let split = !set.is_empty(stages)
  let plain = case split {
    True -> list.filter(voice, fn(item) { !in_set(item, stages) })
    False -> voice
  }
  let #(state, counts) = stage_counts(state, stages)
  let reader = guild_state.perms_reader(state)
  let #(state, views) =
    list.fold(passive, #(state, dict.new()), fn(acc, found) {
      let #(state, views) = acc
      let key = view_key(reader, entry.user(found))
      let kind = case
        split,
        stage_view.is_legacy(found),
        stage_view.wants_voice_states(found)
      {
        False, _, _ -> 0
        True, True, _ -> 1
        True, False, True -> 2
        True, False, False -> 0
      }
      let view_id = case split {
        False -> key
        True -> <<kind, key:bits>>
      }
      let view = case dict.get(views, view_id), kind {
        Ok(view), _ -> view
        Error(Nil), 1 -> new_view(key, messages, voice, counts)
        Error(Nil), 2 -> new_view(key, messages, voice, [])
        Error(Nil), _ -> new_view(key, messages, plain, [])
      }
      let #(state, view) = sync_session(state, found, view)
      #(state, dict.insert(views, view_id, view))
    })
  send_shared(views)
  state
}

fn send_shared(views: Dict(BitArray, View)) -> Nil {
  dict.each(views, fn(_, view) {
    list.each(view.shared, fn(shared) {
      case shared.frame {
        Some(frame) -> relay.send(shared.refs, frame)
        None -> Nil
      }
    })
  })
}

fn view_key(reader: perms.Reader, user: UserId) -> BitArray {
  perms.viewable_ids(reader, user)
  |> result.map(packed_ids.to_bits)
  |> result.unwrap(<<>>)
}

fn stage_channels(state: GuildState) -> Set(Int) {
  case stage_view.should_load(state) {
    False -> set.new()
    True ->
      guild_state.guild_data(state).channels
      |> list.filter(channel.is_stage)
      |> list.map(fn(found) { id.channel_id_to_int(channel.id(found)) })
      |> set.from_list
  }
}

fn in_set(item: VoiceState, channels: Set(Int)) -> Bool {
  case voice_state.channel(item) {
    Some(found) -> set.contains(channels, id.channel_id_to_int(found))
    None -> False
  }
}

fn stage_counts(
  state: GuildState,
  stages: Set(Int),
) -> #(GuildState, List(#(Int, json.Json))) {
  case set.is_empty(stages) {
    True -> #(state, [])
    False -> {
      let env = stage_view.env(state, fn(_) { Nil }, fn(_, _) { Nil })
      let #(stage, changed) =
        stage_engine.passive_counts(guild_state.stage(state), env)
      #(
        guild_state.set_stage(state, stage),
        list.map(changed, fn(pair) {
          #(
            id.channel_id_to_int(pair.0),
            stage_wire.counts_entry(pair.0, pair.1),
          )
        }),
      )
    }
  }
}

fn new_view(
  key: BitArray,
  messages: Dict(Int, Int),
  voice: List(VoiceState),
  counts: List(#(Int, json.Json)),
) -> View {
  let channels =
    packed_ids.from_bits(key)
    |> result.map(packed_ids.to_list)
    |> result.unwrap([])
    |> set.from_list
  let visible =
    dict.filter(messages, fn(channel_int, _) {
      set.contains(channels, channel_int)
    })
  View(
    channels:,
    visible:,
    voice: visible_voice(voice, channels),
    counts: counts
      |> list.filter(fn(pair) { set.contains(channels, pair.0) })
      |> list.map(fn(pair) { pair.1 }),
    shared: [],
  )
}

fn visible_voice(
  voice: List(VoiceState),
  view: Set(Int),
) -> Dict(VoiceKey, VoiceState) {
  voice
  |> list.filter(fn(item) {
    voice_state.channel(item)
    |> option.map(fn(channel_id) {
      set.contains(view, id.channel_id_to_int(channel_id))
    })
    |> option.unwrap(False)
  })
  |> list.filter_map(fn(item) {
    voice_state.key(item) |> result.map(fn(key) { #(key, item) })
  })
  |> dict.from_list
}

pub fn baseline(state: GuildState, user: UserId) -> Dict(Int, Int) {
  let view = viewable.of(state, user)
  let guild_data = guild_state.guild_data(state)
  let cached = case baseline_cache() {
    Ok(found) if found.channels == guild_data.channels -> found
    _ ->
      Baselines(
        channels: guild_data.channels,
        messages: last_messages(guild_data),
        views: dict.new(),
      )
  }
  case dict.get(cached.views, view.key) {
    Ok(found) -> found
    Error(Nil) -> {
      let found =
        dict.filter(cached.messages, fn(channel_int, _) {
          set.contains(view.set, channel_int)
        })
      let views = case dict.size(cached.views) >= max_baselines {
        True -> dict.new()
        False -> cached.views
      }
      pd_put(
        FluxerGatewayPassiveBaselines,
        Baselines(..cached, views: dict.insert(views, view.key, found)),
      )
      found
    }
  }
}

type Baselines {
  Baselines(
    channels: List(channel.Channel),
    messages: Dict(Int, Int),
    views: Dict(BitArray, Dict(Int, Int)),
  )
}

type BaselineKey {
  FluxerGatewayPassiveBaselines
}

const max_baselines = 256

fn baseline_cache() -> Result(Baselines, Nil) {
  let found = pd_get(FluxerGatewayPassiveBaselines)
  case is_tuple(found) {
    True -> Ok(to_baselines(found))
    False -> Error(Nil)
  }
}

@external(erlang, "erlang", "get")
fn pd_get(key: BaselineKey) -> Dynamic

@external(erlang, "erlang", "put")
fn pd_put(key: BaselineKey, value: Baselines) -> Dynamic

@external(erlang, "erlang", "is_tuple")
fn is_tuple(value: Dynamic) -> Bool

@external(erlang, "gleam_stdlib", "identity")
fn to_baselines(value: Dynamic) -> Baselines

pub fn last_messages(guild_data: GuildData) -> Dict(Int, Int) {
  list.fold(guild_data.channels, dict.new(), fn(acc, row) {
    case channel.last_message(row) {
      Some(message) ->
        dict.insert(acc, id.channel_id_to_int(channel.id(row)), message)
      None -> acc
    }
  })
}

fn sync_session(
  state: GuildState,
  found: Entry,
  view: View,
) -> #(GuildState, View) {
  let joined = guild_threads.joined_last_messages(state, found)
  let previous = entry.seen_messages(found)
  let previous_voice = entry.seen_voice(found)
  case dict.is_empty(joined) {
    False -> {
      let current = dict.merge(view.visible, joined)
      case
        frame(state, current, previous, view.voice, previous_voice, view.counts)
      {
        Some(message) -> relay.send([entry.ref(found)], message)
        None -> Nil
      }
      #(store(state, found, current, view.voice), view)
    }
    True -> {
      let state = store(state, found, view.visible, view.voice)
      case share(view.shared, previous, previous_voice, entry.ref(found), []) {
        Ok(shared) -> #(state, View(..view, shared:))
        Error(Nil) -> {
          let message =
            frame(
              state,
              view.visible,
              previous,
              view.voice,
              previous_voice,
              view.counts,
            )
          case list.length(view.shared) < max_shared {
            True -> #(
              state,
              View(..view, shared: [
                Shared(
                  messages: previous,
                  voice: previous_voice,
                  frame: message,
                  refs: [entry.ref(found)],
                ),
                ..view.shared
              ]),
            )
            False -> {
              case message {
                Some(message) -> relay.send([entry.ref(found)], message)
                None -> Nil
              }
              #(state, view)
            }
          }
        }
      }
    }
  }
}

fn share(
  shared: List(Shared),
  previous: Dict(Int, Int),
  previous_voice: Dict(VoiceKey, VoiceState),
  ref: SessionRef,
  checked: List(Shared),
) -> Result(List(Shared), Nil) {
  case shared {
    [] -> Error(Nil)
    [first, ..rest] ->
      case first.messages == previous && first.voice == previous_voice {
        True ->
          Ok(
            list.append(list.reverse(checked), [
              Shared(..first, refs: [ref, ..first.refs]),
              ..rest
            ]),
          )
        False -> share(rest, previous, previous_voice, ref, [first, ..checked])
      }
  }
}

fn frame(
  state: GuildState,
  current: Dict(Int, Int),
  previous: Dict(Int, Int),
  current_voice: Dict(VoiceKey, VoiceState),
  previous_voice: Dict(VoiceKey, VoiceState),
  counts: List(json.Json),
) -> Option(SessionInbox) {
  let delta =
    dict.filter(current, fn(channel_int, message) {
      dict.get(previous, channel_int) != Ok(message)
    })
  let updates = voice_updates(state, current_voice, previous_voice)
  case dict.size(delta) > 0 || updates != [] || counts != [] {
    True -> Some(payload(state, delta, updates, counts))
    False -> None
  }
}

fn voice_updates(
  state: GuildState,
  current: Dict(VoiceKey, VoiceState),
  previous: Dict(VoiceKey, VoiceState),
) -> List(json.Json) {
  let voice = guild_state.voice(state)
  let large =
    large_guild.applies(core_guild.member_count(guild_state.facts(state)))
  let known = case large {
    True ->
      dict.keys(previous) |> list.map(voice_key.connection) |> set.from_list
    False -> set.new()
  }
  let updated =
    dict.to_list(current)
    |> list.filter(fn(pair) {
      case dict.get(previous, pair.0) {
        Ok(old) -> voice_state.version(old) != voice_state.version(pair.1)
        Error(Nil) -> True
      }
    })
    |> list.map(fn(pair) {
      case set.contains(known, voice_key.connection(pair.0)) {
        True -> guild_handler.voice_state_json_without_member(voice, pair.1)
        False -> guild_handler.voice_state_json(voice, pair.1)
      }
    })
  let held =
    dict.keys(current) |> list.map(voice_key.connection) |> set.from_list
  let removed =
    dict.to_list(previous)
    |> list.filter(fn(pair) {
      !dict.has_key(current, pair.0)
      && !set.contains(held, voice_key.connection(pair.0))
    })
    |> list.map(fn(pair) {
      let gone = voice_state.set_channel(pair.1, None)
      case large {
        True -> guild_handler.voice_state_json_without_member(voice, gone)
        False -> guild_handler.voice_state_json(voice, gone)
      }
    })
  list.append(updated, removed)
}

fn payload(
  state: GuildState,
  delta: Dict(Int, Int),
  updates: List(json.Json),
  counts: List(json.Json),
) -> SessionInbox {
  let guild = guild_state.guild_id(state)
  let channels =
    dict.to_list(delta)
    |> list.map(fn(pair) { #(id.write(pair.0), id.json(pair.1)) })
    |> json.object
  let fields = [
    #("guild_id", id.guild_json(guild)),
    #("channels", channels),
  ]
  let fields = case updates {
    [] -> fields
    _ ->
      list.append(fields, [#("voice_states", json.preprocessed_array(updates))])
  }
  let fields = case counts {
    [] -> fields
    _ ->
      list.append(fields, [#("stage_counts", json.preprocessed_array(counts))])
  }
  session.guild_dispatch(
    guild,
    "PASSIVE_UPDATES",
    raw_json.from_json(json.object(fields)),
  )
}

fn store(
  state: GuildState,
  found: Entry,
  messages: Dict(Int, Int),
  voice: Dict(VoiceKey, VoiceState),
) -> GuildState {
  guild_state.set_sessions(
    state,
    table.set_seen(guild_state.sessions(state), found, messages:, voice:),
  )
}
