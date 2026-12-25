// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/rollout
import fluxer_gateway/core/channel
import fluxer_gateway/core/clock
import fluxer_gateway/core/guild as core_guild
import fluxer_gateway/core/id.{type ChannelId}
import fluxer_gateway/core/session
import fluxer_gateway/guild/data
import fluxer_gateway/guild/sessions as table
import fluxer_gateway/guild/sessions/entry.{type Entry}
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import fluxer_gateway/voice/entry as voice_entry
import fluxer_gateway/voice/guild_handler
import fluxer_gateway/voice/server_health
import fluxer_gateway/voice/stage/engine as stage_engine
import fluxer_gateway/voice/stage/env.{type Env, type Msg, Env}
import fluxer_gateway/voice/stage/model
import fluxer_gateway/voice/stage/settings
import gleam/dict
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set

pub fn env(
  state: GuildState,
  notify: fn(Msg) -> Nil,
  notify_after: fn(Msg, Int) -> Nil,
) -> Env {
  let sessions = guild_state.sessions(state)
  let voice = guild_state.voice(state)
  let guild_data = guild_state.guild_data(state)
  let now = clock.system_ms()
  Env(
    guild: guild_state.guild_id(state),
    facts: guild_state.facts(state),
    reader: guild_state.perms_reader(state),
    member: guild_state.member(state, _),
    channel: data.find_channel(guild_data, _),
    sessions_of: fn(user) { table.keys_of(sessions, id.user_id_to_int(user)) },
    session_alive: fn(key) { table.get_key(sessions, key) != None },
    capable: fn(key) {
      case table.get_key(sessions, key) {
        Some(found) -> is_capable(found)
        None -> False
      }
    },
    stage_states: fn(key) {
      case table.get_key(sessions, key) {
        Some(found) -> wants_voice_states(found)
        None -> False
      }
    },
    speakers: guild_handler.speaker_entries(voice, _),
    speaker_users: guild_handler.stage_speaker_users(voice, _, now),
    occupied: guild_handler.channel_occupied(voice, _),
    speaker_of: guild_handler.entry_of(voice, _),
    awaiting: guild_handler.awaiting_confirm(voice, _),
    entries_of: guild_handler.user_entries(voice, _),
    entry_nonce: guild_handler.entry_nonce(voice, _),
    virtual_access: fn(user, channel) {
      guild_handler.has_virtual_access(voice, user, channel)
    },
    adult: guild_state.voice_adult(state, _),
    voice_admission: fn(user, channel, capable) {
      guild_handler.move_admission(voice, user, channel, capable)
    },
    server_down: server_health.is_down,
    max_video: guild_state.max_stage_video_users(state),
    now_ms: now,
    notify:,
    notify_after:,
  )
}

pub fn is_capable(found: Entry) -> Bool {
  session.stage_capable(entry.flags(found), entry.is_bot(found))
}

pub fn wants_voice_states(found: Entry) -> Bool {
  session.stage_voice_states(entry.flags(found))
}

pub fn is_legacy(found: Entry) -> Bool {
  session.legacy_stage(entry.flags(found), entry.is_bot(found))
}

pub fn has_stage_channels(state: GuildState) -> Bool {
  guild_state.guild_data(state).channels |> list.any(channel.is_stage)
}

pub fn is_stage_channel(state: GuildState, wanted: ChannelId) -> Bool {
  settings.available(guild_state.facts(state))
  && case data.find_channel(guild_state.guild_data(state), wanted) {
    Some(found) -> channel.is_stage(found)
    None -> False
  }
}

pub fn should_load(state: GuildState) -> Bool {
  settings.available(guild_state.facts(state)) && has_stage_channels(state)
}

pub fn capable_entries(state: GuildState, active_only: Bool) -> List(Entry) {
  entries_where(state, active_only, is_capable)
}

pub fn legacy_entries(state: GuildState, active_only: Bool) -> List(Entry) {
  entries_where(state, active_only, is_legacy)
}

pub fn voice_state_entries(state: GuildState) -> List(Entry) {
  entries_where(state, False, wants_voice_states)
}

fn entries_where(
  state: GuildState,
  active_only: Bool,
  wanted: fn(Entry) -> Bool,
) -> List(Entry) {
  table.entries(guild_state.sessions(state))
  |> list.filter(fn(found) {
    wanted(found) && { !active_only || !entry.is_passive(found) }
  })
}

pub fn filter_capable(
  state: GuildState,
  channel: ChannelId,
  candidates: List(Entry),
) -> List(Entry) {
  case is_stage_channel(state, channel) {
    True -> list.filter(candidates, is_capable)
    False -> candidates
  }
}

pub fn is_large(state: GuildState) -> Bool {
  core_guild.member_count(guild_state.facts(state))
  >= settings.large_guild_members()
}

pub fn is_scoped(state: GuildState, channel: ChannelId) -> Bool {
  is_large(state) && is_stage_channel(state, channel)
}

pub fn watchers(state: GuildState, channel: ChannelId) -> List(Entry) {
  let aud = model.audience(guild_state.stage(state), channel, 0)
  dict.fold(aud.listeners, base_keys(state, channel, aud), fn(acc, _, found) {
    set.insert(acc, found.session)
  })
  |> resolve(state, _)
}

pub fn moderator_candidates(
  state: GuildState,
  channel: ChannelId,
) -> List(Entry) {
  let aud = model.audience(guild_state.stage(state), channel, 0)
  model.moderator_listeners(aud)
  |> list.fold(base_keys(state, channel, aud), fn(acc, found) {
    set.insert(acc, found.session)
  })
  |> resolve(state, _)
}

fn base_keys(
  state: GuildState,
  channel: ChannelId,
  aud: model.Audience,
) -> set.Set(String) {
  let keys =
    dict.fold(aud.subscribers, aud.watchers, fn(acc, key, _) {
      set.insert(acc, key)
    })
  guild_handler.speaker_entries(guild_state.voice(state), channel)
  |> list.fold(keys, fn(acc, found) {
    case voice_entry.session_id(found) {
      Some(key) -> set.insert(acc, key)
      None -> acc
    }
  })
}

fn resolve(state: GuildState, keys: set.Set(String)) -> List(Entry) {
  let sessions = guild_state.sessions(state)
  let found =
    set.to_list(keys)
    |> list.filter_map(fn(key) {
      table.get_key(sessions, key) |> option.to_result(Nil)
    })
  let bots =
    table.bots(sessions)
    |> list.filter(fn(found) { !set.contains(keys, entry.key(found)) })
  list.append(found, bots)
  |> list.filter(is_legacy)
}

pub fn age_restriction_scope(state: GuildState) -> Option(stage_engine.Scope) {
  case rollout.fluxer_voice_enabled(), holds_fluxer_voice(state) {
    True, _ -> Some(stage_engine.AllListeners)
    False, True -> Some(stage_engine.FluxerVoiceOnly)
    False, False -> None
  }
}

fn holds_fluxer_voice(state: GuildState) -> Bool {
  guild_state.stage(state).audiences
  |> dict.values
  |> list.any(fn(audience) {
    dict.values(audience.listeners)
    |> list.any(fn(listener) { listener.fluxer_voice })
  })
  || guild_handler.holds_fluxer_voice(guild_state.voice(state))
}
