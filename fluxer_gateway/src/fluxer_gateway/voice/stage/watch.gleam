// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/json_tree.{type JsonTree}
import fluxer_gateway/core/permissions
import fluxer_gateway/core/stage_event
import fluxer_gateway/voice/entry
import fluxer_gateway/voice/stage/env.{type Env, type Run, Send} as stage_env
import fluxer_gateway/voice/stage/model.{Audience, StageState}
import fluxer_gateway/voice/stage/settings
import fluxer_gateway/voice/stage/wire
import gleam/dict
import gleam/json.{type Json}
import gleam/list
import gleam/option.{Some}
import gleam/result
import gleam/set

pub fn parse(data: JsonTree, guild: Int) -> Result(List(ChannelId), Nil) {
  let field =
    json_tree.field(data, "stage_watch")
    |> result.lazy_or(fn() {
      json_tree.field(data, "subscriptions")
      |> result.try(json_tree.fields)
      |> result.try(fn(entries) {
        list.find(entries, fn(pair) { id.parse(pair.0) == Ok(guild) })
      })
      |> result.try(fn(pair) { json_tree.field(pair.1, "stage_watch") })
    })
  use found <- result.map(field)
  json_tree.items(found)
  |> result.unwrap([])
  |> list.filter_map(fn(item) {
    json_tree.string(item)
    |> result.try(id.parse)
    |> result.try(fn(raw) { id.channel_id(raw) |> result.replace_error(Nil) })
  })
  |> list.unique
  |> list.take(settings.max_watched())
}

pub fn watching(run: Run, session: String) -> List(ChannelId) {
  dict.fold(run.state.audiences, [], fn(acc, channel, aud) {
    case set.contains(aud.watchers, session) {
      True -> [channel, ..acc]
      False -> acc
    }
  })
}

pub fn set_watch(
  run: Run,
  env: Env,
  session: String,
  user: UserId,
  wanted: List(ChannelId),
) -> Run {
  let wanted =
    list.filter(wanted, fn(channel) {
      env.capable(session)
      && stage_env.is_stage_channel(env, channel)
      && can_view(env, user, channel)
    })
  let before = watching(run, session)
  let added =
    list.filter(wanted, fn(channel) { !list.contains(before, channel) })
  let removed =
    list.filter(before, fn(channel) { !list.contains(wanted, channel) })
  let run =
    list.fold(removed, run, fn(acc, channel) {
      let aud = stage_env.audience(acc, env, channel)
      stage_env.put_audience(
        acc,
        channel,
        Audience(..aud, watchers: set.delete(aud.watchers, session)),
      )
    })
  let run =
    list.fold(added, run, fn(acc, channel) {
      let aud = stage_env.audience(acc, env, channel)
      stage_env.put_audience(
        acc,
        channel,
        Audience(..aud, watchers: set.insert(aud.watchers, session)),
      )
    })
  case stage_env.large(env) {
    False -> run
    True -> {
      let run =
        list.fold(added, run, fn(acc, channel) {
          sync(acc, env, session, channel, snapshot(acc, env, user, channel))
        })
      list.fold(removed, run, fn(acc, channel) {
        case present(acc, env, session, user, channel) {
          True -> acc
          False -> sync(acc, env, session, channel, [])
        }
      })
    }
  }
}

pub fn forget_dead(run: Run, env: Env) -> Run {
  stage_env.map(run, fn(state) {
    StageState(
      ..state,
      audiences: dict.map_values(state.audiences, fn(_, aud) {
        Audience(..aud, watchers: set.filter(aud.watchers, env.session_alive))
      }),
    )
  })
}

fn sync(
  run: Run,
  env: Env,
  session: String,
  channel: ChannelId,
  states: List(Json),
) -> Run {
  stage_env.emit(
    run,
    Send(
      [session],
      stage_event.voice_states_sync,
      wire.voice_states_sync(env.guild, channel, states),
    ),
  )
}

fn snapshot(
  run: Run,
  env: Env,
  user: UserId,
  channel: ChannelId,
) -> List(Json) {
  let speakers =
    env.speakers(channel)
    |> list.filter(fn(found) { entry.user(found) != user })
    |> list.map(entry.to_json(_, entry.Broadcast))
  let moderator = stage_env.is_moderator(env, user, channel)
  let listeners = case moderator {
    False -> []
    True ->
      model.requesting(stage_env.audience(run, env, channel))
      |> list.filter(fn(found) { found.user != user })
      |> list.map(fn(found) {
        wire.listener_json(
          env.guild,
          Some(channel),
          found,
          env.member(found.user),
        )
      })
  }
  list.append(speakers, listeners)
}

fn present(
  run: Run,
  env: Env,
  session: String,
  user: UserId,
  channel: ChannelId,
) -> Bool {
  let aud = stage_env.audience(run, env, channel)
  dict.has_key(aud.subscribers, session)
  || model.session_present(aud, user, session)
  || list.any(env.speakers(channel), fn(found) {
    entry.session_id(found) == Some(session)
  })
}

fn can_view(env: Env, user: UserId, channel: ChannelId) -> Bool {
  permissions.has(
    stage_env.permissions_of(env, user, channel),
    permissions.ViewChannel,
  )
  || env.virtual_access(user, channel)
}

pub fn listener_joined(
  run: Run,
  env: Env,
  channel: ChannelId,
  session: String,
  user: UserId,
) -> Run {
  case
    stage_env.large(env)
    && !env.stage_states(session)
    && !explicit(run, env, session, channel)
  {
    False -> run
    True -> sync(run, env, session, channel, snapshot(run, env, user, channel))
  }
}

pub fn listener_left(
  run: Run,
  env: Env,
  channel: ChannelId,
  session: String,
  user: UserId,
) -> Run {
  case
    stage_env.large(env)
    && !env.stage_states(session)
    && !present(run, env, session, user, channel)
    && !set.contains(stage_env.audience(run, env, channel).watchers, session)
  {
    False -> run
    True -> sync(run, env, session, channel, [])
  }
}

fn explicit(run: Run, env: Env, session: String, channel: ChannelId) -> Bool {
  let aud = stage_env.audience(run, env, channel)
  set.contains(aud.watchers, session) || dict.has_key(aud.subscribers, session)
}
