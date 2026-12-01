// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/voice/stage/env.{type Env, type Run, Send} as stage_env
import fluxer_gateway/voice/stage/model.{
  type Listener, Audience, CountsFlush, ListFlush, ModeratorFlush, PersistFlush,
  StageState,
}
import fluxer_gateway/voice/stage/settings
import fluxer_gateway/voice/stage/wire
import gleam/dict
import gleam/list
import gleam/option.{type Option, None, Some}

const event = "VOICE_STATE_UPDATE"

pub fn own_sessions(env: Env, user: UserId) -> List(String) {
  env.sessions_of(user) |> list.filter(env.capable)
}

pub fn send_own(
  run: Run,
  env: Env,
  channel: Option(ChannelId),
  value: Listener,
) -> Run {
  case own_sessions(env, value.user) {
    [] -> run
    sessions ->
      stage_env.emit(
        run,
        Send(
          sessions,
          event,
          wire.listener_raw(env.guild, channel, value, env.member(value.user)),
        ),
      )
  }
}

pub fn touch_counts(run: Run, env: Env) -> Run {
  stage_env.arm(run, env, CountsFlush, settings.counts_ms(stage_env.large(env)))
}

pub fn touch_list(run: Run, env: Env, channel: ChannelId) -> Run {
  let found = stage_env.audience(run, env, channel)
  case dict.is_empty(found.subscribers) {
    True -> run
    False ->
      run
      |> stage_env.put_audience(channel, Audience(..found, list_dirty: True))
      |> stage_env.arm(env, ListFlush, settings.audience_list_ms())
  }
}

pub fn touch_moderators(
  run: Run,
  env: Env,
  channel: ChannelId,
  value: Listener,
) -> Run {
  let found = stage_env.audience(run, env, channel)
  run
  |> stage_env.put_audience(
    channel,
    Audience(
      ..found,
      moderator_dirty: dict.insert(
        found.moderator_dirty,
        value.connection,
        value,
      ),
    ),
  )
  |> stage_env.arm(env, ModeratorFlush, settings.moderator_coalesce_ms())
}

pub fn queue_upsert(
  run: Run,
  env: Env,
  channel: ChannelId,
  connection: ConnectionId,
) -> Run {
  run
  |> stage_env.map(fn(state) {
    StageState(
      ..state,
      upserts: dict.insert(state.upserts, connection, channel),
      removes: dict.delete(state.removes, connection),
    )
  })
  |> stage_env.arm(env, PersistFlush, settings.persist_flush_ms())
}

pub fn queue_remove(
  run: Run,
  env: Env,
  user: UserId,
  connection: ConnectionId,
) -> Run {
  run
  |> stage_env.map(fn(state) {
    StageState(
      ..state,
      upserts: dict.delete(state.upserts, connection),
      removes: dict.insert(state.removes, connection, user),
    )
  })
  |> stage_env.arm(env, PersistFlush, settings.persist_flush_ms())
}

pub fn forget(run: Run, connection: ConnectionId) -> Run {
  stage_env.map(run, fn(state) {
    StageState(
      ..state,
      upserts: dict.delete(state.upserts, connection),
      removes: dict.delete(state.removes, connection),
    )
  })
}

pub fn changed(
  run: Run,
  env: Env,
  channel: ChannelId,
  before: Option(Listener),
  after: Option(Listener),
) -> Run {
  let shown = fn(found: Option(Listener)) {
    case found {
      Some(value) -> model.is_visible_to_moderators(value)
      None -> False
    }
  }
  let confirmed = fn(found: Option(Listener)) {
    case found {
      Some(value) -> value.phase == model.Confirmed
      None -> False
    }
  }
  let run = case shown(before) || shown(after), after, before {
    True, Some(value), _ | True, None, Some(value) ->
      touch_moderators(run, env, channel, value)
    _, _, _ -> run
  }
  case confirmed(before) || confirmed(after) {
    True -> run |> touch_counts(env) |> touch_list(env, channel)
    False -> run
  }
}
