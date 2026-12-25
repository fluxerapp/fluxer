// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/voice/stage/env.{type Env, type Run, AudienceState, Send} as stage_env
import fluxer_gateway/voice/stage/model.{
  type Listener, Audience, CountsFlush, ListFlush, ModeratorFlush, PersistFlush,
  Queued, StageState,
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

pub fn publish(
  run: Run,
  env: Env,
  stage: ChannelId,
  value: Listener,
  present: Bool,
) -> Run {
  let channel = case present {
    True -> Some(stage)
    False -> None
  }
  let payload =
    wire.listener_raw(env.guild, channel, value, env.member(value.user))
  case own_sessions(env, value.user) {
    [] -> run
    sessions -> stage_env.emit(run, Send(sessions, event, payload))
  }
  |> announce(stage, value, present, payload)
}

pub fn publish_held(
  run: Run,
  env: Env,
  stage: ChannelId,
  value: Listener,
) -> Run {
  case own_sessions(env, value.user) |> list.filter(env.stage_states) {
    [] -> run
    sessions ->
      stage_env.emit(
        run,
        Send(
          sessions,
          event,
          wire.listener_raw(
            env.guild,
            Some(stage),
            value,
            env.member(value.user),
          ),
        ),
      )
  }
}

pub fn retract(run: Run, env: Env, stage: ChannelId, value: Listener) -> Run {
  announce(
    run,
    stage,
    value,
    False,
    wire.listener_raw(env.guild, None, value, env.member(value.user)),
  )
}

fn announce(
  run: Run,
  stage: ChannelId,
  value: Listener,
  present: Bool,
  payload: RawJson,
) -> Run {
  case value.phase {
    Queued -> run
    _ ->
      stage_env.emit(
        run,
        AudienceState(
          channel: stage,
          user: value.user,
          connection: value.connection,
          present:,
          payload:,
        ),
      )
  }
}

pub fn touch_counts(run: Run, env: Env) -> Run {
  stage_env.arm_leading(
    run,
    env,
    CountsFlush,
    settings.counts_ms(stage_env.large(env)),
  )
}

pub fn touch_list(run: Run, env: Env, channel: ChannelId) -> Run {
  let found = stage_env.audience(run, env, channel)
  case dict.is_empty(found.subscribers) {
    True -> run
    False ->
      run
      |> stage_env.put_audience(channel, Audience(..found, list_dirty: True))
      |> stage_env.arm_leading(env, ListFlush, settings.audience_list_ms())
  }
}

pub fn flush_list_soon(run: Run, env: Env, channel: ChannelId) -> Run {
  let found = stage_env.audience(run, env, channel)
  case found.list_dirty && !dict.is_empty(found.subscribers) {
    False -> run
    True ->
      run
      |> stage_env.disarm(ListFlush)
      |> stage_env.arm(env, ListFlush, 0)
  }
}

pub fn flush_moderators_soon(run: Run, env: Env, channel: ChannelId) -> Run {
  let found = stage_env.audience(run, env, channel)
  case dict.is_empty(found.moderator_dirty) {
    True -> run
    False ->
      run
      |> stage_env.disarm(ModeratorFlush)
      |> stage_env.arm(env, ModeratorFlush, 0)
  }
}

pub fn flush_counts_soon(run: Run, env: Env, channel: ChannelId) -> Run {
  let found = stage_env.audience(run, env, channel)
  case found.confirmed == found.sent.listeners {
    True -> run
    False ->
      run
      |> stage_env.disarm(CountsFlush)
      |> stage_env.arm(env, CountsFlush, 0)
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
