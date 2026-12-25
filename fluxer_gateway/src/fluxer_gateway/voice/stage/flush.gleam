// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type ChannelId}
import fluxer_gateway/core/stage_event
import fluxer_gateway/voice/member as voice_member
import fluxer_gateway/voice/stage/env.{
  type Env, type Run, OnVoice, Stale, ToModerators, ToViewers,
} as stage_env
import fluxer_gateway/voice/stage/join
import fluxer_gateway/voice/stage/model.{
  type Audience, type Counts, type Instance, Audience, Counts, Issued,
}
import fluxer_gateway/voice/stage/settings
import fluxer_gateway/voice/stage/watch
import fluxer_gateway/voice/stage/wire
import fluxer_gateway/voice/token
import gleam/dict.{type Dict}
import gleam/dynamic/decode
import gleam/erlang/process
import gleam/int
import gleam/json
import gleam/list
import gleam/option.{None, Some}

pub fn counts_of(env: Env, channel: ChannelId, aud: Audience) -> Counts {
  Counts(
    listeners: aud.confirmed,
    speakers: list.length(env.speakers(channel)),
    requests: aud.hands,
    video: aud.video_open,
  )
}

fn stage_channels(run: Run) -> List(ChannelId) {
  list.append(dict.keys(run.state.instances), dict.keys(run.state.audiences))
  |> list.unique
}

pub fn counts(run: Run, env: Env) -> Run {
  let run =
    stage_env.disarm(run, model.CountsFlush)
    |> stage_env.flushed(env, model.CountsFlush)
  list.fold(stage_channels(run), run, fn(acc, channel) {
    let acc = video_gate(acc, env, channel)
    let aud = stage_env.audience(acc, env, channel)
    let now = counts_of(env, channel, aud)
    case now == aud.sent {
      True -> acc
      False ->
        acc
        |> stage_env.emit(ToViewers(
          channel,
          stage_event.counts_update,
          wire.counts(env.guild, channel, now),
          True,
        ))
        |> stage_env.put_audience(channel, Audience(..aud, sent: now))
    }
  })
}

fn video_gate(run: Run, env: Env, channel: ChannelId) -> Run {
  let aud = stage_env.audience(run, env, channel)
  let participants =
    dict.size(aud.listeners) + list.length(env.speaker_users(channel))
  let open =
    stage_env.uncapped(run, env, channel) || participants <= env.max_video
  case open == aud.video_open {
    True -> run
    False ->
      run
      |> stage_env.put_audience(channel, Audience(..aud, video_open: open))
      |> stage_env.emit(
        OnVoice(fn(step, ctx) {
          voice_member.on_channels_change(step, ctx, [channel])
        }),
      )
  }
}

pub fn passive_counts(
  run: Run,
  env: Env,
) -> #(Run, List(#(ChannelId, Counts))) {
  list.fold(stage_channels(run), #(run, []), fn(acc, channel) {
    let #(run, changed) = acc
    let aud = stage_env.audience(run, env, channel)
    let now = counts_of(env, channel, aud)
    case now == aud.passive_sent {
      True -> acc
      False -> #(
        stage_env.put_audience(run, channel, Audience(..aud, passive_sent: now)),
        [#(channel, now), ..changed],
      )
    }
  })
}

pub fn moderators(run: Run, env: Env) -> Run {
  let run = stage_env.disarm(run, model.ModeratorFlush)
  dict.fold(run.state.audiences, run, fn(acc, channel, aud) {
    case dict.is_empty(aud.moderator_dirty) {
      True -> acc
      False -> {
        let acc =
          stage_env.put_audience(
            acc,
            channel,
            Audience(..aud, moderator_dirty: dict.new()),
          )
        let payloads =
          dict.fold(aud.moderator_dirty, [], fn(payloads, conn, snapshot) {
            case dict.get(aud.listeners, conn), env.speaker_of(conn) {
              Ok(current), _ -> [
                wire.listener_raw(
                  env.guild,
                  Some(channel),
                  current,
                  env.member(current.user),
                ),
                ..payloads
              ]
              Error(Nil), Some(_) -> payloads
              Error(Nil), None -> [
                wire.listener_raw(env.guild, None, snapshot, None),
                ..payloads
              ]
            }
          })
        case payloads {
          [] -> acc
          _ ->
            stage_env.emit(
              acc,
              ToModerators(channel, "VOICE_STATE_UPDATE", payloads),
            )
        }
      }
    }
  })
}

pub fn idle(run: Run, env: Env) -> Run {
  let run = stage_env.disarm(run, model.IdleTick)
  let run = stage_env.map(run, model.prune_regrants(_, env.now_ms))
  let run = watch.forget_dead(run, env)
  let run = stage_env.moderator_presences(run, env)
  let run =
    dict.fold(run.state.instances, run, fn(acc, channel, instance) {
      let aud = stage_env.audience(acc, env, channel)
      let aud = case env.speakers(channel), aud.moderator_here {
        [_, ..], _ | [], True -> Audience(..aud, last_speaker_at: env.now_ms)
        [], False -> aud
      }
      let quiet = env.now_ms - aud.last_speaker_at >= settings.auto_close_ms()
      let abandoned = case aud.moderator_here, aud.moderator_seen_at {
        False, Some(seen) -> env.now_ms - seen >= settings.moderator_grace_ms()
        _, _ -> False
      }
      case quiet || abandoned {
        False -> stage_env.put_audience(acc, channel, aud)
        True -> close(acc, env, channel, instance.id, aud)
      }
    })
  check_instances(env, run.state.instances)
  let run =
    dict.fold(run.state.audiences, run, fn(acc, channel, aud) {
      let expired =
        dict.values(aud.listeners)
        |> list.filter(fn(found) {
          case found.phase {
            Issued(expires_at) -> expires_at <= env.now_ms
            _ -> False
          }
        })
      let acc =
        list.fold(expired, acc, fn(acc, found) {
          join.leave(acc, env, channel, found, True, model.Dropped)
        })
      let aud = stage_env.audience(acc, env, channel)
      stage_env.put_audience(acc, channel, join.sweep_recent(aud, env.now_ms))
    })
  rearm(run, env)
}

pub fn moderator_grace(run: Run, env: Env, channel: ChannelId) -> Run {
  let run = stage_env.moderator_presence(run, env, channel)
  case model.instance(run.state, channel) {
    None -> run
    Some(instance) -> {
      let aud = stage_env.audience(run, env, channel)
      case aud.moderator_here, aud.moderator_seen_at {
        False, Some(seen) -> {
          let left = seen + settings.moderator_grace_ms() - env.now_ms
          case left <= 0 {
            True -> close(run, env, channel, instance.id, aud)
            False ->
              stage_env.arm(run, env, model.ModeratorGrace(channel), left)
          }
        }
        _, _ -> run
      }
    }
  }
}

pub fn rearm_grace(run: Run, env: Env) -> Run {
  dict.fold(run.state.audiences, run, fn(acc, channel, aud) {
    case
      dict.has_key(acc.state.instances, channel),
      aud.moderator_here,
      aud.moderator_seen_at
    {
      True, False, Some(seen) ->
        stage_env.arm(
          acc,
          env,
          model.ModeratorGrace(channel),
          int.max(0, seen + settings.moderator_grace_ms() - env.now_ms),
        )
      _, _, _ -> acc
    }
  })
}

fn close(
  run: Run,
  env: Env,
  channel: ChannelId,
  instance: Int,
  aud: Audience,
) -> Run {
  auto_close(env, channel, instance)
  stage_env.put_audience(
    run,
    channel,
    Audience(
      ..aud,
      last_speaker_at: env.now_ms,
      moderator_seen_at: None,
      moderator_here: False,
    ),
  )
}

fn auto_close(env: Env, channel: ChannelId, instance: Int) -> Nil {
  let notify = env.notify
  let fields = [
    #("guild_id", id.guild_json(env.guild)),
    #("channel_id", id.channel_json(channel)),
    #("instance_id", id.json(instance)),
  ]
  process.spawn_unlinked(fn() {
    case token.api_send("stage_instance_auto_close", fields) {
      Ok(Nil) -> notify(Stale([#(channel, instance)]))
      Error(_) -> Nil
    }
  })
  Nil
}

fn check_instances(env: Env, instances: Dict(ChannelId, Instance)) -> Nil {
  case dict.is_empty(instances) {
    True -> Nil
    False -> {
      let notify = env.notify
      let pairs =
        dict.values(instances)
        |> list.map(fn(found) { #(found.channel, found.id) })
      let fields = [
        #("guild_id", id.guild_json(env.guild)),
        #(
          "instances",
          json.array(pairs, fn(pair) {
            json.object([
              #("channel_id", id.channel_json(pair.0)),
              #("instance_id", id.json(pair.1)),
            ])
          }),
        ),
      ]
      process.spawn_unlinked(fn() {
        let stale =
          token.api_read(
            "stage_instance_check",
            fields,
            decode.at(["stale"], decode.list(decode.string)),
          )
        case stale {
          Ok(Ok([])) -> Nil
          Ok(Ok(found)) ->
            notify(
              Stale(
                list.filter(pairs, fn(pair) {
                  list.contains(found, id.channel_id_to_string(pair.0))
                }),
              ),
            )
          _ -> Nil
        }
      })
      Nil
    }
  }
}

pub fn rearm(run: Run, env: Env) -> Run {
  case
    dict.is_empty(run.state.instances)
    && dict.is_empty(run.state.audiences)
    && dict.is_empty(run.state.regrants)
  {
    True -> run
    False -> stage_env.arm(run, env, model.IdleTick, settings.idle_tick_ms())
  }
}
