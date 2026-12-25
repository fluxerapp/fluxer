// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/error.{type RpcError}
import fluxer_gateway/core/id
import fluxer_gateway/core/voice_key
import fluxer_gateway/voice/guild_state.{type Seen}
import fluxer_gateway/voice/stage/dirty
import fluxer_gateway/voice/stage/env.{type Env, type Run} as stage_env
import fluxer_gateway/voice/stage/join
import fluxer_gateway/voice/stage/model.{Confirmed, Listener, StageState}
import fluxer_gateway/voice/stage/transition
import fluxer_gateway/voice/stage/wire
import gleam/dict
import gleam/json.{type Json}
import gleam/list
import gleam/option.{None, Some}

pub fn confirm(
  run: Run,
  env: Env,
  seen: List(Seen),
) -> #(Run, Result(Json, RpcError)) {
  let #(run, unknown) =
    list.fold(seen, #(run, []), fn(acc, item) {
      let #(run, unknown) = acc
      case model.listener(run.state, item.connection) {
        Some(#(channel, found)) if found.user == item.user -> {
          let run = case item.nonce {
            Some(nonce) if nonce != found.nonce -> run
            _ ->
              stage_env.map(run, model.settle_regrant(_, found.connection))
              |> join.arrived(env, channel, found.connection)
          }
          let next =
            Listener(
              ..found,
              phase: Confirmed,
              room: option.or(item.room, found.room),
            )
          case found.phase == Confirmed && next.room == found.room {
            True -> #(run, unknown)
            False -> {
              let aud = stage_env.audience(run, env, channel)
              #(
                run
                  |> stage_env.put_audience(
                    channel,
                    model.put_listener(aud, next),
                  )
                  |> dirty.queue_upsert(env, channel, next.connection)
                  |> dirty.changed(env, channel, Some(found), Some(next)),
                unknown,
              )
            }
          }
        }
        _ ->
          case env.speaker_of(item.connection) {
            Some(_) -> #(run, unknown)
            None -> #(run, [
              transition.identity(item.user, item.connection),
              ..unknown
            ])
          }
      }
    })
  #(run, Ok(json.object([#("unknown", json.array(unknown, json.string))])))
}

pub fn left(
  run: Run,
  env: Env,
  seen: List(Seen),
) -> #(Run, Result(Json, RpcError)) {
  let run =
    list.fold(seen, run, fn(acc, item) {
      case model.listener(acc.state, item.connection) {
        Some(#(channel, found)) if found.user == item.user ->
          case item.room, found.room, item.nonce {
            Some(room), Some(current), _ if room != current -> acc
            _, _, Some(nonce) if found.nonce != "" && nonce != found.nonce -> acc
            _, _, _ ->
              join.leave(acc, env, channel, found, False, model.Dropped)
          }
        _ -> acc
      }
    })
  #(run, Ok(json.object([#("ok", json.bool(True))])))
}

pub fn flush_persist(run: Run, env: Env) -> Run {
  let run = stage_env.disarm(run, model.PersistFlush)
  let state = run.state
  let upserts =
    dict.to_list(state.upserts)
    |> list.filter_map(fn(pair) {
      let #(conn, channel) = pair
      case dict.get(stage_env.audience(run, env, channel).listeners, conn) {
        Ok(found) -> Ok(wire.listener_external(env.guild, channel, found))
        Error(Nil) -> Error(Nil)
      }
    })
  let removes =
    dict.to_list(state.removes)
    |> list.map(fn(pair) {
      json.object([
        #("user_id", id.user_json(pair.1)),
        #("connection_id", voice_key.connection_json(pair.0)),
      ])
    })
  let run =
    stage_env.map(run, fn(state) {
      StageState(..state, upserts: dict.new(), removes: dict.new())
    })
  case upserts, removes {
    [], [] -> run
    _, _ -> {
      stage_env.api_spawn("voice_state_bulk", [
        #("guild_id", id.guild_json(env.guild)),
        #("upserts", json.preprocessed_array(upserts)),
        #("removes", json.preprocessed_array(removes)),
      ])
      run
    }
  }
}
