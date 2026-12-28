// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/error.{type RpcError}
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/guild_state.{type Ctx, type Step}
import fluxer_gateway/voice/store
import fluxer_gateway/voice/stream/model.{
  type Answer, type StreamCall, Commit, Created, Done, Joining, Pause, Prepare,
  Ready, Refused, Stop,
}
import fluxer_gateway/voice/stream/stamp
import fluxer_gateway/voice/stream/sync
import fluxer_gateway/voice/stream/wire
import fluxer_gateway/voice/stream_key.{type Owned}
import gleam/bool
import gleam/json.{type Json}
import gleam/list
import gleam/option.{None, Some}

pub fn handle(
  step: Step,
  ctx: Ctx,
  call: StreamCall,
) -> #(Step, Result(Json, RpcError)) {
  let #(step, answer) = answer(step, ctx, call)
  #(step, Ok(model.answer_json(answer)))
}

fn answer(step: Step, ctx: Ctx, call: StreamCall) -> #(Step, Answer) {
  case key_here(step, call.key) {
    Error(reason) -> #(step, Refused(reason))
    Ok(key) -> {
      let channel = stream_key.owned_channel(key)
      let entries = guild_state.channel_entries(step.state, channel)
      let pending =
        step.state.pending
        |> store.in_channel(channel)
        |> list.filter_map(fn(pair) {
          let pending: guild_state.Pending = pair.1
          case pending.session_id, entry.is_fluxer_voice(pending.entry) {
            Some(session), True ->
              Ok(#(pending.user, session, entry.connection_id(pending.entry)))
            _, _ -> Error(Nil)
          }
        })
      use <- bool.guard(
        model.joining(entries, pending, key, call.user, call.session_id),
        #(step, Joining),
      )
      use <- bool.guard(
        awaits_owner(call)
          && model.find(entries, key) == Error(Nil)
          && model.parked_key(
          sync.held(step.state, ctx.now_ms),
          stream_key.owned_text(key),
        ),
        #(step, Joining),
      )
      case call {
        Prepare(user:, session_id:, mode:, ..) ->
          case
            model.prepare(
              entries,
              key,
              user,
              session_id,
              mode,
              can_stream(step, ctx, key),
            )
          {
            Error(reason) -> #(step, Refused(reason))
            Ok(#(requester, owner)) -> #(step, ready(ctx, requester, owner))
          }
        Commit(user:, session_id:, connection:, mode:, ..) ->
          case
            model.commit(
              entries,
              key,
              user,
              session_id,
              connection,
              mode,
              can_stream(step, ctx, key),
            )
          {
            Error(reason) -> #(step, Refused(reason))
            Ok(#(changed, stream)) -> #(
              apply(step, changed),
              Created(model.object(stream, True)),
            )
          }
        Stop(user:, session_id:, ..) ->
          case model.stop(entries, key, user, session_id) {
            Error(reason) -> #(step, Refused(reason))
            Ok(changed) -> #(apply(step, changed), Done)
          }
        Pause(user:, session_id:, paused:, ..) ->
          case model.pause(entries, key, user, session_id, paused) {
            Error(reason) -> #(step, Refused(reason))
            Ok(changed) -> #(apply(step, changed), Done)
          }
      }
    }
  }
}

fn awaits_owner(call: StreamCall) -> Bool {
  case call {
    Prepare(mode: model.View, ..) | Commit(mode: model.View, ..) -> True
    _ -> False
  }
}

fn key_here(step: Step, text: String) -> Result(Owned, wire.Reason) {
  case stream_key.parse_owned(text) {
    Ok(stream_key.GuildStream(guild:, ..) as key) if guild == step.state.guild ->
      Ok(key)
    Ok(_) -> Error(wire.InvalidChannel)
    Error(Nil) -> Error(wire.ParseFailed)
  }
}

fn can_stream(step: Step, ctx: Ctx, key: Owned) -> Bool {
  guild_state.voice_permissions(
    ctx,
    step.state,
    stream_key.owned_owner(key),
    stream_key.owned_channel(key),
  ).can_stream
}

fn ready(ctx: Ctx, requester: Entry, owner: Entry) -> Answer {
  let server_id = entry.server_id(owner)
  Ready(
    connection: entry.connection_id(requester),
    owner_connection: entry.connection_id(owner),
    region: model.region(owner),
    server_id:,
    down: case server_id {
      Some(server) -> ctx.server_down(server)
      None -> False
    },
    authorized_us: Some(stamp.next_us()),
  )
}

fn apply(step: Step, changed: List(Entry)) -> Step {
  list.fold(changed, step, fn(step, updated) {
    let previous =
      guild_state.connected(step.state, entry.connection_id(updated))
    let step = guild_state.map_state(step, guild_state.put_entry(_, updated))
    case previous {
      Ok(old) ->
        case
          entry.flags(old) != entry.flags(updated),
          entry.viewer_stream_keys(old) != entry.viewer_stream_keys(updated),
          entry.channel(old)
        {
          True, _, _ -> guild_state.broadcast(step, updated, entry.channel(old))
          False, True, Some(channel) ->
            guild_state.broadcast_to_participants(step, updated, channel)
          False, _, _ -> step
        }
      Error(Nil) -> step
    }
  })
}
