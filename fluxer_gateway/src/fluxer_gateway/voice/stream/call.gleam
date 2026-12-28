// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/session
import fluxer_gateway/voice/call/state.{type Call}
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/server_health
import fluxer_gateway/voice/stream/model.{
  type Answer, type Notice, type StreamCall, Commit, Created, Done, Joining,
  Pause, Prepare, Ready, Refused, Stop,
}
import fluxer_gateway/voice/stream/request
import fluxer_gateway/voice/stream/stamp
import fluxer_gateway/voice/stream/wire
import fluxer_gateway/voice/stream_key.{type Owned}
import gleam/bool
import gleam/dict
import gleam/erlang/process
import gleam/json.{type Json}
import gleam/list
import gleam/option.{None, Some}
import gleam/result

pub fn handle(call: Call, found: StreamCall) -> #(Call, Json, List(Entry)) {
  let #(call, answer, changed) = answer(call, found)
  #(call, model.answer_json(answer), changed)
}

fn answer(call: Call, found: StreamCall) -> #(Call, Answer, List(Entry)) {
  case key_here(call, found.key) {
    Error(reason) -> #(call, Refused(reason), [])
    Ok(key) -> {
      let entries = state.entries(call)
      let pending =
        call.pending
        |> dict.to_list
        |> list.map(fn(pair) {
          let #(connection, join): #(_, state.PendingJoin) = pair
          #(join.user, join.session_id, connection)
        })
      use <- bool.guard(
        model.joining(entries, pending, key, found.user, found.session_id),
        #(call, Joining, []),
      )
      case found {
        Prepare(user:, session_id:, mode:, ..) ->
          case model.prepare(entries, key, user, session_id, mode, True) {
            Error(reason) -> #(call, Refused(reason), [])
            Ok(#(requester, owner)) -> #(call, ready(requester, owner), [])
          }
        Commit(user:, session_id:, connection:, mode:, ..) ->
          case
            model.commit(entries, key, user, session_id, connection, mode, True)
          {
            Error(reason) -> #(call, Refused(reason), [])
            Ok(#(changed, stream)) -> {
              let #(call, shown) = apply(call, changed)
              #(call, Created(model.object(stream, True)), shown)
            }
          }
        Stop(user:, session_id:, ..) ->
          case model.stop(entries, key, user, session_id) {
            Error(reason) -> #(call, Refused(reason), [])
            Ok(changed) -> {
              let #(call, shown) = apply(call, changed)
              #(call, Done, shown)
            }
          }
        Pause(user:, session_id:, paused:, ..) ->
          case model.pause(entries, key, user, session_id, paused) {
            Error(reason) -> #(call, Refused(reason), [])
            Ok(changed) -> {
              let #(call, shown) = apply(call, changed)
              #(call, Done, shown)
            }
          }
      }
    }
  }
}

fn key_here(call: Call, text: String) -> Result(Owned, wire.Reason) {
  case stream_key.parse_owned(text) {
    Ok(stream_key.CallStream(channel:, ..) as key) if channel == call.channel ->
      Ok(key)
    Ok(_) -> Error(wire.InvalidChannel)
    Error(Nil) -> Error(wire.ParseFailed)
  }
}

fn ready(requester: Entry, owner: Entry) -> Answer {
  let server_id = entry.server_id(owner)
  Ready(
    connection: entry.connection_id(requester),
    owner_connection: entry.connection_id(owner),
    region: model.region(owner),
    server_id:,
    down: case server_id {
      Some(server) -> server_health.is_down(server)
      None -> False
    },
    authorized_us: Some(stamp.next_us()),
  )
}

pub fn apply(call: Call, changed: List(Entry)) -> #(Call, List(Entry)) {
  list.fold(changed, #(call, []), fn(acc, updated) {
    let #(call, shown) = acc
    let previous =
      state.entry_at(call, entry.connection_id(updated))
      |> result.map(fn(pair) { pair.1 })
    let call = state.put_entry(call, updated)
    let shows = case previous {
      Ok(old) ->
        entry.flags(old) != entry.flags(updated)
        || entry.viewer_stream_keys(old) != entry.viewer_stream_keys(updated)
      Error(Nil) -> False
    }
    case shows {
      True -> #(call, [updated, ..shown])
      False -> #(call, shown)
    }
  })
}

pub fn deliver(call: Call, notices: List(Notice)) -> Nil {
  list.each(notices, fn(notice) {
    case dict.get(call.sessions, notice.session) {
      Ok(member) ->
        case notice {
          model.Notice(event:, payload:, ..) ->
            process.send(member.inbox, session.Dispatch(event, payload))
          model.AskServer(key:, ..) -> request.ping(member.inbox, key)
        }
      Error(Nil) -> Nil
    }
  })
}
