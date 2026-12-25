// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/session.{type SessionRef}
import fluxer_gateway/core/voice_key
import fluxer_gateway/guild/rpc as guild_rpc
import fluxer_gateway/voice/call/manager
import fluxer_gateway/voice/call/server as call_server
import fluxer_gateway/voice/guild_state
import fluxer_gateway/voice/stream/model.{
  type Answer, type Mode, type StreamCall, Commit, Created, Done, Joining, Pause,
  Prepare, Ready, Refused, Stop,
}
import fluxer_gateway/voice/stream/request.{type Request}
import fluxer_gateway/voice/stream/wire
import fluxer_gateway/voice/stream_key.{type Owned}
import fluxer_gateway/voice/token
import gleam/dynamic.{type Dynamic}
import gleam/erlang/process
import gleam/json
import gleam/option.{Some}
import gleam/result

fn call_timeout_ms() -> Int {
  durations.voice().rpc_call_timeout_ms
}

pub fn refuse(me: SessionRef, key: String, reason: wire.Reason) -> Nil {
  send(me, wire.delete_event, wire.delete(key, reason, False))
}

pub fn unserved(me: SessionRef, op: session.StreamOp, data: Dynamic) -> Nil {
  case request.decode(op, data, me.user) {
    Ok(found) -> outage(me, stream_key.owned_text(request.key(found)))
    Error(refusal) -> refuse(me, refusal.key, refusal.reason)
  }
}

pub fn run(me: SessionRef, found: Request) -> Nil {
  let key = request.key(found)
  let text = stream_key.owned_text(key)
  let session_id = session.session_id_to_string(me.id)
  case found {
    request.Create(..) -> open(me, key, model.Publish, joining_retries)
    request.Watch(..) -> open(me, key, model.View, joining_retries)
    request.Ping(..) -> ping(me, key, joining_retries)
    request.Delete(..) ->
      case ask(key, Stop(me.user, session_id, text)) {
        Ok(Done) -> Nil
        Ok(_) -> refuse(me, text, wire.UserRequested)
        Error(Nil) -> outage(me, text)
      }
    request.SetPaused(paused:, ..) -> {
      let _ = ask(key, Pause(me.user, session_id, text, paused))
      Nil
    }
  }
}

fn open(me: SessionRef, key: Owned, mode: Mode, left: Int) -> Nil {
  let text = stream_key.owned_text(key)
  let session_id = session.session_id_to_string(me.id)
  case ask(key, Prepare(me.user, session_id, text, mode)) {
    Error(Nil) -> outage(me, text)
    Ok(Refused(reason)) -> refuse(me, text, reason)
    Ok(Ready(
      connection:,
      owner_connection:,
      region:,
      server_id:,
      authorized_us:,
      ..,
    )) ->
      case
        mint(
          me,
          key,
          connection,
          owner_connection,
          region,
          server_id,
          authorized_us,
          mode,
        )
      {
        Error(reason) ->
          case placing(reason, left) {
            True -> {
              process.sleep(joining_retry_ms)
              open(me, key, mode, left - 1)
            }
            False -> outage(me, text)
          }
        Ok(granted) ->
          case ask(key, Commit(me.user, session_id, text, connection, mode)) {
            Ok(Created(object)) -> {
              send(me, wire.create_event, wire.object(object))
              send(
                me,
                wire.server_update_event,
                wire.server_update(
                  text,
                  stream_key.owned_guild(key),
                  granted.token,
                  Some(granted.endpoint),
                ),
              )
            }
            Ok(Refused(reason)) -> refuse(me, text, reason)
            Ok(_) | Error(Nil) -> outage(me, text)
          }
      }
    Ok(_) -> outage(me, text)
  }
}

fn ping(me: SessionRef, key: Owned, left: Int) -> Nil {
  let text = stream_key.owned_text(key)
  let session_id = session.session_id_to_string(me.id)
  case ask(key, Prepare(me.user, session_id, text, model.Ping)) {
    Ok(Ready(
      connection:,
      owner_connection:,
      region:,
      server_id:,
      authorized_us:,
      ..,
    )) ->
      case
        mint(
          me,
          key,
          connection,
          owner_connection,
          region,
          server_id,
          authorized_us,
          model.Ping,
        )
      {
        Ok(granted) ->
          send(
            me,
            wire.server_update_event,
            wire.server_update(
              text,
              stream_key.owned_guild(key),
              granted.token,
              Some(granted.endpoint),
            ),
          )
        Error(reason) ->
          case placing(reason, left) {
            True -> {
              process.sleep(joining_retry_ms)
              ping(me, key, left - 1)
            }
            False -> Nil
          }
      }
    Ok(Refused(reason)) -> refuse(me, text, reason)
    Ok(_) | Error(Nil) -> Nil
  }
}

fn placing(reason: GatewayError, left: Int) -> Bool {
  left > 0 && reason == error.VoiceTokenFailed
}

fn mint(
  me: SessionRef,
  key: Owned,
  connection,
  owner_connection,
  region: String,
  server_id,
  authorized_us,
  mode: Mode,
) -> Result(token.StreamToken, GatewayError) {
  let role = case mode, stream_key.owned_owner(key) == me.user {
    model.Publish, _ | model.Ping, True -> token.Publisher
    model.View, _ | model.Ping, False -> token.Viewer
  }
  let text = stream_key.owned_text(key)
  token.fetch_stream(token.StreamRequest(
    key: text,
    rtc_server_id: wire.rtc_server_id(
      text,
      voice_key.connection_text(owner_connection),
    ),
    guild: stream_key.owned_guild(key),
    channel: stream_key.owned_channel(key),
    user: me.user,
    connection_id: connection,
    role:,
    region_id: region,
    server_id:,
    authorized_us:,
  ))
}

pub fn outage(me: SessionRef, key: String) -> Nil {
  send(me, wire.delete_event, wire.delete(key, wire.StreamEnded, True))
}

fn send(me: SessionRef, event: String, payload: RawJson) -> Nil {
  process.send(me.inbox, session.Dispatch(event, payload))
}

const joining_retry_ms = 250

const joining_retries = 40

fn ask(key: Owned, call: StreamCall) -> Result(Answer, Nil) {
  ask_joined(key, call, joining_retries)
}

fn ask_joined(key: Owned, call: StreamCall, left: Int) -> Result(Answer, Nil) {
  case ask_once(key, call) {
    Ok(Joining) if left > 0 -> {
      process.sleep(joining_retry_ms)
      ask_joined(key, call, left - 1)
    }
    Ok(Joining) -> Error(Nil)
    other -> other
  }
}

fn ask_once(key: Owned, call: StreamCall) -> Result(Answer, Nil) {
  let answer = case key {
    stream_key.GuildStream(guild:, ..) ->
      guild_rpc.voice_call(guild, guild_state.StreamOp(call))
      |> result.replace_error(Nil)
    stream_key.CallStream(channel:, ..) ->
      case manager.lookup(channel) {
        Ok(found) ->
          call_server.stream(found, call, call_timeout_ms())
          |> result.replace_error(Nil)
        Error(_) -> Error(Nil)
      }
  }
  use answer <- result.try(answer)
  json.parse(json.to_string(answer), model.answer_decoder())
  |> result.replace_error(Nil)
}
