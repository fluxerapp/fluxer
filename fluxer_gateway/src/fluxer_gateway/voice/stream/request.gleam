// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/cluster/wire as cluster_wire
import fluxer_gateway/core/id.{type ChannelId, type GuildId, type UserId}
import fluxer_gateway/core/session.{type SessionInbox, type StreamOp}
import fluxer_gateway/util/decode as edge
import fluxer_gateway/voice/stream/wire.{type Reason}
import fluxer_gateway/voice/stream_key.{type Owned}
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode.{type Decoder}
import gleam/erlang/process.{type Subject}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string

const max_key_bytes = 256

const max_region_bytes = 64

pub type Request {
  Create(key: Owned, preferred_region: Option(String))
  Delete(key: Owned)
  Watch(key: Owned)
  Ping(key: Owned)
  SetPaused(key: Owned, paused: Bool)
}

pub type Refusal {
  Refusal(key: String, reason: Reason)
}

pub fn key(request: Request) -> Owned {
  request.key
}

pub fn decode(
  op: StreamOp,
  data: Dynamic,
  user: UserId,
) -> Result(Request, Refusal) {
  case op {
    session.StreamCreate -> create(data, user)
    session.StreamDelete -> keyed(data) |> result.map(Delete)
    session.StreamWatch -> keyed(data) |> result.map(Watch)
    session.StreamPing -> keyed(data) |> result.map(Ping)
    session.StreamSetPaused -> {
      use key <- result.try(keyed(data))
      case decode.run(data, decode.at(["paused"], decode.bool)) {
        Ok(paused) -> Ok(SetPaused(key:, paused:))
        Error(_) -> Error(Refusal(stream_key.owned_text(key), wire.ParseFailed))
      }
    }
  }
}

type CreateFields {
  CreateFields(
    kind: String,
    guild: Option(GuildId),
    channel: ChannelId,
    preferred_region: Option(String),
  )
}

fn create_fields() -> Decoder(CreateFields) {
  use kind <- decode.field("type", decode.string)
  use guild <- decode.optional_field(
    "guild_id",
    None,
    decode.optional(edge.guild_id()),
  )
  use channel <- decode.field("channel_id", edge.channel_id())
  use preferred_region <- decode.optional_field(
    "preferred_region",
    None,
    decode.optional(decode.string),
  )
  decode.success(CreateFields(kind:, guild:, channel:, preferred_region:))
}

fn create(data: Dynamic, user: UserId) -> Result(Request, Refusal) {
  case decode.run(data, create_fields()) {
    Error(_) -> Error(Refusal("", wire.ParseFailed))
    Ok(CreateFields(kind:, guild:, channel:, preferred_region:)) -> {
      let key = stream_key.owned(guild, channel, user)
      let region = case preferred_region {
        Some(text) ->
          case string.code_unit_size(text) <= max_region_bytes {
            True -> Some(text)
            False -> None
          }
        None -> None
      }
      case kind, guild {
        "guild", Some(_) | "call", None ->
          Ok(Create(key:, preferred_region: region))
        _, _ -> Error(Refusal(stream_key.owned_text(key), wire.InvalidChannel))
      }
    }
  }
}

fn keyed(data: Dynamic) -> Result(Owned, Refusal) {
  case decode.run(data, decode.at(["stream_key"], decode.string)) {
    Error(_) -> Error(Refusal("", wire.ParseFailed))
    Ok(text) ->
      case string.code_unit_size(text) <= max_key_bytes {
        False -> Error(Refusal("", wire.ParseFailed))
        True ->
          stream_key.parse_owned(text)
          |> result.replace_error(Refusal(text, wire.ParseFailed))
      }
  }
}

pub fn ping_message(key: String) -> session.SessionInbox {
  socket_op(session.StreamPing, [keyed_field(key)])
}

pub fn ping(inbox: Subject(SessionInbox), key: String) -> Nil {
  case process.subject_owner(inbox) {
    Ok(pid) ->
      case cluster_wire.pid_speaks(pid, cluster_wire.stream_epoch) {
        True -> process.send(inbox, ping_message(key))
        False -> Nil
      }
    Error(Nil) -> Nil
  }
}

pub fn message(request: Request) -> session.SessionInbox {
  let text = stream_key.owned_text(request.key)
  case request {
    Create(key:, preferred_region:) ->
      socket_op(session.StreamCreate, [
        #("type", case stream_key.owned_guild(key) {
          Some(_) -> dynamic.string("guild")
          None -> dynamic.string("call")
        }),
        #("guild_id", case stream_key.owned_guild(key) {
          Some(guild) -> dynamic.string(id.guild_id_to_string(guild))
          None -> dynamic.nil()
        }),
        #(
          "channel_id",
          dynamic.string(id.channel_id_to_string(stream_key.owned_channel(key))),
        ),
        #("preferred_region", case preferred_region {
          Some(region) -> dynamic.string(region)
          None -> dynamic.nil()
        }),
      ])
    Delete(..) -> socket_op(session.StreamDelete, [keyed_field(text)])
    Watch(..) -> socket_op(session.StreamWatch, [keyed_field(text)])
    Ping(..) -> socket_op(session.StreamPing, [keyed_field(text)])
    SetPaused(paused:, ..) ->
      socket_op(session.StreamSetPaused, [
        keyed_field(text),
        #("paused", dynamic.bool(paused)),
      ])
  }
}

fn keyed_field(key: String) -> #(String, Dynamic) {
  #("stream_key", dynamic.string(key))
}

fn socket_op(
  op: StreamOp,
  fields: List(#(String, Dynamic)),
) -> session.SessionInbox {
  session.SocketOp(session.StreamRequest(
    op,
    dynamic.properties(
      list.map(fields, fn(field) { #(dynamic.string(field.0), field.1) }),
    ),
  ))
}
