// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type ChannelId, type GuildId, type UserId}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/util/decode as id_decode
import gleam/bit_array
import gleam/crypto
import gleam/dynamic/decode.{type Decoder}
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}

pub const create_event = "STREAM_CREATE"

pub const server_update_event = "STREAM_SERVER_UPDATE"

pub const update_event = "STREAM_UPDATE"

pub const delete_event = "STREAM_DELETE"

pub type Reason {
  UserRequested
  StreamEnded
  StreamFull
  Unauthorized
  SafetyGuildRateLimited
  ParseFailed
  InvalidChannel
}

pub type Rtc {
  Rtc(server_id: String, channel_id: ChannelId)
}

pub type Object {
  Object(
    key: String,
    rtc: Option(Rtc),
    region: String,
    viewer_ids: List(UserId),
    paused: Bool,
  )
}

pub fn reason_text(reason: Reason) -> String {
  case reason {
    UserRequested -> "user_requested"
    StreamEnded -> "stream_ended"
    StreamFull -> "stream_full"
    Unauthorized -> "unauthorized"
    SafetyGuildRateLimited -> "safety_guild_rate_limited"
    ParseFailed -> "parse_failed"
    InvalidChannel -> "invalid_channel"
  }
}

pub fn reason_of(text: String) -> Result(Reason, Nil) {
  [
    UserRequested,
    StreamEnded,
    StreamFull,
    Unauthorized,
    SafetyGuildRateLimited,
    ParseFailed,
    InvalidChannel,
  ]
  |> list.find(fn(reason) { reason_text(reason) == text })
}

pub fn rtc_server_id(key: String, owner_connection: String) -> String {
  case
    crypto.hash(
      crypto.Sha256,
      bit_array.from_string(key <> "\n" <> owner_connection),
    )
  {
    <<_:1, value:63, _:bits>> -> int.to_string(int.max(value, 2))
    _ -> "2"
  }
}

pub fn object_json(object: Object) -> Json {
  let rtc = case object.rtc {
    Some(Rtc(server_id:, channel_id:)) -> [
      #("rtc_server_id", json.string(server_id)),
      #("rtc_channel_id", id.channel_json(channel_id)),
    ]
    None -> []
  }
  json.object(
    list.flatten([
      [#("stream_key", json.string(object.key))],
      rtc,
      [
        #("region", json.string(object.region)),
        #("viewer_ids", json.array(object.viewer_ids, id.user_json)),
        #("paused", json.bool(object.paused)),
      ],
    ]),
  )
}

pub fn object_decoder() -> Decoder(Object) {
  use key <- decode.field("stream_key", decode.string)
  use server_id <- decode.optional_field(
    "rtc_server_id",
    None,
    decode.map(decode.string, Some),
  )
  use channel_id <- decode.optional_field(
    "rtc_channel_id",
    None,
    decode.map(id_decode.channel_id(), Some),
  )
  use region <- decode.field("region", decode.string)
  use viewer_ids <- decode.field("viewer_ids", decode.list(id_decode.user_id()))
  use paused <- decode.field("paused", decode.bool)
  let rtc = case server_id, channel_id {
    Some(server_id), Some(channel_id) -> Some(Rtc(server_id:, channel_id:))
    _, _ -> None
  }
  decode.success(Object(key:, rtc:, region:, viewer_ids:, paused:))
}

pub fn object(object: Object) -> RawJson {
  raw_json.from_json(object_json(object))
}

pub fn server_update(
  key: String,
  guild: Option(GuildId),
  token: String,
  endpoint: Option(String),
) -> RawJson {
  json.object([
    #("token", json.string(token)),
    #("stream_key", json.string(key)),
    #("guild_id", json.nullable(guild, id.guild_json)),
    #("endpoint", json.nullable(endpoint, json.string)),
  ])
  |> raw_json.from_json
}

pub fn delete(key: String, reason: Reason, unavailable: Bool) -> RawJson {
  let outage = case unavailable {
    True -> [#("unavailable", json.bool(True))]
    False -> []
  }
  json.object([
    #("stream_key", json.string(key)),
    #("reason", json.string(reason_text(reason))),
    ..outage
  ])
  |> raw_json.from_json
}
