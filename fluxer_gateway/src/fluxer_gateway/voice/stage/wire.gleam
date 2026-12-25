// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type ChannelId, type GuildId}
import fluxer_gateway/core/member.{type Member}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/voice_key
import fluxer_gateway/voice/entry
import fluxer_gateway/voice/stage/model.{
  type Counts, type Instance, type Listener, Instance,
}
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string

pub fn timestamp(ms: Int) -> String {
  let seconds = floor_div(ms, 1000)
  let millis = ms - seconds * 1000
  let days = floor_div(seconds, 86_400)
  let of_day = seconds - days * 86_400
  let #(year, month, day) = civil(days)
  string.concat([
    pad(year, 4),
    "-",
    pad(month, 2),
    "-",
    pad(day, 2),
    "T",
    pad(of_day / 3600, 2),
    ":",
    pad(of_day % 3600 / 60, 2),
    ":",
    pad(of_day % 60, 2),
    ".",
    pad(millis, 3),
    "000+00:00",
  ])
}

fn floor_div(a: Int, b: Int) -> Int {
  case a >= 0 {
    True -> a / b
    False -> { a - b + 1 } / b
  }
}

fn civil(days: Int) -> #(Int, Int, Int) {
  let z = days + 719_468
  let era = floor_div(z, 146_097)
  let doe = z - era * 146_097
  let yoe = { doe - doe / 1460 + doe / 36_524 - doe / 146_096 } / 365
  let doy = doe - { 365 * yoe + yoe / 4 - yoe / 100 }
  let mp = { 5 * doy + 2 } / 153
  let day = doy - { 153 * mp + 2 } / 5 + 1
  let month = case mp < 10 {
    True -> mp + 3
    False -> mp - 9
  }
  let year = yoe + era * 400
  case month <= 2 {
    True -> #(year + 1, month, day)
    False -> #(year, month, day)
  }
}

fn pad(value: Int, width: Int) -> String {
  string.pad_start(int.to_string(value), width, "0")
}

pub fn instance_of(raw: RawJson) -> Result(Instance, Nil) {
  use instance_id <- result.try(
    raw_json.field(raw, "id") |> result.try(raw_json.snowflake),
  )
  use channel_raw <- result.try(
    raw_json.field(raw, "channel_id") |> result.try(raw_json.snowflake),
  )
  use channel <- result.try(
    id.channel_id(channel_raw) |> result.replace_error(Nil),
  )
  let topic =
    raw_json.field(raw, "topic")
    |> result.try(raw_json.string)
    |> result.unwrap("")
  Ok(Instance(id: instance_id, channel:, topic:, raw: raw_json.flatten(raw)))
}

pub fn instance_delete(guild: GuildId, instance: Instance) -> RawJson {
  instance.raw
  |> raw_json.with_field("guild_id", raw_json.from_json(id.guild_json(guild)))
  |> result.unwrap(instance.raw)
}

pub fn counts(guild: GuildId, channel: ChannelId, value: Counts) -> RawJson {
  raw_json.from_json(
    json.object([
      #("guild_id", id.guild_json(guild)),
      #("channel_id", id.channel_json(channel)),
      ..counts_fields(value)
    ]),
  )
}

pub fn counts_entry(channel: ChannelId, value: Counts) -> Json {
  json.object([
    #("channel_id", id.channel_json(channel)),
    ..counts_fields(value)
  ])
}

fn counts_fields(value: Counts) -> List(#(String, Json)) {
  [
    #("listener_count", json.int(value.listeners)),
    #("speaker_count", json.int(value.speakers)),
    #("request_count", json.int(value.requests)),
    #("video_enabled", json.bool(value.video)),
  ]
}

pub fn voice_states_sync(
  guild: GuildId,
  channel: ChannelId,
  states: List(Json),
) -> RawJson {
  raw_json.from_json(
    json.object([
      #("guild_id", id.guild_json(guild)),
      #("channel_id", id.channel_json(channel)),
      #("voice_states", json.preprocessed_array(states)),
    ]),
  )
}

pub fn join_queued(
  guild: GuildId,
  channel: ChannelId,
  retry_after_ms: Int,
) -> RawJson {
  raw_json.from_json(
    json.object([
      #("guild_id", id.guild_json(guild)),
      #("channel_id", id.channel_json(channel)),
      #("retry_after_ms", json.int(retry_after_ms)),
    ]),
  )
}

pub fn listener_json(
  guild: GuildId,
  channel: Option(ChannelId),
  value: Listener,
  member: Option(Member),
) -> Json {
  json.object([
    #("guild_id", id.guild_json(guild)),
    #("channel_id", json.nullable(channel, id.channel_json)),
    #("user_id", id.user_json(value.user)),
    #("connection_id", voice_key.connection_json(value.connection)),
    #("session_id", json.string(value.session)),
    #(
      "member",
      json.nullable(member, fn(found) {
        member.wire(found)
        |> entry.patch_member(value.mute, value.deaf)
        |> raw_json.to_json
      }),
    ),
    #("mute", json.bool(value.mute)),
    #("deaf", json.bool(value.deaf)),
    #("self_mute", json.bool(value.self_mute)),
    #("self_deaf", json.bool(value.self_deaf)),
    #("self_video", json.bool(False)),
    #("self_stream", json.bool(False)),
    #("is_mobile", json.bool(value.is_mobile)),
    #("suppress", json.bool(model.suppressed(value))),
    #("viewer_stream_keys", json.preprocessed_array([])),
    #("e2ee_capable", json.bool(False)),
    #("p2p", json.bool(False)),
    #("version", json.int(value.version)),
    #(
      "request_to_speak_timestamp",
      json.nullable(model.request_at(value), fn(at) {
        json.string(timestamp(at))
      }),
    ),
    ..engine_field(value)
  ])
}

fn engine_field(value: Listener) -> List(#(String, Json)) {
  case value.fluxer_voice {
    True -> [#("fluxer_voice", json.bool(True))]
    False -> []
  }
}

pub fn listener_raw(
  guild: GuildId,
  channel: Option(ChannelId),
  value: Listener,
  member: Option(Member),
) -> RawJson {
  raw_json.from_json(listener_json(guild, channel, value, member))
}

pub fn listener_external(
  guild: GuildId,
  channel: ChannelId,
  value: Listener,
) -> Json {
  json.object([
    #("guild_id", id.guild_json(guild)),
    #("channel_id", id.channel_json(channel)),
    #("user_id", id.user_json(value.user)),
    #("connection_id", voice_key.connection_json(value.connection)),
    #("session_id", json.string(value.session)),
    #("mute", json.bool(value.mute)),
    #("deaf", json.bool(value.deaf)),
    #("self_mute", json.bool(value.self_mute)),
    #("self_deaf", json.bool(value.self_deaf)),
    #("self_video", json.bool(False)),
    #("self_stream", json.bool(False)),
    #("is_mobile", json.bool(value.is_mobile)),
    #("suppress", json.bool(model.suppressed(value))),
    #(
      "request_to_speak_timestamp",
      json.nullable(model.request_at(value), fn(at) {
        json.string(timestamp(at))
      }),
    ),
    #("version", json.int(value.version)),
    #("region_id", json.nullable(value.region_id, json.string)),
    #("server_id", json.nullable(value.server_id, json.string)),
    #("room", json.nullable(value.room, json.string)),
    #("shard", json.nullable(value.shard, json.string)),
    #("stage_role", json.string("audience")),
  ])
}

pub fn server_update(
  guild: GuildId,
  channel: ChannelId,
  connection: voice_key.ConnectionId,
  token: String,
  endpoint: String,
  room: Option(String),
  shard: Option(String),
) -> RawJson {
  raw_json.from_json(
    json.object(
      list.flatten([
        [
          #("token", json.string(token)),
          #("guild_id", id.guild_json(guild)),
          #("channel_id", id.channel_json(channel)),
          #("endpoint", json.string(endpoint)),
          #("connection_id", voice_key.connection_json(connection)),
        ],
        optional("room", room),
        case room {
          Some(_) -> [#("shard", json.nullable(shard_number(shard), json.int))]
          None -> []
        },
      ]),
    ),
  )
}

fn shard_number(shard: Option(String)) -> Option(Int) {
  case option.map(shard, int.parse) {
    Some(Ok(number)) if number > 0 -> Some(number)
    _ -> None
  }
}

fn optional(key: String, value: Option(String)) -> List(#(String, Json)) {
  case value {
    Some(text) -> [#(key, json.string(text))]
    None -> []
  }
}
