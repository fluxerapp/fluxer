// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/guild/data.{type GuildData, GuildData}
import fluxer_gateway/guild/data/decode as data_decode
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/list
import gleam/result

pub fn sound_upsert(guild_data: GuildData, event: Dynamic) -> GuildData {
  upsert(guild_data, [data_decode.raw(event)])
}

pub fn sound_delete(guild_data: GuildData, event: Dynamic) -> GuildData {
  case decode.run(event, decode.at(["sound_id"], decode.dynamic)) {
    Ok(value) ->
      case raw_json.snowflake(data_decode.raw(value)) {
        Ok(wanted) ->
          set_sounds(
            guild_data,
            list.filter(sounds(guild_data), fn(row) {
              sound_id_of(row) != Ok(wanted)
            }),
          )
        Error(Nil) -> guild_data
      }
    Error(_) -> guild_data
  }
}

pub fn sounds_update(guild_data: GuildData, event: Dynamic) -> GuildData {
  decode.run(event, decode.at(["soundboard_sounds"], decode.dynamic))
  |> result.replace_error(Nil)
  |> data_decode.raw_list
  |> raw_json.items
  |> result.unwrap([])
  |> upsert(guild_data, _)
}

fn upsert(guild_data: GuildData, rows: List(RawJson)) -> GuildData {
  list.fold(rows, sounds(guild_data), upsert_row)
  |> set_sounds(guild_data, _)
}

fn upsert_row(current: List(RawJson), row: RawJson) -> List(RawJson) {
  case sound_id_of(row) {
    Error(Nil) -> current
    Ok(wanted) -> put_row(current, row, wanted)
  }
}

fn put_row(current: List(RawJson), row: RawJson, wanted: Int) -> List(RawJson) {
  let same = fn(old) { sound_id_of(old) == Ok(wanted) }
  case list.any(current, same) {
    True ->
      list.map(current, fn(old) {
        case same(old) {
          True -> row
          False -> old
        }
      })
    False -> list.append(current, [row])
  }
}

fn sounds(guild_data: GuildData) -> List(RawJson) {
  raw_json.items(guild_data.soundboard_sounds) |> result.unwrap([])
}

fn set_sounds(guild_data: GuildData, rows: List(RawJson)) -> GuildData {
  GuildData(
    ..guild_data,
    soundboard_sounds: raw_json.array(rows) |> raw_json.flatten,
  )
}

fn sound_id_of(row: RawJson) -> Result(Int, Nil) {
  raw_json.field(row, "sound_id") |> result.try(raw_json.snowflake)
}
