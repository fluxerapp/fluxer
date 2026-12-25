// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/channel.{type Channel}
import fluxer_gateway/core/id.{type ChannelId, type GuildId}
import fluxer_gateway/core/json_tree
import fluxer_gateway/core/voice_key
import fluxer_gateway/util/decode as edge
import fluxer_gateway/voice/entry.{type Entry, Flags}
import gleam/bool
import gleam/dynamic/decode.{type Decoder}
import gleam/json
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

pub fn entries(
  guild: GuildId,
  rows: List(BitArray),
  lookup: fn(ChannelId) -> Option(Channel),
) -> List(Entry) {
  list.filter_map(rows, fn(row) {
    use value <- result.try(entry_of(guild, row))
    case option.then(entry.channel(value), lookup) {
      Some(found) ->
        case channel.is_stage(found) {
          True -> Error(Nil)
          False -> Ok(value)
        }
      None -> Error(Nil)
    }
  })
}

pub fn entry_of(guild: GuildId, row: BitArray) -> Result(Entry, Nil) {
  json.parse_bits(row, row_decoder(guild))
  |> result.replace_error(Nil)
  |> result.flatten
}

fn row_decoder(guild: GuildId) -> Decoder(Result(Entry, Nil)) {
  use channel <- decode.field("channel_id", edge.channel_id())
  use user <- decode.field("user_id", edge.user_id())
  use connection <- decode.field("connection_id", decode.string)
  use session_id <- decode.optional_field(
    "session_id",
    None,
    decode.optional(decode.string),
  )
  use member <- decode.optional_field(
    "member",
    None,
    decode.optional(decode.dynamic),
  )
  use mute <- flag("mute")
  use deaf <- flag("deaf")
  use self_mute <- flag("self_mute")
  use self_deaf <- flag("self_deaf")
  use self_video <- flag("self_video")
  use self_stream <- flag("self_stream")
  use viewer_stream_keys <- decode.optional_field(
    "viewer_stream_keys",
    None,
    decode.optional(decode.list(decode.string)),
  )
  use is_mobile <- flag("is_mobile")
  use suppress <- flag("suppress")
  use e2ee_capable <- flag("e2ee_capable")
  use fluxer_voice <- flag("fluxer_voice")
  use minor <- flag("minor")
  use version <- decode.optional_field("version", 0, decode.int)
  use region <- decode.optional_field(
    "region_id",
    None,
    decode.optional(decode.string),
  )
  use server <- decode.optional_field(
    "server_id",
    None,
    decode.optional(decode.string),
  )
  decode.success({
    use <- bool.guard(!fluxer_voice, Error(Nil))
    use connection_id <- result.map(voice_key.connection_id(connection))
    entry.new(
      user:,
      guild: Some(guild),
      channel:,
      connection_id:,
      session_id:,
      flags: Flags(
        self_mute:,
        self_deaf:,
        self_video:,
        self_stream:,
        is_mobile:,
        suppress:,
      ),
      mute:,
      deaf:,
    )
    |> entry.set_fluxer_voice(True)
    |> entry.set_fluxer_voice_capable(True)
    |> entry.set_e2ee_capable(e2ee_capable)
    |> entry.set_minor(minor)
    |> entry.set_member(
      option.map(member, fn(found) {
        json_tree.to_raw(json_tree.from_term(found))
      }),
    )
    |> entry.set_routing(region, server)
    |> entry.set_viewer_stream_keys(option.unwrap(viewer_stream_keys, []))
    |> entry.succeed(version - 1)
  })
}

fn flag(key: String, next: fn(Bool) -> Decoder(a)) -> Decoder(a) {
  decode.optional_field(key, False, decode.bool, next)
}
