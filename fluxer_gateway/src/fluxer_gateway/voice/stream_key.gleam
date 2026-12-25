// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/id.{type ChannelId, type GuildId, type UserId}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/store.{type Store}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string

const max_keys = 256

pub type Scope {
  GuildScope(GuildId)
  DmScope
}

pub type StreamKey {
  StreamKey(scope: Scope, channel: ChannelId, connection_id: ConnectionId)
}

pub type Owned {
  GuildStream(guild: GuildId, channel: ChannelId, owner: UserId)
  CallStream(channel: ChannelId, owner: UserId)
}

pub fn parse_owned(text: String) -> Result(Owned, Nil) {
  case string.split(text, ":") {
    ["guild", guild, channel, owner] -> {
      use guild <- result.try(canonical(guild, id.parse_guild_id))
      use channel <- result.try(canonical(channel, id.parse_channel_id))
      use owner <- result.try(canonical(owner, id.parse_user_id))
      Ok(GuildStream(guild:, channel:, owner:))
    }
    ["call", channel, owner] -> {
      use channel <- result.try(canonical(channel, id.parse_channel_id))
      use owner <- result.try(canonical(owner, id.parse_user_id))
      Ok(CallStream(channel:, owner:))
    }
    _ -> Error(Nil)
  }
}

fn canonical(
  text: String,
  parse: fn(String) -> Result(a, e),
) -> Result(a, Nil) {
  case string.starts_with(text, "0") || text == "" {
    True -> Error(Nil)
    False -> parse(text) |> result.replace_error(Nil)
  }
}

pub fn owned(
  guild: Option(GuildId),
  channel: ChannelId,
  owner: UserId,
) -> Owned {
  case guild {
    Some(guild) -> GuildStream(guild:, channel:, owner:)
    None -> CallStream(channel:, owner:)
  }
}

pub fn owned_text(key: Owned) -> String {
  case key {
    GuildStream(guild:, channel:, owner:) ->
      "guild:"
      <> id.guild_id_to_string(guild)
      <> ":"
      <> id.channel_id_to_string(channel)
      <> ":"
      <> id.user_id_to_string(owner)
    CallStream(channel:, owner:) ->
      "call:"
      <> id.channel_id_to_string(channel)
      <> ":"
      <> id.user_id_to_string(owner)
  }
}

pub fn owned_guild(key: Owned) -> Option(GuildId) {
  case key {
    GuildStream(guild:, ..) -> Some(guild)
    CallStream(..) -> None
  }
}

pub fn owned_channel(key: Owned) -> ChannelId {
  case key {
    GuildStream(channel:, ..) | CallStream(channel:, ..) -> channel
  }
}

pub fn owned_owner(key: Owned) -> UserId {
  case key {
    GuildStream(owner:, ..) | CallStream(owner:, ..) -> owner
  }
}

pub fn parse(text: String) -> Result(StreamKey, Nil) {
  case string.split(text, ":") {
    [scope, channel, connection_id] if channel != "" -> {
      use connection_id <- result.try(voice_key.connection_id(connection_id))
      use channel <- result.try(
        id.parse_channel_id(channel) |> result.replace_error(Nil),
      )
      use scope <- result.try(case scope {
        "dm" -> Ok(DmScope)
        _ ->
          id.parse_guild_id(scope)
          |> result.map(GuildScope)
          |> result.replace_error(Nil)
      })
      Ok(StreamKey(scope:, channel:, connection_id:))
    }
    _ -> Error(Nil)
  }
}

pub fn bound(keys: List(String)) -> List(String) {
  keys
  |> list.unique
  |> list.take(max_keys)
}

pub fn validate(
  keys: List(String),
  guild: Option(GuildId),
  channel: ChannelId,
  states: Store(Entry),
) -> Result(List(String), GatewayError) {
  keys
  |> list.try_map(fn(key) { validate_one(key, guild, channel, states) })
  |> result.map(fn(found) { bound(option.values(found)) })
}

fn validate_one(
  key: String,
  guild: Option(GuildId),
  channel: ChannelId,
  states: Store(Entry),
) -> Result(Option(String), GatewayError) {
  case parse(key) {
    Error(Nil) -> Error(error.VoiceInvalidState)
    Ok(parsed) -> {
      let scope_ok = case parsed.scope, guild {
        GuildScope(_), None -> True
        GuildScope(owner), Some(guild) -> owner == guild
        DmScope, _ -> False
      }
      case scope_ok && parsed.channel == channel {
        False -> Error(error.VoiceInvalidState)
        True -> Ok(stream_owner(key, parsed, channel, states))
      }
    }
  }
}

pub fn validate_dm(
  keys: List(String),
  channel: ChannelId,
  states: Store(Entry),
) -> Result(List(String), GatewayError) {
  keys
  |> list.try_map(fn(key) {
    case parse(key) {
      Ok(StreamKey(DmScope, parsed_channel, _) as parsed)
        if parsed_channel == channel
      -> Ok(stream_owner(key, parsed, channel, states))
      _ -> Error(error.VoiceInvalidState)
    }
  })
  |> result.map(fn(found) { bound(option.values(found)) })
}

fn stream_owner(
  key: String,
  parsed: StreamKey,
  channel: ChannelId,
  states: Store(Entry),
) -> Option(String) {
  case store.by_connection(states, parsed.connection_id) {
    Ok(#(_, owner)) ->
      case entry.in_channel(owner, channel) {
        True -> Some(key)
        False -> None
      }
    Error(Nil) -> None
  }
}
