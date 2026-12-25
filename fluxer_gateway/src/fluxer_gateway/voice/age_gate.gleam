// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/channel.{type Channel}
import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/guild.{type GuildFacts} as core_guild
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/voice/client_update
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/option.{type Option, None, Some}
import gleam/result

pub fn restricted(
  facts: GuildFacts,
  lookup: fn(ChannelId) -> Option(Channel),
  channel_id: ChannelId,
) -> Bool {
  core_guild.is_age_restricted(facts)
  || case lookup(channel_id) {
    None -> False
    Some(found) ->
      case explicit(found) {
        Some(value) -> value
        None -> inherited(lookup, found)
      }
  }
}

pub type Ask {
  Ask(user: UserId, channel: Option(ChannelId), adult: Option(Bool))
}

pub fn ask(user: UserId, data: Dynamic) -> Ask {
  case decode.run(data, client_update.decoder()) {
    Ok(update) ->
      Ask(
        user:,
        channel: result.unwrap(update.channel, None),
        adult: update.adult,
      )
    Error(_) -> Ask(user:, channel: None, adult: None)
  }
}

pub fn admit(
  facts: GuildFacts,
  lookup: fn(ChannelId) -> Option(Channel),
  fluxer_voice_room: fn(ChannelId) -> Bool,
  ask: Ask,
) -> Result(Nil, GatewayError) {
  case ask.channel, ask.adult {
    Some(channel_id), Some(False) ->
      case
        fluxer_voice_room(channel_id) && restricted(facts, lookup, channel_id)
      {
        True -> Error(error.VoiceAgeRestricted)
        False -> Ok(Nil)
      }
    _, _ -> Ok(Nil)
  }
}

fn inherited(lookup: fn(ChannelId) -> Option(Channel), found: Channel) -> Bool {
  case channel.kind(found), channel.parent(found) {
    channel.Category, _ | _, None -> False
    _, Some(parent) ->
      lookup(parent)
      |> option.then(explicit)
      |> option.unwrap(False)
  }
}

fn explicit(found: Channel) -> Option(Bool) {
  case channel.nsfw(found) {
    channel.AdultOnly -> Some(True)
    channel.SafeForWork -> Some(False)
    channel.InheritNsfw -> None
  }
}
