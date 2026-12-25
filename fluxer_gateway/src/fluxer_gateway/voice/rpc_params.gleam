// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/error.{type RpcError}
import fluxer_gateway/core/id.{type ChannelId, type GuildId, type UserId}
import fluxer_gateway/core/json_tree
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/guild/rpc/params.{type Params}
import fluxer_gateway/voice/guild_state.{type RpcCall}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

pub type GuildCall {
  GuildCall(guild: GuildId, call: RpcCall)
  EmptyStates
}

fn snowflake(params: Params, key: String) -> Result(Int, RpcError) {
  use value <- result.try(params.field(params, key))
  json_tree.snowflake(json_tree.from_raw(value))
  |> result.replace_error(error.InvalidParams)
}

fn guild_id(params: Params, key: String) -> Result(GuildId, RpcError) {
  use raw <- result.try(snowflake(params, key))
  id.guild_id(raw) |> result.replace_error(error.InvalidParams)
}

fn user_id(params: Params, key: String) -> Result(UserId, RpcError) {
  use raw <- result.try(snowflake(params, key))
  id.user_id(raw) |> result.replace_error(error.InvalidParams)
}

fn channel_id(params: Params, key: String) -> Result(ChannelId, RpcError) {
  use raw <- result.try(snowflake(params, key))
  id.channel_id(raw) |> result.replace_error(error.InvalidParams)
}

fn optional_channel(
  params: Params,
  key: String,
) -> Result(Option(ChannelId), RpcError) {
  use value <- result.try(params.field(params, key))
  case params.is_null(value) {
    True -> Ok(None)
    False ->
      json_tree.snowflake(json_tree.from_raw(value))
      |> result.try(fn(raw) { id.channel_id(raw) |> result.replace_error(Nil) })
      |> result.map(Some)
      |> result.replace_error(error.RpcInternalError)
  }
}

fn optional_text(params: Params, key: String) -> Option(String) {
  params.field(params, key)
  |> result.replace_error(Nil)
  |> result.try(params.string)
  |> option.from_result
}

fn optional_connection(params: Params) -> Option(ConnectionId) {
  optional_text(params, "connection_id")
  |> option.then(fn(text) {
    voice_key.connection_id(text) |> option.from_result
  })
}

fn bool_field(params: Params, key: String) -> Result(Bool, RpcError) {
  use value <- result.try(params.field(params, key))
  json_tree.bool(json_tree.from_raw(value))
  |> result.replace_error(error.RpcInternalError)
}

pub fn guild_call(
  method: String,
  params: Params,
) -> Result(GuildCall, RpcError) {
  case method {
    "guild.update_member_voice" -> {
      use guild <- result.try(guild_id(params, "guild_id"))
      use user <- result.try(user_id(params, "user_id"))
      use mute <- result.try(bool_field(params, "mute"))
      use deaf <- result.try(bool_field(params, "deaf"))
      Ok(GuildCall(guild, guild_state.MemberVoice(user, mute, deaf)))
    }
    "guild.move_member" -> {
      use guild <- result.try(guild_id(params, "guild_id"))
      use user <- result.try(user_id(params, "user_id"))
      use moderator <- result.try(user_id(params, "moderator_id"))
      use channel <- result.try(optional_channel(params, "channel_id"))
      Ok(GuildCall(
        guild,
        guild_state.MoveMember(
          user,
          moderator,
          channel,
          optional_connection(params),
        ),
      ))
    }
    "guild.get_voice_state" -> {
      use guild <- result.try(guild_id(params, "guild_id"))
      use user <- result.try(user_id(params, "user_id"))
      Ok(GuildCall(guild, guild_state.GetVoiceState(user)))
    }
    "guild.switch_voice_region" -> {
      use guild <- result.try(guild_id(params, "guild_id"))
      use channel <- result.try(channel_id(params, "channel_id"))
      Ok(GuildCall(guild, guild_state.SwitchRegion(channel)))
    }
    "guild.stage_instance_put" -> {
      use guild <- result.try(guild_id(params, "guild_id"))
      use instance <- result.try(params.field(params, "instance"))
      let actor = optional_user(params, "actor_id")
      let promote = bool_field(params, "promote_actor") |> result.unwrap(False)
      let update_only =
        bool_field(params, "update_only") |> result.unwrap(False)
      Ok(GuildCall(
        guild,
        guild_state.Stage(guild_state.InstancePut(
          instance,
          actor,
          promote,
          update_only,
        )),
      ))
    }
    "guild.stage_instance_remove" -> {
      use guild <- result.try(guild_id(params, "guild_id"))
      use channel <- result.try(channel_id(params, "channel_id"))
      let instance_id = snowflake(params, "instance_id") |> option.from_result
      let reason = case optional_text(params, "reason") {
        Some("auto") -> guild_state.AutoClosed
        Some("channel_delete") -> guild_state.ChannelDeleted
        _ -> guild_state.Deleted
      }
      let disconnect_all =
        bool_field(params, "disconnect_all") |> result.unwrap(False)
      Ok(GuildCall(
        guild,
        guild_state.Stage(guild_state.InstanceRemove(
          channel:,
          instance_id:,
          reason:,
          disconnect_all:,
        )),
      ))
    }
    "guild.voice_stage_update" -> {
      use guild <- result.try(guild_id(params, "guild_id"))
      use channel <- result.try(channel_id(params, "channel_id"))
      use target <- result.try(user_id(params, "target_id"))
      use actor <- result.try(user_id(params, "actor_id"))
      let suppress = bool_field(params, "suppress") |> option.from_result
      let request = case params.field(params, "request_ts") {
        Error(_) -> guild_state.KeepRequest
        Ok(value) ->
          case params.is_null(value) {
            True -> guild_state.ClearRequest
            False ->
              case params.flexible_int(value) {
                Ok(at) -> guild_state.SetRequest(at)
                Error(Nil) -> guild_state.KeepRequest
              }
          }
      }
      let flag = fn(key) { bool_field(params, key) |> result.unwrap(False) }
      Ok(GuildCall(
        guild,
        guild_state.Stage(guild_state.StageUpdate(
          channel:,
          target:,
          actor:,
          suppress:,
          request:,
          actor_can_mute: flag("actor_can_mute"),
          actor_can_request: flag("actor_can_request"),
          actor_is_moderator: flag("actor_is_moderator"),
          target_is_bot: flag("target_is_bot"),
        )),
      ))
    }
    "guild.voice_confirm_joins" -> {
      use guild <- result.try(guild_id(params, "guild_id"))
      use seen <- result.try(seen_list(params, "confirms"))
      Ok(GuildCall(guild, guild_state.Stage(guild_state.ConfirmJoins(seen))))
    }
    "guild.voice_left_batch" -> {
      use guild <- result.try(guild_id(params, "guild_id"))
      use seen <- result.try(seen_list(params, "leaves"))
      Ok(GuildCall(guild, guild_state.Stage(guild_state.LeftBatch(seen))))
    }
    "guild.voice_stage_reissue" -> {
      use guild <- result.try(guild_id(params, "guild_id"))
      use channel <- result.try(channel_id(params, "channel_id"))
      use server_id <- result.try(server_id(params, "server_id"))
      use limit <- result.try(reissue_limit(params, "limit"))
      Ok(GuildCall(
        guild,
        guild_state.Stage(guild_state.ReissueListeners(
          channel:,
          server_id:,
          limit:,
        )),
      ))
    }
    _ -> Error(error.UnknownMethod(method))
  }
}

const max_seen = 5000

fn server_id(params: Params, key: String) -> Result(String, RpcError) {
  case optional_text(params, key) {
    Some(found) if found != "" -> Ok(found)
    _ -> Error(error.InvalidParams)
  }
}

fn reissue_limit(params: Params, key: String) -> Result(Int, RpcError) {
  use value <- result.try(params.field(params, key))
  case params.flexible_int(value) {
    Ok(limit) if limit >= 0 -> Ok(int.min(limit, max_seen))
    _ -> Error(error.InvalidParams)
  }
}

fn optional_user(params: Params, key: String) -> Option(UserId) {
  user_id(params, key) |> option.from_result
}

fn seen_list(
  params: Params,
  key: String,
) -> Result(List(guild_state.Seen), RpcError) {
  use value <- result.try(params.field(params, key))
  use items <- result.try(
    params.items(value) |> result.replace_error(error.InvalidParams),
  )
  case list.length(items) > max_seen {
    True -> Error(error.InvalidParams)
    False -> Ok(list.filter_map(items, seen))
  }
}

fn seen(item: RawJson) -> Result(guild_state.Seen, Nil) {
  let tree = json_tree.from_raw(item)
  use user_raw <- result.try(json_tree.snowflake_field(tree, "user_id"))
  use user <- result.try(id.user_id(user_raw) |> result.replace_error(Nil))
  use text <- result.try(
    json_tree.field(tree, "connection_id") |> result.try(json_tree.string),
  )
  use connection <- result.try(voice_key.connection_id(text))
  let room =
    json_tree.field(tree, "room")
    |> result.try(json_tree.string)
    |> option.from_result
  let nonce =
    json_tree.field(tree, "token_nonce")
    |> result.try(json_tree.string)
    |> option.from_result
  Ok(guild_state.Seen(user:, connection:, room:, nonce:))
}
