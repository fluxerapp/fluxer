// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/error.{type RpcError, RpcFailed}
import fluxer_gateway/core/guild as core_guild
import fluxer_gateway/core/id.{type UserId}
import fluxer_gateway/guild/data
import fluxer_gateway/guild/inbox
import fluxer_gateway/guild/members/search
import fluxer_gateway/guild/read_model.{type View}
import fluxer_gateway/guild/rpc/infra
import fluxer_gateway/guild/rpc/params.{type Params} as rpc_params
import fluxer_gateway/perms
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

const default_limit = 1000

const max_limit = 5000

const validation_error = "resolve_mention_sources_page_validation_error"

type Request {
  Request(guild: id.GuildId, page: inbox.MentionPage)
}

pub fn handle(params: Params) -> Result(Json, RpcError) {
  case parse(params) {
    Error(Nil) -> Error(RpcFailed(validation_error))
    Ok(Request(guild:, page:)) ->
      case large_view(guild, page) {
        Some(view) -> Ok(from_view(view, page))
        None -> ask(guild, page)
      }
  }
}

fn ask(guild: id.GuildId, page: inbox.MentionPage) -> Result(Json, RpcError) {
  infra.ask(guild, inbox.MentionSources(page))
  |> result.map_error(fn(reason) {
    case reason {
      RpcFailed("guild_not_found") | RpcFailed("guild_overloaded") -> reason
      error.RpcTimeout -> reason
      _ -> RpcFailed("resolve_mention_sources_page_error")
    }
  })
}

const large_guild_members = 5000

fn large_view(guild: id.GuildId, page: inbox.MentionPage) -> Option(View) {
  case read_model.get(guild) {
    Ok(view) ->
      case
        core_guild.member_count(view.data.facts) >= large_guild_members,
        page.mention_here,
        data.find_channel(view.data, page.channel)
      {
        True, False, Some(_) -> Some(view)
        _, _, _ -> None
      }
    Error(Nil) -> None
  }
}

fn from_view(view: View, page: inbox.MentionPage) -> Json {
  search.page(view.members, page, fn(_) { False }, None, fn(user, channel) {
    perms.can_view(view.reader, user, channel) == Ok(True)
  })
  |> search.to_json
}

fn parse(params: Params) -> Result(Request, Nil) {
  let snowflake = fn(key) {
    rpc_params.snowflake(params, key) |> result.replace_error(Nil)
  }
  use guild_int <- result.try(snowflake("guild_id"))
  use channel_int <- result.try(snowflake("channel_id"))
  use guild <- result.try(id.guild_id(guild_int) |> result.replace_error(Nil))
  use channel <- result.try(
    id.channel_id(channel_int) |> result.replace_error(Nil),
  )
  use author <- result.try(author(params))
  use roles <- result.try(id_list(params, "role_ids", id.role_id))
  use users <- result.try(id_list(params, "user_ids", id.user_id))
  use cursor <- result.try(case rpc_params.optional(params, "cursor") {
    None -> Ok(None)
    Some(value) ->
      rpc_params.validate_snowflake(value)
      |> result.map(Some)
      |> result.replace_error(Nil)
  })
  let limit =
    rpc_params.optional_int(params, "limit")
    |> option.map(int.clamp(_, 1, max_limit))
    |> option.unwrap(default_limit)
  Ok(Request(
    guild:,
    page: inbox.MentionPage(
      channel:,
      author:,
      mention_everyone: rpc_params.truthy(rpc_params.optional(
        params,
        "mention_everyone",
      )),
      mention_here: rpc_params.truthy(rpc_params.optional(
        params,
        "mention_here",
      )),
      roles:,
      users:,
      limit:,
      cursor:,
      max_joined_at: rpc_params.optional_int(params, "max_joined_at"),
    ),
  ))
}

fn author(params: Params) -> Result(UserId, Nil) {
  use value <- result.try(
    rpc_params.field(params, "author_id") |> result.replace_error(Nil),
  )
  case rpc_params.flexible_int(value) {
    Ok(0) -> Ok(id.system_user_id())
    _ ->
      rpc_params.validate_snowflake(value)
      |> result.replace_error(Nil)
      |> result.try(fn(found) { id.user_id(found) |> result.replace_error(Nil) })
  }
}

fn id_list(
  params: Params,
  key: String,
  build: fn(Int) -> Result(a, id.IdError),
) -> Result(List(a), Nil) {
  case rpc_params.optional(params, key) {
    None -> Ok([])
    Some(value) ->
      rpc_params.validate_snowflake_list(value)
      |> result.replace_error(Nil)
      |> result.try(fn(ids) {
        list.try_map(ids, fn(found) {
          build(found) |> result.replace_error(Nil)
        })
      })
  }
}
