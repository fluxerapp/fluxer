// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/guild as core_guild
import fluxer_gateway/core/id
import fluxer_gateway/core/json_tree
import fluxer_gateway/core/member.{type Member}
import fluxer_gateway/core/permissions
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/role
import fluxer_gateway/core/session
import fluxer_gateway/guild/data
import fluxer_gateway/guild/data/decode as data_decode
import fluxer_gateway/guild/dispatch/event.{type EventFacts}
import fluxer_gateway/guild/dispatch/filter
import fluxer_gateway/guild/sessions as table
import fluxer_gateway/guild/sessions/entry
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import fluxer_gateway/member_list
import gleam/dynamic.{type Dynamic}
import gleam/erlang/atom.{type Atom}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

@external(erlang, "application", "get_env")
fn get_int_env(app: Atom, key: Atom, default: Int) -> Int

fn is_large(member_count: Int) -> Bool {
  let threshold =
    get_int_env(
      atom.create("fluxer_gateway"),
      atom.create("guild_member_update_viewers_members"),
      0,
    )
  threshold > 0 && member_count >= threshold
}

fn narrows(state: GuildState) -> Bool {
  !guild_state.is_small_guild(state)
  && is_large(core_guild.member_count(guild_state.facts(state)))
}

pub fn mark(
  state: GuildState,
  event_name: String,
  raw: Dynamic,
  facts: EventFacts,
) -> EventFacts {
  case event_name == "GUILD_MEMBER_UPDATE" && narrows(state) {
    False -> facts
    True -> event.EventFacts(..facts, roles_only: roles_only(state, raw))
  }
}

fn roles_only(state: GuildState, raw: Dynamic) -> Bool {
  case data_decode.decode_member(raw) {
    Ok(next) ->
      case guild_state.member(state, member.user_id(next)) {
        Some(previous) -> unseen_change(state, previous, next)
        None -> False
      }
    Error(_) -> False
  }
}

fn unseen_change(state: GuildState, previous: Member, next: Member) -> Bool {
  let changed = set.symmetric_difference(role_set(previous), role_set(next))
  !set.is_empty(changed)
  && same_besides_roles(member.wire(previous), member.wire(next))
  && set.fold(changed, True, fn(acc, found) { acc && plain_role(state, found) })
}

fn role_set(found: Member) -> Set(Int) {
  member.roles(found)
  |> list.map(id.role_id_to_int)
  |> set.from_list
}

fn same_besides_roles(previous: RawJson, next: RawJson) -> Bool {
  case without_roles(previous), without_roles(next) {
    Ok(a), Ok(b) -> a == b
    _, _ -> False
  }
}

fn without_roles(wire: RawJson) -> Result(BitArray, Nil) {
  json_tree.from_raw(wire)
  |> json_tree.remove("roles")
  |> result.try(json_tree.remove(_, "guild_id"))
  |> result.try(json_tree.canonical)
}

fn plain_role(state: GuildState, role_int: Int) -> Bool {
  case
    list.find(guild_state.guild_data(state).roles, fn(found) {
      id.role_id_to_int(role.id(found)) == role_int
    })
  {
    Ok(found) -> {
      let tree = json_tree.from_raw(role.raw(found))
      blank(tree, "color")
      && blank(tree, "icon")
      && blank(tree, "unicode_emoji")
    }
    Error(Nil) -> False
  }
}

fn blank(tree: json_tree.JsonTree, key: String) -> Bool {
  case json_tree.field(tree, key) {
    Error(Nil) -> True
    Ok(value) ->
      case json_tree.canonical(value) {
        Ok(<<"null">>) | Ok(<<"0">>) -> True
        _ -> False
      }
  }
}

pub fn keys(
  state: GuildState,
  event_name: String,
  facts: EventFacts,
) -> #(GuildState, Option(Set(String))) {
  case event_name, facts.user, facts.roles_only {
    "GUILD_MEMBER_UPDATE", Some(user), True ->
      case viewing(state, user), managers(state) {
        Some(listed), Some(#(state, staff)) -> #(
          state,
          Some(with_known(state, user, list.append(staff, listed))),
        )
        _, _ -> #(state, None)
      }
    _, _, _ -> #(state, None)
  }
}

fn managers(state: GuildState) -> Option(#(GuildState, List(String))) {
  use roles <- option.map(filter.granting_roles(state, permissions.ManageRoles))
  let #(state, users) = filter.holders(state, roles)
  let sessions = guild_state.sessions(state)
  #(
    state,
    set.fold(users, [], fn(acc, found) {
      list.append(table.keys_of(sessions, found), acc)
    }),
  )
}

fn viewing(state: GuildState, user: Int) -> Option(List(String)) {
  case data.updates_enabled(guild_state.guild_data(state)) {
    False -> Some([])
    True ->
      member_list.showing(guild_state.member_list(state), user)
      |> option.map(
        list.map(_, fn(ref) { session.session_id_to_string(ref.id) }),
      )
  }
}

fn with_known(
  state: GuildState,
  user: Int,
  listed: List(String),
) -> Set(String) {
  let sessions = guild_state.sessions(state)
  [
    table.keys_of(sessions, user),
    table.dm_watchers(sessions, user),
    table.subscribers(sessions, user),
    list.map(table.bots(sessions), entry.key),
    listed,
  ]
  |> list.fold(set.new(), fn(acc, keys) { list.fold(keys, acc, set.insert) })
}
