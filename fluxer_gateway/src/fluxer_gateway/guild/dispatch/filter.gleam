// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/guild as core_guild
import fluxer_gateway/core/id.{type ChannelId}
import fluxer_gateway/core/json_tree.{type JsonTree}
import fluxer_gateway/core/member
import fluxer_gateway/core/permissions
import fluxer_gateway/core/role
import fluxer_gateway/core/session.{type SessionRef}
import fluxer_gateway/core/stage_event
import fluxer_gateway/guild/dispatch/event
import fluxer_gateway/guild/sessions as table
import fluxer_gateway/guild/sessions/entry.{type Entry}
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import fluxer_gateway/perms
import fluxer_gateway/perms/audience.{type Audience, type Group}
import fluxer_gateway/threads/dispatch as thread_dispatch
import fluxer_gateway/threads/value.{type Object} as _
import fluxer_gateway/threads/viewers
import fluxer_gateway/voice/stage/settings as stage_settings
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

pub type Recipients {
  Scoped(entries: List(Entry))
  InThread(entries: List(Entry))
}

pub fn recipients(
  state: GuildState,
  event_name: String,
  data: JsonTree,
  scope_data: Object,
  exclude: Option(String),
) -> #(GuildState, Recipients) {
  let threads = guild_state.threads(state)
  let candidates = case exclude {
    None -> table.entries(guild_state.sessions(state))
    Some(key) ->
      table.entries(guild_state.sessions(state))
      |> list.filter(fn(found) { entry.key(found) != key })
  }
  case
    thread_dispatch.scope_sessions(
      threads,
      guild_state.thread_context(state),
      event_name,
      scope_data,
      exclude,
    )
  {
    thread_dispatch.ThreadAudience(sessions) -> #(
      state,
      InThread(kept(candidates, sessions)),
    )
    thread_dispatch.Unscoped -> {
      let #(state, entries) = scoped(state, event_name, data, candidates)
      #(state, Scoped(entries))
    }
    thread_dispatch.ViewersOnly -> {
      let viewing =
        list.filter(candidates, fn(found) {
          viewers.is_viewer(threads, entry.key(found))
        })
      let #(state, entries) = scoped(state, event_name, data, viewing)
      #(state, Scoped(entries))
    }
  }
}

fn kept(candidates: List(Entry), sessions: List(SessionRef)) -> List(Entry) {
  let keys =
    list.map(sessions, fn(ref) { session.session_id_to_string(ref.id) })
    |> set.from_list
  list.filter(candidates, fn(found) { set.contains(keys, entry.key(found)) })
}

fn scoped(
  state: GuildState,
  event_name: String,
  data: JsonTree,
  candidates: List(Entry),
) -> #(GuildState, List(Entry)) {
  case event.scope(event_name, data) {
    event.GuildWide -> #(state, candidates)
    event.GuildPermissionEvent(required) ->
      guild_permitted(state, candidates, required)
    event.InviteEvent(None) -> #(state, [])
    event.InviteEvent(Some(channel_int)) ->
      case id.channel_id(channel_int) {
        Ok(channel_id) -> #(
          state,
          with_permission(
            state,
            candidates,
            perms.ChannelScope(channel_id),
            permissions.ManageChannels,
          ),
        )
        Error(_) -> #(state, [])
      }
    event.ChannelEvent(None) -> #(state, [])
    event.ChannelEvent(Some(channel_int)) -> {
      let #(state, entries) =
        channel_recipients(state, event_name, data, channel_int, candidates)
      case is_stage_message(state, event_name, data) {
        True -> #(
          state,
          list.filter(entries, fn(found) {
            session.stage_capable(entry.flags(found), entry.is_bot(found))
          }),
        )
        False -> #(state, entries)
      }
    }
  }
}

pub fn is_stage_message(
  state: GuildState,
  event_name: String,
  data: JsonTree,
) -> Bool {
  case event_name {
    "MESSAGE_CREATE" | "MESSAGE_UPDATE" ->
      stage_settings.available(guild_state.facts(state))
      && case json_tree.field(data, "type") |> result.try(json_tree.int) {
        Ok(kind) -> stage_event.is_stage_message(kind)
        Error(Nil) -> False
      }
    _ -> False
  }
}

fn with_permission(
  state: GuildState,
  candidates: List(Entry),
  scope: perms.Scope,
  required: permissions.Permission,
) -> List(Entry) {
  let reader = guild_state.perms_reader(state)
  let bits = permissions.of([required])
  list.filter(candidates, fn(found) {
    perms.check(reader, entry.user(found), scope, bits) == Ok(True)
  })
}

pub fn guild_permitted(
  state: GuildState,
  candidates: List(Entry),
  required: permissions.Permission,
) -> #(GuildState, List(Entry)) {
  let reader = guild_state.perms_reader(state)
  let revision = perms.revision(reader)
  let sessions = guild_state.sessions(state)
  let bits = permissions.of([required])
  let check = fn(found) {
    perms.check(reader, entry.user(found), perms.GuildScope, bits) == Ok(True)
  }
  let #(groups, _, allowed) =
    list.fold(
      candidates,
      #(table.groups(sessions, revision), dict.new(), []),
      fn(acc, item) {
        let #(groups, memo, allowed) = acc
        let #(groups, group) = group_of(reader, groups, item)
        let #(memo, granted) = case group {
          None -> #(memo, check(item))
          Some(found) ->
            case dict.get(memo, found) {
              Ok(granted) -> #(memo, granted)
              Error(Nil) -> {
                let granted = check(item)
                #(dict.insert(memo, found, granted), granted)
              }
            }
        }
        case granted {
          True -> #(groups, memo, [item, ..allowed])
          False -> #(groups, memo, allowed)
        }
      },
    )
  let state =
    guild_state.set_sessions(
      state,
      table.set_groups(sessions, revision, groups),
    )
  #(state, list.reverse(allowed))
}

pub fn granting_roles(
  state: GuildState,
  required: permissions.Permission,
) -> Option(Set(Int)) {
  let data = guild_state.guild_data(state)
  let everyone = id.guild_id_to_int(guild_state.guild_id(state))
  list.try_fold(data.roles, set.new(), fn(acc, found) {
    let bits = role.permissions(found)
    let grants =
      permissions.has(bits, required)
      || permissions.has(bits, permissions.Administrator)
    let role_int = id.role_id_to_int(role.id(found))
    case grants, role_int == everyone {
      False, _ -> Ok(acc)
      True, True -> Error(Nil)
      True, False -> Ok(set.insert(acc, role_int))
    }
  })
  |> option.from_result
}

pub fn holders(state: GuildState, roles: Set(Int)) -> #(GuildState, Set(Int)) {
  let #(sessions, users) =
    table.role_holders(guild_state.sessions(state), roles, roles_of(state, _))
  let users = case core_guild.owner(guild_state.facts(state)) {
    Some(owner) -> set.insert(users, id.user_id_to_int(owner))
    None -> users
  }
  #(guild_state.set_sessions(state, sessions), users)
}

pub fn roles_of(state: GuildState, user: Int) -> List(Int) {
  id.user_id(user)
  |> option.from_result
  |> option.then(guild_state.member(state, _))
  |> option.map(fn(owner) { list.map(member.roles(owner), id.role_id_to_int) })
  |> option.unwrap([])
}

fn channel_recipients(
  state: GuildState,
  event_name: String,
  data: JsonTree,
  channel_int: Int,
  candidates: List(Entry),
) -> #(GuildState, List(Entry)) {
  case id.channel_id(channel_int), need(event_name, data) {
    Ok(channel_id), Ok(wanted) -> {
      in_audience(state, channel_id, wanted, candidates)
    }
    _, _ -> #(state, [])
  }
}

pub fn need(event_name: String, data: JsonTree) -> Result(audience.Need, Nil) {
  case event.is_message_access(event_name) {
    False -> Ok(audience.View)
    True ->
      event.message_id(data)
      |> option.to_result(Nil)
      |> result.try(fn(message) {
        id.message_id(message) |> result.replace_error(Nil)
      })
      |> result.map(audience.MessageAccess)
  }
}

pub fn in_audience(
  state: GuildState,
  channel_id: ChannelId,
  wanted: audience.Need,
  candidates: List(Entry),
) -> #(GuildState, List(Entry)) {
  let reader = guild_state.perms_reader(state)
  case perms.audience(reader, channel_id, wanted) {
    Error(_) -> #(state, [])
    Ok(found) -> allowed(state, found, candidates)
  }
}

pub fn allowed(
  state: GuildState,
  found: Audience,
  candidates: List(Entry),
) -> #(GuildState, List(Entry)) {
  let reader = guild_state.perms_reader(state)
  let revision = perms.revision(reader)
  let sessions = guild_state.sessions(state)
  let #(groups, allowed) =
    list.fold(
      candidates,
      #(table.groups(sessions, revision), []),
      fn(acc, item) {
        let #(groups, allowed) = acc
        let #(groups, group) = group_of(reader, groups, item)
        case member_of(found, group) {
          True -> #(groups, [item, ..allowed])
          False -> #(groups, allowed)
        }
      },
    )
  let state =
    guild_state.set_sessions(
      state,
      table.set_groups(sessions, revision, groups),
    )
  #(state, list.reverse(allowed))
}

fn group_of(
  reader: perms.Reader,
  groups: Dict(Int, Option(Group)),
  found: Entry,
) -> #(Dict(Int, Option(Group)), Option(Group)) {
  let key = entry.user_int(found)
  case dict.get(groups, key) {
    Ok(group) -> #(groups, group)
    Error(Nil) -> {
      let group =
        perms.group_of(reader, entry.user(found))
        |> result.unwrap(None)
      #(dict.insert(groups, key, group), group)
    }
  }
}

fn member_of(found: Audience, group: Option(Group)) -> Bool {
  case group {
    Some(group) -> audience.contains(found, group)
    None -> False
  }
}
