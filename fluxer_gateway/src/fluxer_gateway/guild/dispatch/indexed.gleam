// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id
import fluxer_gateway/core/json_tree.{type JsonTree}
import fluxer_gateway/core/member
import fluxer_gateway/guild/dispatch/event.{type EventFacts}
import fluxer_gateway/guild/dispatch/filter
import fluxer_gateway/guild/sessions as table
import fluxer_gateway/guild/sessions/entry.{type Entry}
import fluxer_gateway/guild/sessions/index.{type Pool}
import fluxer_gateway/guild/sessions/passive
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import fluxer_gateway/perms
import fluxer_gateway/telemetry/metrics as telemetry
import fluxer_gateway/threads/dispatch as thread_dispatch
import fluxer_gateway/threads/value.{type Object} as _
import fluxer_gateway/threads/viewers
import gleam/dict.{type Dict}
import gleam/erlang/atom.{type Atom}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set
import logging

const verify_one_in = 64

pub type Mode {
  Off
  Verify
  On
}

@external(erlang, "application", "get_env")
fn get_env(app: Atom, key: Atom, default: Atom) -> Atom

pub fn mode() -> Mode {
  let found =
    get_env(
      atom.create("fluxer_gateway"),
      atom.create("guild_dispatch_index"),
      atom.create("verify"),
    )
  case atom.to_string(found) {
    "on" -> On
    "off" -> Off
    _ -> Verify
  }
}

@external(erlang, "application", "get_env")
fn get_int_env(app: Atom, key: Atom, default: Int) -> Int

pub fn sampled() -> Bool {
  let one_in =
    get_int_env(
      atom.create("fluxer_gateway"),
      atom.create("guild_dispatch_index_verify_one_in"),
      verify_one_in,
    )
  int.random(int.max(1, one_in)) == 0
}

pub fn recipients(
  state: GuildState,
  event_name: String,
  data: JsonTree,
  facts: EventFacts,
  scope_data: Object,
  exclude: Option(String),
) -> Result(#(GuildState, List(Entry)), Nil) {
  let threads = guild_state.threads(state)
  let without = fn(found: List(Entry)) {
    case exclude {
      None -> found
      Some(key) -> list.filter(found, fn(item) { entry.key(item) != key })
    }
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
    thread_dispatch.ThreadAudience(_) -> Error(Nil)
    thread_dispatch.Unscoped ->
      scoped(state, event_name, data, facts)
      |> result.map(fn(found) { #(found.0, without(found.1)) })
    thread_dispatch.ViewersOnly ->
      scoped(state, event_name, data, facts)
      |> result.map(fn(found) {
        #(
          found.0,
          without(found.1)
            |> list.filter(fn(item) {
              viewers.is_viewer(threads, entry.key(item))
            }),
        )
      })
  }
}

fn scoped(
  state: GuildState,
  event_name: String,
  data: JsonTree,
  facts: EventFacts,
) -> Result(#(GuildState, List(Entry)), Nil) {
  let sessions = guild_state.sessions(state)
  case event.scope(event_name, data), event_name {
    event.GuildWide, "GUILD_MEMBER_ADD" ->
      Ok(#(state, member_add(sessions, facts)))
    event.GuildWide, _ ->
      Ok(#(state, gated(state, table.everyone(sessions), event_name, facts)))
    event.ChannelEvent(None), _ -> Ok(#(state, []))
    event.ChannelEvent(Some(channel_int)), _ ->
      Ok(in_channel(state, event_name, data, facts, channel_int))
    event.GuildPermissionEvent(_), _ | event.InviteEvent(_), _ -> Error(Nil)
  }
}

fn in_channel(
  state: GuildState,
  event_name: String,
  data: JsonTree,
  facts: EventFacts,
  channel_int: Int,
) -> #(GuildState, List(Entry)) {
  let reader = guild_state.perms_reader(state)
  let found =
    result.try(
      id.channel_id(channel_int) |> result.replace_error(Nil),
      fn(channel_id) {
        use wanted <- result.try(filter.need(event_name, data))
        perms.audience(reader, channel_id, wanted)
        |> result.replace_error(Nil)
      },
    )
  case found {
    Error(Nil) -> #(state, [])
    Ok(found) -> {
      let #(sessions, pool) =
        table.channel_pool(
          guild_state.sessions(state),
          perms.revision(reader),
          channel_int,
          found,
          fn(user) { perms.group_of(reader, user) |> result.unwrap(None) },
        )
      let state = guild_state.set_sessions(state, sessions)
      case pool {
        Some(pool) -> #(state, gated(state, pool, event_name, facts))
        None ->
          gated(state, table.everyone(sessions), event_name, facts)
          |> filter.allowed(state, found, _)
      }
    }
  }
}

fn gated(
  state: GuildState,
  pool: Pool,
  event_name: String,
  facts: EventFacts,
) -> List(Entry) {
  case passive.gate(event_name) {
    passive.Typing -> dict.values(pool.typing)
    passive.Everyone ->
      list.append(dict.values(pool.live), dict.values(pool.passive))
    passive.Live -> dict.values(pool.live)
    passive.Subject ->
      list.append(
        dict.values(pool.live),
        of_users(state, pool.passive, option.values([facts.user])),
      )
    passive.Mentioned(author:) ->
      list.append(dict.values(pool.live), mentioned(state, pool, facts, author))
  }
}

fn mentioned(
  state: GuildState,
  pool: Pool,
  facts: EventFacts,
  author: Bool,
) -> List(Entry) {
  let mentions = facts.mentions
  case mentions.everyone || mentions.here {
    True -> dict.values(pool.passive)
    False -> {
      let users = case author, facts.author {
        True, Some(user) -> set.insert(mentions.users, user)
        _, _ -> mentions.users
      }
      let picked =
        set.fold(users, dict.new(), fn(acc, user) {
          pick(state, pool.passive, user, acc)
        })
      let picked = case set.is_empty(mentions.roles) {
        True -> picked
        False ->
          dict.fold(pool.passive, picked, fn(acc, key, item) {
            case
              list.any(roles_of(state, item), set.contains(mentions.roles, _))
            {
              True -> dict.insert(acc, key, item)
              False -> acc
            }
          })
      }
      dict.values(picked)
    }
  }
}

fn of_users(
  state: GuildState,
  from: Dict(String, Entry),
  users: List(Int),
) -> List(Entry) {
  list.fold(users, dict.new(), fn(acc, user) { pick(state, from, user, acc) })
  |> dict.values
}

fn pick(
  state: GuildState,
  from: Dict(String, Entry),
  user: Int,
  acc: Dict(String, Entry),
) -> Dict(String, Entry) {
  table.keys_of(guild_state.sessions(state), user)
  |> list.fold(acc, fn(acc, key) {
    case dict.get(from, key) {
      Ok(item) -> dict.insert(acc, key, item)
      Error(Nil) -> acc
    }
  })
}

fn member_add(sessions: table.Sessions, facts: EventFacts) -> List(Entry) {
  let bots =
    list.fold(table.bots(sessions), dict.new(), fn(acc, item) {
      dict.insert(acc, entry.key(item), item)
    })
  case facts.user {
    None -> dict.values(bots)
    Some(user) ->
      list.append(
        table.keys_of(sessions, user),
        table.dm_watchers(sessions, user),
      )
      |> list.fold(bots, fn(acc, key) {
        case table.get_key(sessions, key) {
          Some(item) -> dict.insert(acc, key, item)
          None -> acc
        }
      })
      |> dict.values
  }
}

fn roles_of(state: GuildState, found: Entry) -> List(Int) {
  guild_state.member(state, entry.user(found))
  |> option.map(fn(owner) { list.map(member.roles(owner), id.role_id_to_int) })
  |> option.unwrap([])
}

pub fn compare(
  event_name: String,
  expected: List(Entry),
  indexed: List(Entry),
) -> Nil {
  let want = set.from_list(list.map(expected, entry.key))
  let got = set.from_list(list.map(indexed, entry.key))
  case want == got {
    True -> Nil
    False -> {
      telemetry.counter(
        "fluxer_gateway_guild_dispatch_index_mismatch_total",
        [#("event", event_name)],
        1,
      )
      logging.log(
        logging.Warning,
        "guild dispatch index mismatch for "
          <> event_name
          <> ": expected "
          <> int.to_string(set.size(want))
          <> " recipients, index had "
          <> int.to_string(set.size(got))
          <> ", missing "
          <> int.to_string(set.size(set.difference(want, got)))
          <> ", extra "
          <> int.to_string(set.size(set.difference(got, want))),
      )
    }
  }
}
