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
import fluxer_gateway/threads/store.{type ThreadStore}
import fluxer_gateway/threads/value.{type Object} as _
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
      atom.create("on"),
    )
  case atom.to_string(found) {
    "verify" -> Verify
    "off" -> Off
    _ -> On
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
      |> result.map(fn(found) { #(found.0, viewing(threads, without(found.1))) })
  }
}

fn viewing(threads: ThreadStore, found: List(Entry)) -> List(Entry) {
  let watching = store.viewers(threads)
  case dict.size(watching) < list.length(found) {
    False ->
      list.filter(found, fn(item) { dict.has_key(watching, entry.key(item)) })
    True -> {
      let by_key =
        list.fold(found, dict.new(), fn(acc, item) {
          dict.insert(acc, entry.key(item), item)
        })
      dict.fold(watching, [], fn(acc, key, _) {
        case dict.get(by_key, key) {
          Ok(item) -> [item, ..acc]
          Error(Nil) -> acc
        }
      })
    }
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
      Ok(gated(state, table.everyone(sessions), event_name, facts))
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
  case found, filter.reaction_limit(state, event_name, data) {
    Error(Nil), _ -> #(state, [])
    Ok(found), Some(actor) ->
      filter.allowed(state, found, reaction_candidates(state, actor))
    Ok(found), None -> {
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
        Some(pool) -> gated(state, pool, event_name, facts)
        None -> {
          let #(state, picked) =
            gated(state, table.everyone(sessions), event_name, facts)
          filter.allowed(state, found, picked)
        }
      }
    }
  }
}

fn reaction_candidates(
  state: GuildState,
  actor: Result(Int, Nil),
) -> List(Entry) {
  let sessions = guild_state.sessions(state)
  let bots =
    list.fold(table.bots(sessions), dict.new(), fn(acc, item) {
      dict.insert(acc, entry.key(item), item)
    })
  case actor {
    Error(Nil) -> bots
    Ok(user) ->
      list.fold(table.keys_of(sessions, user), bots, fn(acc, key) {
        case table.get_key(sessions, key) {
          Some(item) ->
            case entry.is_passive(item) {
              True -> acc
              False -> dict.insert(acc, key, item)
            }
          None -> acc
        }
      })
  }
  |> dict.values
}

fn gated(
  state: GuildState,
  pool: Pool,
  event_name: String,
  facts: EventFacts,
) -> #(GuildState, List(Entry)) {
  case passive.gate(event_name) {
    passive.Typing -> #(state, dict.values(pool.typing))
    passive.Everyone -> #(
      state,
      list.append(dict.values(pool.live), dict.values(pool.passive)),
    )
    passive.Live -> #(state, dict.values(pool.live))
    passive.Subject -> #(
      state,
      list.append(
        dict.values(pool.live),
        of_users(state, pool.passive, option.values([facts.user])),
      ),
    )
    passive.Mentioned(author:) -> {
      let #(state, picked) = mentioned(state, pool, facts, author)
      #(state, list.append(dict.values(pool.live), picked))
    }
  }
}

fn mentioned(
  state: GuildState,
  pool: Pool,
  facts: EventFacts,
  author: Bool,
) -> #(GuildState, List(Entry)) {
  let mentions = facts.mentions
  case mentions.everyone || mentions.here {
    True -> #(state, dict.values(pool.passive))
    False -> {
      let users = case author, facts.author {
        True, Some(user) -> set.insert(mentions.users, user)
        _, _ -> mentions.users
      }
      let #(state, users) = case set.is_empty(mentions.roles) {
        True -> #(state, users)
        False -> {
          let #(sessions, holders) =
            table.role_holders(
              guild_state.sessions(state),
              mentions.roles,
              roles_of(state, _),
            )
          #(
            guild_state.set_sessions(state, sessions),
            set.union(users, holders),
          )
        }
      }
      case set.size(users) * 4 > dict.size(pool.passive) {
        True -> #(
          state,
          dict.fold(pool.passive, [], fn(acc, _, item) {
            case set.contains(users, entry.user_int(item)) {
              True -> [item, ..acc]
              False -> acc
            }
          }),
        )
        False -> #(
          state,
          set.fold(users, dict.new(), fn(acc, user) {
            pick(state, pool.passive, user, acc)
          })
            |> dict.values,
        )
      }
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

fn roles_of(state: GuildState, user: Int) -> List(Int) {
  id.user_id(user)
  |> option.from_result
  |> option.then(guild_state.member(state, _))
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
