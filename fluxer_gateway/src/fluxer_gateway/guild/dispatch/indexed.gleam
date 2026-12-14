// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id
import fluxer_gateway/core/json_tree.{type JsonTree}
import fluxer_gateway/core/permissions
import fluxer_gateway/core/session.{type SessionInbox}
import fluxer_gateway/guild/dispatch/event.{type EventFacts}
import fluxer_gateway/guild/dispatch/filter
import fluxer_gateway/guild/dispatch/member_viewers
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
import gleam/erlang/process.{type Subject}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}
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

pub opaque type Targets {
  Targets(parts: List(Part))
}

type Part {
  Cached(entries: Dict(String, Entry), inboxes: List(Inbox))
  Listed(entries: List(Entry))
}

type Inbox =
  Subject(SessionInbox)

pub fn listed(found: List(Entry)) -> Targets {
  Targets([Listed(found)])
}

pub fn entries(targets: Targets) -> List(Entry) {
  case targets.parts {
    [Listed(found)] -> found
    parts ->
      list.fold(list.reverse(parts), [], fn(acc, part) {
        case part {
          Cached(entries: found, ..) ->
            dict.fold(found, acc, fn(acc, _, item) { [item, ..acc] })
          Listed(found) -> list.append(found, acc)
        }
      })
  }
}

pub fn count(targets: Targets) -> Int {
  list.fold(targets.parts, 0, fn(sum, part) {
    case part {
      Cached(entries: found, ..) -> sum + dict.size(found)
      Listed(found) -> sum + list.length(found)
    }
  })
}

pub fn inboxes(targets: Targets) -> List(List(Inbox)) {
  list.filter_map(targets.parts, fn(part) {
    case part {
      Cached(inboxes: [], ..) | Listed([]) -> Error(Nil)
      Cached(inboxes: found, ..) -> Ok(found)
      Listed(found) -> Ok(list.map(found, fn(item) { entry.ref(item).inbox }))
    }
  })
}

pub fn among(targets: Targets, wanted: List(Entry)) -> List(Entry) {
  let keys = set.from_list(list.map(wanted, entry.key))
  list.flat_map(targets.parts, fn(part) {
    case part {
      Cached(entries: found, ..) ->
        list.filter(wanted, fn(item) { dict.has_key(found, entry.key(item)) })
      Listed(found) ->
        list.filter(found, fn(item) { set.contains(keys, entry.key(item)) })
    }
  })
}

fn has(targets: Targets, key: String) -> Bool {
  list.any(targets.parts, fn(part) {
    case part {
      Cached(entries: found, ..) -> dict.has_key(found, key)
      Listed(found) -> list.any(found, fn(item) { entry.key(item) == key })
    }
  })
}

pub fn recipients(
  state: GuildState,
  event_name: String,
  data: JsonTree,
  facts: EventFacts,
  scope_data: Object,
  exclude: Option(String),
) -> Result(#(GuildState, List(Entry)), Nil) {
  targets(state, event_name, data, facts, scope_data, exclude)
  |> result.map(fn(found) { #(found.0, entries(found.1)) })
}

pub fn targets(
  state: GuildState,
  event_name: String,
  data: JsonTree,
  facts: EventFacts,
  scope_data: Object,
  exclude: Option(String),
) -> Result(#(GuildState, Targets), Nil) {
  let threads = guild_state.threads(state)
  let without = fn(found: Targets) {
    case exclude {
      None -> found
      Some(key) ->
        case has(found, key) {
          False -> found
          True ->
            listed(
              list.filter(entries(found), fn(item) { entry.key(item) != key }),
            )
        }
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
        #(found.0, listed(viewing(threads, entries(without(found.1)))))
      })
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
) -> Result(#(GuildState, Targets), Nil) {
  let sessions = guild_state.sessions(state)
  case event.scope(event_name, data), event_name {
    event.GuildWide, "GUILD_MEMBER_ADD" ->
      Ok(#(state, listed(member_add(sessions, facts))))
    event.GuildWide, _ ->
      case member_viewers.keys(state, event_name, facts) {
        #(state, Some(keys)) ->
          Ok(#(state, listed(of_keys(guild_state.sessions(state), keys))))
        #(state, None) ->
          Ok(gated(
            state,
            table.everyone(sessions),
            None,
            event_name,
            facts,
            True,
          ))
      }
    event.ChannelEvent(None), _ -> Ok(#(state, listed([])))
    event.ChannelEvent(Some(channel_int)), _ ->
      Ok(in_channel(state, event_name, data, facts, channel_int))
    event.GuildPermissionEvent(required), _ ->
      Ok(permitted(state, event_name, facts, required))
    event.InviteEvent(_), _ -> Error(Nil)
  }
}

fn permitted(
  state: GuildState,
  event_name: String,
  facts: EventFacts,
  required: permissions.Permission,
) -> #(GuildState, Targets) {
  let pool = table.everyone(guild_state.sessions(state))
  let #(state, candidates) = case
    filter.granting_roles(state, required),
    passive.gate(event_name)
  {
    Some(roles), passive.Everyone -> {
      let #(state, users) = filter.holders(state, roles)
      #(
        state,
        list.append(
          of_set_in(state, pool.live, users),
          of_set_in(state, pool.passive, users),
        ),
      )
    }
    Some(roles), passive.Live -> {
      let #(state, users) = filter.holders(state, roles)
      #(state, of_set_in(state, pool.live, users))
    }
    _, _ -> {
      let #(state, picked) = gated(state, pool, None, event_name, facts, False)
      #(state, entries(picked))
    }
  }
  let #(state, picked) = filter.guild_permitted(state, candidates, required)
  #(state, listed(picked))
}

fn of_set_in(
  state: GuildState,
  from: Dict(String, Entry),
  users: Set(Int),
) -> List(Entry) {
  set.fold(users, dict.new(), fn(acc, user) { pick(state, from, user, acc) })
  |> dict.values
}

fn in_channel(
  state: GuildState,
  event_name: String,
  data: JsonTree,
  facts: EventFacts,
  channel_int: Int,
) -> #(GuildState, Targets) {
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
    Error(Nil) -> #(state, listed([]))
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
        Some(pool) ->
          gated(state, pool, Some(channel_int), event_name, facts, True)
        None -> {
          let #(state, picked) =
            gated(
              state,
              table.everyone(sessions),
              None,
              event_name,
              facts,
              False,
            )
          let #(state, picked) = filter.allowed(state, found, entries(picked))
          #(state, listed(picked))
        }
      }
    }
  }
}

fn gated(
  state: GuildState,
  pool: Pool,
  channel: Option(Int),
  event_name: String,
  facts: EventFacts,
  cache: Bool,
) -> #(GuildState, Targets) {
  let part = fn(state, slice, found) {
    pooled(state, channel, slice, found, cache)
  }
  case passive.gate(event_name) {
    passive.Typing -> {
      let #(state, typing) = part(state, index.Typing, pool.typing)
      #(state, Targets([typing]))
    }
    passive.Everyone -> {
      let #(state, live) = part(state, index.Live, pool.live)
      let #(state, passive) = part(state, index.Passive, pool.passive)
      #(state, Targets([live, passive]))
    }
    passive.Live -> {
      let #(state, live) = part(state, index.Live, pool.live)
      #(state, Targets([live]))
    }
    passive.Subject -> {
      let #(state, live) = part(state, index.Live, pool.live)
      #(
        state,
        Targets([
          live,
          Listed(of_users(state, pool.passive, option.values([facts.user]))),
        ]),
      )
    }
    passive.Mentioned(author:) -> {
      let #(state, live) = part(state, index.Live, pool.live)
      let #(state, picked) =
        mentioned(state, pool, channel, facts, author, cache)
      #(state, Targets([live, ..picked]))
    }
  }
}

fn pooled(
  state: GuildState,
  channel: Option(Int),
  slice: index.Slice,
  found: Dict(String, Entry),
  cache: Bool,
) -> #(GuildState, Part) {
  case cache {
    False -> #(state, Listed(dict.values(found)))
    True -> {
      let #(sessions, inboxes) =
        table.pool_inboxes(guild_state.sessions(state), channel, slice)
      let state = guild_state.set_sessions(state, sessions)
      case inboxes {
        Some(inboxes) -> #(state, Cached(found, inboxes))
        None -> #(state, Listed(dict.values(found)))
      }
    }
  }
}

fn mentioned(
  state: GuildState,
  pool: Pool,
  channel: Option(Int),
  facts: EventFacts,
  author: Bool,
  cache: Bool,
) -> #(GuildState, List(Part)) {
  let mentions = facts.mentions
  case mentions.everyone || mentions.here {
    True -> {
      let #(state, passive) =
        pooled(state, channel, index.Passive, pool.passive, cache)
      #(state, [passive])
    }
    False -> {
      let users = case author, facts.author {
        True, Some(user) -> set.insert(mentions.users, user)
        _, _ -> mentions.users
      }
      case set.is_empty(mentions.roles) {
        True -> #(state, [Listed(of_set(state, pool, users))])
        False -> role_mentioned(state, pool, channel, mentions.roles, users)
      }
    }
  }
}

fn role_mentioned(
  state: GuildState,
  pool: Pool,
  channel: Option(Int),
  roles: Set(Int),
  users: Set(Int),
) -> #(GuildState, List(Part)) {
  let #(sessions, holders, picks) =
    table.passive_picks(
      guild_state.sessions(state),
      channel,
      roles,
      filter.roles_of(state, _),
    )
  let state = guild_state.set_sessions(state, sessions)
  case picks {
    Some(picks) -> #(state, [
      Cached(picks.entries, picks.inboxes),
      Listed(of_set_without(state, pool, users, holders)),
    ])
    None -> #(state, [Listed(of_set(state, pool, set.union(users, holders)))])
  }
}

fn of_set_without(
  state: GuildState,
  pool: Pool,
  users: Set(Int),
  holders: Set(Int),
) -> List(Entry) {
  set.fold(users, dict.new(), fn(acc, user) {
    case set.contains(holders, user) {
      True -> acc
      False -> pick(state, pool.passive, user, acc)
    }
  })
  |> dict.values
}

fn of_set(state: GuildState, pool: Pool, users: Set(Int)) -> List(Entry) {
  case set.size(users) * 4 > dict.size(pool.passive) {
    True ->
      dict.fold(pool.passive, [], fn(acc, _, item) {
        case set.contains(users, entry.user_int(item)) {
          True -> [item, ..acc]
          False -> acc
        }
      })
    False ->
      set.fold(users, dict.new(), fn(acc, user) {
        pick(state, pool.passive, user, acc)
      })
      |> dict.values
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

fn of_keys(sessions: table.Sessions, keys: Set(String)) -> List(Entry) {
  set.fold(keys, [], fn(acc, key) {
    case table.get_key(sessions, key) {
      Some(item) -> [item, ..acc]
      None -> acc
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
