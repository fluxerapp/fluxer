// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type UserId}
import fluxer_gateway/guild/sessions/entry.{type Entry}
import fluxer_gateway/perms/audience.{type Audience, type Group, type Key}
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set.{type Set}

const max_views = 32

const max_view_entries = 100_000

const max_seen = 1024

const max_channels = 4096

pub type Pool {
  Pool(
    live: Dict(String, Entry),
    typing: Dict(String, Entry),
    passive: Dict(String, Entry),
  )
}

type View {
  View(audience: Audience, pool: Pool, unplaced: Set(String), used: Int)
}

pub opaque type Index {
  Index(
    groups: Dict(Int, Option(Group)),
    all: Pool,
    bots: Dict(String, Entry),
    by_user: Dict(Int, Set(String)),
    dm_watchers: Dict(Int, Set(String)),
    refs: Int,
    views: Dict(Key, View),
    channels: Dict(Int, Key),
    seen: Set(Key),
    clock: Int,
  )
}

@external(erlang, "erlang", "unique_integer")
fn unique() -> Int

pub fn new() -> Index {
  Index(
    groups: dict.new(),
    all: empty_pool(),
    bots: dict.new(),
    by_user: dict.new(),
    dm_watchers: dict.new(),
    refs: 0,
    views: dict.new(),
    channels: dict.new(),
    seen: set.new(),
    clock: 0,
  )
}

pub fn build(entries: Dict(String, Entry)) -> Index {
  dict.fold(entries, new(), fn(index, _, item) { put(index, None, item) })
}

fn empty_pool() -> Pool {
  Pool(live: dict.new(), typing: dict.new(), passive: dict.new())
}

pub fn refs(index: Index) -> Int {
  index.refs
}

pub fn everyone(index: Index) -> Pool {
  index.all
}

pub fn bots(index: Index) -> List(Entry) {
  dict.values(index.bots)
}

pub fn keys_of(index: Index, user: Int) -> List(String) {
  members(index.by_user, user)
}

pub fn dm_watchers(index: Index, user: Int) -> List(String) {
  members(index.dm_watchers, user)
}

fn members(table: Dict(Int, Set(String)), user: Int) -> List(String) {
  case dict.get(table, user) {
    Ok(keys) -> set.to_list(keys)
    Error(Nil) -> []
  }
}

pub fn groups(index: Index) -> Dict(Int, Option(Group)) {
  index.groups
}

pub fn extend_groups(index: Index, groups: Dict(Int, Option(Group))) -> Index {
  Index(..index, groups:)
}

pub fn reset_groups(index: Index, groups: Dict(Int, Option(Group))) -> Index {
  Index(..index, groups:, views: dict.new(), channels: dict.new())
}

pub fn renumber(index: Index, by: audience.Renumber) -> Index {
  let groups =
    dict.fold(index.groups, dict.new(), fn(acc, user, group) {
      case group {
        None -> dict.insert(acc, user, None)
        Some(found) ->
          case audience.moved(found, by) {
            Ok(moved) -> dict.insert(acc, user, Some(moved))
            Error(Nil) -> acc
          }
      }
    })
  reset_groups(index, groups)
}

pub fn regroup(index: Index, user: UserId, group: Option(Group)) -> Index {
  let key = id.user_id_to_int(user)
  case dict.has_key(index.groups, key), group {
    False, _ -> index
    True, None -> {
      let sessions = keys_of(index, key)
      Index(
        ..index,
        groups: dict.delete(index.groups, key),
        views: dict.map_values(index.views, fn(_, view) {
          list.fold(sessions, view, view_drop)
        }),
      )
    }
    True, Some(_) -> {
      let index = Index(..index, groups: dict.insert(index.groups, key, group))
      list.fold(keys_of(index, key), index, fn(index, session) {
        case find(index.all, session) {
          Some(item) -> Index(..index, views: replace_in_views(index, item))
          None -> index
        }
      })
      |> trimmed
    }
  }
}

pub fn put(index: Index, previous: Option(Entry), item: Entry) -> Index {
  case previous {
    Some(old) ->
      case entry.same_routing(old, item) {
        True -> Index(..index, all: pool_insert(index.all, item))
        False ->
          placed(forget(index, old), entry.ref(old) != entry.ref(item), item)
      }
    None -> placed(index, True, item)
  }
}

fn placed(index: Index, changed: Bool, item: Entry) -> Index {
  let key = entry.key(item)
  let index =
    Index(
      ..index,
      all: pool_insert(index.all, item),
      bots: case entry.is_bot(item) {
        True -> dict.insert(index.bots, key, item)
        False -> index.bots
      },
      by_user: add_key(index.by_user, entry.user_int(item), key),
      dm_watchers: list.fold(
        entry.dm_partners(item),
        index.dm_watchers,
        fn(acc, partner) { add_key(acc, partner, key) },
      ),
      refs: case changed {
        True -> unique()
        False -> index.refs
      },
    )
  Index(..index, views: replace_in_views(index, item)) |> trimmed
}

pub fn delete(index: Index, previous: Entry) -> Index {
  let key = entry.key(previous)
  let user = entry.user_int(previous)
  let index = forget(index, previous)
  Index(
    ..index,
    groups: case dict.has_key(index.by_user, user) {
      True -> index.groups
      False -> dict.delete(index.groups, user)
    },
    refs: unique(),
    views: dict.map_values(index.views, fn(_, view) { view_drop(view, key) }),
  )
}

fn forget(index: Index, old: Entry) -> Index {
  let key = entry.key(old)
  Index(
    ..index,
    all: pool_drop(index.all, key),
    bots: dict.delete(index.bots, key),
    by_user: drop_key(index.by_user, entry.user_int(old), key),
    dm_watchers: list.fold(
      entry.dm_partners(old),
      index.dm_watchers,
      fn(acc, partner) { drop_key(acc, partner, key) },
    ),
  )
}

fn add_key(
  table: Dict(Int, Set(String)),
  user: Int,
  key: String,
) -> Dict(Int, Set(String)) {
  dict.upsert(table, user, fn(found) {
    option.unwrap(found, set.new()) |> set.insert(key)
  })
}

fn drop_key(
  table: Dict(Int, Set(String)),
  user: Int,
  key: String,
) -> Dict(Int, Set(String)) {
  case dict.get(table, user) {
    Error(Nil) -> table
    Ok(keys) -> {
      let rest = set.delete(keys, key)
      case set.is_empty(rest) {
        True -> dict.delete(table, user)
        False -> dict.insert(table, user, rest)
      }
    }
  }
}

fn find(pool: Pool, key: String) -> Option(Entry) {
  case dict.get(pool.live, key) {
    Ok(item) -> Some(item)
    Error(Nil) -> dict.get(pool.passive, key) |> option.from_result
  }
}

pub fn receives_typing(item: Entry) -> Bool {
  case entry.typing(item) {
    Some(flag) -> flag
    None -> !entry.is_passive(item)
  }
}

fn pool_insert(pool: Pool, item: Entry) -> Pool {
  let key = entry.key(item)
  let typing = case receives_typing(item) {
    True -> dict.insert(pool.typing, key, item)
    False -> pool.typing
  }
  case entry.is_passive(item) {
    True -> Pool(..pool, typing:, passive: dict.insert(pool.passive, key, item))
    False -> Pool(..pool, typing:, live: dict.insert(pool.live, key, item))
  }
}

fn pool_drop(pool: Pool, key: String) -> Pool {
  Pool(
    live: dict.delete(pool.live, key),
    typing: dict.delete(pool.typing, key),
    passive: dict.delete(pool.passive, key),
  )
}

fn view_drop(view: View, key: String) -> View {
  View(
    ..view,
    pool: pool_drop(view.pool, key),
    unplaced: set.delete(view.unplaced, key),
  )
}

fn replace_in_views(index: Index, item: Entry) -> Dict(Key, View) {
  let known = dict.get(index.groups, entry.user_int(item))
  dict.map_values(index.views, fn(_, view) {
    let view = view_drop(view, entry.key(item))
    case known {
      Error(Nil) ->
        View(..view, unplaced: set.insert(view.unplaced, entry.key(item)))
      Ok(group) -> place(view, view.audience, item, group)
    }
  })
}

fn place(
  view: View,
  found: Audience,
  item: Entry,
  group: Option(Group),
) -> View {
  case group {
    None -> view
    Some(group) ->
      case audience.covers(found, group), audience.contains(found, group) {
        False, _ ->
          View(..view, unplaced: set.insert(view.unplaced, entry.key(item)))
        True, True -> View(..view, pool: pool_insert(view.pool, item))
        True, False -> view
      }
  }
}

pub fn channel(
  index: Index,
  channel: Int,
  found: Audience,
  resolve: fn(UserId) -> Option(Group),
) -> #(Index, Option(Pool)) {
  let key = audience.key(found)
  let previous = extended(index, channel, found)
  let index =
    Index(
      ..index,
      clock: index.clock + 1,
      channels: dict.insert(known_channels(index.channels), channel, key),
    )
  case dict.get(index.views, key), previous {
    Ok(view), _ -> use_view(index, key, view, found, resolve)
    Error(Nil), Some(#(older, view)) ->
      use_view(
        Index(..index, views: dict.delete(index.views, older)),
        key,
        view,
        found,
        resolve,
      )
    Error(Nil), None ->
      case set.contains(index.seen, key) {
        True -> fresh_view(index, key, found, resolve)
        False -> #(remember(index, key), None)
      }
  }
}

fn known_channels(channels: Dict(Int, Key)) -> Dict(Int, Key) {
  case dict.size(channels) >= max_channels {
    True -> dict.new()
    False -> channels
  }
}

fn remember(index: Index, key: Key) -> Index {
  let seen = case set.size(index.seen) >= max_seen {
    True -> set.new()
    False -> index.seen
  }
  Index(..index, seen: set.insert(seen, key))
}

fn extended(
  index: Index,
  channel: Int,
  found: Audience,
) -> Option(#(Key, View)) {
  case dict.get(index.channels, channel) {
    Error(Nil) -> None
    Ok(older) ->
      case dict.get(index.views, older) {
        Ok(view) ->
          case audience.extends(view.audience, found) {
            True -> Some(#(older, view))
            False -> None
          }
        Error(Nil) -> None
      }
  }
}

fn use_view(
  index: Index,
  key: Key,
  view: View,
  found: Audience,
  resolve: fn(UserId) -> Option(Group),
) -> #(Index, Option(Pool)) {
  let #(index, view) =
    settle(index, View(..view, audience: found, used: index.clock), resolve)
  #(
    Index(..index, views: dict.insert(index.views, key, view)) |> trimmed,
    Some(view.pool),
  )
}

fn settle(
  index: Index,
  view: View,
  resolve: fn(UserId) -> Option(Group),
) -> #(Index, View) {
  set.fold(
    view.unplaced,
    #(index, View(..view, unplaced: set.new())),
    fn(acc, key) {
      let #(index, view) = acc
      case find(index.all, key) {
        None -> acc
        Some(item) -> {
          let #(index, group) = group_of(index, item, resolve)
          #(index, place(view, view.audience, item, group))
        }
      }
    },
  )
}

fn group_of(
  index: Index,
  item: Entry,
  resolve: fn(UserId) -> Option(Group),
) -> #(Index, Option(Group)) {
  let user = entry.user_int(item)
  case dict.get(index.groups, user) {
    Ok(group) -> #(index, group)
    Error(Nil) -> {
      let group = resolve(entry.user(item))
      #(Index(..index, groups: dict.insert(index.groups, user, group)), group)
    }
  }
}

fn fresh_view(
  index: Index,
  key: Key,
  found: Audience,
  resolve: fn(UserId) -> Option(Group),
) -> #(Index, Option(Pool)) {
  let start =
    View(
      audience: found,
      pool: empty_pool(),
      unplaced: set.new(),
      used: index.clock,
    )
  let #(index, view) =
    list.fold(
      list.append(dict.values(index.all.live), dict.values(index.all.passive)),
      #(index, start),
      fn(acc, item) {
        let #(index, view) = acc
        let #(index, group) = group_of(index, item, resolve)
        #(index, place(view, found, item, group))
      },
    )
  let views = room(index.views, view_size(view))
  #(
    Index(
      ..index,
      views: dict.insert(views, key, view),
      seen: set.delete(index.seen, key),
    ),
    Some(view.pool),
  )
}

fn view_size(view: View) -> Int {
  dict.size(view.pool.live) + dict.size(view.pool.passive)
}

fn room(views: Dict(Key, View), wanted: Int) -> Dict(Key, View) {
  case
    dict.size(views) < max_views && entries(views) + wanted <= max_view_entries
  {
    True -> views
    False ->
      case oldest(views) {
        Some(key) -> room(dict.delete(views, key), wanted)
        None -> views
      }
  }
}

fn trimmed(index: Index) -> Index {
  Index(..index, views: trim(index.views))
}

fn trim(views: Dict(Key, View)) -> Dict(Key, View) {
  case dict.size(views) > 1 && entries(views) > max_view_entries {
    False -> views
    True ->
      case oldest(views) {
        Some(key) -> trim(dict.delete(views, key))
        None -> views
      }
  }
}

fn entries(views: Dict(Key, View)) -> Int {
  dict.fold(views, 0, fn(sum, _, view) { sum + view_size(view) })
}

fn oldest(views: Dict(Key, View)) -> Option(Key) {
  dict.fold(views, None, fn(found, key, view) {
    case found {
      Some(#(_, used)) if used <= view.used -> found
      _ -> Some(#(key, view.used))
    }
  })
  |> option.map(fn(found) { found.0 })
}
