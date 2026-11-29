// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type UserId}
import fluxer_gateway/core/session.{type SessionInbox}
import fluxer_gateway/guild/sessions/entry.{type Entry}
import fluxer_gateway/perms/audience.{type Audience, type Group, type Key}
import gleam/dict.{type Dict}
import gleam/erlang/process.{type Subject}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

const max_views = 32

const min_view_entries = 100_000

const view_entries_per_session = 64

const max_view_entries = 2_000_000

const max_seen = 1024

const max_channels = 4096

const max_picks = 2

pub type Pool {
  Pool(
    live: Dict(String, Entry),
    typing: Dict(String, Entry),
    passive: Dict(String, Entry),
    inboxes: Inboxes,
  )
}

pub opaque type Inboxes {
  Inboxes(
    live: Option(List(Inbox)),
    typing: Option(List(Inbox)),
    passive: Option(List(Inbox)),
  )
}

pub type Slice {
  Live
  Typing
  Passive
}

pub type Picked {
  Picked(entries: Dict(String, Entry), inboxes: List(Inbox))
}

type Inbox =
  Subject(SessionInbox)

type Holders {
  Holders(
    held: Dict(Int, List(Int)),
    holders: Dict(Int, Set(Int)),
    pending: Set(Int),
  )
}

type View {
  View(
    audience: Audience,
    pool: Pool,
    unplaced: Set(String),
    used: Int,
    picks: Dict(Set(Int), Picks),
  )
}

type Picks {
  Picks(entries: Dict(String, Entry), inboxes: Option(List(Inbox)))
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
    roles: Option(Holders),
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
    roles: None,
  )
}

pub fn build(entries: Dict(String, Entry)) -> Index {
  dict.fold(entries, new(), fn(index, _, item) { put(index, None, item) })
}

fn empty_pool() -> Pool {
  Pool(
    live: dict.new(),
    typing: dict.new(),
    passive: dict.new(),
    inboxes: Inboxes(live: None, typing: None, passive: None),
  )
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
        True -> index
        False ->
          placed(
            forget(index, old),
            entry.ref(old) != entry.ref(item),
            entry.routing(item),
          )
      }
    None -> placed(index, True, entry.routing(item))
  }
}

fn placed(index: Index, changed: Bool, item: Entry) -> Index {
  let key = entry.key(item)
  let user = entry.user_int(item)
  let index =
    Index(
      ..index,
      roles: case dict.has_key(index.by_user, user) {
        True -> index.roles
        False -> option.map(index.roles, held_pending(_, user))
      },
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
  let remains = dict.has_key(index.by_user, user)
  Index(
    ..index,
    groups: case remains {
      True -> index.groups
      False -> dict.delete(index.groups, user)
    },
    roles: case remains {
      True -> index.roles
      False -> option.map(index.roles, held_drop(_, user))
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
  let #(typing, typing_inboxes) = case receives_typing(item) {
    True -> #(dict.insert(pool.typing, key, item), None)
    False -> #(pool.typing, pool.inboxes.typing)
  }
  case entry.is_passive(item) {
    True ->
      Pool(
        ..pool,
        typing:,
        passive: dict.insert(pool.passive, key, item),
        inboxes: Inboxes(..pool.inboxes, typing: typing_inboxes, passive: None),
      )
    False ->
      Pool(
        ..pool,
        typing:,
        live: dict.insert(pool.live, key, item),
        inboxes: Inboxes(..pool.inboxes, typing: typing_inboxes, live: None),
      )
  }
}

fn pool_drop(pool: Pool, key: String) -> Pool {
  let live = dict.has_key(pool.live, key)
  let typing = dict.has_key(pool.typing, key)
  let passive = dict.has_key(pool.passive, key)
  case live || typing || passive {
    False -> pool
    True ->
      Pool(
        live: dict.delete(pool.live, key),
        typing: dict.delete(pool.typing, key),
        passive: dict.delete(pool.passive, key),
        inboxes: Inboxes(
          live: kept(pool.inboxes.live, live),
          typing: kept(pool.inboxes.typing, typing),
          passive: kept(pool.inboxes.passive, passive),
        ),
      )
  }
}

fn kept(cached: Option(List(Inbox)), changed: Bool) -> Option(List(Inbox)) {
  case changed {
    True -> None
    False -> cached
  }
}

pub fn inboxes(
  index: Index,
  channel: Option(Int),
  slice: Slice,
) -> #(Index, Option(List(Inbox))) {
  case channel {
    None -> {
      let #(pool, found) = pool_inboxes(index.all, slice)
      case pool {
        Some(pool) -> #(Index(..index, all: pool), Some(found))
        None -> #(index, Some(found))
      }
    }
    Some(channel) ->
      case
        dict.get(index.channels, channel)
        |> result.try(fn(key) {
          dict.get(index.views, key) |> result.map(fn(view) { #(key, view) })
        })
      {
        Error(Nil) -> #(index, None)
        Ok(#(key, view)) -> {
          let #(pool, found) = pool_inboxes(view.pool, slice)
          case pool {
            Some(pool) -> #(
              Index(
                ..index,
                views: dict.insert(index.views, key, View(..view, pool:)),
              ),
              Some(found),
            )
            None -> #(index, Some(found))
          }
        }
      }
  }
}

fn pool_inboxes(pool: Pool, slice: Slice) -> #(Option(Pool), List(Inbox)) {
  let cached = case slice {
    Live -> pool.inboxes.live
    Typing -> pool.inboxes.typing
    Passive -> pool.inboxes.passive
  }
  case cached {
    Some(found) -> #(None, found)
    None ->
      case slice {
        Live -> {
          let found = inboxes_of(pool.live)
          #(
            Some(
              Pool(..pool, inboxes: Inboxes(..pool.inboxes, live: Some(found))),
            ),
            found,
          )
        }
        Typing -> {
          let found = inboxes_of(pool.typing)
          #(
            Some(
              Pool(
                ..pool,
                inboxes: Inboxes(..pool.inboxes, typing: Some(found)),
              ),
            ),
            found,
          )
        }
        Passive -> {
          let found = inboxes_of(pool.passive)
          #(
            Some(
              Pool(
                ..pool,
                inboxes: Inboxes(..pool.inboxes, passive: Some(found)),
              ),
            ),
            found,
          )
        }
      }
  }
}

fn inboxes_of(entries: Dict(String, Entry)) -> List(Inbox) {
  dict.fold(entries, [], fn(acc, _, item) { [entry.ref(item).inbox, ..acc] })
}

fn view_drop(view: View, key: String) -> View {
  View(
    ..view,
    pool: pool_drop(view.pool, key),
    unplaced: set.delete(view.unplaced, key),
    picks: picks_drop(view.picks, key),
  )
}

fn picks_drop(
  picks: Dict(Set(Int), Picks),
  key: String,
) -> Dict(Set(Int), Picks) {
  case dict.is_empty(picks) {
    True -> picks
    False ->
      dict.map_values(picks, fn(_, found) {
        case dict.has_key(found.entries, key) {
          True -> Picks(entries: dict.delete(found.entries, key), inboxes: None)
          False -> found
        }
      })
  }
}

fn picks_add(
  picks: Dict(Set(Int), Picks),
  roles: Option(Holders),
  item: Entry,
) -> Dict(Set(Int), Picks) {
  case dict.is_empty(picks) || !entry.is_passive(item) {
    True -> picks
    False -> {
      let held = held_roles(roles, entry.user_int(item))
      dict.map_values(picks, fn(wanted, found) {
        case holds(held, wanted) {
          True ->
            Picks(
              entries: dict.insert(found.entries, entry.key(item), item),
              inboxes: None,
            )
          False -> found
        }
      })
    }
  }
}

fn held_roles(roles: Option(Holders), user: Int) -> List(Int) {
  case roles {
    Some(found) -> dict.get(found.held, user) |> result.unwrap([])
    None -> []
  }
}

fn holds(held: List(Int), wanted: Set(Int)) -> Bool {
  list.any(held, set.contains(wanted, _))
}

fn replace_in_views(index: Index, item: Entry) -> Dict(Key, View) {
  let known = dict.get(index.groups, entry.user_int(item))
  dict.map_values(index.views, fn(_, view) {
    let view = view_drop(view, entry.key(item))
    case known {
      Error(Nil) ->
        View(..view, unplaced: set.insert(view.unplaced, entry.key(item)))
      Ok(group) -> place(view, view.audience, item, group, index.roles)
    }
  })
}

fn place(
  view: View,
  found: Audience,
  item: Entry,
  group: Option(Group),
  roles: Option(Holders),
) -> View {
  case group {
    None -> view
    Some(group) ->
      case audience.covers(found, group), audience.contains(found, group) {
        False, _ ->
          View(..view, unplaced: set.insert(view.unplaced, entry.key(item)))
        True, True ->
          View(
            ..view,
            pool: pool_insert(view.pool, item),
            picks: picks_add(view.picks, roles, item),
          )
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
          #(index, place(view, view.audience, item, group, index.roles))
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
      picks: dict.new(),
    )
  let #(index, view) =
    list.fold(
      list.append(dict.values(index.all.live), dict.values(index.all.passive)),
      #(index, start),
      fn(acc, item) {
        let #(index, view) = acc
        let #(index, group) = group_of(index, item, resolve)
        #(index, place(view, found, item, group, index.roles))
      },
    )
  let views = room(index.views, view_size(view), view_cap(index))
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
  dict.fold(
    view.picks,
    dict.size(view.pool.live) + dict.size(view.pool.passive),
    fn(sum, _, found) { sum + dict.size(found.entries) },
  )
}

pub fn cap_for(sessions: Int) -> Int {
  int.max(min_view_entries, sessions * view_entries_per_session)
  |> int.min(max_view_entries)
}

pub fn view_cap(index: Index) -> Int {
  cap_for(dict.size(index.all.live) + dict.size(index.all.passive))
}

fn room(views: Dict(Key, View), wanted: Int, cap: Int) -> Dict(Key, View) {
  case dict.size(views) < max_views && entries(views) + wanted <= cap {
    True -> views
    False ->
      case oldest(views) {
        Some(key) -> room(dict.delete(views, key), wanted, cap)
        None -> views
      }
  }
}

fn trimmed(index: Index) -> Index {
  Index(..index, views: trim(index.views, view_cap(index)))
}

fn trim(views: Dict(Key, View), cap: Int) -> Dict(Key, View) {
  case dict.size(views) > 1 && entries(views) > cap {
    False -> views
    True ->
      case oldest(views) {
        Some(key) -> trim(dict.delete(views, key), cap)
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

pub fn roles_changed(index: Index, user: Int) -> Index {
  case dict.has_key(index.by_user, user) {
    True ->
      Index(..index, roles: option.map(index.roles, held_pending(_, user)))
    False -> index
  }
}

pub fn forget_roles(index: Index) -> Index {
  Index(..clear_picks(index), roles: None)
}

fn clear_picks(index: Index) -> Index {
  Index(
    ..index,
    views: dict.map_values(index.views, fn(_, view) {
      View(..view, picks: dict.new())
    }),
  )
}

pub fn role_holders(
  index: Index,
  roles: Set(Int),
  read: fn(Int) -> List(Int),
) -> #(Index, Set(Int)) {
  let #(index, found) = case index.roles {
    Some(found) ->
      set.fold(
        found.pending,
        #(index, Holders(..found, pending: set.new())),
        fn(acc, user) {
          let #(index, found) = acc
          let old = dict.get(found.held, user) |> result.unwrap([])
          let new = read(user)
          case old == new {
            True -> acc
            False -> #(
              repick(index, user, old, new),
              held_put(held_drop(found, user), user, new),
            )
          }
        },
      )
    None -> #(
      clear_picks(index),
      dict.fold(
        index.by_user,
        Holders(held: dict.new(), holders: dict.new(), pending: set.new()),
        fn(acc, user, _) { held_put(acc, user, read(user)) },
      ),
    )
  }
  let users =
    set.fold(roles, set.new(), fn(acc, role) {
      case dict.get(found.holders, role) {
        Ok(users) -> set.union(acc, users)
        Error(Nil) -> acc
      }
    })
  #(Index(..index, roles: Some(found)), users)
}

pub fn passive_picks(
  index: Index,
  channel: Option(Int),
  roles: Set(Int),
  read: fn(Int) -> List(Int),
) -> #(Index, Set(Int), Option(Picked)) {
  let #(index, users) = role_holders(index, roles, read)
  let found =
    option.to_result(channel, Nil)
    |> result.try(dict.get(index.channels, _))
    |> result.try(fn(key) {
      dict.get(index.views, key) |> result.map(fn(view) { #(key, view) })
    })
    |> result.try(fn(found) {
      case set.size(users) * 4 > dict.size({ found.1 }.pool.passive) {
        True -> Ok(found)
        False -> Error(Nil)
      }
    })
  case found {
    Ok(#(key, view)) -> {
      let picks = case dict.get(view.picks, roles) {
        Ok(picks) -> picks
        Error(Nil) ->
          Picks(
            entries: dict.filter(view.pool.passive, fn(_, item) {
              set.contains(users, entry.user_int(item))
            }),
            inboxes: None,
          )
      }
      let inboxes = case picks.inboxes {
        Some(inboxes) -> inboxes
        None -> inboxes_of(picks.entries)
      }
      let kept = case dict.has_key(view.picks, roles) {
        True -> view.picks
        False ->
          case dict.size(view.picks) >= max_picks {
            True -> dict.new()
            False -> view.picks
          }
      }
      let view =
        View(
          ..view,
          picks: dict.insert(
            kept,
            roles,
            Picks(..picks, inboxes: Some(inboxes)),
          ),
        )
      #(
        Index(..index, views: dict.insert(index.views, key, view)) |> trimmed,
        users,
        Some(Picked(entries: picks.entries, inboxes:)),
      )
    }
    Error(Nil) -> #(index, users, None)
  }
}

fn repick(index: Index, user: Int, old: List(Int), new: List(Int)) -> Index {
  let keys = keys_of(index, user)
  Index(
    ..index,
    views: dict.map_values(index.views, fn(_, view) {
      case dict.is_empty(view.picks) {
        True -> view
        False ->
          View(
            ..view,
            picks: dict.map_values(view.picks, fn(wanted, found) {
              case holds(old, wanted), holds(new, wanted) {
                False, True ->
                  Picks(
                    entries: list.fold(keys, found.entries, fn(acc, key) {
                      case dict.get(view.pool.passive, key) {
                        Ok(item) -> dict.insert(acc, key, item)
                        Error(Nil) -> acc
                      }
                    }),
                    inboxes: None,
                  )
                True, False ->
                  Picks(
                    entries: list.fold(keys, found.entries, dict.delete),
                    inboxes: None,
                  )
                _, _ -> found
              }
            }),
          )
      }
    }),
  )
}

fn held_pending(found: Holders, user: Int) -> Holders {
  Holders(..found, pending: set.insert(found.pending, user))
}

fn held_put(found: Holders, user: Int, roles: List(Int)) -> Holders {
  case roles {
    [] -> found
    _ ->
      Holders(
        ..found,
        held: dict.insert(found.held, user, roles),
        holders: list.fold(roles, found.holders, fn(acc, role) {
          dict.upsert(acc, role, fn(users) {
            option.unwrap(users, set.new()) |> set.insert(user)
          })
        }),
      )
  }
}

fn held_drop(found: Holders, user: Int) -> Holders {
  case dict.get(found.held, user) {
    Error(Nil) -> Holders(..found, pending: set.delete(found.pending, user))
    Ok(roles) ->
      Holders(
        held: dict.delete(found.held, user),
        holders: list.fold(roles, found.holders, fn(acc, role) {
          case dict.get(acc, role) {
            Error(Nil) -> acc
            Ok(users) -> {
              let rest = set.delete(users, user)
              case set.is_empty(rest) {
                True -> dict.delete(acc, role)
                False -> dict.insert(acc, role, rest)
              }
            }
          }
        }),
        pending: set.delete(found.pending, user),
      )
  }
}
