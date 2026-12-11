// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/channel.{type Channel}
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/json_tree.{type JsonTree}
import fluxer_gateway/core/permissions
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/perms
import fluxer_gateway/threads/access
import fluxer_gateway/threads/context.{type Context}
import fluxer_gateway/threads/payload
import fluxer_gateway/threads/rows
import fluxer_gateway/threads/store.{type ThreadStore}
import fluxer_gateway/threads/thread.{type Thread}
import fluxer_gateway/threads/value.{type Object}
import gleam/dict.{type Dict}
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set

pub type SyncScope {
  AllThreads
  JoinedThreads
}

pub fn guild_threads(
  threads: ThreadStore,
  ctx: Context,
  user: UserId,
  bot: Bool,
) -> List(Json) {
  let scope = case bot {
    True -> AllThreads
    False -> JoinedThreads
  }
  viewable(threads, ctx, user, scope)
  |> list.map(fn(entry) { value.to_json(with_own_member(threads, user, entry)) })
}

fn with_own_member(
  threads: ThreadStore,
  user: UserId,
  entry: Thread,
) -> Object {
  let base = thread.payload(entry)
  case
    rows.get_member(
      store.rows(threads),
      thread.id_int(entry),
      id.user_id_to_int(user),
    )
  {
    Some(member) ->
      value.insert(
        base,
        "member",
        json_tree.Object(thread.own_member_payload(member)),
      )
    None -> base
  }
}

pub fn viewable(
  threads: ThreadStore,
  ctx: Context,
  user: UserId,
  scope: SyncScope,
) -> List(Thread) {
  candidates(threads, user, scope)
  |> access.visible(threads, ctx, user, _, fn(entry) { entry })
}

fn candidates(
  threads: ThreadStore,
  user: UserId,
  scope: SyncScope,
) -> List(Thread) {
  let table = store.rows(threads)
  case scope {
    AllThreads -> rows.threads(table)
    JoinedThreads ->
      rows.user_thread_ids(table, id.user_id_to_int(user))
      |> list.filter_map(fn(key) {
        rows.get_thread(table, key) |> option.to_result(Nil)
      })
  }
}

fn parent_candidates(
  table: rows.Rows,
  parents: List(ChannelId),
) -> List(Thread) {
  parents
  |> list.flat_map(fn(parent) {
    rows.parent_thread_ids(table, id.channel_id_to_int(parent))
  })
  |> list.filter_map(fn(key) {
    rows.get_thread(table, key) |> option.to_result(Nil)
  })
}

pub opaque type Parents {
  Parents(
    parents: List(ChannelId),
    threads: List(#(Thread, JsonTree)),
    by_id: Dict(Int, #(Thread, JsonTree)),
    count: Int,
    all: JsonTree,
    classes: List(#(Option(ChannelId), Bool)),
    shared: RawJson,
  )
}

pub type ParentsSync {
  NoSync
  SharedSync(RawJson)
  OwnSync(RawJson)
}

pub fn parents(
  threads: ThreadStore,
  ctx: Context,
  added: List(ChannelId),
) -> Parents {
  let table = store.rows(threads)
  let parents =
    list.filter(added, fn(parent) {
      rows.parent_thread_ids(table, id.channel_id_to_int(parent)) != []
    })
  let found =
    parent_candidates(table, parents)
    |> list.map(fn(entry) { #(entry, encoded(entry)) })
  let all =
    json_tree.Array(list.map(found, fn(pair) { pair.1 }))
    |> json_tree.to_raw
    |> json_tree.Raw
  Parents(
    parents:,
    threads: found,
    by_id: list.fold(found, dict.new(), fn(acc, pair) {
      dict.insert(acc, thread.id_int(pair.0), pair)
    }),
    count: list.length(found),
    all:,
    classes: list.map(found, fn(pair) {
      #(thread.parent(pair.0), thread.is_private(pair.0))
    })
      |> list.unique,
    shared: parents_payload(ctx, all, [], parents),
  )
}

pub fn has_parents(found: Parents) -> Bool {
  found.parents != []
}

pub fn list_sync(
  threads: ThreadStore,
  ctx: Context,
  user: UserId,
  scope: SyncScope,
) -> Object {
  let visible = viewable(threads, ctx, user, scope)
  sync_object(
    ctx,
    json_tree.Array(list.map(visible, encoded)),
    own_members(threads, user, visible),
  )
}

pub fn parents_sync(
  threads: ThreadStore,
  ctx: Context,
  user: UserId,
  found: Parents,
  scope: SyncScope,
) -> ParentsSync {
  let joined =
    rows.user_thread_ids(store.rows(threads), id.user_id_to_int(user))
    |> list.filter_map(dict.get(found.by_id, _))
  case scope, joined {
    JoinedThreads, [] -> NoSync
    JoinedThreads, _ -> OwnSync(own_sync(threads, ctx, user, found, joined))
    AllThreads, [] ->
      case access.sees_all(ctx, user, found.classes) {
        True -> SharedSync(found.shared)
        False -> OwnSync(own_sync(threads, ctx, user, found, found.threads))
      }
    AllThreads, _ -> OwnSync(own_sync(threads, ctx, user, found, found.threads))
  }
}

fn own_sync(
  threads: ThreadStore,
  ctx: Context,
  user: UserId,
  found: Parents,
  candidates: List(#(Thread, JsonTree)),
) -> RawJson {
  let visible =
    access.visible(threads, ctx, user, candidates, fn(pair) { pair.0 })
  let payloads = case list.length(visible) == found.count {
    True -> found.all
    False -> json_tree.Array(list.map(visible, fn(pair) { pair.1 }))
  }
  parents_payload(
    ctx,
    payloads,
    own_members(threads, user, list.map(visible, fn(pair) { pair.0 })),
    found.parents,
  )
}

fn parents_payload(
  ctx: Context,
  payloads: JsonTree,
  members: List(JsonTree),
  parents: List(ChannelId),
) -> RawJson {
  sync_object(ctx, payloads, members)
  |> value.insert(
    "channel_ids",
    json_tree.Array(
      list.map(parents, fn(parent) {
        value.id_string(id.channel_id_to_int(parent))
      }),
    ),
  )
  |> value.to_raw
}

fn encoded(entry: Thread) -> JsonTree {
  json_tree.Raw(value.to_raw(thread.payload(entry)))
}

fn own_members(
  threads: ThreadStore,
  user: UserId,
  visible: List(Thread),
) -> List(JsonTree) {
  let table = store.rows(threads)
  list.filter_map(visible, fn(entry) {
    rows.get_member(table, thread.id_int(entry), id.user_id_to_int(user))
    |> option.map(fn(member) { json_tree.Object(thread.member_object(member)) })
    |> option.to_result(Nil)
  })
}

fn sync_object(
  ctx: Context,
  payloads: JsonTree,
  members: List(JsonTree),
) -> Object {
  [
    #("guild_id", value.id_string(id.guild_id_to_int(ctx.guild))),
    #("threads", payloads),
    #("members", json_tree.Array(members)),
  ]
}

pub fn hide_for_non_viewer(
  ctx: Context,
  user: UserId,
  channels: List(Channel),
) -> List(RawJson) {
  visible_for_non_viewer(ctx, user, channels)
  |> list.map(fn(entry) { mask_channel(channel.raw(entry)) })
}

pub fn visible_for_non_viewer(
  ctx: Context,
  user: UserId,
  channels: List(Channel),
) -> List(Channel) {
  let kept =
    list.filter(channels, fn(entry) {
      !channel.is_thread_only_kind(channel.kind(entry))
    })
  case list.length(kept) == list.length(channels) {
    True -> kept
    False -> drop_forum_only_categories(ctx, user, kept)
  }
}

pub fn mask_channel(wire: RawJson) -> RawJson {
  value.as_object(value.expand(wire))
  |> payload.mask_channel
  |> value.to_raw
}

fn drop_forum_only_categories(
  ctx: Context,
  user: UserId,
  channels: List(Channel),
) -> List(Channel) {
  let parents =
    channels
    |> list.filter(fn(entry) { channel.kind(entry) != channel.Category })
    |> list.filter_map(fn(entry) {
      channel.parent(entry) |> option.to_result(Nil)
    })
    |> set.from_list
  list.filter(channels, fn(entry) {
    channel.kind(entry) != channel.Category
    || set.contains(parents, channel.id(entry))
    || category_visible(ctx, user, channel.id(entry))
  })
}

fn category_visible(ctx: Context, user: UserId, category: ChannelId) -> Bool {
  own_view(ctx, user, category)
  || perms.has_virtual_view(ctx.reader, user, category) == Ok(True)
}

fn own_view(ctx: Context, user: UserId, channel_id: ChannelId) -> Bool {
  case perms.permissions(ctx.reader, user, perms.ChannelScope(channel_id)) {
    Ok(granted) -> permissions.has(granted, permissions.ViewChannel)
    Error(_) -> False
  }
}
