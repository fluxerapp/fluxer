// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/clock
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/member
import fluxer_gateway/core/permissions.{type Permissions}
import fluxer_gateway/core/snowflake
import fluxer_gateway/perms
import fluxer_gateway/threads/context.{type Context}
import fluxer_gateway/threads/metrics
import fluxer_gateway/threads/rows
import fluxer_gateway/threads/store.{type ThreadStore}
import fluxer_gateway/threads/thread.{type Thread}
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

const max_memo_entries = 8192

pub type Memo =
  Dict(Int, Bool)

pub fn new_memo() -> Memo {
  dict.new()
}

pub fn thread_permissions(
  threads: ThreadStore,
  ctx: Context,
  user: UserId,
  entry: Thread,
) -> Permissions {
  case known_parent(ctx, entry) {
    None -> permissions.none()
    Some(parent) ->
      granted(
        ctx,
        user,
        parent,
        thread.is_private(entry),
        is_thread_member(threads, entry, user),
        timed_out(ctx, user),
      )
  }
}

pub fn visible(
  threads: ThreadStore,
  ctx: Context,
  user: UserId,
  items: List(a),
  thread_of: fn(a) -> Thread,
) -> List(a) {
  let timed_out = timed_out(ctx, user)
  let #(kept, _) =
    list.fold(items, #([], dict.new()), fn(acc, item) {
      let #(kept, seen) = acc
      let entry = thread_of(item)
      case known_parent(ctx, entry) {
        None -> acc
        Some(parent) -> {
          let key = #(
            parent,
            thread.is_private(entry),
            is_thread_member(threads, entry, user),
          )
          let #(allowed, seen) = case dict.get(seen, key) {
            Ok(found) -> #(found, seen)
            Error(Nil) -> {
              let found =
                granted(ctx, user, key.0, key.1, key.2, timed_out)
                |> permissions.has(permissions.ViewChannel)
              #(found, dict.insert(seen, key, found))
            }
          }
          case allowed {
            True -> #([item, ..kept], seen)
            False -> #(kept, seen)
          }
        }
      }
    })
  list.reverse(kept)
}

pub fn sees_all(
  ctx: Context,
  user: UserId,
  classes: List(#(Option(ChannelId), Bool)),
) -> Bool {
  let timed_out = timed_out(ctx, user)
  list.all(classes, fn(class) {
    case class.0 {
      Some(parent) ->
        case ctx.channel(parent) {
          Some(_) ->
            granted(ctx, user, parent, class.1, False, timed_out)
            |> permissions.has(permissions.ViewChannel)
          None -> False
        }
      None -> False
    }
  })
}

fn known_parent(ctx: Context, entry: Thread) -> Option(ChannelId) {
  let parent = case thread.parent(entry) {
    Some(parent) ->
      case ctx.channel(parent) {
        Some(_) -> Some(parent)
        None -> None
      }
    None -> None
  }
  case parent {
    None -> metrics.unknown_parent()
    Some(_) -> Nil
  }
  parent
}

fn timed_out(ctx: Context, user: UserId) -> Bool {
  case ctx.member(user) {
    Some(found) -> member.is_timed_out(found, now_ms: clock.system_ms())
    None -> False
  }
}

fn granted(
  ctx: Context,
  user: UserId,
  parent: ChannelId,
  private: Bool,
  joined: Bool,
  timed_out: Bool,
) -> Permissions {
  perms.thread_permissions(ctx.reader, user, parent, private, joined, timed_out)
  |> result.unwrap(permissions.none())
}

fn is_thread_member(threads: ThreadStore, entry: Thread, user: UserId) -> Bool {
  let user = id.user_id_to_int(user)
  let table = store.rows(threads)
  case rows.has_thread(table, thread.id_int(entry)) {
    True -> rows.is_member(table, thread.id_int(entry), user)
    False -> list.contains(thread.listed_members(entry), user)
  }
}

pub fn can_view(
  threads: ThreadStore,
  ctx: Context,
  user: UserId,
  entry: Thread,
) -> Bool {
  permissions.has(
    thread_permissions(threads, ctx, user, entry),
    permissions.ViewChannel,
  )
}

pub fn message_readable(
  granted: Permissions,
  message: Option(Int),
  cutoff_ms: Option(Int),
) -> Bool {
  case message {
    None -> True
    Some(message) ->
      permissions.has(granted, permissions.ReadMessageHistory)
      || case cutoff_ms {
        Some(cutoff) -> snowflake.timestamp_ms(message) >= cutoff
        None -> False
      }
  }
}

pub fn view_access(
  threads: ThreadStore,
  ctx: Context,
  user: UserId,
  entry: Thread,
  message: Option(Int),
  memo: Memo,
) -> #(Bool, Memo) {
  let key = id.user_id_to_int(user)
  case dict.get(memo, key) {
    Ok(known) -> #(known, memo)
    Error(Nil) -> {
      let granted = thread_permissions(threads, ctx, user, entry)
      let visible =
        permissions.has(granted, permissions.ViewChannel)
        && message_readable(granted, message, ctx.history_cutoff_ms)
      let memo = case dict.size(memo) < max_memo_entries {
        True -> dict.insert(memo, key, visible)
        False -> memo
      }
      #(visible, memo)
    }
  }
}
