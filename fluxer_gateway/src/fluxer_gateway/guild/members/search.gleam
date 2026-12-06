// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type ChannelId, type RoleId, type UserId}
import fluxer_gateway/core/member
import fluxer_gateway/core/user
import fluxer_gateway/guild/inbox.{type MentionPage}
import fluxer_gateway/guild/members.{type MembersTable}
import gleam/bool
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set.{type Set}

pub type Entry {
  Entry(user: Int, direct: Bool, role: Bool, everyone: Bool)
}

pub type Page {
  Page(entries: List(Entry), next_cursor: Option(Int))
}

const max_scan = 50_000

pub fn page(
  table: MembersTable,
  request: MentionPage,
  connected: fn(Int) -> Bool,
  universe: Option(Set(Int)),
  can_view: fn(UserId, ChannelId) -> Bool,
) -> Page {
  let direct =
    request.users
    |> list.map(id.user_id_to_int)
    |> set.from_list
  case
    universe,
    request.mention_everyone || request.mention_here,
    request.roles
  {
    Some(thread_members), _, _ ->
      in_thread(table, request, thread_members, direct, connected, can_view)
    None, False, [] ->
      direct
      |> set.to_list
      |> list.sort(int.compare)
      |> after_cursor(request.cursor)
      |> take(
        request.limit,
        fn(user_int) {
          lookup_entry(table, request, user_int, direct, connected, can_view)
        },
        [],
      )
    None, _, _ -> walk(table, request, direct, connected, can_view)
  }
}

fn in_thread(
  table: MembersTable,
  request: MentionPage,
  thread_members: Set(Int),
  direct: Set(Int),
  connected: fn(Int) -> Bool,
  can_view: fn(UserId, ChannelId) -> Bool,
) -> Page {
  let here = case request.mention_here {
    True -> set.filter(thread_members, connected)
    False -> set.new()
  }
  let mentioned =
    here
    |> set.union(set.from_list(members.with_any_role(table, request.roles)))
    |> set.union(direct)
  let candidates = case request.mention_everyone {
    True ->
      thread_members
      |> set.filter(fn(user) {
        id.user_id(user)
        |> result.map(members.has(table, _))
        |> result.unwrap(False)
      })
      |> set.union(mentioned)
    False -> mentioned
  }
  candidates
  |> set.to_list
  |> list.sort(int.compare)
  |> after_cursor(request.cursor)
  |> take(
    request.limit,
    fn(user_int) {
      lookup_entry(table, request, user_int, direct, connected, can_view)
    },
    [],
  )
}

fn after_cursor(candidates: List(Int), cursor: Option(Int)) -> List(Int) {
  case cursor {
    Some(cursor) -> list.drop_while(candidates, fn(user) { user <= cursor })
    None -> candidates
  }
}

fn walk(
  table: MembersTable,
  request: MentionPage,
  direct: Set(Int),
  connected: fn(Int) -> Bool,
  can_view: fn(UserId, ChannelId) -> Bool,
) -> Page {
  let walked =
    members.walk_after(
      table,
      request.cursor,
      max_scan,
      #([], 0),
      fn(acc, user_int, row) {
        let #(found, count) = acc
        case entry(request, user_int, row, direct, connected, can_view) {
          None -> list.Continue(acc)
          Some(hit) ->
            case count + 1 >= request.limit {
              True -> list.Stop(#([hit, ..found], count + 1))
              False -> list.Continue(#([hit, ..found], count + 1))
            }
        }
      },
    )
  let #(found, _) = walked.acc
  Page(list.reverse(found), case walked.finished {
    True -> None
    False -> walked.last
  })
}

fn take(
  candidates: List(Int),
  limit: Int,
  build: fn(Int) -> Option(Entry),
  acc: List(Entry),
) -> Page {
  case candidates, limit {
    [], _ -> Page(list.reverse(acc), None)
    _, 0 -> Page(list.reverse(acc), None)
    [user, ..rest], _ ->
      case build(user) {
        None -> take(rest, limit, build, acc)
        Some(found) ->
          case limit {
            1 ->
              Page(list.reverse([found, ..acc]), case rest {
                [] -> None
                _ -> Some(user)
              })
            _ -> take(rest, limit - 1, build, [found, ..acc])
          }
      }
  }
}

fn lookup_entry(
  table: MembersTable,
  request: MentionPage,
  user_int: Int,
  direct: Set(Int),
  connected: fn(Int) -> Bool,
  can_view: fn(UserId, ChannelId) -> Bool,
) -> Option(Entry) {
  {
    use user_id <- result.try(id.user_id(user_int) |> result.replace_error(Nil))
    members.get(table, user_id) |> option.to_result(Nil)
  }
  |> option.from_result
  |> option.then(entry(request, user_int, _, direct, connected, can_view))
}

fn entry(
  request: MentionPage,
  user_int: Int,
  row: member.Member,
  direct: Set(Int),
  connected: fn(Int) -> Bool,
  can_view: fn(UserId, ChannelId) -> Bool,
) -> Option(Entry) {
  {
    use user_id <- result.try(id.user_id(user_int) |> result.replace_error(Nil))
    use <- bool.guard(user_id == request.author, Error(Nil))
    use <- bool.guard(
      user.is_bot(member.user(row))
        || joined_after(row, max_joined_at(request))
        || !can_view(user_id, request.channel),
      Error(Nil),
    )
    let is_direct = set.contains(direct, user_int)
    let by_role = has_any_role(member.roles(row), request.roles)
    let everyone =
      request.mention_everyone
      || { request.mention_here && connected(user_int) }
    case is_direct || by_role || everyone {
      True ->
        Ok(Entry(user: user_int, direct: is_direct, role: by_role, everyone:))
      False -> Error(Nil)
    }
  }
  |> option.from_result
}

@external(erlang, "erlang", "tuple_size")
fn page_size(request: MentionPage) -> Int

fn max_joined_at(request: MentionPage) -> Option(Int) {
  case page_size(request) > 9 {
    True -> request.max_joined_at
    False -> None
  }
}

fn joined_after(row: member.Member, max_joined_at: Option(Int)) -> Bool {
  case max_joined_at, member.joined_at_ms(row) {
    Some(limit), Some(joined) -> joined > limit
    _, _ -> False
  }
}

fn has_any_role(held: List(RoleId), wanted: List(RoleId)) -> Bool {
  list.any(held, fn(role_id) { list.contains(wanted, role_id) })
}

pub fn to_json(result: Page) -> Json {
  json.object([
    #(
      "mentions",
      json.array(result.entries, fn(found) {
        json.object([
          #("user_id", id.json(found.user)),
          #("direct", json.bool(found.direct)),
          #("role", json.bool(found.role)),
          #("everyone", json.bool(found.everyone)),
        ])
      }),
    ),
    #("next_cursor", case result.next_cursor {
      Some(cursor) -> id.json(cursor)
      None -> json.null()
    }),
  ])
}
