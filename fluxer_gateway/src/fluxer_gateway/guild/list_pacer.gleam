// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/session.{type SessionId, type SessionRef}
import fluxer_gateway/telemetry/metrics as telemetry
import gleam/dict.{type Dict}
import gleam/dynamic.{type Dynamic}
import gleam/erlang/atom.{type Atom}
import gleam/list
import gleam/option.{type Option, None, Some}

const default_members = 5000

const default_capacity = 20_000

const max_requests = 8

pub const queued_total = "fluxer_gateway_guild_member_list_queued_total"

pub const served_total = "fluxer_gateway_guild_member_list_served_total"

pub const coalesced_total = "fluxer_gateway_guild_member_list_coalesced_total"

pub const overflow_total = "fluxer_gateway_guild_member_list_overflow_total"

pub opaque type Pacer {
  Inline
  Pacer(
    entries: Dict(SessionId, Entry),
    front: List(SessionId),
    back: List(SessionId),
    size: Int,
    capacity: Int,
    scheduled: Bool,
  )
}

pub type Entry {
  Entry(ref: SessionRef, requests: List(Request), resync: Bool)
}

pub type Request {
  Request(data: Dynamic, at_ms: Int)
}

pub type Pushed {
  Queued(Pacer)
  ServeNow(Pacer, Entry)
}

@external(erlang, "application", "get_env")
fn get_int_env(app: Atom, key: Atom, default: Int) -> Int

pub fn new(member_count: Int) -> Pacer {
  let app = atom.create("fluxer_gateway")
  let threshold =
    get_int_env(
      app,
      atom.create("guild_member_list_pace_members"),
      default_members,
    )
  case member_count >= threshold {
    True ->
      Pacer(
        entries: dict.new(),
        front: [],
        back: [],
        size: 0,
        capacity: get_int_env(
          app,
          atom.create("guild_member_list_pace_capacity"),
          default_capacity,
        ),
        scheduled: False,
      )
    False -> Inline
  }
}

pub fn is_on(pacer: Pacer) -> Bool {
  pacer != Inline
}

pub fn size(pacer: Pacer) -> Int {
  case pacer {
    Inline -> 0
    Pacer(size:, ..) -> size
  }
}

pub fn is_pending(pacer: Pacer, session: SessionId) -> Bool {
  case pacer {
    Inline -> False
    Pacer(entries:, ..) -> dict.has_key(entries, session)
  }
}

pub fn requests(entry: Entry) -> List(Request) {
  list.reverse(entry.requests)
}

pub fn push(pacer: Pacer, ref: SessionRef, data: Dynamic, now: Int) -> Pushed {
  add(pacer, ref, Some(Request(data:, at_ms: now)))
}

pub fn resync(pacer: Pacer, ref: SessionRef) -> Pushed {
  add(pacer, ref, None)
}

fn add(pacer: Pacer, ref: SessionRef, request: Option(Request)) -> Pushed {
  case pacer {
    Inline -> Queued(pacer)
    Pacer(entries:, ..) ->
      case dict.get(entries, ref.id) {
        Ok(found) -> {
          count_unit(request, found.resync)
          let entry = merge(found, ref, request)
          case list.length(entry.requests) > max_requests {
            True -> ServeNow(forget(pacer, ref.id), entry)
            False ->
              Queued(
                Pacer(..pacer, entries: dict.insert(entries, ref.id, entry)),
              )
          }
        }
        Error(Nil) -> {
          count_unit(request, False)
          let entry =
            merge(Entry(ref:, requests: [], resync: False), ref, request)
          let queued =
            Pacer(
              ..pacer,
              entries: dict.insert(entries, ref.id, entry),
              back: [ref.id, ..pacer.back],
              size: pacer.size + 1,
            )
          case queued.size > queued.capacity {
            True ->
              case pop(queued, 1) {
                #(rest, [oldest]) -> ServeNow(rest, oldest)
                #(rest, _) -> Queued(rest)
              }
            False -> Queued(queued)
          }
        }
      }
  }
}

fn count_unit(request: Option(Request), resync: Bool) -> Nil {
  case request, resync {
    None, True -> Nil
    _, _ -> telemetry.counter(queued_total, [], 1)
  }
}

fn merge(entry: Entry, ref: SessionRef, request: Option(Request)) -> Entry {
  case request {
    Some(found) -> Entry(..entry, ref:, requests: [found, ..entry.requests])
    None -> Entry(..entry, resync: True)
  }
}

pub fn take(pacer: Pacer, session: SessionId) -> #(Pacer, Option(Entry)) {
  case pacer {
    Inline -> #(pacer, None)
    Pacer(entries:, ..) ->
      case dict.get(entries, session) {
        Ok(found) -> #(forget(pacer, session), Some(found))
        Error(Nil) -> #(pacer, None)
      }
  }
}

fn forget(pacer: Pacer, session: SessionId) -> Pacer {
  case pacer {
    Inline -> pacer
    Pacer(entries:, size:, ..) ->
      Pacer(..pacer, entries: dict.delete(entries, session), size: size - 1)
  }
}

pub fn pop(pacer: Pacer, count: Int) -> #(Pacer, List(Entry)) {
  pop_loop(pacer, count, [])
}

fn pop_loop(
  pacer: Pacer,
  count: Int,
  acc: List(Entry),
) -> #(Pacer, List(Entry)) {
  case pacer, count {
    Inline, _ -> #(pacer, list.reverse(acc))
    _, 0 -> #(pacer, list.reverse(acc))
    Pacer(front: [], back: [], ..), _ -> #(pacer, list.reverse(acc))
    Pacer(front: [], back:, ..), _ ->
      pop_loop(Pacer(..pacer, front: list.reverse(back), back: []), count, acc)
    Pacer(front: [session, ..front], entries:, ..), _ ->
      case dict.get(entries, session) {
        Ok(found) ->
          pop_loop(forget(Pacer(..pacer, front:), session), count - 1, [
            found,
            ..acc
          ])
        Error(Nil) -> pop_loop(Pacer(..pacer, front:), count, acc)
      }
  }
}

pub fn schedule(pacer: Pacer) -> #(Pacer, Bool) {
  case pacer {
    Pacer(scheduled: False, size:, ..) if size > 0 -> #(
      Pacer(..pacer, scheduled: True),
      True,
    )
    _ -> #(pacer, False)
  }
}

pub fn ticked(pacer: Pacer) -> Pacer {
  case pacer {
    Inline -> pacer
    Pacer(..) -> Pacer(..pacer, scheduled: False)
  }
}
