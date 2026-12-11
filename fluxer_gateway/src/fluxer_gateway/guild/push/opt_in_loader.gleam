// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/clock
import fluxer_gateway/guild/members.{type MembersTable}
import fluxer_gateway/guild/push/opt_ins
import fluxer_gateway/guild/push/state.{type GuildMessage}
import fluxer_gateway/push/fetch
import fluxer_gateway/push/metrics
import gleam/erlang/atom.{type Atom}
import gleam/erlang/process.{type Monitor, type Pid, type Subject}
import gleam/int
import gleam/list
import gleam/option.{None, Some}
import gleam/set.{type Set}

const chunk_size = 200

const fetch_deadline_ms = 10_000

const batch_wait_ms = 200

const first_retry_ms = 5000

const max_retry_ms = 60_000

pub type Request {
  Refetch(users: List(Int))
  Stop
}

type Event {
  Received(Request)
  OwnerDown
}

type Retry {
  Retry(due_ms: Int, delay_ms: Int, users: List(Int))
}

type Loader {
  Loader(
    owner: Monitor,
    guild: Int,
    members: MembersTable,
    inbox: Subject(GuildMessage),
    wanted: Set(Int),
    retries: List(Retry),
  )
}

@external(erlang, "erlang", "process_flag")
fn process_flag(flag: Atom, value: Atom) -> Atom

@external(erlang, "erlang", "unique_integer")
fn unique_integer(options: List(Atom)) -> Int

pub fn stamp() -> Int {
  unique_integer([atom.create("monotonic")])
}

pub fn subject(pid: Pid) -> Subject(Request) {
  process.unsafely_create_subject(
    pid,
    atom.to_dynamic(atom.create("fluxer_gateway_guild_push_opt_ins")),
  )
}

pub fn start(
  owner: Pid,
  guild: Int,
  members: MembersTable,
  inbox: Subject(GuildMessage),
) -> Pid {
  process.spawn_unlinked(fn() {
    let _ = process_flag(atom.create("priority"), atom.create("low"))
    let loader =
      Loader(
        owner: process.monitor(owner),
        guild:,
        members:,
        inbox:,
        wanted: set.new(),
        retries: [],
      )
    let first = member_ids(loader)
    case warm(loader, list.sized_chunk(first, chunk_size)) {
      Error(Nil) -> Nil
      Ok(loader) -> {
        let seen = set.from_list(first)
        let joined =
          member_ids(loader)
          |> list.filter(fn(user) { !set.contains(seen, user) })
        case warm(loader, list.sized_chunk(joined, chunk_size)) {
          Error(Nil) -> Nil
          Ok(loader) -> {
            metrics.guild("opt_ins_loaded")
            idle(loader)
          }
        }
      }
    }
  })
}

fn member_ids(loader: Loader) -> List(Int) {
  case members.is_alive(loader.members) {
    True -> members.sorted_user_ints(loader.members)
    False -> []
  }
}

fn selector(loader: Loader) -> process.Selector(Event) {
  process.new_selector()
  |> process.select_map(subject(process.self()), Received)
  |> process.select_specific_monitor(loader.owner, fn(_) { OwnerDown })
}

fn warm(loader: Loader, chunks: List(List(Int))) -> Result(Loader, Nil) {
  case drain(loader) {
    Error(Nil) -> Error(Nil)
    Ok(loader) ->
      case set.is_empty(loader.wanted), chunks {
        False, _ -> warm(fetch_wanted(loader), chunks)
        True, [] -> Ok(loader)
        True, [chunk, ..rest] ->
          warm(
            retry_later(
              loader,
              fetch_and_report(loader, chunk, False),
              first_retry_ms,
            ),
            rest,
          )
      }
  }
}

fn drain(loader: Loader) -> Result(Loader, Nil) {
  case process.selector_receive(selector(loader), 0) {
    Error(Nil) -> Ok(loader)
    Ok(OwnerDown) | Ok(Received(Stop)) -> Error(Nil)
    Ok(Received(Refetch(users))) -> drain(want(loader, users))
  }
}

fn want(loader: Loader, users: List(Int)) -> Loader {
  Loader(..loader, wanted: list.fold(users, loader.wanted, set.insert))
}

fn fetch_wanted(loader: Loader) -> Loader {
  let users = set.to_list(loader.wanted)
  let loader = Loader(..loader, wanted: set.new())
  list.sized_chunk(users, chunk_size)
  |> list.fold(loader, fn(acc, chunk) {
    retry_later(acc, fetch_and_report(acc, chunk, True), first_retry_ms)
  })
}

fn idle(loader: Loader) -> Nil {
  let now = clock.monotonic_ms()
  let #(due, waiting) =
    list.partition(loader.retries, fn(retry) { retry.due_ms <= now })
  let loader =
    list.fold(due, Loader(..loader, retries: waiting), fn(acc, retry) {
      retry_users(acc, retry)
    })
  let wait = case loader.retries {
    [] -> None
    retries ->
      Some(
        list.fold(retries, max_retry_ms, fn(acc, retry) {
          int.min(acc, int.max(0, retry.due_ms - now))
        }),
      )
  }
  let received = case wait {
    None -> Ok(process.selector_receive_forever(selector(loader)))
    Some(timeout) -> process.selector_receive(selector(loader), timeout)
  }
  case received {
    Error(Nil) -> idle(loader)
    Ok(OwnerDown) | Ok(Received(Stop)) -> Nil
    Ok(Received(Refetch(users))) -> {
      process.sleep(batch_wait_ms)
      case drain(want(loader, users)) {
        Error(Nil) -> Nil
        Ok(loader) -> idle(fetch_wanted(loader))
      }
    }
  }
}

fn retry_users(loader: Loader, retry: Retry) -> Loader {
  let delay = int.min(retry.delay_ms * 2, max_retry_ms)
  list.sized_chunk(retry.users, chunk_size)
  |> list.fold(loader, fn(acc, chunk) {
    retry_later(acc, fetch_and_report(acc, chunk, True), delay)
  })
}

fn retry_later(loader: Loader, users: List(Int), delay_ms: Int) -> Loader {
  case users {
    [] -> loader
    _ -> {
      metrics.count_labelled(
        "guild_push_counters_total",
        [#("key", "opt_ins_unresolved")],
        list.length(users),
      )
      Loader(..loader, retries: [
        Retry(due_ms: clock.monotonic_ms() + delay_ms, delay_ms:, users:),
        ..loader.retries
      ])
    }
  }
}

fn fetch_and_report(loader: Loader, users: List(Int), all: Bool) -> List(Int) {
  let stamp = stamp()
  let started_ms = clock.monotonic_ms()
  case
    fetch.load(
      guild: loader.guild,
      users:,
      deadline: clock.deadline_in(fetch_deadline_ms),
    )
  {
    Error(_) -> users
    Ok(rows) -> {
      let #(entries, missing) =
        list.fold(rows, #([], []), fn(acc, row) {
          let #(entries, missing) = acc
          case row.1 {
            Error(Nil) -> #(entries, [row.0, ..missing])
            Ok(found) -> {
              let opt_in = opt_ins.of_settings(found)
              case all || option.is_some(opt_in) {
                True -> #([#(row.0, opt_in), ..entries], missing)
                False -> acc
              }
            }
          }
        })
      case entries {
        [] -> Nil
        _ ->
          process.send(
            loader.inbox,
            state.OptInsFetched(stamp:, started_ms:, rows: entries),
          )
      }
      missing
    }
  }
}
