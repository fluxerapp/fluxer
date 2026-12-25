// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/util/table
import gleam/erlang/atom.{type Atom}
import gleam/erlang/process.{type Pid}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set

pub type Work {
  Work(calls: Int, running_jobs: Int)
}

type Kind {
  Job
  Call
}

type Ref

pub opaque type Busy {
  Busy(ref: Ref)
}

const name = "fluxer_gateway_voice_api_work"

const prune_every = 1024

@external(erlang, "erlang", "make_ref")
fn make_ref() -> Ref

@external(erlang, "ets", "insert")
fn ets_insert(table: Atom, row: #(Ref, Kind, Option(Pid))) -> Bool

@external(erlang, "ets", "update_element")
fn ets_update_element(
  table: Atom,
  key: Ref,
  change: #(Int, Option(Pid)),
) -> Bool

@external(erlang, "ets", "delete")
fn ets_delete(table: Atom, key: Ref) -> Bool

@external(erlang, "ets", "tab2list")
fn ets_tab2list(table: Atom) -> List(#(Ref, Kind, Option(Pid)))

@external(erlang, "ets", "info")
fn ets_info(table: Atom, item: Atom) -> Int

fn ready() -> Bool {
  table.ensure_public(table.named(name))
}

fn begin(kind: Kind, owner: Option(Pid)) -> Ref {
  let ref = make_ref()
  case ready() {
    True -> {
      let table = atom.create(name)
      let size = ets_info(table, atom.create("size"))
      case size > 0 && size % prune_every == 0 {
        True -> {
          let _ = live_rows(table)
          Nil
        }
        False -> Nil
      }
      let _ = ets_insert(table, #(ref, kind, owner))
      Nil
    }
    False -> Nil
  }
  ref
}

fn live_rows(table: Atom) -> List(#(Ref, Kind, Option(Pid))) {
  ets_tab2list(table)
  |> list.filter(fn(row) {
    case row.2 {
      Some(pid) ->
        case process.is_alive(pid) {
          True -> True
          False -> {
            let _ = ets_delete(table, row.0)
            False
          }
        }
      None -> True
    }
  })
}

fn finish(ref: Ref) -> Nil {
  case ready() {
    True -> {
      let _ = ets_delete(atom.create(name), ref)
      Nil
    }
    False -> Nil
  }
}

pub fn spawn(run: fn() -> a) -> Nil {
  let ref = begin(Job, None)
  let pid =
    process.spawn_unlinked(fn() {
      let _ = run()
      finish(ref)
    })
  case ready() {
    True -> {
      let _ = ets_update_element(atom.create(name), ref, #(3, Some(pid)))
      Nil
    }
    False -> Nil
  }
}

pub fn busy(owner: Pid) -> Busy {
  Busy(begin(Job, Some(owner)))
}

pub fn idle(busy: Busy) -> Nil {
  finish(busy.ref)
}

pub fn call(run: fn() -> a) -> a {
  let ref = begin(Call, Some(process.self()))
  let result = run()
  finish(ref)
  result
}

pub fn in_flight() -> Work {
  case ready() {
    False -> Work(calls: 0, running_jobs: 0)
    True -> {
      let rows = live_rows(atom.create(name))
      let calls = list.filter(rows, fn(row) { row.1 == Call })
      let calling =
        list.filter_map(calls, fn(row) { option.to_result(row.2, Nil) })
        |> set.from_list
      let running_jobs =
        list.count(rows, fn(row) {
          row.1 == Job
          && case row.2 {
            Some(pid) -> !set.contains(calling, pid)
            None -> True
          }
        })
      Work(calls: list.length(calls), running_jobs:)
    }
  }
}
