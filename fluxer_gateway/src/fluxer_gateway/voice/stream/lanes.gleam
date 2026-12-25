// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/util/spawn
import gleam/dict.{type Dict}
import gleam/erlang/process.{type Monitor, type Pid}
import gleam/list
import gleam/option.{type Option}

const max_queued = 16

pub opaque type Lanes(op) {
  Lanes(running: Dict(String, Lane(op)))
}

type Lane(op) {
  Lane(pid: Pid, monitor: Monitor, current: op, queued: List(op))
}

pub fn new() -> Lanes(op) {
  Lanes(dict.new())
}

pub fn submit(
  lanes: Lanes(op),
  key: String,
  op: op,
  repeatable: Bool,
  run: fn(op) -> Nil,
) -> Result(Lanes(op), Nil) {
  case dict.get(lanes.running, key) {
    Error(Nil) -> Ok(Lanes(dict.insert(lanes.running, key, start(op, run, []))))
    Ok(lane) ->
      case
        repeatable && list.last(lane.queued) == Ok(op),
        list.length(lane.queued) < max_queued
      {
        True, _ -> Ok(lanes)
        False, True ->
          Ok(
            Lanes(dict.insert(
              lanes.running,
              key,
              Lane(..lane, queued: list.append(lane.queued, [op])),
            )),
          )
        False, False -> Error(Nil)
      }
  }
}

pub fn finished(
  lanes: Lanes(op),
  monitor: Monitor,
  run: fn(op) -> Nil,
) -> Option(Lanes(op)) {
  ended(lanes, monitor)
  |> option.map(fn(found) {
    let #(key, lane) = found
    case lane.queued {
      [] -> Lanes(dict.delete(lanes.running, key))
      [next, ..rest] ->
        Lanes(dict.insert(lanes.running, key, start(next, run, rest)))
    }
  })
}

pub fn handed(
  lanes: Lanes(op),
  monitor: Monitor,
) -> Option(#(Lanes(op), List(op))) {
  ended(lanes, monitor)
  |> option.map(fn(found) {
    let #(key, lane) = found
    #(Lanes(dict.delete(lanes.running, key)), lane.queued)
  })
}

pub fn idle(lanes: Lanes(op)) -> Bool {
  dict.is_empty(lanes.running)
}

pub fn abandon(lanes: Lanes(op)) -> List(op) {
  dict.values(lanes.running)
  |> list.flat_map(fn(lane) {
    process.demonitor_process(lane.monitor)
    process.kill(lane.pid)
    [lane.current, ..lane.queued]
  })
}

fn ended(lanes: Lanes(op), monitor: Monitor) -> Option(#(String, Lane(op))) {
  dict.to_list(lanes.running)
  |> list.find(fn(entry) { { entry.1 }.monitor == monitor })
  |> option.from_result
}

fn start(op: op, run: fn(op) -> Nil, queued: List(op)) -> Lane(op) {
  let #(pid, monitor) = spawn.monitored(fn() { run(op) })
  Lane(pid:, monitor:, current: op, queued:)
}
