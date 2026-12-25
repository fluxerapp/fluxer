// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import fluxer_gateway/core/clock
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/session.{type SessionRef, Dispatch}
import fluxer_gateway/presence/client as presence
import fluxer_gateway/session/control
import fluxer_gateway/util/liveness
import fluxer_gateway/util/spawn
import gleam/dynamic.{type Dynamic}
import gleam/erlang/process.{type Monitor, type Pid, type Subject}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

const lane_key = "fluxer_gateway_voice_dispatch_lane"

pub opaque type Lane {
  Lane(inbox: Subject(Job))
}

pub opaque type Job {
  Deliver(users: List(UserId), event: String, payload: RawJson)
  Introduce(
    session: SessionRef,
    channel: ChannelId,
    call: Pid,
    payload: RawJson,
  )
  Flush(reply: Subject(Nil))
}

type Event {
  Queued(Job)
  OwnerDown
  Stray
}

type Probe {
  Local(alive: Bool)
  Remote(pending: Result(#(Subject(Nil), Monitor), Nil))
}

type Drain {
  Drained
  Busy
  Gone
}

type GateKey {
  FluxerGatewayVoiceDispatchGate
}

type Stored

@external(erlang, "persistent_term", "put")
fn put_gate(
  key: GateKey,
  gate: Option(fn(Pid, UserId, String) -> Nil),
) -> Stored

@external(erlang, "persistent_term", "get")
fn get_gate(
  key: GateKey,
  default: Option(fn(Pid, UserId, String) -> Nil),
) -> Option(fn(Pid, UserId, String) -> Nil)

@external(erlang, "erlang", "put")
fn pd_put(key: String, value: Subject(Job)) -> Dynamic

@external(erlang, "erlang", "get")
fn pd_get(key: String) -> Dynamic

@external(erlang, "erlang", "is_tuple")
fn is_tuple(value: Dynamic) -> Bool

@external(erlang, "gleam_stdlib", "identity")
fn to_lane(value: Dynamic) -> Subject(Job)

pub fn gate(hook: Option(fn(Pid, UserId, String) -> Nil)) -> Nil {
  put_gate(FluxerGatewayVoiceDispatchGate, hook)
  Nil
}

pub fn to_users(users: List(UserId), event: String, payload: RawJson) -> Nil {
  case users {
    [] -> Nil
    _ -> process.send(lane(), Deliver(users:, event:, payload:))
  }
}

pub fn introduce(
  session: SessionRef,
  channel: ChannelId,
  call: Pid,
  payload: RawJson,
) -> Nil {
  process.send(lane(), Introduce(session:, channel:, call:, payload:))
}

pub fn after_queued(action: fn() -> Nil) -> Nil {
  case live_lane() {
    Ok(lane) -> {
      let _ = behind([Lane(lane)], action)
      Nil
    }
    Error(Nil) -> action()
  }
}

pub fn running() -> Bool {
  result.is_ok(live_lane())
}

pub fn own() -> Lane {
  Lane(lane())
}

pub fn live(lanes: List(Lane)) -> List(Lane) {
  let deadline = clock.monotonic_ms() + probe_timeout_ms()
  lanes
  |> list.map(fn(lane) { #(lane, probe(lane)) })
  |> list.filter(fn(found) {
    case found.1 {
      Local(alive) -> alive
      Remote(pending) ->
        await(pending, int.max(deadline - clock.monotonic_ms(), 0)) != Gone
    }
  })
  |> list.map(fn(found) { found.0 })
}

fn probe(lane: Lane) -> Probe {
  case process.subject_owner(lane.inbox) {
    Error(Nil) -> Local(False)
    Ok(pid) ->
      case liveness.is_local(pid) {
        True -> Local(process.is_alive(pid))
        False -> Remote(flush(lane))
      }
  }
}

fn probe_timeout_ms() -> Int {
  durations.util().liveness_remote_timeout_ms
}

pub fn deliver_after(
  lanes: List(Lane),
  timeout: Int,
  users: List(UserId),
  events: List(#(String, RawJson)),
) -> List(Lane) {
  let deadline = clock.monotonic_ms() + timeout
  let checked =
    lanes
    |> list.map(fn(lane) { #(lane, flush(lane)) })
    |> list.map(fn(found) {
      #(found.0, await(found.1, int.max(deadline - clock.monotonic_ms(), 0)))
    })
  let kept =
    list.filter_map(checked, fn(found) {
      case found.1 {
        Gone -> Error(Nil)
        Drained | Busy -> Ok(found.0)
      }
    })
  let busy =
    list.filter_map(checked, fn(found) {
      case found.1 {
        Busy -> Ok(found.0)
        Drained | Gone -> Error(Nil)
      }
    })
  case busy, users, events {
    _, [], _ | _, _, [] -> kept
    [], _, _ -> {
      deliver_events(process.self(), users, events)
      kept
    }
    _, _, _ -> [
      behind(busy, fn() { deliver_events(process.self(), users, events) }),
      ..kept
    ]
  }
}

fn flush(lane: Lane) -> Result(#(Subject(Nil), Monitor), Nil) {
  use pid <- result.map(process.subject_owner(lane.inbox))
  let monitor = process.monitor(pid)
  let reply = process.new_subject()
  process.send(lane.inbox, Flush(reply))
  #(reply, monitor)
}

fn await(
  pending: Result(#(Subject(Nil), Monitor), Nil),
  timeout: Int,
) -> Drain {
  case pending {
    Error(Nil) -> Gone
    Ok(#(reply, monitor)) -> {
      let outcome =
        process.new_selector()
        |> process.select_map(reply, fn(_) { Drained })
        |> process.select_specific_monitor(monitor, fn(_) { Gone })
        |> process.selector_receive(timeout)
      process.demonitor_process(monitor)
      result.unwrap(outcome, Busy)
    }
  }
}

fn await_forever(pending: Result(#(Subject(Nil), Monitor), Nil)) -> Nil {
  case pending {
    Error(Nil) -> Nil
    Ok(#(reply, monitor)) -> {
      process.new_selector()
      |> process.select_map(reply, fn(_) { Nil })
      |> process.select_specific_monitor(monitor, fn(_) { Nil })
      |> process.selector_receive_forever
      process.demonitor_process(monitor)
    }
  }
}

fn behind(lanes: List(Lane), action: fn() -> Nil) -> Lane {
  let reply = process.new_subject()
  process.spawn_unlinked(fn() {
    let inbox = process.new_subject()
    let pending = list.map(lanes, flush)
    process.send(reply, inbox)
    list.each(pending, await_forever)
    action()
    process.new_selector()
    |> process.select_map(inbox, Queued)
    |> process.select_other(fn(_) { Stray })
    |> finish(process.self(), _)
  })
  Lane(process.receive_forever(reply))
}

fn deliver_events(
  owner: Pid,
  users: List(UserId),
  events: List(#(String, RawJson)),
) -> Nil {
  list.each(events, fn(found) { deliver_for(owner, users, found.0, found.1) })
}

fn deliver_for(
  owner: Pid,
  users: List(UserId),
  event: String,
  payload: RawJson,
) -> Nil {
  let hook = get_gate(FluxerGatewayVoiceDispatchGate, None)
  users
  |> list.map(fn(user) {
    let found = process.new_subject()
    let #(_, monitor) =
      spawn.monitored(fn() {
        case hook {
          Some(hook) -> hook(owner, user, event)
          None -> Nil
        }
        process.send(found, presence.user_inboxes(user))
      })
    #(found, monitor)
  })
  |> list.each(fn(pending) {
    let #(found, monitor) = pending
    let inboxes =
      process.new_selector()
      |> process.select_map(found, result.unwrap(_, []))
      |> process.select_specific_monitor(monitor, fn(_) { [] })
      |> process.selector_receive_forever
    process.demonitor_process(monitor)
    presence.dispatch_to_inboxes(inboxes, event, payload)
  })
}

fn lane() -> Subject(Job) {
  case live_lane() {
    Ok(lane) -> lane
    Error(Nil) -> {
      let lane = start(process.self())
      let _ = pd_put(lane_key, lane)
      lane
    }
  }
}

fn live_lane() -> Result(Subject(Job), Nil) {
  let found = pd_get(lane_key)
  case is_tuple(found) {
    False -> Error(Nil)
    True -> {
      let lane = to_lane(found)
      case process.subject_owner(lane) {
        Ok(pid) ->
          case process.is_alive(pid) {
            True -> Ok(lane)
            False -> Error(Nil)
          }
        Error(Nil) -> Error(Nil)
      }
    }
  }
}

fn start(owner: Pid) -> Subject(Job) {
  let reply = process.new_subject()
  process.spawn_unlinked(fn() {
    let inbox = process.new_subject()
    process.send(reply, inbox)
    process.new_selector()
    |> process.select_map(inbox, Queued)
    |> process.select_specific_monitor(process.monitor(owner), fn(_) {
      OwnerDown
    })
    |> process.select_other(fn(_) { Stray })
    |> run(owner, _)
  })
  process.receive_forever(reply)
}

fn run(owner: Pid, events: process.Selector(Event)) -> Nil {
  case process.selector_receive_forever(events) {
    OwnerDown -> finish(owner, events)
    Stray -> run(owner, events)
    Queued(job) -> {
      perform(owner, job)
      run(owner, events)
    }
  }
}

fn finish(owner: Pid, events: process.Selector(Event)) -> Nil {
  case process.selector_receive(events, 0) {
    Error(Nil) -> Nil
    Ok(Queued(job)) -> {
      perform(owner, job)
      finish(owner, events)
    }
    Ok(OwnerDown) | Ok(Stray) -> finish(owner, events)
  }
}

fn perform(owner: Pid, job: Job) -> Nil {
  case job {
    Deliver(users:, event:, payload:) ->
      deliver_for(owner, users, event, payload)
    Introduce(session:, channel:, call:, payload:) -> {
      process.send(session.inbox, Dispatch("CALL_CREATE", payload))
      control.call_monitor(session, channel, call)
    }
    Flush(reply) -> process.send(reply, Nil)
  }
}
