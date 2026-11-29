// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/cluster/relay
import fluxer_gateway/config/durations
import fluxer_gateway/core/session.{type SessionInbox, type SessionRef}
import gleam/erlang/atom.{type Atom}
import gleam/erlang/process.{type Monitor, type Pid, type Subject}
import gleam/otp/actor
import gleam/result

fn init_timeout_ms() -> Int {
  durations.guild().broadcast_init_timeout_ms
}

const max_mailbox = 500

pub opaque type Broadcaster {
  Broadcaster(pid: Pid, inbox: Subject(Message), depth: Depth, monitor: Monitor)
}

type Depth

@external(erlang, "atomics", "new")
fn depth_new(size: Int, options: List(#(Atom, Bool))) -> Depth

@external(erlang, "atomics", "add_get")
fn depth_add(depth: Depth, index: Int, value: Int) -> Int

@external(erlang, "atomics", "sub")
fn depth_sub(depth: Depth, index: Int, value: Int) -> Atom

type Message {
  Batch(sessions: List(SessionRef), message: SessionInbox)
  Sync(reply: Subject(Nil))
  OwnerDown
}

pub fn start(owner: Pid) -> Result(Broadcaster, Nil) {
  let depth = depth_new(1, [#(atom.create("signed"), True)])
  actor.new_with_initialiser(init_timeout_ms(), fn(subject) {
    let selector =
      process.new_selector()
      |> process.select(subject)
      |> process.select_specific_monitor(process.monitor(owner), fn(_) {
        OwnerDown
      })
    actor.initialised(Nil)
    |> actor.selecting(selector)
    |> actor.returning(subject)
    |> Ok
  })
  |> actor.on_message(fn(state, message) {
    case message {
      Batch(sessions:, message:) -> {
        relay.send(sessions, message)
        let _ = depth_sub(depth, 1, 1)
        actor.continue(state)
      }
      Sync(reply) -> {
        process.send(reply, Nil)
        actor.continue(state)
      }
      OwnerDown -> actor.stop()
    }
  })
  |> actor.start
  |> result.map(fn(started) {
    Broadcaster(
      pid: started.pid,
      inbox: started.data,
      depth:,
      monitor: process.monitor(started.pid),
    )
  })
  |> result.replace_error(Nil)
}

pub fn flush(broadcaster: Broadcaster) -> Nil {
  let reply = process.new_subject()
  let monitor = process.monitor(broadcaster.pid)
  process.send(broadcaster.inbox, Sync(reply))
  let _ =
    process.new_selector()
    |> process.select(reply)
    |> process.select_specific_monitor(monitor, fn(_) { Nil })
    |> process.selector_receive(flush_timeout_ms)
  process.demonitor_process(monitor)
  relay.settle(flush_timeout_ms)
}

const flush_timeout_ms = 1000

pub fn is_down(broadcaster: Broadcaster, monitor: Monitor) -> Bool {
  broadcaster.monitor == monitor
}

pub fn cast(
  broadcaster: Broadcaster,
  sessions: List(SessionRef),
  message: SessionInbox,
) -> Bool {
  case depth_add(broadcaster.depth, 1, 1) <= max_mailbox {
    True -> {
      process.send(broadcaster.inbox, Batch(sessions:, message:))
      True
    }
    False -> {
      let _ = depth_sub(broadcaster.depth, 1, 1)
      False
    }
  }
}

pub fn force(
  broadcaster: Broadcaster,
  sessions: List(SessionRef),
  message: SessionInbox,
) -> Nil {
  let _ = depth_add(broadcaster.depth, 1, 1)
  process.send(broadcaster.inbox, Batch(sessions:, message:))
}
