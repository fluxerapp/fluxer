// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/cluster/relay
import fluxer_gateway/config/durations
import fluxer_gateway/core/dispatch_facts
import fluxer_gateway/core/id.{type GuildId}
import fluxer_gateway/core/raw_json
import fluxer_gateway/core/session.{type SessionInbox}
import fluxer_gateway/guild/metrics as guild_metrics
import fluxer_gateway/member_list/effects
import gleam/bit_array
import gleam/erlang/atom.{type Atom}
import gleam/erlang/process.{type Monitor, type Pid, type Subject}
import gleam/list
import gleam/option.{Some}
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

@external(erlang, "atomics", "sub_get")
fn depth_sub_get(depth: Depth, index: Int, value: Int) -> Int

type ProcessFlag {
  MessageQueueData
  FullsweepAfter
}

type QueueMode {
  OffHeap
}

@external(erlang, "erlang", "process_flag")
fn queue_flag(flag: ProcessFlag, mode: QueueMode) -> QueueMode

@external(erlang, "erlang", "process_flag")
fn sweep_flag(flag: ProcessFlag, value: Int) -> Int

@external(erlang, "erlang", "garbage_collect")
fn collect() -> Bool

const idle_collect_inboxes = 512

type Inbox =
  Subject(SessionInbox)

type Message {
  Batch(groups: List(List(Inbox)), message: SessionInbox)
  Lists(guild: GuildId, items: List(effects.Dispatch))
  Sync(reply: Subject(Nil))
  OwnerDown
}

pub fn start(owner: Pid) -> Result(Broadcaster, Nil) {
  let depth = depth_new(1, [#(atom.create("signed"), True)])
  actor.new_with_initialiser(init_timeout_ms(), fn(subject) {
    let _ = queue_flag(MessageQueueData, OffHeap)
    let _ = sweep_flag(FullsweepAfter, 20)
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
      Batch(groups:, message:) -> {
        relay.send_groups(groups, [message])
        settle(depth, fn() { sized(groups, 0) })
        actor.continue(state)
      }
      Lists(guild:, items:) -> {
        let sent = deliver_lists(guild, items)
        settle(depth, fn() { sent })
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

fn settle(depth: Depth, sent: fn() -> Int) -> Nil {
  case depth_sub_get(depth, 1, 1) {
    0 ->
      case sent() >= idle_collect_inboxes {
        True -> {
          let _ = collect()
          Nil
        }
        False -> Nil
      }
    _ -> Nil
  }
}

pub fn deliver_lists(guild: GuildId, items: List(effects.Dispatch)) -> Int {
  let pack =
    get_int_env(
      atom.create("fluxer_gateway"),
      atom.create("guild_member_list_pack_bytes"),
      0,
    )
  list.fold(items, 0, fn(sent, item) {
    case effects.to(item) {
      [] -> sent
      to -> {
        let count = list.length(to)
        guild_metrics.delivered(item.event, count)
        relay.send(to, list_message(guild, item, pack))
        sent + count
      }
    }
  })
}

@external(erlang, "application", "get_env")
fn get_int_env(app: Atom, key: Atom, default: Int) -> Int

fn list_message(
  guild: GuildId,
  item: effects.Dispatch,
  pack: Int,
) -> SessionInbox {
  let channel = case item.event == effects.event_name {
    True -> list_channel(raw_json.to_bits(item.payload))
    False -> Error(Nil)
  }
  case channel {
    Ok(channel) ->
      session.GuildDispatch(
        guild:,
        event: item.event,
        payload: raw_json.pack(item.payload, pack),
        facts: dispatch_facts.DispatchFacts(
          guild_id: Some(id.guild_id_to_int(guild)),
          id: Some(channel),
          thread: dispatch_facts.Unmarked,
          detail: dispatch_facts.Plain,
        ),
      )
    Error(Nil) -> session.guild_dispatch(guild, item.event, item.payload)
  }
}

fn list_channel(payload: BitArray) -> Result(Int, Nil) {
  case payload {
    <<"{\"channel_id\":\"", rest:bits>> -> quoted_id(rest, 0)
    _ -> Error(Nil)
  }
}

fn quoted_id(rest: BitArray, size: Int) -> Result(Int, Nil) {
  case bit_array.slice(rest, size, 1) {
    Ok(<<"\"">>) -> bit_array.slice(rest, 0, size) |> result.try(id.parse_bits)
    Ok(<<digit>>) if digit >= 48 && digit <= 57 && size < 20 ->
      quoted_id(rest, size + 1)
    _ -> Error(Nil)
  }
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

fn sized(groups: List(List(Inbox)), sum: Int) -> Int {
  case groups {
    [] -> sum
    [group, ..rest] -> sized(rest, sum + list.length(group))
  }
}

pub fn cast(
  broadcaster: Broadcaster,
  groups: List(List(Inbox)),
  message: SessionInbox,
) -> Bool {
  offer(broadcaster, Batch(groups:, message:))
}

pub fn force(
  broadcaster: Broadcaster,
  groups: List(List(Inbox)),
  message: SessionInbox,
) -> Nil {
  push(broadcaster, Batch(groups:, message:))
}

pub fn cast_lists(
  broadcaster: Broadcaster,
  guild: GuildId,
  items: List(effects.Dispatch),
) -> Bool {
  offer(broadcaster, Lists(guild:, items:))
}

pub fn force_lists(
  broadcaster: Broadcaster,
  guild: GuildId,
  items: List(effects.Dispatch),
) -> Nil {
  push(broadcaster, Lists(guild:, items:))
}

fn offer(broadcaster: Broadcaster, message: Message) -> Bool {
  case depth_add(broadcaster.depth, 1, 1) <= max_mailbox {
    True -> {
      process.send(broadcaster.inbox, message)
      True
    }
    False -> {
      let _ = depth_sub(broadcaster.depth, 1, 1)
      False
    }
  }
}

fn push(broadcaster: Broadcaster, message: Message) -> Nil {
  let _ = depth_add(broadcaster.depth, 1, 1)
  process.send(broadcaster.inbox, message)
}
