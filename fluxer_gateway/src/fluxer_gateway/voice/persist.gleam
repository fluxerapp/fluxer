// SPDX-License-Identifier: AGPL-3.0-or-later

import bouncer_proto/epoch
import fluxer_gateway/api/client as api
import fluxer_gateway/core/clock
import fluxer_gateway/core/id.{type GuildId}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/guild/manager/ownership
import fluxer_gateway/telemetry/metrics
import fluxer_gateway/voice/api_work
import fluxer_gateway/voice/token
import gleam/dict.{type Dict}
import gleam/dynamic.{type Dynamic}
import gleam/erlang/process.{type Pid, type Selector, type Subject}
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import logging

const lane_key = "fluxer_gateway_voice_persist_lane"

const retry_delays_ms = [250, 1000, 4000, 10_000]

const drain_limit_ms = 300_000

const dropped = "fluxer_gateway_voice_state_persist_dropped_total"

pub opaque type Message {
  Persist(write: Write)
}

type Event {
  Arrived(Message)
  OwnerDown
}

type Write {
  Write(
    connection: ConnectionId,
    kind: String,
    fields: List(#(String, Json)),
    epoch: Result(Int, Nil),
    busy: api_work.Busy,
  )
}

type Queued {
  Queued(write: Write, epoch: Int, seq: Int)
}

type Lane {
  Lane(
    events: Selector(Event),
    front: List(Queued),
    back: List(Queued),
    newest: Dict(ConnectionId, Int),
    epoch: Int,
    last_seq: Int,
    drain_until: Option(Int),
  )
}

@external(erlang, "erlang", "put")
fn pd_put(key: #(String, Int), value: #(Subject(Message), Pid)) -> Dynamic

@external(erlang, "erlang", "get")
fn pd_get(key: #(String, Int)) -> Dynamic

@external(erlang, "erlang", "is_tuple")
fn is_tuple(value: Dynamic) -> Bool

@external(erlang, "gleam_stdlib", "identity")
fn to_lane(value: Dynamic) -> #(Subject(Message), Pid)

pub fn write(
  guild: GuildId,
  connection: ConnectionId,
  kind: String,
  fields: List(#(String, Json)),
) -> Nil {
  let #(lane, pid) = lane_of(guild)
  let busy = api_work.busy(pid)
  let epoch = ownership.served_epoch(guild) |> result.map(epoch.to_int)
  process.send(lane, Persist(Write(connection:, kind:, fields:, epoch:, busy:)))
}

fn lane_of(guild: GuildId) -> #(Subject(Message), Pid) {
  let key = #(lane_key, id.guild_id_to_int(guild))
  let found = pd_get(key)
  let live = case is_tuple(found) {
    True -> Ok(to_lane(found))
    False -> Error(Nil)
  }
  case live {
    Ok(#(_, pid) as lane) ->
      case process.is_alive(pid) {
        True -> lane
        False -> started(key)
      }
    Error(Nil) -> started(key)
  }
}

fn started(key: #(String, Int)) -> #(Subject(Message), Pid) {
  let lane = start(process.self())
  let _ = pd_put(key, lane)
  lane
}

fn start(owner: Pid) -> #(Subject(Message), Pid) {
  let reply = process.new_subject()
  let pid =
    process.spawn_unlinked(fn() {
      let inbox = process.new_subject()
      process.send(reply, inbox)
      let events =
        process.new_selector()
        |> process.select_map(inbox, Arrived)
        |> process.select_specific_monitor(process.monitor(owner), fn(_) {
          OwnerDown
        })
      run(Lane(
        events:,
        front: [],
        back: [],
        newest: dict.new(),
        epoch: 0,
        last_seq: 0,
        drain_until: None,
      ))
    })
  #(process.receive_forever(reply), pid)
}

fn run(lane: Lane) -> Nil {
  let lane = absorb_ready(lane)
  case pop(lane), lane.drain_until {
    Error(Nil), Some(_) -> Nil
    Error(Nil), None ->
      run(absorb(lane, process.selector_receive_forever(lane.events)))
    Ok(#(next, lane)), _ -> {
      let lane = case newest(lane, next), drain_over(lane) {
        False, _ -> lane
        True, True -> give_up(lane, next.write, "drain_limit")
        True, False -> deliver(lane, next, retry_delays_ms)
      }
      api_work.idle(next.write.busy)
      run(settled(lane, next))
    }
  }
}

fn pop(lane: Lane) -> Result(#(Queued, Lane), Nil) {
  case lane.front, lane.back {
    [next, ..rest], _ -> Ok(#(next, Lane(..lane, front: rest)))
    [], [] -> Error(Nil)
    [], back -> pop(Lane(..lane, front: list.reverse(back), back: []))
  }
}

fn newest(lane: Lane, queued: Queued) -> Bool {
  dict.get(lane.newest, queued.write.connection) == Ok(queued.seq)
}

fn settled(lane: Lane, queued: Queued) -> Lane {
  case newest(lane, queued) {
    True ->
      Lane(..lane, newest: dict.delete(lane.newest, queued.write.connection))
    False -> lane
  }
}

fn drain_over(lane: Lane) -> Bool {
  case lane.drain_until {
    Some(until) -> clock.monotonic_ms() >= until
    None -> False
  }
}

fn absorb(lane: Lane, event: Event) -> Lane {
  case event {
    OwnerDown ->
      Lane(..lane, drain_until: Some(clock.monotonic_ms() + drain_limit_ms))
    Arrived(Persist(write)) -> {
      let epoch = int.max(lane.epoch, result.unwrap(write.epoch, lane.epoch))
      let seq = int.max(lane.last_seq + 1, clock.system_us())
      Lane(
        ..lane,
        back: [Queued(write:, epoch:, seq:), ..lane.back],
        newest: dict.insert(lane.newest, write.connection, seq),
        epoch:,
        last_seq: seq,
      )
    }
  }
}

fn absorb_ready(lane: Lane) -> Lane {
  case process.selector_receive(lane.events, 0) {
    Ok(event) -> absorb_ready(absorb(lane, event))
    Error(Nil) -> lane
  }
}

fn absorb_until(lane: Lane, deadline: Int) -> Lane {
  let remaining = deadline - clock.monotonic_ms()
  case remaining > 0 {
    False -> lane
    True ->
      process.selector_receive(lane.events, remaining)
      |> result.map(fn(event) { absorb_until(absorb(lane, event), deadline) })
      |> result.unwrap(lane)
  }
}

fn deliver(lane: Lane, queued: Queued, delays: List(Int)) -> Lane {
  let write = queued.write
  let fields = [
    #("epoch", json.int(queued.epoch)),
    #("seq", json.int(queued.seq)),
    ..write.fields
  ]
  case token.api_send(write.kind, fields), delays {
    Ok(Nil), _ -> lane
    Error(reason), [delay, ..others] ->
      case api.is_retryable(reason) {
        True -> {
          let lane = absorb_until(lane, clock.monotonic_ms() + delay)
          case newest(lane, queued), drain_over(lane) {
            False, _ -> lane
            True, True -> give_up(lane, write, "drain_limit")
            True, False -> deliver(lane, queued, others)
          }
        }
        False -> give_up(lane, write, api.describe(reason))
      }
    Error(reason), [] -> give_up(lane, write, api.describe(reason))
  }
}

fn give_up(lane: Lane, write: Write, reason: String) -> Lane {
  logging.log(
    logging.Error,
    "Voice state persist dropped: request_type="
      <> write.kind
      <> " connection_id="
      <> voice_key.connection_text(write.connection)
      <> " reason="
      <> reason,
  )
  metrics.counter(dropped, [#("request_type", write.kind)], 1)
  lane
}
