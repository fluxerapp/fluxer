// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import fluxer_gateway/config/env
import fluxer_gateway/config/settings.{type Settings}
import fluxer_gateway/core/clock
import fluxer_gateway/nats/pool.{type NatsMessage, type SubscriptionId}
import fluxer_gateway/util/decode as edge_decode
import fluxer_gateway/util/table
import gleam/dynamic/decode
import gleam/erlang/process.{type Pid, type Subject}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/otp/actor
import gleam/otp/supervision.{type ChildSpecification}
import gleam/result

pub const nats_subject = "voice.servers.down"

pub const up_subject = "voice.servers.up"

const subscribed_subjects = "voice.servers.*"

pub const down_ttl_ms = 15_000

pub opaque type Message {
  SubscribeNats
  NatsReceived(NatsMessage)
  PoolDown(process.Down)
}

type State {
  State(
    timers: Subject(Message),
    nats: Subject(NatsMessage),
    subscription: Option(SubscriptionId),
    pool: Option(Pid),
  )
}

fn down_table() -> table.Table {
  table.named("fluxer_gateway_voice_servers_down")
}

fn name() -> process.Name(Message) {
  env.process_name("fluxer_gateway@voice@server_health")
}

pub fn supervised(_settings: Settings) -> ChildSpecification(Nil) {
  supervision.worker(start)
}

fn start() -> Result(actor.Started(Nil), actor.StartError) {
  actor.new_with_initialiser(
    durations.config().rollout_init_timeout_ms,
    initialise,
  )
  |> actor.named(name())
  |> actor.on_message(handle)
  |> actor.start
}

pub fn is_down(server: String) -> Bool {
  is_down_at(server, clock.monotonic_ms())
}

pub fn is_down_at(server: String, now: Int) -> Bool {
  case table.lookup(down_table(), server) {
    [#(_, until), ..] -> now < until
    [] -> False
  }
}

pub fn mark_down(servers: List(String), now: Int) -> Nil {
  let _ = table.ensure_public(down_table())
  servers
  |> list.filter(fn(server) { server != "" })
  |> list.each(fn(server) {
    table.insert(down_table(), #(server, now + down_ttl_ms))
  })
}

pub fn mark_up(servers: List(String)) -> Nil {
  let _ = table.ensure_public(down_table())
  list.each(servers, fn(server) { table.delete(down_table(), server) })
}

pub fn apply_payload(payload: BitArray, now: Int) -> Result(Nil, Nil) {
  use servers <- result.map(server_ids(payload))
  mark_down(servers, now)
}

pub fn apply_up_payload(payload: BitArray) -> Result(Nil, Nil) {
  use servers <- result.map(server_ids(payload))
  mark_up(servers)
}

fn server_ids(payload: BitArray) -> Result(List(String), Nil) {
  use json <- result.try(edge_decode.decode_json(payload))
  decode.run(
    json,
    decode.at(["config", "server_ids"], decode.list(decode.string)),
  )
  |> result.replace_error(Nil)
}

fn initialise(
  self: Subject(Message),
) -> Result(actor.Initialised(State, Message, Nil), String) {
  let _ = table.ensure_public(down_table())
  let nats = process.new_subject()
  let timers = process.new_subject()
  process.send(timers, SubscribeNats)
  let selector =
    process.new_selector()
    |> process.select(self)
    |> process.select(timers)
    |> process.select_map(nats, NatsReceived)
    |> process.select_monitors(PoolDown)
  State(timers:, nats:, subscription: None, pool: None)
  |> actor.initialised
  |> actor.selecting(selector)
  |> Ok
}

fn handle(state: State, message: Message) -> actor.Next(State, Message) {
  case message {
    SubscribeNats -> actor.continue(subscribe_nats(state))
    NatsReceived(received) if received.subject == nats_subject -> {
      let _ = apply_payload(received.payload, clock.monotonic_ms())
      actor.continue(state)
    }
    NatsReceived(received) if received.subject == up_subject -> {
      let _ = apply_up_payload(received.payload)
      actor.continue(state)
    }
    NatsReceived(_) -> actor.continue(state)
    PoolDown(process.ProcessDown(pid:, ..)) ->
      case state.pool == Some(pid) {
        True -> {
          retry_subscribe(state)
          actor.continue(State(..state, subscription: None, pool: None))
        }
        False -> actor.continue(state)
      }
    PoolDown(process.PortDown(..)) -> actor.continue(state)
  }
}

fn subscribe_nats(state: State) -> State {
  case state.subscription {
    Some(_) -> state
    None ->
      case pool.subscribe(subscribed_subjects, None, state.nats) {
        Ok(subscription) -> {
          let owner = pool.subscription_pool(subscription)
          let _ = process.monitor(owner)
          State(..state, subscription: Some(subscription), pool: Some(owner))
        }
        Error(_) -> {
          retry_subscribe(state)
          state
        }
      }
  }
}

fn retry_subscribe(state: State) -> Nil {
  process.send_after(
    state.timers,
    durations.config().rollout_nats_subscribe_retry_ms,
    SubscribeNats,
  )
  Nil
}
