// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/api/client as api
import fluxer_gateway/config/durations
import fluxer_gateway/config/env
import fluxer_gateway/config/settings.{type Settings}
import fluxer_gateway/core/clock
import fluxer_gateway/nats/pool.{type NatsMessage, type SubscriptionId}
import fluxer_gateway/util/decode as edge_decode
import gleam/dynamic/decode.{type Decoder}
import gleam/erlang/process.{type Pid, type Subject}
import gleam/option.{type Option, None, Some}
import gleam/otp/actor
import gleam/otp/supervision.{type ChildSpecification}
import gleam/result
import gleam/string
import logging

pub type StageChannelsConfig {
  StageChannelsConfig(
    enabled: Bool,
    everyone: Bool,
    max_participants: Int,
    guild_audience_max: Int,
    max_speakers: Int,
    request_queue_max: Int,
    join_rate: Int,
    join_hold_ms: Int,
    shard_join_rate: Int,
    token_batch_ms: Int,
    token_batch_size: Int,
    persist_flush_ms: Int,
    counts_ms: Int,
    counts_large_ms: Int,
    audience_list_ms: Int,
    moderator_coalesce_ms: Int,
    auto_close_ms: Int,
    moderator_grace_ms: Int,
    watch_coalesce_ms: Int,
  )
}

pub opaque type Message {
  SubscribeNats
  Fetch(token: Int)
  NatsReceived(NatsMessage)
  PoolDown(process.Down)
}

type State {
  State(
    timers: Subject(Message),
    nats: Subject(NatsMessage),
    subscription: Option(SubscriptionId),
    pool: Option(Pid),
    fetch_token: Int,
  )
}

type Fetched {
  Fetched
  FetchFailed
}

type ConfigKey {
  FluxerGatewayStageChannelsConfig
}

type Stored

@external(erlang, "persistent_term", "put")
fn put_config(key: ConfigKey, value: StageChannelsConfig) -> Stored

@external(erlang, "persistent_term", "get")
fn get_config(
  key: ConfigKey,
  default: StageChannelsConfig,
) -> StageChannelsConfig

const nats_subject = "config.stage.channels"

const rpc_kind = "get_stage_channels_config"

const boot_fetch_ms = 3000

fn name() -> process.Name(Message) {
  env.process_name("fluxer_gateway@config@stage_channels")
}

pub fn supervised(_settings: Settings) -> ChildSpecification(Nil) {
  supervision.worker(start)
}

fn start() -> Result(actor.Started(Nil), actor.StartError) {
  actor.new_with_initialiser(
    boot_fetch_ms + durations.config().rollout_init_timeout_ms,
    initialise,
  )
  |> actor.named(name())
  |> actor.on_message(handle)
  |> actor.start
}

pub fn default_config() -> StageChannelsConfig {
  StageChannelsConfig(
    enabled: False,
    everyone: False,
    max_participants: 50_000,
    guild_audience_max: 100_000,
    max_speakers: 50,
    request_queue_max: 1000,
    join_rate: 1000,
    join_hold_ms: 3000,
    shard_join_rate: 250,
    token_batch_ms: 25,
    token_batch_size: 200,
    persist_flush_ms: 1000,
    counts_ms: 2000,
    counts_large_ms: 10_000,
    audience_list_ms: 1000,
    moderator_coalesce_ms: 500,
    auto_close_ms: 300_000,
    moderator_grace_ms: 60_000,
    watch_coalesce_ms: 1000,
  )
}

pub fn current() -> StageChannelsConfig {
  get_config(FluxerGatewayStageChannelsConfig, default_config())
}

pub fn decoder() -> Decoder(StageChannelsConfig) {
  let d = default_config()
  let int = fn(key, default, next) {
    decode.optional_field(key, default, decode.int, next)
  }
  use enabled <- decode.optional_field("enabled", d.enabled, decode.bool)
  use everyone <- decode.optional_field("everyone", d.everyone, decode.bool)
  use max_participants <- int("max_participants", d.max_participants)
  use guild_audience_max <- int("guild_audience_max", d.guild_audience_max)
  use max_speakers <- int("max_speakers", d.max_speakers)
  use request_queue_max <- int("request_queue_max", d.request_queue_max)
  use join_rate <- int("join_rate", d.join_rate)
  use join_hold_ms <- int("join_hold_ms", d.join_hold_ms)
  use shard_join_rate <- int("shard_join_rate", d.shard_join_rate)
  use token_batch_ms <- int("token_batch_ms", d.token_batch_ms)
  use token_batch_size <- int("token_batch_size", d.token_batch_size)
  use persist_flush_ms <- int("persist_flush_ms", d.persist_flush_ms)
  use counts_ms <- int("counts_ms", d.counts_ms)
  use counts_large_ms <- int("counts_large_ms", d.counts_large_ms)
  use audience_list_ms <- int("audience_list_ms", d.audience_list_ms)
  use moderator_coalesce_ms <- int(
    "moderator_coalesce_ms",
    d.moderator_coalesce_ms,
  )
  use auto_close_ms <- int("auto_close_ms", d.auto_close_ms)
  use moderator_grace_ms <- int("moderator_grace_ms", d.moderator_grace_ms)
  use watch_coalesce_ms <- int("watch_coalesce_ms", d.watch_coalesce_ms)
  decode.success(StageChannelsConfig(
    enabled:,
    everyone:,
    max_participants:,
    guild_audience_max:,
    max_speakers:,
    request_queue_max:,
    join_rate:,
    join_hold_ms:,
    shard_join_rate:,
    token_batch_ms:,
    token_batch_size:,
    persist_flush_ms:,
    counts_ms:,
    counts_large_ms:,
    audience_list_ms:,
    moderator_coalesce_ms:,
    auto_close_ms:,
    moderator_grace_ms:,
    watch_coalesce_ms:,
  ))
}

fn initialise(
  self: Subject(Message),
) -> Result(actor.Initialised(State, Message, Nil), String) {
  let nats = process.new_subject()
  let timers = process.new_subject()
  let state =
    State(timers:, nats:, subscription: None, pool: None, fetch_token: 0)
  process.send(timers, SubscribeNats)
  let state = case fetch(boot_fetch_ms) {
    Fetched -> schedule_fetch(state, reconcile_ms())
    FetchFailed -> schedule_fetch(state, retry_ms())
  }
  let selector =
    process.new_selector()
    |> process.select(self)
    |> process.select(timers)
    |> process.select_map(nats, NatsReceived)
    |> process.select_monitors(PoolDown)
  state
  |> actor.initialised
  |> actor.selecting(selector)
  |> Ok
}

fn handle(state: State, message: Message) -> actor.Next(State, Message) {
  case message {
    SubscribeNats -> actor.continue(subscribe_nats(state))
    Fetch(token) if token == state.fetch_token ->
      case fetch(durations.config().rollout_init_timeout_ms) {
        Fetched -> actor.continue(schedule_fetch(state, reconcile_ms()))
        FetchFailed -> actor.continue(schedule_fetch(state, retry_ms()))
      }
    Fetch(_) -> actor.continue(state)
    NatsReceived(received) if received.subject == nats_subject -> {
      apply_payload(received.payload)
      actor.continue(state)
    }
    NatsReceived(_) -> actor.continue(state)
    PoolDown(process.ProcessDown(pid:, ..)) ->
      actor.continue(pool_down(state, pid))
    PoolDown(process.PortDown(..)) -> actor.continue(state)
  }
}

fn subscribe_nats(state: State) -> State {
  case state.subscription {
    Some(_) -> state
    None -> subscribe(state)
  }
}

fn subscribe(state: State) -> State {
  case pool.subscribe(nats_subject, None, state.nats) {
    Ok(subscription) -> {
      let owner = pool.subscription_pool(subscription)
      let _ = process.monitor(owner)
      State(..state, subscription: Some(subscription), pool: Some(owner))
      |> schedule_fetch(durations.config().rollout_fetch_delay_ms)
    }
    Error(_) -> {
      process.send_after(state.timers, subscribe_retry_ms(), SubscribeNats)
      state
    }
  }
}

fn pool_down(state: State, pid: Pid) -> State {
  case state.pool == Some(pid) {
    True -> {
      process.send_after(state.timers, subscribe_retry_ms(), SubscribeNats)
      State(..state, subscription: None, pool: None)
    }
    False -> state
  }
}

fn schedule_fetch(state: State, delay_ms: Int) -> State {
  let token = state.fetch_token + 1
  process.send_after(state.timers, delay_ms, Fetch(token))
  State(..state, fetch_token: token)
}

fn fetch(timeout_ms: Int) -> Fetched {
  let reply =
    api.call(rpc_kind, [], clock.deadline_in(timeout_ms))
    |> result.map_error(string.inspect)
    |> result.try(fn(data) {
      decode.run(data, decode.at(["config"], decoder()))
      |> result.replace_error("unexpected API response format")
    })
  case reply {
    Ok(config) -> {
      store(config, "api")
      Fetched
    }
    Error(reason) -> {
      logging.log(
        logging.Warning,
        "Stage channels config failed to fetch from API: " <> reason,
      )
      FetchFailed
    }
  }
}

fn apply_payload(payload: BitArray) -> Nil {
  let parsed =
    edge_decode.decode_json(payload)
    |> result.try(fn(json) {
      decode.run(json, decode.at(["config"], decoder()))
      |> result.replace_error(Nil)
    })
  case parsed {
    Ok(config) -> store(config, "nats")
    Error(Nil) ->
      logging.log(
        logging.Warning,
        "Stage channels config: unexpected NATS payload format",
      )
  }
}

fn store(config: StageChannelsConfig, source: String) -> Nil {
  case config == current() {
    True -> Nil
    False -> {
      put_config(FluxerGatewayStageChannelsConfig, config)
      logging.log(
        logging.Notice,
        "Stage channels config updated from "
          <> source
          <> ": enabled="
          <> string.inspect(config.enabled)
          <> " everyone="
          <> string.inspect(config.everyone),
      )
    }
  }
}

fn reconcile_ms() -> Int {
  durations.config().rollout_reconcile_interval_ms
}

fn retry_ms() -> Int {
  durations.config().rollout_fetch_retry_ms
}

fn subscribe_retry_ms() -> Int {
  durations.config().rollout_nats_subscribe_retry_ms
}
