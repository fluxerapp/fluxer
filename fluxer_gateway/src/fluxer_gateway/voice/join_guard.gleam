// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/id.{type ChannelId}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/voice/entry.{type Flags}
import fluxer_gateway/voice/guild_state.{type Fetch, type Pending}
import fluxer_gateway/voice/token.{type Outcome, type Permissions, type Token}
import gleam/dict.{type Dict}
import gleam/dynamic.{type Dynamic}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

const keep_ms = 30_000

pub type Offer {
  Offer(
    session: String,
    pending: Pending,
    granted: Token,
    e2ee: Bool,
    perms: Permissions,
    flags: Flags,
    at: Int,
  )
}

pub type Parked {
  Parked(
    session: String,
    channel: ChannelId,
    nonce: String,
    fetch: Fetch,
    ready: Option(Result(Outcome, GatewayError)),
    at: Int,
  )
}

type Guard {
  Guard(offers: Dict(ConnectionId, Offer), parked: Dict(String, Parked))
}

type Key {
  FluxerVoiceJoinGuard
}

@external(erlang, "erlang", "get")
fn pd_get(key: Key) -> Dynamic

@external(erlang, "erlang", "put")
fn pd_put(key: Key, value: Guard) -> Dynamic

@external(erlang, "erlang", "is_tuple")
fn is_tuple(value: Dynamic) -> Bool

@external(erlang, "gleam_stdlib", "identity")
fn to_guard(value: Dynamic) -> Guard

fn load() -> Guard {
  let found = pd_get(FluxerVoiceJoinGuard)
  case is_tuple(found) {
    True -> to_guard(found)
    False -> Guard(offers: dict.new(), parked: dict.new())
  }
}

fn save(guard: Guard) -> Nil {
  let _ = pd_put(FluxerVoiceJoinGuard, guard)
  Nil
}

fn prune(guard: Guard, now: Int) -> Guard {
  let fresh = fn(at) { now - at < keep_ms }
  Guard(
    offers: dict.filter(guard.offers, fn(_, offer) { fresh(offer.at) }),
    parked: dict.filter(guard.parked, fn(_, parked) { fresh(parked.at) }),
  )
}

pub fn remember_offer(offer: Offer) -> Nil {
  let guard = prune(load(), offer.at)
  let conn = guild_state.pending_key(offer.pending) |> voice_key.connection
  save(Guard(..guard, offers: dict.insert(guard.offers, conn, offer)))
}

pub fn offer_for(
  session: String,
  channel: ChannelId,
  now: Int,
) -> Result(Offer, Nil) {
  load().offers
  |> dict.values
  |> list.filter(fn(offer) {
    offer.session == session
    && offer.pending.channel == channel
    && now - offer.at < keep_ms
  })
  |> list.max(fn(a, b) { int.compare(a.at, b.at) })
}

pub fn park(
  session: String,
  channel: ChannelId,
  nonce: String,
  fetch: Fetch,
  now: Int,
) -> Nil {
  let guard = prune(load(), now)
  save(
    Guard(
      ..guard,
      parked: dict.insert(
        guard.parked,
        nonce,
        Parked(session:, channel:, nonce:, fetch:, ready: None, at: now),
      ),
    ),
  )
}

pub fn settle_parked(
  nonce: String,
  result: Result(Outcome, GatewayError),
) -> Nil {
  let guard = load()
  case dict.get(guard.parked, nonce) {
    Ok(parked) ->
      save(
        Guard(
          ..guard,
          parked: dict.insert(
            guard.parked,
            nonce,
            Parked(..parked, ready: Some(result)),
          ),
        ),
      )
    Error(Nil) -> Nil
  }
}

pub fn take_parked(
  session: String,
  channel: ChannelId,
  now: Int,
) -> Result(Parked, Nil) {
  let guard = load()
  case
    dict.values(guard.parked)
    |> list.find(fn(parked) {
      parked.session == session
      && parked.channel == channel
      && now - parked.at < keep_ms
    })
  {
    Ok(parked) -> {
      save(Guard(..guard, parked: dict.delete(guard.parked, parked.nonce)))
      Ok(parked)
    }
    Error(Nil) -> Error(Nil)
  }
}
