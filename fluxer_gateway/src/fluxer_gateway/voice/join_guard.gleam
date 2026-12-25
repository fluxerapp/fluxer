// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/voice/engine
import fluxer_gateway/voice/entry.{type Flags}
import fluxer_gateway/voice/guild_state.{type Fetch, type Pending}
import fluxer_gateway/voice/token.{type Outcome, type Permissions, type Token}
import gleam/dict.{type Dict}
import gleam/dynamic.{type Dynamic}
import gleam/erlang/atom.{type Atom}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

const keep_ms = 30_000

const prune_above = 4096

pub type Offer {
  Offer(
    session: String,
    pending: Pending,
    granted: Granted,
    e2ee: Bool,
    perms: Permissions,
    flags: Flags,
    at: Int,
  )
}

pub type Granted {
  LiveKitOffer(Token)
  FluxerVoiceOffer(engine.FluxerVoiceGrant)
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

pub type Verdict {
  Admit
  Drop
}

type Bucket {
  Bucket(level: Int, at: Int)
}

type Guard {
  Guard(
    offers: Dict(ConnectionId, Offer),
    parked: Dict(String, Parked),
    users: Dict(#(UserId, ChannelId), Bucket),
    channels: Dict(ChannelId, Bucket),
  )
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

@external(erlang, "application", "get_env")
fn get_int_env(app: Atom, key: Atom, default: Int) -> Int

fn setting(name: String, default: Int) -> Int {
  get_int_env(atom.create("fluxer_gateway"), atom.create(name), default)
}

fn load() -> Guard {
  let found = pd_get(FluxerVoiceJoinGuard)
  case is_tuple(found) {
    True -> to_guard(found)
    False ->
      Guard(
        offers: dict.new(),
        parked: dict.new(),
        users: dict.new(),
        channels: dict.new(),
      )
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
    parked: guard.parked,
    users: case dict.size(guard.users) > prune_above {
      True -> dict.filter(guard.users, fn(_, bucket) { fresh(bucket.at) })
      False -> guard.users
    },
    channels: case dict.size(guard.channels) > prune_above {
      True -> dict.filter(guard.channels, fn(_, bucket) { fresh(bucket.at) })
      False -> guard.channels
    },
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
) -> Bool {
  let guard = load()
  case dict.get(guard.parked, nonce) {
    Ok(parked) -> {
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
      True
    }
    Error(Nil) -> False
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

pub fn take_expired(now: Int) -> List(Parked) {
  let guard = load()
  let #(fresh, expired) =
    dict.to_list(guard.parked)
    |> list.partition(fn(pair) { now - { pair.1 }.at < keep_ms })
  case expired {
    [] -> []
    _ -> {
      save(Guard(..guard, parked: dict.from_list(fresh)))
      list.map(expired, fn(pair) { pair.1 })
    }
  }
}

pub fn take_all_parked() -> List(Parked) {
  let guard = load()
  case dict.is_empty(guard.parked) {
    True -> []
    False -> {
      save(Guard(..guard, parked: dict.new()))
      dict.values(guard.parked)
    }
  }
}

pub fn admit(user: UserId, channel: ChannelId, now: Int) -> Verdict {
  let guard = prune(load(), now)
  let user_bucket =
    refill(
      dict.get(guard.users, #(user, channel)),
      setting("guild_voice_join_user_burst", 4),
      setting("guild_voice_join_user_period_ms", 2000),
      now,
    )
  let channel_bucket =
    refill(
      dict.get(guard.channels, channel),
      setting("guild_voice_join_channel_burst", 40),
      setting("guild_voice_join_channel_period_ms", 50),
      now,
    )
  case user_bucket.level >= 1000 && channel_bucket.level >= 1000 {
    False -> {
      save(
        Guard(
          ..guard,
          users: dict.insert(guard.users, #(user, channel), user_bucket),
          channels: dict.insert(guard.channels, channel, channel_bucket),
        ),
      )
      Drop
    }
    True -> {
      save(
        Guard(
          ..guard,
          users: dict.insert(
            guard.users,
            #(user, channel),
            Bucket(..user_bucket, level: user_bucket.level - 1000),
          ),
          channels: dict.insert(
            guard.channels,
            channel,
            Bucket(..channel_bucket, level: channel_bucket.level - 1000),
          ),
        ),
      )
      Admit
    }
  }
}

fn refill(
  found: Result(Bucket, Nil),
  burst: Int,
  period_ms: Int,
  now: Int,
) -> Bucket {
  let full = int.max(burst, 1) * 1000
  case found {
    Error(Nil) -> Bucket(level: full, at: now)
    Ok(Bucket(level:, at:)) ->
      Bucket(
        level: int.min(
          full,
          level + { now - at } * 1000 / int.max(period_ms, 1),
        ),
        at: now,
      )
  }
}
