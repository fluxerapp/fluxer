// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type UserId}
import fluxer_gateway/gateway/limits
import fluxer_gateway/util/table
import gleam/bit_array
import gleam/crypto
import gleam/erlang/atom
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

const owners_table = "gateway_session_start_owners"

const starts_table = "gateway_session_starts"

const max_starts = 6

const window_ms = 60_000

const owner_ttl_ms = 900_000

pub opaque type Pending {
  Pending(token: BitArray, shard: Int, counted: Bool)
}

pub type Verdict {
  Allowed(Pending)
  Limited(retry_after_ms: Int)
}

pub fn create_tables() -> Nil {
  let _ = table.ensure_public(table.named(owners_table))
  let _ = table.ensure_public(table.named(starts_table))
  Nil
}

pub fn token_key(token: String) -> BitArray {
  let digest = crypto.hash(crypto.Sha256, bit_array.from_string(token))
  case bit_array.slice(digest, 0, 16) {
    Ok(prefix) -> prefix
    Error(Nil) -> digest
  }
}

pub fn owner(token: BitArray) -> Option(UserId) {
  case table.lookup(table.named(owners_table), token) {
    [#(_, user, _, _), ..] -> Some(user)
    [] -> None
  }
}

pub fn check(token: String, shard: Option(#(Int, Int)), now: Int) -> Verdict {
  let key = token_key(token)
  let shard_id = case shard {
    Some(#(shard_id, _)) -> shard_id
    None -> 0
  }
  let rows: List(#(BitArray, UserId, Bool, Int)) =
    table.lookup(table.named(owners_table), key)
  case rows, limits.rate_limits_disabled() {
    [#(_, user, False, _), ..], False ->
      case attempt(#(id.user_id_to_int(user), shard_id), now) {
        Ok(Nil) -> Allowed(Pending(token: key, shard: shard_id, counted: True))
        Error(retry_after_ms) -> Limited(retry_after_ms)
      }
    _, _ -> Allowed(Pending(token: key, shard: shard_id, counted: False))
  }
}

pub fn learn(pending: Pending, user: UserId, staff: Bool, now: Int) -> Nil {
  table.insert(table.named(owners_table), #(pending.token, user, staff, now))
  case staff || pending.counted {
    True -> Nil
    False -> {
      let _ = attempt(#(id.user_id_to_int(user), pending.shard), now)
      Nil
    }
  }
}

fn attempt(key: #(Int, Int), now: Int) -> Result(Nil, Int) {
  let recent = case table.lookup(table.named(starts_table), key) {
    [#(_, _, starts), ..] ->
      list.filter(starts, fn(at) { now - at < window_ms })
    [] -> []
  }
  let kept = list.take([now, ..recent], max_starts)
  table.insert(table.named(starts_table), #(key, now, kept))
  case list.length(recent) >= max_starts, list.last(kept) {
    True, Ok(oldest) -> Error(int.max(oldest + window_ms - now, 1000))
    _, _ -> Ok(Nil)
  }
}

pub fn prune(now: Int) -> Nil {
  let any = atom.create("_")
  let at = atom.create("$1")
  let older = fn(cutoff) { [#(atom.create("<"), at, cutoff)] }
  let _ =
    table.select_delete(table.named(starts_table), [
      #(#(any, at, any), older(now - window_ms), [True]),
    ])
  let _ =
    table.select_delete(table.named(owners_table), [
      #(#(any, any, any, at), older(now - owner_ttl_ms), [True]),
    ])
  Nil
}
