// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type UserId}
import fluxer_gateway/gateway/limits
import fluxer_gateway/gateway/token_owners
import fluxer_gateway/util/table
import gleam/erlang/atom
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

const starts_table = "gateway_bot_session_starts"

const max_starts = 6

const window_ms = 60_000

pub opaque type Pending {
  Pending(token: BitArray, shard: Int, counted: Bool)
}

pub type Verdict {
  Allowed(Pending)
  Limited(retry_after_ms: Int)
}

pub fn create_table() -> Nil {
  let _ = table.ensure_public(table.named(starts_table))
  Nil
}

pub fn check(token: BitArray, shard: Option(#(Int, Int)), now: Int) -> Verdict {
  let shard_id = case shard {
    Some(#(shard_id, _)) -> shard_id
    None -> 0
  }
  case token_owners.bot(token), limits.rate_limits_disabled() {
    Some(bot), False ->
      case start(#(id.user_id_to_int(bot), shard_id), now) {
        Ok(Nil) -> Allowed(Pending(token:, shard: shard_id, counted: True))
        Error(retry_after_ms) -> Limited(retry_after_ms)
      }
    _, _ -> Allowed(Pending(token:, shard: shard_id, counted: False))
  }
}

pub fn ready(pending: Pending, user: UserId, bot: Bool, now: Int) -> Nil {
  token_owners.remember(pending.token, user, bot)
  case bot && !pending.counted && !limits.rate_limits_disabled() {
    True -> {
      let _ = start(#(id.user_id_to_int(user), pending.shard), now)
      Nil
    }
    False -> Nil
  }
}

fn start(key: #(Int, Int), now: Int) -> Result(Nil, Int) {
  let recent = case table.lookup(table.named(starts_table), key) {
    [#(_, _, starts), ..] ->
      list.filter(starts, fn(at) { now - at < window_ms })
    [] -> []
  }
  case list.length(recent) >= max_starts, list.last(recent) {
    True, Ok(oldest) -> Error(int.max(oldest + window_ms - now, 1000))
    _, _ -> {
      table.insert(table.named(starts_table), #(key, now, [now, ..recent]))
      Ok(Nil)
    }
  }
}

pub fn prune(now: Int) -> Nil {
  let any = atom.create("_")
  let at = atom.create("$1")
  let _ =
    table.select_delete(table.named(starts_table), [
      #(#(any, at, any), [#(atom.create("<"), at, now - window_ms)], [True]),
    ])
  Nil
}
