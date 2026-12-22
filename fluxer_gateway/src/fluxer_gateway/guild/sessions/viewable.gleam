// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type UserId}
import fluxer_gateway/core/packed_ids.{type PackedIds}
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import fluxer_gateway/perms
import gleam/dict.{type Dict}
import gleam/dynamic.{type Dynamic}
import gleam/list
import gleam/result
import gleam/set.{type Set}

pub type Viewable {
  Viewable(key: BitArray, ints: List(Int), set: Set(Int))
}

type Key {
  FluxerGatewayGuildViewable
}

const max_views = 256

pub fn of(state: GuildState, user: UserId) -> Viewable {
  case perms.viewable_ids(guild_state.perms_reader(state), user) {
    Ok(ids) -> lookup(ids)
    Error(_) -> Viewable(key: <<>>, ints: [], set: set.new())
  }
}

fn lookup(ids: PackedIds) -> Viewable {
  let key = packed_ids.to_bits(ids)
  let cached = cache()
  case dict.get(cached, key) {
    Ok(found) -> found
    Error(Nil) -> {
      let ints = packed_ids.to_list(ids)
      let ints = case
        list.all(ints, fn(value) { result.is_ok(id.check(value)) })
      {
        True -> ints
        False -> []
      }
      let found = Viewable(key:, ints:, set: set.from_list(ints))
      let kept = case dict.size(cached) >= max_views {
        True -> dict.new()
        False -> cached
      }
      pd_put(FluxerGatewayGuildViewable, dict.insert(kept, key, found))
      found
    }
  }
}

fn cache() -> Dict(BitArray, Viewable) {
  let found = pd_get(FluxerGatewayGuildViewable)
  case is_map(found) {
    True -> to_cache(found)
    False -> dict.new()
  }
}

@external(erlang, "erlang", "get")
fn pd_get(key: Key) -> Dynamic

@external(erlang, "erlang", "put")
fn pd_put(key: Key, value: Dict(BitArray, Viewable)) -> Dynamic

@external(erlang, "erlang", "is_map")
fn is_map(value: Dynamic) -> Bool

@external(erlang, "gleam_stdlib", "identity")
fn to_cache(value: Dynamic) -> Dict(BitArray, Viewable)
