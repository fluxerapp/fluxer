// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/clock
import fluxer_gateway/core/id.{type UserId}
import fluxer_gateway/util/table
import gleam/bit_array
import gleam/crypto
import gleam/erlang/atom
import gleam/option.{type Option, None, Some}

const owners_table = "gateway_token_owners"

const owner_ttl_ms = 900_000

pub fn create_table() -> Nil {
  let _ = table.ensure_public(table.named(owners_table))
  Nil
}

pub fn key(token: String) -> BitArray {
  let digest = crypto.hash(crypto.Sha256, bit_array.from_string(token))
  case bit_array.slice(digest, 0, 16) {
    Ok(prefix) -> prefix
    Error(Nil) -> digest
  }
}

pub fn remember(token: BitArray, user: UserId, bot: Bool) -> Nil {
  table.insert(table.named(owners_table), #(
    token,
    user,
    bot,
    clock.monotonic_ms(),
  ))
}

pub fn owner(token: BitArray) -> Option(UserId) {
  case table.lookup(table.named(owners_table), token) {
    [#(_, user, _, _), ..] -> Some(user)
    [] -> None
  }
}

pub fn bot(token: BitArray) -> Option(UserId) {
  case table.lookup(table.named(owners_table), token) {
    [#(_, user, True, _), ..] -> Some(user)
    _ -> None
  }
}

pub fn prune() -> Nil {
  let any = atom.create("_")
  let at = atom.create("$1")
  let cutoff = clock.monotonic_ms() - owner_ttl_ms
  let _ =
    table.select_delete(table.named(owners_table), [
      #(#(any, any, any, at), [#(atom.create("<"), at, cutoff)], [True]),
    ])
  Nil
}
