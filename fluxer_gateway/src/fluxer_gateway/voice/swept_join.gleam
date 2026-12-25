// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/util/table.{type Table}
import gleam/erlang/atom
import gleam/list
import gleam/option.{type Option}

const swept_table = "fluxer_gateway_voice_swept_joins"

fn swept() -> Table {
  table.named(swept_table)
}

fn memory_ms() -> Int {
  durations.voice().connection_pending_grace_ms
}

pub fn remember(joins: List(#(ConnectionId, Option(String))), now: Int) -> Nil {
  case joins {
    [] -> Nil
    _ -> {
      let _ = table.ensure_public(swept())
      prune(now)
      let until = now + memory_ms()
      list.each(joins, fn(join) {
        table.insert(swept(), #(join.0, join.1, until))
      })
    }
  }
}

pub fn forget(conn: ConnectionId) -> Nil {
  table.delete(swept(), conn)
}

pub fn recently_swept(
  conn: ConnectionId,
  nonce: Option(String),
  now: Int,
) -> Bool {
  case table.lookup(swept(), conn) {
    [#(_, held, until), ..] -> now < until && held == nonce
    [] -> False
  }
}

fn prune(now: Int) -> Nil {
  let any = atom.create("_")
  let until = atom.create("$1")
  let _ =
    table.select_delete(swept(), [
      #(#(any, any, until), [#(atom.create("=<"), until, now)], [True]),
    ])
  Nil
}
