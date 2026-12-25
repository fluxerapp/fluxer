// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/clock
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/erlang/atom.{type Atom}

pub fn next_us() -> Int {
  let now = clock.system_us()
  let stamp = case decode.run(pd_get(key()), decode.int) {
    Ok(last) if last >= now -> last + 1
    _ -> now
  }
  let _ = pd_put(key(), stamp)
  stamp
}

fn key() -> Atom {
  atom.create("fluxer_gateway_voice_stream_stamp")
}

@external(erlang, "erlang", "get")
fn pd_get(key: Atom) -> Dynamic

@external(erlang, "erlang", "put")
fn pd_put(key: Atom, value: Int) -> Dynamic
