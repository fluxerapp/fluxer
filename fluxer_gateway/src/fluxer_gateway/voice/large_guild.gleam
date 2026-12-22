// SPDX-License-Identifier: AGPL-3.0-or-later

import gleam/erlang/atom.{type Atom}

const default_members = 0

@external(erlang, "application", "get_env")
fn get_int_env(app: Atom, key: Atom, default: Int) -> Int

pub fn applies(member_count: Int) -> Bool {
  let threshold =
    get_int_env(
      atom.create("fluxer_gateway"),
      atom.create("guild_voice_large_members"),
      default_members,
    )
  threshold > 0 && member_count >= threshold
}
