// SPDX-License-Identifier: AGPL-3.0-or-later

import gleam/erlang/atom.{type Atom}

pub type Progress

@external(erlang, "atomics", "new")
fn atomics_new(size: Int, options: List(#(Atom, Bool))) -> Progress

@external(erlang, "atomics", "put")
fn atomics_put(progress: Progress, index: Int, value: Int) -> Atom

@external(erlang, "atomics", "get")
fn atomics_get(progress: Progress, index: Int) -> Int

pub fn new() -> Progress {
  atomics_new(2, [#(atom.create("signed"), True)])
}

pub fn open(progress: Progress) -> Int {
  atomics_get(progress, 1)
}

pub fn set_open(progress: Progress, seq: Int) -> Nil {
  let _ = atomics_put(progress, 1, seq)
  Nil
}

pub fn handled(progress: Progress) -> Int {
  atomics_get(progress, 2)
}

pub fn set_handled(progress: Progress, seq: Int) -> Nil {
  let _ = atomics_put(progress, 2, seq)
  Nil
}
