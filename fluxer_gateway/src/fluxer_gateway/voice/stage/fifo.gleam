// SPDX-License-Identifier: AGPL-3.0-or-later

pub type Fifo(a)

@external(erlang, "queue", "new")
pub fn new() -> Fifo(a)

@external(erlang, "queue", "in")
pub fn push(item: a, fifo: Fifo(a)) -> Fifo(a)

@external(erlang, "queue", "is_empty")
pub fn is_empty(fifo: Fifo(a)) -> Bool

@external(erlang, "queue", "get")
fn front(fifo: Fifo(a)) -> a

@external(erlang, "queue", "drop")
fn drop_front(fifo: Fifo(a)) -> Fifo(a)

pub fn first(fifo: Fifo(a)) -> Result(a, Nil) {
  case is_empty(fifo) {
    True -> Error(Nil)
    False -> Ok(front(fifo))
  }
}

pub fn take_while(fifo: Fifo(a), keep: fn(a) -> Bool) -> #(List(a), Fifo(a)) {
  take_loop(fifo, keep, [])
}

fn take_loop(
  fifo: Fifo(a),
  keep: fn(a) -> Bool,
  acc: List(a),
) -> #(List(a), Fifo(a)) {
  case first(fifo) {
    Ok(item) ->
      case keep(item) {
        True -> take_loop(drop_front(fifo), keep, [item, ..acc])
        False -> #(acc, fifo)
      }
    Error(Nil) -> #(acc, fifo)
  }
}
