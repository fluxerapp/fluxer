// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/voice_key.{type ConnectionId}
import gleam/dict.{type Dict}
import gleam/dynamic.{type Dynamic}
import gleam/int
import gleam/list

pub type Key =
  #(Int, Int, Int, ConnectionId)

pub type Ranking

type Cursor

@external(erlang, "gb_sets", "empty")
pub fn new() -> Ranking

@external(erlang, "gb_sets", "add_element")
pub fn add(key: Key, ranking: Ranking) -> Ranking

@external(erlang, "gb_sets", "delete_any")
pub fn delete(key: Key, ranking: Ranking) -> Ranking

@external(erlang, "gb_sets", "size")
pub fn size(ranking: Ranking) -> Int

@external(erlang, "gb_sets", "iterator")
fn iterator(ranking: Ranking) -> Cursor

@external(erlang, "gb_sets", "next")
fn next_raw(cursor: Cursor) -> Dynamic

@external(erlang, "erlang", "is_tuple")
fn is_tuple(value: Dynamic) -> Bool

@external(erlang, "erlang", "element")
fn key_at(index: Int, tuple: Dynamic) -> Key

@external(erlang, "erlang", "element")
fn cursor_at(index: Int, tuple: Dynamic) -> Cursor

pub fn pages(
  ranking: Ranking,
  windows: List(#(Int, Int)),
) -> Dict(#(Int, Int), List(ConnectionId)) {
  let windows = list.unique(windows)
  let depth =
    list.fold(windows, 0, fn(acc, window) { int.max(acc, window.1 + 1) })
  let wanted =
    list.fold(windows, dict.new(), fn(acc, window) {
      int.range(window.0, window.1 + 1, acc, fn(acc, index) {
        dict.insert(acc, index, Nil)
      })
    })
  let found = walk(iterator(ranking), 0, depth, wanted, dict.new())
  list.fold(windows, dict.new(), fn(acc, window) {
    let items =
      int.range(window.1, window.0 - 1, [], fn(items, index) {
        case dict.get(found, index) {
          Ok(connection) -> [connection, ..items]
          Error(Nil) -> items
        }
      })
    dict.insert(acc, window, items)
  })
}

fn walk(
  cursor: Cursor,
  index: Int,
  depth: Int,
  wanted: Dict(Int, Nil),
  found: Dict(Int, ConnectionId),
) -> Dict(Int, ConnectionId) {
  case index >= depth {
    True -> found
    False -> {
      let next = next_raw(cursor)
      case is_tuple(next) {
        False -> found
        True -> {
          let key = key_at(1, next)
          let found = case dict.has_key(wanted, index) {
            True -> dict.insert(found, index, key.3)
            False -> found
          }
          walk(cursor_at(2, next), index + 1, depth, wanted, found)
        }
      }
    }
  }
}
