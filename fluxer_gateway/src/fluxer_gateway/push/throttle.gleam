// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import gleam/dynamic.{type Dynamic}
import gleam/erlang/atom.{type Atom}
import gleam/float
import gleam/int
import gleam/list

fn bucket_ms() -> Int {
  durations.push().throttle_bucket_ms
}

const bucket_count = 24

const accept_multiplier = 2

pub const max_rejection = 0.9

const slot_shift = 32

const count_mask = 0xFFFFFFFF

pub type Decision {
  Admitted
  Rejected
}

pub type RequestType {
  UserGuildSettings
  BlockedIds
  AdultContent
  ReadState
}

pub fn probability_of(requests: Int, accepts: Int) -> Float {
  let excess = requests - accept_multiplier * accepts
  case excess <= 0 {
    True -> 0.0
    False ->
      float.min(
        max_rejection,
        int.to_float(excess) /. int.to_float(requests + 1),
      )
  }
}

type AtomicsRef

type AtomicsOption {
  Signed(Bool)
}

type TimeUnit {
  Native
  Millisecond
}

type SystemItem {
  StartTime
}

type Key {
  FluxerGatewayPushThrottle(RequestType)
}

@external(erlang, "atomics", "new")
fn atomics_new(arity: Int, options: List(AtomicsOption)) -> AtomicsRef

@external(erlang, "atomics", "get")
fn atomics_get(ref: AtomicsRef, index: Int) -> Int

@external(erlang, "atomics", "add")
fn atomics_add(ref: AtomicsRef, index: Int, value: Int) -> Atom

@external(erlang, "atomics", "put")
fn atomics_put(ref: AtomicsRef, index: Int, value: Int) -> Atom

@external(erlang, "atomics", "compare_exchange")
fn atomics_compare_exchange(
  ref: AtomicsRef,
  index: Int,
  expected: Int,
  desired: Int,
) -> Dynamic

@external(erlang, "persistent_term", "get")
fn term_get(key: Key, default: List(AtomicsRef)) -> List(AtomicsRef)

@external(erlang, "persistent_term", "put")
fn term_put(key: Key, value: List(AtomicsRef)) -> Atom

@external(erlang, "erlang", "monotonic_time")
fn monotonic_time(unit: TimeUnit) -> Int

@external(erlang, "erlang", "system_info")
fn system_info(item: SystemItem) -> Int

@external(erlang, "erlang", "convert_time_unit")
fn convert_time_unit(time: Int, from: TimeUnit, to: TimeUnit) -> Int

@external(erlang, "rand", "uniform")
fn uniform() -> Float

pub fn setup() -> Nil {
  list.each([UserGuildSettings, BlockedIds, AdultContent, ReadState], fn(kind) {
    let _ = cells(kind)
    Nil
  })
}

@internal
pub fn reset() -> Nil {
  list.each([UserGuildSettings, BlockedIds, AdultContent, ReadState], fn(kind) {
    case term_get(FluxerGatewayPushThrottle(kind), []) {
      [ref, ..] ->
        int.range(1, bucket_count * 2 + 1, Nil, fn(_, index) {
          let _ = atomics_put(ref, index, 0)
          Nil
        })
      [] -> Nil
    }
  })
}

@internal
pub fn counted(kind: RequestType) -> #(Int, Int) {
  node_totals(cells(kind), current_slot())
}

fn cells(kind: RequestType) -> AtomicsRef {
  case term_get(FluxerGatewayPushThrottle(kind), []) {
    [ref, ..] -> ref
    [] -> {
      let ref = atomics_new(bucket_count * 2, [Signed(True)])
      let _ = term_put(FluxerGatewayPushThrottle(kind), [ref])
      ref
    }
  }
}

fn current_slot() -> Int {
  let uptime =
    convert_time_unit(
      monotonic_time(Native) - system_info(StartTime),
      Native,
      Millisecond,
    )
  uptime / bucket_ms()
}

fn requests_index(slot: Int) -> Int {
  slot % bucket_count * 2 + 1
}

fn accepts_index(slot: Int) -> Int {
  slot % bucket_count * 2 + 2
}

fn packed(slot: Int, count: Int) -> Int {
  int.bitwise_shift_left(slot, slot_shift) + count
}

fn slot_of(cell: Int) -> Int {
  int.bitwise_shift_right(cell, slot_shift)
}

fn count_of(cell: Int) -> Int {
  int.bitwise_and(cell, count_mask)
}

fn count_into(ref: AtomicsRef, index: Int, slot: Int, amount: Int) -> Nil {
  let cell = atomics_get(ref, index)
  case slot_of(cell) >= slot {
    True -> {
      let _ = atomics_add(ref, index, amount)
      Nil
    }
    False -> restart_cell(ref, index, cell, slot, amount)
  }
}

fn restart_cell(
  ref: AtomicsRef,
  index: Int,
  cell: Int,
  slot: Int,
  amount: Int,
) -> Nil {
  case swapped(ref, index, cell, packed(slot, amount)) {
    True -> Nil
    False -> count_into(ref, index, slot, amount)
  }
}

fn swapped(ref: AtomicsRef, index: Int, expected: Int, desired: Int) -> Bool {
  atomics_compare_exchange(ref, index, expected, desired)
  == atom.to_dynamic(atom.create("ok"))
}

fn node_totals(ref: AtomicsRef, slot: Int) -> #(Int, Int) {
  int.range(0, bucket_count, #(0, 0), fn(acc, bucket) {
    #(
      acc.0 + live_count(atomics_get(ref, bucket * 2 + 1), slot),
      acc.1 + live_count(atomics_get(ref, bucket * 2 + 2), slot),
    )
  })
}

fn live_count(cell: Int, slot: Int) -> Int {
  let from = slot_of(cell)
  case from > slot - bucket_count && from <= slot {
    True -> count_of(cell)
    False -> 0
  }
}

pub fn offer(kind: RequestType) -> Decision {
  let ref = cells(kind)
  let slot = current_slot()
  let #(requests, accepts) = node_totals(ref, slot)
  let p = probability_of(requests, accepts)
  count_into(ref, requests_index(slot), slot, 1)
  case uniform() <. p {
    True -> Rejected
    False -> Admitted
  }
}

pub fn record_accept(kind: RequestType) -> Nil {
  let slot = current_slot()
  count_into(cells(kind), accepts_index(slot), slot, 1)
}

pub fn kinds() -> List(RequestType) {
  [UserGuildSettings, BlockedIds, AdultContent, ReadState]
}

pub fn kind_label(kind: RequestType) -> String {
  case kind {
    UserGuildSettings -> "user_guild_settings"
    BlockedIds -> "blocked_ids"
    AdultContent -> "adult_content"
    ReadState -> "read_state"
  }
}

pub fn kind_of(label: String) -> Result(RequestType, Nil) {
  list.find(kinds(), fn(kind) { kind_label(kind) == label })
}

pub fn snapshot() -> List(#(RequestType, Int, Int)) {
  let slot = current_slot()
  list.map(kinds(), fn(kind) {
    let #(requests, accepts) = node_totals(cells(kind), slot)
    #(kind, requests, accepts)
  })
}

pub fn absorb(kind: RequestType, requests: Int, accepts: Int) -> Nil {
  let ref = cells(kind)
  let slot = current_slot()
  let #(have_requests, have_accepts) = node_totals(ref, slot)
  count_into(
    ref,
    requests_index(slot),
    slot,
    int.max(0, requests - have_requests),
  )
  count_into(ref, accepts_index(slot), slot, int.max(0, accepts - have_accepts))
}
