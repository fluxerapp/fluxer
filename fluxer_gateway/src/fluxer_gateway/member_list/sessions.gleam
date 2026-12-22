// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/session.{type SessionId, type SessionRef}
import fluxer_gateway/member_list/native.{type MlEvent}
import gleam/bit_array
import gleam/dynamic.{type Dynamic}
import gleam/erlang/atom.{type Atom}
import gleam/erlang/reference.{type Reference}
import gleam/list
import gleam/result
import gleam/set.{type Set}

pub opaque type SessionTable {
  SessionTable(
    refs: Table(Int, SessionRef),
    subscribers: Table(SessionId, Int),
    resynced: Table(Nil, Int),
    synced: Reference,
    parked: Table(BitArray, MlEvent),
    capable: Table(BitArray, Bool),
    flush: Reference,
    gate: Reference,
  )
}

type Table(key, value)

pub fn new() -> SessionTable {
  SessionTable(
    refs: table("fluxer_gateway_member_list_sessions"),
    subscribers: table("fluxer_gateway_member_list_subscribers"),
    resynced: table("fluxer_gateway_member_list_resynced"),
    synced: reference.new(),
    parked: table("fluxer_gateway_member_list_parked"),
    capable: table("fluxer_gateway_member_list_capable"),
    flush: reference.new(),
    gate: reference.new(),
  )
}

fn table(name: String) -> Table(key, value) {
  ets_new(atom.create(name), [atom.create("set"), atom.create("protected")])
}

pub fn subscriber(table: SessionTable, id: SessionId) -> Int {
  case ets_lookup(table.subscribers, id) {
    [#(_, found), ..] -> found
    [] -> unique_integer([atom.create("positive")])
  }
}

pub fn put(table: SessionTable, subscriber: Int, ref: SessionRef) -> Nil {
  let _ = ets_insert(table.refs, #(subscriber, ref))
  let _ = ets_insert(table.subscribers, #(ref.id, subscriber))
  Nil
}

pub fn rebind(table: SessionTable, ref: SessionRef) -> Nil {
  case ets_lookup(table.subscribers, ref.id) {
    [#(_, subscriber), ..] -> {
      let _ = ets_insert(table.refs, #(subscriber, ref))
      Nil
    }
    [] -> Nil
  }
}

fn lookup(table: SessionTable, subscriber: Int) -> Result(SessionRef, Nil) {
  case ets_lookup(table.refs, subscriber) {
    [#(_, ref), ..] -> Ok(ref)
    [] -> Error(Nil)
  }
}

pub fn refs(table: SessionTable, subscribers: List(Int)) -> List(SessionRef) {
  case ets_info(table.refs, atom.create("id")) == gone() {
    True -> []
    False -> list.filter_map(subscribers, lookup(table, _))
  }
}

fn gone() -> Dynamic {
  atom.to_dynamic(atom.create("undefined"))
}

pub fn remove(table: SessionTable, id: SessionId) -> Nil {
  case ets_take(table.subscribers, id) {
    [#(_, subscriber), ..] -> {
      let _ = ets_delete_key(table.refs, subscriber)
      Nil
    }
    [] -> Nil
  }
}

pub fn claim_resync(table: SessionTable, epoch: Int) -> Bool {
  let fresh = case ets_lookup(table.resynced, Nil) {
    [#(_, done), ..] -> epoch > done
    [] -> True
  }
  case fresh {
    True -> {
      let _ = ets_insert(table.resynced, #(Nil, epoch))
      Nil
    }
    False -> Nil
  }
  fresh
}

pub opaque type Synced {
  Synced(pending: List(List(Int)), seen: Set(Int))
}

pub fn no_synced() -> Synced {
  Synced(pending: [], seen: set.new())
}

pub fn synced_at(table: SessionTable, epoch: Int) -> Synced {
  let found = pd_get(table.synced)
  case is_tuple(found) {
    True ->
      case to_synced(found) {
        #(at, synced) if at == epoch -> synced
        _ -> no_synced()
      }
    False -> no_synced()
  }
}

pub fn settle_synced(synced: Synced) -> Synced {
  Synced(
    pending: [],
    seen: list.fold(synced.pending, synced.seen, fn(seen, subscribers) {
      list.fold(subscribers, seen, set.insert)
    }),
  )
}

pub fn synced_seen(synced: Synced) -> Set(Int) {
  synced.seen
}

pub fn add_synced(synced: Synced, subscribers: List(Int)) -> Synced {
  Synced(..synced, pending: [subscribers, ..synced.pending])
}

pub fn record_synced(table: SessionTable, epoch: Int, synced: Synced) -> Nil {
  let _ = pd_put(table.synced, #(epoch, synced))
  Nil
}

pub fn forget_synced(table: SessionTable) -> Nil {
  let _ = pd_erase(table.synced)
  Nil
}

pub fn session_subscriber(
  table: SessionTable,
  key: BitArray,
) -> Result(Int, Nil) {
  use text <- result.try(bit_array.to_string(key))
  use id <- result.try(session.session_id_from_string(text))
  case ets_lookup(table.subscribers, id) {
    [#(_, found), ..] -> Ok(found)
    [] -> Error(Nil)
  }
}

pub fn park(table: SessionTable, session: BitArray, event: MlEvent) -> Nil {
  let _ = ets_insert(table.parked, #(session, event))
  Nil
}

pub fn unpark(table: SessionTable, session: BitArray) -> Nil {
  let _ = ets_delete_key(table.parked, session)
  Nil
}

pub fn take_parked(table: SessionTable) -> List(MlEvent) {
  let found = ets_tab2list(table.parked)
  let _ = ets_delete_all_objects(table.parked)
  list.map(found, fn(row) { row.1 })
}

pub fn set_capable(
  table: SessionTable,
  session: BitArray,
  capable: Bool,
) -> Nil {
  let _ = case capable {
    True -> ets_insert(table.capable, #(session, True))
    False -> ets_delete_key(table.capable, session)
  }
  Nil
}

pub fn capable(table: SessionTable, session: BitArray) -> Bool {
  ets_lookup(table.capable, session) != []
}

pub fn switch_gate(table: SessionTable, allowed: Bool) -> Bool {
  pd_put_flag(table.gate, allowed) != dynamic.bool(allowed)
}

pub fn forget_resyncs(table: SessionTable) -> Nil {
  let _ = ets_delete_key(table.resynced, Nil)
  Nil
}

pub fn note_flush(table: SessionTable, armed: Bool) -> Nil {
  let _ = case armed {
    True -> pd_put_flag(table.flush, True)
    False -> pd_erase(table.flush)
  }
  Nil
}

pub fn take_flush(table: SessionTable) -> Bool {
  pd_erase(table.flush) == dynamic.bool(True)
}

@external(erlang, "erlang", "put")
fn pd_put_flag(key: Reference, value: Bool) -> Dynamic

@external(erlang, "erlang", "get")
fn pd_get(key: Reference) -> Dynamic

@external(erlang, "erlang", "put")
fn pd_put(key: Reference, value: #(Int, Synced)) -> Dynamic

@external(erlang, "erlang", "erase")
fn pd_erase(key: Reference) -> Dynamic

@external(erlang, "erlang", "is_tuple")
fn is_tuple(value: Dynamic) -> Bool

@external(erlang, "gleam_stdlib", "identity")
fn to_synced(value: Dynamic) -> #(Int, Synced)

@external(erlang, "erlang", "unique_integer")
fn unique_integer(options: List(Atom)) -> Int

@external(erlang, "ets", "new")
fn ets_new(name: Atom, options: List(Atom)) -> Table(key, value)

@external(erlang, "ets", "insert")
fn ets_insert(table: Table(key, value), row: #(key, value)) -> Bool

@external(erlang, "ets", "lookup")
fn ets_lookup(table: Table(key, value), key: key) -> List(#(key, value))

@external(erlang, "ets", "take")
fn ets_take(table: Table(key, value), key: key) -> List(#(key, value))

@external(erlang, "ets", "delete")
fn ets_delete_key(table: Table(key, value), key: key) -> Bool

@external(erlang, "ets", "tab2list")
fn ets_tab2list(table: Table(key, value)) -> List(#(key, value))

@external(erlang, "ets", "delete_all_objects")
fn ets_delete_all_objects(table: Table(key, value)) -> Bool

@external(erlang, "ets", "info")
fn ets_info(table: Table(key, value), item: Atom) -> Dynamic
