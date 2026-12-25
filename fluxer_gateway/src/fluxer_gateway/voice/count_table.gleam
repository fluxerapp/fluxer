// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/cluster/remote
import fluxer_gateway/config/env
import fluxer_gateway/config/rollout
import fluxer_gateway/core/id.{type GuildId}
import fluxer_gateway/core/voice_key.{type ConnectionId, type VoiceKey}
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/registry
import gleam/dict.{type Dict}
import gleam/erlang/atom.{type Atom}
import gleam/erlang/process.{type Name, type Pid}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set

pub type Message {
  OwnerSeen(Pid)
  OwnerDown(process.Down)
  RunSync
}

pub type Row {
  Row(
    key: VoiceKey,
    guild: Option(GuildId),
    region: Option(String),
    server: Option(String),
    fluxer_voice: Bool,
    owner: Pid,
    version: Int,
  )
}

type Stored =
  #(
    ConnectionId,
    VoiceKey,
    Option(GuildId),
    Option(String),
    Option(String),
    Bool,
    Pid,
    Int,
  )

@external(erlang, "ets", "insert")
fn insert_row(table: Atom, row: Stored) -> Bool

@external(erlang, "ets", "insert_new")
fn insert_new_row(table: Atom, row: Stored) -> Bool

@external(erlang, "ets", "match_delete")
fn match_delete_key(
  table: Atom,
  pattern: #(ConnectionId, VoiceKey, Atom, Atom, Atom, Atom, Atom, Atom),
) -> Bool

@external(erlang, "ets", "match_delete")
fn match_delete_owner(
  table: Atom,
  pattern: #(Atom, Atom, Atom, Atom, Atom, Atom, Pid, Atom),
) -> Bool

@external(erlang, "ets", "delete_object")
fn delete_stored(table: Atom, row: Stored) -> Bool

@external(erlang, "ets", "match_delete")
fn match_delete_row(
  table: Atom,
  pattern: #(ConnectionId, VoiceKey, Atom, Atom, Atom, Atom, Pid, Atom),
) -> Bool

@external(erlang, "erlang", "unique_integer")
fn unique_integer() -> Int

@external(erlang, "ets", "tab2list")
fn table_rows(table: Atom) -> List(Stored)

@external(erlang, "ets", "insert_new")
fn insert_new_owner(table: Atom, row: #(Pid, Bool)) -> Bool

@external(erlang, "ets", "delete")
fn delete_owner(table: Atom, key: Pid) -> Bool

@external(erlang, "ets", "delete_all_objects")
fn delete_all(table: Atom) -> Bool

@external(erlang, "ets", "insert")
fn insert_removed(table: Atom, row: #(VoiceKey, Bool)) -> Bool

@external(erlang, "ets", "member")
fn has_removed(table: Atom, key: VoiceKey) -> Bool

@external(erlang, "ets", "insert")
fn insert_marker(table: Atom, row: #(Atom, Bool)) -> Bool

@external(erlang, "ets", "member")
fn has_marker(table: Atom, key: Atom) -> Bool

pub fn janitor() -> Name(Message) {
  env.process_name("fluxer_gateway_voice_counts")
}

fn wildcard() -> Atom {
  atom.create("_")
}

pub fn upsert(value: Entry) -> Nil {
  let _ = put(value, process.self(), insert_row)
  Nil
}

pub fn adopt_missing(value: Entry, owner: Pid) -> Nil {
  case put(value, owner, insert_new_row) {
    Ok(stored) ->
      case exact(stored.5) && removed_during_rebuild(stored.1) {
        True -> {
          delete_stored(registry.connections_table(), stored)
          Nil
        }
        False -> Nil
      }
    Error(Nil) -> Nil
  }
}

fn put(
  value: Entry,
  owner: Pid,
  write: fn(Atom, Stored) -> Bool,
) -> Result(Stored, Nil) {
  let table = registry.connections_table()
  case registry.exists(table), entry.key(value) {
    False, _ | True, Error(Nil) -> Error(Nil)
    True, Ok(key) -> {
      let stored = #(
        voice_key.connection(key),
        key,
        entry.guild(value),
        entry.region_id(value),
        entry.server_id(value),
        entry.is_fluxer_voice(value),
        owner,
        unique_integer(),
      )
      case write(table, stored) {
        True -> {
          watch(owner)
          Ok(stored)
        }
        False -> Error(Nil)
      }
    }
  }
}

fn watch(owner: Pid) -> Nil {
  let owners = registry.count_owners_table()
  case registry.exists(owners) && insert_new_owner(owners, #(owner, True)) {
    False -> Nil
    True ->
      case remote.send_local(janitor(), OwnerSeen(owner)) {
        Ok(Nil) -> Nil
        Error(Nil) -> {
          delete_owner(owners, owner)
          Nil
        }
      }
  }
}

pub fn remove(key: VoiceKey) -> Nil {
  let removed = registry.count_removed_table()
  case registry.exists(removed) && has_marker(removed, rebuilding()) {
    True -> {
      insert_removed(removed, #(key, True))
      Nil
    }
    False -> Nil
  }
  let table = registry.connections_table()
  case registry.exists(table) {
    False -> Nil
    True -> {
      match_delete_key(table, #(
        voice_key.connection(key),
        key,
        wildcard(),
        wildcard(),
        wildcard(),
        wildcard(),
        wildcard(),
        wildcard(),
      ))
      Nil
    }
  }
}

fn rebuilding() -> Atom {
  atom.create("rebuilding")
}

pub fn begin_rebuild() -> Nil {
  let removed = registry.count_removed_table()
  case registry.exists(removed) {
    True -> {
      delete_all(removed)
      insert_marker(removed, #(rebuilding(), True))
      Nil
    }
    False -> Nil
  }
}

pub fn end_rebuild() -> Nil {
  let removed = registry.count_removed_table()
  case registry.exists(removed) {
    True -> {
      delete_all(removed)
      Nil
    }
    False -> Nil
  }
}

fn removed_during_rebuild(key: VoiceKey) -> Bool {
  let removed = registry.count_removed_table()
  registry.exists(removed) && has_removed(removed, key)
}

fn exact(fluxer_voice: Bool) -> Bool {
  rollout.fluxer_voice_enabled() || fluxer_voice
}

pub fn remove_row(row: Row) -> Nil {
  let table = registry.connections_table()
  case registry.exists(table), exact(row.fluxer_voice) {
    False, _ -> Nil
    True, False -> {
      match_delete_row(table, #(
        voice_key.connection(row.key),
        row.key,
        wildcard(),
        wildcard(),
        wildcard(),
        wildcard(),
        row.owner,
        wildcard(),
      ))
      Nil
    }
    True, True -> {
      delete_stored(table, #(
        voice_key.connection(row.key),
        row.key,
        row.guild,
        row.region,
        row.server,
        row.fluxer_voice,
        row.owner,
        row.version,
      ))
      Nil
    }
  }
}

pub fn drop_owner(owner: Pid) -> Nil {
  let table = registry.connections_table()
  case registry.exists(table) {
    False -> Nil
    True -> {
      match_delete_owner(table, #(
        wildcard(),
        wildcard(),
        wildcard(),
        wildcard(),
        wildcard(),
        wildcard(),
        owner,
        wildcard(),
      ))
      Nil
    }
  }
  let owners = registry.count_owners_table()
  case registry.exists(owners) {
    True -> {
      delete_owner(owners, owner)
      Nil
    }
    False -> Nil
  }
}

pub fn claim_owners() -> List(Pid) {
  let owners = registry.count_owners_table()
  case registry.exists(owners) {
    False -> []
    True -> {
      delete_all(owners)
      rows()
      |> list.map(fn(row) { row.owner })
      |> set.from_list
      |> set.to_list
      |> list.filter(fn(owner) { insert_new_owner(owners, #(owner, True)) })
    }
  }
}

pub fn rows() -> List(Row) {
  case registry.exists(registry.connections_table()) {
    True ->
      table_rows(registry.connections_table())
      |> list.map(fn(stored) {
        let #(_, key, guild, region, server, fluxer_voice, owner, version) =
          stored
        Row(key:, guild:, region:, server:, fluxer_voice:, owner:, version:)
      })
    False -> []
  }
}

pub fn total() -> Int {
  list.length(rows())
}

pub fn regions() -> List(#(String, Int)) {
  rows() |> list.map(fn(row) { row.region }) |> tally
}

pub fn servers() -> List(#(String, Int)) {
  rows() |> list.map(fn(row) { row.server }) |> tally
}

fn tally(keys: List(Option(String))) -> List(#(String, Int)) {
  keys
  |> list.fold(dict.new(), fn(acc: Dict(String, Int), key) {
    case key {
      Some(key) ->
        dict.upsert(acc, key, fn(found) { option.unwrap(found, 0) + 1 })
      None -> acc
    }
  })
  |> dict.to_list
}
