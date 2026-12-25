// SPDX-License-Identifier: AGPL-3.0-or-later

import bouncer_proto/blob
import bouncer_proto/codec_range.{type CodecRange, CodecRange}
import bouncer_proto/key
import bouncer_proto/message.{type MoveId}
import fluxer_gateway/core/channel
import fluxer_gateway/core/guild.{type GuildRequest}
import fluxer_gateway/core/id
import fluxer_gateway/core/member
import fluxer_gateway/core/raw_json
import fluxer_gateway/core/session.{type SessionRef, SessionRef}
import fluxer_gateway/core/voice_key
import fluxer_gateway/core/voice_state
import fluxer_gateway/guild/data.{type GuildData, type Loaded, GuildData, Loaded}
import fluxer_gateway/guild/data/decode as data_decode
import fluxer_gateway/guild/handoff/wire_v4.{
  type GuildBulkV2, type GuildDeltaV3, type GuildTailV4, type SessionV1,
  GuildBulkV2, GuildDeltaV3, GuildDeltaV4, GuildPrecopyV4, GuildTailV4, InboxV1,
  SessionV1,
}
import fluxer_gateway/guild/inbox
import fluxer_gateway/guild/sessions.{type Sessions}
import fluxer_gateway/handoff/codec.{type Codec, type CodecError, Codec}
import fluxer_gateway/threads/store.{type Handoff}
import fluxer_gateway/voice/guild_handler.{type GuildVoice, type VoiceRequest}
import fluxer_gateway/voice/stage/model.{type StageState} as stage_model
import gleam/bit_array
import gleam/dict
import gleam/json
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set

pub const oldest_read = 4

pub const current = 12

pub const precopy_from = 4

pub const engine_voice_from = 5

pub const replace_voice_from = 6

pub const stage_engine_from = 7

pub const orphan_voice_from = 8

pub const soundboard_from = 9

pub const listener_minor_from = 10

pub const move_source_voice_from = 11

pub const stage_moved_from = 12

const soundboard_key = "soundboard_sounds"

pub type Tail {
  Tail(
    loaded: Loaded,
    sessions: List(SessionRef),
    threads: Handoff,
    voice: GuildVoice,
    table: Option(Sessions),
    staged: Option(Staged),
    stage: StagePart,
  )
}

pub type StagePart {
  StageWhole(StageState)
  StageSince(base: StageState, current: StageState)
  StageChanged(stage_model.Changes)
}

pub type Staged {
  Staged(move: MoveId, round: Int, removed: List(Int))
}

pub type Precopy {
  Precopy(loaded: Loaded, stage: StageState)
}

type StageWire {
  StageState(
    instances: dict.Dict(id.ChannelId, stage_model.Instance),
    audiences: dict.Dict(id.ChannelId, stage_model.Audience),
    upserts: dict.Dict(voice_key.ConnectionId, id.ChannelId),
    removes: dict.Dict(voice_key.ConnectionId, id.UserId),
    armed: set.Set(stage_model.Wake),
    loaded: Bool,
    wave: List(stage_model.Leaving),
    closing: set.Set(id.ChannelId),
  )
}

type Moved =
  dict.Dict(voice_key.ConnectionId, stage_model.MovedFrom)

type MovedWire {
  StageMoved(stage: BitArray, moved: Moved)
}

type ChangesWire {
  Changes(
    rest: StageWire,
    upserted: dict.Dict(id.ChannelId, List(stage_model.Listener)),
    removed: dict.Dict(id.ChannelId, List(voice_key.ConnectionId)),
  )
}

fn stage_wire(state: StageState) -> BitArray {
  codec.term_body(stage_to_wire(state))
}

fn changes_wire(found: stage_model.Changes) -> BitArray {
  codec.term_body(Changes(
    rest: stage_to_wire(found.rest),
    upserted: found.upserted,
    removed: found.removed,
  ))
}

fn stage_to_wire(state: StageState) -> StageWire {
  StageState(
    instances: state.instances,
    audiences: state.audiences,
    upserts: state.upserts,
    removes: state.removes,
    armed: state.armed,
    loaded: state.loaded,
    wave: state.wave,
    closing: state.closing,
  )
}

fn stage_of_wire(wire: StageWire) -> StageState {
  stage_model.StageState(
    instances: wire.instances,
    audiences: wire.audiences,
    upserts: wire.upserts,
    removes: wire.removes,
    armed: wire.armed,
    flushed: dict.new(),
    regrants: dict.new(),
    loaded: wire.loaded,
    wave: wire.wave,
    closing: wire.closing,
    moved: dict.new(),
  )
}

fn changes_of_wire(wire: ChangesWire) -> stage_model.Changes {
  stage_model.Changes(
    rest: stage_of_wire(wire.rest),
    upserted: wire.upserted,
    removed: wire.removed,
  )
}

pub fn whole_stage(part: StagePart) -> StageState {
  case part {
    StageWhole(found) | StageSince(current: found, ..) -> found
    StageChanged(found) -> stage_model.apply_changes(stage_model.new(), found)
  }
}

pub type Delta {
  Delta(
    move: MoveId,
    round: Int,
    changed: Loaded,
    removed: List(Int),
    stage: Option(stage_model.Changes),
  )
}

pub type Inbound {
  Public(request: GuildRequest)
  Private(control: inbox.Control)
  VoiceOp(request: VoiceRequest)
}

pub fn range() -> CodecRange {
  range_up_to(current)
}

pub fn range_up_to(newest: Int) -> CodecRange {
  CodecRange(
    ns: key.guild,
    oldest_read: oldest_read,
    max_read: newest,
    max_write: newest,
  )
}

pub fn tail() -> Codec(Tail) {
  tail_with(range())
}

pub fn tail_with(range: CodecRange) -> Codec(Tail) {
  Codec(
    ns: key.guild,
    part: blob.Tail,
    range:,
    encode_body: encode_tail,
    decode_body: decode_tail,
  )
}

fn precopy_range() -> CodecRange {
  CodecRange(
    ns: key.guild,
    oldest_read: precopy_from,
    max_read: current,
    max_write: current,
  )
}

pub fn bulk() -> Codec(Precopy) {
  Codec(
    ns: key.guild,
    part: blob.Tail,
    range: precopy_range(),
    encode_body: fn(value: Precopy, version) {
      case version {
        4 | 5 | 6 | 7 | 8 | 9 | 10 | 11 | 12 ->
          Ok(
            codec.term_body(GuildPrecopyV4(
              bulk: bulk_at(value.loaded, 0, version),
              stage: with_moved(
                stage_wire(stage_for(value.stage, version)),
                value.stage.moved,
                version,
              ),
            )),
          )
        other -> Error(codec.UnwritableVersion(other))
      }
    },
    decode_body: fn(version, body) {
      use GuildPrecopyV4(bulk:, stage:) <- result.try(codec.term_record(
        body,
        "guild_precopy_v4",
        2,
      ))
      use loaded <- result.try(loaded_of(bulk))
      use #(stage, moved) <- result.try(moved_of(stage, version))
      use stage <- result.map(
        codec.term_record(stage, "stage_state", 8)
        |> result.map(fn(wire) {
          put_moved(stage_of(stage_of_wire(wire), version), moved)
        }),
      )
      Precopy(loaded:, stage:)
    },
  )
}

pub fn delta() -> Codec(Delta) {
  Codec(
    ns: key.guild,
    part: blob.Tail,
    range: precopy_range(),
    encode_body: fn(value: Delta, version) {
      case version, value.stage {
        4, stage
        | 5, stage
        | 6, stage
        | 7, stage
        | 8, stage
        | 9, stage
        | 10, stage
        | 11, stage
        | 12, stage
        ->
          Ok(
            codec.term_body(
              GuildDeltaV4(
                delta: delta_record(value, version),
                stage: case stage {
                  Some(found) ->
                    with_moved(
                      changes_wire(changes_for(found, version)),
                      found.rest.moved,
                      version,
                    )
                  None -> <<>>
                },
              ),
            ),
          )
        other, _ -> Error(codec.UnwritableVersion(other))
      }
    },
    decode_body: fn(version, body) {
      use GuildDeltaV4(delta: record, stage:) <- result.try(codec.term_record(
        body,
        "guild_delta_v4",
        2,
      ))
      use stage <- result.try(case stage {
        <<>> -> Ok(None)
        found -> {
          use #(found, moved) <- result.try(moved_of(found, version))
          codec.term_record(found, "changes", 3)
          |> result.map(fn(wire) {
            Some(changes_moved(
              changes_of(changes_of_wire(wire), version),
              moved,
            ))
          })
        }
      })
      delta_of(record, stage)
    },
  )
}

fn delta_record(value: Delta, version: Int) -> GuildDeltaV3 {
  GuildDeltaV3(
    move: value.move,
    round: value.round,
    changed: bulk_at(value.changed, 0, version),
    removed: value.removed,
  )
}

fn delta_of(
  record: GuildDeltaV3,
  stage: Option(stage_model.Changes),
) -> Result(Delta, CodecError) {
  use changed <- result.map(loaded_of(record.changed))
  Delta(
    move: record.move,
    round: record.round,
    changed:,
    removed: record.removed,
    stage:,
  )
}

pub fn inbox() -> Codec(Inbound) {
  inbox_with(range())
}

pub fn inbox_with(range: CodecRange) -> Codec(Inbound) {
  Codec(
    ns: key.guild,
    part: blob.Inbox,
    range:,
    encode_body: fn(value, version) {
      use portable <- result.map(for_peer(value, version))
      codec.term_body(InboxV1(codec.term_body(portable)))
    },
    decode_body: fn(version, body) {
      use InboxV1(message) <- result.try(codec.term_record(body, "inbox_v1", 1))
      use value <- result.try(codec.term_of(message))
      inbound_of(value, version)
    },
  )
}

pub fn for_peer(value: Inbound, version: Int) -> Result(Inbound, CodecError) {
  let replace_only = case value {
    VoiceOp(request) ->
      version < replace_voice_from && guild_handler.needs_replace_epoch(request)
    _ -> False
  }
  let value = case value {
    VoiceOp(request) if version < orphan_voice_from ->
      guild_handler.without_orphans(request)
      |> result.map(VoiceOp)
      |> result.unwrap(value)
    _ -> value
  }
  case value, version >= engine_voice_from {
    _, _ if replace_only -> Error(codec.UnwritableVersion(version))
    VoiceOp(request), False ->
      guild_handler.downgrade_request(request)
      |> result.map(VoiceOp)
      |> result.replace_error(codec.UnwritableVersion(version))
    VoiceOp(request), True if version < move_source_voice_from ->
      Ok(VoiceOp(guild_handler.downgrade_request_v10(request)))
    Private(inbox.VoiceRpc(request)), False ->
      guild_handler.rpc_for_peer(request)
      |> result.map(fn(found) { Private(inbox.VoiceRpc(found)) })
      |> result.replace_error(codec.UnwritableVersion(version))
    Private(inbox.Reload(..)), False -> Error(codec.UnwritableVersion(version))
    _, _ -> Ok(value)
  }
}

fn inbound_of(value: Inbound, version: Int) -> Result(Inbound, CodecError) {
  case value, version >= engine_voice_from {
    VoiceOp(request), False ->
      guild_handler.upgrade_request(request)
      |> result.map(VoiceOp)
      |> result.replace_error(codec.Malformed("guild voice request"))
    VoiceOp(request), True if version < move_source_voice_from ->
      guild_handler.upgrade_request_v10(request)
      |> result.map(VoiceOp)
      |> result.replace_error(codec.Malformed("guild voice request"))
    Private(inbox.VoiceRpc(request)), False ->
      guild_handler.upgrade_request(request)
      |> result.map(fn(found) { Private(inbox.VoiceRpc(found)) })
      |> result.replace_error(codec.Malformed("guild voice rpc"))
    _, _ -> Ok(value)
  }
}

pub fn read_tail(
  version: Int,
  body: BitArray,
) -> Result(GuildTailV4, CodecError) {
  case version {
    4 | 5 | 6 | 7 | 8 | 9 | 10 | 11 | 12 ->
      codec.term_record(body, "guild_tail_v4", 10)
    other -> Error(codec.UnreadableVersion(other))
  }
}

pub fn write_tail(
  record: GuildTailV4,
  version: Int,
) -> Result(BitArray, CodecError) {
  case version {
    4 | 5 | 6 | 7 | 8 | 9 | 10 | 11 | 12 -> Ok(codec.term_body(record))
    other -> Error(codec.UnwritableVersion(other))
  }
}

fn stage_for(state: StageState, version: Int) -> StageState {
  case peer_of(version) {
    Ok(peer) -> stage_model.state_for_peer(state, peer)
    Error(Nil) -> state
  }
}

fn stage_of(state: StageState, version: Int) -> StageState {
  case version >= listener_minor_from {
    True -> state
    False -> stage_model.state_from_peer(state)
  }
}

fn changes_for(
  changes: stage_model.Changes,
  version: Int,
) -> stage_model.Changes {
  case peer_of(version) {
    Ok(peer) -> stage_model.changes_for_peer(changes, peer)
    Error(Nil) -> changes
  }
}

fn peer_of(version: Int) -> Result(stage_model.Peer, Nil) {
  case version >= listener_minor_from, version >= stage_engine_from {
    True, _ -> Error(Nil)
    False, True -> Ok(stage_model.BeforeMinor)
    False, False -> Ok(stage_model.BeforeEngine)
  }
}

fn changes_of(
  changes: stage_model.Changes,
  version: Int,
) -> stage_model.Changes {
  case version >= listener_minor_from {
    True -> changes
    False -> stage_model.changes_from_peer(changes)
  }
}

fn stage_body(value: Tail, version: Int) -> BitArray {
  let stage_channels =
    value.loaded.data.channels
    |> list.filter(channel.is_stage)
    |> list.map(channel.id)
    |> set.from_list
  let speaking =
    guild_handler.issued_states(value.voice)
    |> list.any(fn(state) {
      case voice_state.channel(state) {
        Some(found) -> set.contains(stage_channels, found)
        None -> False
      }
    })
  let current = case value.stage {
    StageWhole(found) | StageSince(current: found, ..) -> Some(found)
    StageChanged(_) -> None
  }
  case value.stage, current {
    _, Some(found) if !speaking ->
      case stage_model.is_quiet(found) {
        True -> <<>>
        False -> stage_bytes(value, version)
      }
    _, _ -> stage_bytes(value, version)
  }
}

fn stage_bytes(value: Tail, version: Int) -> BitArray {
  let #(bytes, moved) = case value.stage, value.staged {
    StageSince(base:, current:), Some(_) -> #(
      changes_wire(changes_for(stage_model.changes(base, current), version)),
      current.moved,
    )
    StageSince(current: found, ..), None | StageWhole(found), _ -> #(
      stage_wire(stage_for(found, version)),
      found.moved,
    )
    StageChanged(found), _ -> #(
      changes_wire(changes_for(found, version)),
      found.rest.moved,
    )
  }
  with_moved(bytes, moved, version)
}

fn with_moved(bytes: BitArray, moved: Moved, version: Int) -> BitArray {
  case version >= stage_moved_from {
    True -> codec.term_body(StageMoved(stage: bytes, moved:))
    False -> bytes
  }
}

fn moved_of(
  body: BitArray,
  version: Int,
) -> Result(#(BitArray, Moved), CodecError) {
  case version >= stage_moved_from {
    True ->
      codec.term_record(body, "stage_moved", 2)
      |> result.map(fn(wire: MovedWire) { #(wire.stage, wire.moved) })
    False -> Ok(#(body, dict.new()))
  }
}

fn put_moved(state: StageState, moved: Moved) -> StageState {
  stage_model.StageState(..state, moved:)
}

fn changes_moved(
  found: stage_model.Changes,
  moved: Moved,
) -> stage_model.Changes {
  stage_model.Changes(..found, rest: put_moved(found.rest, moved))
}

fn encode_tail(value: Tail, version: Int) -> Result(BitArray, CodecError) {
  let state = bulk_at(value.loaded, 0, version)
  let #(loaded, staged) = case value.staged {
    Some(found) -> #(
      None,
      Some(GuildDeltaV3(
        move: found.move,
        round: found.round,
        changed: state,
        removed: found.removed,
      )),
    )
    None -> #(Some(state), None)
  }
  GuildTailV4(
    guild_id: id.guild_id_to_int(data.guild_id(value.loaded.data)),
    event_index: 0,
    loaded:,
    staged:,
    sessions: list.map(value.sessions, session_record),
    threads: codec.term_body(value.threads),
    voice: codec.term_body(voice_for(value.voice, version)),
    delta: [],
    table: case value.table {
      Some(table) -> codec.term_body(table_for(table, version))
      None -> <<>>
    },
    stage: stage_body(value, version),
  )
  |> write_tail(version)
}

fn table_for(table: Sessions, version: Int) -> Sessions {
  case version < soundboard_from {
    True -> sessions.for_peer(table)
    False -> table
  }
}

fn decode_tail(version: Int, body: BitArray) -> Result(Tail, CodecError) {
  use record <- result.try(read_tail(version, body))
  use #(loaded, staged) <- result.try(case record.loaded, record.staged {
    _, Some(found) ->
      loaded_of(found.changed)
      |> result.map(fn(loaded) {
        #(loaded, Some(Staged(found.move, found.round, found.removed)))
      })
    Some(bulk), None ->
      loaded_of(bulk) |> result.map(fn(loaded) { #(loaded, None) })
    None, None -> Error(codec.Malformed("guild tail without state"))
  })
  use sessions <- result.try(list.try_map(record.sessions, session_of))
  use threads <- result.try(codec.term_of(record.threads))
  use voice <- result.try(voice_of(record.voice, version))
  use table <- result.try(case record.table {
    <<>> -> Ok(None)
    body -> codec.term_of(body) |> result.map(Some)
  })
  use stage <- result.map(case record.stage {
    <<>> -> Ok(StageWhole(stage_model.new()))
    body -> {
      use #(body, moved) <- result.try(moved_of(body, version))
      case codec.term_record(body, "changes", 3) {
        Ok(found) ->
          Ok(
            StageChanged(changes_moved(
              changes_of(changes_of_wire(found), version),
              moved,
            )),
          )
        Error(_) ->
          codec.term_record(body, "stage_state", 8)
          |> result.map(fn(wire) {
            StageWhole(put_moved(stage_of(stage_of_wire(wire), version), moved))
          })
      }
    }
  })
  Tail(loaded:, sessions:, threads:, voice:, table:, staged:, stage:)
}

fn voice_for(voice: GuildVoice, version: Int) -> GuildVoice {
  case version >= replace_voice_from, version >= engine_voice_from {
    True, _ if version >= move_source_voice_from -> voice
    True, _ if version >= orphan_voice_from ->
      guild_handler.downgrade_voice_v10(voice)
    True, _ -> guild_handler.downgrade_voice_v7(voice)
    False, True -> guild_handler.downgrade_voice_v4(voice)
    False, False -> guild_handler.downgrade_voice(voice)
  }
}

fn voice_of(body: BitArray, version: Int) -> Result(GuildVoice, CodecError) {
  use voice <- result.try(codec.term_of(body))
  case version >= replace_voice_from, version >= engine_voice_from {
    True, _ if version >= move_source_voice_from -> Ok(voice)
    True, _ if version >= orphan_voice_from ->
      guild_handler.upgrade_voice_v10(voice)
      |> result.replace_error(codec.Malformed("guild voice"))
    True, _ ->
      guild_handler.upgrade_voice_v7(voice)
      |> result.replace_error(codec.Malformed("guild voice"))
    False, True ->
      guild_handler.upgrade_voice_v4(voice)
      |> result.replace_error(codec.Malformed("guild voice"))
    False, False ->
      guild_handler.upgrade_voice(voice)
      |> result.replace_error(codec.Malformed("guild voice"))
  }
}

pub fn bulk_record(loaded: Loaded, event_index: Int) -> GuildBulkV2 {
  bulk_at(loaded, event_index, current)
}

fn bulk_at(loaded: Loaded, event_index: Int, version: Int) -> GuildBulkV2 {
  let guild_data = loaded.data
  GuildBulkV2(
    guild_id: id.guild_id_to_int(data.guild_id(guild_data)),
    event_index:,
    guild: json_bytes(data.properties_json(
      guild_data,
      kept_sounds(guild_data, version),
    )),
    roles: json_bytes(data.roles_json(guild_data)),
    channels: json_bytes(data.channels_json(guild_data, guild_data.channels)),
    emojis: raw_json.to_bits(guild_data.emojis),
    stickers: raw_json.to_bits(guild_data.stickers),
    member_count: guild.member_count(guild_data.facts),
    members: join_array(
      list.map(loaded.members, fn(row) { raw_json.to_bits(member.wire(row)) }),
    ),
  )
}

pub fn loaded_of(record: GuildBulkV2) -> Result(Loaded, CodecError) {
  use guild_id <- result.try(
    id.guild_id(record.guild_id)
    |> result.replace_error(codec.Malformed("guild id")),
  )
  [
    #("guild", data_decode.Whole(record.guild)),
    #("roles", data_decode.Whole(record.roles)),
    #("channels", data_decode.Whole(record.channels)),
    #("emojis", data_decode.Whole(record.emojis)),
    #("stickers", data_decode.Whole(record.stickers)),
    #("members", data_decode.Whole(record.members)),
  ]
  |> dict.from_list
  |> data_decode.collections(guild_id, _)
  |> result.map(fn(loaded) {
    Loaded(
      ..loaded,
      data: data.set_member_count(loaded.data, record.member_count)
        |> arrived_sounds,
    )
  })
  |> result.replace_error(codec.Malformed("guild bulk"))
}

fn kept_sounds(
  guild_data: GuildData,
  version: Int,
) -> List(#(String, json.Json)) {
  case
    version >= soundboard_from,
    raw_json.items(guild_data.soundboard_sounds)
  {
    True, Ok([_, ..]) -> [
      #(soundboard_key, raw_json.to_json(guild_data.soundboard_sounds)),
    ]
    _, _ -> []
  }
}

fn arrived_sounds(guild_data: GuildData) -> GuildData {
  case dict.get(guild_data.properties, soundboard_key) {
    Error(Nil) -> guild_data
    Ok(found) ->
      GuildData(
        ..guild_data,
        properties: dict.delete(guild_data.properties, soundboard_key),
        soundboard_sounds: case raw_json.items(found) {
          Ok(_) -> found
          Error(Nil) -> raw_json.wrap(<<"[]">>)
        },
      )
  }
}

fn session_record(ref: SessionRef) -> SessionV1 {
  SessionV1(
    session_id: session.session_id_to_string(ref.id),
    user_id: id.user_id_to_int(ref.user),
    inbox: ref.inbox,
  )
}

fn session_of(record: SessionV1) -> Result(SessionRef, CodecError) {
  case
    session.session_id_from_string(record.session_id),
    id.user_id(record.user_id)
  {
    Ok(session_id), Ok(user) ->
      Ok(SessionRef(id: session_id, user:, inbox: record.inbox))
    _, _ -> Error(codec.Malformed("session"))
  }
}

fn json_bytes(value: json.Json) -> BitArray {
  value |> json.to_string |> bit_array.from_string
}

fn join_array(rows: List(BitArray)) -> BitArray {
  bit_array.concat([<<"[">>, ..join_rows(rows, [])])
}

fn join_rows(rows: List(BitArray), acc: List(BitArray)) -> List(BitArray) {
  case rows {
    [] -> list.reverse([<<"]">>, ..acc])
    [row] -> list.reverse([<<"]">>, row, ..acc])
    [row, ..rest] -> join_rows(rest, [<<",">>, row, ..acc])
  }
}
