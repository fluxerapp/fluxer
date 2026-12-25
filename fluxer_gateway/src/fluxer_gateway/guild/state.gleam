// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/channel.{type Channel}
import fluxer_gateway/core/guild.{type GuildFacts, type GuildRef} as core_guild
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/member.{type Member} as core_member
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/user as core_user
import fluxer_gateway/guild/data.{type GuildData}
import fluxer_gateway/guild/inbox.{type Control}
import fluxer_gateway/guild/list_pacer
import fluxer_gateway/guild/members.{type MembersTable}
import fluxer_gateway/guild/presence/row as presence_row
import fluxer_gateway/guild/push/dispatch as push_dispatch
import fluxer_gateway/guild/sessions.{type Sessions} as guild_sessions
import fluxer_gateway/guild/sessions/entry
import fluxer_gateway/member_list as ml
import fluxer_gateway/perms
import fluxer_gateway/perms/cutoff
import fluxer_gateway/threads/context.{type Context, Context}
import fluxer_gateway/threads/message.{type ThreadMsg}
import fluxer_gateway/threads/store.{type ThreadStore}
import fluxer_gateway/voice/engine as voice_engine
import fluxer_gateway/voice/guild_handler.{type GuildVoice, type VoiceRequest}
import fluxer_gateway/voice/guild_state
import fluxer_gateway/voice/stage/model.{type StageState} as stage_model
import fluxer_gateway/voice/stage/settings as stage_settings
import gleam/dict.{type Dict}
import gleam/dynamic/decode
import gleam/erlang/process.{type Subject, type Timer}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

const small_guild_members = 250

pub type PermsRepair {
  Intact
  Rebuilt(stale: List(perms.Perms))
  Unrepairable
}

pub opaque type GuildState {
  GuildState(
    self_ref: GuildRef,
    control: Subject(Control),
    data: GuildData,
    members: MembersTable,
    perms: perms.Perms,
    reader: perms.Reader,
    list: ml.MemberList,
    counts: ml.CountsHandle,
    voice: GuildVoice,
    voice_inbox: Subject(VoiceRequest),
    threads: ThreadStore,
    thread_inbox: Subject(ThreadMsg),
    push: push_dispatch.GuildPush,
    sessions: Sessions,
    sync_nonces: Dict(String, Int),
    version: Int,
    public_online: Option(Int),
    list_flush: Option(Timer),
    guild_id_json: raw_json.RawJson,
    repair: PermsRepair,
    pacer: list_pacer.Pacer,
    channel_wires: Option(ChannelWires),
    stage: StageState,
    voice_adults: Dict(Int, Bool),
  )
}

pub type ChannelWires {
  ChannelWires(
    channels: List(Channel),
    patches: Dict(Int, Dict(String, RawJson)),
    rows: Dict(Int, Channel),
    wires: Dict(Int, RawJson),
  )
}

pub fn new(
  self_ref self_ref: GuildRef,
  control control: Subject(Control),
  data data: GuildData,
  members members: MembersTable,
  perms perms: perms.Perms,
  reader reader: perms.Reader,
  list list: ml.MemberList,
  counts counts: ml.CountsHandle,
  voice voice: GuildVoice,
  voice_inbox voice_inbox: Subject(VoiceRequest),
  threads threads: ThreadStore,
  thread_inbox thread_inbox: Subject(ThreadMsg),
  push push: push_dispatch.GuildPush,
  sessions sessions: Sessions,
  pacer pacer: list_pacer.Pacer,
) -> GuildState {
  GuildState(
    self_ref:,
    control:,
    data:,
    members:,
    perms:,
    reader:,
    list:,
    counts:,
    voice:,
    voice_inbox:,
    threads:,
    thread_inbox:,
    push:,
    sessions:,
    sync_nonces: dict.new(),
    version: 1,
    public_online: None,
    list_flush: None,
    guild_id_json: raw_json.from_json(
      id.json(id.guild_id_to_int(core_guild.id(data.facts))),
    ),
    repair: Intact,
    pacer:,
    channel_wires: None,
    stage: stage_model.new(),
    voice_adults: dict.new(),
  )
}

pub fn note_voice_adult(
  state: GuildState,
  user: UserId,
  adult: Option(Bool),
) -> GuildState {
  case adult {
    Some(value) ->
      GuildState(
        ..state,
        voice_adults: dict.insert(
          state.voice_adults,
          id.user_id_to_int(user),
          value,
        ),
      )
    None -> state
  }
}

pub fn voice_adult(state: GuildState, user: UserId) -> Option(Bool) {
  dict.get(state.voice_adults, id.user_id_to_int(user)) |> option.from_result
}

pub fn stage(state: GuildState) -> StageState {
  state.stage
}

pub fn set_stage(state: GuildState, stage: StageState) -> GuildState {
  GuildState(..state, stage:)
}

pub fn max_stage_video_users(state: GuildState) -> Int {
  dict.get(state.data.properties, "max_stage_video_channel_users")
  |> result.try(raw_json.read(_, decode.int))
  |> result.unwrap(stage_settings.default_max_video_users())
}

pub fn stage_participants(state: GuildState, channel: ChannelId) -> Int {
  let listeners = case dict.get(state.stage.audiences, channel) {
    Ok(found) -> dict.size(found.listeners)
    Error(Nil) -> 0
  }
  listeners + list.length(guild_handler.channel_users(state.voice, channel))
}

pub fn stage_uncapped(state: GuildState, channel: ChannelId) -> Bool {
  voice_engine.stage_engine(
    guild_handler.speaker_entries(state.voice, channel),
    stage_model.listening_engine(stage_model.audience(state.stage, channel, 0)),
  )
  |> voice_engine.stage_uncapped
}

pub fn channel_wires(state: GuildState) -> #(GuildState, ChannelWires) {
  let current = state.data
  let found = case state.channel_wires {
    Some(found)
      if found.channels == current.channels
      && found.patches == current.channel_patches
    ->
      ChannelWires(
        ..found,
        channels: current.channels,
        patches: current.channel_patches,
      )
    previous -> {
      let #(rows, wires) =
        list.fold(current.channels, #(dict.new(), dict.new()), fn(acc, row) {
          let key = id.channel_id_to_int(channel.id(row))
          let wire = case previous {
            Some(old) -> reused_wire(old, current, key, row)
            None -> Error(Nil)
          }
          #(
            dict.insert(acc.0, key, row),
            dict.insert(
              acc.1,
              key,
              result.lazy_unwrap(wire, fn() { data.channel_wire(current, row) }),
            ),
          )
        })
      ChannelWires(
        channels: current.channels,
        patches: current.channel_patches,
        rows:,
        wires:,
      )
    }
  }
  #(GuildState(..state, channel_wires: Some(found)), found)
}

fn reused_wire(
  old: ChannelWires,
  current: GuildData,
  key: Int,
  row: Channel,
) -> Result(RawJson, Nil) {
  case dict.get(old.rows, key) {
    Ok(kept) if kept == row ->
      case
        dict.get(old.patches, key) == dict.get(current.channel_patches, key)
      {
        True -> dict.get(old.wires, key)
        False -> Error(Nil)
      }
    _ -> Error(Nil)
  }
}

pub fn pacer(state: GuildState) -> list_pacer.Pacer {
  state.pacer
}

pub fn set_pacer(state: GuildState, pacer: list_pacer.Pacer) -> GuildState {
  GuildState(..state, pacer:)
}

pub fn facts(state: GuildState) -> GuildFacts {
  state.data.facts
}

pub fn member(state: GuildState, user: UserId) -> Option(Member) {
  members.get(state.members, user)
}

pub fn members_table(state: GuildState) -> MembersTable {
  state.members
}

pub fn set_members_table(
  state: GuildState,
  members: MembersTable,
) -> GuildState {
  GuildState(..state, members:)
}

pub fn perms_reader(state: GuildState) -> perms.Reader {
  state.reader
}

pub fn member_list(state: GuildState) -> ml.MemberList {
  state.list
}

pub fn sessions(state: GuildState) -> Sessions {
  state.sessions
}

pub fn set_sessions(state: GuildState, sessions: Sessions) -> GuildState {
  GuildState(..state, sessions:)
}

pub fn sync_nonce(state: GuildState, key: String) -> Int {
  dict.get(state.sync_nonces, key) |> result.unwrap(0)
}

pub fn set_sync_nonce(
  state: GuildState,
  key: String,
  nonce: Int,
) -> GuildState {
  GuildState(..state, sync_nonces: dict.insert(state.sync_nonces, key, nonce))
}

pub fn drop_sync_nonce(state: GuildState, key: String) -> GuildState {
  GuildState(..state, sync_nonces: dict.delete(state.sync_nonces, key))
}

pub fn self_ref(state: GuildState) -> GuildRef {
  state.self_ref
}

pub fn guild_data(state: GuildState) -> GuildData {
  state.data
}

pub fn set_guild_data(state: GuildState, next: GuildData) -> GuildState {
  GuildState(..state, data: next, version: state.version + 1)
}

pub fn replace_guild_data(state: GuildState, next: GuildData) -> GuildState {
  GuildState(..state, data: next)
}

pub fn control(state: GuildState) -> Subject(Control) {
  state.control
}

pub fn perms_handle(state: GuildState) -> perms.Perms {
  state.perms
}

pub fn set_perms(
  state: GuildState,
  perms: perms.Perms,
  reader: perms.Reader,
) -> GuildState {
  GuildState(
    ..state,
    perms:,
    reader:,
    sessions: guild_sessions.clear_groups(state.sessions),
  )
}

pub fn replace_perms(
  state: GuildState,
  perms: perms.Perms,
  reader: perms.Reader,
) -> GuildState {
  let repair = case state.repair {
    Intact -> Rebuilt([state.perms])
    Rebuilt(stale) -> Rebuilt([state.perms, ..stale])
    Unrepairable -> Unrepairable
  }
  GuildState(
    ..set_perms(state, perms, reader),
    repair:,
    version: state.version + 1,
  )
}

pub fn mark_unrepairable(state: GuildState) -> GuildState {
  GuildState(..state, repair: Unrepairable)
}

pub fn repair(state: GuildState) -> PermsRepair {
  state.repair
}

pub fn take_repair(state: GuildState) -> #(GuildState, PermsRepair) {
  case state.repair {
    Unrepairable -> #(state, Unrepairable)
    found -> #(GuildState(..state, repair: Intact), found)
  }
}

pub fn set_member_list(
  state: GuildState,
  list: ml.MemberList,
  counts: ml.CountsHandle,
) -> GuildState {
  GuildState(..state, list:, counts:)
}

pub fn list_flush(state: GuildState) -> Option(Timer) {
  state.list_flush
}

pub fn set_list_flush(state: GuildState, timer: Option(Timer)) -> GuildState {
  GuildState(..state, list_flush: timer)
}

pub fn counts_handle(state: GuildState) -> ml.CountsHandle {
  state.counts
}

pub fn member_count(state: GuildState) -> Int {
  core_guild.member_count(state.data.facts)
}

pub fn online_count(state: GuildState) -> Int {
  ml.counts(state.counts).1
}

pub fn public_online(state: GuildState) -> Int {
  case state.public_online {
    Some(count) -> count
    None -> online_count(state)
  }
}

pub fn set_public_online(state: GuildState, count: Int) -> GuildState {
  GuildState(..state, public_online: Some(count))
}

pub fn voice(state: GuildState) -> GuildVoice {
  state.voice
}

pub fn set_voice(state: GuildState, voice: GuildVoice) -> GuildState {
  GuildState(..state, voice:)
}

pub fn voice_context(
  state: GuildState,
  now_ms: Int,
) -> guild_handler.VoiceContext {
  let table = state.members
  let guild_data = state.data
  let sessions = state.sessions
  guild_handler.VoiceContext(
    facts: state.data.facts,
    reader: state.reader,
    member: fn(user) { members.get(table, user) },
    channel: fn(id) { data.find_channel(guild_data, id) },
    sessions_of: fn(user) {
      guild_sessions.keys_of(sessions, id.user_id_to_int(user))
    },
    adult: voice_adult(state, _),
    self_voice: state.voice_inbox,
    now_ms:,
    stage: guild_state.StageView(
      participants: fn(channel) { stage_participants(state, channel) },
      max_video: max_stage_video_users(state),
      uncapped: fn(channel) { stage_uncapped(state, channel) },
    ),
  )
}

pub fn threads(state: GuildState) -> ThreadStore {
  state.threads
}

pub fn set_threads(state: GuildState, threads: ThreadStore) -> GuildState {
  GuildState(..state, threads:)
}

pub fn voice_inbox(state: GuildState) -> Subject(VoiceRequest) {
  state.voice_inbox
}

pub fn thread_inbox(state: GuildState) -> Subject(ThreadMsg) {
  state.thread_inbox
}

pub fn thread_context(state: GuildState) -> Context {
  let table = state.members
  let guild_data = state.data
  let sessions = state.sessions
  Context(
    guild: core_guild.id(guild_data.facts),
    reader: state.reader,
    member: fn(user) { members.get(table, user) },
    channel: fn(channel_id) { data.find_channel(guild_data, channel_id) },
    channels: guild_data.channels,
    passive: fn(key) {
      guild_sessions.get_key(sessions, key)
      |> option.map(entry.is_passive)
      |> option.unwrap(False)
    },
    small_guild: is_small_guild(state),
    presence: fn(user) {
      let key = id.user_id_to_int(user)
      case guild_sessions.is_connected(sessions, key) {
        False -> None
        True ->
          guild_sessions.presence_row(sessions, key)
          |> option.then(fn(found) {
            case presence_row.is_online(found) {
              True -> Some(raw_json.from_json(presence_row.to_json(found)))
              False -> None
            }
          })
      }
    },
    unavailable_for: fn(user) { is_unavailable_for(state, user) },
    history_cutoff_ms: history_cutoff_ms(guild_data),
    self: state.thread_inbox,
  )
}

fn history_cutoff_ms(guild_data: GuildData) -> Option(Int) {
  use raw <- option.then(data.property(guild_data, "message_history_cutoff"))
  case raw_json.read(raw, cutoff.decoder()) {
    Ok(cutoff.At(ms)) -> Some(ms)
    _ -> None
  }
}

pub fn is_small_guild(state: GuildState) -> Bool {
  core_guild.member_count(state.data.facts) <= small_guild_members
}

pub fn is_unavailable_for(state: GuildState, user: UserId) -> Bool {
  let facts = state.data.facts
  case
    core_guild.is_unavailable(facts),
    core_guild.has_feature(facts, "UNAVAILABLE_FOR_EVERYONE"),
    core_guild.has_feature(facts, "UNAVAILABLE_FOR_EVERYONE_BUT_STAFF")
  {
    True, _, _ -> True
    _, True, _ -> True
    _, _, True -> !is_staff(state, user)
    _, _, _ -> False
  }
}

pub fn is_staff(state: GuildState, user: UserId) -> Bool {
  let from_sessions =
    guild_sessions.entries(state.sessions)
    |> list.find_map(fn(found) {
      case entry.user(found) == user, entry.staff(found) {
        True, Some(staff) -> Ok(staff)
        _, _ -> Error(Nil)
      }
    })
  case from_sessions {
    Ok(staff) -> staff
    Error(Nil) ->
      case member(state, user) {
        Some(found) -> core_user.is_staff(core_member.user(found))
        None -> False
      }
  }
}

pub fn push(state: GuildState) -> push_dispatch.GuildPush {
  state.push
}

pub fn set_push(
  state: GuildState,
  push: push_dispatch.GuildPush,
) -> GuildState {
  GuildState(..state, push:)
}

pub fn push_inputs(state: GuildState) -> push_dispatch.PushInputs {
  let sessions = state.sessions
  push_dispatch.PushInputs(
    facts: state.data.facts,
    reader: state.reader,
    model: perms.model(state.reader),
    list: state.list,
    members: state.members,
    roles: state.data.roles,
    sessions: fn() { guild_sessions.session_refs(sessions) },
    session_refs: guild_sessions.refs_revision(sessions),
    self_ref: state.self_ref,
  )
}

pub fn version(state: GuildState) -> Int {
  state.version
}

pub fn guild_id(state: GuildState) -> id.GuildId {
  core_guild.id(state.data.facts)
}

pub fn guild_id_json(state: GuildState) -> raw_json.RawJson {
  state.guild_id_json
}
