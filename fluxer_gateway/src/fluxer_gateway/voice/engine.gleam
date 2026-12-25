// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/id.{type ChannelId, type GuildId, type UserId}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/core/voice_state
import fluxer_gateway/session/payload
import fluxer_gateway/voice/entry.{type Entry}
import gleam/dict.{type Dict}
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode.{type Decoder}
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/string

pub type RoomEngine {
  Empty
  FluxerVoiceRoom
  Other
  Mixed
}

pub type Facts {
  Facts(
    capable: Bool,
    room_engine: RoomEngine,
    room_users: Int,
    room_connections: Int,
    joiner_user_present: Bool,
  )
}

pub type ClientOs {
  Windows
  MacOs
  Linux
  OtherOs
}

pub type VoiceClient {
  VoiceClient(declared: Bool, os: ClientOs)
}

pub type FluxerVoiceGrant {
  FluxerVoiceGrant(
    connection_id: ConnectionId,
    token: String,
    endpoint: String,
    region_id: String,
    server_id: Option(String),
    native_desktop: Bool,
    media_transport: Option(RawJson),
  )
}

pub type Grant {
  Granted(FluxerVoiceGrant)
  Declined(GatewayError)
  NotFluxerVoice
}

pub fn capable(declared: Bool, bot: Bool) -> Bool {
  declared && !bot
}

pub fn capable_entry(value: Entry) -> Bool {
  entry.fluxer_voice_capable(value) || entry.is_fluxer_voice(value)
}

pub fn entry_client(value: Entry) -> VoiceClient {
  VoiceClient(declared: capable_entry(value), os: entry_os(value))
}

pub fn entry_os(value: Entry) -> ClientOs {
  case
    entry.has(value, voice_state.ClientWindows),
    entry.has(value, voice_state.ClientMacOs),
    entry.has(value, voice_state.ClientLinux)
  {
    True, _, _ -> Windows
    _, True, _ -> MacOs
    _, _, True -> Linux
    _, _, _ -> OtherOs
  }
}

pub fn with_client_os(value: Entry, os: ClientOs) -> Entry {
  value
  |> entry.set_flag(voice_state.ClientWindows, os == Windows)
  |> entry.set_flag(voice_state.ClientMacOs, os == MacOs)
  |> entry.set_flag(voice_state.ClientLinux, os == Linux)
}

pub fn room_engine(entries: List(Entry)) -> RoomEngine {
  case entries {
    [] -> Empty
    _ ->
      case
        list.all(entries, entry.is_fluxer_voice),
        list.any(entries, entry.is_fluxer_voice)
      {
        True, _ -> FluxerVoiceRoom
        False, True -> Mixed
        False, False -> Other
      }
  }
}

pub fn stage_engine(
  speakers: List(Entry),
  listening: RoomEngine,
) -> RoomEngine {
  case room_engine(speakers) {
    Empty -> listening
    found -> found
  }
}

pub fn stage_uncapped(engine: RoomEngine) -> Bool {
  engine == FluxerVoiceRoom
}

pub fn camera_capped(engine: RoomEngine) -> Bool {
  case engine {
    FluxerVoiceRoom -> False
    Empty | Other | Mixed -> True
  }
}

pub fn join_decision(
  capable: Bool,
  room: RoomEngine,
) -> Result(Nil, GatewayError) {
  case capable, room {
    True, FluxerVoiceRoom -> Ok(Nil)
    False, FluxerVoiceRoom -> Error(error.VoiceEngineUnsupported)
    _, Mixed -> Error(error.VoiceEngineUnsupported)
    _, Empty | _, Other -> Ok(Nil)
  }
}

pub fn refusal(bot: Bool) -> GatewayError {
  case bot {
    True -> error.VoiceEngineUnsupportedBot
    False -> error.VoiceEngineUnsupported
  }
}

pub fn invariant_violation(entries: List(Entry)) -> Result(Nil, GatewayError) {
  case room_engine(entries) {
    Mixed -> Error(error.VoiceEngineUnsupported)
    _ -> Ok(Nil)
  }
}

pub fn reports_rejection(reason: GatewayError) -> Bool {
  case reason {
    error.VoicePermissionDenied
    | error.VoiceModeratorMissingConnect
    | error.VoiceMemberTimedOut
    | error.VoiceChannelFull
    | error.VoiceConnectionLimitReached
    | error.VoiceUnclaimedAccount
    | error.VoiceAccountVerificationRequired
    | error.VoiceAgeRestricted
    | error.VoiceCameraUserLimit
    | error.VoiceE2eeRequired
    | error.VoiceTokenFailed
    | error.VoiceP2pConsentRequired
    | error.VoiceP2pUnavailable
    | error.VoiceStageFull
    | error.VoiceStageClientUnsupported
    | error.VoiceStageUnavailable
    | error.VoiceEngineUnsupported
    | error.VoiceEngineUnsupportedBot
    | error.VoiceEngineUnavailable
    | error.VoiceNotConfigured -> True
    _ -> False
  }
}

pub opaque type Room {
  Room(
    engine: RoomEngine,
    connections: Int,
    users: Dict(UserId, Int),
    by_connection: Dict(ConnectionId, List(UserId)),
  )
}

pub fn room(entries: List(Entry)) -> Room {
  list.fold(
    entries,
    Room(
      engine: room_engine(entries),
      connections: 0,
      users: dict.new(),
      by_connection: dict.new(),
    ),
    fn(room, value) {
      let user = entry.user(value)
      Room(
        ..room,
        connections: room.connections + 1,
        users: dict.upsert(room.users, user, fn(found) {
          option.unwrap(found, 0) + 1
        }),
        by_connection: dict.upsert(
          room.by_connection,
          entry.connection_id(value),
          fn(found) { [user, ..option.unwrap(found, [])] },
        ),
      )
    },
  )
}

pub fn room_facts(
  room: Room,
  capable: Bool,
  user: UserId,
  exclude: Option(ConnectionId),
) -> Result(Facts, GatewayError) {
  case room.engine {
    Mixed -> Error(error.VoiceEngineUnsupported)
    engine -> {
      let excluded = case exclude {
        Some(connection) ->
          dict.get(room.by_connection, connection) |> result.unwrap([])
        None -> []
      }
      let users = list.fold(excluded, room.users, leave)
      Ok(Facts(
        capable:,
        room_engine: engine,
        room_users: dict.size(users),
        room_connections: room.connections - list.length(excluded),
        joiner_user_present: dict.has_key(users, user),
      ))
    }
  }
}

fn leave(users: Dict(UserId, Int), user: UserId) -> Dict(UserId, Int) {
  case dict.get(users, user) {
    Ok(count) if count > 1 -> dict.insert(users, user, count - 1)
    _ -> dict.delete(users, user)
  }
}

pub fn facts(
  capable: Bool,
  entries: List(Entry),
  user: UserId,
  exclude: Option(ConnectionId),
) -> Result(Facts, GatewayError) {
  room_facts(room(entries), capable, user, exclude)
}

pub fn fact_fields(facts: Facts) -> List(#(String, Json)) {
  [
    #("fluxer_voice_capable", json.bool(facts.capable)),
    #("voice_room_engine", json.string(room_engine_text(facts.room_engine))),
    #("voice_room_users", json.int(facts.room_users)),
    #("voice_room_connections", json.int(facts.room_connections)),
    #("voice_joiner_user_present", json.bool(facts.joiner_user_present)),
  ]
}

pub fn room_engine_text(engine: RoomEngine) -> String {
  case engine {
    Empty -> "empty"
    FluxerVoiceRoom -> "fluxer_voice"
    Other -> "other"
    Mixed -> "mixed"
  }
}

pub fn client_os(os: String) -> ClientOs {
  let os = string.lowercase(os)
  let found = fn(needles) { list.any(needles, string.contains(os, _)) }
  case
    found(["android"]),
    found(["ios", "iphone", "ipad"]),
    found(["mac", "darwin", "os x"]),
    found(["win"]),
    found(["linux", "bsd"])
  {
    True, _, _, _, _ | _, True, _, _, _ -> OtherOs
    _, _, True, _, _ -> MacOs
    _, _, _, True, _ -> Windows
    _, _, _, _, True -> Linux
    _, _, _, _, _ -> OtherOs
  }
}

pub fn voice_client(declared: Bool, os: String) -> VoiceClient {
  VoiceClient(declared:, os: client_os(os))
}

pub fn unknown_client() -> VoiceClient {
  VoiceClient(declared: False, os: OtherOs)
}

pub fn client_os_from_text(text: String) -> Result(ClientOs, Nil) {
  case text {
    "windows" -> Ok(Windows)
    "macos" -> Ok(MacOs)
    "linux" -> Ok(Linux)
    "other" -> Ok(OtherOs)
    _ -> Error(Nil)
  }
}

pub fn client_os_text(os: ClientOs) -> String {
  case os {
    Windows -> "windows"
    MacOs -> "macos"
    Linux -> "linux"
    OtherOs -> "other"
  }
}

pub fn grant_decoder() -> Decoder(Grant) {
  use flag <- decode.optional_field(
    "fluxerVoice",
    None,
    decode.map(decode.dynamic, Some),
  )
  case flag {
    None -> decode.success(NotFluxerVoice)
    Some(value) ->
      case decode.run(value, decode.bool) {
        Ok(True) ->
          decode.one_of(decode.map(granted(), Granted), [
            decode.success(Declined(error.VoiceEngineUnavailable)),
          ])
        Ok(False) -> declined()
        Error(_) -> decode.success(Declined(error.VoiceEngineUnavailable))
      }
  }
}

fn granted() -> Decoder(FluxerVoiceGrant) {
  use connection_id <- decode.field("connectionId", voice_key.decoder())
  use token <- decode.field("token", decode.string)
  use endpoint <- decode.field("endpoint", decode.string)
  use region_id <- decode.field("regionId", decode.string)
  use server_id <- decode.optional_field(
    "serverId",
    None,
    decode.one_of(decode.map(decode.string, Some), [decode.success(None)]),
  )
  use native_desktop <- decode.optional_field(
    "nativeDesktop",
    False,
    decode.one_of(decode.bool, [decode.success(False)]),
  )
  use media_transport <- decode.optional_field(
    "mediaTransport",
    None,
    decode.one_of(media_transport(), [decode.success(None)]),
  )
  decode.success(FluxerVoiceGrant(
    connection_id:,
    token:,
    endpoint:,
    region_id:,
    server_id:,
    native_desktop:,
    media_transport:,
  ))
}

pub fn media_transport() -> Decoder(Option(RawJson)) {
  use _ <- decode.then(decode.dict(decode.string, decode.dynamic))
  use version <- decode.field("v", decode.int)
  use whole <- decode.then(decode.dynamic)
  case version {
    1 -> decode.success(Some(payload.dynamic_to_raw(whole)))
    _ -> decode.success(None)
  }
}

fn declined() -> Decoder(Grant) {
  use reason <- decode.optional_field(
    "declineReason",
    None,
    decode.map(decode.dynamic, Some),
  )
  decode.success(Declined(decline_reason(reason)))
}

fn decline_reason(reason: Option(Dynamic)) -> GatewayError {
  let text = case reason {
    Some(value) -> decode.run(value, decode.string)
    None -> Error([])
  }
  case text {
    Ok("engine_unsupported") -> error.VoiceEngineUnsupported
    Ok("channel_full") -> error.VoiceChannelFull
    Ok("not_configured") -> error.VoiceNotConfigured
    _ -> error.VoiceEngineUnavailable
  }
}

pub fn server_update(
  grant: FluxerVoiceGrant,
  channel: ChannelId,
  guild: Option(GuildId),
) -> RawJson {
  list.flatten([
    [
      #("token", json.string(grant.token)),
      #("guild_id", json.nullable(guild, id.guild_json)),
      #("channel_id", id.channel_json(channel)),
      #("endpoint", json.string(grant.endpoint)),
      #("fluxer_voice", json.bool(True)),
      #("connection_id", voice_key.connection_json(grant.connection_id)),
      #("region_id", json.string(grant.region_id)),
    ],
    case grant.native_desktop {
      True -> [#("native_desktop", json.bool(True))]
      False -> []
    },
    case grant.media_transport {
      Some(transport) -> [#("media_transport", raw_json.to_json(transport))]
      None -> []
    },
  ])
  |> json.object
  |> raw_json.from_json
}

pub fn lost_server_update(
  channel: ChannelId,
  guild: Option(GuildId),
  connection_id: ConnectionId,
) -> RawJson {
  json.object([
    #("token", json.string("")),
    #("guild_id", json.nullable(guild, id.guild_json)),
    #("channel_id", id.channel_json(channel)),
    #("endpoint", json.null()),
    #("fluxer_voice", json.bool(True)),
    #("connection_id", voice_key.connection_json(connection_id)),
  ])
  |> raw_json.from_json
}
