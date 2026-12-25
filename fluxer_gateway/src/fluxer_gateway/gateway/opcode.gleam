// SPDX-License-Identifier: AGPL-3.0-or-later

pub type Opcode {
  Dispatch
  Heartbeat
  Identify
  PresenceUpdate
  VoiceStateUpdate
  Resume
  Reconnect
  RequestGuildMembers
  InvalidSession
  Hello
  HeartbeatAck
  GatewayError
  VoiceSignal
  LazyRequest
  RequestGuildCounts
  RequestChannelMemberCounts
  StreamCreate
  StreamDelete
  StreamWatch
  StreamPing
  StreamSetPaused
  RequestForumUnreads
  RequestSoundboardSounds
  Unknown
}

pub fn from_int(value: Int) -> Opcode {
  case value {
    0 -> Dispatch
    1 -> Heartbeat
    2 -> Identify
    3 -> PresenceUpdate
    4 -> VoiceStateUpdate
    6 -> Resume
    7 -> Reconnect
    8 -> RequestGuildMembers
    9 -> InvalidSession
    10 -> Hello
    11 -> HeartbeatAck
    12 -> GatewayError
    13 -> VoiceSignal
    14 -> LazyRequest
    15 -> RequestGuildCounts
    16 -> RequestChannelMemberCounts
    18 -> StreamCreate
    19 -> StreamDelete
    20 -> StreamWatch
    21 -> StreamPing
    22 -> StreamSetPaused
    28 -> RequestForumUnreads
    31 -> RequestSoundboardSounds
    _ -> Unknown
  }
}

pub fn is_stream(op: Opcode) -> Bool {
  case op {
    StreamCreate | StreamDelete | StreamWatch | StreamPing | StreamSetPaused ->
      True
    _ -> False
  }
}
