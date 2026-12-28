---
# SPDX-License-Identifier: AGPL-3.0-or-later
title: Opcodes and close codes
description: The opcodes the main Gateway sends and accepts, and the close codes and reasons it uses.
---

Every [Gateway payload](/gateway/overview/#gateway-payload) has an opcode, and the [Gateway](/gateway/overview/) ends a connection with a close code.

## Opcodes

| Op | Name | Description |
| --- | --- | --- |
| 0 | Dispatch | Server to client. An event with its name in `t` and a sequence in `s`. A [Rate Limited](/gateway/events/#rate-limited) event for Identify has no `s` |
| 1 | Heartbeat | Both ways. The client sends its last sequence or `null` in `d`. Respond to a server heartbeat at once |
| 2 | Identify | Client to server. Starts a session with an [Identify object](/gateway/commands/#identify) |
| 3 | Presence Update | Client to server. A [Presence Update object](/gateway/commands/#presence-update) |
| 4 | Voice State Update | Client to server. A [Voice State Update object](/gateway/commands/#voice-state-update) |
| 5 | Voice Server Ping | Reserved. The Gateway closes a client that sends it |
| 6 | Resume | Client to server. Restores a session with a [Resume object](/gateway/commands/#resume) |
| 7 | Reconnect | Server to client, with no `d`, before a close with `4000`. Reconnect and [resume](/gateway/commands/#resume), or Identify again when the socket had no session yet |
| 8 | Request Guild Members | Client to server. A [Request Guild Members object](/gateway/commands/#request-guild-members) |
| 9 | Invalid Session | Server to client, always with `d: false`. Start a new session with Identify |
| 10 | Hello | Server to client, with `heartbeat_interval`, as soon as the WebSocket opens |
| 11 | Heartbeat ACK | Server to client, with no `d`, for each accepted heartbeat |
| 12 | Gateway Error | Server to client. A [refused voice join or update](#gateway-error) |
| 13 | Voice Signal | Client to server. A [Voice Signal object](/gateway/commands/#voice-signal) for one other voice connection |
| 14 | Lazy Request | Client to server. A [Lazy Request object](/gateway/commands/#lazy-request) |
| 15 | Request Guild Counts | Client to server. A [Request Guild Counts object](/gateway/commands/#request-guild-counts) |
| 16 | Request Channel Member Counts | Client to server. A [Request Channel Member Counts object](/gateway/commands/#request-channel-member-counts) |
| 18 | Stream Create | Client to server. A [Stream Create object](/gateway/commands/#stream-create) |
| 19 | Stream Delete | Client to server. A [Stream Delete object](/gateway/commands/#stream-delete) |
| 20 | Stream Watch | Client to server. A [Stream Watch object](/gateway/commands/#stream-watch) |
| 21 | Stream Ping | Client to server. A [Stream Ping object](/gateway/commands/#stream-ping) |
| 22 | Stream Set Paused | Client to server. A [Stream Set Paused object](/gateway/commands/#stream-set-paused) |
| 28 | Request Forum Unreads | Client to server. A [Request Forum Unreads object](/gateway/threads/#request-forum-unreads) |
| 31 | Request Soundboard Sounds | Client to server. A [Request Soundboard Sounds object](/gateway/commands/#request-soundboard-sounds) |

Ignore a server opcode that isn't in this table.

## Gateway Error

Opcode `12` tells the session that sent a [Voice State Update](/gateway/commands/#voice-state-update) that Fluxer refused it. It has no `s` or `t`, and the connection stays open.

| Field | Type | Description |
| --- | --- | --- |
| code | string | The refusal code |
| message | string | A readable description for logs |
| fluxer_voice? | boolean | Only sent, as `true`, when the refusal is for the [Fluxer voice server](/voice/#fluxer-voice). Both `VOICE_E2EE_REQUIRED` causes share the code, so use this field to distinguish them |

```json
{
  "op": 12,
  "d": {
    "code": "VOICE_P2P_CONSENT_REQUIRED",
    "message": "This call is peer-to-peer and requires agreement to join"
  }
}
```

A refused voice join or update gets one of these codes. Show the user why it failed.

| Code | Message | Cause |
| --- | --- | --- |
| `VOICE_PERMISSION_DENIED` | Missing voice permissions | The member lacks VIEW_CHANNEL or CONNECT |
| `VOICE_MEMBER_TIMED_OUT` | Voice member is timed out | The member has an active timeout |
| `VOICE_CHANNEL_FULL` | Voice channel is full | The channel is at its `user_limit` (in a room on the [Fluxer voice server](/voice/#fluxer-voice), only for a member without `MOVE_MEMBERS` in it who is no stage moderator), at 25 users while anyone has a camera on in a LiveKit room, the peer-to-peer call is full, or the room on the [Fluxer voice server](/voice/#fluxer-voice) is at the connection or encryption group limit its servers report |
| `VOICE_CONNECTION_LIMIT_REACHED` | Voice connection limit reached | The user has `voice_connection_limit` connections in the channel |
| `VOICE_CAMERA_USER_LIMIT` | Too many users in channel to enable camera | 25 members already have a camera on in a LiveKit room. Rooms on the [Fluxer voice server](/voice/#fluxer-voice) don't refuse a camera and lower video quality instead |
| `VOICE_UNCLAIMED_ACCOUNT` | Claim your account to join voice | An unclaimed account joins a one-on-one call or a voice channel in a guild it doesn't own |
| `VOICE_ACCOUNT_VERIFICATION_REQUIRED` | Confirm an email address to join voice | The instance's `interaction_tier` is `enforced` and the account isn't [verified](/http-api/users/#account-tiers) |
| `VOICE_AGE_RESTRICTED` | You must be 18 or older to join this channel | An account under 18 joins or is moved into a voice or stage channel that is 18+, or any voice or stage channel of an 18+ guild |
| `VOICE_E2EE_REQUIRED` | This voice channel is end-to-end encrypted and requires a client with E2EE support | Voice encryption is on, everyone in the channel is `e2ee_capable`, and the session (not a bot) didn't identify with it |
| `VOICE_E2EE_REQUIRED` | This call uses Fluxer's new voice system, which this app can't join yet | The channel or call is on or starting on the [Fluxer voice server](/voice/#fluxer-voice) and the join didn't send `fluxer_voice: true` |
| `VOICE_ENGINE_UNAVAILABLE` | The new voice system is unavailable right now. Try again shortly. | The join sent `fluxer_voice: true` to a channel or call on or starting on the Fluxer voice server, and no Fluxer voice server can take it right now. [Fluxer voice](/gateway/events/#fluxer-voice) has the join rules |
| `VOICE_NOT_CONFIGURED` | Voice isn't set up on this instance yet. | The call would start on LiveKit, the instance has no LiveKit server, and `enabled` is on in its Fluxer voice configuration. With `enabled` off, such a join fails with `VOICE_TOKEN_FAILED` |
| `VOICE_P2P_CONSENT_REQUIRED` | This call is peer-to-peer and requires agreement to join | The call is peer-to-peer and the join didn't send `p2p: true`. Ask the user, then join again with `p2p: true`, as in [peer-to-peer voice](/gateway/events/#peer-to-peer-voice) |
| `VOICE_P2P_UNAVAILABLE` | Peer-to-peer voice is unavailable for this join | The Gateway declined peer-to-peer for this join |
| `VOICE_P2P_NATIVE_REQUIRED` | This channel connects people directly. Join it from the desktop app. | The voice channel has `rtc_p2p` and runs, or would start, as a direct mesh on the [Fluxer voice server](/voice/#fluxer-voice), and the join doesn't come from a desktop app that can open direct links. See [peer-to-peer channels](/admin-api/fluxer-voice/#peer-to-peer-channels) |
| `VOICE_TOKEN_FAILED` | Failed to obtain voice token | Fluxer couldn't issue a voice token. Try the join again later |
| `STAGE_FULL` | This stage is full | The stage is at its `user_limit` or the instance limit, or the guild's stages are at the instance's audience limit |
| `STAGE_CLIENT_UNSUPPORTED` | Update your app to join stages | The session joined a stage channel without the `STAGE_CHANNELS` [session flag](/gateway/commands/#session-flags) |
| `STAGE_CHANNELS_UNAVAILABLE` | Stage channels aren't available in this community | The guild has `STAGE_CHANNELS_DISABLED` |

Fluxer drops other invalid updates with no Gateway Error, such as an unknown or foreign `connection_id`, a `viewer_stream_keys` entry that doesn't match the update, or a channel or member that doesn't exist.

The connection to a Fluxer voice server is a separate WebSocket with its own opcodes and close codes, which this page doesn't cover.

## Close codes

| Code | Name | Meaning |
| --- | --- | --- |
| 4000 | Unknown error | Opcode 7 came just before it, session creation failed, or the session in Resume did not respond |
| 4001 | Unknown opcode | An undefined or server-only opcode, a payload other than Identify or Resume with no `d`, opcode 28 without [thread access](/gateway/threads/#session-flag) or an object `d`, opcodes 18 to 22 while the instance has Fluxer voice off, or opcode 31 while it has the soundboard off |
| 4002 | Decode error | The payload size, compression, encoding or command fields are invalid |
| 4003 | Not authenticated | A command arrived before Identify or Resume, or no Identify or Resume arrived within one heartbeat interval of Hello |
| 4004 | Authentication failed | The token is invalid, or it doesn't own the session in Resume |
| 4005 | Already authenticated | Identify or Resume arrived while a session was attached, or with no `d` |
| 4007 | Invalid sequence | Heartbeat `d` isn't an integer or `null`, or Resume `seq` is [out of range](#invalid-sequence) |
| 4008 | Rate limited | A connection, payload, source IP or session budget was exceeded |
| 4009 | Session timeout | No heartbeat was accepted within the [heartbeat timeout](/gateway/limits-and-rate-limits/#session-lifecycle) |
| 4010 | Invalid shard | The Identify `shard` isn't a valid `[shard_id, shard_count]` pair<sup>1</sup> |
| 4011 | Sharding required | More than 2,500 guilds belong to one bot session<sup>2</sup> |
| 4012 | Invalid API version | The `v` connection parameter is missing or isn't `1` |

<sup>1</sup> `shard_count` is 1 to 16,384 and `shard_id` is a non-negative integer below it

<sup>2</sup> The Gateway counts guilds after the shard filter. Raise `shard_count` until each shard has at most 2,500.

If the connection had a session, you can [Resume](/gateway/commands/#resume) it for 60,000 ms after a network failure or any close except `1000` and `1001`. A `1000` or `1001` close from the client ends the session right away. Close with another code, such as `4000`, when you plan to resume. When a Resume closes with `4004` or `4007`, the session stays and you can try again. Resume only replays events still in the [replay buffer](/gateway/limits-and-rate-limits/#replay-and-backpressure).

After `4004`, `4010` or `4012`, change the token, shard pair or version before you reconnect.

### Invalid sequence

Heartbeat closes with `4007` only after a session is attached.

Resume closes with `4007` when `seq` is negative, above the last sequence the session dispatched or below the last acknowledged sequence. A `seq` inside those bounds but older than the oldest event in the replay buffer gets opcode 9 with `d: false`, and the session stays available.

## Close reasons

Every close with a 4000-range code has a reason. Branch on the code and log the reason. The reasons below say more than their code. Other codes use the name of the close code as the reason.

| Reason | Code | Cause |
| --- | --- | --- |
| `Failed to start session` | 4000 | Session creation failed for an unclassified reason |
| `Session unavailable` | 4000 | The session did not respond during Resume |
| `Session drain requested; reconnect to continue` | 4000 | Opcode 7 came just before the close |
| `Compression failed: zstd-stream` | 4002 | Hello could not be compressed on a zstd connection |
| `Payload too large` | 4002 | A message is over 16,384 bytes, on the wire or after decompression |
| `Decompression failed` | 4002 | A compressed message could not be decompressed |
| `Decode failed` | 4002 | The payload isn't valid JSON or isn't an object |
| `Invalid payload` | 4002 | The decoded object has no `op` |
| `Invalid identify payload` | 4002 | Identify is missing `token` or `properties`, or has an invalid `properties`, `ignored_events` or `flags`, such as more than 256 `ignored_events` or a negative `flags` |
| `Invalid resume payload` | 4002 | Resume is missing `token`, `session_id` or an integer `seq`, or a field has the wrong type |
| `Invalid presence payload` | 4002 | Presence Update is not an object, has no `status`, or has a non-empty string `status` outside the set |
| `Invalid voice payload` | 4002 | Voice State Update `d` is not an object |
| `Invalid soundboard sounds payload` | 4002 | Request Soundboard Sounds `d` is not an object |
| `Invalid token` | 4004 | The Identify token is not a string of 1 to 256 bytes with at least one visible character, the backend rejects it, or the Resume token doesn't own the session |
| `Too many connections` | 4008 | The source IP has 256 concurrent connections |
| `Rate limited` | 4008 | The WebSocket, session or source IP payload budget was exceeded, or more than 64 commands queued before Ready or Resumed |
| `Too many sessions` | 4008 | The user already has 100 live sessions. Bots have no limit |
| `Session starts rate limited, retry after <N>s` | 4008 | The bot started 6 sessions for this shard in the last 60 seconds. A [Rate Limited](/gateway/events/#rate-limited) event with the exact `retry_after` comes just before the close |
| `Identify rate limited` | 4008 | The source IP sent more than 300 Identify and Resume commands in a 60-second window |
| `Resume rate limited` | 4008 | The same per-IP budget, hit by a Resume |
| `Heartbeat timeout` | 4009 | No heartbeat was accepted within the [heartbeat timeout](/gateway/limits-and-rate-limits/#session-lifecycle) |

The Gateway drops [some over-budget commands](/gateway/commands/), such as Presence Update and Voice Signal, without closing the connection.
