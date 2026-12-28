---
# SPDX-License-Identifier: AGPL-3.0-or-later
title: Fluxer voice connection
description: The signalling, media transport, DAVE and recovery protocol a client uses with the Fluxer voice server.
draft: true
---

This page describes the protocol a client uses with the Fluxer voice server. A call runs on the Fluxer voice server when its community is enrolled or when Fluxer picked the call. Every other call runs on LiveKit, as [Voice](/voice/) describes. [Voice compatibility](/voice/compatibility/) lists the clients that can join a call on the Fluxer voice server.

A connection has three parts, each with its own framing, authentication and error codes.

| Part | Has | Defined in |
| --- | --- | --- |
| Main Gateway | The join, the grant and voice state | [Gateway](/gateway/overview/) |
| Voice signalling | A WebSocket to the Fluxer voice server for setup, roster, speaking, video state and DAVE | This page |
| Media transport | A QUIC or WebTransport connection to the Fluxer voice server for RTP and RTCP | This page |

An opcode or field name that appears on two parts means nothing shared. Voice signalling has its own opcode and close code space, separate from the [main Gateway's](/gateway/opcodes-and-close-codes/).

## Conventions

JSON integers are decimal JSON numbers. IDs are canonical decimal strings with no leading zero. Binary integers are unsigned and big-endian, and byte counts are octets. Example tokens and keys are placeholders.

In field tables, a field name ending in `?` can be absent. A type starting with `?` can be `null`.

A client ignores any unknown field in a server payload, and logs and ignores any unknown server opcode. The server ignores an unknown field in Identify, Resume and Select Protocol. Every other client payload is strict, and the server closes a connection that sends an opcode or a field this page doesn't define there.

## Summary

1. The client sends a [Voice State Update](/gateway/commands/#voice-state-update) with `fluxer_voice: true` on the main Gateway.
2. The main Gateway sends Voice State Update and a Fluxer voice [Voice Server Update](#voice-server-update). They can arrive in either order.
3. The client opens the voice signalling WebSocket at the grant's `endpoint` and sends Identify as soon as it opens. The server sends Hello and then Ready.
4. The client opens the media transport given in Ready and completes Client Setup and Server Setup.
5. The client sends Select Protocol, and the server answers with Session Description. The connection is then established.
6. The server sends the roster, and DAVE builds the MLS group. Media flows once the client has a sender key for the current epoch.

Media never uses WebRTC and there is no SDP. Media to the voice server needs no ICE, STUN or TURN, and only a [direct link](#direct-media) between two apps uses them. The media transport needs UDP. A network that blocks it can't run a call on the Fluxer voice server.

DAVE protocol version 2 is mandatory. It encrypts every audio and video frame before RTP packetization, with keys that only call members have. The Fluxer voice server forwards those frames and can't decrypt them. There is no unencrypted mode and no plaintext silence.

## Joining

### Voice State Update

Join with main Gateway opcode 4 and add `fluxer_voice: true` to show that the client supports this protocol. Every other field is the live [Voice State Update](/gateway/commands/#voice-state-update).

```json
{
  "op": 4,
  "d": {
    "guild_id": "123456789012345678",
    "channel_id": "234567890123456789",
    "connection_id": null,
    "self_mute": false,
    "self_deaf": false,
    "self_video": false,
    "self_stream": false,
    "fluxer_voice": true
  }
}
```

For a DM or group DM call, send `guild_id: null` and the call's `channel_id`. A call must exist first, so create it with [Ring call recipients](/http-api/calls/) unless someone else already started it.

A bot token joins the same way as a user session. A join without `fluxer_voice: true` into a call that runs on the Fluxer voice server is refused. The refusal arrives as a [Gateway Error](/gateway/opcodes-and-close-codes/#gateway-error) with `VOICE_E2EE_REQUIRED` and `fluxer_voice: true`, which sets it apart from the end-to-end encryption refusal on LiveKit. A join the Gateway can't place on any Fluxer voice server gets `VOICE_ENGINE_UNAVAILABLE`. A join into a room that already has the most connections gets `VOICE_CHANNEL_FULL`.

### Voice Server Update

A grant for the Fluxer voice server is a [Voice Server Update](/gateway/events/#voice-server-update) with `fluxer_voice: true`.

```json
{
  "fluxer_voice": true,
  "token": "voice-connect-token",
  "endpoint": "wss://voice.example.com",
  "connection_id": "amber-otter-k3x9",
  "region_id": "eu-central",
  "channel_id": "234567890123456789",
  "guild_id": "123456789012345678"
}
```

| Field | Type | Description |
| --- | --- | --- |
| fluxer_voice | boolean | Always `true`. A grant without it is a LiveKit or peer-to-peer grant |
| token | string | The connect token for Identify and Resume |
| endpoint | string | The absolute `ws://` or `wss://` base URL of the Fluxer voice server. Its path can be empty or a prefix such as `/livekit-default-server-1` |
| connection_id | string | The voice connection the grant is for, 1 to 32 characters of `a` to `z`, `0` to `9` and `-` |
| region_id | string | The region of the room's Fluxer voice server |
| channel_id | snowflake | The channel the grant is for |
| guild_id? | snowflake | The guild of the channel, absent for a call |
| native_desktop?<sup>1</sup> | boolean | Always `true` when present |
| media_transport?<sup>2</sup> | object | `v` (always `1`), `hostname`, `quic_port` and `quic_tls_authentication`, checked like the [media fields](#media-fields) of Ready |

<sup>1</sup> Present only when Fluxer picked this user and platform for the desktop app's native engine. The app uses the native engine only when this field is present and its own checks pass. Otherwise it runs the web engine, which uses the same protocol

<sup>2</sup> Present only when the room's server offers early media. A client can then open the media transport while it opens the signalling WebSocket, as described in [Early Client Setup](#early-client-setup). Ignore an unknown `v`

A new grant comes when the connection opens, moves to another channel or changes region. Each grant starts a new connection generation. Close the old signalling WebSocket and media transport, then connect again with the new grant. A new grant is never a Resume credential.

### The connect token

The token is a signed JWT. It identifies the user, the `connection_id`, the channel, the room and the grants for this connection, and it has a `media_caps` claim with the video limits that apply to this user in this call. A client treats the token as opaque and never parses it. The Fluxer voice server refuses a token without `media_caps`.

| Claim field | Meaning |
| --- | --- |
| screen_max_bitrate_bps | Highest screen share bitrate, in bits per second |
| screen_max_framerate | Highest screen share frame rate |
| screen_max_height | Highest screen share height, used by the client only |
| camera_max_framerate | Highest camera frame rate |
| camera_max_height | Highest camera height, used by the client only |

The API resolves these from the same limits that apply on LiveKit, with the guild of the voice channel. The server grants each video stream the lowest of what the client requests, the `media_caps` value and its own ceiling, and returns the result in Ready.

## Voice signalling WebSocket

### URL and upgrade

Keep the scheme, host and port of `endpoint`. The path is the path of `endpoint` without a trailing `/`, followed by `/voice`. The query is `v=9&encoding=json`, and any query or fragment in `endpoint` is dropped. So `wss://voice.example.com` opens `wss://voice.example.com/voice?v=9&encoding=json`, and `wss://chat.example.com/livekit-default-server-1` opens `wss://chat.example.com/livekit-default-server-1/voice?v=9&encoding=json`. The server takes `v=8` or `v=9` and behaves as version 9 for both, so Identify and Resume always need `channel_id`. `encoding` can be left out, and any other value than `json` is refused. Other query parameters are ignored. The upgrade must use HTTP/1.1.

The server can refuse the upgrade before a WebSocket exists. The response is a status and a plain text reason.

| Status | Body | Description |
| --- | --- | --- |
| 503 | `voice_server_unavailable` | The proxy in front of the server didn't say which address the request came from |
| 429 | `rate_limited` | Too many upgrades from this address. Has `Retry-After: 1` |
| 400 | `unsupported_voice_gateway_transport` | The request didn't use HTTP/1.1 |
| 400 | `unsupported_voice_gateway_version` | The query had no `v`, more than one, a version other than 8 or 9, or an `encoding` other than `json` |
| 429 | `rate_limited` | This address already has 32 sockets that haven't sent Identify yet. Has `Retry-After: 1` |
| 503 | `voice_server_unavailable` | The server has as many sockets awaiting Identify as it accepts. Has `Retry-After: 1` |

The checks run in that order, and the first failure sets the response. Upgrades refill at 20 per second with a burst of 40 per IPv4 address or IPv6 /64.

### Frames

Text frames are UTF-8 JSON with exactly `op` and `d`.

```json
{"op": 8, "d": {"heartbeat_interval": 13750, "v": 9}}
```

A replayable server event also has `seq`, an unsigned 16-bit counter. The first replayable event of a session has `seq` 0, and each later one adds 1 modulo 65,536. Track the last `seq` you applied, and send it in Heartbeat and Resume. Hello, Ready, Session Description, Heartbeat ACK, Resumed and Voice Backend Version replies have no `seq`.

DAVE uses binary frames. A client binary frame is one opcode byte followed by the payload. A server binary frame is a 2-byte `seq`, one opcode byte and the payload. Binary and text events share one `seq` counter.

A WebSocket frame from a client is at most 262,144 bytes, and a bigger frame closes with 4020 `frame_too_large`. Server frames for ops 27, 29 and 30 can be up to 4,194,304 bytes. An op 28 payload can be up to 4,194,303 bytes, and a client sends one that doesn't fit one frame as [op 48 chunks](#chunked-commits). A close reason is at most 123 bytes.

### Session states

A WebSocket starts in `awaiting_identify`. The server sends Hello at once, and a client sends Identify at once, so the two can cross. Hello is still the first frame from the server.

A server accepts a limited number of sockets that haven't sent Identify or Resume. When they are all taken, a new socket can take the place of the oldest one that hasn't sent either, from the address with the most. An address with 4 or fewer, such as a few clients behind one shared address, only gives up a socket that has been open for at least 500 milliseconds. When its sockets are younger, the address with the next most is tried. When the address with the most has no more than the new socket's address would, the new socket can instead take the place of the oldest such socket that has been open for at least 500 milliseconds, from an address with at least as many. The socket it replaces closes with 4015 `voice_server_unavailable`.

| State | Accepted client opcodes | Anything else closes with |
| --- | --- | --- |
| `awaiting_identify` | 0 Identify, 7 Resume and 3 Heartbeat, as text | 4003 |
| `awaiting_select_protocol` | 1 Select Protocol, 3 Heartbeat, 14 Session Update and 16 Voice Backend Version, as text | 4005 for Identify as text, 4020 `invalid_resume_order` for Resume as text, 4020 `invalid_select_protocol_order` for every other opcode and every binary frame |
| attaching | Frames are held until the attach settles, then handled as in `established` | |
| `established` | Text 3, 5, 12, 14, 15, 16, 23, 31 and 32. Binary 26, 28 and 48 | See [Opcodes in the wrong state](#opcodes-in-the-wrong-state) |

After Select Protocol the server asks the room to admit the connection. Admission has 8 seconds, then the server closes with 4015 `voice_server_unavailable`. Settling the attach has 10 more seconds, then it closes with 4009 `attach_settlement_timeout`. The server sends Session Description when the attach settles.

Every state closes the socket for these events.

| Event | Close |
| --- | --- |
| Malformed JSON | 4002 `decode_error` |
| A JSON envelope that isn't exactly `op` and `d` | 4002 `malformed_frame` |
| A text frame whose `op` has no meaning | 4001 `unknown_opcode` |
| A binary frame in `established` whose first byte has no meaning | 4001 with an empty reason |
| More than 200 client operations in one second | 4021 `rate_limited` |
| No valid Heartbeat for two heartbeat intervals | 4009 `session_timeout` |
| No Identify or Resume within 2 seconds of opening | 4009 `first_frame_timeout` |
| No Identify or Resume within 30 seconds of opening | 4003 `identify_timeout` |
| No Select Protocol within 30 seconds of Ready | 4009 `select_protocol_timeout` |

#### Opcodes in the wrong state

In `established` these frames close the socket.

| Frame | Close |
| --- | --- |
| Op 0 Identify | 4005 |
| Op 1 Select Protocol | 4020 `invalid_select_protocol_order` |
| Op 7 Resume | 4020 `invalid_resume_order` |
| Op 21 or 24 as text or binary | 4002 `invalid_dave_frame` |
| Op 27 as binary | 4002 `invalid_dave_proposals` |
| Op 23 as binary | 4002 `invalid_dave_transition_ready` |
| Op 31 as binary | 4002 `invalid_dave_commit_welcome` |
| A binary frame with no opcode byte | 4002 `malformed_binary_frame` |
| Any other server opcode, or a client opcode in the wrong frame kind | 4001, with an empty reason |

| Code | Name | Direction | Description |
| --- | --- | --- | --- |
| 0 | Identify | Client to server | Starts a session with the grant. Text |
| 1 | Select Protocol | Client to server | Confirms the media transport and offers codecs. Text |
| 2 | Ready | Server to client | SSRC assignments, granted video limits and the media transport. Text |
| 3 | Heartbeat | Both | Keeps the socket alive and acknowledges `seq`. From the server, requests a Heartbeat at once. Text |
| 4 | Session Description | Server to client | The selected codecs and the DAVE group of the call. Text |
| 5 | Speaking | Both | The speaking flags of one audio SSRC. Text |
| 6 | Heartbeat ACK | Server to client | Answers each valid Heartbeat. Text |
| 7 | Resume | Client to server | Reattaches a dropped socket to its session. Text |
| 8 | Hello | Server to client | The heartbeat interval, sent first on every socket. Text |
| 9 | Resumed | Server to client | Confirms a Resume, before the replayed events. Text |
| 11 | Clients Connect | Server to client | Connections in the call, at connect and on each join. Text |
| 12 | Video | Both | The video state of one camera or screen source. Text |
| 13 | Client Disconnect | Server to client | One connection left the call. Text |
| 14 | Session Update | Both | The client's codecs, or the server's codec choice for this sender. Text |
| 15 | Media Sink Wants | Both | Which video layers a receiver requests, or the demand a publisher has. Text |
| 16 | Voice Backend Version | Both | Requests and returns the server build. Text |
| 18 | Client Flags | Server to client | The voice flags of one connection, always `0`. Text |
| 19 | Speed Test | Server to client | Reserved. The Fluxer voice server never sends it |
| 20 | Client Platform | Server to client | Whether one connection is a desktop or a mobile client. Text |
| 21 | DAVE Prepare Transition | Server to client | A downgrade to DAVE version 0 is coming. The Fluxer voice server never sends it. Text |
| 22 | DAVE Execute Transition | Server to client | Switch to a prepared epoch. Text |
| 23 | DAVE Transition Ready | Client to server | The client applied a commit or welcome. Text |
| 24 | DAVE Prepare Epoch | Server to client | A new MLS epoch is being prepared. Text |
| 25 | MLS External Sender Package | Server to client | The external sender to pin. Binary |
| 26 | MLS Key Package | Client to server | A fresh key package for this connection. Binary |
| 27 | MLS Proposals | Server to client | Add and remove proposals for a transition, or a revoke of some of them. Binary |
| 28 | MLS Commit Welcome | Client to server | A commit and an optional welcome. Binary |
| 29 | MLS Announce Commit | Server to client | The accepted commit, for existing members. Binary |
| 30 | MLS Welcome | Server to client | The accepted welcome, for new members. Binary |
| 31 | MLS Invalid Commit Welcome | Client to server | The client couldn't apply a commit or welcome. Text |
| 32 | No Route | Client to server | The client can't reach the media transport. Text |
| 39 | Media Limits | Server to client | The quality limits of your camera, screen share and audio, with the reason. Text |
| 40 | Media Limits ACK | Client to server | What your encoders applied after a Media Limits. Text |
| 41 | Media Receive Report | Client to server | The decoded size and frame rate of layers you receive, while Media Limits requests them. Text |
| 42 | Move | Server to client | Your connection is moving to another voice server, or a move was cancelled. Text |
| 43 | Move Status | Client to server | How far your side of a move has got. Text |
| 44 | Move Switch | Server to client | Signalling or received video now comes from the other path. Text |
| 45 | Move Tracks | Client to server | Received video tracks for the new server to take over. Text |
| 46 | Media Sink State | Server to client | Which of the video you selected is forwarded and which is paused to fit what you can receive. Text |
| 47 | Audio DTX | Server to client | Whether you may stop sending audio packets during silence, as `{"enabled": true}`. Text |
| 48 | MLS Commit Welcome Chunk | Client to server | One part of an op 28 payload that doesn't fit one frame. Binary |

Opcodes 10, 17, 21 and 36 have no meaning, and nothing above 48 is assigned. Ops 39 to 41 exist only in a session that negotiated [quality limits](#quality-limits), and op 46 only when that negotiation settled on revision 2. Ops 42 to 45 exist only in a session that negotiated [moves](#moving-between-servers). Op 47 exists only in a session whose Identify `features` lists `audio.dtx.v1`. Without the negotiation, the client opcodes among them close with 4001 like any other unknown opcode.

### Hello and Heartbeat

Hello is the first frame on every socket.

| Field | Type | Description |
| --- | --- | --- |
| heartbeat_interval | integer | The interval in milliseconds, 13,750 today. Use the value you get |
| v | integer | Always `9` |

Send the first Heartbeat right away, then at least once per interval. The server can request a Heartbeat at any time with op 3 and `d: null`. Answer it at once with a normal Heartbeat and keep your interval as it was. A request before Hello can be ignored.

```json
{"op": 3, "d": {"t": 1784633700123, "seq_ack": 42}}
```

| Field | Type | Description |
| --- | --- | --- |
| t | integer | A nonce from 0 to 2^53 - 1 |
| seq_ack | integer | The last `seq` you applied, or `-1` before the first one |

The server answers with Heartbeat ACK, which echoes `t`. A Heartbeat with other fields or a `seq_ack` outside -1 to 65,535 closes with 4020 `bad_request`. Two intervals and 5 seconds without a valid Heartbeat close with 4009 `session_timeout`, so a client that counts two missed Heartbeat ACKs always detects it first. A socket with no traffic for 60 seconds is closed.

### Identify

Send Identify as a text frame as soon as the socket opens. Don't wait for Hello.

```json
{
  "op": 0,
  "d": {
    "server_id": "123456789012345678",
    "channel_id": "234567890123456789",
    "user_id": "345678901234567890",
    "session_id": "amber-otter-k3x9",
    "token": "voice-connect-token",
    "video": true,
    "streams": [
      {"type": "video", "rid": "100", "quality": 100, "active": true, "max_bitrate": 2500000, "max_framerate": 30},
      {"type": "screen", "rid": "s100", "quality": 100, "active": false, "max_bitrate": 9000000, "max_framerate": 60}
    ],
    "max_dave_protocol_version": 2
  }
}
```

| Field | Type | Description |
| --- | --- | --- |
| server_id | snowflake or string | The guild ID, the channel ID for a DM or group DM call, or the stream key on a [stream connection](#stream-connections) |
| channel_id | snowflake | The voice channel of the grant |
| user_id | snowflake | Your user ID |
| session_id | string | The grant's `connection_id` |
| token | string | The grant's `token` |
| video? | boolean | Whether the connection can publish video, `false` when absent |
| streams? | array[[stream offer](#stream-offer-object) object] | The camera and screen layers you offer to publish, up to 16, none when absent |
| max_dave_protocol_version? | integer | The highest DAVE version you support, `0` when absent. The server picks 2 |
| engine?<sup>1</sup> | string | `native` from the desktop app's native engine only |
| qos_limits?<sup>3</sup> | integer | The highest [quality limits](#quality-limits) revision you support, 1 to 4294967295. The server answers in Ready with the lower of this and its own, `2` today |
| early_media?<sup>2</sup> | object | `{"v": 1, "binding": "<base64 of 32 bytes>"}`, the binding of this session's [Early Client Setup](#early-client-setup) |

These are the Identify fields. The server reads the kind of connection from the token, so Identify has no kind field. `session_id` is the Fluxer `connection_id`, because one user can have more than one voice connection. `engine`, `qos_limits`, `early_media`, and `migrate` and `move` from [moving between servers](#moving-between-servers), are Fluxer extensions next to the reference fields.

<sup>1</sup> The server uses `engine` to count connections by client type in its metrics. It never changes what the connection can do, and the server ignores an unknown value

<sup>2</sup> Send it only in the first Identify of a session that sent Early Client Setup. Once a socket has opened and sent it, a later fresh handshake leaves it out and opens the media transport with the connect token from Ready. The server ignores another `v`. A `v: 1` object with other fields or a binding that isn't 32 bytes closes with 4002 `invalid_identify_payload`

<sup>3</sup> Send it only when the connect token has a `qos` claim, which the API adds only for a voice server that supports quality limits

Identify needs `server_id`, `channel_id`, `user_id`, `session_id` and `token`. A missing one closes with 4002 `invalid_identify_payload`. The server ignores unknown fields.

| Failure | Close |
| --- | --- |
| A token that is empty, not a string or longer than 4,096 bytes | 4004 `missing_token` |
| A token the server can't verify | 4004 |
| `server_id`, `channel_id`, `user_id` or `session_id` doesn't match the token | 4004 |
| `server_id` empty, or neither a snowflake nor a stream key | 4002 `missing_server_id` or `invalid_server_id` |
| `user_id` empty or not a snowflake | 4002 `missing_user_id` or `invalid_user_id` |
| `session_id` empty or outside its grammar | 4002 `missing_session_id` or `invalid_session_id` |
| `channel_id` empty or not a snowflake | 4002 `invalid_channel_id` |
| `video`, `streams` or `max_dave_protocol_version` of the wrong type, or a bad stream offer | 4002 `invalid_identify_payload` |
| `max_dave_protocol_version` absent or `0` for a room with end-to-end encryption. Stage rooms take `0` | 4017 `invalid_dave_version` |
| The room has the most connections it accepts | 4006 `room_full` |
| The room's server is at its session limit | 4015 `node_full` |
| The server is draining and doesn't host this room | 4015 `voice_server_draining` |
| The server is full and doesn't host this room | 4015 `voice_server_unavailable` |

A second Identify with the same `user_id` and `session_id` replaces the first connection, even with the same token while the old socket is still open. The newest connection stays and the old socket closes with 4014. The replacement counts once against the room limit. Other members see no op 13 and no op 11 for it. They get op 12 for the camera with the new connection's SSRCs and op 5 with the new microphone SSRC and `speaking` 0, and they rebind that connection to the new SSRCs. A camera sent over this way is cleared with another op 12 when the new connection sends no camera op 12 within 20 seconds.

#### Stream offer object

| Field | Type | Description |
| --- | --- | --- |
| type | string | `video` for a camera layer, `screen` for a screen share layer. The `test` type for a speed test is refused, since the server has no speed test stream |
| rid | string | The RTP stream ID, 1 to 8 bytes |
| quality? | integer | A rank from 0 to 100, `0` when absent |
| active? | boolean | Whether the layer starts active, `false` when absent |
| max_bitrate? | integer | The bitrate you request, 1 to 100,000,000 bits per second. Absent requests the most the server grants |
| max_framerate?<sup>1</sup> | integer | The frame rate you request, 1 to 60 for a camera, 1 to 120 for a screen share. Absent requests the most the source allows |

<sup>1</sup> An offer above the granted rate is lowered in Ready, never refused for that reason

These are the stream fields. The server also takes and ignores `max_resolution`, `ssrc` and `rtx_ssrc` in an offer. Each source has at most 4 layers, and a `rid` can't repeat anywhere in one Identify, even across camera and screen. Use a separate set of names for each source, such as `100`, `50` and `25` for the camera and `s100` for the screen. The `rid` `b` marks the camera backup layer (see Session Update). It is refused on a screen offer and as the only camera offer. A bad offer closes with 4002 `invalid_identify_payload`.

### Ready

```json
{
  "op": 2,
  "d": {
    "ssrc": 424242,
    "ip": "voice.example.com",
    "port": 4433,
    "modes": ["aead_quic_tls13"],
    "experiments": [],
    "streams": [
      {
        "type": "video",
        "source": "camera",
        "rid": "100",
        "ssrc": 424244,
        "rtx_ssrc": 424245,
        "quality": 100,
        "active": true,
        "max_bitrate": 2500000,
        "max_framerate": 30,
        "max_resolution": {"type": "fixed", "width": 1280, "height": 720}
      }
    ],
    "media_capabilities": 62,
    "connect_token": "AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA=",
    "quic_tls_authentication": {"mode": "web_pki"}
  }
}
```

| Field | Type | Description |
| --- | --- | --- |
| ssrc | integer | The microphone SSRC |
| ip | string | The media host, an IP address or a host name |
| port | integer | The UDP port of the media transport |
| modes | array[string] | Always `["aead_quic_tls13"]` |
| experiments | array[string] | Always empty |
| streams | array[[stream assignment](#stream-assignment-object) object] | One entry per accepted offer |
| media_capabilities | integer | The [capability](#capabilities) mask, `62` today |
| connect_token<sup>1</sup> | string | Base64 of 32 bytes, used in Client Setup |
| quic_tls_authentication | [QUIC TLS authentication](#quic-tls-authentication-object) object | How to check the server certificate |
| hostname? | string | The TLS server name, present only when it differs from `ip` |
| qos_limits? | integer | The [quality limits](#quality-limits) revision both sides support, the lower of your offer and the server's |

<sup>1</sup> Valid for 60 seconds. A client that waits longer before it opens the media transport needs a new grant

The first six fields are the standard Ready fields. The others are Fluxer extensions, and `migrate` and `move` join them when [moves](#moving-between-servers) are negotiated. Ready never has `dave_protocol_version` or `media_session_id`. Session Description has them. `qos_limits` appears only when Identify offered it, and then every stream assignment also has `max_pixels` and `max_long_edge`.

#### Media fields

`ip`, `port`, `hostname`, `connect_token` and `quic_tls_authentication` name the media transport. Open it at `hostname`, or at `ip` when there is no `hostname`, on `port`.

An offer for a source the connection may not publish gets no assignment. A voice connection publishes only its camera, so its `screen` offers get no assignment, except in a call that can go [direct](#direct-media), see [Video](#video). Otherwise a screen share is a [stream connection](#stream-connections) of its own.

#### Stream assignment object

| Field | Type | Description |
| --- | --- | --- |
| type | string | Always `video`, for a camera and a screen layer alike |
| source | string | `camera` or `screen` |
| rid | string | The `rid` of the offer |
| ssrc | integer | The primary SSRC of the layer |
| rtx_ssrc | integer | The retransmission SSRC of the layer |
| quality | integer | The `quality` of the offer |
| active | boolean | The `active` value of the offer, or `false` for a layer the current quality limits leave out |
| max_bitrate | integer | The granted bitrate in bits per second, never above what you asked for |
| max_framerate | integer | The granted frame rate, never above what you asked for |
| max_resolution | object | `{"type": "fixed", "width": <long edge>, "height": <height>}`, the granted 16:9 size in pixels, as a stream resolution object |
| max_pixels? | integer | The granted width times height, present only with `qos_limits`. A portrait or ultrawide capture of the same area fits |
| max_long_edge? | integer | The granted longer edge in pixels, present only with `qos_limits` |

A layer keeps its SSRCs for the life of the media connection. You can encode below its limits at any time without reporting it. When the quality limits leave a layer out, for example because a cap leaves too little bitrate for the top layer, the layer is still assigned, with `active` set to `false` and a bitrate of 40,000 bits per second. Don't send it until op 39 makes it active. A connection that did not negotiate quality limits can leave it out of op 12. Grants never go above an offer, so a connection that negotiates quality limits should offer the most each layer can send, not the limits in its claim today, or a later raise can't take effect. The server meters each layer against its current limits and drops whole frames above them. The camera ceiling depends on whether a `qos` claim applies to the connection and on the mode the server runs [quality limits](#quality-limits) in. How the limits change and how size is judged depend on whether the connection negotiated quality limits.

When no `qos` claim applies to the connection, neither one the connect token has nor one Fluxer pushed to the server for it, or the server runs [quality limits](#quality-limits) in `off` or `observe` mode, the server ceilings are 4,000,000 bits per second and 60 frames per second for a camera, and 50,000,000 bits per second and 120 frames per second for a screen share. An operator can lower them, or raise the bitrate ceilings, and when `FLUXER_VOICE_SERVER_VIDEO_CEILING_CAMERA_BITRATE_BPS` is set the camera ceiling is that value. Most users get less, through `media_caps`. In `observe` mode the server only measures.

When a `qos` claim applies to the connection, one the connect token has or one Fluxer pushed to the server for it, and the server applies [quality limits](#quality-limits) in `hint` or `enforce` mode, the server ceilings are 8,000,000 bits per second and 60 frames per second for a camera, and 50,000,000 bits per second and 120 frames per second for a screen share. This applies whether or not Identify sent `qos_limits`, so an older client that leaves it out gets the same ceilings. An operator can lower these, or set a different camera ceiling with `FLUXER_VOICE_SERVER_VIDEO_CEILING_CAMERA_BITRATE_BPS`. Most users get less, through the claim.

Without negotiated quality limits, the granted limits are fixed for the connection, and going above them needs a new connection. Size is judged leniently: a layer is too large only when it is both taller than the `max_resolution` height and has more pixels than a 16:9 frame of that height. The server then stops forwarding the top layer of a source with several layers, and never pauses a source with one layer for its size.

With negotiated quality limits, op 39 can raise or lower the limits of each layer during the call, so follow the latest one. The server reads the size of each frame from the parts DAVE leaves in the clear. When a layer is more than 5 percent over `max_pixels` or `max_long_edge`, the server stops forwarding the top layer of the source, or pauses the source when it has only one layer.

#### QUIC TLS authentication object

| Field | Type | Description |
| --- | --- | --- |
| mode | string | `web_pki` or `certificate_hash` |
| leaf_certificate_sha256s? | array[string] | One or two SHA-256 hashes as 64 lowercase hex characters, present only for `certificate_hash` |

With `web_pki`, validate the certificate chain against the system trust roots and check that it covers the TLS server name, `hostname` or else `ip`. With `certificate_hash`, the SHA-256 of the DER leaf certificate must equal one of the listed hashes. Two hashes appear while the server rotates its certificate, and either one is fine.

Never disable verification, never trust the hash as a root, and never retry with the other mode after a failure.

## Media transport

### Opening it

Browsers open WebTransport at `https://{hostname}:{quic_port}/` with ALPN `h3`. Native clients can open QUIC with ALPN `flx-voice-1`. Both use TLS 1.3, the same control stream, the same datagrams and the same connect token. WebTransport needs a secure context, so a page served over plain `http:` from a remote host can't open it.

The transport must support unreliable datagrams with room for at least 1,024 bytes. A datagram is at most 1,150 bytes, including its kind byte. Setup and authentication each have 5 seconds.

The server accepts at most 32 handshakes per second from one address and at most 1,024 pending handshakes. Above 256 handshakes per second in total it sends a QUIC Retry. A refused handshake gets a Retry or no answer, so treat a handshake that doesn't finish in time as a temporary failure and back off.

### Control stream

The client opens one bidirectional stream. Each control frame is a QUIC variable-length integer with the body length, then the body. The body is a kind byte and its fields, and it's at most 4,096 bytes.

Client Setup comes first.

| Body offset | Width | Field | Description |
| --- | --- | --- | --- |
| 0 | 1 byte | kind | `0x04` |
| 1 | variable | capabilities | The offered capability mask |
| after capabilities | variable | connect_token_length | Always 32 |
| after the length | 32 bytes | connect_token | The decoded `connect_token` from Ready |

The server answers with Server Setup.

| Body offset | Width | Field | Description |
| --- | --- | --- | --- |
| 0 | 1 byte | kind | `0x05` |
| 1 | variable | capabilities | The selected capability mask |

Reject a second Server Setup, a missing required capability or a capability you didn't offer.

#### Early Client Setup

When the voice server update has `media_transport`, the client can open the media transport to it before Ready and send Early Client Setup in place of Client Setup.

| Body offset | Width | Field | Description |
| --- | --- | --- | --- |
| 0 | 1 byte | kind | `0x06` |
| 1 | variable | capabilities | The offered capability mask |
| after capabilities | 32 bytes | binding | Fresh random bytes for this session, sent again in Identify's `early_media` |
| after the binding | variable | voice_token_length | 1 to 3,072 |
| after the length | voice_token_length bytes | voice_token | The `token` from the voice server update |

The server checks the token as Identify does and keeps the connection open for up to 4 seconds until an Identify with the same token and binding arrives. It then answers with Server Setup and the connection has that session, so the connect token from Ready isn't sent on it. Each token gets one early connection, and the server accepts at most 4 from one address. A refused or expired early connection closes with 2 Unknown Token. Open the media transport again with Client Setup and the connect token from Ready in that case, or when Ready returns another hostname or QUIC port.

#### Capabilities

| Value | Name | Description |
| --- | --- | --- |
| 1 &lt;&lt; 1 | `RELIABLE_KEYFRAME_STREAM` | Keyframes over reliable streams, and keyframe requests |
| 1 &lt;&lt; 2 | `RFC6464_AUDIO_LEVEL` | The RFC 6464 audio level RTP extension |
| 1 &lt;&lt; 3 | `RFC2198_AUDIO_RED` | RFC 2198 redundant audio |
| 1 &lt;&lt; 4 | `DOWNLINK_PROBES` | The server may send [downlink probes](#downlink-probes) |
| 1 &lt;&lt; 5 | `VIDEO_FEC` | Both sides may send [video FEC](#video-fec) |

The first three are required. A client that offers all five gets `62` in Server Setup, and one that offers only the required three gets `14`.

### Datagrams

| Kind | Value | Rest of the datagram |
| --- | --- | --- |
| Media RTP | `0x00` | One RTP packet |
| RTX RTP | `0x01` | One retransmission RTP packet |
| RTCP | `0x02` | One RTCP compound packet |
| Video FEC | `0x04` | One FEC RTP packet, only with `VIDEO_FEC` selected |

Datagrams are unreliable and unordered. An empty, malformed, oversized or unknown datagram is dropped and counted against an untrusted budget of 256 packets or 524,288 bytes per second.

### Keyframe streams and requests

A keyframe travels on its own unidirectional stream.

| Offset | Width | Field | Description |
| --- | --- | --- | --- |
| 0 | 1 byte | kind | `0x03` |
| 1 | 4 bytes | ssrc | The primary SSRC |
| 5 | variable | group_id | The RTP timestamp of the frame |
| after group_id | variable, repeated | rtp_packet_length | The length of the next packet |
| after each length | 1 to 1,149 bytes | rtp_packet | One RTP packet |

A stream contains at most 4,121 packets and 4,768,010 bytes.

A receiver requests a keyframe on the control stream with kind `0x03` and a 4-byte SSRC. The server forwards at most 60 requests per second from one connection. It drops and counts the rest and keeps the connection open. Clients send at most one request per remote video every 500 milliseconds.

### QUIC close codes

The server and the client use the same application code numbers with different meanings, so read a code together with the side that closed. The reason is for diagnostics only.

Codes the server closes with:

| Application code | Name | Reasons | Description |
| --- | --- | --- | --- |
| 0 | Shutdown | `link closed`, `shutdown`, `voice sfu shutdown` | The server is shutting down |
| 1 | Setup Failed | `authentication timeout`, `control stream closed before client setup`, `control stream timed out before client setup`, `control transport failed before client setup`, `datagram transport too small`, `link alpn refused`, `link handshake timed out`, `link not announced`, `link refused`, `links not offered`, `malformed client setup frame`, `media capability mismatch`, `unsupported application protocol` | Setup or authentication failed |
| 2 | Unknown Token | `early media binding mismatch`, `early media capacity exhausted`, `early media not offered`, `early media token already used`, `early media token refused`, `early media was not bound in time`, `stale voice transport`, `unknown connect token` | The connect token or early media token doesn't match a current connection |
| 3 | Control Failed | `control stream closed`, `control stream timed out`, `control transport failed`, `malformed control message`, `unexpected control message`, `unnegotiated keyframe request`, `unnegotiated keyframe stream`, `voice worker unavailable` | The control stream broke its rules or the media service stopped |
| 4 | Untrusted Media | `malformed media rate exceeded`, `rtp kind mismatch rate exceeded`, `unknown datagram kind rate exceeded`, `unknown ssrc rate exceeded` | Untrusted media went over its budget |
| 5 | Overload | `link queue full`, `voice session capacity overloaded` | The server can't accept another media session |
| 7 | Circuit Breaker | `media circuit breaker` | No transport-wide congestion control feedback arrived for 5 seconds while the server sent media, or more than half of the media was lost for 10 seconds (RFC 8083) |

Codes the client closes with:

| Application code | Name | Description |
| --- | --- | --- |
| 0 | Leave | The user left the call, or the call ended normally |
| 1 | Protocol Violation | The server broke the media protocol |
| 2 | Media Unreachable | The media transport never became ready |
| 3 | Control Ended | The server closed the control stream |
| 4 | Transport Failure | The connection timed out, failed, or lost its datagram support, or its media circuit breaker tripped: no transport-wide congestion control feedback for 5 seconds while it sent media, or more than half of its media lost for 10 seconds (RFC 8083) |

The server reads client codes for diagnostics only. Code 6, Peer refused, with `peer is not admitted to this voice session`, is reserved for media links between voice servers. Neither a client nor the server sends it on a client connection.

A media transport close ends that media generation. The signalling socket then closes with 4006, and the client starts over from a new main Gateway grant.

## Select Protocol and Session Description

Send Select Protocol after Server Setup, with the mode `aead_quic_tls13`.

```json
{
  "op": 1,
  "d": {
    "protocol": "quic",
    "data": {"address": "voice.example.com", "port": 4433, "mode": "aead_quic_tls13"},
    "codecs": [
      {"name": "opus", "type": "audio", "priority": 1000, "payload_type": 120},
      {"name": "AV1", "type": "video", "priority": 1000, "payload_type": 101, "rtx_payload_type": 102},
      {"name": "H264", "type": "video", "priority": 2000, "payload_type": 105, "rtx_payload_type": 106},
      {"name": "VP8", "type": "video", "priority": 3000, "payload_type": 107, "rtx_payload_type": 108}
    ]
  }
}
```

| Field | Type | Description |
| --- | --- | --- |
| protocol | string | Always `quic` |
| data | object | `address` (1 to 253 bytes), `port` (1 to 65535) and `mode` (`aead_quic_tls13`) |
| codecs? | array[[codec](#codec-object) object] | 1 to 6 codecs. When absent, the server takes Opus on payload type 120 and no video codec |
| rtc_connection_id? | string | Taken and ignored |
| experiments? | array[string] | Taken and ignored |

`protocol: "quic"` and `mode: "aead_quic_tls13"` are Fluxer values in the standard fields, because the media transport is QUIC with TLS 1.3 instead of RTP over UDP. In the standard protocol, `address` and `port` are the client's own address found by IP discovery. The QUIC client dials the server, so the server checks only their types and doesn't use them. Sending Ready `ip` and `port` is fine. The server ignores other unknown fields, in `data` too.

| Failure | Close |
| --- | --- |
| A payload without `protocol` or `data`, a `data` without a valid `address`, `port` or `mode`, or bad codecs | 4002 `invalid_select_protocol_payload` |
| A `protocol` other than `quic` | 4012 |
| A `mode` other than `aead_quic_tls13` | 4016 |

#### Codec object

| Field | Type | Description |
| --- | --- | --- |
| name | string | `opus` for audio. `AV1`, `H265`, `H264`, `VP8` or `VP9` for video |
| type | string | `audio` or `video`. Only `opus` is audio |
| priority<sup>1</sup> | integer | `1000` for `opus`. For video, 1,000 to 100,000 in steps of 1,000, unique among video codecs |
| payload_type | integer | 96 to 127, unique, never 96 or 122 |
| rtx_payload_type? | integer | Video only. 96 to 127, unique, never 96 or 122 |
| encode? | boolean | Whether you can encode this codec. Defaults to `true` |
| decode? | boolean | Whether you can decode this codec. Defaults to `true` |

<sup>1</sup> A lower number is preferred

The offer has exactly one `opus` entry, and video names don't repeat. `opus` can't turn off either direction, and a video codec can't turn off both.

The server answers with Session Description.

```json
{
  "op": 4,
  "d": {
    "audio_codec": "opus",
    "video_codec": "AV1",
    "media_session_id": "234567890123456789",
    "mode": "aead_quic_tls13",
    "dave_protocol_version": 2
  }
}
```

| Field | Type | Description |
| --- | --- | --- |
| audio_codec | string | Always `opus` |
| video_codec | string | The camera codec this connection sends |
| media_session_id | string | The DAVE group ID of the call, an unsigned 64-bit decimal string |
| mode | string | Always `aead_quic_tls13` |
| dave_protocol_version | integer | Always `2` |

Use `media_session_id` as given and never derive it. The selected codecs say what this connection sends. They never limit what it receives, so decode any codec you offered with `decode` on.

The media transport must connect within 20 seconds of Ready. Otherwise the server closes with 4014 `media_unreachable`. That close means the network blocks the UDP the media transport needs. A connection isn't established before Session Description, and a frame sent before DAVE gives you a sender key is dropped.

## Established signalling

### Speaking

Send Speaking before your first audio packet and whenever the flags change.

```json
{"op": 5, "d": {"speaking": 1, "ssrc": 424242}}
```

| Field | Type | Description |
| --- | --- | --- |
| user_id? | snowflake | The publisher, in server events only |
| session_id? | string | The publisher's `connection_id`, in server events only |
| speaking | integer | The [speaking flags](#speaking-flags) |
| ssrc | integer | Your microphone SSRC, or the stream audio SSRC on a stream connection |
| delay? | integer | Accepted from clients and ignored. The server never sends it |

##### Speaking flags

| Value | Name | Description |
| --- | --- | --- |
| 1 &lt;&lt; 0 | Voice | The microphone is sending |
| 1 &lt;&lt; 1 | Soundshare | Screen audio is sending |
| 1 &lt;&lt; 2 | Priority | Priority speaker. Only on the microphone SSRC, and it only counts while you have the Priority Speaker permission |

The microphone SSRC takes `0`, `1` or `5`, and the stream audio SSRC of a stream connection takes `0` or `2`. A value with a bit outside these three, an `ssrc` that is zero or not an integer, or a field other than `speaking`, `ssrc` and `delay` closes with 4020 `bad_request`. `5`, the microphone bit with the priority bit, on the microphone SSRC never closes the connection. Without the Priority Speaker permission in that channel, the server keeps your speaking report, clears the priority bit, forwards your microphone as a normal speaker and broadcasts your op 5 as `1`. The server reads the permission from your connect token and from later permission changes, so a `5` sent before the server receives a new grant counts as `1`, and your next `5` after it counts as priority. When the permission is removed while you're speaking as priority speaker, the server broadcasts your op 5 again without the priority bit. Any other mask that doesn't fit the source, and a mask for an SSRC you weren't assigned or a source you may not publish, is ignored. The server broadcasts the result with `user_id` and `session_id`, which is how receivers map an audio SSRC to a connection.

A room forwards the microphone audio of at most 32 speakers at a time by default, and the operator can set another limit. A speaker past that limit waits for a free slot. A priority speaker never waits: the server forwards their microphone at once, even with every slot taken, and broadcasts their op 5 with the priority bit so receivers can lower everyone else. The server still broadcasts that speaker's op 5, so receivers can show the speaker as speaking before any audio arrives.

### Clients Connect and Client Disconnect

A connection is identified by `user_id` and `session_id`, where `session_id` is that connection's `connection_id`. One user can have several connections in a call, and each one has its own roster entry, SSRCs and DAVE leaf.

Right after your connection is set up, the server sends one op 11 that lists every other connection in the call. It sends it even when the call is empty, with two empty lists. Each later join is one op 11 with one entry.

```json
{
  "op": 11,
  "d": {"user_ids": ["456789012345678901"], "session_ids": ["quiet-heron-p2m7"]},
  "seq": 41
}
```

| Field | Type | Description |
| --- | --- | --- |
| user_ids | array[snowflake] | The users of the listed connections. A user with two connections is listed twice |
| session_ids | array[string] | Fluxer extension. The `session_id` of each entry in `user_ids`, at the same index |

A list too long for one frame of 256 KiB comes as several plain op 11 frames in a row. Each one is complete on its own and adds to the ones before.

After the op 11 frames, the server sends one op 18 and one op 20 for each listed connection, then the current op 5 and op 12 state of everyone already speaking or publishing. Live events follow. Each join sends op 11, op 18 and op 20 in that order. A connection you had before a fresh Identify and that the new list leaves out has left. The list is complete at the first op 18, op 20, op 5, op 12 or op 13 after it, or at an op 11 with empty lists.

```json
{"op": 18, "d": {"user_id": "456789012345678901", "session_id": "quiet-heron-p2m7", "flags": 0}, "seq": 42}
{"op": 20, "d": {"user_id": "456789012345678901", "session_id": "quiet-heron-p2m7", "platform": 1}, "seq": 43}
```

`flags` is always `0`, as Fluxer has no clips. `platform` is `1` for a mobile client and `0` for every other one. Both have `session_id` as a Fluxer extension, because one user's connections can be on different devices.

Op 13 removes one connection.

```json
{"op": 13, "d": {"user_id": "456789012345678901", "session_id": "quiet-heron-p2m7"}, "seq": 45}
```

### Video

Send one op 12 per source when you start, change or stop a camera or a screen share, and before its first RTP packet.

```json
{
  "op": 12,
  "d": {
    "audio_ssrc": 424242,
    "video_ssrc": 424244,
    "rtx_ssrc": 424245,
    "streams": [
      {"type": "video", "rid": "100", "ssrc": 424244, "rtx_ssrc": 424245, "quality": 100, "active": true}
    ]
  }
}
```

| Field | Type | Description |
| --- | --- | --- |
| audio_ssrc | integer | Your microphone SSRC, or the stream audio SSRC on a stream connection |
| video_ssrc | integer | The primary SSRC of the top layer, or `0` to stop the video |
| rtx_ssrc | integer | The retransmission SSRC paired with `video_ssrc`, or `0` |
| streams | array[[stream state](#stream-state-object) object] | The current state of the layers |

Op 12 has exactly `audio_ssrc`, `video_ssrc`, `rtx_ssrc` and `streams`. On a voice connection it describes your camera, and on a [stream connection](#stream-connections) the screen. Any other field, or an SSRC you weren't assigned, closes with 4020 `bad_request`. To stop the video, send `video_ssrc` and `rtx_ssrc` as `0` and an empty `streams`.

In a call that can go [direct](#direct-media), the screen share travels on the voice connection instead of a stream connection. The voice server assigns screen layers in Ready when direct media is turned on for the server, the session is a call, lists `direct.v1`, has the Stream permission and a direct claim for a call of two, and the Identify offered screen streams. With direct media turned off on the server, the screen goes on a stream connection as before. Such a session sends the screen as op 12 with `source` set to `screen`, with `audio_ssrc` the screen audio SSRC, which is the voice SSRC plus one (minus one when the voice SSRC is 4294967295), and reports screen audio with op 5 flag 2 on that SSRC. The server sends that op 12 with `source: "screen"` only to sessions whose Identify `features` lists `video.source.v1`, and only those sessions can want the screen and screen audio SSRCs in op 15. Other sessions don't see the screen. `source` on any other session closes with 4020 `bad_request`. When the server refuses such a screen share, it clears the screen for the viewers and sends the sharer an op 12 for its own screen with the screen stopped, `source: "screen"` and `refused` set to `ingress_full` or `qos_limit`. The voice connection stays up.

When the server has no ingress capacity left for a new screen share, it refuses the share. It clears the screen, sends the viewers an op 12 with the screen stopped and closes the stream connection with 4014 `ingress_full`. The voice connection stays up. The same applies when the Stream permission comes back to a stream connection whose screen was declared while it was missing.

The server broadcast drops the top-level `rtx_ssrc`, adds `user_id` and `session_id`, and has only what the publisher may send.

For a connection that negotiated [quality limits](#quality-limits), each stream of a publisher under quality limits instead has the granted `max_resolution`, as `{"type": "fixed", "width": 1920, "height": 1080}`, `max_framerate` and `max_bitrate`. When your decoder outputs frames more than 5 percent larger than the granted size, stop showing that layer, request a lower one with op 15 and report it in op 41. The limits you declare in your own op 12 never raise this grant.

```json
{
  "op": 12,
  "d": {
    "user_id": "456789012345678901",
    "session_id": "quiet-heron-p2m7",
    "audio_ssrc": 600001,
    "video_ssrc": 600002,
    "streams": [
      {"type": "video", "rid": "s100", "ssrc": 600002, "rtx_ssrc": 600003, "quality": 100, "active": true}
    ]
  },
  "seq": 47
}
```

#### Stream state object

| Field | Type | Description |
| --- | --- | --- |
| type | string | Always `video` |
| rid | string | The assigned `rid` |
| ssrc | integer | The assigned primary SSRC |
| rtx_ssrc | integer | The assigned retransmission SSRC, or `0` |
| quality | integer | The assigned `quality` |
| active | boolean | Whether the layer is sending. Send `false` to pause it |
| max_bitrate? | integer | Accepted and ignored. The server never sends it outside [quality limits](#quality-limits) |
| max_framerate? | integer | The highest frame rate you send on this layer. The broadcast repeats it |
| max_resolution? | object | `{"type": "fixed" or "source", "width", "height"}`, the largest size you send on this layer. The broadcast repeats it |

The first video packet after a layer turns active is a keyframe. Losing the STREAM permission stops forwarding of the screen at once, and the server broadcasts it as stopped.

### Session Update

Send Session Update to replace your codec list, before or after Session Description. At most two per second are allowed, and a third closes with 4021 `rate_limited`.

```json
{"op": 14, "d": {"codecs": [{"name": "opus", "type": "audio", "priority": 1000, "payload_type": 120}]}}
```

The server sends op 14 when the codec this connection should send changes.

```json
{"op": 14, "d": {"audio_codec": "opus", "video_codec": "H264", "backup_video_codec": "VP8", "backup_video_quality": 100}, "seq": 48}
```

| Field | Type | Description |
| --- | --- | --- |
| codecs? | array[[codec](#codec-object) object] | Client only. Your whole codec list |
| audio_codec? | string | Server only. Always `opus` |
| video_codec? | string | Server only. The camera codec to send |
| backup_video_codec? | string | Server only. `H264` or `VP8` when some camera subscribers can't decode `video_codec`, absent otherwise |
| backup_video_quality? | integer | Server only. Present only with `backup_video_codec`: the highest camera quality, from 1 to 100, that the subscribers who need the backup request in op 15. Read an absent value as 100 |

The server picks a codec for each sender separately. For a camera it tries AV1, then H.264, then VP8, and takes the first one the sender can encode that at least one current subscriber decodes. VP9 and H.265 aren't used for a camera. A move to a codec earlier in that order happens at the next recompute. A move to a later one waits 10 seconds plus up to two 500 millisecond codec windows when the current codec still serves at least as many subscribers without starting a new backup, and while nobody watches the camera the server keeps the current codec. So a subscriber who stops and starts watching inside those 10 seconds changes nothing. When some subscribers who request the camera can't decode that codec, op 14 adds `backup_video_codec`, whichever of H.264 and VP8 the most of them decode, H.264 on a tie. A subscriber who decodes neither gets no camera from that sender. The publisher then sends a second camera encoding with that codec on the camera offer whose `rid` is `b`, as a copy of its own camera layer with the highest quality at or below `backup_video_quality` (the lowest layer when none is), at that layer's size and bitrate, and stops when an op 14 arrives without `backup_video_codec`. A later op 14 with another `backup_video_quality` moves the backup to the matching layer's size, starting from a keyframe. The server recomputes it in the same 500 millisecond window when those subscribers change their op 15 quality, join or leave, and keeps the last value while the backup waits to stop. Offer `b` with the ceiling of your top camera layer so a full quality backup fits its grant. The server sends that op 14 10 seconds plus up to two 500 millisecond codec windows after the last subscriber who needed the backup leaves or stops watching. Each subscriber gets the main codec when it can decode it and the backup otherwise. When your camera is live and op 12 still reports the `b` layer inactive 2.5 seconds after the op 14 that requested it (one codec window plus 2 seconds, counted again from the op 12 that turns your camera on), the server marks that codec as failed for your connection. It then requests the other of H.264 and VP8 when a subscriber who needs a backup decodes it, or else drops the backup and picks your camera codec by the rule for a connection without a `b` offer. A failed codec isn't requested again until you identify again. Offer the `b` layer in Identify, next to at most three other camera layers, to get this camera choice. Without a `b` offer the server never requests a backup, and `video_codec` is the first codec in your priority order that every other video connection decodes. On a stream connection `video_codec` is the screen codec, picked by that rule, and there is no backup.

A change of codecs in the call starts a 500 millisecond window, and the server recomputes once when the window ends. Changes inside the window join it and never extend it. A change while a recompute runs gets a second recompute right after it. Keep your last selection until a new op 14 arrives. After an op 14 changes the codec of a layer, the server still takes packets with that layer's previous media and RTX payload types for one 500 millisecond window and drops them without forwarding, so packets already in flight never count against your untrusted media budget.

### Media Sink Wants

A receiver requests camera and screen layers by primary SSRC.

```json
{"op": 15, "d": {"any": 0, "424244": 100, "600002": 50, "pixelCounts": {"424244": 921600, "600002": 230400}}}
```

| Field | Type | Description |
| --- | --- | --- |
| any? | integer | The quality, 0 to 100, for an SSRC listed only in `pixelCounts` |
| &lt;ssrc&gt;? | integer | The quality, 0 to 100, you request for this primary SSRC |
| pixelCounts? | object | Rendered pixel counts by primary SSRC, as finite numbers 0 or more |

Each op 15 replaces your whole selection. At most 256 SSRCs can appear across the top level and `pixelCounts`. `any` never selects an SSRC by itself, and video is only sent when you request it. An SSRC listed only in `pixelCounts` while `any` is absent is ignored. Microphone audio needs no op 15.

The server sends each publisher an op 15 with the highest quality and pixel count its subscribers request per layer. It can merge changes, so treat each one as the current demand.

### Voice Backend Version

```json
{"op": 16, "d": {}}
```

The server answers with its build. Both fields have the same build string, because the signalling and media parts are one binary.

```json
{"op": 16, "d": {"voice": "2026.11.0", "rtc_worker": "2026.11.0"}}
```

### No Route

Send No Route when the client gives up on the media transport, then close the socket yourself.

```json
{"op": 32, "d": {}}
```

The server keeps the socket open, records the connection's leave reason as `media_unreachable` and counts it in `fluxer_voice_no_route_total`. It ignores unknown fields. After No Route the session isn't held for a Resume. Show the user that their network blocks the UDP that voice uses.

## Quality limits

A voice server that supports quality limits sends each connection that negotiates them the bitrate, frame rate and size its camera, screen share and audio may use, and why they changed. The server never opens media to do this. It counts bytes, packets and frames, where a frame is a strictly newer DAVE nonce, and reads sizes from the parts of VP8, H.264 and H.265 frames that DAVE leaves in the clear.

### Negotiation

1. The connect token has a `qos` claim only when its voice server supports quality limits.
2. Send `qos_limits` in Identify only when your token has the claim, with the highest revision you support.
3. Ready echoes the revision both sides support. Only then may either side use ops 39 to 41 and the added Ready and op 12 fields. Revision 2 adds the `budget` of op 41 and op 46. The negotiation stays in effect across Resume.

Without the negotiation, Identify, Ready and op 12 are exactly as described above.

### Media Limits

The server sends op 39 once after Ready and again whenever a limit changes. Each one replaces the last. Lower your encoders to it before `grace_ms` runs out, then answer with op 40.

```json
{
  "op": 39,
  "d": {
    "revision": 7,
    "reason": "entitlement",
    "mode": "enforce",
    "grace_ms": 6000,
    "sources": [
      {
        "source": "screen",
        "ssrc": 600002,
        "degradation": "maintain_resolution",
        "active": true,
        "layers": [
          {"rid": "s100", "ssrc": 600002, "max_bitrate": 8000000, "max_framerate": 60, "max_resolution": {"type": "fixed", "width": 1920, "height": 1080}, "max_pixels": 2073600, "active": true}
        ]
      }
    ],
    "audio": {"mic_max_bitrate": 96000, "screen_audio_max_bitrate": 128000},
    "attest": {"ssrcs": [700002], "interval_ms": 5000}
  },
  "seq": 61
}
```

| Field | Type | Description |
| --- | --- | --- |
| revision | integer | Grows with every op 39 of this session |
| reason | string | Why the limits changed |
| mode | string | `off`, `observe`, `hint` or `enforce`. Under `observe` the server only measures |
| grace_ms | integer | How long you have to apply a lower limit, up to 60,000 |
| sources | array[source limits object] | One entry per camera or screen source you publish |
| audio | object | `mic_max_bitrate` and `screen_audio_max_bitrate` in bits per second, `0` when no cap applies |
| attest? | object | `ssrcs` of layers you receive and `interval_ms`, asking for op 41 about them |

A source limits object has `source`, `ssrc` (its top layer), `degradation`, `active` and `layers`. A layer has `rid`, `ssrc`, `max_bitrate`, `max_framerate`, `max_resolution`, `max_pixels` and `active`. A layer with `active: false` must stop sending until a later op 39 turns it back on.

| Reason | Meaning |
| --- | --- |
| `entitlement` | Your plan or your community's perks changed what you may send |
| `channel` | The channel's settings changed |
| `community` | The community's settings changed |
| `staff` | Fluxer staff set a limit for this call |
| `node_busy` | The voice server is busy, so quality is lowered for now |
| `network` | Receivers can't take more |
| `over_limit` | You kept sending above your limits |
| `restored` | Earlier limits were lifted |

| Degradation | Meaning |
| --- | --- |
| `maintain_resolution` | Lower the frame rate first. The default for a screen share |
| `maintain_framerate` | Lower the size first. The default for a camera |
| `balanced` | Lower both, for a camera shared as a screen |

### Media Limits ACK

```json
{"op": 40, "d": {"revision": 7, "applied": true, "layers": [{"ssrc": 600002, "width": 1920, "height": 1080, "framerate": 60, "bitrate": 7800000}]}}
```

Send op 40 after each op 39 and whenever an encoder changes. `applied` is `false` when you couldn't apply the limits yet. Each layer reports what its encoder now produces. An acknowledgement ends the grace half a second later. At most two are allowed per second. Op 40 is declared by you, so it never raises what the server grants.

### Media Receive Report

```json
{"op": 41, "d": {"reports": [{"ssrc": 700002, "decoded_width": 1280, "decoded_height": 720, "decoded_fps": 30, "frames_dropped": 0}]}}
```

Send op 41 only while an op 39 `attest` lists layers you receive, every `interval_ms`, with one report per listed SSRC you decoded, up to 64. Report what your decoder output, never what the sender declared.

With revision 2, op 41 can also have what you can receive right now. Send it whenever that changes, with `reports` empty when nothing is being attested.

```json
{"op": 41, "d": {"reports": [], "budget": {"max_live_videos": 9, "max_decoded_pixels_per_second": 62208000, "cpu_pressure": "fair"}}}
```

| Field | Type | Description |
| --- | --- | --- |
| max_live_videos | integer | How many videos your decoders can run now, 0 to 4,096 |
| max_decoded_pixels_per_second | integer | Width times height times frame rate your decoders can keep up with |
| cpu_pressure | string | `nominal`, `fair`, `serious` or `critical`, like the Compute Pressure API |

The server ranks the video you select with op 15. A tile you select at quality 100 comes first, then screen shares you watch, then people by how recently they spoke, then the rest by tile size. Send quality 100 only for a tile the user pinned or focused, or one whose size needs the top layer, and the lowest quality whose layer covers the tile for the others. Otherwise every tile ranks as focused and speakers lose their place. It forwards from the top while your live videos, the decode rate of their lowest layers and your downlink allow, at least one when `max_live_videos` is 1 or more. The decode rate left over raises layers from the top of that list. `serious` lowers it by a quarter and `critical` by half, so CPU pressure lowers layers and never pauses a video. The rest is paused, never refused. Keep the tile and show that its video is paused. When you can take more, the paused videos come back in the same order. An op 41 without `budget` keeps the last one you sent. Until you send one, the server uses only your downlink. A session that negotiated revision 1 must not send `budget`. The server closes such a report with 4020 `bad_request`.

### Media Sink State

```json
{"op": 46, "d": {"revision": 3, "sinks": [{"ssrc": 700002, "state": "forwarded", "rid": "50"}, {"ssrc": 700020, "state": "paused"}]}, "seq": 64}
```

The server sends op 46 after your first op 41 of revision 2 and whenever what it forwards to you changes. Each one replaces the last.

| Field | Type | Description |
| --- | --- | --- |
| revision | integer | Grows with every op 46 of this session |
| sinks | array[sink state object] | One entry per video SSRC you select with op 15, up to 256 |

A sink state object has the `ssrc` you asked for, `state` and, for a forwarded simulcast video, the `rid` of the layer you get. `forwarded` means the video is on its way. `paused` means the server pauses it to fit what you can receive, and it resumes by itself.

## Moving between servers

A voice server that supports moves can move a connection to another voice server without a reconnect. You keep your connection, your DAVE leaf and epoch, and the call privacy code. Other members never see you leave or join.

### Negotiation

1. The connect token has a `mig` claim only when its voice server supports moves.
2. Send `migrate: 1` in Identify only when your token has the claim.
3. Ready echoes `migrate: 1`. Only then may either side use ops 42 to 45, the Identify and Ready `move` fields and close 4024. The negotiation stays in effect across Resume.
4. If the server closes that Identify with 4002, connect again once without `migrate`.

Without the negotiation, Identify and Ready are exactly as described above, and a server never sends 4024. It sends 4006 instead.

### Move

```json
{
  "op": 42,
  "d": {
    "move_id": "mv_01jdz8k3",
    "phase": "prepare",
    "target": {
      "endpoint": "0053c9c-voice.ewr.fluxer.media:443",
      "token": "...",
      "certificate_hashes": ["ab..."],
      "region_id": "ewr",
      "server_id": "0053c9c.ewr",
      "native_desktop": false
    },
    "deadline_ms": 10000,
    "reason": "maintenance"
  }
}
```

| Field | Type | Description |
| --- | --- | --- |
| move_id | string | Identifies this move in every later frame |
| phase | string | `prepare` starts a move. `standby` gives you a server to attach to if this one fails. `redirect` answers a Resume when your connection is now on another server. `cancel` ends a move you haven't finished |
| target? | object | The other server and a token for it. Absent on `cancel` |
| deadline_ms? | integer | How long you have, counted from now, up to 120,000. Absent on `cancel` |
| reason | string | `maintenance`, `balance`, `operator` or `region` |

On `prepare`, open a second signalling socket and media transport to the target and send Identify with `migrate: 1` and `move`:

| Field | Type | Description |
| --- | --- | --- |
| move_id | string | The `move_id` of op 42 |
| kind | string | `move`, or `rescue` when you attach to a standby after your server failed |
| source_server_id | string | The server you are moving from |
| proof | string | Base64url HMAC-SHA256 of `move_id`, keyed with HKDF-SHA256 of your current token and the info `fluxer-voice-move` |

The target's Ready has `move` with `bound`, `leaf_index`, `epoch` and `transition_id`, keeps your SSRCs and sends no Clients Connect list. When the call has no DAVE group yet, for example when you are alone in it, `epoch`, `leaf_index` and `transition_id` are all `0` and the move binds without a DAVE epoch check. Audio arrives on both paths until you cut the old one. Merge it by SSRC and sequence number.

### Move Status

```json
{"op": 43, "d": {"move_id": "mv_01jdz8k3", "state": "aligned", "rtt_ms": 38, "gap_audio_ms": 0, "gap_video_ms": 0, "overlap_ms": 640}}
```

Send op 43 on either path as you reach `connecting`, `bound`, `aligned`, `switched` and `cut`, or `failed` with a `reason` (`connect`, `refused`, `dave_behind`, `deadline`, `transport` or `cancelled`). At most four are allowed per second. The server clamps the measured values.

### Move Switch

The old server sends `{"kind": "signalling", "move_id": ..., "last_seq": ...}` as its last frame. Signalling continues on the new path from `last_seq + 1`. Answer with op 43 `switched` on the old path. The new server then sends `{"kind": "tracks", "move_id": ..., "tracks": [{"ssrc": ..., "first_seq": ..., "mode": "continuous"}]}` for received video. `continuous` keeps the sequence and timestamp space. `keyframe` means the track restarts on a keyframe.

### Move Tracks

```json
{"op": 45, "d": {"move_id": "mv_01jdz8k3", "ssrcs": [424244, 600002]}}
```

Ask the new server to take over received video tracks once its downlink estimate covers them, up to 64 at a time. Send op 43 `cut` when every received track and every source you send runs on the new path. The old server closes that path with 4024 if it is still open two seconds later.

## Direct media

A call with exactly two people on the desktop app who both agreed to peer-to-peer can send its media directly between them while the instance allows it ([direct media](/admin-api/fluxer-voice/#direct-media)). A guild voice channel pinned to peer-to-peer can run as a direct mesh of up to 4 members ([peer-to-peer channels](/admin-api/fluxer-voice/#peer-to-peer-channels)). The signalling WebSocket, the DAVE group and the QUIC connection to the voice server stay up the whole time. Only media moves.

The direct link is the same QUIC media transport as the one to the voice server, with the same datagrams, keyframe streams, control framing and DAVE frame encryption, run between the two apps over a UDP socket that the app's own ICE agent (RFC 8445) sets up with host, server-reflexive (RFC 8489) and relayed (RFC 8656) candidates. The link uses the ALPN `flx-voice-direct-1`, TLS 1.3 with self-signed P-256 certificates on both ends, each pinned to the SHA-256 fingerprint the voice server relays in `DIRECT_OFFER`. No WebRTC, SDP, DTLS-SRTP or SCTP is involved.

### Negotiation

The opcodes below exist only on a session whose Identify lists `direct.v1` in `features` and whose Hello lists it in the node features. Otherwise they close the session with `4001`. An Identify with a grant for a direct mesh that doesn't list `direct.v1` closes with 4014 `direct_required`, so ask the user to update the app. Every payload is a JSON object with no extra fields, and they are legal only once the session is established. A client drops any message whose `direct_id`, `generation`, `ice_generation`, `servers_rev` or `grant_rev` doesn't match the live attempt.

| Opcode | Name | Direction | Payload |
| --- | --- | --- | --- |
| 33 | Direct Prepare | server to client | `direct_id`, `generation`, `mode` (`pair` or `mesh`), `peer`, `role` (`controlling` or `controlled`), `probe_ms`, `relay_only`, `ice_servers`, `ice_expires_ms`, `servers_rev`, `peer_video`, `grant_rev`, `grant`, `peer_grant` |
| 34 | Direct Offer | both, relayed | `direct_id`, `generation`, `ice_generation`, `ufrag`, `pwd`, `fingerprint`, `ice_options`, `end_of_candidates` |
| 35 | Direct Candidate | both, relayed | `direct_id`, `generation`, `ice_generation`, `candidate` (`foundation`, `priority`, `ip`, `port`, `kind`) or null for end of candidates |
| 36 | Direct Status | client to server | `direct_id`, `generation`, `ice_generation`, `state`, and `path`, `family` and `reason` where they apply |
| 37 | Direct Switch | server to client | `direct_id`, `generation`, `mode` (`direct` or `hosted`) |
| 38 | Direct End | server to client | `direct_id`, `generation`, `reason`, `retry_after_ms?` |
| 49 | Direct Consent | client to server | `consent`, `relay_only` |
| 50 | Direct ICE Servers | server to client | `direct_id`, `generation`, `servers_rev`, `ice_servers`, `ice_expires_ms` |
| 51 | Direct Availability | server to client | `state` (`available` or `unavailable`), `reason?` (`peer_web`, `peer_unsupported` or `disabled`) |
| 52 | Direct Grant | server to client | `direct_id`, `generation`, `grant_rev`, `grant`, `peer_video`, `peer_grant`, `frozen?` |

The voice server relays offers and candidates only while both people agree, and only inside the live pair or link. A side may send one offer per `ice_generation` and up to 32 distinct candidates, IP literals only. A side with `relay_only` may only send relay candidates. An app that turns `relay_only` on closes its links that weren't prepared relay-only at once, without waiting for Direct End, even while `frozen` is set. Direct Status is sent only when it changes. `lost`, `failed`, `withdrawn`, `hosted` and `switched` are never limited; the other states are limited to 4 a second for each link, and the excess is dropped without closing the session. Direct Consent is limited to 2 a second. TURN credentials in `ice_servers` are minted for one attempt and renewed with Direct ICE Servers 5 minutes before `ice_expires_ms`. Direct Grant names the SSRCs a sender uses on the link, which are the SSRCs the voice server uses for that sender, and what the peer may send. The receiving app drops and counts any media on a link from a source the peer isn't granted, so a server mute, deafen or video revoke holds even if the sender ignores it. It also reads the resolution of each keyframe and counts frames by RTP time: a keyframe larger than the `max_resolution` in `peer_grant` (5% tolerance on pixels and long edge), or more frames in one second of RTP time than its `max_framerate`, is dropped and counted as an ingress violation. `peer_grant.max_framerate` is the frame rate the sender's own quality limits allow for that source, capped at the source ceiling, not the rate the receiver asked for. A keyframe that arrives on a link as a datagram instead of on a keyframe stream is dropped, and counted as an ingress violation unless it is a retransmission. In a peer-to-peer channel, `frozen` is `true` while the room is moving between voice servers: links stay up, and an app waits to restart ICE on a link until `frozen` is cleared.

In a call of two, the voice server sends Direct Switch `direct` once both apps report `connected`, and `hosted` before anything that ends the direct path. A screen share on the voice connection moves with the call: it goes on the link while the call is direct and through the voice server while it is not, with the same keyframe and sequence handling as the camera. A screen nobody watches is paused on the link with its audio. Before Move it sends Direct Switch `hosted` and Direct End `moving` first, in that order. A third person starting to join, a moderator action or a lost link moves the call back to the voice server, and it goes direct again later when it can.

### Browsers

Browsers have no raw UDP and WebTransport only connects a browser to a server, so a browser never opens a direct path and never lists `direct.v1`. A call with someone on the web stays on the voice server: the app on the desktop gets Direct Availability `unavailable` with `peer_web`, and the web app shows that the call is on the voice server. A browser that joins a pinned peer-to-peer channel on the Fluxer voice server is refused with `VOICE_P2P_NATIVE_REQUIRED`.

### Peer-to-peer fallback

A peer-to-peer join that was to start on the Fluxer voice server goes to the older peer-to-peer path when no voice server can take it. This is counted in `fluxer_api_fluxer_voice_p2p_fallbacks_total`. Pinned peer-to-peer channels on the Fluxer voice server never fall back.

## Moderation and placement

Guild voice moderation uses [Modify guild member](/http-api/guild-members/#modify-guild-member) as it does on LiveKit. A server mute stops the microphone from being forwarded, and a server deafen stops all forwarding to and from the connection, without a new connection. A move sends a new Voice Server Update. A disconnect closes the socket with 4014 and an empty reason. Nobody can moderate another member of a DM or group DM call.

A room runs on one Fluxer voice server. Every connection in the room uses that server until it gets a new grant. Changing the channel's `rtc_region` with [Modify channel](/http-api/channels/#modify-channel) sends every member a new grant.

The channel's `user_limit` and the per-user connection limit apply before a grant is issued, as on LiveKit. A room on one server accepts as many connections as the server can take, which it measures from its memory and cores. The operator of a Fluxer voice server can set a lower limit for connections or users. An encrypted room has about 3,000 members at most, because every new member has to receive the whole group state.

## Limits

| Limit | Value |
| --- | --- |
| WebSocket frame | 262,144 bytes from a client, 4,194,304 bytes for ops 27, 29 and 30 from the server |
| Op 28 payload | 4,194,303 bytes, as op 48 chunks when it doesn't fit one frame |
| Op 48 chunks | 30 seconds from the first chunk to the last, then 4009 `dave_commit_welcome_timeout` |
| Client operations | 200 per second, then 4021 `rate_limited` |
| Session Update | 2 per second, then 4021 `rate_limited` |
| Identify or Resume after opening | 2 seconds by default, set per server, then 4009 `first_frame_timeout` |
| Identify or Resume after opening, at most | 30 seconds, then 4003 `identify_timeout` |
| Select Protocol after Ready | 30 seconds |
| Media transport connected after Ready | 20 seconds, then 4014 `media_unreachable` |
| Media transport reconnected after it closed | 20 seconds, then 4015 `media_lost` |
| Resume window | 60 seconds from the last Heartbeat ACK |
| Replay per session | 1,024 frames and 4 MiB |
| Replay per room | 64 MiB |
| Clients Connect frame | 256 KiB, then another op 11 |
| Stream offers in Identify | 16, at most 4 layers per source |
| Codecs in Select Protocol or Session Update | 1 to 6 |
| Media Sink Wants | 256 SSRCs |
| Keyframe requests | 60 per second per connection, the rest dropped |
| Connections in a room | 1,024 by default, set per server, then 4006 `room_full` |
| Speakers whose audio a room forwards | 32 by default, set per server. The next speaker waits for a free slot. A listener whose downlink can't fit them all gets the priority speakers and the loudest of the rest, never fewer than 3 |
| Cameras a room forwards | No limit by default. A server can set one, and cameras past it are paused with op 39, never refused |
| Media Limits ACK | 2 per second |
| Move Status | 4 per second |
| Media Receive Report | 64 SSRCs |
| New screen shares on a server | Up to the server's ingress capacity, then the stream connection closes with 4014 `ingress_full` |
| MLS input | 1,048,576 bytes, 4,194,304 bytes for ops 28, 29 and 30 |
| DAVE commit | 10 seconds |
| DAVE transition readiness | 2 seconds |
| DAVE epoch rotation | 15 minutes |
| DAVE candidates per transition | 64 |

One DAVE payload fanned out to many members counts once against the room's replay budget. Op 30 Welcome is never replayed, because only the member it admits can use it.

The media transport has these limits on what it receives from one connection. A packet above a rate is dropped, and a sustained flood closes the connection with 4014 `over_limit`.

| Source | Bytes per second | Packets per second |
| --- | --- | --- |
| Microphone, screen audio | 250,000 each | 100 each |
| Camera | 1,000,000, or 1.75 times the granted camera layers that aren't shed in bytes when that is higher, up to 2,500,000 | 1,500, or the camera bytes divided by 500 when that is higher |
| Screen video | 18,750,000 | 18,000 |
| Retransmission | a quarter of screen video | a quarter of screen video |
| Whole connection | 21,250,000 | 25,000 |
| RTCP feedback | 65,536 | 256 |

Each video layer is also held to the bitrate and frame rate the server granted it, with 50 percent headroom, or 10 percent while the server polices that stream. When the server lowers a grant, the old grant still applies until the grace period ends. A frame over that budget is dropped whole, and so is the rest of a frame the server has started to drop, even when its packets arrive late or out of order. Frames are counted by strictly newer DAVE nonces, so frames sent under one RTP timestamp still count. A layer the server has shed or paused is dropped before the camera limit, so it never uses up what the other layers need. These drops never close the connection. If a layer sends more than three times its grant for 2 seconds, the connection is closed with 4014 `over_limit`.

On a connection that negotiated the keyframe stream, a keyframe sent as a datagram is dropped, and a frame on the keyframe stream that isn't a keyframe is charged three times its size. When the server requests a keyframe, every packet of the first keyframe that arrives within 1 second is left out of the three times check.

A redundant block in an audio RED payload must have the length of the primary block the server saw at that timestamp. A block that doesn't match is removed and the primary block is forwarded.

## DAVE

DAVE builds an RFC 9420 MLS group from the connections in the call. Each sender derives frame keys from the group for every epoch. The Fluxer voice server is the group's external sender. It can propose adding and removing members, but it has no media keys.

Pin the external sender package of the connection and refuse a different one. Accept proposals only when the pinned sender signed them. Accept a commit only when its proposals equal the set the server sent for that transition.

### Binary DAVE frames

| Op | Direction | Payload |
| --- | --- | --- |
| 25 | Server to client | One MLS ExternalSender |
| 26 | Client to server | One fresh, single-use MLS KeyPackage |
| 27 | Server to client | One TLS boolean, then a TLS vector. `false` appends proposals, `true` revokes proposal references |
| 28 | Client to server | One MLS commit, then one MLS Welcome when the commit adds members |
| 48 | Client to server | One chunk of an op 28 payload, as below |
| 29 | Server to client | A 2-byte transition ID, then one MLS commit |
| 30 | Server to client | A 2-byte transition ID, then one MLS Welcome |

MLS objects use the TLS encoding of RFC 9420 and have their own lengths, so there's no extra length prefix. Op 28 has no presence byte for the welcome, and trailing bytes after it are refused. Pass the op 27 payload to MLS whole, and send what MLS returns as the op 28 payload unchanged.

| Op | Framing bytes, with `seq` 7 and transition ID 42 |
| --- | --- |
| 25 | `00 07 19`, then the package |
| 26 | `1a`, then the key package |
| 27 | `00 07 1b 00`, then the proposals |
| 27 as a revoke | `00 07 1b 01`, then the proposal references. An empty revoke is `00 07 1b 01 00` |
| 28 | `1c`, then the commit and an optional welcome |
| 48 | `30`, the chunk index, the 4-byte op 28 payload length, then the chunk. The first of two chunks of a 262,144-byte payload starts `30 00 00 04 00 00` |
| 29 | `00 07 1d 00 2a`, then the commit |
| 30 | `00 07 1e 00 2a`, then the welcome |

### Chunked commits

An op 28 payload that fits one 262,144-byte frame goes as op 28. A longer one, up to 4,194,303 bytes, goes as op 48 frames. Each op 48 frame is `30`, a 1-byte chunk index that counts from 0, the payload length as a 4-byte big-endian number, then the next 262,138 bytes of the payload, or what is left of it in the last chunk. Send the chunks in order. Other frames can come between them. The server joins them and handles the result as one op 28.

Op 48 for a payload that fits op 28, a chunk out of order or of the wrong length, or a payload length that changes before the last chunk closes with 4002 `invalid_dave_commit_welcome`. A payload length over 4,194,303 bytes closes with 4020 `frame_too_large`. When the last chunk doesn't come within 30 seconds of the first, the server closes with 4009 `dave_commit_welcome_timeout`.

### JSON DAVE frames

```json
{"op": 24, "d": {"transition_id": 7, "epoch": 1, "protocol_version": 1}}
```

| Op | Fields |
| --- | --- |
| 22 | `transition_id` |
| 23 | `transition_id` |
| 24 | `transition_id`, `epoch` and `protocol_version` (always `1`) |
| 31 | `transition_id` |

Op 21 DAVE Prepare Transition is `{"transition_id": 10, "protocol_version": 0}`, a downgrade from DAVE to no end-to-end encryption. The Fluxer voice server never sends it, because a room with end-to-end encryption refuses a client without DAVE at Identify and a stage starts at version 0. A Fluxer client that gets it refuses the downgrade and closes with 4017.

`transition_id` is an unsigned 16-bit number. A transition ID that doesn't match closes with 4002, and a stale one is ignored.

### Transitions

1. The server sends op 25, and the client pins it.
2. A joining connection sends a fresh op 26 once it has Session Description, which contains the DAVE version and group.
3. The server sends op 24, then op 27 to every member of the group.
4. Every member that got op 27 sends op 28. The server sends on the first valid commit of the epoch and ignores the rest.
5. The server sends op 29 to existing members and op 30 to new members. Each op 30 has a Welcome that contains only that member's own group secrets, re-encoded from the committer's Welcome.
6. Transition 0 applies at once. For any other transition, each member sends op 23 after it applies the commit or welcome. The server sends op 22 when everyone is ready or after 2 seconds, and senders switch to the new epoch.

Op 24 with epoch 1 creates the group, and a later epoch updates it. A transition contains up to 64 candidates, and later joiners go into the next one. 64 isn't a call size limit. A steady-state transition adds and removes everyone who is waiting in one set. A member who leaves during a commit doesn't reset the group. When the transition adds members, the server sends op 27 again in the same transition: a revoke for a joiner who left, or a remove for a member who left. Otherwise the member is removed in the next transition. When every member who could commit has left, the server sends op 24 again for the same transition to the members who came online since, then op 27, which is an empty revoke when no proposal changed. Process the op 27 and send the new commit as op 28. A commit built before the update no longer matches and is ignored.

The server checks each op 26 the way an MLS committer would before it proposes it. It refuses a key package with trailing bytes or a non-canonical encoding, another protocol version or cipher suite, a signature that doesn't verify, a credential that isn't basic with the connection's DAVE user ID, an init key equal to its leaf encryption key, leaf capabilities that don't list the cipher suite and the basic credential, or an extension that its capabilities don't list. It also refuses one whose signature key or encryption key is already used by a current member or by another waiting key package. A refused key package gets no op 27 and doesn't close the connection. Lifetimes aren't checked. A key that belongs to a member who is being removed is accepted, and that removal goes in the same transition as the add.

When a new connection replaces a connection with the same connection ID, the server waits for the new connection's key package and removes the old member in the same transition that adds the new one. When no key package arrives within 5 to 10 seconds, the old member is removed on its own. The server ignores an op 28 whose update path changes the committer's credential or signature key, and an op 28 whose welcome uses another cipher suite closes with 4002 `invalid_dave_commit_welcome`.

When a client can't apply a commit or welcome, it resets its group state, sends op 31 for that transition and then a fresh op 26. The server removes that member and adds it again. It charges the report to the reporter, unless at least two members that were in the group before the commit report it and they are more than half of those members, not counting the committer. In the first commit of a group, every connection that received it counts. Then it charges the committer, removes it and adds it again, and adds the reporters again without charging them. A connection that joins through the commit's welcome can't outvote the committer, but its charge is returned when the members do. A member that already sent op 23 for that transition is never counted. Each report is judged against the commit in the report, even after a later commit. A connection charged twice is closed with 4006 `invalid_dave_commit_limit` on its next charge. A key package is never reused for another prompt.

Fluxer doesn't build a group of one. The group starts when two connections are present, and resets when it falls back to one. Until the group and your sender key are ready, the encryptor gives no frame and you send nothing, not even silence.

### Identity

A DAVE member is the ASCII string `<user_id>:<connection_id>`, at most 53 bytes. Where libdave takes a number, the DAVE user ID is SipHash-1-3 of that string with `k0 = 0x9E3779B97F4A7C15` and `k1 = 0xC2B2AE3D27D4EB4F`, with the low bit set. Each connection of a user is its own leaf with its own RTP state.

The [voice identity](/http-api/voice-identity/) routes publish and compare the persistent identity keys behind privacy codes.

### Frame format

DAVE encrypts each Opus frame or video access unit before RTP packetization. Audio is wrapped in RED after DAVE. The frame ends with a trailer.

| Part | Encoding |
| --- | --- |
| Media | The frame, with codec-defined ranges left unencrypted |
| Tag | The 16-byte AES-256-GCM tag |
| Nonce | The truncated nonce as unsigned LEB128 |
| Unencrypted ranges | Offset and length pairs as unsigned LEB128, in ascending order |
| Supplemental size | One byte, the size of the trailer from the tag to the marker |
| Marker | `0xfa 0xfa` |

The 12-byte nonce has the truncated value in its low four bytes. The top byte of the truncated value is the ratchet generation. Sender keys start from a 48-byte MLS export secret per member and epoch, exported with the label `Fluxer DAVE v2 Secure Frames` and the sender's DAVE user ID as 8 little-endian bytes.

## Stream connections

A Go Live stream on fluxer_voice is its own voice connection. After Create Stream or Watch Stream on the main Gateway, STREAM_SERVER_UPDATE gives a token and an endpoint. Open a second signalling WebSocket to that endpoint while the voice connection stays up, and Identify with the stream key as `server_id`, `rtc_channel_id` as `channel_id` and the same `session_id` as the voice connection. The stream connection has its own media transport, its own SSRCs and its own DAVE group, and nothing on it touches the voice connection.

```json
{
  "op": 0,
  "d": {
    "server_id": "guild:123456789012345678:234567890123456789:345678901234567890",
    "channel_id": "234567890123456789",
    "user_id": "345678901234567890",
    "session_id": "amber-otter-k3x9",
    "token": "stream-connect-token",
    "video": true,
    "streams": [
      {"type": "screen", "rid": "100", "quality": 100, "active": true, "max_bitrate": 9000000, "max_framerate": 60}
    ],
    "max_dave_protocol_version": 2
  }
}
```

- Only the stream owner publishes. Its token grants the stream and nothing else, so it offers `screen` layers only. A viewer's token only subscribes, and a viewer offers no layers.
- Ready's `ssrc` is the stream's audio SSRC, which has application or system audio as Opus. Speaking on it takes `0` or `2` (`SOUNDSHARE`), and any other mask is ignored.
- Op 12 on a stream connection describes the screen.
- Session Description and Session Update name the screen codec as `video_codec` and send no backup codec. `media_session_id` is one less than the stream's `rtc_server_id` and is the DAVE group ID of the stream.
- Every viewer on the connection receives the screen, and DAVE runs as on a voice connection with plain ops 22 to 31. Each stream has its own MLS group, so only the owner and the people watching have its keys, and each stream has its own privacy code.
- When the server ends the owner's share because it has no ingress capacity left or the share went over its quality limits, it closes the stream connection with 4014 `ingress_full` or `qos_limit`. Stop sharing and end the stream on the main Gateway.
- The server sends no Client Flags or Client Platform on a stream connection.
- When STREAM_DELETE ends the stream, close the stream connection. The voice connection is unaffected.
- The server also closes stream connections itself with 4014 when the stream ends, when a viewer stops watching or leaves the channel, and when a user is removed from voice or loses the permission to stream or connect.

## RTP and RTCP

### RTP

Media is RTP version 2 in datagram kind `0x00`. Audio is Opus at 48 kHz in 20 millisecond frames, so the timestamp moves 960 per frame. A packet with any other frame length is dropped. Video uses a 90 kHz clock. All packets of one frame share a timestamp, and only the last sets the marker bit.

Payload type 96 is a padding-only probe on the microphone SSRC and is never a codec. A probe on another SSRC counts as a kind mismatch.

| Extension ID | Meaning |
| --- | --- |
| 1 | RFC 6464 audio level, one byte |
| 5 | Transport-wide congestion control sequence, two bytes |
| 6 | AV1 dependency descriptor |
| 11 | RTP stream ID |
| 12 | Repaired RTP stream ID |

Extensions use the one-byte `0xBEDE` profile, at most three per packet. The server writes its own ID 5 on egress and keeps at most two publisher extensions, picking IDs 1, 6, 11 and 12 first.

An RTX packet starts with the original 2-byte sequence number, then the original payload, on the layer's `rtx_ssrc`.

### Downlink probes

With `DOWNLINK_PROBES` selected, the server can send probe packets in datagram kind `0x01` to find out whether your downlink can take a higher rate before it switches you to a higher video layer. Each one has the transport-wide sequence extension, so acknowledge it in transport-cc feedback like any other packet. A probe is one of these:

- An RTX copy of a video packet the server sent you in the last second, on that stream's `rtx_ssrc` with its RTX payload type.
- A padding-only packet with payload type 96, the padding bit set and up to 255 bytes of padding.

Drop a padding-only packet after you acknowledge it. Drop an RTX copy of a packet you already received before it enters your jitter buffer, and use one that fills a gap.

### Video FEC

With `VIDEO_FEC` selected, video delta frames sent as datagrams can be protected by FEC packets in datagram kind `0x04`. This is a Fluxer extension. FEC runs on each hop. The client protects its uplink to the server, and the server protects what it forwards to each client after it has rewritten the packets for that client. Keyframes travel on reliable streams and are never protected.

An FEC packet is an RTP packet with payload type 111 on the SSRC of the video stream it protects, its own sequence numbers, the timestamp of the last packet it covers and the transport-wide sequence extension. Acknowledge it in transport-cc feedback like any other packet. Its payload has these fields.

| Offset | Size | Field |
| --- | --- | --- |
| 0 | 2 bytes | First protected sequence number |
| 2 | 1 byte | Count of sequence numbers the mask spans, 1 to 48 |
| 3 | 1 byte | Reserved, 0 |
| 4 | 6 bytes | Mask, the high bit is the first sequence number |
| 10 | 1 byte | XOR of the marker bit and payload type byte of each protected packet |
| 11 | 4 bytes | XOR of their timestamps |
| 15 | 2 bytes | XOR of their protected lengths |
| 17 | variable | XOR of their protected bytes, each padded with zeros to the longest |

The protected bytes of a packet are one byte with the length of its header extensions, those extensions in one-byte form without the transport-wide sequence, then the RTP payload. When exactly one packet of a mask is missing, XOR everything else into the FEC packet to rebuild it. A rebuilt packet has no transport-wide sequence.

A sender adds FEC only when its round trip is at least 20 milliseconds and transport-cc feedback has shown loss. It uses the worst loss of any one second in the last ten, protects a frame once it has at least four packets or after as many frames as fit in one round trip, and sends as few FEC packets as keep the chance that a frame still needs a NACK under 2 milliseconds divided by the round trip (1 to 10 percent), at most one for every two media packets. It lowers its encoder target by the share of FEC and retransmissions in what it sent over the last second, at most half.

### Audio RED

The sender encodes an Opus frame, encrypts it with DAVE, and wraps it in RFC 2198 RED with outer payload type 122. A RED payload can repeat the previous encrypted frame with a timestamp offset of 960 when it's at most 1,023 bytes. A receiver accepts the plain Opus payload type and payload type 122. For RED it unwraps first and then decrypts each block.

When the sender stops talking it sends five Opus silence frames `0xf8 0xff 0xfe`, each encrypted like any other frame.

### RTCP

RTCP travels in datagram kind `0x02` as a compound packet. A malformed member makes the whole datagram invalid. One datagram yields at most 64 feedback items.

| Packet type | Format | Meaning |
| --- | --- | --- |
| 200 | | Sender Report |
| 201 | | Receiver Report |
| 205 | 1 | Generic NACK |
| 205 | 15 | Transport-wide congestion feedback, up to 512 statuses |
| 206 | 1 | Picture Loss Indication |
| 206 | 4 | Full Intra Request |
| 206 | 15 | REMB, or a Fluxer long-term reference acknowledgement |

A publisher sends a Sender Report for each of its media SSRCs that sent a packet in the last 5 seconds, about once a second (the interval is randomised between 0.5 and 1.5 seconds). The NTP time is the client's own monotonic clock, shared by all of its streams, and the RTP time is the same instant on that stream's media clock. The server keeps the latest report per SSRC and echoes it as LSR and DLSR in its receiver reports. While every active stream of a publisher has a report from the last 5 seconds, the reports the server sends subscribers have the publisher's NTP time and the RTP time on the egress timeline. Otherwise the server makes up reports for all of that publisher's streams from its own clock, so a receiver never pairs two clocks. Receivers use the reports to play a sender's audio and video in sync.

A packet whose SSRC isn't mapped by op 5 or op 12 yet is dropped. Unknown SSRCs and kind mismatches share a budget of 256 packets or 524,288 bytes per second, and going over it closes the media transport with code 4.

## Resume and recovery

### Resume

When the signalling socket drops, open a new one to the same `endpoint` and send Resume instead of Identify. The server keeps the session for 60 seconds from the last Heartbeat it received, so a client can resume for 60 seconds from its last Heartbeat ACK. Keep retrying for that long, even when every attempt fails at once.

```json
{
  "op": 7,
  "d": {
    "server_id": "123456789012345678",
    "channel_id": "234567890123456789",
    "session_id": "amber-otter-k3x9",
    "token": "voice-connect-token",
    "seq_ack": 42
  }
}
```

Resume is the standard Resume. It needs `server_id`, `channel_id`, `session_id` and `token`, and the server reads the user from the token. `seq_ack` is optional, and an absent one counts as `-1`, so nothing is replayed. A missing field or a `seq_ack` outside -1 to 65,535 closes with 4002 `invalid_resume_payload`. The server ignores unknown fields.

On success the server sends op 9 Resumed with `d: null`, replays every event after `seq_ack` in order and then sends live events. The media transport, SSRCs, codecs and DAVE state stay as they were. A Resume while the old socket is still open moves the session to the new socket, and the old one closes with 4014.

A Resume with a token the server doesn't accept closes with 4006. A Resume whose fields don't match the token closes with 4011. A Resume fails with 4006 when the session, its replay or its media state is gone. A Resume closes with 4015 `node_full` when the room's server is at its session limit. In each case go back to the main Gateway and wait for a new grant.

When a Resume doesn't open, `POST /voice/fluxer-voice/server-checks` with the connection ID and the endpoint tells a slow server from one that is gone, with a user or a bot token. A server it finds down gets no new connections, so the next grant goes to another server.

### When to reconnect

| What happened | What to do |
| --- | --- |
| The socket closed with a resumable code | Resume within 60 seconds of the last Heartbeat ACK |
| The socket closed with any other code | Wait for a new grant from the main Gateway |
| The media transport closed | Wait for a new grant from the main Gateway |
| A new Voice Server Update arrived | Close everything and connect with it |
| 4013 or 4015 on an established session | Resume. When the Resume fails, wait for a new grant |
| 4015 before Ready | The server is restarting or can't take the connection. Wait for a new grant |
| 4015 `voice_server_draining` on a live call | The server ended its drain and closed every call it still held. The Resume fails, so wait for a new grant |
| 4014 `media_unreachable` | Show the user that their network blocks the UDP that voice uses |
| 4024 | Nothing. The call already continues on the other path |
| 4014 `over_limit` | Show the user why the call ended and don't rejoin by yourself. A rejoin in the same call may start with the camera or screen share that went over its limits turned off for a while, as op 39 then reports |

| Code | Name | Resumable | Description |
| --- | --- | --- | --- |
| 4001 | Unknown Opcode | No | An opcode with no meaning, or one sent in the wrong direction or frame kind |
| 4002 | Decode Error | No | A frame or payload failed validation |
| 4003 | Not Authenticated | No | A command came before Identify or Resume, or neither came in time |
| 4004 | Authentication Failed | No | The Identify token is missing or invalid, or doesn't match Identify |
| 4005 | Already Authenticated | No | Identify came after the session started on the same socket |
| 4006 | Session No Longer Valid | No | The session, its replay or its media state is gone, the Resume token isn't accepted, or the room filled up during the join |
| 4009 | Session Timeout | Yes<sup>2</sup> | A deadline passed |
| 4011 | Server Not Found | No | A field in Resume doesn't match the token |
| 4012 | Unknown Protocol | No | Select Protocol didn't pick `quic` |
| 4013 | WebRTC Crashed | Yes | Never sent by the Fluxer voice server. A client resumes on it |
| 4014 | Disconnected | No | The connection was removed or replaced, or its media transport never connected |
| 4015 | Voice Server Crashed | Yes<sup>1</sup> | A media, delivery or output operation failed, or the server is draining, full or can't take the connection |
| 4016 | Unknown Encryption Mode | No | Select Protocol didn't pick `aead_quic_tls13` |
| 4017 | DAVE Required | No | Identify offered no usable DAVE version |
| 4020 | Bad Request | No | A payload value or the order of commands was wrong |
| 4021 | Rate Limited | No | The connection went over a rate |
| 4022 | Disconnected All | No | The call ended |
| 4024 | Voice Session Moved | No | The connection moved to another voice server and this path is no longer needed |
| 4025 | Room Kind Mismatch | No | The token is for a stage and the room on this server is a voice channel, or the reverse |

<sup>1</sup> Only on an established or resuming session, and not after `node_full`, `outbound_encoding_failed`, `voice_server_draining`, `voice_server_unavailable` or `voice_ssrc_clash`. 4024 and 4025 are Fluxer extensions, every other code is a standard code

<sup>2</sup> Only after `session_timeout` on an established or resuming session

Several codes have more than one reason. Match the reason as well as the code. An empty reason means the code alone identifies the cause.

| Reason | Meaning |
| --- | --- |
| `attach_settlement_timeout` | 4009. The room didn't finish attaching the connection in 10 seconds |
| `bad_request` | 4020. A payload or value failed validation |
| `call_terminated` | 4022. The call ended |
| `dave_commit_welcome_timeout` | 4009. The last op 48 chunk didn't come within 30 seconds of the first |
| `dave_control_overloaded` | 4015. The connection fell too far behind on DAVE work for the call group |
| `decode_error` | 4002. A text frame wasn't valid JSON |
| `direct_required` | 4014. The Identify had a grant for a direct mesh but didn't list `direct.v1` in `features` |
| `direct_unavailable` | 4014. The voice channel runs as a direct mesh and direct calls were turned off, or the connection needs the relay server and the voice server has none |
| `delivery_backpressure_exhausted` | 4015. The connection couldn't keep up with required events |
| `first_frame_timeout` | 4009. No Identify or Resume came within 2 seconds of opening, or the time the server sets instead |
| `frame_too_large` | 4020. A frame was over its opcode's size limit |
| `identify_timeout` | 4003. No Identify or Resume within 30 seconds |
| `ingress_full` | 4014. The server had no ingress capacity left for the screen share of this stream connection |
| `invalid_channel_id` | 4002. `channel_id` was missing or not a snowflake |
| `invalid_dave_commit_limit` | 4006. The connection reported too many commits it couldn't apply, or sent too many commits the other members couldn't apply |
| `invalid_dave_commit_welcome` | 4002. An op 28, op 31 or op 48 frame was malformed, or op 48 chunks came out of order |
| `invalid_dave_frame` | 4002. A DAVE frame broke its layout |
| `invalid_dave_proposals` | 4002. An op 27 frame came from the client |
| `invalid_dave_transition_ready` | 4002. An op 23 frame was malformed |
| `invalid_dave_version` | 4017. `max_dave_protocol_version` was absent or `0` for a room with end-to-end encryption |
| `invalid_identify_payload` | 4002. Identify missed a required field, had a field of the wrong type or a bad stream offer |
| `invalid_resume_order` | 4020. Resume came after Identify or after the session started |
| `invalid_resume_payload` | 4002. Resume missed a required field or had a bad `seq_ack` |
| `invalid_server_id` | 4002. `server_id` was neither a snowflake nor a stream key |
| `invalid_select_protocol_order` | 4020. A command came in the wrong state |
| `invalid_select_protocol_payload` | 4002. Select Protocol missed `protocol` or `data`, or had bad codecs |
| `invalid_session_id` | 4002. `session_id` wasn't a valid `connection_id` |
| `invalid_user_id` | 4002. `user_id` wasn't a snowflake |
| `malformed_binary_frame` | 4002. A binary frame had no opcode byte |
| `malformed_frame` | 4002. A JSON frame wasn't exactly `op` and `d` |
| `media_admission_failed` | 4015. The server couldn't set up media for the connection |
| `media_lost` | 4015. The media transport closed after it connected and no new one connected within 20 seconds |
| `media_unreachable` | 4014. The media transport didn't connect within 20 seconds of Ready |
| `missing_server_id` | 4002. `server_id` was empty |
| `missing_session_id` | 4002. `session_id` was empty |
| `missing_token` | 4004. `token` was empty, not a string or too long |
| `missing_user_id` | 4002. `user_id` was empty |
| `node_full` | 4015. The room's server is at its session limit. The room itself still has space |
| `outbound_encoding_failed` | 4015. The server couldn't encode a required event |
| `over_limit` | 4014. The connection kept sending above its limits after the server asked it to send less |
| `output_backpressure_exhausted` | 4015. The socket couldn't take required output |
| `qos_limit` | 4014. The screen share of this stream connection kept going over its quality limits |
| `rate_limited` | 4021, or HTTP 429 on the upgrade. Too many operations or upgrades |
| `room_full` | 4006. The room has the most connections or users it accepts. The main Gateway refuses a full room before the grant, so this only happens when the room fills up during the join |
| `select_protocol_timeout` | 4009. No Select Protocol within 30 seconds of Ready |
| `session_expired` | 4014. The main Gateway session behind the connection expired, and Fluxer removed the connection |
| `session_timeout` | 4009. No Heartbeat for two intervals and 5 seconds |
| `unknown_opcode` | 4001. A text frame used an opcode with no meaning |
| `unsupported_voice_gateway_transport` | HTTP 400 on the upgrade. The request didn't use HTTP/1.1 |
| `unsupported_voice_gateway_version` | HTTP 400 on the upgrade. The query had no version 8 or 9, or an encoding other than `json` |
| `voice_server_draining` | 4015. The server is draining and doesn't host this room, or it ended its drain and closed every call it hosted |
| `voice_server_unavailable` | 4015, or HTTP 503 on the upgrade. The server can't take the connection |
| `voice_ssrc_clash` | 4015. A stage speaker on another node uses one of the connection's SSRCs, so the connection rejoins with new ones |
| `worker_mutation_failed` | 4015. The media service refused a required change |
