---
# SPDX-License-Identifier: AGPL-3.0-or-later
title: Voice
description: How sessions join voice channels, stage channels and calls, and the limits and permissions that apply.
---

Fluxer runs voice over LiveKit. The Gateway places a session in a voice channel and sends it a grant, which the client uses to connect to a media server.

| Surface | Description | Reference |
| --- | --- | --- |
| Guild voice channel | A channel of [type](/http-api/channels/#channel-types) `2` | [Channels](/http-api/channels/) |
| Stage channel | A channel of [type](/http-api/channels/#channel-types) `13` for events with speakers and an audience | [Stage channels](#stage-channels) |
| Private call | The voice channel of a direct message or group DM | [Calls](/http-api/calls/) |
| Stream | A screen share published on an existing connection | [Streams](/http-api/streams/) |
| Entrance sound | A clip played for everyone in a voice channel when you join | [Entrance sounds](/http-api/entrance-sounds/) |
| Soundboard sound | A short clip anyone connected can play for everyone in a voice channel, while the instance has the soundboard on | [Soundboard](/http-api/soundboard/) |
| Voice activity sharing | Whether friends see which voice channel you are in | [User settings](/http-api/users/settings/#modify-voice-activity-sharing) |

## Media transport

No HTTP route returns media or the grant. A client sends [Voice State Update](/gateway/commands/#voice-state-update) and gets a [Voice Server Update](/gateway/events/#voice-server-update). The client connects to its `endpoint` with its `token` over LiveKit. The grant also has an `e2ee_key` when the channel encrypts call media. The server creates that key, and this isn't end-to-end encryption. End-to-end encrypted calls are planned with the [new voice and video system](https://fluxer.com/roadmap#voice-and-video).

A [peer-to-peer](/gateway/events/#peer-to-peer-voice) grant has ICE servers and no `endpoint` or `token`.

LiveKit room and participant names look like this.

| Name | Format |
| --- | --- |
| Guild voice channel room, and the main room of a stage | `guild_{guild_id}_channel_{channel_id}` |
| Stage audience room | `guild_{guild_id}_channel_{channel_id}_s{shard}`, where `shard` starts at 1 |
| Private call room | `dm_channel_{channel_id}` |
| Participant identity | `user_{user_id}_{connection_id}` |

The grant is valid for 600 seconds. It lets the connection publish the microphone with SPEAK, and the camera and screen share with STREAM.

A connection a moderator has deafened can't publish or subscribe.

If `features.voice_enabled` is false in the [instance features](/http-api/instance/#instance-features-object), joining voice fails with `VOICE_TOKEN_FAILED` on that instance.

## Placement

The `channel_id` and `connection_id` you send in Voice State Update decide what happens. For a private call, send a null `guild_id`.

| What you send | Result |
| --- | --- |
| `channel_id` and no `connection_id` | Opens a new connection |
| `channel_id` and a `connection_id` | Updates or moves that connection |
| Null `channel_id` and a `connection_id` | Drops that connection |
| Null `channel_id` and no `connection_id`, in a guild | Refused with `VOICE_MISSING_CONNECTION_ID` |
| Null `channel_id` and no `connection_id`, in a call | Drops every voice connection of the session |

In a voice channel, the server sends [Voice State Update](/gateway/events/#voice-state-update) to every session that can view the channel, and a stage channel follows [its own rules](#who-gets-stage-voice-states). It sends a new grant only when a connection opens, moves or changes region. Changing `self_mute`, `self_video` or `self_stream` sends no grant.

## Guild voice channels

A voice channel has `bitrate`, `user_limit`, `voice_connection_limit`, `rtc_region` and `rtc_p2p` on the [channel object](/http-api/channels/#channel-object).

The default `bitrate` is 64000 and the maximum is 96000. The `AUDIO_BITRATE_128_KBPS`, `AUDIO_BITRATE_256_KBPS` and `AUDIO_BITRATE_384_KBPS` [guild features](/http-api/guilds/#guild-features) raise the maximum to 128000, 256000 and 384000.

### Permissions

| Permission | Effect on voice |
| --- | --- |
| VIEW_CHANNEL and CONNECT | Both are needed to connect, or the join fails with `VOICE_PERMISSION_DENIED` |
| SPEAK | Publish audio, and without it the member joins with `suppress` true |
| STREAM | Publish camera video and streams |
| MUTE_MEMBERS | Apply a moderator mute with the `mute` member field |
| DEAFEN_MEMBERS | Apply a moderator deafen with the `deaf` member field |
| MOVE_MEMBERS | Move a member to another voice channel or disconnect them |
| UPDATE_RTC_REGION | Change the channel's `rtc_region` |

[Modify guild member](/http-api/guild-members/#modify-guild-member) and [Modify current guild member](/http-api/guild-members/#modify-current-guild-member) apply mute, deafen, move and disconnect to every connection the member has in the channel. When a role or overwrite change removes SPEAK or STREAM, the media server mutes the affected tracks at once.

### Capacity

| Condition | Code |
| --- | --- |
| The channel has `user_limit` members (0 is no limit, and on LiveKit 25 is the limit while anyone has a camera on). A member a moderator moves in isn't held to `user_limit`. In a room on the [Fluxer voice server](#fluxer-voice), a member with `MOVE_MEMBERS` in the channel isn't held to it either | `VOICE_CHANNEL_FULL` |
| The member has `voice_connection_limit` connections in the channel (5 by default, 100 at most, 5 in a private call) | `VOICE_CONNECTION_LIMIT_REACHED` |
| 25 members already have a camera on in a LiveKit room. On the [Fluxer voice server](#fluxer-voice) anyone may turn on a camera, and video quality drops as more cameras come on | `VOICE_CAMERA_USER_LIMIT` |
| The member has an active timeout | `VOICE_MEMBER_TIMED_OUT` |
| An unclaimed account joins a one-on-one call or a voice channel in a guild it doesn't own | `VOICE_UNCLAIMED_ACCOUNT` |
| Voice encryption is on, everyone in the channel is `e2ee_capable`, and the session (not a bot) didn't identify with it | `VOICE_E2EE_REQUIRED` |
| The instance's `interaction_tier` is `enforced` and the account isn't [verified](/http-api/users/#account-tiers) | `VOICE_ACCOUNT_VERIFICATION_REQUIRED` |
| An account under 18 joins a voice or stage channel that is 18+, or any voice or stage channel of an 18+ guild | `VOICE_AGE_RESTRICTED` |
| Fluxer couldn't issue a voice token | `VOICE_TOKEN_FAILED` |
| The channel or call is on or starting on the [Fluxer voice server](#fluxer-voice) and the session didn't send `fluxer_voice: true` | `VOICE_E2EE_REQUIRED` |
| The channel or call runs on the Fluxer voice server and its room has 1,024 connections | `VOICE_CHANNEL_FULL` |

A refused join sends no Voice Server Update. The session that asked gets a [Gateway Error](/gateway/opcodes-and-close-codes/#gateway-error) with the code, and the connection stays open.

### <span id="fluxer-voice"></span>Fluxer voice server

The Fluxer voice server is a second voice backend, and it is in testing. While the instance setting `fluxer_voice.enabled` is true, a room uses it when its guild has the `FLUXER_VOICE` [guild feature](/http-api/guilds/#guild-features) or when Fluxer's enrolment picks the call. A room keeps its backend until everyone has left. Channels with `rtc_p2p` stay off the Fluxer voice server, except as a direct mesh while the instance setting `fluxer_voice.direct_mesh` is true, see [peer-to-peer channels](/admin-api/fluxer-voice/#peer-to-peer-channels). A call that asks to start [peer-to-peer](/gateway/events/#peer-to-peer-voice) stays off it too, unless the instance setting `fluxer_voice.scope_p2p` is true and the enrolment picks the call, which then runs end-to-end encrypted on the Fluxer voice server.

A client joins a room on the Fluxer voice server by sending `fluxer_voice: true` in [Voice State Update](/gateway/commands/#voice-state-update), and gets a [Voice Server Update](/gateway/events/#voice-server-update) with `fluxer_voice: true`. Any other session is refused with `VOICE_E2EE_REQUIRED`. When no Fluxer voice server can take the join, it is refused with `VOICE_ENGINE_UNAVAILABLE`, and the call doesn't move to LiveKit. [Fluxer voice](/gateway/events/#fluxer-voice) has the join rules. Media on the Fluxer voice server needs UDP.

Rooms on the Fluxer voice server accept up to 1,024 connections, and the next connection is refused with `VOICE_CHANNEL_FULL`. `user_limit` and `voice_connection_limit` still apply. The limit of 25 members while anyone has a camera on and the limit of 25 cameras apply only to LiveKit rooms. On the Fluxer voice server any member with STREAM may turn on a camera however many people are in the room, and each viewer gets lower video quality or fewer live videos when its connection or device can't keep up.

When a call's region has no Fluxer voice server, the call runs in the Fluxer voice server region nearest to it, and Voice Server Update returns the region used in `region_id`.

### Regions

[List RTC regions](/http-api/channels/#list-rtc-regions) returns the regions the caller can pick for a channel, and the list can be empty. It leaves out [hidden regions](/admin-api/voice/#hidden-regions), which placement still uses. [Modify channel](/http-api/channels/#modify-channel) sets `rtc_region`, which needs the UPDATE_RTC_REGION permission, and a null region lets Fluxer pick one. Instance admins manage regions and voice servers through the [Admin voice resource](/admin-api/voice/), and [run more voice servers](/operator/voice-servers/).

## Stage channels

A stage channel is a voice channel for events, where a few speakers talk to an audience that listens. It has text chat like a voice channel. Every guild can create stage channels unless instance staff gave it the `STAGE_CHANNELS_DISABLED` [feature](/http-api/guilds/#guild-features). In such a guild the routes and commands for stage channels return `STAGE_CHANNELS_UNAVAILABLE`.

A stage is live while its channel has a [stage instance](/http-api/stage-instances/), which has a topic and a start message. [Stage moderators](/http-api/stage-instances/#stage-moderators) start, change and end it. A stage with no speakers and no stage moderator for 5 minutes, or with no stage moderator for about a minute after the last one leaves, [ends on its own](/http-api/stage-instances/#automatic-end).

### Client support

Stage channels (type 13) are in channel lists and channel events for every session and every HTTP request, also for clients that don't support stages. A client without stage support should hide type 13 channels, as Fluxer's apps did before stages.

A user session declares stage support with the `STAGE_CHANNELS` [session flag](/gateway/commands/#session-flags) in Identify, and bots always have it. [Ready](/gateway/events/#ready) always has `stage_channels: true` and `stage_channels_everyone: true`. A session without the flag gets no stage events, no voice states from stage channels, no `stage_instances` and no messages of the stage types 27 to 31. Its [Voice State Update](/gateway/commands/#voice-state-update) to a stage channel is refused with `STAGE_CLIENT_UNSUPPORTED`, and [moving](/http-api/guild-members/#modify-guild-member) a member into a stage returns 400 `STAGE_CLIENT_UNSUPPORTED` when one of the connections moved belongs to such a session.

An HTTP request declares `stage_channels` in the `X-Fluxer-Features` header to change the `REQUEST_TO_SPEAK` and `MODERATE_STAGE` permissions. Without it, role and permission overwrite updates keep the stored bits.

### Speakers and the audience

Every member in a stage is either a speaker or in the audience, and [guild voice states](/http-api/guild-voice-states/#stage-roles) has the four combinations of `suppress` and `request_to_speak_timestamp`. Speakers can publish audio, and also video while the stage has at most `max_stage_video_channel_users` participants (the [guild field](/http-api/guilds/#guild-object), 300 by default). The audience can only listen and watch.

Everyone joins in the audience, also stage moderators. A stage moderator or a member with `MUTE_MEMBERS` can become a speaker at any time, also before the stage starts, and a moderator who starts the stage while connected to it becomes a speaker.

| To | Who | How |
| --- | --- | --- |
| Raise or lower a hand | An audience member with `REQUEST_TO_SPEAK` | [Modify current user voice state](/http-api/guild-voice-states/#modify-current-user-voice-state) with a timestamp or null |
| Invite someone to speak | A stage moderator or a member with `MUTE_MEMBERS` | [Modify user voice state](/http-api/guild-voice-states/#modify-user-voice-state) with `suppress: false` |
| Accept or decline an invite | The invited member | Modify current user voice state with a null timestamp or `suppress: false` to accept, or with `suppress: true` to decline |
| Become a speaker | A stage moderator or a member with `MUTE_MEMBERS` | Modify current user voice state with `suppress: false` |
| Move a speaker to the audience | The speaker, a stage moderator or a member with `MUTE_MEMBERS` | `suppress: true` on either route |

A stage has at most 50 speakers, counting open invites, and at most 1,000 raised hands. A moderator mute stays on a member who moves to the audience and applies again when they speak. Deafening a member in a stage needs `DEAFEN_MEMBERS` for the guild, because the channel-level bit has no effect in stages.

### Stage permissions

`SPEAK`, `USE_VAD`, `PRIORITY_SPEAKER` and `DEAFEN_MEMBERS` have no effect in a stage channel and are left out of its computed permissions. Speaking depends on the member's role, and `REQUEST_TO_SPEAK` decides who can raise a hand.

| Permission | Effect in a stage |
| --- | --- |
| VIEW_CHANNEL and CONNECT | Both are needed to join |
| REQUEST_TO_SPEAK | Raise a hand |
| STREAM | Share a screen or camera as a speaker |
| MUTE_MEMBERS | Invite members to speak, make bots speakers and move speakers to the audience |
| MOVE_MEMBERS | Move or disconnect members, and join past `user_limit` |
| MODERATE_STAGE | Makes a [stage moderator](/http-api/stage-instances/#stage-moderators), who can also join past `user_limit` |
| MANAGE_CHANNELS, MUTE_MEMBERS and MOVE_MEMBERS | All three together also make a stage moderator |

Losing moderator rights moves nobody to the audience. Losing `VIEW_CHANNEL` or `CONNECT` disconnects the member as in a voice channel, and losing `REQUEST_TO_SPEAK` keeps a hand that is already raised.

### Who gets stage voice states

Speakers and promotions use [Voice State Update](/gateway/events/#voice-state-update) like a voice channel. In a guild with fewer than 5,000 members, every session with stage support that can view the channel gets them. In a larger guild only the sessions that watch the stage get them, grouped once a second, as [stage event filtering](/gateway/event-filtering/#stages) describes. A speaker who moves to the audience gets one last Voice State Update with `suppress: true`, after which only the rules below apply to them.

An audience member's voice state goes only to their own sessions. A raised hand, an invite and a declined invite also go to the sessions of stage moderators who can view the channel. Everyone else gets the audience size from [Stage Counts Update](/gateway/events/#stage-counts-update), and the audience list from the `stage_audience` field of [Lazy Request](/gateway/commands/#guild-subscription-object). [Guild Create](/gateway/events/#guild-create) and [Passive Updates](/gateway/events/#passive-updates) follow the same rules, and in a large guild Guild Create has stage voice states only for the stages the session is in.

### Stage capacity

| Condition | Code |
| --- | --- |
| The stage has `user_limit` participants, or the instance limit when `user_limit` is 0 | `STAGE_FULL` |
| The guild's stages together have the instance's audience limit | `STAGE_FULL` |
| The session didn't set the `STAGE_CHANNELS` flag | `STAGE_CLIENT_UNSUPPORTED` |
| The guild has `STAGE_CHANNELS_DISABLED` | `STAGE_CHANNELS_UNAVAILABLE` |
| The member has an active timeout | `VOICE_MEMBER_TIMED_OUT` |
| A speaker joins the stage again from another session while still connected | `VOICE_CONNECTION_LIMIT_REACHED` |

A stage on the [Fluxer voice server](#fluxer-voice) has no instance limit and no guild audience limit. Only `user_limit` applies there, where 0 is no limit, and a member with `MOVE_MEMBERS` in the channel, a stage moderator, or one a moderator moves in, isn't held to it.

A user has one connection in a stage. An audience member's second join replaces the first. A speaker's second join is refused, so leave the stage on the first session before joining from another. When many people join at once, the Gateway can wait up to 3 seconds before it sends the grant for a join. A join that would wait longer gets a place in line and [Voice Join Queued](/gateway/events/#voice-join-queued), and the client sends the join again after `retry_after_ms`, with a little random delay added. People in line get in first come, first served, and a long line waits longer, not fails.

### Stage media

A stage is never [peer-to-peer](/gateway/events/#peer-to-peer-voice) and never encrypts call media, and the `VOICE_E2EE` feature has no effect on it. `rtc_p2p` and `voice_connection_limit` are ignored. The `bitrate` is 8000 to 64000 and the [audio bitrate features](/http-api/guilds/#guild-features) don't raise it.

An audience grant can only subscribe, and the audience is hidden from everyone else in the room. A large audience is split over audience rooms, and [Voice Server Update](/gateway/events/#voice-server-update) has the `room` and `shard` of the grant. In an audience room, each speaker is a participant with the identity `m:{user_id}` and the `fluxer.user_id` attribute. The stage relay publishes these participants. It joins the main room as a hidden listener, takes each speaker's tracks and sends the same RTP packets into every audience room, so a listener in an audience room hears the speakers with one hop of extra delay. It marks the packets with the speaker's audio level, so the voice server in the audience room shows who is speaking. Video from speakers is sent at the lowest quality.

Audience rooms are placed in the listener's own region. Changing the stage's `rtc_region` moves only the main room: speakers get a new Voice Server Update for the new server, the audience in the main room gets one too, spread over a few seconds, and the relay follows the main room. Listeners in audience rooms keep their connection.

Becoming a speaker keeps the connection when it is already up in the main room: the voice server updates its permissions in place, you can publish right away and no Voice Server Update comes. When the connection is in an audience room, or has not connected yet, becoming a speaker sends a new Voice Server Update for the main room. Connect with it first, and leave the old room once the new connection is up. Moving to the audience keeps the connection and takes away publishing, and you publish nothing from then on. If you move to the audience before the speaker grant was used, a new Voice Server Update brings an audience grant, and a connection made with the old speaker grant is closed.

## Private calls

A private call has no moderators, permission overwrites or moderator actions. The [Calls resource](/http-api/calls/) rings recipients and changes the region, and [Call Create](/gateway/events/#call-create), [Call Update](/gateway/events/#call-update) and [Call Delete](/gateway/events/#call-delete) send the call state. Joining and leaving use the Voice State Update command. A private call has no `bitrate` and runs at 64000.

A recipient's [incoming call flags](/http-api/users/#incoming-call-flags) decide whether the call rings for them. [Ring call recipients](/http-api/calls/#ring-call-recipients) skips recipients the flags exclude and still returns 204.

## Streams

A stream publishes screen share tracks on the member's existing connection, with no new connection or grant. The client sets `self_stream` on that connection with Voice State Update. A connection without STREAM always has `self_stream` and `self_video` false.

A viewer's Voice State Update lists the streams it watches in `viewer_stream_keys`, and moving channels clears the list. The [stream key](/http-api/streams/#stream-key) ends in the publisher's `connection_id`. The [Streams resource](/http-api/streams/) sets a stream's region and uploads and returns preview images.

## Entrance sounds

An account uploads [entrance sounds](/http-api/entrance-sounds/#clip-limits) and assigns one to each [scope](/http-api/entrance-sounds/#entrance-sound-scopes), and the client picks which one to play. [Play entrance sound](/http-api/entrance-sounds/#play-entrance-sound) needs a voice state in the channel and sends [ENTRANCE_SOUND_PLAY](/gateway/events/#entrance-sound-play) to every other account in it. Each of those accounts gets it on every session, and a client checks `channel_id` before playing it.

## Soundboard

The soundboard is off unless the instance sets `soundboard_enabled` in its Fluxer voice configuration. While it is on, [Send soundboard sound](/http-api/soundboard/#send-soundboard-sound) and [Send custom call sound](/http-api/soundboard/#send-custom-call-sound) need a voice state in the channel and send [VOICE_CHANNEL_EFFECT_SEND](/gateway/events/#voice-channel-effect-send) to everyone in it, the sender included. Each client checks `channel_id`, fetches the clip from the Media Proxy at `/soundboard-sounds/{sound_id}` and plays it locally, so nothing goes through the voice engine. An entrance sound is the `join_sound` of your [guild settings](/http-api/users/settings/#user-guild-settings-object), which picks a default sound, a guild sound or one of your [legacy sounds](/http-api/soundboard/#legacy-sounds).

## Voice activity sharing

[Modify voice activity sharing](/http-api/users/settings/#modify-voice-activity-sharing) sets the default and changes every existing friendship to match. The values show as `share_voice_activity` and `friend_shares_voice_activity` on the [relationship object](/http-api/users/relationships/#relationship-object). The setting doesn't hide voice state, and every session that can view the channel still gets the [voice state](/gateway/events/#voice-state-object).
