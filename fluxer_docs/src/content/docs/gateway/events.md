---
# SPDX-License-Identifier: AGPL-3.0-or-later
title: Gateway events
description: Every Gateway Dispatch event with its payload and who receives it.
---

A Dispatch tells a [Gateway](/gateway/overview/) session that something changed or replies to one of its commands. It has [opcode](/gateway/opcodes-and-close-codes/#opcodes) 0, an event name in `t` and the event payload in `d`.

## Dispatch envelope

| Field | Type | Description |
| --- | --- | --- |
| op | integer | Value 0 |
| t | string | Uppercase event name |
| s | integer | Non-negative session sequence |
| d | any | Payload defined for the event in `t` |

```json
{
  "op": 0,
  "t": "MESSAGE_CREATE",
  "s": 17,
  "d": { }
}
```

[Ready](#ready) has sequence 1 and each live Dispatch after it adds one. Replayed Dispatches keep their original sequence and can have gaps. The sequence counts Dispatches for one session and says nothing about order across shards or HTTP requests.

## Dispatch delivery

[Event filtering](/gateway/event-filtering/) decides which sessions receive each Dispatch. A user session without the [`CHANNEL_THREADS`](/gateway/threads/#session-flag) flag also gets reduced payloads and no thread events.

Most guild events have a `guild_id`. [Guild Create](#guild-create), [Guild Sync](#guild-sync) and [Guild Delete](#guild-delete) use `id`, and [Guild Counts Update](#guild-counts-update) and [Channel Member Counts Update](#channel-member-counts-update) have `guild_id` on each entry.

The session that made a change receives the Dispatch like any other session. The one exception is a guild-channel reaction, where the request's `session_id` excludes that session from [Message Reaction Add](#message-reaction-add) and [Message Reaction Remove](#message-reaction-remove).

[Resume](/gateway/commands/#resume) replays every Dispatch except [Ready](#ready) and the following live-only events:

- [Guild Sync](#guild-sync)
- [Guild Member List Update](#guild-member-list-update)
- [Guild Members Chunk](#guild-members-chunk)
- [Thread List Sync](/gateway/threads/#thread-list-sync)
- [Thread Member List Update](/gateway/threads/#thread-member-list-update)
- [Stage Audience List Update](#stage-audience-list-update)
- [Voice Join Queued](#voice-join-queued)

A single Dispatch over about 2 MiB is sent but [never kept for replay](/gateway/limits-and-rate-limits/#replay-and-backpressure).

## Dispatch events

| Event | Description |
| --- | --- |
| [Ready](#ready) | The initial session state after a successful Identify |
| [Resumed](#resumed) | Replay after a Resume is finished |
| [Sessions Replace](#sessions-replace) | The account's live sessions changed |
| [Auth Session Change](#auth-session-change) | A password change replaced the authentication session |
| [Rate Limited](#rate-limited) | A bot asked for a full member list too often |
| [User Update](#user-update) | The current user's account record changes |
| [User Settings Update](#user-settings-update) | The current user's account-wide settings change |
| [User Guild Settings Update](#user-guild-settings-update) | One guild notification record changes |
| [User Note Update](#user-note-update) | The current user writes or clears a private note |
| [User Pinned DMs Update](#user-pinned-dms-update) | The current user's pinned private channel set is replaced |
| [User Connections Update](#user-connections-update) | The current user's external connection set is replaced |
| [WebAuthn Credentials Update](#webauthn-credentials-update) | The current user's WebAuthn credential set is replaced |
| [Relationship Add](#relationship-add) | The current user gains a relationship |
| [Relationship Update](#relationship-update) | One of the current user's relationships changes |
| [Relationship Remove](#relationship-remove) | The current user loses a relationship |
| [Saved Message Create](#saved-message-create) | The current user saves a message |
| [Saved Message Delete](#saved-message-delete) | The current user unsaves a message |
| [Recent Mention Delete](#recent-mention-delete) | The current user removes a recent mention |
| [Favorite Meme Create](#favorite-meme-create) | The current user saves a meme |
| [Favorite Meme Update](#favorite-meme-update) | One of the current user's memes changes |
| [Favorite Meme Delete](#favorite-meme-delete) | The current user deletes a meme |
| [Operator Pass Update](#operator-pass-update) | The current user's Operator Passes change, on fluxer.com only |
| [Guild Create](#guild-create) | A guild becomes available to the session |
| [Guild Sync](#guild-sync) | A subscribed session receives the guild's full current state again |
| [Guild Update](#guild-update) | A guild's configuration changes |
| [Guild Delete](#guild-delete) | A guild leaves the session's visibility or becomes unavailable |
| [Guild Health Update](#guild-health-update) | A connected guild slows down or recovers |
| [Guild Role Create](#guild-role-create) | A role is created in a guild |
| [Guild Role Update](#guild-role-update) | One role changed |
| [Guild Role Update Bulk](#guild-role-update-bulk) | Several roles changed at once |
| [Guild Role Delete](#guild-role-delete) | A role is deleted from a guild |
| [Guild Emojis Update](#guild-emojis-update) | A guild's emojis change |
| [Guild Stickers Update](#guild-stickers-update) | A guild's stickers change |
| [Guild Soundboard Sound Create](#guild-soundboard-sound-create) | A soundboard sound is created in a guild |
| [Guild Soundboard Sound Update](#guild-soundboard-sound-update) | A guild soundboard sound changes |
| [Guild Soundboard Sound Delete](#guild-soundboard-sound-delete) | A soundboard sound is deleted from a guild |
| [Guild Soundboard Sounds Update](#guild-soundboard-sounds-update) | Several guild soundboard sounds change at once |
| [Soundboard Sounds](#soundboard-sounds) | The answer to Request Soundboard Sounds for one guild |
| [Channel Create](#channel-create) | A channel becomes visible to the session |
| [Channel Update](#channel-update) | A visible channel changes |
| [Channel Update Bulk](#channel-update-bulk) | One operation changes several channels together |
| [Channel Delete](#channel-delete) | A channel leaves the session's visibility |
| [Channel Recipient Add](#channel-recipient-add) | A user joins a group direct message the session belongs to |
| [Channel Recipient Remove](#channel-recipient-remove) | A user leaves a group direct message the session belongs to |
| [Webhooks Update](#webhooks-update) | The webhook set of a viewable guild channel changes |
| [Invite Create](#invite-create) | An invite is created |
| [Invite Delete](#invite-delete) | An invite is deleted |
| [Thread Create](/gateway/threads/#thread-create) | A thread is created or the session is added to one |
| [Thread Update](/gateway/threads/#thread-update) | A visible thread changes |
| [Thread Delete](/gateway/threads/#thread-delete) | A thread is deleted |
| [Thread List Sync](/gateway/threads/#thread-list-sync) | The session's active thread set is replaced |
| [Thread Member Update](/gateway/threads/#thread-member-update) | The session's own thread membership changes |
| [Thread Members Update](/gateway/threads/#thread-members-update) | Users join or leave a thread |
| [Thread Member List Update](/gateway/threads/#thread-member-list-update) | A subscribed thread member list changed |
| [Forum Unreads](/gateway/threads/#forum-unreads) | Unread counts for forum posts are returned |
| [Guild Member Add](#guild-member-add) | A user becomes a member of a connected guild |
| [Guild Member Update](#guild-member-update) | A member's guild state or public user representation changes |
| [Guild Member Remove](#guild-member-remove) | A user stops being a member of a connected guild |
| [Guild Members Chunk](#guild-members-chunk) | The answer to Request Guild Members |
| [Guild Member List Update](#guild-member-list-update) | A subscribed member list changed |
| [Guild Audit Log Entry Create](#guild-audit-log-entry-create) | An audit log entry is written in a guild |
| [Guild Ban Add](#guild-ban-add) | A guild ban is created |
| [Guild Ban Remove](#guild-ban-remove) | A guild ban is removed |
| [Presence Update](#presence-update) | One visible presence changes |
| [Passive Updates](#passive-updates) | Channel `last_message_id` values or voice states changed for one passive session |
| [Message Create](#message-create) | A visible message is created |
| [Message Update](#message-update) | A message changed |
| [Message Delete](#message-delete) | One visible message is deleted |
| [Message Delete Bulk](#message-delete-bulk) | Several messages in one channel are deleted together |
| [Message ACK](#message-ack) | The current user's read state advances for a channel |
| [Message Reaction Add](#message-reaction-add) | A user adds a reaction to a message |
| [Message Reaction Add Many](#message-reaction-add-many) | Several reactions grouped into one event |
| [Message Reaction Remove](#message-reaction-remove) | One user's reaction is removed from a message |
| [Message Reaction Remove All](#message-reaction-remove-all) | Every reaction is removed from a message at once |
| [Message Reaction Remove Emoji](#message-reaction-remove-emoji) | Every reaction using one emoji is removed from a message |
| [Message Poll Vote Add](#message-poll-vote-add) | A user votes for a poll answer |
| [Message Poll Vote Add Many](#message-poll-vote-add-many) | Several poll votes grouped into one event |
| [Message Poll Vote Remove](#message-poll-vote-remove) | A user removes a vote from a poll answer |
| [Message Poll Vote Remove Many](#message-poll-vote-remove-many) | Several removed poll votes grouped into one event |
| [Typing Start](#typing-start) | A visible user begins typing in a channel |
| [Channel Pins Update](#channel-pins-update) | A channel's most recent pin time changes |
| [Channel Pins ACK](#channel-pins-ack) | The current user acknowledges a channel's pins |
| [Voice State Update](#voice-state-update) | A guild or call participant's voice state changes |
| [Voice Server Update](#voice-server-update) | The session receives or replaces its own voice grant |
| [Voice Signal](#voice-signal) | A signalling message from another peer-to-peer connection |
| [Entrance Sound Play](#entrance-sound-play) | A participant's entrance sound plays in a voice channel |
| [Voice Channel Effect Send](#voice-channel-effect-send) | Someone plays a soundboard sound or their entrance sound in your voice channel, while the soundboard is on |
| [Voice Join Queued](#voice-join-queued) | A stage join must be sent again later |
| [Stage Instance Create](#stage-instance-create) | A stage goes live |
| [Stage Instance Update](#stage-instance-update) | A live stage changes |
| [Stage Instance Delete](#stage-instance-delete) | A stage ends |
| [Stage Counts Update](#stage-counts-update) | The speaker, audience or raised hand count of a stage changes |
| [Stage Audience List Update](#stage-audience-list-update) | A subscribed stage audience list changed |
| [Call Create](#call-create) | A private channel call begins or becomes visible |
| [Call Update](#call-update) | The ringing set, participant roster, or region of a call changes |
| [Call Delete](#call-delete) | A call ends or becomes unavailable |
| [Guild Counts Update](#guild-counts-update) | Member and online counts are returned for connected guilds |
| [Channel Member Counts Update](#channel-member-counts-update) | Per-channel member and online counts are returned for one guild |

## Session and current user

### <span id="ready-object"></span>READY

The session's initial state, sent once after a successful [Identify](/gateway/commands/#identify).

| Field | Type | Description |
| --- | --- | --- |
| session_id | string | Identifier for [Resume](/gateway/commands/#resume) |
| version | integer | Gateway API version the connection negotiated, always `1` |
| user | [user](/http-api/users/#user-object) object | The authenticated account in its private representation |
| guilds<sup>1</sup> | array[[guild ready object](#guild-ready-object)] | The session's guilds |
| private_channels | array[[channel](/http-api/channels/#channel-object) object] | Direct message and group direct message channels |
| relationships<sup>2</sup> | array[[relationship](/http-api/users/relationships/#relationship-object) object] | The account's relationships |
| presences<sup>3</sup> | array[[presence object](#presence-object)] | Visible presences at connection time |
| users<sup>2</sup> | array[[partial user](/http-api/users/#partial-user-object) object] | Users referenced by the payload |
| sessions | array[[session presence object](#session-presence-object)] | Every live session of the account, after a combined `all` entry |
| read_states | array[[read state](/http-api/read-states/#read-state-object) object] | Per-channel read state |
| user_settings | ?[user settings](/http-api/users/#user-settings-object) object | Account-wide settings |
| user_guild_settings | array[[user guild settings](/http-api/users/settings/#user-guild-settings-object) object] | Per-guild notification settings |
| notes | map[snowflake, string] | Private notes keyed by user ID |
| pinned_dms | array[snowflake] | Pinned private channel IDs |
| favorite_memes? | array[[meme](/http-api/memes/#meme-object) object] | Saved memes, the newest 1000, and empty for sessions with the `FAVORITES` [session flag](/gateway/commands/#session-flags). Missing when they could not be loaded |
| favorites? | [favorites state](/http-api/favorites/#favorites-state-object) object | Only for sessions with the `FAVORITES` session flag. If it could not be loaded it is missing, and the client fetches it with [Get favorites state](/http-api/favorites/#get-favorites-state) |
| webauthn_credentials | array[[WebAuthn credential object](#webauthn-credential-object)] | Registered WebAuthn credentials |
| rtc_regions | array[[RTC region object](#rtc-region-object)] | Voice regions you can pick, starting with `automatic`, without [hidden regions](/admin-api/voice/#hidden-regions) |
| country_code | string | Country of the connecting address, `US` when unknown |
| geoip_country_code | ?string | Country of the connecting address, null when unknown |
| latitude? | string | Latitude of the connecting address as a decimal string |
| longitude? | string | Longitude of the connecting address as a decimal string |
| auth_session_id_hash? | string | Base64url hash identifying the authentication session |
| static_client_session_id? | string | A lowercase UUID derived from the authentication session, sent when the session isn't a bot and the instance has `enabled` on in its Fluxer voice configuration |
| shard? | array[integer] | The accepted `[shard_id, shard_count]` pair, when Identify sent one |
| stage_channels | boolean | Always `true`, the Gateway supports [stage channels](/voice/#stage-channels) |
| stage_channels_everyone | boolean | Always `true`, every guild without `STAGE_CHANNELS_DISABLED` has stage channels |
| stage_voice_states? | boolean | `true` when the Gateway honours the `STAGE_VOICE_STATES` [session flag](/gateway/commands/#session-flags) for this session. See [stage voice states](/gateway/event-filtering/#stage-voice-states) |
| _timings? | object | HTTP-side timing breakdown, only for a staff account |
| _timings_gw? | object | Gateway-side timing breakdown, only for a staff account |

<sup>1</sup> On a bot session every entry is `{"id": "...", "unavailable": true}`, and a [Guild Create](#guild-create) or [Guild Delete](#guild-delete) for each one follows Ready

<sup>2</sup> Relationships in Ready have no `user`, and each guild member's `user` has only `id`. The full accounts are in `users`. A bot gets an empty `users`, its Guild Create burst after Ready has members with the same `{"id": "..."}` user, and it fetches the accounts with [Request Guild Members](/gateway/commands/#request-guild-members). A later Guild Create and every Guild Sync have full members.

<sup>3</sup> Always empty for a bot session

Shortly after Ready, the session gets a [Call Create](#call-create) for each private channel with a call.

#### Guild ready object

The guild state in Ready, [Guild Create](#guild-create) and [Guild Sync](#guild-sync).

| Field | Type | Description |
| --- | --- | --- |
| id | snowflake | Guild ID |
| properties | [guild](/http-api/guilds/#guild-object) object | Guild record without its roles, channels, emojis, stickers or members |
| roles | array[[guild role](/http-api/permissions/#guild-role-object) object] | Every role in the guild |
| channels | array[[channel](/http-api/channels/#channel-object) object] | Channels the session can view |
| emojis | array[[guild emoji](/http-api/guild-emojis/#guild-emoji-object) object] | Every emoji in the guild |
| stickers | array[[guild sticker](/http-api/guild-stickers/#guild-sticker-object) object] | Every sticker in the guild |
| soundboard? | boolean | `true` when the soundboard is on for the guild through [the Fluxer voice rollout](/admin-api/fluxer-voice/#soundboard), absent otherwise |
| soundboard_sounds? | array[[soundboard sound](/http-api/soundboard/#soundboard-sound-object) object] | Every soundboard sound in the guild, sent only when `soundboard` is `true` and the guild has sounds |
| members<sup>1</sup> | array[[guild member](/http-api/guild-members/#guild-member-object) object] | The members the session needs immediately |
| member_count | integer | Total member count |
| online_count | integer | Members with a live session and a status other than `offline` or `invisible` |
| presences<sup>2</sup> | array[[presence object](#presence-object)] | Always an empty array |
| voice_states<sup>4</sup> | array[[voice state object](#voice-state-object)] | Voice states in channels the session can view |
| joined_at | ?ISO8601 timestamp | When the account joined the guild, null when it is not a member |
| unavailable? | boolean | Whether the guild is unavailable |
| visiting? | boolean | Whether the account is [visiting](/http-api/guilds/#visiting-guilds) the guild without being a member |
| unavailable_hidden? | boolean | Whether an unavailable guild is hidden from the client |
| threads?<sup>3</sup> | array[[thread](/http-api/threads/#thread-object) object] | [Active threads](/gateway/threads/#guild-threads) the user joined and can view, or every one a bot can view |
| stage_instances?<sup>5</sup> | array[[stage instance](/http-api/stage-instances/#stage-instance-object) object] | The live stages in channels the session can view |
| stage_counts?<sup>5</sup> | array[[stage count object](#stage-count-object)] | The counts of stage channels the session can view that have a live stage or people in the audience |

<sup>1</sup> Only the session's own member and the members in `voice_states`. Use [Request Guild Members](/gateway/commands/#request-guild-members) or a member list from [Lazy Request](/gateway/commands/#lazy-request) for the rest

<sup>2</sup> Presences arrive as [Presence Update](#presence-update)

<sup>3</sup> Only for a session with [thread access](/gateway/threads/#session-flag)

<sup>4</sup> For a stage channel, only speakers and the session's own voice states. A [stage moderator](/http-api/stage-instances/#stage-moderators) also gets the audience members with a raised hand or an open invite

<sup>5</sup> Only for a session with the `STAGE_CHANNELS` [session flag](/gateway/commands/#session-flags) or a bot, and empty when the guild has no live stage

An unavailable guild has only `id`, `unavailable: true` and, when hidden, `unavailable_hidden: true`.

#### Session presence object

| Field | Type | Description |
| --- | --- | --- |
| session_id | string | Session identifier, or `all` for the combined entry |
| status | string | `online`, `idle`, `dnd`, `invisible` or `offline` |
| afk | boolean | Whether the session is away |
| mobile | boolean | Whether the session is mobile |

The first entry is always `all`, with the account's combined status.

#### WebAuthn credential object

| Field | Type | Description |
| --- | --- | --- |
| id | string | Credential ID |
| name | string | Credential name |
| created_at | ISO8601 timestamp | When the credential was registered |
| last_used_at | ?ISO8601 timestamp | When the credential was last used |
| rp_id | string | The domain the passkey was created for, as in the [WebAuthn credential object](/http-api/users/mfa/#webauthn-credential-object) |

#### RTC region object

| Field | Type | Description |
| --- | --- | --- |
| id | string | Region ID |
| name | string | Human-readable region name |
| emoji | string | Region emoji |

The first entry is always `automatic`, which lets Fluxer pick the region. The rest are sorted by distance from the `latitude` and `longitude` in the [Identify properties](/gateway/commands/#identify-properties-object), or by ID when those are missing.

### RESUMED

Sent after a successful [Resume](/gateway/commands/#resume) has replayed the missed Dispatches. Its `s` is the current sequence and the next live Dispatch adds one.

| Field | Type | Description |
| --- | --- | --- |
| _timings_gw? | object | Gateway-side timing breakdown, only for a staff account |

### <span id="sessions-replace"></span>SESSIONS_REPLACE

The account's live sessions changed. The payload is an array of every [session presence object](#session-presence-object), and it replaces the `sessions` list from [Ready](#ready).

### <span id="auth-session-change"></span>AUTH_SESSION_CHANGE

A password change replaced the account's authentication session.

| Field | Type | Description |
| --- | --- | --- |
| old_auth_session_id_hash | string | Base64url hash of the replaced authentication session |
| new_auth_session_id_hash | string | Base64url hash of the new authentication session |

Fluxer closes the Gateway sessions of the old authentication session before it sends this event, and they never receive it.

### <span id="rate-limited"></span>RATE_LIMITED

The Gateway refused a command because of a rate limit. Only the connection that sent it receives this.

- Opcode `8`: a bot sent [Request Guild Members](/gateway/commands/#request-guild-members) for the full member list of a guild more than once in 30 seconds. The session stays open.
- Opcode `2`: a bot Identify went over the [session start limit](/gateway/limits-and-rate-limits/#session-lifecycle). No session exists yet, so the payload has no `s`, and a close with `4008` follows. Wait at least `retry_after` before the next Identify.

| Field | Type | Description |
| --- | --- | --- |
| opcode | integer | The refused opcode, `8` or `2` |
| retry_after | number | Seconds until you can retry |
| meta | object | For opcode `8`, `guild_id`, plus `nonce` when the request had one. Empty for opcode `2` |

### <span id="user-update"></span>USER_UPDATE

The current user's account changed. The payload is the [user object](/http-api/users/#user-object) in its private representation.

### <span id="user-settings-update"></span>USER_SETTINGS_UPDATE

The current user's settings changed. The payload is the [user settings object](/http-api/users/#user-settings-object).

### <span id="user-guild-settings-update"></span>USER_GUILD_SETTINGS_UPDATE

The notification settings for one guild changed. The payload is that guild's [user guild settings object](/http-api/users/settings/#user-guild-settings-object).

### <span id="user-note-update"></span>USER_NOTE_UPDATE

The current user wrote or cleared a private note.

| Field | Type | Description |
| --- | --- | --- |
| id | snowflake | User the note is about |
| note | string | Note text, empty when cleared |

### <span id="user-pinned-dms-update"></span>USER_PINNED_DMS_UPDATE

The pinned private channels changed. The payload is an array of every pinned channel ID in order, and it replaces `pinned_dms` from [Ready](#ready).

### <span id="user-connections-update"></span>USER_CONNECTIONS_UPDATE

The current user's external connections changed.

| Field | Type | Description |
| --- | --- | --- |
| connections | array[connection object] | Every connection on the account |

### <span id="webauthn-credentials-update"></span>WEBAUTHN_CREDENTIALS_UPDATE

The current user's passkeys changed. The payload is an array of every [WebAuthn credential object](#webauthn-credential-object), and it replaces `webauthn_credentials` from [Ready](#ready).

### <span id="relationship-add"></span>RELATIONSHIP_ADD

The current user has a new relationship.

| Field | Type | Description |
| --- | --- | --- |
| id | snowflake | The other user's ID |
| type | integer | [Relationship type](/http-api/users/relationships/#relationship-types) |
| user | [partial user](/http-api/users/#partial-user-object) object | The other user |
| since? | ISO8601 timestamp | When the relationship was created |
| nickname | ?string | Private nickname for the other user |
| share_voice_activity | boolean | Whether the current user shares voice activity with this friend |
| friend_shares_voice_activity<sup>1</sup> | boolean | Whether the other user shares voice activity with the current user |

<sup>1</sup> Only accurate in a Relationship Update sent by [Modify voice activity sharing](/http-api/users/settings/#modify-voice-activity-sharing). [List relationships](/http-api/users/relationships/#list-relationships) always has the real value.

### <span id="relationship-update"></span>RELATIONSHIP_UPDATE

A relationship changed. The payload has the same fields as [Relationship Add](#relationship-add).

### <span id="relationship-remove"></span>RELATIONSHIP_REMOVE

A relationship ended.

| Field | Type | Description |
| --- | --- | --- |
| id | snowflake | The other user's ID |

### <span id="saved-message-create"></span>SAVED_MESSAGE_CREATE

The current user saved a message. The payload is the [message object](/http-api/messages/#message-object).

### <span id="saved-message-delete"></span>SAVED_MESSAGE_DELETE

The current user unsaved a message.

| Field | Type | Description |
| --- | --- | --- |
| message_id | snowflake | The message that is no longer saved |

### <span id="recent-mention-delete"></span>RECENT_MENTION_DELETE

The current user removed a message from their recent mentions.

| Field | Type | Description |
| --- | --- | --- |
| message_id | snowflake | The message removed from recent mentions |

### <span id="favorite-meme-create"></span>FAVORITE_MEME_CREATE

The current user saved a meme. The payload is the [meme object](/http-api/memes/#meme-object).

### <span id="favorite-meme-update"></span>FAVORITE_MEME_UPDATE

One of the current user's memes changed. The payload is the [meme object](/http-api/memes/#meme-object).

### <span id="favorite-meme-delete"></span>FAVORITE_MEME_DELETE

The current user deleted a meme.

| Field | Type | Description |
| --- | --- | --- |
| meme_id | snowflake | The deleted meme |

### <span id="favorite-item-create"></span>FAVORITE_ITEM_CREATE

The current user favorited something.

| Field | Type | Description |
| --- | --- | --- |
| item | [favorites item](/http-api/favorites/#favorite-item-object) object | The new item |
| version | snowflake | The collection version after the change |
| nonce | ?string | The `nonce` sent with [Favorite an item](/http-api/favorites/#favorite-an-item) |

### <span id="favorite-item-update"></span>FAVORITE_ITEM_UPDATE

One favorite changed. The payload has `item` and `version`.

### <span id="favorite-items-update"></span>FAVORITE_ITEMS_UPDATE

Up to 100 favorites changed at once, for example when older saved items were brought in. The payload has `items` and `version`.

### <span id="favorite-item-delete"></span>FAVORITE_ITEM_DELETE

The current user unfavorited items. The payload has `item_ids` and `version`.

For [bookmarked messages](/http-api/favorites/#bookmarked-messages) the payload has `kind` set to `message` and no `version`:

| Field | Type | Description |
| --- | --- | --- |
| kind | string | `message` |
| item_ids | array[snowflake] | The bookmarks that were removed |
| message_ids | array[snowflake] | The messages that are no longer bookmarked. Empty when only an older copy of a still bookmarked message was removed |
| resync | boolean | When true, too many bookmarks were removed at once and both lists are empty. Reload your bookmarks and forget which messages you knew to be bookmarked |

[Favorite Item Create](#favorite-item-create) and [Favorite Item Update](#favorite-item-update) have a [bookmarked message](/http-api/favorites/#bookmarked-message-object) object in `item` and no `version` when the item is a bookmark.

### <span id="favorites-state-update"></span>FAVORITES_STATE_UPDATE

The [favorites state](/http-api/favorites/#favorites-state-object) changed, with `resync` added. When `resync` is true, fetch [Get favorites boot items](/http-api/favorites/#get-favorites-boot-items) again and replace your copy of the collection with the result.

### <span id="operator-pass-update"></span>OPERATOR_PASS_UPDATE

The current user's Operator Passes or Pass it on offers changed. Only fluxer.com sends this event. The payload is the same object that `GET /v1/operator-pass/passes` returns, with the passes the account has and its open offers.

## Guilds and channels

### <span id="guild-create"></span>GUILD_CREATE

A guild became available to the session, for example after joining it or when an unavailable guild recovers. The payload is a [guild ready object](#guild-ready-object).

Replace your stored `roles`, `channels`, `emojis`, `stickers`, `soundboard_sounds`, `voice_states` and `threads` for the guild with the new arrays. `members` is partial, and you add or update those members and keep the others.

A later Guild Create without `visiting` means the account joined.

### <span id="guild-sync"></span>GUILD_SYNC

The guild's full state again, sent after a [Lazy Request](/gateway/commands/#lazy-request) asks for a sync or switches the guild between [active and passive](/gateway/event-filtering/#active-and-passive-guilds). The payload is a [guild ready object](#guild-ready-object), handled like [Guild Create](#guild-create).

### <span id="guild-update"></span>GUILD_UPDATE

A guild's settings changed. The payload is the [guild object](/http-api/guilds/#guild-object) with `guild_id` added, and `soundboard`, `true` when the soundboard is on for the guild through [the Fluxer voice rollout](/admin-api/fluxer-voice/#soundboard) and `false` otherwise. A guild with the `UNAVAILABLE_FOR_EVERYONE` or `UNAVAILABLE_FOR_EVERYONE_BUT_STAFF` feature sends no other event.

### <span id="guild-delete"></span>GUILD_DELETE

The session lost a guild, or the guild became unavailable.

| Field | Type | Description |
| --- | --- | --- |
| id | snowflake | Guild ID |
| guild_id?<sup>1</sup> | snowflake | Repeats `id` |
| unavailable? | boolean | True when the guild is temporarily unavailable |
| unavailable_hidden? | boolean | True when an unavailable guild is hidden from the client |

<sup>1</sup> Only when the guild itself was deleted

Without `unavailable`, delete everything you store for the guild. With `unavailable: true`, keep it as unavailable until a [Guild Create](#guild-create) arrives.

### <span id="guild-health-update"></span>GUILD_HEALTH_UPDATE

A connected guild started or stopped responding slowly. While a guild is degraded, its events can arrive late. Fluxer sends this after Ready for every guild that is already degraded.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the update is about |
| degraded | boolean | Whether the guild is degraded. Fluxer sends `false` once it recovers |

### <span id="guild-role-create"></span>GUILD_ROLE_CREATE

A role was created.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the role belongs to |
| role | [guild role](/http-api/permissions/#guild-role-object) object | The created role |

### <span id="guild-role-update"></span>GUILD_ROLE_UPDATE

One role changed.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the role belongs to |
| role | [guild role](/http-api/permissions/#guild-role-object) object | The updated role |

### <span id="guild-role-update-bulk"></span>GUILD_ROLE_UPDATE_BULK

Several roles changed at once, usually in a reorder.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the roles belong to |
| roles | array[[guild role](/http-api/permissions/#guild-role-object) object] | Every changed role |

### <span id="guild-role-delete"></span>GUILD_ROLE_DELETE

A role was deleted.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the role belonged to |
| role_id | snowflake | The deleted role |

### <span id="guild-emojis-update"></span>GUILD_EMOJIS_UPDATE

A guild's emojis changed. Replace your stored emojis with the array.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the emojis belong to |
| emojis | array[[guild emoji](/http-api/guild-emojis/#guild-emoji-object) object] | Every emoji in the guild |

### <span id="guild-stickers-update"></span>GUILD_STICKERS_UPDATE

A guild's stickers changed. Replace your stored stickers with the array.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the stickers belong to |
| stickers | array[[guild sticker](/http-api/guild-stickers/#guild-sticker-object) object] | Every sticker in the guild |

### <span id="guild-soundboard-sound-create"></span>GUILD_SOUNDBOARD_SOUND_CREATE

A soundboard sound was created in a guild. The data is the new [soundboard sound](/http-api/soundboard/#soundboard-sound-object) object with `guild_id` and `user_id`, and without `user`.

### <span id="guild-soundboard-sound-update"></span>GUILD_SOUNDBOARD_SOUND_UPDATE

A guild soundboard sound changed. The data is the updated [soundboard sound](/http-api/soundboard/#soundboard-sound-object) object with `guild_id` and `user_id`, and without `user`.

### <span id="guild-soundboard-sound-delete"></span>GUILD_SOUNDBOARD_SOUND_DELETE

A soundboard sound was deleted from a guild.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the sound belonged to |
| sound_id | snowflake | The deleted sound |

### <span id="guild-soundboard-sounds-update"></span>GUILD_SOUNDBOARD_SOUNDS_UPDATE

Several guild soundboard sounds changed at once. Fluxer sends it when a guild's [sound limit](/http-api/soundboard/#sound-limits) changes and `available` flips for some sounds, and about 30 seconds after the soundboard turns on or the guild is added to `forced_guild_ids` in [the Fluxer voice rollout](/admin-api/fluxer-voice/#soundboard), with every sound the guild has. Only guilds with the soundboard on get the Guild Soundboard Sound events, so treat this event as the soundboard being on for the guild. Update the listed sounds in your stored list, and keep the others.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the sounds belong to |
| soundboard_sounds | array[[soundboard sound](/http-api/soundboard/#soundboard-sound-object) object] | The sounds that changed |

### <span id="soundboard-sounds"></span>SOUNDBOARD_SOUNDS

The answer to [Request Soundboard Sounds](/gateway/commands/#request-soundboard-sounds), sent once for each requested guild you are a member of. `soundboard_sounds` is empty for a guild without the soundboard.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the sounds belong to |
| soundboard_sounds | array[[soundboard sound](/http-api/soundboard/#soundboard-sound-object) object] | Every soundboard sound in the guild |

### <span id="channel-create"></span>CHANNEL_CREATE

A channel was created or the session can see it for the first time. The payload is the [channel object](/http-api/channels/#channel-object).

### <span id="channel-update"></span>CHANNEL_UPDATE

A visible channel changed. The payload is the [channel object](/http-api/channels/#channel-object).

### <span id="channel-update-bulk"></span>CHANNEL_UPDATE_BULK

Several channels changed at once, usually in a reorder. Each session gets only the channels it can view.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the channels belong to |
| channels | array[[channel](/http-api/channels/#channel-object) object] | Every changed channel |

### <span id="channel-delete"></span>CHANNEL_DELETE

A channel was deleted or the session can no longer see it. The payload is the [channel object](/http-api/channels/#channel-object) as it was before. Fluxer sends no [Thread Delete](/gateway/threads/#thread-delete) for the channel's threads. Remove every thread whose `parent_id` is the channel yourself.

### <span id="channel-recipient-add"></span>CHANNEL_RECIPIENT_ADD

A user joined a group direct message that the session is in.

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Group direct message channel |
| user | [partial user](/http-api/users/#partial-user-object) object | The user that joined |

### <span id="channel-recipient-remove"></span>CHANNEL_RECIPIENT_REMOVE

A user left a group direct message that the session is in.

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Group direct message channel |
| user | [partial user](/http-api/users/#partial-user-object) object | The user that left |

### <span id="webhooks-update"></span>WEBHOOKS_UPDATE

A guild channel's webhooks changed, including when a channel follow starts or ends. The event has no webhook data. Fetch the list with [List channel webhooks](/http-api/webhooks/#list-channel-webhooks).

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the channel belongs to |
| channel_id | snowflake | Channel whose webhooks changed |

### <span id="invite-create"></span>INVITE_CREATE

An invite was created. The payload is the [invite object](/http-api/invites/#invite-object) with its [invite metadata](/http-api/invites/#invite-metadata-object). A guild invite goes to sessions with `MANAGE_CHANNELS` on its channel, and a group direct message invite goes to every recipient.

### <span id="invite-delete"></span>INVITE_DELETE

An invite was deleted. It goes to the same sessions as [Invite Create](#invite-create).

| Field | Type | Description |
| --- | --- | --- |
| code | string | The deleted invite code |
| channel_id? | snowflake | Channel the invite pointed at |
| guild_id? | snowflake | Guild the invite belonged to, absent for a group direct message invite |

## Members and moderation

### <span id="guild-member-add"></span>GUILD_MEMBER_ADD

A user joined a guild. The payload is the [guild member object](/http-api/guild-members/#guild-member-object) with `guild_id` added.

### <span id="guild-member-update"></span>GUILD_MEMBER_UPDATE

A member or their public profile changed. The payload is the [guild member object](/http-api/guild-members/#guild-member-object) with `guild_id` added.

### <span id="guild-member-remove"></span>GUILD_MEMBER_REMOVE

A user is no longer a member of a guild. Fluxer also sends a [Thread Members Update](/gateway/threads/#thread-members-update) for each thread they were in.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the user left |
| user | object | The user, with `id` only |

### <span id="guild-members-chunk"></span>GUILD_MEMBERS_CHUNK

The answer to [Request Guild Members](/gateway/commands/#request-guild-members). A request that matches nobody still gets one chunk with an empty `members`.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the members belong to |
| members | array[[guild member](/http-api/guild-members/#guild-member-object) object] | Up to 1,000 members |
| chunk_index | integer | Zero-based index of this chunk |
| chunk_count | integer | Total chunks in this response |
| presences? | array[[presence object](#presence-object)] | Visible presences, when the request set `presences` |
| nonce? | string | The request's nonce, when it asked for one guild |

### <span id="guild-member-list-update"></span>GUILD_MEMBER_LIST_UPDATE

A member list the session subscribed to with [Lazy Request](/gateway/commands/#lazy-request) changed, and the event resends the subscribed ranges.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the list belongs to |
| id | string | List identifier, which is the channel ID |
| channel_id | snowflake | Channel the list belongs to, the same value as `id` |
| member_count | integer | Total members in the list |
| online_count | integer | Online members in the list |
| groups | array[[member list group object](#member-list-group-object)] | Group headers in list order |
| ops | array[[member list operation object](#member-list-operation-object)] | Operations to apply |

#### Member list group object

| Field | Type | Description |
| --- | --- | --- |
| id | string | A hoisted role ID, `online` or `offline` |
| count | integer | Members in the group |

Hoisted roles come first, then `online`, then `offline`. Empty groups are left out, and so is the `offline` group and its members when it has more than 1,000 members.

#### Member list operation object

| Field | Type | Description |
| --- | --- | --- |
| op | string | Operation kind, always `SYNC` |
| range | array[integer] | Inclusive `[start, end]` range this operation replaces |
| items | array[[member list item object](#member-list-item-object)] | Replacement items for the range |

#### Member list item object

Each item has exactly one of these fields.

| Field | Type | Description |
| --- | --- | --- |
| group? | [member list group object](#member-list-group-object) | A group header in one list position |
| member?<sup>1</sup> | [guild member](/http-api/guild-members/#guild-member-object) object | A member of the list |

<sup>1</sup> With a `presence` field, which is `{"status": "offline", "mobile": false, "afk": false}` when the member is not visibly online

### <span id="guild-audit-log-entry-create"></span>GUILD_AUDIT_LOG_ENTRY_CREATE

An audit log entry was written. Every session with `VIEW_AUDIT_LOG` gets it. The payload is the [audit log entry](/http-api/guild-audit-logs/#guild-audit-log-entry-object) with `guild_id` added and any `ip` entry left out of `changes`. Treat a missing `options` or `changes` as empty.

### <span id="guild-ban-add"></span>GUILD_BAN_ADD

A user was banned.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the ban was created in |
| user | object | The banned user, with `id` only |

### <span id="guild-ban-remove"></span>GUILD_BAN_REMOVE

A ban was removed.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the ban was removed from |
| user | object | The unbanned user, with `id` only |

### <span id="presence-update"></span>PRESENCE_UPDATE

A visible presence changed. The payload is a [presence object](#presence-object). You get [presences](/gateway/event-filtering/#presence-subscriptions) for friends, group direct message recipients and the guild members you list in `members` of a [Lazy Request](/gateway/commands/#lazy-request).

#### Presence object

| Field | Type | Description |
| --- | --- | --- |
| user | [partial user](/http-api/users/#partial-user-object) object | The user the presence belongs to |
| status | string | `online`, `idle`, `dnd` or `offline` |
| mobile | boolean | Whether `status` is `online` and one of the user's online sessions is mobile |
| afk | boolean | Whether every one of the user's sessions is away, always false when `mobile` is true |
| custom_status | ?[custom status object](#custom-status-object) | The user's custom status, null when `offline` |
| guild_id? | snowflake | Guild the presence came through |

`status` is the first of `dnd`, `online` and `idle` that any live session has. An invisible user, or one with no live session, shows as `offline`. A session that loses its connection stops counting after 5 seconds.

#### Custom status object

| Field | Type | Description |
| --- | --- | --- |
| text | ?string | Custom status text |
| expires_at | ?ISO8601 timestamp | When the custom status expires |
| emoji_id | ?snowflake | Custom emoji ID |
| emoji_name | ?string | Unicode emoji, or the custom emoji's name |
| emoji_animated | boolean | Whether the custom emoji is animated |

### <span id="passive-updates"></span>PASSIVE_UPDATES

Fluxer sends this every 30 seconds, when something changed, for a guild with more than 250 members where the session is [passive](/gateway/event-filtering/#active-and-passive-guilds).

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the update is about |
| channels | map[snowflake, snowflake] | New `last_message_id` for each changed channel the session can view |
| voice_states? | array[[voice state object](#voice-state-object)] | Changed voice states, with a null `channel_id` for someone who left |
| stage_counts? | array[[stage count object](#stage-count-object)] | Changed counts of stage channels the session can view |

## Messages and reactions

### <span id="message-create"></span>MESSAGE_CREATE

A message was created. The payload is the [message object](/http-api/messages/#message-object) with these fields added.

| Field | Type | Description |
| --- | --- | --- |
| channel_type | integer | [Channel type](/http-api/channels/#channel-types) of the message's channel |
| nicks? | map[snowflake, string] | Group direct message nicknames, when the group has any |
| mention_here? | boolean | `true` when the message has a here mention |
| guild_id? | snowflake | Guild the channel belongs to |
| member? | [guild member](/http-api/guild-members/#guild-member-object) object | The author's member object without `user`, in a guild channel |

A [published message](/http-api/messages/#crosspost-message) also arrives as Message Create in each following channel, with the `IS_CROSSPOST` flag.

### <span id="message-update"></span>MESSAGE_UPDATE

A message changed. The payload is the full [message object](/http-api/messages/#message-object) and, in a guild channel, `guild_id` and `member` as in [Message Create](#message-create). Sessions need `READ_MESSAGE_HISTORY` unless the message is newer than the guild's message history cutoff.

### <span id="message-delete"></span>MESSAGE_DELETE

A message was deleted.

| Field | Type | Description |
| --- | --- | --- |
| id | snowflake | The deleted message |
| channel_id | snowflake | Channel the message was in |
| content?<sup>1</sup> | ?string | The message's content before it was deleted |
| author_id?<sup>2</sup> | snowflake | Account that wrote the message |
| guild_id? | snowflake | Guild the channel belongs to |
| member? | [guild member](/http-api/guild-members/#guild-member-object) object | The author's member object without `user`, when the author is still a member |

<sup>1</sup> Absent when an instance admin or Fluxer itself deleted the message

<sup>2</sup> Absent when an instance admin or Fluxer itself deleted the message, except when Fluxer removes an account's messages

### <span id="message-delete-bulk"></span>MESSAGE_DELETE_BULK

Several messages in one channel were deleted at once.

| Field | Type | Description |
| --- | --- | --- |
| ids | array[snowflake] | The deleted messages |
| channel_id | snowflake | Channel the messages were in |
| guild_id? | snowflake | Guild the channel belongs to |

### <span id="message-ack"></span>MESSAGE_ACK

The current user's read state moved forward in a channel, usually from another of their sessions.

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Channel whose read state moved |
| message_id | snowflake | Message the read state now points at |
| mention_count | integer | Remaining mention count for the channel |
| manual? | boolean | Whether the user marked it read by hand |
| version? | string | Read state version as a decimal string |
| flags? | integer | [Read state flags](/http-api/read-states/#read-state-flags), for a thread, forum or media channel |

### <span id="message-reaction-add"></span>MESSAGE_REACTION_ADD

A user reacted to a message.

| Field | Type | Description |
| --- | --- | --- |
| user_id | snowflake | User that reacted |
| channel_id | snowflake | Channel the message is in |
| message_id | snowflake | Message that was reacted to |
| emoji | [reaction emoji object](#reaction-emoji-object) | The emoji |
| guild_id? | snowflake | Guild the channel belongs to |
| member? | [guild member](/http-api/guild-members/#guild-member-object) object | The reacting user's member object, in a guild channel |
| session_id? | string | The session that made the request, in a private channel |

#### Reaction emoji object

| Field | Type | Description |
| --- | --- | --- |
| name | string | Unicode emoji, or the custom emoji's name |
| id? | snowflake | Custom emoji ID, absent for a Unicode emoji |
| animated?<sup>1</sup> | boolean | Whether the custom emoji is animated |

<sup>1</sup> Only on the first reaction with that emoji on the message, and an absent `animated` does not mean `false`.

### <span id="message-reaction-add-many"></span>MESSAGE_REACTION_ADD_MANY

Reactions the session receives, grouped over 650 ms, for a session with the `DEBOUNCE_MESSAGE_REACTIONS` [session flag](/gateway/commands/#session-flags). Each window keeps only the latest 512 reactions and drops older ones. Each event covers one message. A message with only one reaction in the window gets a [Message Reaction Add](#message-reaction-add).

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Channel the message is in |
| message_id | snowflake | Message that was reacted to |
| guild_id? | snowflake | Guild the channel belongs to |
| reactions | array[[reaction addition object](#reaction-addition-object)] | The reactions, oldest first |

#### Reaction addition object

| Field | Type | Description |
| --- | --- | --- |
| user_id | snowflake | User that reacted |
| emoji | [reaction emoji object](#reaction-emoji-object) | The emoji |
| member? | [guild member](/http-api/guild-members/#guild-member-object) object | The reacting user's member object, in a guild channel |

### <span id="message-reaction-remove"></span>MESSAGE_REACTION_REMOVE

A user's reaction was removed.

| Field | Type | Description |
| --- | --- | --- |
| user_id | snowflake | User whose reaction was removed |
| channel_id | snowflake | Channel the message is in |
| message_id | snowflake | Message the reaction was on |
| emoji | [reaction emoji object](#reaction-emoji-object) | The emoji |
| guild_id? | snowflake | Guild the channel belongs to |
| member? | [guild member](/http-api/guild-members/#guild-member-object) object | The user's member object, in a guild channel |
| session_id? | string | The session that made the request, in a private channel |

### <span id="message-reaction-remove-all"></span>MESSAGE_REACTION_REMOVE_ALL

Every reaction on a message was removed.

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Channel the message is in |
| message_id | snowflake | Message whose reactions were cleared |
| guild_id? | snowflake | Guild the channel belongs to |

### <span id="message-reaction-remove-emoji"></span>MESSAGE_REACTION_REMOVE_EMOJI

Every reaction with one emoji was removed from a message.

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Channel the message is in |
| message_id | snowflake | Message the reactions were on |
| emoji | [reaction emoji object](#reaction-emoji-object) | The emoji whose reactions were removed |
| guild_id? | snowflake | Guild the channel belongs to |

### <span id="message-poll-vote-add"></span>MESSAGE_POLL_VOTE_ADD

A user voted for a [poll](/http-api/polls/) answer. Fluxer sends one event for each answer that changed. In a [large guild](/gateway/event-filtering/#active-and-passive-guilds) the Gateway can hold vote events for up to a second, and drops a vote and its removal when both come in the same window. A session with the `DEBOUNCE_MESSAGE_REACTIONS` [session flag](/gateway/commands/#session-flags) then gets the held votes for one message as a [Message Poll Vote Add Many](#message-poll-vote-add-many).

| Field | Type | Description |
| --- | --- | --- |
| user_id? | snowflake | User that voted, left out on an [anonymous poll](/http-api/polls/#anonymous-polls) and while the counts are hidden |
| channel_id | snowflake | Channel the message is in |
| message_id | snowflake | Message with the poll |
| answer_id? | integer | The answer voted for, left out while the counts are hidden |
| guild_id? | snowflake | Guild the channel belongs to |
| session_id? | string | The session that made the request, in a private channel. Left out on an anonymous poll and while the counts are hidden |

On a poll whose [results visibility](/http-api/polls/#results-visibility) isn't `ALWAYS`, the event has only `channel_id`, `message_id` and `guild_id` and adds one vote to `total_votes`.

### <span id="message-poll-vote-remove"></span>MESSAGE_POLL_VOTE_REMOVE

A user removed a vote from a poll answer. The fields are the same as [Message Poll Vote Add](#message-poll-vote-add).

### <span id="message-poll-vote-add-many"></span>MESSAGE_POLL_VOTE_ADD_MANY

Votes held together in a large guild, for a session with the `DEBOUNCE_MESSAGE_REACTIONS` [session flag](/gateway/commands/#session-flags). Each event is for one message. A message with only one vote in the window gets a [Message Poll Vote Add](#message-poll-vote-add).

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Channel the message is in |
| message_id | snowflake | Message with the poll |
| guild_id? | snowflake | Guild the channel belongs to |
| votes | array[[poll vote object](#poll-vote-object)] | The votes, oldest first |

#### Poll vote object

| Field | Type | Description |
| --- | --- | --- |
| user_id? | snowflake | User that voted, left out on an [anonymous poll](/http-api/polls/#anonymous-polls) and while the counts are hidden |
| answer_id? | integer | The answer, left out while the counts are hidden |

### <span id="message-poll-vote-remove-many"></span>MESSAGE_POLL_VOTE_REMOVE_MANY

Removed votes held together in the same way. The fields are the same as [Message Poll Vote Add Many](#message-poll-vote-add-many), and a message with only one removed vote in the window gets a [Message Poll Vote Remove](#message-poll-vote-remove).

### <span id="message-poll-own-votes-update"></span>MESSAGE_POLL_OWN_VOTES_UPDATE

Your votes on an [anonymous poll](/http-api/polls/#anonymous-polls), or on a poll whose [results visibility](/http-api/polls/#results-visibility) isn't `ALWAYS`, changed. Every session of the voter gets it alongside the vote events, in either order, and it doesn't change any counts.

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Channel the message is in |
| message_id | snowflake | Message with the poll |
| answer_ids | array[integer] | Every answer you now vote for, empty when you have no votes |
| guild_id? | snowflake | Guild the channel belongs to |

### <span id="typing-start"></span>TYPING_START

A user started typing. The [Lazy Request](/gateway/commands/#lazy-request) `typing` value for the guild decides which sessions get it, and without one it follows the [active state](/gateway/event-filtering/#active-and-passive-guilds).

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Channel the user is typing in |
| user_id | snowflake | User that started typing |
| timestamp | integer | Unix seconds when typing started |
| guild_id? | snowflake | Guild the channel belongs to |
| member? | [guild member](/http-api/guild-members/#guild-member-object) object | The typing user's member object, in a guild channel |

### <span id="channel-pins-update"></span>CHANNEL_PINS_UPDATE

A channel's most recent pin time changed.

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Channel whose pins changed |
| last_pin_timestamp | ?ISO8601 timestamp | Time of the most recent pin, null when nothing is pinned |
| guild_id? | snowflake | Guild the channel belongs to |

### <span id="channel-pins-ack"></span>CHANNEL_PINS_ACK

The current user marked a channel's pins as seen.

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Channel whose pins were acknowledged |
| timestamp | ISO8601 timestamp | Time the acknowledgement recorded |

## Voice and calls

### <span id="voice-state-update"></span>VOICE_STATE_UPDATE

A participant's voice state changed. The payload is a [voice state object](#voice-state-object), and a null `channel_id` means they left.

#### Voice state object

| Field | Type | Description |
| --- | --- | --- |
| guild_id | ?snowflake | Guild the voice channel belongs to, null in a call |
| channel_id | ?snowflake | Voice channel, null when the participant left |
| user_id | ?snowflake | Participant |
| connection_id | ?string | Voice connection ID |
| session_id | ?string | Gateway session that owns the connection |
| member | ?[guild member](/http-api/guild-members/#guild-member-object) object | The participant's member object, null in a call |
| mute | boolean | Whether a moderator muted the participant |
| deaf | boolean | Whether a moderator deafened the participant |
| self_mute | boolean | Local microphone mute |
| self_deaf | boolean | Local output deafen |
| self_video | boolean | Whether the participant sends camera video |
| self_stream<sup>1</sup> | boolean | Whether the connection is sharing its screen |
| is_mobile | boolean | Whether the participant is on a mobile app |
| suppress | boolean | Whether the participant is suppressed, which in a stage channel means [in the audience](/http-api/guild-voice-states/#stage-roles) |
| request_to_speak_timestamp | ?ISO8601 timestamp | When the participant raised a hand or was invited to speak in a stage channel, null otherwise |
| viewer_stream_keys | array[string] | Streams this connection is watching |
| e2ee_capable | boolean | Whether the participant's app supports encrypted call media |
| p2p | boolean | Whether this connection sends media [peer-to-peer](#peer-to-peer-voice) |
| fluxer_voice? | boolean | Present and `true` only when the connection is in a room on the [Fluxer voice server](#fluxer-voice), absent otherwise |
| version | integer | Version of this participant's voice state, which only goes up |

<sup>1</sup> Always false in a guild voice channel when the participant lacks `STREAM`

### <span id="voice-server-update"></span>VOICE_SERVER_UPDATE

The session got a voice grant, sent only to the session that asked. A LiveKit grant and a Fluxer voice server grant have `token` and `endpoint`. A peer-to-peer grant has `p2p: true` and `ice_servers`, and you [connect to each peer over WebRTC](#peer-to-peer-voice). [Connect to LiveKit](/voice/) with a LiveKit grant.

| Field | Type | Description |
| --- | --- | --- |
| token?<sup>1</sup> | string | LiveKit access token, or the Fluxer voice server connect token |
| endpoint?<sup>1</sup> | ?string | LiveKit `ws://` or `wss://` URL, or the Fluxer voice server `ws://` or `wss://` signalling URL. Null on a Fluxer voice server grant when that server is gone |
| p2p?<sup>2</sup> | boolean | Always `true` when present |
| ice_servers?<sup>2</sup> | array[[ICE server object](#ice-server-object)] | STUN servers for the peer connections, empty when the instance has none |
| connection_id | string | The voice connection the grant is for |
| channel_id | snowflake | The channel the grant is for |
| guild_id? | ?snowflake | The guild the channel belongs to. Absent for a call on a LiveKit or peer-to-peer grant, null for a call on a Fluxer voice server grant |
| e2ee_key?<sup>3</sup> | string | Room key for the channel's call media, issued by the server |
| room?<sup>4</sup> | string | The LiveKit room the grant is for |
| shard?<sup>4</sup> | ?integer | The audience room number in a stage, null for the main room |
| fluxer_voice?<sup>5</sup> | boolean | Always `true` when present |
| region_id?<sup>5</sup> | string | The voice region of the Fluxer voice server the grant is for |
| native_desktop?<sup>6</sup> | boolean | Always `true` when present |

<sup>1</sup> On a LiveKit grant or a Fluxer voice server grant

<sup>2</sup> On a peer-to-peer grant

<sup>3</sup> On a LiveKit grant for a channel with encrypted call media. The server creates this key

<sup>4</sup> On a LiveKit grant for a guild voice or stage channel

<sup>5</sup> On a Fluxer voice server grant, which also has `token` and `endpoint` for the Fluxer voice server and never has `p2p`, `ice_servers` or `e2ee_key`

<sup>6</sup> On a Fluxer voice server grant, only when Fluxer lets this connection's desktop app use its built-in voice engine

A new grant comes when the connection opens, moves to another channel or changes region, and in a stage channel when the member becomes a speaker or moves to the audience. A LiveKit grant for a connection that had a peer-to-peer grant means the call switched to LiveKit. Close your peer connections and connect with the new grant.

A Fluxer voice server grant goes only to a connection whose Voice State Update sent `fluxer_voice: true`, and you follow [Fluxer voice](#fluxer-voice).

In a channel or call on the Fluxer voice server, your own voice state arrives as VOICE_STATE_UPDATE before the grant. Every other session that can see the channel gets the same voice state at that moment, except in a stage channel, where the others see it once you are connected. If the join is given up before it completes, the voice state arrives again with a null `channel_id`. A grant with a null `endpoint` means the Fluxer voice server of your connection is gone. Disconnect from it and wait for the next grant before you connect again. In a stage channel, start receive-only unless your own voice state is a speaker (`suppress` false and no `request_to_speak_timestamp`).

#### ICE server object

| Field | Type | Description |
| --- | --- | --- |
| urls | array[string] | The `stun:` URLs of one server |

Fluxer never gives out a TURN server. Peers that can't connect to each other directly can't call each other.

#### Peer-to-peer voice

A voice channel or call is peer-to-peer when every voice state in it has `p2p: true`. Each pair of connections then has its own WebRTC peer connection and no media goes through LiveKit. Peers exchange session descriptions and ICE candidates with the [Voice Signal](/gateway/commands/#voice-signal) command.

Fluxer decides each join from the channel's state and the `p2p` value in the [Voice State Update](/gateway/commands/#voice-state-update) command. A bot always counts as not sending `p2p: true`.

| Channel or call | The command sent `p2p: true` | Any other `p2p` value |
| --- | --- | --- |
| Peer-to-peer below the participant cap | Peer-to-peer join<sup>1</sup> | Refused with `VOICE_P2P_CONSENT_REQUIRED` |
| Peer-to-peer at the participant cap | Refused with `VOICE_CHANNEL_FULL` | Refused with `VOICE_P2P_CONSENT_REQUIRED` |
| Empty | Peer-to-peer join, or a LiveKit join when Fluxer declines | LiveKit join |
| Every other state | LiveKit join | LiveKit join |

<sup>1</sup> Refused with `VOICE_P2P_UNAVAILABLE` when Fluxer declines peer-to-peer for this join

A LiveKit join in this table follows [Fluxer voice](#fluxer-voice) instead in a room already on the Fluxer voice server, and in an empty channel or call that Fluxer would start on the Fluxer voice server. There it's a Fluxer voice join or a refusal.

A refusal arrives as a [Gateway Error](/gateway/opcodes-and-close-codes/#gateway-error) and changes nothing. On `VOICE_P2P_CONSENT_REQUIRED`, ask the user and send the join again with `p2p: true` if they agree. The participant cap is `max_participants` from the [peer-to-peer voice configuration](/admin-api/instance/#peer-to-peer-voice-configuration-object), a number from 2 to 4.

A peer-to-peer voice channel or call switches to LiveKit only when a participant sends `p2p: false` for its own connection or the region changes through [Modify call region](/http-api/calls/#modify-call-region) or [Modify channel](/http-api/channels/#modify-channel). It stays on LiveKit until it empties. A guild voice channel with `rtc_p2p` set never switches.

The `FLUXER_VOICE` feature and Fluxer's enrolment never move an `rtc_p2p` channel to the Fluxer voice server. A call that asks to start peer-to-peer starts on the Fluxer voice server only when the instance setting `fluxer_voice.scope_p2p` is true and the enrolment picks it. When no Fluxer voice server can take that call, it starts peer-to-peer. A peer-to-peer call that converts to a standard call goes to LiveKit.

#### Fluxer voice

A voice channel or call is on the [Fluxer voice server](/voice/#fluxer-voice) when every voice state in it has `fluxer_voice: true`. The connection to the Fluxer voice server is a separate WebSocket, and no media goes through LiveKit.

Fluxer handles each join based on the channel's state and the `fluxer_voice` value in the [Voice State Update](/gateway/commands/#voice-state-update) command.

| Channel or call | The command sent `fluxer_voice: true` | Any other `fluxer_voice` value |
| --- | --- | --- |
| On the Fluxer voice server | Fluxer voice join<sup>1</sup> | Refused with `VOICE_E2EE_REQUIRED` |
| Empty, in a guild with `FLUXER_VOICE` or a guild Fluxer's enrolment picked<sup>2</sup> | Fluxer voice join<sup>1</sup> | Refused with `VOICE_E2EE_REQUIRED` |
| Empty, in a call or channel Fluxer's enrolment picked for its members<sup>2</sup> | Fluxer voice join<sup>1</sup> | LiveKit or peer-to-peer join |
| Empty, every other case | LiveKit or peer-to-peer join | LiveKit or peer-to-peer join |
| On LiveKit or peer-to-peer | LiveKit or peer-to-peer join | LiveKit or peer-to-peer join |

<sup>1</sup> Refused with `VOICE_ENGINE_UNAVAILABLE` when no Fluxer voice server can take the join, or with `VOICE_CHANNEL_FULL` when the room is full

<sup>2</sup> Only while the instance setting `fluxer_voice.enabled` is true. Otherwise the join follows the row for every other case

A refusal arrives as a [Gateway Error](/gateway/opcodes-and-close-codes/#gateway-error) and changes nothing. A room on the Fluxer voice server never switches to LiveKit, and a room on LiveKit never switches to the Fluxer voice server. A channel with `rtc_p2p` never starts on the Fluxer voice server. An empty channel or call that Fluxer can start peer-to-peer for a command with `p2p: true` starts on the Fluxer voice server only when the instance setting `fluxer_voice.scope_p2p` is true and the enrolment picks it.

### <span id="voice-signal"></span>VOICE_SIGNAL

Another connection in a [peer-to-peer](#peer-to-peer-voice) call sent this session a signalling message with the [Voice Signal](/gateway/commands/#voice-signal) command. Only the session that owns the target connection receives it. Ignore a signal whose `from` is no longer in your roster.

| Field | Type | Description |
| --- | --- | --- |
| guild_id? | snowflake | The guild the channel belongs to, absent for a call |
| channel_id | snowflake | The voice channel or call channel |
| from | string | The `connection_id` of the sender |
| user_id | snowflake | The user who owns the sending connection |
| data | object | The signalling message exactly as the sender sent it |

```json
{
  "guild_id": "1189375200000092608",
  "channel_id": "1189375200000092610",
  "from": "9a41d07c5be2f318",
  "user_id": "1189375200000092700",
  "data": {
    "type": "answer",
    "sdp": "v=0..."
  }
}
```

### <span id="entrance-sound-play"></span>ENTRANCE_SOUND_PLAY

A participant played their entrance sound in the voice channel they are in. Everyone else with a voice state in the channel receives it.

| Field | Type | Description |
| --- | --- | --- |
| user_id | snowflake | Participant whose sound plays |
| channel_id | snowflake | Voice channel |
| guild_id | ?snowflake | Guild the channel belongs to, null for a call |
| sound_id | snowflake | Entrance sound |
| hash | string | Content hash of the sound file |
| url | string | URL to fetch the sound from |
| duration_ms | integer | Sound duration in milliseconds |
| content_type | string | MIME type of the sound file |

### <span id="voice-channel-effect-send"></span>VOICE_CHANNEL_EFFECT_SEND

Sent only in a call where every connection is on the Fluxer voice server, while the soundboard is on through [the Fluxer voice rollout](/admin-api/fluxer-voice/#soundboard). Someone played a sound with [Send soundboard sound](/http-api/soundboard/#send-soundboard-sound) or [Send custom call sound](/http-api/soundboard/#send-custom-call-sound) in the voice channel you are connected to. Everyone with a voice state in the channel receives it, the sender included. Fetch the clip from the Media Proxy at `/soundboard-sounds/{sound_id}` and play it locally, unless you are deafened.

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Voice channel the effect was sent in |
| guild_id | ?snowflake | Guild the channel belongs to, null for a call |
| user_id | snowflake | User who sent the effect |
| animation_type | ?integer | Type of animation, 0 for `PREMIUM` or 1 for `BASIC`, null for a soundboard sound |
| animation_id | integer | ID of the animation (0-20) |
| emoji | ?partial [emoji](/http-api/guild-emojis/#guild-emoji-object) object | The sound's emoji with `id`, `name` and `animated`, or null |
| sound_id | snowflake | The soundboard sound |
| sound_volume | float | Volume of the sound, from 0 to 1 |

### <span id="voice-join-queued"></span>VOICE_JOIN_QUEUED

The Gateway didn't admit a [Voice State Update](/gateway/commands/#voice-state-update) to a stage channel yet because many people are joining, and holding it would have taken more than 3 seconds. Only the session that sent it receives this. The user now has a place in line for that stage, and `retry_after_ms` grows with the place. Send the same join again after `retry_after_ms`, with a random delay of up to 250 milliseconds. A join sent on time is admitted once its turn comes, or gets this event again with a shorter wait. The place is kept for 30 seconds past `retry_after_ms`, so a user who gives up loses it.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | The guild the stage belongs to |
| channel_id | snowflake | The stage channel |
| retry_after_ms | integer | The milliseconds to wait before sending the join again |

### <span id="stream-create"></span>STREAM_CREATE

Sent to the session that started or began watching a [Go Live stream](/gateway/commands/#go-live-streams). The payload is a stream object.

| Field | Type | Description |
| --- | --- | --- |
| stream_key | string | The stream key |
| rtc_server_id<sup>1</sup> | snowflake | An ID for the stream's media connection, the same for every viewer |
| rtc_channel_id<sup>1</sup> | snowflake | The voice channel or call of the stream |
| region | string | The voice region of the stream |
| viewer_ids | array[snowflake] | The users watching the stream |
| paused | boolean | Whether the owner paused the stream |

<sup>1</sup> Only in Stream Create

### <span id="stream-server-update"></span>STREAM_SERVER_UPDATE

The voice server for a stream, sent after Stream Create and after a [Stream Ping](/gateway/commands/#stream-ping). An `endpoint` of `null` means the server went away. Disconnect from the stream and send Stream Ping once your voice connection has a new server.

| Field | Type | Description |
| --- | --- | --- |
| token | string | The stream connection token, empty with a `null` endpoint |
| stream_key | string | The stream key |
| guild_id | ?snowflake | The guild, `null` for a call |
| endpoint | ?string | The voice server |

### <span id="stream-update"></span>STREAM_UPDATE

A stream's viewers or pause changed. Sent to the owner and the viewers who were already watching. The payload is the stream object without `rtc_server_id` and `rtc_channel_id`.

### <span id="stream-delete"></span>STREAM_DELETE

A stream ended for you, or a stream command was refused.

| Field | Type | Description |
| --- | --- | --- |
| stream_key | string | The stream key |
| reason | string | Why the stream ended |
| unavailable? | boolean | `true` when a voice server or Gateway outage ended it |

| Reason | Meaning |
| --- | --- |
| `user_requested` | You ended your stream or stopped watching |
| `stream_ended` | The owner ended the stream or left the channel, or you left the channel |
| `stream_full` | The stream has no room for another viewer |
| `unauthorized` | You can't start or watch this stream |
| `safety_guild_rate_limited` | The guild limits streams right now |
| `parse_failed` | The stream key or command could not be read |
| `invalid_channel` | The channel doesn't fit the stream type |

### <span id="stage-instance-create"></span>STAGE_INSTANCE_CREATE

A stage went live. The payload is the [stage instance object](/http-api/stage-instances/#stage-instance-object). Sessions that can view the channel and have the `STAGE_CHANNELS` [session flag](/gateway/commands/#session-flags), and bots, receive it, and the same goes for Stage Instance Update and Stage Instance Delete.

### <span id="stage-instance-update"></span>STAGE_INSTANCE_UPDATE

A live stage changed. The payload is the [stage instance object](/http-api/stage-instances/#stage-instance-object).

### <span id="stage-instance-delete"></span>STAGE_INSTANCE_DELETE

A stage ended. The payload is the [stage instance object](/http-api/stage-instances/#stage-instance-object) as it was before. When the stage channel is deleted, this comes before [Channel Delete](#channel-delete).

### <span id="stage-counts-update"></span>STAGE_COUNTS_UPDATE

The counts of a stage channel changed. A stage channel has counts while it has a live stage or people in the audience, so counts also come for a stage that hasn't started yet. Active sessions that can view the channel and have the `STAGE_CHANNELS` flag receive it at most every 2 seconds, or every 10 seconds in a [large guild](/gateway/event-filtering/#active-and-passive-guilds), and only when a value changed. A passive session gets the counts in [Passive Updates](#passive-updates). The payload is a [stage count object](#stage-count-object) with `guild_id` added.

#### Stage count object

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | The stage channel |
| listener_count | integer | Members in the audience |
| speaker_count | integer | Speakers |
| request_count | integer | Audience members with a raised hand |
| video_enabled | boolean | Whether speakers can share video, which is false while the stage has more participants than the guild's `max_stage_video_channel_users` |

Every count is exact, and `video_enabled` uses the exact participant count.

### <span id="stage-voice-states-sync"></span>STAGE_VOICE_STATES_SYNC

The voice states of a stage that a session should have, in a [large guild](/gateway/event-filtering/#stages). A session receives it when it starts watching a stage with `stage_watch` in [Lazy Request](/gateway/commands/#guild-subscription-object) or joins the audience of a stage it doesn't watch, and receives it with an empty `voice_states` when it stops watching or leaves. Replace every voice state you have for the channel, except your own, with the ones in `voice_states`.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | The guild the stage belongs to |
| channel_id | snowflake | The stage channel |
| voice_states | array[[voice state](#voice-state-object) object] | The speakers, and for a stage moderator the members with a raised hand or an open invite |

### <span id="stage-audience-list-update"></span>STAGE_AUDIENCE_LIST_UPDATE

The audience list of a stage that the session subscribed to with `stage_audience` in [Lazy Request](/gateway/commands/#guild-subscription-object) changed. Fluxer sends the first one as soon as the session subscribes to a window, and later ones at most once a second for each session.

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | The guild the stage belongs to |
| channel_id | snowflake | The stage channel |
| count | integer | Members in the audience |
| ops | array[[stage audience list operation object](#stage-audience-list-operation-object)] | Operations to apply in order |

The list has stage moderators in the audience first, then raised hands and invites from the oldest, and then everyone else in the order they joined. An invite to a member with a raised hand keeps the time of the raised hand.

#### Stage audience list operation object

| Field | Type | Description |
| --- | --- | --- |
| op | string | Always `SYNC` |
| range | array[integer] | The inclusive `[start, end]` range the items replace |
| items | array[[stage audience list item object](#stage-audience-list-item-object)] | The items of the range, fewer than the range when the list is shorter |

#### Stage audience list item object

| Field | Type | Description |
| --- | --- | --- |
| user_id | snowflake | The audience member |
| connection_id | string | The member's voice connection |
| suppress | boolean | `false` while the member has an open invite to speak, as in the [stage roles](/http-api/guild-voice-states/#stage-roles) |
| request_to_speak_timestamp? | ISO8601 timestamp | When the member raised a hand or was invited, left out otherwise |
| moderator? | boolean | `true` for a [stage moderator](/http-api/stage-instances/#stage-moderators), left out otherwise |
| user | object | The `username`, `discriminator`, `global_name`, `avatar`, `avatar_color`, `bot` and `flags` fields of the [partial user](/http-api/users/#partial-user-object), each left out when it is null, 0 or false. It is empty when the member isn't cached |
| nick? | string | The member's nickname in the guild |
| avatar? | string | The member's guild avatar hash |

### <span id="call-create"></span>CALL_CREATE

A call started in a private channel, or the session learned of an active one after [Ready](#ready) or a lost connection. Every recipient of the channel receives it, and the same goes for [Call Update](#call-update) and [Call Delete](#call-delete).

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Channel the call is in |
| message_id | snowflake | Call message that started the call |
| region | ?string | Voice region of the call, null until one is chosen |
| ringing | array[snowflake] | Recipients being rung |
| voice_states | array[[voice state object](#voice-state-object)] | Participants |
| recipients?<sup>1</sup> | array[snowflake] | Every recipient of the channel |
| created_at?<sup>1</sup> | integer | Unix milliseconds when the call started |

<sup>1</sup> Only after Ready or a lost connection

### <span id="call-update"></span>CALL_UPDATE

Who is ringing, who is in the call or the call's region changed. The payload has the same fields as [Call Create](#call-create) without `recipients` and `created_at`.

### <span id="call-delete"></span>CALL_DELETE

A call ended or became unavailable. Keep an unavailable call until a new [Call Create](#call-create) arrives.

| Field | Type | Description |
| --- | --- | --- |
| channel_id | snowflake | Channel the call was in |
| unavailable? | boolean | True when the call became unavailable, absent when it ended |

## Count response events

### <span id="guild-counts-update"></span>GUILD_COUNTS_UPDATE

The answer to [Request Guild Counts](/gateway/commands/#request-guild-counts). A guild that isn't connected or didn't respond in time has no entry in it.

| Field | Type | Description |
| --- | --- | --- |
| counts | array[[guild count entry object](#guild-count-entry-object)] | One entry per guild |
| nonce? | string | The request's nonce |

#### Guild count entry object

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the counts are for |
| member_count | integer | Total members |
| online_count | integer | Online members who share a channel you can view, or all of them for `ADMINISTRATOR` |

### <span id="channel-member-counts-update"></span>CHANNEL_MEMBER_COUNTS_UPDATE

The answer to [Request Channel Member Counts](/gateway/commands/#request-channel-member-counts). You only get an entry for a channel that isn't a thread and where you have `VIEW_CHANNEL` and `VIEW_CHANNEL_MEMBERS`.

| Field | Type | Description |
| --- | --- | --- |
| counts | array[[channel count entry object](#channel-count-entry-object)] | One entry per channel |
| nonce? | string | The request's nonce |

#### Channel count entry object

| Field | Type | Description |
| --- | --- | --- |
| guild_id | snowflake | Guild the channel belongs to |
| channel_id | snowflake | Channel the counts are for |
| member_count | integer | Members who can view the channel |
| online_count | integer | Online members who can view the channel |
| listener_count? | integer | The audience size of a stage channel, as in [Stage Counts Update](#stage-counts-update) |
