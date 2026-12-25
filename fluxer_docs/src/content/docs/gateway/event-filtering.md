---
# SPDX-License-Identifier: AGPL-3.0-or-later
title: Event filtering
description: Which sessions receive each Dispatch, and how to receive fewer of them.
---

Fluxer has no gateway intents. Identify ignores an `intents` field, and a client ported from Discord gets the events described here once it connects with `v=1`. You limit [Dispatch](/gateway/events/) traffic with [Lazy Request](/gateway/commands/#lazy-request) subscriptions, the [Identify](/gateway/commands/#identify) `ignored_events` list and the `CHANNEL_THREADS` [session flag](/gateway/threads/#session-flag).

## Permission and visibility

Fluxer sends each guild event to the sessions in the Recipients column. A session that is still connecting to the guild gets none of them.

| Event class | Recipients |
| --- | --- |
| Channel create, update and delete, [Message Create](/gateway/events/#message-create), [Message Delete Bulk](/gateway/events/#message-delete-bulk), [Typing Start](/gateway/events/#typing-start), [Channel Pins Update](/gateway/events/#channel-pins-update), [Webhooks Update](/gateway/events/#webhooks-update) | Sessions that can view the channel |
| [Message Update](/gateway/events/#message-update), [Message Delete](/gateway/events/#message-delete) and the reaction events | Sessions that can view the channel and access the message |
| [Invite Create](/gateway/events/#invite-create) and [Invite Delete](/gateway/events/#invite-delete) | Sessions with `MANAGE_CHANNELS` on the invite's channel |
| [Guild Audit Log Entry Create](/gateway/events/#guild-audit-log-entry-create) | Sessions with `VIEW_AUDIT_LOG`. Entries about threads need [thread access](/gateway/threads/#session-flag). |
| [Voice State Update](/gateway/events/#voice-state-update) | Sessions that can view the voice state's channel or the channel the user left, with the [stage rules](#stages) in a stage channel |
| [Stage Instance Create](/gateway/events/#stage-instance-create), [Stage Instance Update](/gateway/events/#stage-instance-update) and [Stage Instance Delete](/gateway/events/#stage-instance-delete) | Sessions with stage support that can view the channel |
| [Stage Counts Update](/gateway/events/#stage-counts-update) | Active sessions with stage support that can view the channel |
| [Stage Audience List Update](/gateway/events/#stage-audience-list-update) | Sessions subscribed to the list with `stage_audience` |
| Thread events | Listed for each event on [Gateway threads](/gateway/threads/#dispatch-events) |
| Everything else | Every session connected to the guild |

A session can view a channel when it has `VIEW_CHANNEL`, and it can view a category when it can view one of the category's channels. A user in a voice channel can still view it until they leave, even after a permission change that would hide it.

A session can access a message when it has `READ_MESSAGE_HISTORY` or when the message is newer than the guild's [message history cutoff](/http-api/guilds/#guild-object).

[Channel Update Bulk](/gateway/events/#channel-update-bulk) has only the channels the session can view.

When you pass the `session_id` query parameter to [Add own reaction](/http-api/messages/#add-own-reaction), [Remove own reaction](/http-api/messages/#remove-own-reaction) or [Remove another user's reaction](/http-api/messages/#remove-another-users-reaction) in a guild channel, that session gets no [Message Reaction Add](/gateway/events/#message-reaction-add) or [Message Reaction Remove](/gateway/events/#message-reaction-remove) for the change. In a private channel the session still gets the event, with `session_id` set.

A guild with the `UNAVAILABLE_FOR_EVERYONE` or `UNAVAILABLE_FOR_EVERYONE_BUT_STAFF` feature sends only [Guild Update](/gateway/events/#guild-update).

## Active and passive guilds

In a guild with more than 250 members, a user session is passive until a [Lazy Request](/gateway/commands/#lazy-request) sets `active: true` for that guild. The guild in [Identify](/gateway/commands/#identify) `initial_guild_id` starts active, and bot sessions are never passive.

A passive session in a larger guild gets only these events:

- [Guild Update](/gateway/events/#guild-update) and [Guild Delete](/gateway/events/#guild-delete)
- [Guild Role Update](/gateway/events/#guild-role-update) and [Guild Role Update Bulk](/gateway/events/#guild-role-update-bulk)
- [Channel Create](/gateway/events/#channel-create), [Channel Update](/gateway/events/#channel-update), [Channel Update Bulk](/gateway/events/#channel-update-bulk) and [Channel Delete](/gateway/events/#channel-delete)
- [Guild Audit Log Entry Create](/gateway/events/#guild-audit-log-entry-create)
- [Message Create](/gateway/events/#message-create) and [Message Update](/gateway/events/#message-update) for a message that mentions the session's user, and Message Create for the user's own messages
- [Guild Member Update](/gateway/events/#guild-member-update) and [Guild Member Remove](/gateway/events/#guild-member-remove) for the session's own user
- The [thread events](/gateway/threads/#dispatch-events) marked for passive sessions
- [Passive Updates](/gateway/events/#passive-updates)
- Stage instance events, and Voice State Update for the session's own user in a stage

A message mentions the user when `mentions` has the user, `mention_roles` has one of the user's roles, or `mention_here` or `mention_everyone` is set.

[Passive Updates](/gateway/events/#passive-updates) comes every 30 seconds with the changed `last_message_id` values, voice states and stage counts for channels the session can view, and Fluxer skips it when nothing changed. A passive session gets voice state changes only this way.

### Typing is decided separately

When you set `typing` for a guild in [Lazy Request](/gateway/commands/#lazy-request), that value alone decides whether the session gets [Typing Start](/gateway/events/#typing-start), including for bots. Without it the event follows the active state.

### Events in a thread

A message, reaction, typing or pin event in a thread also has to meet one of the conditions on [Gateway threads](/gateway/threads/#dispatch-events). The [`threads`](/gateway/threads/#lazy-request-thread-options) condition applies only while the guild is active for the session.

### Member lists

[Guild Member List Update](/gateway/events/#guild-member-list-update) goes to a session only for a channel in its `member_list_channels` that it can view with `VIEW_CHANNEL_MEMBERS`. A session has one member list subscription at a time. Subscribing a channel in one guild drops the member list it had in any other channel or guild.

## Stages

A session has stage support when it set the `STAGE_CHANNELS` [session flag](/gateway/commands/#session-flags) or is a bot. A session without it gets no stage events, no voice states from stage channels, no stage system messages (types 27 to 31) and no `stage_instances` or `stage_counts` in [Guild Create](/gateway/events/#guild-create), even from a stage it can view.

In a stage channel, [Voice State Update](/gateway/events/#voice-state-update) goes to these sessions.

| Voice state of | Recipients |
| --- | --- |
| A speaker, or a member who just moved between speaker and audience | Sessions with stage support that can view the channel |
| An audience member with a raised hand or an open invite | The member's own sessions, and the sessions of [stage moderators](/http-api/stage-instances/#stage-moderators) that can view the channel |
| Any other audience member | The member's own sessions |

Fluxer groups the voice states that go to stage moderators and sends them at most every 500 milliseconds. A bot follows the same rules, and gets the rest of the audience through `stage_audience` in [Lazy Request](/gateway/commands/#guild-subscription-object).

In a large guild, which has 5,000 members or more, stage voice states go only to sessions that watch the stage. A session watches a stage while it is in it, has it in `stage_watch` or `stage_audience` in [Lazy Request](/gateway/commands/#guild-subscription-object), or is a bot. Your own voice state still goes to all of your sessions at once. The rest is grouped and sent at most once a second, with the latest state of each member. [Guild Create](/gateway/events/#guild-create) has the stage voice states only for stages the session is in, and [Stage Voice States Sync](/gateway/events/#stage-voice-states-sync) brings a session up to date when it starts watching. The same rule applies to the raised hands and invites that go to stage moderators.

### Stage voice states

Fluxer ignores the `STAGE_VOICE_STATES` [session flag](/gateway/commands/#session-flags) unless the instance has `enabled` on in its Fluxer voice configuration when the session identifies. [Ready](/gateway/events/#ready) then has `stage_voice_states: true`. Without it, the session gets the stage events above, as if it had not set the flag. A session with the flag honoured has stage support and gets every stage voice state. Every member of a stage has a voice state, the audience included. An audience member has `suppress: true`, a raised hand adds `request_to_speak_timestamp`, and an invite has `suppress: false` with `request_to_speak_timestamp`. [Voice State Update](/gateway/events/#voice-state-update) for every one of them goes to each session with the flag that can view the channel, in any guild size, and [Guild Create](/gateway/events/#guild-create) lists them all in `voice_states`. Count the audience, raised hands and speakers from these voice states.

Such a session doesn't get Stage Counts Update, Stage Audience List Update, Stage Voice States Sync, Voice Join Queued or `stage_counts`, and Fluxer ignores its `stage_audience` and `stage_watch` in [Lazy Request](/gateway/commands/#guild-subscription-object). When many people join a stage at once, Fluxer queues the join. The joining user's own sessions get its [Voice State Update](/gateway/events/#voice-state-update) with `suppress: true` right away, and [Voice Server Update](/gateway/events/#voice-server-update) follows once the join is let in, within 60 seconds. Keep waiting for Voice Server Update after that first voice state. If the wait would be longer, the join fails with `STAGE_FULL`.

## Visited guilds

A session [visiting](/http-api/guilds/#visiting-guilds) a guild gets only these events for that guild:

- [Guild Update](/gateway/events/#guild-update) and the role, emoji and sticker events
- Channel create, update and delete events for channels a visitor can read, with only the @everyone overwrite
- [Channel Pins Update](/gateway/events/#channel-pins-update) for channels a visitor can read
- Message and reaction events for the channels set as `focused_channel_id` in [Lazy Request](/gateway/commands/#lazy-request)
- [Thread create, update and delete events](/gateway/threads/#dispatch-events) for public threads in channels that the visitor is allowed to read

Visitors never appear in member lists, presences, typing, voice states or member counts. A visitor with stage support gets the stage instance events and Stage Counts Update for channels a visitor can read, and can't subscribe to a stage audience list. Fluxer ignores member list ranges, [Request Guild Members](/gateway/commands/#request-guild-members), read acknowledgements and typing from a session for a visited guild.

## Presence subscriptions

A session gets a [Presence Update](/gateway/events/#presence-update) for a guild member only if it listed that user in the `members` array of a [Lazy Request](/gateway/commands/#lazy-request) and can view a channel the user can view. Each `members` array replaces the previous set for that guild. If the session loses access to every channel it shares with a user, send that user in `members` again after access returns.

## Ignored events

`ignored_events` in Identify is an array of up to 256 Dispatch event names. Fluxer drops each listed event for the session, and the list can only change with a new Identify. An invalid value closes the connection with `4002`.

Fluxer still sends [Message Create](/gateway/events/#message-create) when `MESSAGE_CREATE` is ignored if the message mentions the user directly or uses `@here` or `@everyone`, but not for a role mention. A dropped event uses no sequence number.

```json
{
  "op": 2,
  "d": {
    "token": "...",
    "properties": {"os": "Linux", "browser": "bot", "device": "bot"},
    "ignored_events": ["TYPING_START", "PRESENCE_UPDATE"]
  }
}
```

## The shard filter

A session that identified with a `shard_id` other than 0 drops every Dispatch that has no guild. This filter does not drop [Rate Limited](/gateway/events/#rate-limited), [Guild Counts Update](/gateway/events/#guild-counts-update) or [Channel Member Counts Update](/gateway/events/#channel-member-counts-update), which are replies to a command the session sent. Account, direct message, relationship and call events arrive only on shard 0 or on a session that sent no [`shard`](/gateway/overview/#sharding) pair.

## What a bot should send

A bot needs no Lazy Request, and if it doesn't use typing or reactions, add `TYPING_START`, `MESSAGE_REACTION_ADD` and `MESSAGE_REACTION_REMOVE` to `ignored_events`.
