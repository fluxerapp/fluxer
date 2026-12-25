// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type ChannelId}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/core/voice_state
import fluxer_gateway/voice/engine
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/guild_state.{
  type Ctx, type Source, type Step, ReissueJob, State,
}
import fluxer_gateway/voice/lifecycle
import fluxer_gateway/voice/permission_sync
import fluxer_gateway/voice/region
import fluxer_gateway/voice/stage/model.{type Listener, Confirmed}
import fluxer_gateway/voice/store
import fluxer_gateway/voice/token
import gleam/dict
import gleam/option.{None, Some}

pub fn admit(
  step: Step,
  ctx: Ctx,
  channel: ChannelId,
  value: Listener,
  on_fluxer_voice: Bool,
) -> Step {
  let #(mute, deaf, member_raw) = case ctx.member(value.user) {
    Some(current) -> {
      let #(mute, deaf) = guild_state.member_mute_deaf(step.state, current)
      #(mute, deaf, Some(guild_state.member_raw(step.state, current)))
    }
    None -> #(value.mute, value.deaf, None)
  }
  let perms =
    guild_state.voice_permissions(ctx, step.state, value.user, channel)
  let created =
    entry.new(
      user: value.user,
      guild: Some(step.state.guild),
      channel:,
      connection_id: value.connection,
      session_id: Some(value.session),
      flags: entry.Flags(
        self_mute: True,
        self_deaf: value.self_deaf,
        self_video: False,
        self_stream: False,
        is_mobile: value.is_mobile,
        suppress: False,
      ),
      mute:,
      deaf:,
    )
    |> entry.set_member(member_raw)
    |> entry.set_routing(value.region_id, value.server_id)
    |> entry.set_fluxer_voice_capable(voice_capable(value))
    |> entry.set_fluxer_voice(on_fluxer_voice)
    |> engine.with_client_os(value.client.os)
    |> mark_minor(ctx, value)
    |> entry.succeed(value.version)
  let step =
    step
    |> guild_state.map_state(guild_state.place(_, created, value.geo))
    |> guild_state.broadcast(created, Some(channel))
  case value.fluxer_voice, model.in_origin(value), value.phase {
    True, _, _ -> {
      permission_sync.enqueue_stage(
        step.state.guild,
        channel,
        value.user,
        permission_sync.StageTarget(
          connection: value.connection,
          room: None,
          region_id: value.region_id,
          server_id: value.server_id,
        ),
        mute,
        deaf,
        perms,
        permission_sync.Speaker,
      )
      bind_nonce(step, value)
    }
    False, True, Confirmed -> {
      permission_sync.enqueue_stage(
        step.state.guild,
        channel,
        value.user,
        permission_sync.StageTarget(
          connection: value.connection,
          room: value.room,
          region_id: value.region_id,
          server_id: value.server_id,
        ),
        mute,
        deaf,
        perms,
        permission_sync.Speaker,
      )
      step
    }
    _, _, _ ->
      region.reissue(
        step,
        ctx,
        ReissueJob(
          user: value.user,
          channel:,
          session_id: Some(value.session),
          base: created,
          geo: value.geo,
          nonce: token.nonce(),
          moved: False,
          suppress: Some(False),
          restore: None,
          sources: [],
        ),
      )
  }
}

fn bind_nonce(step: Step, value: Listener) -> Step {
  case value.nonce {
    "" -> step
    nonce ->
      guild_state.map_state(step, fn(state) {
        State(
          ..state,
          nonces: dict.insert(state.nonces, value.connection, nonce),
        )
      })
  }
}

pub fn demote(step: Step, ctx: Ctx, connection: ConnectionId) -> Step {
  let step = release_speaker_token(step, ctx, connection)
  case store.by_connection(step.state.states, connection) {
    Error(Nil) -> step
    Ok(#(key, current)) ->
      case entry.channel(current) {
        None -> step
        Some(channel) -> {
          let shown =
            current
            |> entry.set_flag(voice_state.Suppress, True)
            |> entry.set_flag(voice_state.SelfMute, True)
            |> entry.set_flag(voice_state.SelfVideo, False)
            |> entry.set_flag(voice_state.SelfStream, False)
            |> entry.bump
          permission_sync.enqueue_stage(
            step.state.guild,
            channel,
            entry.user(current),
            permission_sync.StageTarget(
              connection:,
              room: None,
              region_id: entry.region_id(current),
              server_id: entry.server_id(current),
            ),
            entry.has(current, voice_state.Mute),
            entry.has(current, voice_state.Deaf),
            token.Permissions(
              can_speak: False,
              can_stream: False,
              can_video: False,
            ),
            permission_sync.Audience,
          )
          step
          |> guild_state.emit(guild_state.Broadcast(
            "VOICE_STATE_UPDATE",
            entry.to_raw(shown, entry.Broadcast),
            Some(channel),
            shown,
          ))
          |> lifecycle.remove_states([#(key, current)])
          |> lifecycle.clear_recent([connection])
          |> fn(step) {
            case entry.is_fluxer_voice(current) {
              True ->
                lifecycle.forget_recent_in(step, entry.user(current), channel)
              False -> step
            }
          }
        }
      }
  }
}

fn release_speaker_token(
  step: Step,
  ctx: Ctx,
  connection: ConnectionId,
) -> Step {
  let step =
    region.cancel_reissues(step, ctx, fn(job) {
      case job {
        ReissueJob(base:, ..) -> entry.connection_id(base) == connection
        _ -> False
      }
    })
  case guild_state.pending_of(step.state, connection) {
    Ok(pending) ->
      lifecycle.clear_pending_connection(step, ctx, connection, pending.user)
    Error(Nil) -> step
  }
}

pub fn disconnect_all(step: Step, ctx: Ctx, channel: ChannelId) -> Step {
  lifecycle.disconnect_channel(step, ctx, channel)
}

pub fn release(step: Step, ctx: Ctx, connection: ConnectionId) -> Step {
  case store.by_connection(step.state.states, connection) {
    Ok(#(key, old)) -> lifecycle.release_one(step, ctx, key, old)
    Error(Nil) -> step
  }
}

pub fn move_into_voice(
  step: Step,
  ctx: Ctx,
  value: Listener,
  from: ChannelId,
  target: ChannelId,
  sources: List(Source),
) -> Step {
  let perms = guild_state.voice_permissions(ctx, step.state, value.user, target)
  let #(mute, deaf) = case ctx.member(value.user) {
    Some(current) -> guild_state.member_mute_deaf(step.state, current)
    None -> #(value.mute, value.deaf)
  }
  let base =
    entry.new(
      user: value.user,
      guild: Some(step.state.guild),
      channel: target,
      connection_id: value.connection,
      session_id: Some(value.session),
      flags: entry.Flags(
        self_mute: value.self_mute,
        self_deaf: value.self_deaf,
        self_video: False,
        self_stream: False,
        is_mobile: value.is_mobile,
        suppress: !perms.can_speak,
      ),
      mute:,
      deaf:,
    )
    |> entry.set_fluxer_voice_capable(voice_capable(value))
    |> entry.set_fluxer_voice(value.fluxer_voice)
    |> engine.with_client_os(value.client.os)
    |> mark_minor(ctx, value)
    |> entry.succeed(value.version)
  let step = lifecycle.mark_transition(step, value.user, target)
  let step = case
    option.is_some(ctx.member(value.user))
    && !guild_state.can_view_and_connect(ctx, value.user, target)
  {
    True -> lifecycle.grant_access(step, ctx, value.user, target)
    False -> step
  }
  let step =
    guild_state.broadcast_move(step, with_member(base, step, ctx), Some(from))
  region.reissue(
    step,
    ctx,
    ReissueJob(
      user: value.user,
      channel: target,
      session_id: Some(value.session),
      base:,
      geo: value.geo,
      nonce: token.nonce(),
      moved: True,
      suppress: Some(!perms.can_speak),
      restore: None,
      sources:,
    ),
  )
}

fn with_member(value: Entry, step: Step, ctx: Ctx) -> Entry {
  case ctx.member(entry.user(value)) {
    Some(current) ->
      entry.set_member(value, Some(guild_state.member_raw(step.state, current)))
    None -> value
  }
}

pub fn voice_capable(value: Listener) -> Bool {
  value.client.declared || value.fluxer_voice
}

fn mark_minor(built: Entry, ctx: Ctx, value: Listener) -> Entry {
  case guild_state.v2_rules(built) {
    True -> entry.set_minor(built, minor_of(ctx, value))
    False -> built
  }
}

fn minor_of(ctx: Ctx, value: Listener) -> Bool {
  case ctx.adult(value.user) {
    Some(adult) -> !adult
    None -> value.minor
  }
}
