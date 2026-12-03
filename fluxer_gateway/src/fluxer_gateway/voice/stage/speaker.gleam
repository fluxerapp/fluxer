// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type ChannelId}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/core/voice_state
import fluxer_gateway/voice/connection as voice_connection
import fluxer_gateway/voice/entry
import fluxer_gateway/voice/guild_state.{type Ctx, type Step, ReissueJob}
import fluxer_gateway/voice/lifecycle
import fluxer_gateway/voice/permission_sync
import fluxer_gateway/voice/region
import fluxer_gateway/voice/stage/model.{type Listener, Confirmed}
import fluxer_gateway/voice/store
import fluxer_gateway/voice/token
import gleam/option.{None, Some}

pub fn admit(
  step: Step,
  ctx: Ctx,
  channel: ChannelId,
  value: Listener,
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
  let step =
    step
    |> guild_state.map_state(guild_state.place(_, created, value.geo))
    |> guild_state.broadcast(created, Some(channel))
  case model.in_origin(value), value.phase {
    True, Confirmed -> {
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
    _, _ ->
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
        ),
      )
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
    Ok(#(key, old)) -> voice_connection.release_one(step, ctx, key, old)
    Error(Nil) -> step
  }
}

pub fn move_into_voice(
  step: Step,
  ctx: Ctx,
  value: Listener,
  target: ChannelId,
) -> Step {
  let perms = guild_state.voice_permissions(ctx, step.state, value.user, target)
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
      mute: value.mute,
      deaf: value.deaf,
    )
  let step = lifecycle.mark_transition(step, value.user, target)
  let step = case
    option.is_some(ctx.member(value.user))
    && !guild_state.can_view_and_connect(ctx, value.user, target)
  {
    True -> lifecycle.grant_access(step, ctx, value.user, target)
    False -> step
  }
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
    ),
  )
}
