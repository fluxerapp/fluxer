// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import fluxer_gateway/config/rollout
import fluxer_gateway/core/channel.{type Channel}
import fluxer_gateway/core/error.{type GatewayError, type RpcError}
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/voice_key.{type ConnectionId, type VoiceKey}
import fluxer_gateway/core/voice_state
import fluxer_gateway/voice/connection
import fluxer_gateway/voice/engine
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/geo.{type Geo}
import fluxer_gateway/voice/guild_state.{
  type Ctx, type RpcCall, type Source, type Step, ReissueJob, Restore, Source,
  State,
}
import fluxer_gateway/voice/lifecycle
import fluxer_gateway/voice/member
import fluxer_gateway/voice/p2p
import fluxer_gateway/voice/permissions
import fluxer_gateway/voice/region
import fluxer_gateway/voice/replace
import fluxer_gateway/voice/store
import fluxer_gateway/voice/stream/guild as stream_guild
import fluxer_gateway/voice/swept_join
import fluxer_gateway/voice/token
import fluxer_gateway/voice/virtual_access
import gleam/bool
import gleam/dict
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

fn recent_restore_ms() -> Int {
  durations.voice().guild_rpc_recent_restore_ms
}

pub fn client_update(step: Step, ctx: Ctx, update: guild_state.Update) -> Step {
  let lost = replace.rejoin_of(step, update)
  let step = replace.cancel_rejoins(step, ctx, update, region.cancel_reissues)
  let step = case device_elsewhere(step, ctx, update) {
    Some(#(pair, target)) -> move_device(step, ctx, update, pair, target)
    None -> connection.update(step, ctx, update)
  }
  case lost {
    Some(found) -> replace.rejoin(step, ctx, found, region.reissue)
    None -> step
  }
}

fn device_elsewhere(
  step: Step,
  ctx: Ctx,
  update: guild_state.Update,
) -> Option(#(#(VoiceKey, Entry), ChannelId)) {
  let session = guild_state.session_text(update.session)
  case update.channel, update.connection_id {
    guild_state.Join(target), Some(conn) ->
      case store.by_connection(step.state.states, conn) {
        Ok(#(_, current) as pair) ->
          case
            guild_state.v2_rules(current)
            && entry.user(current) == update.session.user
            && !entry.in_channel(current, target)
            && guild_state.held_elsewhere(step.state, ctx, current, session)
          {
            True -> Some(#(pair, target))
            False -> None
          }
        Error(Nil) -> None
      }
    _, _ -> None
  }
}

fn move_device(
  step: Step,
  ctx: Ctx,
  update: guild_state.Update,
  pair: #(VoiceKey, Entry),
  target: ChannelId,
) -> Step {
  let user = update.session.user
  let checked = {
    use _ <- result.try(option.to_result(
      ctx.member(user),
      error.VoiceMemberNotFound,
    ))
    use found <- result.try(option.to_result(
      ctx.channel(target),
      error.VoiceChannelNotFound,
    ))
    use <- bool.guard(
      !channel.is_voice_like(channel.kind(found)),
      Error(error.VoiceChannelNotVoice),
    )
    use Nil <- result.try(permissions.check(
      ctx,
      step.state,
      user,
      target,
      found,
      False,
    ))
    use <- bool.guard(
      !engine_admits(step.state, user, target, [
        engine.capable_entry(pair.1),
      ]),
      Error(error.VoiceEngineUnsupported),
    )
    case guild_state.join_decision(step.state, False, target) {
      p2p.Reject(reason) -> Error(reason)
      _ -> Ok(Nil)
    }
  }
  case checked {
    Error(reason) ->
      guild_state.send_error(
        step,
        guild_state.session_text(update.session),
        reason,
      )
    Ok(Nil) -> execute_move(step, ctx, user, target, [pair])
  }
}

pub fn handle(
  step: Step,
  ctx: Ctx,
  call: RpcCall,
) -> #(Step, Result(Json, RpcError)) {
  case call {
    guild_state.MemberVoice(user, mute, deaf) ->
      case member.update_member_voice(step, ctx, user, mute, deaf) {
        Ok(step) -> #(step, Ok(success([])))
        Error(_) -> #(step, Error(error.RpcInternalError))
      }
    guild_state.DisconnectIfInChannel(user, channel, conn) ->
      disconnect_if_in_channel(step, ctx, user, channel, conn, None)
    guild_state.DisconnectIfInChannelBound(user, channel, conn, nonce) ->
      disconnect_if_in_channel(step, ctx, user, channel, conn, Some(nonce))
    guild_state.Confirm(conn, nonce) -> confirm(step, ctx, conn, nonce)
    guild_state.ChannelStates(channel) -> #(
      step,
      Ok(json.object([#("voice_states", channel_states(step, channel))])),
    )
    guild_state.MoveMember(user, moderator, channel, conn) ->
      move_member(step, ctx, user, moderator, channel, conn)
    guild_state.GetVoiceState(user) -> #(
      step,
      Ok(json.object([#("voice_state", voice_state_of(step, user))])),
    )
    guild_state.SwitchRegion(channel) ->
      case region.switch_region(step, ctx, channel) {
        Ok(step) -> #(step, Ok(success([])))
        Error(_) -> #(step, Error(error.RpcInternalError))
      }
    guild_state.Stage(_) -> #(step, Error(error.RpcFailed("stage_unavailable")))
    guild_state.ReplaceServer(user, channel, conn, move_id, epoch) ->
      replace.start(
        step,
        ctx,
        user,
        channel,
        conn,
        move_id,
        epoch,
        region.reissue,
        region.cancel_reissues,
      )
    guild_state.StreamOp(call) -> stream_guild.handle(step, ctx, call)
    guild_state.ServerMoved(user, channel, conn, region_id, server_id, epoch) ->
      replace.server_moved(
        step,
        ctx,
        user,
        channel,
        conn,
        #(region_id, server_id),
        epoch,
      )
    guild_state.ClearStreams(user, channel, conn, stream, video) -> {
      let #(step, cleared) =
        member.clear_streams(step, user, channel, conn, stream, video)
      #(step, Ok(success([#("cleared", json.int(cleared))])))
    }
  }
}

pub fn voice_state_of(step: Step, user: UserId) -> Json {
  guild_state.user_entries(step.state, user)
  |> list.map(fn(pair) { pair.1 })
  |> list.sort(fn(a, b) { int.compare(entry.version(b), entry.version(a)) })
  |> list.first
  |> option.from_result
  |> json.nullable(entry.to_json(_, entry.External))
}

fn success(extra: List(#(String, Json))) -> Json {
  json.object([#("success", json.bool(True)), ..extra])
}

fn ignored() -> Json {
  success([#("ignored", json.bool(True))])
}

fn ignored_for(reason: String) -> Json {
  success([#("ignored", json.bool(True)), #("reason", json.string(reason))])
}

fn failure(reason: GatewayError) -> Json {
  json.object([
    #("success", json.bool(False)),
    #("error", json.string(reason_text(reason))),
  ])
}

pub fn reason_text(reason: GatewayError) -> String {
  case reason {
    error.VoiceUserNotInVoice -> "user_not_in_voice"
    error.VoiceChannelNotFound -> "channel_not_found"
    error.VoiceChannelNotVoice -> "channel_not_voice"
    error.VoiceModeratorMissingConnect -> "moderator_missing_connect"
    error.VoicePermissionDenied -> "target_missing_connect"
    error.VoiceConnectionNotFound | error.VoiceMissingConnectionId ->
      "connection_not_found"
    other -> atom_name(other)
  }
}

fn atom_name(reason: GatewayError) -> String {
  case reason {
    error.VoiceConnectionNotFound -> "voice_connection_not_found"
    error.VoiceChannelNotFound -> "voice_channel_not_found"
    error.VoiceChannelNotVoice -> "voice_channel_not_voice"
    error.VoiceMemberNotFound -> "voice_member_not_found"
    error.VoiceUserNotInVoice -> "voice_user_not_in_voice"
    error.VoiceGuildNotFound -> "voice_guild_not_found"
    error.VoicePermissionDenied -> "voice_permission_denied"
    error.VoiceMemberTimedOut -> "voice_member_timed_out"
    error.VoiceChannelFull -> "voice_channel_full"
    error.VoiceConnectionLimitReached -> "voice_connection_limit_reached"
    error.VoiceMissingConnectionId -> "voice_missing_connection_id"
    error.VoiceInvalidUserId -> "voice_invalid_user_id"
    error.VoiceInvalidChannelId -> "voice_invalid_channel_id"
    error.VoiceInvalidState -> "voice_invalid_state"
    error.VoiceUserMismatch -> "voice_user_mismatch"
    error.VoiceTokenFailed -> "voice_token_failed"
    error.VoiceGuildIdMissing -> "voice_guild_id_missing"
    error.VoiceInvalidGuildId -> "voice_invalid_guild_id"
    error.VoiceModeratorMissingConnect -> "voice_moderator_missing_connect"
    error.VoiceUnclaimedAccount -> "voice_unclaimed_account"
    error.VoiceAccountVerificationRequired ->
      "voice_account_verification_required"
    error.VoiceAgeRestricted -> "voice_age_restricted"
    error.VoiceUpdateRateLimited -> "voice_update_rate_limited"
    error.VoiceNonceMismatch -> "voice_nonce_mismatch"
    error.VoicePendingExpired -> "voice_pending_expired"
    error.VoiceCameraUserLimit -> "voice_camera_user_limit"
    error.VoiceE2eeRequired -> "voice_e2ee_required"
    error.VoiceP2pConsentRequired -> "voice_p2p_consent_required"
    error.VoiceP2pUnavailable -> "voice_p2p_unavailable"
    error.VoiceP2pNativeRequired -> "voice_p2p_native_required"
    error.VoiceStageFull -> "stage_full"
    error.VoiceStageClientUnsupported -> "stage_client_unsupported"
    error.VoiceStageUnavailable -> "stage_channels_unavailable"
    error.VoiceEngineUnsupported -> "voice_engine_unsupported"
    error.VoiceEngineUnavailable -> "voice_engine_unavailable"
    error.VoiceNotConfigured -> "voice_not_configured"
    error.VoiceMoveEngineRefused -> "voice_move_engine_refused"
    error.DmChannelNotFound -> "dm_channel_not_found"
    error.DmNotRecipient -> "dm_not_recipient"
    error.DmInvalidChannelType -> "dm_invalid_channel_type"
    error.ValidationInvalidSnowflake -> "validation_invalid_snowflake"
    error.ValidationNullSnowflake -> "validation_null_snowflake"
    error.ValidationInvalidSnowflakeList -> "validation_invalid_snowflake_list"
    error.ValidationExpectedList -> "validation_expected_list"
    error.ValidationExpectedMap -> "validation_expected_map"
    error.ValidationMissingField -> "validation_missing_field"
    error.ValidationInvalidParams -> "validation_invalid_params"
    error.InternalError -> "internal_error"
    error.TimeoutError -> "timeout"
    error.UnknownError | error.UnlistedError -> "unknown_error"
  }
}

fn disconnect_if_in_channel(
  step: Step,
  ctx: Ctx,
  user: UserId,
  channel: ChannelId,
  conn: Option(ConnectionId),
  nonce: Option(String),
) -> #(Step, Result(Json, RpcError)) {
  case conn {
    None -> {
      let matching =
        guild_state.user_entries(step.state, user)
        |> list.filter(fn(pair) { voice_key.channel(pair.0) == channel })
      case matching {
        [] -> #(
          step
            |> lifecycle.clear_pending_for_user_channel(ctx, user, channel)
            |> lifecycle.forget_key_if_idle(Some(channel)),
          Ok(ignored()),
        )
        _ -> #(
          step
            |> release_pending_of(ctx, user, matching, None)
            |> lifecycle.remove_with_recent(ctx, user, matching),
          Ok(success([])),
        )
      }
    }
    Some(conn) -> disconnect_connection(step, ctx, user, channel, conn, nonce)
  }
}

fn disconnect_connection(
  step: Step,
  ctx: Ctx,
  user: UserId,
  channel: ChannelId,
  conn: ConnectionId,
  nonce: Option(String),
) -> #(Step, Result(Json, RpcError)) {
  case store.by_connection(step.state.states, conn) {
    Error(Nil) -> {
      let in_channel = case store.key_of(step.state.pending, conn) {
        Ok(key) -> voice_key.channel(key) == channel
        Error(Nil) -> False
      }
      let step = case in_channel {
        True -> clear_left_pending(step, ctx, conn, user, nonce)
        False -> step
      }
      #(step, Ok(ignored()))
    }
    Ok(#(key, value)) ->
      case
        voice_key.user(key) == user && voice_key.channel(key) == channel,
        source_of_reissue(step.state, conn, user, value, nonce),
        guild_state.stale_nonce(guild_state.nonce_of(step.state, value), nonce)
      {
        False, _, _ -> #(step, Ok(ignored()))
        True, True, _ -> #(
          guild_state.map_state(step, guild_state.mark_source_left(_, conn)),
          Ok(ignored_for("superseded")),
        )
        True, False, True -> {
          let step = clear_left_pending(step, ctx, conn, user, nonce)
          case store.has_connection(step.state.states, conn) {
            True -> #(step, Ok(ignored()))
            False -> #(step, Ok(success([])))
          }
        }
        True, False, False -> #(
          step
            |> release_pending_of(ctx, user, [#(key, value)], nonce)
            |> lifecycle.remove_with_recent(ctx, user, [#(key, value)]),
          Ok(success([])),
        )
      }
  }
}

fn release_pending_of(
  step: Step,
  ctx: Ctx,
  user: UserId,
  removed: List(#(VoiceKey, Entry)),
  nonce: Option(String),
) -> Step {
  list.fold(removed, step, fn(acc, pair) {
    case guild_state.v2_rules(pair.1) {
      True ->
        lifecycle.release_pending_connection(
          acc,
          ctx,
          voice_key.connection(pair.0),
          user,
          nonce,
        )
      False -> acc
    }
  })
}

fn source_of_reissue(
  state: guild_state.State,
  conn: ConnectionId,
  user: UserId,
  value: Entry,
  nonce: Option(String),
) -> Bool {
  case nonce, guild_state.pending_of(state, conn) {
    Some(_), Ok(pending) ->
      pending.user == user
      && pending.nonce != nonce
      && guild_state.nonce_of(state, value) == nonce
    _, _ -> False
  }
}

fn clear_left_pending(
  step: Step,
  ctx: Ctx,
  conn: ConnectionId,
  user: UserId,
  nonce: Option(String),
) -> Step {
  case guild_state.pending_of(step.state, conn) {
    Ok(pending) ->
      case
        guild_state.v2_rules(pending.entry)
        && guild_state.stale_nonce(pending.nonce, nonce)
      {
        True -> step
        False -> lifecycle.clear_pending_connection(step, ctx, conn, user)
      }
    Error(Nil) -> step
  }
}

fn confirm(
  step: Step,
  ctx: Ctx,
  conn: Option(ConnectionId),
  nonce: Option(String),
) -> #(Step, Result(Json, RpcError)) {
  case conn {
    None -> #(step, Ok(failure(error.VoiceMissingConnectionId)))
    Some(conn) ->
      case guild_state.pending_of(step.state, conn) {
        Ok(pending) ->
          case
            guild_state.pending_lapsed(pending, ctx.now_ms),
            nonce == pending.nonce,
            left_by_a_move(step.state, conn, nonce)
          {
            True, _, _ -> #(step, Ok(failure(error.VoicePendingExpired)))
            False, False, True -> #(step, Ok(ignored_for("superseded")))
            False, False, False -> #(
              step,
              Ok(failure(error.VoiceNonceMismatch)),
            )
            False, True, _ -> confirm_pending(step, ctx, conn, pending)
          }
        Error(Nil) ->
          case
            store.has_connection(step.state.states, conn),
            left_by_a_move(step.state, conn, nonce),
            swept_join.recently_swept(conn, nonce, ctx.now_ms)
          {
            True, _, _ -> #(step, Ok(success([])))
            False, True, _ -> #(step, Ok(ignored_for("superseded")))
            False, False, True -> #(
              step,
              Ok(failure(error.VoicePendingExpired)),
            )
            False, False, False -> restore_recent(step, ctx, conn)
          }
      }
  }
}

fn left_by_a_move(
  state: guild_state.State,
  conn: ConnectionId,
  nonce: Option(String),
) -> Bool {
  let left = fn(sources: List(Source)) {
    option.is_some(nonce)
    && list.any(sources, fn(source) {
      source.connection_id == conn && source.nonce == nonce
    })
  }
  list.any(store.values(state.pending), fn(pending) { left(pending.sources) })
  || list.any(dict.values(state.fetches), fn(fetch) {
    case fetch.job {
      ReissueJob(sources:, ..) -> left(sources)
      _ -> False
    }
  })
}

fn confirm_pending(
  step: Step,
  ctx: Ctx,
  conn: ConnectionId,
  pending: guild_state.Pending,
) -> #(Step, Result(Json, RpcError)) {
  let value = case guild_state.connected(step.state, conn) {
    Ok(current) ->
      entry.set_routing(
        current,
        entry.region_id(pending.entry),
        entry.server_id(pending.entry),
      )
    Error(Nil) -> pending.entry
  }
  let checked = {
    use Nil <- result.try(admissible(ctx, step, value))
    use Nil <- result.try(pending_limit(ctx, step, pending, value))
    guild_state.activation_violation(step.state, value)
  }
  case checked {
    Error(reason) -> #(
      lifecycle.clear_pending_connection(step, ctx, conn, pending.user),
      Ok(failure(reason)),
    )
    Ok(Nil) ->
      case invariant(step, conn, value) {
        Error(reason) -> #(step, Ok(failure(reason)))
        Ok(Nil) -> #(
          connection.activate_pending(
            step,
            ctx,
            guild_state.Pending(..pending, entry: value),
          ),
          Ok(success([])),
        )
      }
  }
}

fn invariant(
  step: Step,
  conn: ConnectionId,
  value: Entry,
) -> Result(Nil, GatewayError) {
  case entry.channel(value) {
    Some(channel) ->
      [
        value,
        ..guild_state.channel_entries(step.state, channel)
        |> list.filter(fn(other) { entry.connection_id(other) != conn })
      ]
      |> p2p.invariant_violation(None)
    None -> Ok(Nil)
  }
}

fn restore_recent(
  step: Step,
  ctx: Ctx,
  conn: ConnectionId,
) -> #(Step, Result(Json, RpcError)) {
  let restore_ms = recent_restore_ms()
  case store.by_connection(step.state.recent, conn) {
    Ok(#(_, recent)) if ctx.now_ms - recent.disconnected_at < restore_ms -> {
      let checked = {
        use Nil <- result.try(admissible(ctx, step, recent.entry))
        within_limit(ctx, step, recent.entry)
      }
      case checked {
        Error(reason) -> #(
          lifecycle.clear_recent(step, [conn]),
          Ok(failure(reason)),
        )
        Ok(Nil) -> restore_checked(step, conn, recent)
      }
    }
    _ -> #(step, Ok(failure(error.VoiceConnectionNotFound)))
  }
}

fn admissible(ctx: Ctx, step: Step, value: Entry) -> Result(Nil, GatewayError) {
  let user = entry.user(value)
  case entry.channel(value) {
    None -> Error(error.VoiceChannelNotFound)
    Some(channel) ->
      case ctx.channel(channel), ctx.member(user) {
        None, _ -> Error(error.VoiceChannelNotFound)
        Some(_), None -> Error(error.VoicePermissionDenied)
        Some(_), Some(_) -> permissions.readmit(ctx, step.state, value, channel)
      }
  }
}

fn pending_limit(
  ctx: Ctx,
  step: Step,
  pending: guild_state.Pending,
  value: Entry,
) -> Result(Nil, GatewayError) {
  case pending.moved {
    True -> Ok(Nil)
    False -> within_limit(ctx, step, value)
  }
}

fn within_limit(
  ctx: Ctx,
  step: Step,
  value: Entry,
) -> Result(Nil, GatewayError) {
  case entry.channel(value) {
    Some(channel) ->
      permissions.check_user_limit(ctx, step.state, entry.user(value), channel)
    None -> Ok(Nil)
  }
}

fn restore_checked(
  step: Step,
  conn: ConnectionId,
  recent: guild_state.Recent,
) -> #(Step, Result(Json, RpcError)) {
  let violation = case
    guild_state.activation_violation(step.state, recent.entry)
  {
    Ok(Nil) -> invariant(step, conn, recent.entry)
    refused -> refused
  }
  case violation {
    Error(reason) -> #(step, Ok(failure(reason)))
    Ok(Nil) -> {
      let step =
        guild_state.map_state(step, fn(state) {
          State(..state, recent: store.delete_connection(state.recent, conn))
          |> guild_state.place(recent.entry, recent.geo)
        })
      #(
        guild_state.broadcast(step, recent.entry, entry.channel(recent.entry)),
        Ok(success([])),
      )
    }
  }
}

pub fn channel_states(step: Step, channel: ChannelId) -> Json {
  guild_state.channel_entries(step.state, channel)
  |> json.array(fn(value) {
    let base = [
      #("connection_id", voice_key.connection_json(entry.connection_id(value))),
      #("user_id", id.user_json(entry.user(value))),
      #("channel_id", id.channel_json(channel)),
    ]
    let routing =
      [
        #("region_id", entry.region_id(value)),
        #("server_id", entry.server_id(value)),
      ]
      |> list.filter_map(fn(pair) {
        case pair.1 {
          Some(text) -> Ok(#(pair.0, json.string(text)))
          None -> Error(Nil)
        }
      })
    json.object(
      list.flatten([
        base,
        routing,
        entry.mute_fields(value),
        [#("fluxer_voice", json.bool(entry.is_fluxer_voice(value)))],
      ]),
    )
  })
}

fn move_member(
  step: Step,
  ctx: Ctx,
  user: UserId,
  moderator: UserId,
  channel: Option(ChannelId),
  conn: Option(ConnectionId),
) -> #(Step, Result(Json, RpcError)) {
  case channel {
    None ->
      case v2_member(step.state, user) {
        True -> disconnect_member(step, ctx, user, conn)
        False -> legacy_disconnect_member(step, ctx, user, conn)
      }
    Some(target) -> {
      let mine = guild_state.user_entries(step.state, user)
      let selected =
        list.filter(mine, fn(pair) {
          chosen(conn, voice_key.connection(pair.0))
        })
      let flights =
        moves_in_flight(step.state, user, conn)
        |> list.filter(fn(flight) { guild_state.v2_rules(flight.base) })
      case mine, selected, flights {
        [], _, [] -> #(step, Ok(failure(error.VoiceUserNotInVoice)))
        _, [], [] -> #(step, Ok(failure(error.VoiceConnectionNotFound)))
        _, _, _ ->
          move_to(step, ctx, user, moderator, target, selected, flights)
      }
    }
  }
}

type Flight {
  Flight(
    base: Entry,
    toward: ChannelId,
    geo: Geo,
    restore: Option(guild_state.Restore),
    sources: List(Source),
    held: Held,
  )
}

type Held {
  HeldFetch(nonce: String)
  HeldPending(conn: ConnectionId)
}

fn moves_in_flight(
  state: guild_state.State,
  user: UserId,
  conn: Option(ConnectionId),
) -> List(Flight) {
  let moving = fn(base: Entry) {
    chosen(conn, entry.connection_id(base))
    && !store.has_connection(state.states, entry.connection_id(base))
  }
  let fetching =
    dict.to_list(state.fetches)
    |> list.filter_map(fn(pair) {
      case { pair.1 }.job {
        ReissueJob(
          user: owner,
          channel:,
          base:,
          geo:,
          moved: True,
          restore:,
          sources:,
          ..,
        )
          if owner == user
        ->
          case moving(base) {
            True ->
              Ok(Flight(
                base:,
                toward: channel,
                geo:,
                restore:,
                sources:,
                held: HeldFetch(pair.0),
              ))
            False -> Error(Nil)
          }
        _ -> Error(Nil)
      }
    })
  let landing =
    store.of_user(state.pending, user)
    |> list.filter_map(fn(pair) {
      let #(key, pending) = pair
      case pending.moved && moving(pending.entry) {
        True ->
          Ok(Flight(
            base: pending.entry,
            toward: pending.channel,
            geo: pending.geo,
            restore: Some(Restore(
              channel: pending.channel,
              had_access: virtual_access.has_voice_access(
                state.access,
                user,
                pending.channel,
              ),
              nonce: pending.nonce,
            )),
            sources: [
              Source(
                channel: pending.channel,
                connection_id: voice_key.connection(key),
                nonce: pending.nonce,
              ),
              ..pending.sources
            ],
            held: HeldPending(voice_key.connection(key)),
          ))
        False -> Error(Nil)
      }
    })
  list.append(fetching, landing)
}

fn chosen(conn: Option(ConnectionId), found: ConnectionId) -> Bool {
  case conn {
    Some(wanted) -> wanted == found
    None -> True
  }
}

fn disconnect_member(
  step: Step,
  ctx: Ctx,
  user: UserId,
  conn: Option(ConnectionId),
) -> #(Step, Result(Json, RpcError)) {
  let mine = guild_state.user_entries(step.state, user)
  let active =
    list.filter(mine, fn(pair) { chosen(conn, voice_key.connection(pair.0)) })
  let moving =
    store.of_user(step.state.pending, user)
    |> list.filter(fn(pair) {
      { pair.1 }.moved
      && chosen(conn, voice_key.connection(pair.0))
      && !store.has_connection(step.state.states, voice_key.connection(pair.0))
    })
  let reissuing = fn(job: guild_state.Job) {
    case job {
      ReissueJob(user: owner, base:, ..) ->
        owner == user && chosen(conn, entry.connection_id(base))
      _ -> False
    }
  }
  let fetching =
    dict.values(step.state.fetches)
    |> list.any(fn(fetch) { reissuing(fetch.job) })
  case active, moving, fetching, mine, conn {
    [], [], False, [_, ..], Some(_) -> #(
      step,
      Ok(failure(error.VoiceConnectionNotFound)),
    )
    [], [], False, _, _ -> #(step, Ok(failure(error.VoiceUserNotInVoice)))
    _, _, _, _, _ -> {
      list.each(moving, fn(pair) {
        guild_state.spawn_force_disconnect_bound(
          step.state.guild,
          { pair.1 }.entry,
          guild_state.pending_nonce(pair.1),
        )
      })
      let step =
        step
        |> region.cancel_reissues(ctx, reissuing)
        |> list.fold(active, _, fn(acc, pair) {
          lifecycle.remove_one(acc, ctx, pair.0, pair.1)
        })
        |> list.fold(moving, _, fn(acc, pair) {
          lifecycle.clear_pending_connection(
            acc,
            ctx,
            voice_key.connection(pair.0),
            user,
          )
        })
        |> lifecycle.cleanup_access(ctx, user)
      #(step, Ok(success([])))
    }
  }
}

fn v2_member(state: guild_state.State, user: UserId) -> Bool {
  rollout.fluxer_voice_enabled()
  || list.any(guild_state.user_entries(state, user), fn(pair) {
    entry.is_fluxer_voice(pair.1)
  })
  || list.any(store.of_user(state.pending, user), fn(pair) {
    entry.is_fluxer_voice({ pair.1 }.entry)
  })
  || list.any(dict.values(state.fetches), fn(fetch) {
    case fetch.job {
      ReissueJob(user: owner, base:, ..) ->
        owner == user && entry.is_fluxer_voice(base)
      _ -> False
    }
  })
}

fn legacy_disconnect_member(
  step: Step,
  ctx: Ctx,
  user: UserId,
  conn: Option(ConnectionId),
) -> #(Step, Result(Json, RpcError)) {
  let mine = guild_state.user_entries(step.state, user)
  let selected =
    list.filter(mine, fn(pair) { chosen(conn, voice_key.connection(pair.0)) })
  case mine, selected, conn {
    [], _, _ -> legacy_disconnect_moving(step, ctx, user, conn)
    _, [], None -> #(step, Ok(failure(error.VoiceUserNotInVoice)))
    _, [], Some(_) -> #(step, Ok(failure(error.VoiceConnectionNotFound)))
    _, _, _ -> #(
      step
        |> lifecycle.remove_states(selected)
        |> lifecycle.forget_keys_for(selected)
        |> guild_state.broadcast_disconnects(selected)
        |> lifecycle.cleanup_access(ctx, user),
      Ok(success([])),
    )
  }
}

fn legacy_disconnect_moving(
  step: Step,
  ctx: Ctx,
  user: UserId,
  conn: Option(ConnectionId),
) -> #(Step, Result(Json, RpcError)) {
  let moving = fn(job: guild_state.Job) {
    case job {
      ReissueJob(user: owner, moved: True, base:, ..) ->
        owner == user && chosen(conn, entry.connection_id(base))
      _ -> False
    }
  }
  let pending =
    store.of_user(step.state.pending, user)
    |> list.filter(fn(pair) {
      { pair.1 }.moved && chosen(conn, voice_key.connection(pair.0))
    })
  let fetching =
    dict.values(step.state.fetches)
    |> list.any(fn(fetch) { moving(fetch.job) })
  case pending == [] && !fetching {
    True -> #(step, Ok(failure(error.VoiceUserNotInVoice)))
    False -> {
      list.each(pending, fn(pair) {
        guild_state.spawn_force_disconnect_bound(
          step.state.guild,
          { pair.1 }.entry,
          None,
        )
      })
      let step =
        step
        |> region.cancel_reissues(ctx, moving)
        |> list.fold(pending, _, fn(acc, pair) {
          lifecycle.clear_pending_connection(
            acc,
            ctx,
            voice_key.connection(pair.0),
            user,
          )
        })
      #(step, Ok(success([])))
    }
  }
}

fn turned(flight: Flight) -> Entry {
  entry.bump(entry.without_stream_state(flight.base))
}

fn move_to(
  step: Step,
  ctx: Ctx,
  user: UserId,
  moderator: UserId,
  target: ChannelId,
  selected: List(#(VoiceKey, Entry)),
  flights: List(Flight),
) -> #(Step, Result(Json, RpcError)) {
  let moving =
    list.filter(selected, fn(pair) {
      !guild_state.v2_rules(pair.1) || entry.channel(pair.1) != Some(target)
    })
  let turning = list.filter(flights, fn(found) { found.toward != target })
  let bases =
    list.append(
      list.map(moving, fn(pair) { pair.1 }),
      list.map(turning, fn(found) { found.base }),
    )
  let checked = {
    use Nil <- result.try(target_refusal(ctx.channel(target)))
    use <- bool.guard(
      !guild_state.can_view_and_connect(ctx, moderator, target),
      Error(error.VoiceModeratorMissingConnect),
    )
    use <- bool.guard(bases == [], Ok(Nil))
    use <- bool.guard(
      list.any(bases, fn(base) { guild_state.age_refused(ctx, base, target) }),
      Error(error.VoiceAgeRestricted),
    )
    move_admission(
      step.state,
      user,
      target,
      list.map(bases, engine.capable_entry),
    )
  }
  case checked, moving, turning {
    Error(reason), _, _ -> #(step, Ok(failure(reason)))
    Ok(Nil), [], [] -> #(step, Ok(success([])))
    Ok(Nil), _, _ -> #(
      step
        |> execute_move(ctx, user, target, moving)
        |> retarget(ctx, user, target, turning),
      Ok(success([])),
    )
  }
}

fn retarget(
  step: Step,
  ctx: Ctx,
  user: UserId,
  target: ChannelId,
  flights: List(Flight),
) -> Step {
  use <- bool.guard(flights == [], step)
  let step =
    step
    |> lifecycle.mark_transition(user, target)
    |> guild_state.map_state(fn(state) {
      list.fold(flights, state, fn(acc, flight) {
        case flight.held {
          HeldFetch(nonce) ->
            State(..acc, fetches: dict.delete(acc.fetches, nonce))
          HeldPending(conn) ->
            State(..acc, pending: store.delete_connection(acc.pending, conn))
        }
      })
    })
  let step =
    grant_target(step, ctx, user, target)
    |> list.fold(flights, _, fn(acc, flight) {
      guild_state.broadcast_move(
        acc,
        entry.set_channel(turned(flight), Some(target)),
        Some(flight.toward),
      )
    })
  let step =
    list.fold(flights, step, fn(acc, flight) {
      let base = turned(flight)
      let perms =
        guild_state.join_permissions(
          ctx,
          acc.state,
          user,
          target,
          entry.fluxer_voice_capable(base),
        )
      region.reissue(
        acc,
        ctx,
        ReissueJob(
          user:,
          channel: target,
          session_id: entry.session_id(base),
          base: moved_base(acc, ctx, user, base),
          geo: flight.geo,
          nonce: token.nonce(),
          moved: True,
          suppress: Some(!perms.can_speak),
          restore: flight.restore,
          sources: flight.sources,
        ),
      )
    })
  list.fold(flights, step, fn(acc, flight) {
    acc
    |> lifecycle.abandon_transition(ctx, user, flight.toward)
    |> lifecycle.forget_key_if_idle(Some(flight.toward))
  })
  |> lifecycle.cleanup_access(ctx, user)
}

pub fn target_refusal(found: Option(Channel)) -> Result(Nil, GatewayError) {
  case found {
    None -> Error(error.VoiceChannelNotFound)
    Some(value) ->
      case guild_state.channel_facts(value).is_voice {
        True -> Ok(Nil)
        False -> Error(error.VoiceChannelNotVoice)
      }
  }
}

pub fn move_admission(
  state: guild_state.State,
  user: UserId,
  target: ChannelId,
  capable: List(Bool),
) -> Result(Nil, GatewayError) {
  use <- bool.guard(
    !engine_admits(state, user, target, capable),
    Error(error.VoiceMoveEngineRefused),
  )
  case guild_state.join_decision(state, False, target) {
    p2p.Reject(reason) -> Error(reason)
    _ -> Ok(Nil)
  }
}

fn engine_admits(
  state: guild_state.State,
  user: UserId,
  target: ChannelId,
  capable: List(Bool),
) -> Bool {
  case
    engine.facts(False, guild_state.room_entries(state, target), user, None)
  {
    Error(_) -> False
    Ok(facts) ->
      list.all(capable, fn(found) {
        engine.join_decision(found, facts.room_engine) == Ok(Nil)
      })
  }
}

fn execute_move(
  step: Step,
  ctx: Ctx,
  user: UserId,
  target: ChannelId,
  selected: List(#(VoiceKey, Entry)),
) -> Step {
  let located = step.state
  let step =
    step
    |> connection.cancel_moves(
      ctx,
      user,
      lifecycle.connections_of(selected),
      None,
    )
    |> release_pending_of(ctx, user, selected, None)
    |> lifecycle.mark_transition(user, target)
    |> lifecycle.remove_states(selected)
  let step =
    grant_target(step, ctx, user, target)
    |> lifecycle.cleanup_access(ctx, user)
  let leaving =
    list.map(selected, fn(pair) {
      case guild_state.v2_rules(pair.1) {
        True -> #(pair.0, entry.without_stream_state(pair.1))
        False -> pair
      }
    })
  let step =
    list.fold(leaving, step, fn(acc, pair) {
      let #(_, value) = pair
      let moved = entry.set_channel(value, Some(target))
      guild_state.broadcast_move(acc, moved, entry.channel(value))
    })
  list.fold(leaving, step, fn(acc, pair) {
    let #(key, value) = pair
    let conn = voice_key.connection(key)
    let perms =
      guild_state.join_permissions(
        ctx,
        acc.state,
        user,
        target,
        entry.fluxer_voice_capable(value),
      )
    region.reissue(
      acc,
      ctx,
      ReissueJob(
        user:,
        channel: target,
        session_id: entry.session_id(value),
        base: moved_base(acc, ctx, user, value),
        geo: guild_state.geo_of(located, conn),
        nonce: token.nonce(),
        moved: True,
        suppress: Some(!perms.can_speak),
        restore: case guild_state.v2_rules(value) {
          True ->
            Some(Restore(
              channel: voice_key.channel(key),
              had_access: virtual_access.has_voice_access(
                located.access,
                user,
                voice_key.channel(key),
              ),
              nonce: guild_state.nonce_of(located, value),
            ))
          False -> None
        },
        sources: [
          Source(
            channel: voice_key.channel(key),
            connection_id: conn,
            nonce: guild_state.nonce_of(located, value),
          ),
        ],
      ),
    )
  })
  |> lifecycle.forget_keys_for(selected)
}

fn grant_target(step: Step, ctx: Ctx, user: UserId, target: ChannelId) -> Step {
  case
    option.is_some(ctx.member(user))
    && !guild_state.can_view_and_connect(ctx, user, target)
  {
    True -> lifecycle.grant_access(step, ctx, user, target)
    False -> step
  }
}

fn moved_base(step: Step, ctx: Ctx, user: UserId, value: Entry) -> Entry {
  case ctx.member(user) {
    Some(current) -> {
      let #(mute, deaf) = guild_state.member_mute_deaf(step.state, current)
      value
      |> entry.set_flag(voice_state.Mute, mute)
      |> entry.set_flag(voice_state.Deaf, deaf)
      |> entry.set_member(Some(guild_state.member_raw(step.state, current)))
    }
    None -> value
  }
}
