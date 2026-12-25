// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/cluster/wire
import fluxer_gateway/core/error.{type RpcError}
import fluxer_gateway/core/guild as core_guild
import fluxer_gateway/core/id.{type ChannelId, type GuildId, type UserId}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/telemetry/metrics
import fluxer_gateway/voice/api_work
import fluxer_gateway/voice/engine
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/guild_state.{
  type Ctx, type Fence, type Pending, type Replace, type Replaces, type Step,
  Fence, ReissueJob, Replace, Replaces, State,
}
import fluxer_gateway/voice/join_guard
import fluxer_gateway/voice/large_guild
import fluxer_gateway/voice/lifecycle
import fluxer_gateway/voice/stream/model as stream
import fluxer_gateway/voice/token
import gleam/bool
import gleam/dict
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

const fence_ttl_ms = 600_000

pub const feature = "replace_server"

pub const moved_feature = "server_moved"

pub const rejoin_epoch = 0

pub type Outcome {
  Replaced(grant: engine.FluxerVoiceGrant)
  ReplaceFailed
}

pub type Refusal {
  StaleEpoch
  NotConnected
  NotFluxerVoice
  NoSession
  Busy
}

pub fn features() -> Json {
  let peers = wire.bridged_now()
  let ready = fn(epoch) {
    list.all(peers, fn(peer) { peer.profile.wire_epoch >= epoch })
  }
  let advertised =
    [#(feature, wire.replace_epoch), #(moved_feature, wire.server_moved_epoch)]
    |> list.filter(fn(pair) { ready(pair.1) })
    |> list.map(fn(pair) { pair.0 })
  json.object([#("features", json.array(advertised, json.string))])
}

pub fn accepted() -> Json {
  json.object([#("accepted", json.bool(True))])
}

pub fn refused(reason: Refusal) -> Json {
  json.object([
    #("accepted", json.bool(False)),
    #("reason", json.string(refusal_name(reason))),
  ])
}

fn refusal_name(reason: Refusal) -> String {
  case reason {
    StaleEpoch -> "stale_epoch"
    NotConnected -> "not_connected"
    NotFluxerVoice -> "not_fluxer_voice"
    NoSession -> "no_session"
    Busy -> "busy"
  }
}

pub fn admits_epoch(fence: Option(Fence), epoch: Int, now: Int) -> Bool {
  case fence {
    Some(found) -> epoch >= found.epoch || now - found.raised_at >= fence_ttl_ms
    None -> True
  }
}

pub fn raise(fence: Option(Fence), epoch: Int, now: Int) -> Fence {
  case fence {
    Some(found) if found.epoch == epoch -> found
    _ -> Fence(epoch:, server_id: None, raised_at: now)
  }
}

pub fn land(fence: Fence, server_id: Option(String)) -> Fence {
  case server_id {
    Some(_) -> Fence(..fence, server_id:)
    None -> fence
  }
}

pub fn stale_grant(
  fence: Option(Fence),
  server_id: Option(String),
  started_at: Int,
) -> Bool {
  case fence {
    Some(Fence(server_id: Some(newest), raised_at:, ..)) ->
      started_at < raised_at && server_id != Some(newest)
    _ -> False
  }
}

pub fn start(
  step: Step,
  ctx: Ctx,
  user: UserId,
  channel: ChannelId,
  conn: ConnectionId,
  move_id: Option(String),
  epoch: Int,
  reissue: fn(Step, Ctx, guild_state.Job) -> Step,
  cancel: fn(Step, Ctx, fn(guild_state.Job) -> Bool) -> Step,
) -> #(Step, Result(Json, RpcError)) {
  let replaces = step.state.replaces
  let fence = dict.get(replaces.fences, channel) |> option.from_result
  let current =
    guild_state.connected(step.state, conn)
    |> result.replace_error(NotConnected)
    |> result.try(eligible(_, user, channel))
  case admits_epoch(fence, epoch, ctx.now_ms), current {
    False, _ -> #(step, Ok(refused(StaleEpoch)))
    True, Error(reason) -> #(step, Ok(refused(reason)))
    True, Ok(found) ->
      case active_for(replaces, conn) {
        Some(#(_, running))
          if running.epoch == epoch && running.move_id == move_id
        -> #(step, Ok(accepted()))
        running ->
          supersede(
            step,
            ctx,
            found,
            user,
            channel,
            running,
            move_id,
            epoch,
            fence,
            reissue,
            cancel,
          )
      }
  }
}

fn eligible(
  found: Entry,
  user: UserId,
  channel: ChannelId,
) -> Result(Entry, Refusal) {
  use found <- result.try(moved_entry(found, user, channel))
  entry.session_id(found)
  |> option.to_result(NoSession)
  |> result.replace(found)
}

fn supersede(
  step: Step,
  ctx: Ctx,
  found: Entry,
  user: UserId,
  channel: ChannelId,
  running: Option(#(String, Replace)),
  move_id: Option(String),
  epoch: Int,
  fence: Option(Fence),
  reissue: fn(Step, Ctx, guild_state.Job) -> Step,
  cancel: fn(Step, Ctx, fn(guild_state.Job) -> Bool) -> Step,
) -> #(Step, Result(Json, RpcError)) {
  let step = case running {
    Some(#(nonce, _)) ->
      cancel(step, ctx, fn(job) { guild_state.job_nonce(job) == nonce })
    None -> step
  }
  case
    option.is_none(running)
    && guild_state.transition_in_use(step.state, user, channel)
  {
    True -> #(step, Ok(refused(Busy)))
    False -> begin(step, ctx, found, channel, move_id, epoch, fence, reissue)
  }
}

fn begin(
  step: Step,
  ctx: Ctx,
  found: Entry,
  channel: ChannelId,
  move_id: Option(String),
  epoch: Int,
  fence: Option(Fence),
  reissue: fn(Step, Ctx, guild_state.Job) -> Step,
) -> #(Step, Result(Json, RpcError)) {
  case retoken(step, ctx, found, channel, move_id, epoch, reissue) {
    Error(step) -> #(step, Ok(refused(Busy)))
    Ok(step) -> {
      let raised = raise(fence, epoch, ctx.now_ms)
      let step =
        announce_lost(step, ctx, found, channel)
        |> guild_state.map_state(fn(state) {
          let replaces = state.replaces
          State(
            ..state,
            replaces: Replaces(
              ..replaces,
              fences: replaces.fences
                |> dict.filter(fn(_channel, kept) {
                  ctx.now_ms - kept.raised_at < fence_ttl_ms
                })
                |> dict.insert(channel, raised),
            ),
          )
        })
      #(step, Ok(accepted()))
    }
  }
}

fn retoken(
  step: Step,
  ctx: Ctx,
  found: Entry,
  channel: ChannelId,
  move_id: Option(String),
  epoch: Int,
  reissue: fn(Step, Ctx, guild_state.Job) -> Step,
) -> Result(Step, Step) {
  let conn = entry.connection_id(found)
  let nonce = token.nonce()
  let step =
    reissue(
      step,
      ctx,
      ReissueJob(
        user: entry.user(found),
        channel:,
        session_id: entry.session_id(found),
        base: found,
        geo: guild_state.geo_of(step.state, conn),
        nonce:,
        moved: False,
        suppress: None,
        restore: None,
        sources: [],
      ),
    )
  case dict.has_key(step.state.fetches, nonce) {
    False -> Error(step)
    True ->
      Ok(
        guild_state.map_state(step, fn(state) {
          let replaces = state.replaces
          State(
            ..state,
            replaces: Replaces(
              ..replaces,
              active: dict.insert(
                replaces.active,
                nonce,
                Replace(
                  connection_id: conn,
                  channel:,
                  user: entry.user(found),
                  move_id:,
                  epoch:,
                ),
              ),
            ),
          )
        }),
      )
  }
}

pub fn rejoin_of(step: Step, update: guild_state.Update) -> Option(Entry) {
  case update.channel, update.connection_id, update.fluxer_voice {
    guild_state.Join(channel), Some(conn), True ->
      case guild_state.connected(step.state, conn) {
        Ok(found) ->
          case
            rejoins(
              found,
              update.session.user,
              channel,
              guild_state.session_text(update.session),
            )
          {
            True -> Some(found)
            False -> None
          }
        Error(Nil) -> None
      }
    _, _, _ -> None
  }
}

pub fn rejoins(
  found: Entry,
  user: UserId,
  channel: ChannelId,
  session: String,
) -> Bool {
  entry.user(found) == user
  && entry.in_channel(found, channel)
  && entry.session_id(found) == Some(session)
  && entry.is_fluxer_voice(found)
}

pub fn cancel_rejoins(
  step: Step,
  ctx: Ctx,
  update: guild_state.Update,
  cancel: fn(Step, Ctx, fn(guild_state.Job) -> Bool) -> Step,
) -> Step {
  case update.channel, update.connection_id {
    guild_state.Join(_), None -> {
      let session = Some(guild_state.session_text(update.session))
      let nonces =
        step.state.replaces.active
        |> dict.filter(fn(_nonce, running) {
          running.epoch == rejoin_epoch
          && running.user == update.session.user
          && case guild_state.connected(step.state, running.connection_id) {
            Ok(found) -> entry.session_id(found) == session
            Error(Nil) -> False
          }
        })
        |> dict.keys
      case nonces {
        [] -> step
        _ ->
          cancel(step, ctx, fn(job) {
            list.contains(nonces, guild_state.job_nonce(job))
          })
      }
    }
    _, _ -> step
  }
}

pub fn rejoin(
  step: Step,
  ctx: Ctx,
  lost: Entry,
  reissue: fn(Step, Ctx, guild_state.Job) -> Step,
) -> Step {
  let conn = entry.connection_id(lost)
  case
    guild_state.connected(step.state, conn),
    entry.channel(lost),
    active_for(step.state.replaces, conn)
  {
    Ok(found), Some(channel), None ->
      case guild_state.pending_of(step.state, conn) {
        Error(Nil) -> retoken_rejoin(step, ctx, found, channel, reissue)
        Ok(pending) if pending.channel == channel && !pending.moved ->
          regrant(step, ctx, found, pending, channel, reissue)
        Ok(_) -> step
      }
    _, _, _ -> step
  }
}

fn regrant(
  step: Step,
  ctx: Ctx,
  found: Entry,
  pending: Pending,
  channel: ChannelId,
  reissue: fn(Step, Ctx, guild_state.Job) -> Step,
) -> Step {
  use <- bool.guard(
    guild_state.transition_in_use_besides(
      step.state,
      entry.user(found),
      channel,
      entry.connection_id(found),
    ),
    step,
  )
  use <- bool.lazy_guard(!admits_regrant(ctx, found, pending, channel), fn() {
    metrics.counter("gateway_voice_rejoin_limited_total", [], 1)
    step
  })
  step
  |> release_unconfirmed_grant(ctx, found)
  |> retoken_rejoin(ctx, found, channel, reissue)
}

fn admits_regrant(
  ctx: Ctx,
  found: Entry,
  pending: Pending,
  channel: ChannelId,
) -> Bool {
  use <- bool.guard(off_down_node(pending.entry, ctx.server_down), True)
  use <- bool.guard(
    !large_guild.applies(core_guild.member_count(ctx.facts)),
    True,
  )
  join_guard.admit(entry.user(found), channel, ctx.now_ms) == join_guard.Admit
}

fn release_unconfirmed_grant(step: Step, ctx: Ctx, found: Entry) -> Step {
  lifecycle.release_pending_connection(
    step,
    ctx,
    entry.connection_id(found),
    entry.user(found),
    None,
  )
}

fn retoken_rejoin(
  step: Step,
  ctx: Ctx,
  found: Entry,
  channel: ChannelId,
  reissue: fn(Step, Ctx, guild_state.Job) -> Step,
) -> Step {
  use <- bool.guard(
    guild_state.transition_in_use(step.state, entry.user(found), channel),
    step,
  )
  case retoken(step, ctx, found, channel, None, rejoin_epoch, reissue) {
    Ok(step) -> streams_lost(step, found, channel)
    Error(step) -> step
  }
}

pub fn server_moved(
  step: Step,
  ctx: Ctx,
  user: UserId,
  channel: ChannelId,
  conn: ConnectionId,
  routing: #(String, String),
  epoch: Int,
) -> #(Step, Result(Json, RpcError)) {
  let fence = fence_of(step.state.replaces, channel)
  let current = case guild_state.connected(step.state, conn) {
    Ok(found) -> moved_entry(found, user, channel)
    Error(Nil) -> Error(NotConnected)
  }
  case admits_epoch(fence, epoch, ctx.now_ms), current {
    False, _ -> #(step, Ok(refused(StaleEpoch)))
    True, Error(reason) -> #(step, Ok(refused(reason)))
    True, Ok(found) -> {
      let moved = entry.set_routing(found, Some(routing.0), Some(routing.1))
      let step =
        guild_state.map_state(step, fn(state) {
          let replaces = state.replaces
          State(
            ..guild_state.put_entry(state, moved),
            replaces: Replaces(
              ..replaces,
              fences: dict.insert(
                replaces.fences,
                channel,
                land(raise(fence, epoch, ctx.now_ms), Some(routing.1)),
              ),
            ),
          )
        })
      #(step, Ok(accepted()))
    }
  }
}

pub fn moved_entry(
  found: Entry,
  user: UserId,
  channel: ChannelId,
) -> Result(Entry, Refusal) {
  case
    entry.user(found) == user && entry.in_channel(found, channel),
    entry.is_fluxer_voice(found)
  {
    False, _ -> Error(NotConnected)
    True, True -> Ok(found)
    True, False -> Error(NotFluxerVoice)
  }
}

fn announce_lost(
  step: Step,
  ctx: Ctx,
  found: Entry,
  channel: ChannelId,
) -> Step {
  case entry.session_id(found), off_down_node(found, ctx.server_down) {
    Some(session), True ->
      guild_state.emit(
        step,
        guild_state.ToSession(
          session,
          "VOICE_SERVER_UPDATE",
          engine.lost_server_update(
            channel,
            Some(step.state.guild),
            entry.connection_id(found),
          ),
        ),
      )
      |> streams_lost(found, channel)
    _, _ -> step
  }
}

pub fn off_down_node(found: Entry, down: fn(String) -> Bool) -> Bool {
  case entry.server_id(found) {
    Some(server) -> down(server)
    None -> False
  }
}

fn streams_lost(step: Step, found: Entry, channel: ChannelId) -> Step {
  guild_state.channel_entries(step.state, channel)
  |> stream.lost(found)
  |> list.fold(step, fn(step, notice) {
    guild_state.emit(step, guild_state.stream_notice(notice))
  })
}

fn active_for(
  replaces: Replaces,
  conn: ConnectionId,
) -> Option(#(String, Replace)) {
  replaces.active
  |> dict.to_list
  |> list.find(fn(pair) { { pair.1 }.connection_id == conn })
  |> option.from_result
}

pub fn of(step: Step, nonce: String) -> Option(Replace) {
  dict.get(step.state.replaces.active, nonce) |> option.from_result
}

pub fn finish(step: Step, nonce: String, outcome: Outcome) -> Step {
  case of(step, nonce) {
    None -> step
    Some(found) -> {
      report(Some(step.state.guild), found, outcome)
      guild_state.map_state(step, fn(state) {
        let replaces = state.replaces
        let fences = case outcome {
          Replaced(grant) ->
            case dict.get(replaces.fences, found.channel) {
              Ok(fence) if fence.epoch == found.epoch ->
                dict.insert(
                  replaces.fences,
                  found.channel,
                  land(fence, grant.server_id),
                )
              _ -> replaces.fences
            }
          ReplaceFailed -> replaces.fences
        }
        State(
          ..state,
          replaces: Replaces(
            fences:,
            active: dict.delete(replaces.active, nonce),
          ),
        )
      })
    }
  }
}

pub fn report(guild: Option(GuildId), found: Replace, outcome: Outcome) -> Nil {
  case found.epoch == rejoin_epoch {
    True -> Nil
    False -> {
      let fields = result_fields(guild, found, outcome)
      api_work.spawn(fn() { token.api_send("voice_replace_result", fields) })
    }
  }
}

pub fn result_fields(
  guild: Option(GuildId),
  found: Replace,
  outcome: Outcome,
) -> List(#(String, Json)) {
  list.flatten([
    case guild {
      Some(guild) -> [#("guild_id", id.guild_json(guild))]
      None -> []
    },
    [
      #("channel_id", id.channel_json(found.channel)),
      #("user_id", id.user_json(found.user)),
      #("connection_id", voice_key.connection_json(found.connection_id)),
      #("replace_epoch", json.int(found.epoch)),
    ],
    case found.move_id {
      Some(move_id) -> [#("move_id", json.string(move_id))]
      None -> []
    },
    case outcome {
      Replaced(grant) ->
        list.flatten([
          [
            #("outcome", json.string("replaced")),
            #("region_id", json.string(grant.region_id)),
          ],
          case grant.server_id {
            Some(server_id) -> [#("server_id", json.string(server_id))]
            None -> []
          },
        ])
      ReplaceFailed -> [#("outcome", json.string("replace_failed"))]
    },
  ])
}

pub fn fence_of(replaces: Replaces, channel: ChannelId) -> Option(Fence) {
  dict.get(replaces.fences, channel) |> option.from_result
}
