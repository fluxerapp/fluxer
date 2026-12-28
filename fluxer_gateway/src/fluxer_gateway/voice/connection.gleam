// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import fluxer_gateway/config/rollout
import fluxer_gateway/core/channel.{type Channel}
import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/guild as core_guild
import fluxer_gateway/core/id.{type ChannelId, type GuildId, type UserId}
import fluxer_gateway/core/member.{type Member}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/session.{type SessionRef}
import fluxer_gateway/core/voice_key.{type ConnectionId, type VoiceKey}
import fluxer_gateway/core/voice_state
import fluxer_gateway/telemetry/metrics
import fluxer_gateway/voice/client_update
import fluxer_gateway/voice/e2ee
import fluxer_gateway/voice/engine
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/geo.{type Geo}
import fluxer_gateway/voice/guild_state.{
  type Ctx, type Job, type Pending, type State, type Step, type Update, JoinJob,
  MoveJob, Pending, State,
}
import fluxer_gateway/voice/join_guard
import fluxer_gateway/voice/large_guild
import fluxer_gateway/voice/lifecycle
import fluxer_gateway/voice/metrics as voice_metrics
import fluxer_gateway/voice/p2p
import fluxer_gateway/voice/permission_sync
import fluxer_gateway/voice/permissions
import fluxer_gateway/voice/region
import fluxer_gateway/voice/replace
import fluxer_gateway/voice/store
import fluxer_gateway/voice/stream_key
import fluxer_gateway/voice/token.{type Outcome, type Token}
import gleam/bool
import gleam/dict
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result

fn pending_ttl_ms() -> Int {
  durations.voice().connection_pending_ttl_ms
}

type Admitted {
  AdmitP2p(connection_id: ConnectionId, ice_servers: List(RawJson))
  AdmitSfu(Token)
  AdmitFluxerVoice(engine.FluxerVoiceGrant)
}

type Issued {
  LiveKitIssued(token: Token, e2ee: Bool)
  FluxerVoiceIssued(grant: engine.FluxerVoiceGrant)
}

pub fn update(step: Step, ctx: Ctx, update: Update) -> Step {
  let session = guild_state.session_text(update.session)
  let user = update.session.user
  case update.channel {
    guild_state.Leave ->
      disconnect(step, ctx, update.connection_id, Some(session), user)
    guild_state.Join(channel_id) ->
      case ctx.member(user), ctx.channel(channel_id) {
        None, _ ->
          guild_state.send_error(step, session, error.VoiceMemberNotFound)
        Some(_), None ->
          guild_state.send_error(step, session, error.VoiceChannelNotFound)
        Some(value), Some(found) ->
          case
            channel.is_voice_like(channel.kind(found)),
            update.connection_id
          {
            False, _ ->
              guild_state.send_error(step, session, error.VoiceChannelNotVoice)
            True, None -> join(step, ctx, update, value, channel_id, found)
            True, Some(conn) ->
              existing(step, ctx, update, value, channel_id, found, conn)
          }
      }
  }
}

fn disconnect(
  step: Step,
  ctx: Ctx,
  connection_id: Option(ConnectionId),
  session: Option(String),
  user: UserId,
) -> Step {
  case connection_id, session {
    None, None -> step
    None, Some(_) -> disconnect_user(step, ctx, user, session)
    Some(conn), _ ->
      case store.by_connection(step.state.states, conn) {
        Error(Nil) ->
          step
          |> cancel_reissues_of_connection(ctx, user, conn)
          |> lifecycle.clear_pending_connection(ctx, conn, user)
        Ok(#(key, old)) ->
          case voice_key.user(key) == user {
            False -> reject(step, session, error.VoiceUserMismatch)
            True ->
              step
              |> cancel_reissues_of_connection(ctx, user, conn)
              |> lifecycle.remove_one(ctx, key, old)
              |> forget_recent_in(old, user, voice_key.channel(key))
          }
      }
  }
}

fn forget_recent_in(
  step: Step,
  old: Entry,
  user: UserId,
  channel: ChannelId,
) -> Step {
  case entry.is_fluxer_voice(old) {
    True -> lifecycle.forget_recent_in(step, user, channel)
    False -> step
  }
}

fn cancel_reissues_of_connection(
  step: Step,
  ctx: Ctx,
  user: UserId,
  conn: ConnectionId,
) -> Step {
  region.cancel_reissues(step, ctx, fn(job) {
    case job {
      guild_state.ReissueJob(user: owner, base:, ..) ->
        owner == user && entry.connection_id(base) == conn
      _ -> False
    }
  })
}

fn reject(step: Step, session: Option(String), reason: GatewayError) -> Step {
  case session {
    Some(session) -> guild_state.send_error(step, session, reason)
    None -> step
  }
}

pub fn disconnect_user(
  step: Step,
  ctx: Ctx,
  user: UserId,
  session: Option(String),
) -> Step {
  disconnect_user_sparing(step, ctx, user, session, [])
}

pub fn session_closed(step: Step, ctx: Ctx, session: SessionRef) -> Step {
  let user = session.user
  let text = guild_state.session_text(session)
  let kept =
    guild_state.user_entries(step.state, user)
    |> list.filter_map(fn(pair) {
      case
        entry.session_id(pair.1) == Some(text) && entry.is_fluxer_voice(pair.1)
      {
        True -> Ok(entry.connection_id(pair.1))
        False -> Error(Nil)
      }
    })
  step
  |> guild_state.map_state(guild_state.orphan(
    _,
    kept,
    ctx.now_ms + orphan_grace_ms(),
  ))
  |> disconnect_user_sparing(ctx, user, Some(text), kept)
}

@external(erlang, "erlang", "phash2")
fn phash2(term: String, range: Int) -> Int

pub fn orphan_grace_ms() -> Int {
  durations.voice().orphan_grace_ms
}

pub const presence_batch_max = 64

pub fn expire_orphans(step: Step, ctx: Ctx) -> Step {
  let #(step, live) =
    guild_state.expired_orphans(step.state, ctx.now_ms)
    |> list.fold(#(step, []), fn(acc, conn) {
      let #(step, live) = acc
      case store.by_connection(step.state.states, conn) {
        Error(Nil) -> #(
          guild_state.map_state(step, guild_state.adopt_orphan(_, conn)),
          live,
        )
        Ok(#(key, old)) ->
          case session_alive(ctx, old) {
            True -> #(step, [old, ..live])
            False -> #(
              step
                |> guild_state.map_state(guild_state.adopt_orphan(_, conn))
                |> release_expired(ctx, key, old),
              live,
            )
          }
      }
    })
  let asked = list.take(live, presence_batch_max)
  guild_state.spawn_presence_check(ctx, step.state.guild, asked)
  list.fold(asked, step, fn(step, value) {
    let conn = entry.connection_id(value)
    guild_state.map_state(step, guild_state.orphan(
      _,
      [conn],
      ctx.now_ms + orphan_grace_ms() + presence_spread_ms(conn),
    ))
  })
}

fn presence_spread_ms(conn: ConnectionId) -> Int {
  phash2(voice_key.connection_text(conn), int.max(1, orphan_grace_ms() / 5))
}

pub fn node_presence(
  step: Step,
  ctx: Ctx,
  conn: ConnectionId,
  held: Result(Bool, Nil),
) -> Step {
  case
    dict.has_key(step.state.orphans, conn),
    store.by_connection(step.state.states, conn)
  {
    False, _ -> step
    True, Error(Nil) ->
      guild_state.map_state(step, guild_state.adopt_orphan(_, conn))
    True, Ok(#(key, old)) ->
      case held, session_alive(ctx, old) {
        Ok(False), _ ->
          step
          |> guild_state.map_state(guild_state.adopt_orphan(_, conn))
          |> release_expired(ctx, key, old)
        Ok(True), True ->
          guild_state.map_state(step, guild_state.adopt_orphan(_, conn))
        Ok(True), False | Error(Nil), _ -> step
      }
  }
}

fn release_expired(step: Step, ctx: Ctx, key: VoiceKey, old: Entry) -> Step {
  guild_state.spawn_force_disconnect_expired(
    Some(step.state.guild),
    old,
    guild_state.nonce_of(step.state, old),
  )
  step
  |> cancel_reissues_of_connection(
    ctx,
    entry.user(old),
    entry.connection_id(old),
  )
  |> lifecycle.release_one(ctx, key, old)
}

fn session_alive(ctx: Ctx, value: Entry) -> Bool {
  case entry.session_id(value) {
    Some(owner) -> list.contains(ctx.sessions_of(entry.user(value)), owner)
    None -> False
  }
}

fn disconnect_user_sparing(
  step: Step,
  ctx: Ctx,
  user: UserId,
  session: Option(String),
  spared: List(ConnectionId),
) -> Step {
  let step =
    step
    |> cancel_joins(ctx, user, session)
    |> lifecycle.forget_recent_of_user(user, session)
    |> region.cancel_reissues(ctx, fn(job) {
      case job {
        guild_state.ReissueJob(user: owner, session_id:, base:, ..) ->
          owner == user
          && lifecycle.session_matches(session_id, session)
          && !list.contains(spared, entry.connection_id(base))
        _ -> False
      }
    })
  let matching =
    guild_state.user_entries(step.state, user)
    |> list.filter(fn(pair) {
      lifecycle.session_matches(entry.session_id(pair.1), session)
      && !list.contains(spared, entry.connection_id(pair.1))
    })
  case matching {
    [] -> lifecycle.clear_pending_sparing(step, ctx, user, session, spared)
    _ -> {
      list.each(matching, fn(pair) {
        guild_state.spawn_force_disconnect_bound(
          step.state.guild,
          pair.1,
          guild_state.nonce_of(step.state, pair.1),
        )
      })
      step
      |> lifecycle.remove_states(matching)
      |> lifecycle.forget_keys_for(matching)
      |> lifecycle.clear_recent(lifecycle.connections_of(matching))
      |> guild_state.broadcast_disconnects(matching)
      |> lifecycle.clear_pending_sparing(ctx, user, session, spared)
      |> lifecycle.cleanup_if_gone(ctx, user)
    }
  }
}

fn cancel_joins(
  step: Step,
  ctx: Ctx,
  user: UserId,
  session: Option(String),
) -> Step {
  let #(kept, dropped) =
    dict.to_list(step.state.fetches)
    |> list.partition(fn(pair) {
      case { pair.1 }.job {
        JoinJob(update:, ..) ->
          update.session.user != user
          || !lifecycle.session_matches(
            Some(guild_state.session_text(update.session)),
            session,
          )
        _ -> True
      }
    })
  case is_large(ctx) {
    True ->
      list.each(dropped, fn(pair) {
        case { pair.1 }.job {
          JoinJob(update:, channel:, ..) ->
            join_guard.park(
              guild_state.session_text(update.session),
              channel,
              pair.0,
              pair.1,
              ctx.now_ms,
            )
          _ -> Nil
        }
      })
    False -> Nil
  }
  guild_state.map_state(step, fn(state) {
    State(..state, fetches: dict.from_list(kept))
  })
}

fn is_large(ctx: Ctx) -> Bool {
  large_guild.applies(core_guild.member_count(ctx.facts))
}

fn resolve_keys(
  step: Step,
  update: Update,
  channel: ChannelId,
  existing: List(String),
) -> Result(List(String), GatewayError) {
  case update.viewer_keys {
    client_update.KeepKeys -> Ok(existing)
    client_update.ClearKeys -> Ok([])
    client_update.BadKeys -> Error(error.VoiceInvalidState)
    client_update.Keys(keys) ->
      stream_key.validate(
        keys,
        Some(step.state.guild),
        channel,
        step.state.states,
      )
  }
}

fn e2ee_required(ctx: Ctx, channel: ChannelId) -> Bool {
  e2ee.enabled_for_guild(ctx.facts) && !guild_state.is_stage(ctx, channel)
}

fn engine_admission(
  step: Step,
  capable: Bool,
  channel: ChannelId,
  user: UserId,
  exclude: Option(ConnectionId),
) -> Result(engine.Facts, GatewayError) {
  let refused = error.VoiceEngineUnsupported
  use facts <- result.try(
    engine.facts(
      capable,
      guild_state.room_entries(step.state, channel),
      user,
      exclude,
    )
    |> result.replace_error(refused),
  )
  engine.join_decision(capable, facts.room_engine)
  |> result.replace_error(refused)
  |> result.replace(facts)
}

fn livekit_e2ee_check(
  step: Step,
  ctx: Ctx,
  update: Update,
  channel: ChannelId,
) -> Result(Nil, GatewayError) {
  e2ee.check_join(
    guild_state.entries(step.state),
    channel,
    required: e2ee_required(ctx, channel),
    capable: update.e2ee_capable,
    bot: update.bot,
  )
}

fn room_e2ee_check(
  step: Step,
  ctx: Ctx,
  update: Update,
  channel: ChannelId,
  facts: engine.Facts,
) -> Result(Nil, GatewayError) {
  case facts.room_engine {
    engine.FluxerVoiceRoom -> Ok(Nil)
    engine.Empty | engine.Other | engine.Mixed ->
      livekit_e2ee_check(step, ctx, update, channel)
  }
}

fn join(
  step: Step,
  ctx: Ctx,
  update: Update,
  value: Member,
  channel_id: ChannelId,
  channel: Channel,
) -> Step {
  let step = replace_stale(step, ctx, update, channel_id, channel)
  case join_checks(step, ctx, update, channel_id, channel) {
    Error(reason) ->
      guild_state.send_error(
        step,
        guild_state.session_text(update.session),
        reason,
      )
    Ok(#(keys, facts)) ->
      case is_large(ctx) {
        False -> start_join(step, ctx, update, value, channel_id, keys, facts)
        True -> {
          let perms =
            guild_state.join_permissions(
              ctx,
              step.state,
              update.session.user,
              channel_id,
              update.fluxer_voice,
            )
          case resume_join(step, ctx, update, channel_id, perms, facts) {
            Ok(step) -> step
            Error(Nil) ->
              limited_join(step, ctx, update, value, channel_id, keys, facts)
          }
        }
      }
  }
}

fn limited_join(
  step: Step,
  ctx: Ctx,
  update: Update,
  value: Member,
  channel_id: ChannelId,
  keys: List(String),
  facts: engine.Facts,
) -> Step {
  case join_guard.admit(update.session.user, channel_id, ctx.now_ms) {
    join_guard.Admit ->
      start_join(step, ctx, update, value, channel_id, keys, facts)
    join_guard.Drop -> {
      metrics.counter("gateway_voice_join_limited_total", [], 1)
      step
    }
  }
}

fn resume_join(
  step: Step,
  ctx: Ctx,
  update: Update,
  channel: ChannelId,
  perms: token.Permissions,
  facts: engine.Facts,
) -> Result(Step, Nil) {
  let session = guild_state.session_text(update.session)
  let e2ee_on = update.e2ee_capable && e2ee.enabled_for_guild(ctx.facts)
  let same = fn(flags, granted, e2ee, capable) {
    flags == update.flags
    && granted == perms
    && e2ee == e2ee_on
    && capable == update.fluxer_voice
  }
  case joining(step, session, channel, same) {
    True -> {
      resumed("in_flight")
      Ok(step)
    }
    False -> {
      let parked =
        join_guard.take_parked(session, channel, ctx.now_ms)
        |> result.try(fn(parked) {
          case revivable(ctx, parked, same) {
            True -> Ok(parked)
            False -> {
              release_parked(step, parked)
              Error(Nil)
            }
          }
        })
      case parked {
        Ok(parked) -> {
          resumed("parked")
          Ok(revive_fetch(step, ctx, parked))
        }
        Error(Nil) ->
          join_guard.offer_for(session, channel, ctx.now_ms)
          |> result.try(fn(offer) {
            let capable =
              entry.has(offer.pending.entry, voice_state.FluxerVoiceCapable)
            case
              same(offer.flags, offer.perms, offer.e2ee, capable)
              && offer_fits(step, facts, offer)
            {
              True -> revive_offer(step, ctx, session, offer)
              False -> Error(Nil)
            }
          })
      }
    }
  }
}

fn resumed(kind: String) -> Nil {
  metrics.counter("gateway_voice_join_resumed_total", [#("kind", kind)], 1)
}

fn joining(
  step: Step,
  session: String,
  channel: ChannelId,
  same: fn(entry.Flags, token.Permissions, Bool, Bool) -> Bool,
) -> Bool {
  dict.values(step.state.fetches)
  |> list.any(fn(fetch) {
    case fetch.job {
      JoinJob(update:, channel: target, perms:, e2ee:, ..) ->
        target == channel
        && guild_state.session_text(update.session) == session
        && same(update.flags, perms, e2ee, update.fluxer_voice)
      _ -> False
    }
  })
}

fn revivable(
  ctx: Ctx,
  parked: join_guard.Parked,
  same: fn(entry.Flags, token.Permissions, Bool, Bool) -> Bool,
) -> Bool {
  case parked.fetch.job {
    JoinJob(update:, perms:, e2ee:, ..) ->
      same(update.flags, perms, e2ee, update.fluxer_voice)
      && {
        option.is_some(parked.ready)
        || ctx.now_ms - parked.fetch.started_at
        < durations.voice().guild_handler_fetch_ttl_ms
      }
    _ -> False
  }
}

fn offer_fits(
  step: Step,
  facts: engine.Facts,
  offer: join_guard.Offer,
) -> Bool {
  case offer.granted, facts.room_engine {
    join_guard.LiveKitOffer(_), engine.Empty
    | join_guard.LiveKitOffer(_), engine.Other
    -> True
    join_guard.FluxerVoiceOffer(grant), engine.Empty
    | join_guard.FluxerVoiceOffer(grant), engine.FluxerVoiceRoom
    -> grant_held(step, offer, grant)
    _, _ -> False
  }
}

fn grant_held(
  step: Step,
  offer: join_guard.Offer,
  grant: engine.FluxerVoiceGrant,
) -> Bool {
  let held = case guild_state.pending_of(step.state, grant.connection_id) {
    Ok(pending) ->
      pending.nonce == offer.pending.nonce
      && pending.channel == offer.pending.channel
    Error(Nil) -> False
  }
  held
  && !replace.stale_grant(
    replace.fence_of(step.state.replaces, offer.pending.channel),
    grant.server_id,
    offer.pending.created_at,
  )
}

fn release_parked(step: Step, parked: join_guard.Parked) -> Nil {
  release_parked_in(step.state.guild, parked)
}

fn release_parked_in(guild: GuildId, parked: join_guard.Parked) -> Nil {
  case parked.ready {
    Some(Ok(token.GrantedFluxerVoice(grant))) -> {
      let #(user, channel) = guild_state.job_target(parked.fetch.job)
      guild_state.spawn_force_disconnect_participant(
        guild,
        channel,
        user,
        grant.connection_id,
        Some(guild_state.job_nonce(parked.fetch.job)),
      )
    }
    _ -> Nil
  }
}

pub fn sweep_parked(step: Step, ctx: Ctx) -> Step {
  join_guard.take_expired(ctx.now_ms)
  |> list.each(release_parked(step, _))
  step
}

pub fn release_all_parked(guild: GuildId) -> Nil {
  join_guard.take_all_parked()
  |> list.each(release_parked_in(guild, _))
}

fn revive_fetch(step: Step, ctx: Ctx, parked: join_guard.Parked) -> Step {
  let step =
    guild_state.map_state(step, fn(state) {
      State(
        ..state,
        fetches: dict.insert(state.fetches, parked.nonce, parked.fetch),
      )
    })
  case parked.ready {
    Some(result) -> token_ready(step, ctx, parked.fetch.job, result)
    None -> step
  }
}

fn revive_offer(
  step: Step,
  ctx: Ctx,
  session: String,
  offer: join_guard.Offer,
) -> Result(Step, Nil) {
  let channel = offer.pending.channel
  let conn = entry.connection_id(offer.pending.entry)
  use <- bool.guard(store.has_connection(step.state.states, conn), Error(Nil))
  let pending =
    Pending(..offer.pending, expires_at: ctx.now_ms + pending_ttl_ms())
  let stored = case store.has_connection(step.state.pending, conn) {
    True -> Ok(step)
    False ->
      lifecycle.store_pending(step, ctx, pending)
      |> result.map(guild_state.announce_join(_, ctx, pending))
  }
  use step <- result.map(stored)
  let #(step, payload) = case offer.granted {
    join_guard.LiveKitOffer(granted) -> {
      let #(step, key) = region.room_key(step, channel, offer.e2ee)
      #(step, region.server_update(step, channel, granted, key))
    }
    join_guard.FluxerVoiceOffer(grant) -> #(
      step,
      engine.server_update(grant, channel, Some(step.state.guild)),
    )
  }
  join_guard.remember_offer(join_guard.Offer(..offer, pending:, at: ctx.now_ms))
  resumed("offer")
  guild_state.emit(
    step,
    guild_state.ToSession(session, "VOICE_SERVER_UPDATE", payload),
  )
}

fn replace_stale(
  step: Step,
  ctx: Ctx,
  update: Update,
  channel_id: ChannelId,
  channel: Channel,
) -> Step {
  let user = update.session.user
  let own =
    guild_state.user_entries(step.state, user)
    |> list.filter(fn(pair) { voice_key.channel(pair.0) == channel_id })
  let #(dead, live) =
    list.partition(own, fn(pair) { on_down_server(ctx, pair.1) })
  let step =
    list.fold(dead, step, fn(acc, pair) {
      lifecycle.remove_one(acc, ctx, pair.0, pair.1)
    })
  let #(dead_pending, live_pending) =
    unconnected_pending(step, ctx, user, channel_id)
    |> list.partition(fn(pair) { on_down_server(ctx, { pair.1 }.entry) })
  let step =
    list.fold(dead_pending, step, fn(acc, pair) {
      release_pending(acc, ctx, user, pair.0)
    })
  let session = Some(guild_state.session_text(update.session))
  let over = fn(step: Step) {
    permissions.connections_over_limit(
      ctx,
      step.state,
      user,
      channel_id,
      channel,
    )
  }
  let superseded = list.append(dead, pending_entries(dead_pending))
  case over(step) <= 0 {
    True -> keep_standing(step, ctx, channel_id, superseded)
    False -> {
      let released =
        live_pending
        |> list.filter(fn(pair) {
          { pair.1 }.session_id == session
          && entry.is_fluxer_voice({ pair.1 }.entry)
        })
        |> list.take(over(step))
      let step =
        list.fold(released, step, fn(acc, pair) {
          release_pending(acc, ctx, user, pair.0)
        })
      let removed =
        live
        |> list.filter(fn(pair) {
          entry.session_id(pair.1) == session && entry.is_fluxer_voice(pair.1)
        })
        |> list.take(int.max(over(step), 0))
      let step =
        list.fold(removed, step, fn(acc, pair) {
          lifecycle.remove_one(acc, ctx, pair.0, pair.1)
        })
      keep_standing(
        step,
        ctx,
        channel_id,
        list.flatten([superseded, pending_entries(released), removed]),
      )
    }
  }
}

fn pending_entries(
  pairs: List(#(VoiceKey, Pending)),
) -> List(#(VoiceKey, Entry)) {
  list.map(pairs, fn(pair) { #(pair.0, { pair.1 }.entry) })
}

fn keep_standing(
  step: Step,
  ctx: Ctx,
  channel_id: ChannelId,
  superseded: List(#(VoiceKey, Entry)),
) -> Step {
  case guild_state.is_stage(ctx, channel_id) {
    True -> lifecycle.cache_recent(step, superseded, ctx.now_ms)
    False ->
      lifecycle.cache_recent(
        step,
        list.filter(superseded, fn(pair) { holds_stream(pair.1) }),
        ctx.now_ms,
      )
  }
}

fn holds_stream(value: Entry) -> Bool {
  entry.is_fluxer_voice(value)
  && { entry.streaming(value) || entry.viewer_stream_keys(value) != [] }
}

fn unconnected_pending(
  step: Step,
  ctx: Ctx,
  user: UserId,
  channel_id: ChannelId,
) -> List(#(VoiceKey, Pending)) {
  step.state.pending
  |> store.of_user(user)
  |> list.filter(fn(pair) {
    voice_key.channel(pair.0) == channel_id
    && !guild_state.pending_lapsed(pair.1, ctx.now_ms)
    && !store.has_connection(step.state.states, voice_key.connection(pair.0))
  })
}

fn release_pending(step: Step, ctx: Ctx, user: UserId, key: VoiceKey) -> Step {
  lifecycle.release_pending_connection(
    step,
    ctx,
    voice_key.connection(key),
    user,
    None,
  )
}

fn on_down_server(ctx: Ctx, value: Entry) -> Bool {
  case entry.server_id(value) {
    Some(server) -> ctx.server_down(server)
    None -> False
  }
}

fn join_checks(
  step: Step,
  ctx: Ctx,
  update: Update,
  channel_id: ChannelId,
  channel: Channel,
) -> Result(#(List(String), engine.Facts), GatewayError) {
  let user = update.session.user
  use Nil <- result.try(permissions.check(
    ctx,
    step.state,
    user,
    channel_id,
    channel,
    False,
  ))
  use facts <- result.try(engine_admission(
    step,
    update.fluxer_voice,
    channel_id,
    user,
    None,
  ))
  use Nil <- result.try(room_e2ee_check(step, ctx, update, channel_id, facts))
  use Nil <- result.try(camera_check(step, ctx, user, channel_id, update))
  use keys <- result.try(resolve_keys(step, update, channel_id, []))
  Ok(#(keys, facts))
}

fn camera_check(
  step: Step,
  ctx: Ctx,
  user: UserId,
  channel: ChannelId,
  update: Update,
) -> Result(Nil, GatewayError) {
  case guild_state.is_stage(ctx, channel) {
    True -> Ok(Nil)
    False ->
      permissions.check_camera(
        step.state,
        user,
        channel,
        update.flags.self_video,
      )
  }
}

fn start_join(
  step: Step,
  ctx: Ctx,
  update: Update,
  value: Member,
  channel_id: ChannelId,
  keys: List(String),
  facts: engine.Facts,
) -> Step {
  let user = update.session.user
  let session = guild_state.session_text(update.session)
  let step = lifecycle.clear_transition(step, user, channel_id)
  let decision =
    guild_state.join_decision_for(
      step.state,
      ctx,
      p2p.agreed(update.p2p, update.bot),
      channel_id,
      user,
      session,
      update.fluxer_voice,
    )
  case decision {
    p2p.Reject(reason) -> guild_state.send_error(step, session, reason)
    _ -> {
      let perms =
        guild_state.join_permissions(
          ctx,
          step.state,
          user,
          channel_id,
          update.fluxer_voice,
        )
      let nonce = token.nonce()
      let job =
        JoinJob(
          update:,
          channel: channel_id,
          member: value,
          keys:,
          perms:,
          nonce:,
          decision:,
          e2ee: update.e2ee_capable && e2ee.enabled_for_guild(ctx.facts),
        )
      request_token(
        step,
        ctx,
        job,
        update,
        channel_id,
        perms,
        nonce,
        decision,
        facts,
        None,
      )
    }
  }
}

fn request_token(
  step: Step,
  ctx: Ctx,
  job: Job,
  update: Update,
  channel: ChannelId,
  perms: token.Permissions,
  nonce: String,
  decision: p2p.Decision,
  facts: engine.Facts,
  connection_id: Option(ConnectionId),
) -> Step {
  let request =
    token.Request(
      ..token.request(
        guild: Some(step.state.guild),
        channel:,
        user: update.session.user,
        connection_id:,
      ),
      geo: update.geo,
      permissions: Some(perms),
      nonce: Some(nonce),
      decision:,
      country_code: update.country_code,
      facts: Some(facts),
      client_os: update.client_os,
    )
  guild_state.start_fetch(step, ctx, job, request)
}

pub fn token_ready(
  step: Step,
  ctx: Ctx,
  job: Job,
  result: Result(Outcome, GatewayError),
) -> Step {
  let nonce = guild_state.job_nonce(job)
  case dict.get(step.state.fetches, nonce) {
    Error(Nil) ->
      case join_guard.settle_parked(nonce, result) {
        True -> step
        False -> discard_grant(step, job, result)
      }
    Ok(fetch) -> {
      voice_metrics.token_result(
        metrics_job(job),
        is_granted(result),
        ctx.now_ms - fetch.started_at,
      )
      let step =
        guild_state.map_state(step, fn(state) {
          State(..state, fetches: dict.delete(state.fetches, nonce))
        })
      case stale_for_fence(step, job, result, fetch.started_at) {
        Some(grant) -> refetch(step, ctx, job, fetch, grant)
        None -> ready(step, ctx, job, result)
      }
    }
  }
}

fn stale_for_fence(
  step: Step,
  job: Job,
  result: Result(Outcome, GatewayError),
  started_at: Int,
) -> Option(engine.FluxerVoiceGrant) {
  case job, result {
    JoinJob(channel:, ..), Ok(token.GrantedFluxerVoice(grant))
    | MoveJob(channel:, ..), Ok(token.GrantedFluxerVoice(grant))
    ->
      case
        replace.stale_grant(
          replace.fence_of(step.state.replaces, channel),
          grant.server_id,
          started_at,
        )
      {
        True -> Some(grant)
        False -> None
      }
    _, _ -> None
  }
}

fn refetch(
  step: Step,
  ctx: Ctx,
  job: Job,
  fetch: guild_state.Fetch,
  grant: engine.FluxerVoiceGrant,
) -> Step {
  let #(user, channel) = guild_state.job_target(job)
  let step =
    release_grant(step, channel, user, grant, guild_state.job_nonce(job))
  let nonce = token.nonce()
  guild_state.start_fetch(
    step,
    ctx,
    guild_state.with_nonce(job, nonce),
    token.Request(..fetch.request, nonce: Some(nonce)),
  )
}

fn ready(
  step: Step,
  ctx: Ctx,
  job: Job,
  result: Result(Outcome, GatewayError),
) -> Step {
  case job {
    JoinJob(..) -> join_ready(step, ctx, job, result)
    MoveJob(..) -> move_ready(step, ctx, job, result)
    guild_state.ReissueJob(..) -> region.reissue_ready(step, ctx, job, result)
  }
}

fn is_granted(fetched: Result(Outcome, GatewayError)) -> Bool {
  case fetched {
    Ok(_) -> True
    Error(_) -> False
  }
}

fn metrics_job(job: Job) -> voice_metrics.Job {
  case job {
    JoinJob(..) -> voice_metrics.JoinJob
    MoveJob(..) -> voice_metrics.MoveJob
    guild_state.ReissueJob(..) -> voice_metrics.ReissueJob
  }
}

fn discard_grant(
  step: Step,
  job: Job,
  result: Result(Outcome, GatewayError),
) -> Step {
  case result {
    Ok(token.GrantedFluxerVoice(grant)) -> {
      let #(user, channel) = guild_state.job_target(job)
      release_grant(step, channel, user, grant, guild_state.job_nonce(job))
    }
    _ -> step
  }
}

fn release_grant(
  step: Step,
  channel: ChannelId,
  user: UserId,
  grant: engine.FluxerVoiceGrant,
  nonce: String,
) -> Step {
  guild_state.spawn_force_disconnect_participant(
    step.state.guild,
    channel,
    user,
    grant.connection_id,
    Some(nonce),
  )
  step
}

fn admission(
  decision: p2p.Decision,
  outcome: Outcome,
  room: Result(engine.RoomEngine, GatewayError),
  capable: Bool,
) -> Result(Admitted, GatewayError) {
  let refused = error.VoiceEngineUnsupported
  case outcome, room {
    token.Declined(reason), _ -> Error(reason)
    _, Error(_) -> Error(refused)
    token.GrantedFluxerVoice(grant), Ok(engine.Empty)
    | token.GrantedFluxerVoice(grant), Ok(engine.FluxerVoiceRoom)
      if capable
    ->
      case decision, p2p.admit(decision, p2p.SfuGrant) {
        p2p.P2p(..), _ | _, p2p.AdmitSfu -> Ok(AdmitFluxerVoice(grant))
        _, p2p.Refuse(reason) -> Error(reason)
        _, p2p.AdmitP2p(..) -> Error(error.VoiceTokenFailed)
      }
    token.GrantedFluxerVoice(_), Ok(_) -> Error(refused)
    token.Granted(_), Ok(engine.FluxerVoiceRoom)
    | token.GrantedP2p(_), Ok(engine.FluxerVoiceRoom)
    -> Error(refused)
    token.Granted(granted), Ok(_) ->
      case p2p.admit(decision, p2p.SfuGrant) {
        p2p.AdmitSfu -> Ok(AdmitSfu(granted))
        p2p.Refuse(reason) -> Error(reason)
        p2p.AdmitP2p(..) -> Error(error.VoiceTokenFailed)
      }
    token.GrantedP2p(grant), Ok(_) ->
      case p2p.admit(decision, grant) {
        p2p.AdmitP2p(conn, ice, _) -> Ok(AdmitP2p(conn, ice))
        p2p.AdmitSfu -> Error(error.VoiceTokenFailed)
        p2p.Refuse(reason) -> Error(reason)
      }
  }
}

fn checked_admission(
  step: Step,
  ctx: Ctx,
  update: Update,
  channel: ChannelId,
  decision: p2p.Decision,
  capable: Bool,
  exclude: Option(ConnectionId),
  nonce: String,
  fetched: Result(Outcome, GatewayError),
) -> Result(Admitted, GatewayError) {
  let user = update.session.user
  let admitted = {
    use fresh <- result.try(recheck(step, ctx, update, channel))
    let room =
      engine.facts(
        capable,
        guild_state.room_entries(step.state, channel),
        user,
        exclude,
      )
      |> result.map(fn(facts) { facts.room_engine })
    use current <- result.try(case decision, fresh, fetched {
      p2p.P2p(..), p2p.Sfu, Ok(token.GrantedFluxerVoice(_)) ->
        case room {
          Ok(engine.Empty) | Ok(engine.FluxerVoiceRoom) -> Ok(fresh)
          _ -> Error(error.VoiceP2pUnavailable)
        }
      p2p.P2p(..), p2p.Sfu, _ -> Error(error.VoiceP2pUnavailable)
      _, _, _ -> Ok(fresh)
    })
    use outcome <- result.try(fetched)
    admission(current, outcome, room, capable)
  }
  case admitted, fetched {
    Error(_), Ok(token.GrantedFluxerVoice(grant)) -> {
      release_grant(step, channel, user, grant, nonce)
      admitted
    }
    _, _ -> admitted
  }
}

fn recheck(
  step: Step,
  ctx: Ctx,
  update: Update,
  channel: ChannelId,
) -> Result(p2p.Decision, GatewayError) {
  case ctx.channel(channel) {
    None -> Error(error.VoiceChannelNotFound)
    Some(found) -> {
      let user = update.session.user
      use Nil <- result.try(permissions.check(
        ctx,
        step.state,
        user,
        channel,
        found,
        False,
      ))
      let agreed = p2p.agreed(update.p2p, update.bot)
      case
        guild_state.join_decision_for(
          step.state,
          ctx,
          agreed,
          channel,
          user,
          guild_state.session_text(update.session),
          update.fluxer_voice,
        )
      {
        p2p.Reject(reason) -> Error(reason)
        fresh -> Ok(fresh)
      }
    }
  }
}

fn build_entry(
  step: Step,
  update: Update,
  channel channel: ChannelId,
  member value: Member,
  keys keys: List(String),
  perms perms: token.Permissions,
  connection_id connection_id: ConnectionId,
  routing routing: #(Option(String), Option(String)),
  e2ee_capable e2ee_capable: Bool,
  capable capable: Bool,
  fluxer_voice fluxer_voice: Bool,
  minor minor: Bool,
) -> Entry {
  let #(mute, deaf) = guild_state.member_mute_deaf(step.state, value)
  entry.new(
    user: update.session.user,
    guild: Some(step.state.guild),
    channel:,
    connection_id:,
    session_id: Some(guild_state.session_text(update.session)),
    flags: guild_state.apply_permissions(update.flags, perms),
    mute:,
    deaf:,
  )
  |> entry.set_viewer_stream_keys(keys)
  |> entry.set_e2ee_capable(e2ee_capable)
  |> entry.set_fluxer_voice_capable(capable)
  |> entry.set_fluxer_voice(fluxer_voice)
  |> fresh_stream_state(fluxer_voice)
  |> engine.with_client_os(option.unwrap(update.client_os, engine.OtherOs))
  |> entry.set_routing(routing.0, routing.1)
  |> entry.set_member(Some(guild_state.member_raw(step.state, value)))
  |> entry.set_minor(minor)
}

fn fresh_stream_state(value: Entry, fluxer_voice: Bool) -> Entry {
  case fluxer_voice {
    True -> entry.without_stream_state(value)
    False -> value
  }
}

fn sfu_routing(granted: Token) -> #(Option(String), Option(String)) {
  #(granted.region_id, granted.server_id)
}

fn engine_routing(
  grant: engine.FluxerVoiceGrant,
) -> #(Option(String), Option(String)) {
  #(Some(grant.region_id), grant.server_id)
}

fn join_ready(
  step: Step,
  ctx: Ctx,
  job: Job,
  result: Result(Outcome, GatewayError),
) -> Step {
  case job {
    JoinJob(
      update:,
      channel:,
      member: value,
      keys:,
      perms:,
      nonce:,
      decision:,
      e2ee:,
    ) ->
      admit_join(
        step,
        ctx,
        update,
        channel,
        value,
        keys,
        perms,
        nonce,
        decision,
        e2ee,
        result,
      )
    _ -> step
  }
}

fn admit_join(
  step: Step,
  ctx: Ctx,
  update: Update,
  channel: ChannelId,
  value: Member,
  keys: List(String),
  perms: token.Permissions,
  nonce: String,
  decision: p2p.Decision,
  e2ee: Bool,
  result: Result(Outcome, GatewayError),
) -> Step {
  let session = guild_state.session_text(update.session)
  let capable = update.fluxer_voice
  let admitted =
    checked_admission(
      step,
      ctx,
      update,
      channel,
      decision,
      capable,
      None,
      nonce,
      result,
    )
  let created = fn(conn, routing, e2ee_capable, fluxer_voice) {
    build_entry(
      step,
      update,
      channel:,
      member: value,
      keys:,
      perms:,
      connection_id: conn,
      routing:,
      e2ee_capable:,
      capable:,
      fluxer_voice:,
      minor: { rollout.fluxer_voice_enabled() || fluxer_voice }
        && guild_state.user_minor(ctx, update.session.user),
    )
  }
  case admitted {
    Error(reason) -> guild_state.send_error(step, session, reason)
    Ok(AdmitP2p(conn, ice)) ->
      activate_p2p(
        step,
        created(conn, #(None, None), e2ee, False),
        update.geo,
        ice,
      )
    Ok(AdmitSfu(granted)) ->
      issue_pending(
        step,
        ctx,
        update,
        channel,
        created(granted.connection_id, sfu_routing(granted), e2ee, False),
        nonce,
        LiveKitIssued(granted, e2ee),
        perms,
      )
    Ok(AdmitFluxerVoice(grant)) ->
      issue_pending(
        step,
        ctx,
        update,
        channel,
        created(
          grant.connection_id,
          engine_routing(grant),
          update.e2ee_capable,
          True,
        ),
        nonce,
        FluxerVoiceIssued(grant),
        perms,
      )
  }
}

fn activate_p2p(
  step: Step,
  created: Entry,
  location: Geo,
  ice: List(RawJson),
) -> Step {
  case entry.channel(created) {
    Some(channel) ->
      activate_p2p_in(
        step,
        entry.set_p2p(created, True),
        location,
        channel,
        ice,
      )
    None -> step
  }
}

fn activate_p2p_in(
  step: Step,
  created: Entry,
  location: Geo,
  channel: ChannelId,
  ice: List(RawJson),
) -> Step {
  let conn = entry.connection_id(created)
  let step =
    step
    |> guild_state.map_state(guild_state.place(_, created, location))
    |> lifecycle.clear_transition(entry.user(created), channel)
    |> guild_state.broadcast(created, entry.channel(created))
  case entry.session_id(created) {
    Some(session) ->
      guild_state.emit(
        step,
        guild_state.ToSession(
          session,
          "VOICE_SERVER_UPDATE",
          p2p.voice_server_update(conn, channel, Some(step.state.guild), ice),
        ),
      )
    None -> step
  }
}

fn issue_pending(
  step: Step,
  ctx: Ctx,
  update: Update,
  channel: ChannelId,
  created: Entry,
  nonce: String,
  issued: Issued,
  perms: token.Permissions,
) -> Step {
  let user = update.session.user
  let session = guild_state.session_text(update.session)
  let pending =
    Pending(
      user:,
      channel:,
      session_id: Some(session),
      entry: created,
      geo: update.geo,
      nonce: Some(nonce),
      created_at: ctx.now_ms,
      expires_at: ctx.now_ms + pending_ttl_ms(),
      moved: False,
      sources: [],
    )
  case lifecycle.store_pending(step, ctx, pending) {
    Error(Nil) -> {
      let step = case issued {
        FluxerVoiceIssued(grant) ->
          release_grant(step, channel, user, grant, nonce)
        LiveKitIssued(..) -> step
      }
      step
      |> lifecycle.abandon_transition(ctx, user, channel)
      |> guild_state.send_error(session, error.VoiceTokenFailed)
    }
    Ok(step) -> {
      let #(step, payload) = case issued {
        LiveKitIssued(granted, e2ee_on) -> {
          let #(step, key) = region.room_key(step, channel, e2ee_on)
          #(step, region.server_update(step, channel, granted, key))
        }
        FluxerVoiceIssued(grant) -> #(
          step,
          engine.server_update(grant, channel, Some(step.state.guild)),
        )
      }
      case is_large(ctx) {
        True ->
          join_guard.remember_offer(join_guard.Offer(
            session:,
            pending:,
            granted: offered(issued),
            e2ee: case issued {
              LiveKitIssued(e2ee: e2ee_on, ..) -> e2ee_on
              FluxerVoiceIssued(..) ->
                update.e2ee_capable && e2ee.enabled_for_guild(ctx.facts)
            },
            perms:,
            flags: update.flags,
            at: ctx.now_ms,
          ))
        False -> Nil
      }
      step
      |> guild_state.announce_join(ctx, pending)
      |> guild_state.emit(guild_state.ToSession(
        session,
        "VOICE_SERVER_UPDATE",
        payload,
      ))
    }
  }
}

fn offered(issued: Issued) -> join_guard.Granted {
  case issued {
    LiveKitIssued(token: granted, ..) -> join_guard.LiveKitOffer(granted)
    FluxerVoiceIssued(grant:) -> join_guard.FluxerVoiceOffer(grant)
  }
}

fn existing(
  step: Step,
  ctx: Ctx,
  update: Update,
  value: Member,
  channel_id: ChannelId,
  channel: Channel,
  conn: ConnectionId,
) -> Step {
  let session = guild_state.session_text(update.session)
  let user = update.session.user
  case guild_state.connected(step.state, conn) {
    Ok(current) ->
      case entry.user(current) == user {
        False -> guild_state.send_error(step, session, error.VoiceUserMismatch)
        True -> {
          let #(step, current, rebound) = case
            entry.is_fluxer_voice(current)
            && !guild_state.held_elsewhere(step.state, ctx, current, session)
          {
            False -> #(step, current, False)
            True -> rebind(step, current, session)
          }
          continue_update(
            step,
            ctx,
            update,
            value,
            channel_id,
            channel,
            conn,
            current,
            rebound,
          )
        }
      }
    Error(Nil) ->
      case restore_pending(step, ctx, conn, channel_id, user) {
        Error(reason) -> guild_state.send_error(step, session, reason)
        Ok(pending) ->
          case
            readmit_pending(ctx, step.state, pending, channel_id),
            guild_state.activation_violation(step.state, pending.entry)
          {
            Error(reason), _ ->
              step
              |> lifecycle.clear_pending_connection(ctx, conn, user)
              |> guild_state.send_error(session, reason)
            Ok(Nil), Error(_) ->
              step
              |> lifecycle.clear_pending_connection(ctx, conn, user)
              |> guild_state.send_error(session, error.VoiceEngineUnsupported)
            Ok(Nil), Ok(Nil) ->
              continue_update(
                activate_pending(step, ctx, pending),
                ctx,
                update,
                value,
                channel_id,
                channel,
                conn,
                pending.entry,
                False,
              )
          }
      }
  }
}

fn readmit_pending(
  ctx: Ctx,
  state: State,
  pending: Pending,
  channel: ChannelId,
) -> Result(Nil, GatewayError) {
  case guild_state.v2_rules(pending.entry) {
    True -> permissions.readmit(ctx, state, pending.entry, channel)
    False -> Ok(Nil)
  }
}

fn rebind(step: Step, current: Entry, session: String) -> #(Step, Entry, Bool) {
  let conn = entry.connection_id(current)
  let step = guild_state.map_state(step, guild_state.adopt_orphan(_, conn))
  let from = entry.session_id(current)
  case from == Some(session) {
    True -> #(step, current, False)
    False -> {
      let to = Some(session)
      let rebound = entry.with_session(current, to)
      let step =
        guild_state.map_state(step, fn(state) {
          state
          |> guild_state.put_entry(rebound)
          |> guild_state.rebind_session(conn, from, to)
        })
      #(step, rebound, True)
    }
  }
}

fn restore_pending(
  step: Step,
  ctx: Ctx,
  conn: ConnectionId,
  channel: ChannelId,
  user: UserId,
) -> Result(Pending, GatewayError) {
  use pending <- result.try(
    guild_state.pending_of(step.state, conn)
    |> result.replace_error(error.VoiceConnectionNotFound),
  )
  case
    pending.user == user && pending.channel == channel,
    guild_state.pending_lapsed(pending, ctx.now_ms)
  {
    False, _ -> Error(error.VoiceConnectionNotFound)
    True, True -> Error(error.VoicePendingExpired)
    True, False -> Ok(pending)
  }
}

pub fn activate_pending(step: Step, ctx: Ctx, pending: Pending) -> Step {
  let activated = case guild_state.v2_rules(pending.entry) {
    True -> guild_state.member_voice(step.state, ctx, pending.entry)
    False -> pending.entry
  }
  case entry.is_fluxer_voice(activated) || activated != pending.entry {
    True -> enforce_member_voice(step, ctx, activated)
    False -> Nil
  }
  guild_state.spawn_evict_sources(
    step.state.guild,
    pending.user,
    pending.sources,
    True,
  )
  step
  |> guild_state.map_state(fn(state) {
    State(
      ..state,
      pending: store.delete_connection(
        state.pending,
        entry.connection_id(activated),
      ),
    )
    |> guild_state.place(activated, pending.geo)
    |> guild_state.bind_nonce(pending)
  })
  |> lifecycle.clear_transition(pending.user, pending.channel)
  |> guild_state.broadcast(activated, entry.channel(activated))
}

fn enforce_member_voice(step: Step, ctx: Ctx, value: Entry) -> Nil {
  case entry.channel(value), entry.is_p2p(value) {
    Some(channel), False ->
      permissions.push_member_voice(
        ctx,
        step.state.guild,
        channel,
        value,
        entry.has(value, voice_state.Mute),
        entry.has(value, voice_state.Deaf),
        guild_state.voice_permissions(
          ctx,
          step.state,
          entry.user(value),
          channel,
        ),
      )
    _, _ -> Nil
  }
}

fn continue_update(
  step: Step,
  ctx: Ctx,
  update: Update,
  value: Member,
  channel_id: ChannelId,
  channel: Channel,
  conn: ConnectionId,
  current: Entry,
  rebound: Bool,
) -> Step {
  let session = guild_state.session_text(update.session)
  let user = update.session.user
  let moving = !entry.in_channel(current, channel_id)
  let checks = {
    use facts <- result.try(case moving {
      True -> {
        use Nil <- result.try(permissions.check(
          ctx,
          step.state,
          user,
          channel_id,
          channel,
          False,
        ))
        use facts <- result.try(engine_admission(
          step,
          engine.capable_entry(current),
          channel_id,
          user,
          Some(conn),
        ))
        use Nil <- result.try(room_e2ee_check(
          step,
          ctx,
          update,
          channel_id,
          facts,
        ))
        Ok(Some(facts))
      }
      False -> Ok(None)
    })
    use Nil <- result.try(camera_check(step, ctx, user, channel_id, update))
    use keys <- result.try(case entry.is_fluxer_voice(current) {
      True -> Ok(entry.viewer_stream_keys(current))
      False ->
        resolve_keys(
          step,
          update,
          channel_id,
          entry.viewer_stream_keys(current),
        )
    })
    Ok(#(keys, facts))
  }
  case checks {
    Error(reason) -> guild_state.send_error(step, session, reason)
    Ok(#(keys, moving_facts)) ->
      case moving_facts {
        Some(facts) ->
          client_move(
            step,
            ctx,
            update,
            value,
            channel_id,
            conn,
            current,
            facts,
          )
        None -> {
          let perms =
            guild_state.voice_permissions(ctx, step.state, user, channel_id)
          let step =
            same_channel(
              step,
              update,
              value,
              known_minor(ctx, current),
              keys,
              perms,
              rebound,
            )
          case
            p2p.declined(update.p2p),
            entry.is_fluxer_voice(current) && rollout.fluxer_voice_direct()
          {
            True, True -> {
              permission_sync.enqueue_direct_consent(
                Some(step.state.guild),
                channel_id,
                user,
                conn,
                False,
                None,
              )
              step
            }
            True, False -> region.switch_to_sfu(step, ctx, channel_id)
            False, _ -> step
          }
        }
      }
  }
}

fn same_channel(
  step: Step,
  update: Update,
  value: Member,
  current: Entry,
  keys: List(String),
  perms: token.Permissions,
  rebound: Bool,
) -> Step {
  let #(mute, deaf) = guild_state.member_mute_deaf(step.state, value)
  let flags =
    guild_state.apply_permissions(stream_flags(update.flags, current), perms)
  let keys = case entry.is_fluxer_voice(current) {
    True -> entry.viewer_stream_keys(current)
    False -> keys
  }
  let shown =
    rebound
    || entry.flags(current) != flags
    || entry.has(current, voice_state.Mute) != mute
    || entry.has(current, voice_state.Deaf) != deaf
  let watched = entry.viewer_stream_keys(current) != keys
  case shown || watched {
    False ->
      case guild_state.connected(step.state, entry.connection_id(current)) {
        Ok(stored) if stored != current ->
          guild_state.map_state(step, guild_state.put_entry(_, current))
        _ -> step
      }
    True -> {
      let updated =
        current
        |> entry.set_flags(flags)
        |> entry.set_flag(voice_state.Mute, mute)
        |> entry.set_flag(voice_state.Deaf, deaf)
        |> entry.set_viewer_stream_keys(keys)
        |> entry.bump
        |> entry.set_member(Some(guild_state.member_raw(step.state, value)))
      let step = guild_state.map_state(step, guild_state.put_entry(_, updated))
      case shown, entry.channel(current) {
        False, Some(channel) ->
          guild_state.broadcast_to_participants(step, updated, channel)
        _, _ -> guild_state.broadcast(step, updated, entry.channel(current))
      }
    }
  }
}

fn known_minor(ctx: Ctx, current: Entry) -> Entry {
  case guild_state.v2_rules(current) {
    True -> guild_state.known_minor(ctx, current)
    False -> current
  }
}

fn stream_flags(flags: entry.Flags, current: Entry) -> entry.Flags {
  case entry.is_fluxer_voice(current) {
    True ->
      entry.Flags(
        ..flags,
        self_stream: entry.has(current, voice_state.SelfStream),
      )
    False -> flags
  }
}

fn client_move(
  step: Step,
  ctx: Ctx,
  update: Update,
  value: Member,
  channel: ChannelId,
  conn: ConnectionId,
  current: Entry,
  facts: engine.Facts,
) -> Step {
  let user = update.session.user
  let session = guild_state.session_text(update.session)
  let update =
    guild_state.Update(
      ..update,
      geo: geo.or(update.geo, guild_state.geo_of(step.state, conn)),
    )
  let step = lifecycle.mark_transition(step, user, channel)
  let decision =
    guild_state.join_decision_for(
      step.state,
      ctx,
      p2p.agreed(update.p2p, update.bot),
      channel,
      user,
      session,
      update.fluxer_voice,
    )
  case decision {
    p2p.Reject(reason) ->
      step
      |> lifecycle.abandon_transition(ctx, user, channel)
      |> guild_state.send_error(session, reason)
    _ -> {
      let perms =
        guild_state.join_permissions(
          ctx,
          step.state,
          user,
          channel,
          update.fluxer_voice,
        )
      let nonce = token.nonce()
      let job =
        MoveJob(
          update:,
          channel:,
          member: value,
          old: current,
          perms:,
          nonce:,
          decision:,
          e2ee: update.e2ee_capable && e2ee.enabled_for_guild(ctx.facts),
        )
      step
      |> cancel_moves(ctx, user, [conn], Some(channel))
      |> request_token(
        ctx,
        job,
        update,
        channel,
        perms,
        nonce,
        decision,
        facts,
        Some(conn),
      )
      |> cancel_move_reissues(ctx, current, conn)
    }
  }
}

pub fn cancel_moves(
  step: Step,
  ctx: Ctx,
  user: UserId,
  connections: List(ConnectionId),
  keep: Option(ChannelId),
) -> Step {
  let superseded =
    dict.filter(step.state.fetches, fn(_nonce, fetch) {
      case fetch.job {
        MoveJob(old:, ..) ->
          list.contains(connections, entry.connection_id(old))
        _ -> False
      }
    })
  let step =
    guild_state.map_state(step, fn(state) {
      State(..state, fetches: dict.drop(state.fetches, dict.keys(superseded)))
    })
  dict.fold(superseded, step, fn(acc, _nonce, fetch) {
    let #(_, target) = guild_state.job_target(fetch.job)
    case Some(target) == keep {
      True -> acc
      False -> lifecycle.abandon_transition(acc, ctx, user, target)
    }
  })
}

fn cancel_move_reissues(
  step: Step,
  ctx: Ctx,
  current: Entry,
  conn: ConnectionId,
) -> Step {
  case guild_state.v2_rules(current) {
    True -> cancel_reissues_of_connection(step, ctx, entry.user(current), conn)
    False -> step
  }
}

fn move_ready(
  step: Step,
  ctx: Ctx,
  job: Job,
  result: Result(Outcome, GatewayError),
) -> Step {
  case job {
    MoveJob(
      update:,
      channel:,
      member: value,
      old:,
      perms:,
      nonce:,
      decision:,
      e2ee:,
    ) -> {
      let user = update.session.user
      let old_conn = entry.connection_id(old)
      let still_connected =
        store.has_connection(step.state.states, old_conn)
        || store.has_connection(step.state.pending, old_conn)
      case still_connected {
        False ->
          step
          |> discard_grant(job, result)
          |> lifecycle.abandon_transition(ctx, user, channel)
        True ->
          move_admitted(
            step,
            ctx,
            update,
            channel,
            value,
            old,
            perms,
            nonce,
            decision,
            e2ee,
            result,
          )
      }
    }
    _ -> step
  }
}

fn move_admitted(
  step: Step,
  ctx: Ctx,
  update: Update,
  channel: ChannelId,
  value: Member,
  old: Entry,
  perms: token.Permissions,
  nonce: String,
  decision: p2p.Decision,
  e2ee: Bool,
  result: Result(Outcome, GatewayError),
) -> Step {
  let user = update.session.user
  let session = guild_state.session_text(update.session)
  let capable = engine.capable_entry(old)
  let admitted =
    checked_admission(
      step,
      ctx,
      update,
      channel,
      decision,
      capable,
      Some(entry.connection_id(old)),
      nonce,
      result,
    )
  let created = fn(step, conn, routing, e2ee_capable, fluxer_voice) {
    build_entry(
      step,
      update,
      channel:,
      member: value,
      keys: [],
      perms:,
      connection_id: conn,
      routing:,
      e2ee_capable:,
      capable:,
      fluxer_voice:,
      minor: guild_state.v2_rules(old) && guild_state.is_minor(ctx, old),
    )
  }
  case admitted {
    Error(reason) ->
      step
      |> lifecycle.abandon_transition(ctx, user, channel)
      |> guild_state.send_error(session, reason)
    Ok(AdmitP2p(conn, ice)) -> {
      let step = drop_old(step, ctx, old, channel)
      activate_p2p(
        step,
        created(step, conn, #(None, None), e2ee, False),
        update.geo,
        ice,
      )
    }
    Ok(AdmitSfu(granted)) -> {
      let step = drop_old(step, ctx, old, channel)
      issue_pending(
        step,
        ctx,
        update,
        channel,
        created(step, granted.connection_id, sfu_routing(granted), e2ee, False),
        nonce,
        LiveKitIssued(granted, e2ee),
        perms,
      )
    }
    Ok(AdmitFluxerVoice(grant)) -> {
      let step = drop_old(step, ctx, old, channel)
      issue_pending(
        step,
        ctx,
        update,
        channel,
        created(
          step,
          grant.connection_id,
          engine_routing(grant),
          update.e2ee_capable,
          True,
        ),
        nonce,
        FluxerVoiceIssued(grant),
        perms,
      )
    }
  }
}

fn drop_old(step: Step, ctx: Ctx, old: Entry, target: ChannelId) -> Step {
  let step = case
    store.by_connection(step.state.states, entry.connection_id(old))
  {
    Ok(#(key, current)) -> {
      evict_left_room(step.state, current, target)
      let removed = [#(key, current)]
      step
      |> lifecycle.remove_states(removed)
      |> lifecycle.forget_key_if_idle(entry.channel(current))
      |> guild_state.broadcast(
        entry.disconnected(current),
        entry.channel(current),
      )
    }
    Error(Nil) -> step
  }
  lifecycle.cleanup_access(step, ctx, entry.user(old))
}

fn evict_left_room(state: State, current: Entry, target: ChannelId) -> Nil {
  case
    entry.is_fluxer_voice(current) && entry.channel(current) != Some(target)
  {
    True ->
      guild_state.spawn_force_disconnect_bound(
        state.guild,
        current,
        guild_state.nonce_of(state, current),
      )
    False -> Nil
  }
}

pub fn signal(
  step: Step,
  session: String,
  channel: ChannelId,
  to: String,
  data: RawJson,
) -> Step {
  let route =
    p2p.signal_route(
      guild_state.channel_entries(step.state, channel),
      session,
      to,
    )
  case route {
    Ok(#(sender, target)) ->
      case entry.session_id(target) {
        Some(target_session) ->
          guild_state.emit(
            step,
            guild_state.ToSession(
              target_session,
              "VOICE_SIGNAL",
              p2p.signal_payload(Some(step.state.guild), channel, sender, data),
            ),
          )
        None -> step
      }
    Error(Nil) -> step
  }
}
