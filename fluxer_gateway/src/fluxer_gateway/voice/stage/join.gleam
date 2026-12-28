// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/api/client as api
import fluxer_gateway/config/durations
import fluxer_gateway/config/rollout
import fluxer_gateway/core/channel
import fluxer_gateway/core/clock
import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/guild
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/member
import fluxer_gateway/core/permissions
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/stage_event
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/telemetry/metrics
import fluxer_gateway/voice/engine.{type VoiceClient, VoiceClient}
import fluxer_gateway/voice/entry
import fluxer_gateway/voice/geo
import fluxer_gateway/voice/guild_rpc
import fluxer_gateway/voice/guild_state.{type Update, Update}
import fluxer_gateway/voice/join_guard
import fluxer_gateway/voice/large_guild
import fluxer_gateway/voice/stage/dirty
import fluxer_gateway/voice/stage/env.{
  type Env, type Msg, type Reissue, type Run, type TokenResult,
  FluxerVoiceTokenGranted, MoveGrace, OnVoice, Reissue, Reissued, Reject, Send,
  TokenGranted, TokenRefused, Tokens,
} as stage_env
import fluxer_gateway/voice/stage/fifo
import fluxer_gateway/voice/stage/model.{
  type Audience, type Listener, type MovedFrom, type MovedRoom, Audience, Bucket,
  Confirmed, DeferredFlush, Issued, Listener, ListenerRoom, MovedFrom, NoRequest,
  Queued, Recent, TokenFlush, VoiceRoom,
}
import fluxer_gateway/voice/stage/settings
import fluxer_gateway/voice/stage/watch
import fluxer_gateway/voice/stage/wire
import fluxer_gateway/voice/token
import gleam/bit_array
import gleam/bool
import gleam/crypto
import gleam/dict
import gleam/dynamic/decode.{type Decoder}
import gleam/erlang/process
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/order
import gleam/result
import gleam/set
import gleam/string

const recent_ttl_ms = 60_000

const remove_chunk = 500

const remove_attempts = 3

const remove_retry_ms = 500

pub fn route(run: Run, env: Env, update: Update) -> Result(Run, Nil) {
  let session = guild_state.session_text(update.session)
  let user = update.session.user
  case update.channel {
    guild_state.Leave ->
      case update.connection_id {
        Some(conn) ->
          case model.listener(run.state, conn) {
            Some(#(channel, found)) if found.user == user ->
              Ok(leave(run, env, channel, found, True, model.Departed))
            _ -> Error(Nil)
          }
        None ->
          case
            model.listener_of_user(run.state, user)
            |> list.filter(fn(pair) { { pair.1 }.session == session })
          {
            [] -> Error(Nil)
            mine ->
              list.fold(mine, run, fn(acc, pair) {
                leave(acc, env, pair.0, pair.1, True, model.Departed)
              })
              |> forward(update)
              |> Ok
          }
      }
    guild_state.Join(channel) ->
      case stage_env.is_stage_channel(env, channel) {
        True -> Ok(stage_join(run, env, update, channel))
        False ->
          case option.then(update.connection_id, model.listener(run.state, _)) {
            Some(#(from, found)) if found.user == user ->
              run
              |> leave(env, from, found, True, model.Departed)
              |> forward(Update(..update, connection_id: None))
              |> Ok
            _ -> Error(Nil)
          }
      }
  }
}

fn forward(run: Run, update: Update) -> Run {
  stage_env.emit(
    run,
    OnVoice(fn(step, ctx) { guild_rpc.client_update(step, ctx, update) }),
  )
}

fn reject(run: Run, session: String, reason: GatewayError) -> Run {
  stage_env.emit(run, Reject(session, reason))
}

fn stage_join(run: Run, env: Env, update: Update, channel: ChannelId) -> Run {
  let session = guild_state.session_text(update.session)
  let update = Update(..update, p2p: None, e2ee_capable: False)
  case
    env.capable(session),
    stage_env.available(env),
    env.member(update.session.user)
  {
    False, _, _ -> reject(run, session, error.VoiceStageClientUnsupported)
    _, False, _ -> reject(run, session, error.VoiceStageUnavailable)
    _, _, None -> reject(run, session, error.VoiceMemberNotFound)
    True, True, Some(_) ->
      case update.connection_id {
        Some(conn) -> existing(run, env, update, channel, conn)
        None -> fresh(run, env, update, channel)
      }
  }
}

fn existing(
  run: Run,
  env: Env,
  update: Update,
  channel: ChannelId,
  conn: ConnectionId,
) -> Run {
  let user = update.session.user
  case model.listener(run.state, conn), env.speaker_of(conn) {
    Some(#(current, found)), _ if found.user == user && current == channel -> {
      let run = self_flags(run, env, channel, found, update)
      case rejoins(found, update) {
        True -> rejoin(run, env, channel, found.connection)
        False -> run
      }
    }
    Some(#(current, found)), _ if found.user == user ->
      run
      |> leave(env, current, found, True, model.Departed)
      |> fresh(env, Update(..update, connection_id: None), channel)
    Some(_), _ ->
      reject(
        run,
        guild_state.session_text(update.session),
        error.VoiceUserMismatch,
      )
    None, Some(speaker) ->
      case entry.channel(speaker) == Some(channel) {
        True -> forward(run, update)
        False ->
          run
          |> forward(
            Update(
              ..update,
              channel: guild_state.Leave,
              connection_id: Some(conn),
            ),
          )
          |> fresh(env, Update(..update, connection_id: None), channel)
      }
    None, None -> forward(run, update)
  }
}

fn rejoins(found: Listener, update: Update) -> Bool {
  update.fluxer_voice
  && found.fluxer_voice
  && found.session == guild_state.session_text(update.session)
}

fn rejoin(run: Run, env: Env, channel: ChannelId, conn: ConnectionId) -> Run {
  let aud = stage_env.audience(run, env, channel)
  case dict.get(aud.listeners, conn) {
    Ok(current) ->
      case set.contains(aud.held, conn) {
        True -> retry(run, env, channel, current)
        False -> regrant(run, env, channel, current)
      }
    Error(Nil) -> run
  }
}

fn regrant(run: Run, env: Env, channel: ChannelId, found: Listener) -> Run {
  use <- bool.lazy_guard(!admits_regrant(run, env, channel, found), fn() {
    metrics.counter("gateway_voice_rejoin_limited_total", [], 1)
    run
  })
  run
  |> stage_env.map(model.mark_regrant(
    _,
    found.connection,
    env.now_ms + settings.pending_ttl_ms(),
  ))
  |> retry(env, channel, found)
}

fn admits_regrant(
  run: Run,
  env: Env,
  channel: ChannelId,
  found: Listener,
) -> Bool {
  use <- bool.guard(!unconfirmed(run, env, found), True)
  use <- bool.guard(on_down_node(env, found), True)
  use <- bool.guard(!large_guild.applies(guild.member_count(env.facts)), True)
  join_guard.admit(found.user, channel, env.now_ms) == join_guard.Admit
}

fn unconfirmed(run: Run, env: Env, found: Listener) -> Bool {
  case found.phase {
    Confirmed -> model.regranting(run.state, found.connection, env.now_ms)
    Queued | Issued(_) -> True
  }
}

fn on_down_node(env: Env, found: Listener) -> Bool {
  case found.server_id {
    Some(server) -> env.server_down(server)
    None -> False
  }
}

fn self_flags(
  run: Run,
  env: Env,
  channel: ChannelId,
  found: Listener,
  update: Update,
) -> Run {
  let next =
    Listener(
      ..found,
      session: guild_state.session_text(update.session),
      self_mute: update.flags.self_mute,
      self_deaf: update.flags.self_deaf,
      is_mobile: update.flags.is_mobile,
      geo: geo.or(update.geo, found.geo),
      minor: stage_env.is_minor(env, found.user, found.minor),
    )
  case
    next.self_mute == found.self_mute
    && next.self_deaf == found.self_deaf
    && next.is_mobile == found.is_mobile,
    next.session == found.session && next.minor == found.minor
  {
    True, True -> run
    True, False -> {
      let aud = stage_env.audience(run, env, channel)
      stage_env.put_audience(run, channel, model.put_listener(aud, next))
    }
    False, _ -> {
      let next = Listener(..next, version: found.version + 1)
      let aud = stage_env.audience(run, env, channel)
      run
      |> stage_env.put_audience(channel, model.put_listener(aud, next))
      |> dirty.publish(env, channel, next, True)
      |> persist_if_confirmed(env, channel, next)
      |> dirty.changed(env, channel, Some(found), Some(next))
    }
  }
}

fn persist_if_confirmed(
  run: Run,
  env: Env,
  channel: ChannelId,
  value: Listener,
) -> Run {
  case value.phase {
    Confirmed -> dirty.queue_upsert(run, env, channel, value.connection)
    _ -> run
  }
}

fn fresh(run: Run, env: Env, update: Update, channel: ChannelId) -> Run {
  let user = update.session.user
  let session = guild_state.session_text(update.session)
  let aud = stage_env.audience(run, env, channel)
  case
    dict.get(aud.by_user, user)
    |> result.try(dict.get(aud.listeners, _))
  {
    Ok(found) if found.session == session ->
      case rollout.fluxer_voice_enabled() || found.fluxer_voice {
        True -> rejoin(run, env, channel, found.connection)
        False -> retry(run, env, channel, found)
      }
    _ ->
      case list.contains(env.speaker_users(channel), user) {
        True -> forward(run, update)
        False -> admit(run, env, update, channel)
      }
  }
}

fn drop_user(run: Run, env: Env, channel: ChannelId, user: UserId) -> Run {
  let aud = stage_env.audience(run, env, channel)
  case
    dict.get(aud.by_user, user)
    |> result.try(dict.get(aud.listeners, _))
  {
    Ok(found) -> leave(run, env, channel, found, True, model.Dropped)
    Error(Nil) -> run
  }
}

fn retry(run: Run, env: Env, channel: ChannelId, found: Listener) -> Run {
  case rollout.fluxer_voice_enabled() || found.fluxer_voice {
    True -> {
      let aud = stage_env.audience(run, env, channel)
      let aud = model.put_listener(aud, Listener(..found, nonce: token.nonce()))
      run
      |> stage_env.put_audience(
        channel,
        Audience(..aud, requested: set.insert(aud.requested, found.user)),
      )
      |> enqueue(env, channel, found.connection)
    }
    False -> enqueue(run, env, channel, found.connection)
  }
}

pub fn reissue(run: Run, env: Env, channel: ChannelId, found: Listener) -> Run {
  enqueue(run, env, channel, found.connection)
}

fn admit(run: Run, env: Env, update: Update, channel: ChannelId) -> Run {
  let user = update.session.user
  let session = guild_state.session_text(update.session)
  let admitted = {
    use Nil <- result.try(engine_admission(run, env, channel, update))
    capacity(run, env, user, channel)
  }
  case admitted {
    Error(reason) -> reject(run, session, reason)
    Ok(Nil) -> {
      let aud = stage_env.audience(run, env, channel)
      let placed = fn(run, aud, ready_in) {
        run
        |> stage_env.put_audience(channel, aud)
        |> place(
          env,
          channel,
          user,
          session,
          update.geo,
          update.flags.self_deaf,
          update.flags.is_mobile,
          client_of(update),
          marked_minor(run, user),
          ready_in,
          None,
        )
      }
      case take_turn(aud, env, user), env.stage_states(session) {
        Overflow(aud, wait), True -> {
          let hold = held_for(aud, env, user, wait)
          case hold <= settings.join_held_max_ms() {
            True ->
              placed(run, aud, hold)
              |> announce_held(env, channel, user)
            False ->
              run
              |> stage_env.put_audience(channel, aud)
              |> reject(session, error.VoiceStageFull)
          }
        }
        Overflow(aud, wait), False ->
          run
          |> stage_env.put_audience(channel, aud)
          |> stage_env.emit(Send(
            [session],
            stage_event.join_queued,
            wire.join_queued(env.guild, channel, wait),
          ))
        Admitted(aud, ready_in), _ -> placed(run, aud, ready_in)
      }
    }
  }
}

fn announce_held(run: Run, env: Env, channel: ChannelId, user: UserId) -> Run {
  let aud = stage_env.audience(run, env, channel)
  case
    dict.get(aud.by_user, user)
    |> result.try(dict.get(aud.listeners, _))
  {
    Ok(found) -> dirty.publish_held(run, env, channel, found)
    Error(Nil) -> run
  }
}

fn engine_admission(
  run: Run,
  env: Env,
  channel: ChannelId,
  update: Update,
) -> Result(Nil, GatewayError) {
  case stage_env.stage_engine(run, env, channel), update.fluxer_voice {
    engine.FluxerVoiceRoom, False -> Error(error.VoiceEngineUnsupported)
    engine.Mixed, _ -> Error(error.VoiceEngineUnavailable)
    _, _ -> Ok(Nil)
  }
}

fn marked_minor(run: Run, user: UserId) -> Bool {
  model.listener_of_user(run.state, user)
  |> list.any(fn(pair) { { pair.1 }.minor })
}

fn client_of(update: Update) -> VoiceClient {
  VoiceClient(
    declared: update.fluxer_voice,
    os: option.unwrap(update.client_os, engine.OtherOs),
  )
}

pub fn place(
  run: Run,
  env: Env,
  channel: ChannelId,
  user: UserId,
  session: String,
  located: geo.Geo,
  self_deaf: Bool,
  is_mobile: Bool,
  client: VoiceClient,
  marked: Bool,
  ready_in: Int,
  kept: Option(ConnectionId),
) -> Run {
  let run = drop_user(run, env, channel, user)
  let aud = stage_env.audience(run, env, channel)
  let restored = case dict.get(aud.recent, user) {
    Ok(recent) if env.now_ms - recent.left_at < recent_ttl_ms -> Some(recent)
    _ -> None
  }
  let created =
    Listener(
      user:,
      connection: option.lazy_unwrap(kept, mint_connection),
      session:,
      nonce: token.nonce(),
      geo: located,
      room: None,
      shard: option.then(restored, fn(recent) { recent.shard }),
      region_id: None,
      server_id: None,
      joined_at: env.now_ms,
      request: case restored {
        Some(recent) ->
          case recent.instance == model.instance_id(run.state, channel) {
            True -> recent.request
            False -> NoRequest
          }
        None -> NoRequest
      },
      self_mute: True,
      self_deaf:,
      is_mobile:,
      mute: member_flag(env, user, "mute"),
      deaf: member_flag(env, user, "deaf"),
      phase: Queued,
      moderator: stage_env.is_moderator(env, user, channel),
      version: 0,
      client:,
      fluxer_voice: False,
      minor: stage_env.is_minor(env, user, marked),
    )
  let aud =
    Audience(
      ..model.put_listener(aud, created),
      recent: dict.delete(aud.recent, user),
    )
  let run = stage_env.put_audience(run, channel, aud)
  case ready_in > 0 {
    True -> defer(run, env, channel, created.connection, ready_in)
    False -> enqueue(run, env, channel, created.connection)
  }
}

fn defer(
  run: Run,
  env: Env,
  channel: ChannelId,
  conn: ConnectionId,
  ready_in: Int,
) -> Run {
  let aud = stage_env.audience(run, env, channel)
  let ready_at = env.now_ms + ready_in
  run
  |> stage_env.put_audience(
    channel,
    Audience(
      ..aud,
      deferred: fifo.push(#(ready_at, conn), aud.deferred),
      held: set.insert(aud.held, conn),
    ),
  )
  |> stage_env.arm(env, DeferredFlush(channel), ready_in)
}

pub fn reissue_paced(
  run: Run,
  env: Env,
  channel: ChannelId,
  conns: List(ConnectionId),
) -> Run {
  let rate = settings.shard_join_rate()
  list.index_fold(conns, run, fn(acc, conn, index) {
    case index * 1000 / rate {
      0 -> enqueue(acc, env, channel, conn)
      ready_in -> defer(acc, env, channel, conn, ready_in)
    }
  })
}

pub fn flush_deferred(run: Run, env: Env, channel: ChannelId) -> Run {
  let run = stage_env.disarm(run, DeferredFlush(channel))
  let aud = stage_env.audience(run, env, channel)
  let #(ready, waiting) =
    fifo.take_while(aud.deferred, fn(pair) { pair.0 <= env.now_ms })
  let ready =
    list.filter(ready, fn(pair) {
      set.contains(aud.held, pair.1) && dict.has_key(aud.listeners, pair.1)
    })
  let run =
    stage_env.put_audience(
      run,
      channel,
      Audience(
        ..aud,
        deferred: waiting,
        queue: list.fold(list.reverse(ready), aud.queue, fn(acc, pair) {
          [pair.1, ..acc]
        }),
      ),
    )
  let run = case fifo.first(waiting) {
    Error(Nil) -> run
    Ok(#(next, _)) ->
      stage_env.arm(
        run,
        env,
        DeferredFlush(channel),
        int.max(next - env.now_ms, 1),
      )
  }
  case ready {
    [] -> run
    _ -> flush_tokens(run, env, channel)
  }
}

fn member_flag(env: Env, user: UserId, key: String) -> Bool {
  case env.member(user) {
    Some(found) -> entry.member_flag(member.wire(found), key)
    None -> False
  }
}

fn capacity(
  run: Run,
  env: Env,
  user: UserId,
  channel: ChannelId,
) -> Result(Nil, GatewayError) {
  case
    stage_env.is_timed_out(env, user),
    stage_env.can_join(env, user, channel)
  {
    True, _ -> Error(error.VoiceMemberTimedOut)
    _, False -> Error(error.VoicePermissionDenied)
    False, True ->
      room_for(
        run,
        env,
        user,
        channel,
        bypasses_capacity(stage_env.permissions_of(env, user, channel)),
      )
  }
}

pub fn move_capacity(
  run: Run,
  env: Env,
  user: UserId,
  channel: ChannelId,
) -> Result(Nil, GatewayError) {
  room_for(run, env, user, channel, True)
}

fn room_for(
  run: Run,
  env: Env,
  user: UserId,
  channel: ChannelId,
  past_limit: Bool,
) -> Result(Nil, GatewayError) {
  case stage_env.uncapped(run, env, channel) {
    True -> limit_room_for(run, env, user, channel, past_limit)
    False -> capped_room_for(run, env, user, channel, past_limit)
  }
}

fn occupancy(run: Run, env: Env, user: UserId, channel: ChannelId) -> Int {
  let aud = stage_env.audience(run, env, channel)
  let present = case dict.has_key(aud.by_user, user) {
    True -> 1
    False -> 0
  }
  dict.size(aud.listeners) + list.length(env.speaker_users(channel)) - present
}

fn user_limit(env: Env, channel: ChannelId) -> Int {
  case env.channel(channel) {
    Some(found) -> channel.voice(found).user_limit
    None -> 0
  }
}

fn limit_room_for(
  run: Run,
  env: Env,
  user: UserId,
  channel: ChannelId,
  past_limit: Bool,
) -> Result(Nil, GatewayError) {
  case user_limit(env, channel) {
    0 -> Ok(Nil)
    _ if past_limit -> Ok(Nil)
    limit ->
      case occupancy(run, env, user, channel) >= limit {
        True -> Error(error.VoiceStageFull)
        False -> Ok(Nil)
      }
  }
}

fn capped_room_for(
  run: Run,
  env: Env,
  user: UserId,
  channel: ChannelId,
  past_limit: Bool,
) -> Result(Nil, GatewayError) {
  let total = occupancy(run, env, user, channel)
  let platform = settings.max_participants()
  let limit = case user_limit(env, channel) {
    0 -> platform
    n -> int.min(n, platform)
  }
  let guild_total =
    model.total_audience(run.state)
    - list.length(model.listener_of_user(run.state, user))
  case
    total >= platform,
    !past_limit && total >= limit,
    guild_total >= settings.guild_audience_max()
  {
    False, False, False -> Ok(Nil)
    _, _, _ -> Error(error.VoiceStageFull)
  }
}

type Admission {
  Admitted(Audience, Int)
  Overflow(Audience, Int)
}

const retry_direct_ms = 5000

const ticket_grace_ms = 30_000

const ticket_sweep_ms = 10_000

fn admission_rate(aud: Audience) -> Int {
  int.min(
    settings.join_rate(),
    settings.shard_join_rate() * { dict.size(aud.shards) + 1 },
  )
}

fn take_turn(aud: Audience, env: Env, user: UserId) -> Admission {
  let rate = admission_rate(aud)
  let aud = advance_line(aud, env, rate)
  let line = aud.line
  case dict.get(line.tickets, user) {
    Ok(ticket) if ticket.number < line.served ->
      case take_token(aud, env, rate) {
        Admitted(aud, ready_in) ->
          Admitted(
            Audience(
              ..aud,
              line: model.Line(
                ..aud.line,
                tickets: dict.delete(aud.line.tickets, user),
              ),
            ),
            ready_in,
          )
        Overflow(aud, wait) -> Overflow(hold_ticket(aud, env, user, wait), wait)
      }
    Ok(ticket) -> {
      let wait = retry_after(release_in(aud.line, env, rate, ticket.number))
      Overflow(hold_ticket(aud, env, user, wait), wait)
    }
    Error(Nil) ->
      case line.served >= line.issued {
        True ->
          case take_token(aud, env, rate) {
            Admitted(_, _) as admitted -> admitted
            Overflow(aud, wait) -> issue_ticket(aud, env, user, rate, wait)
          }
        False -> issue_ticket(aud, env, user, rate, 0)
      }
  }
}

fn advance_line(aud: Audience, env: Env, rate: Int) -> Audience {
  let line = aud.line
  let line = case line.served >= line.issued, env.now_ms < line.at {
    True, _ -> model.Line(..line, credit: 0, at: env.now_ms)
    False, True -> line
    False, False -> {
      let credit = line.credit + { env.now_ms - line.at } * rate
      let released = int.min(line.issued - line.served, credit / 1000)
      let served = line.served + released
      model.Line(
        ..line,
        served:,
        credit: case served >= line.issued {
          True -> 0
          False -> credit - released * 1000
        },
        at: env.now_ms,
      )
    }
  }
  let line = case
    env.now_ms - line.swept_at >= ticket_sweep_ms
    && !dict.is_empty(line.tickets)
  {
    True ->
      model.Line(
        ..line,
        swept_at: env.now_ms,
        tickets: dict.filter(line.tickets, fn(_, ticket) {
          ticket.expires_at > env.now_ms
        }),
      )
    False -> line
  }
  Audience(..aud, line:)
}

fn issue_ticket(
  aud: Audience,
  env: Env,
  user: UserId,
  rate: Int,
  starts_in: Int,
) -> Admission {
  let line = aud.line
  let line = case line.served >= line.issued {
    True ->
      model.Line(..line, credit: 0, at: env.now_ms + int.max(starts_in, 0))
    False -> line
  }
  let number = line.issued
  let aud = Audience(..aud, line: model.Line(..line, issued: number + 1))
  let wait = retry_after(release_in(aud.line, env, rate, number))
  Overflow(hold_ticket(aud, env, user, wait), wait)
}

fn hold_ticket(aud: Audience, env: Env, user: UserId, wait: Int) -> Audience {
  let line = aud.line
  let number = case dict.get(line.tickets, user) {
    Ok(found) -> found.number
    Error(Nil) -> line.issued - 1
  }
  Audience(
    ..aud,
    line: model.Line(
      ..line,
      tickets: dict.insert(
        line.tickets,
        user,
        model.Ticket(number:, expires_at: env.now_ms + wait + ticket_grace_ms),
      ),
    ),
  )
}

fn release_in(line: model.Line, env: Env, rate: Int, number: Int) -> Int {
  let pending = { number - line.served + 1 } * 1000 - line.credit
  int.max(line.at - env.now_ms, 0) + { pending + rate - 1 } / rate
}

fn held_for(aud: Audience, env: Env, user: UserId, wait: Int) -> Int {
  let turn = case dict.get(aud.line.tickets, user) {
    Ok(ticket) -> release_in(aud.line, env, admission_rate(aud), ticket.number)
    Error(Nil) -> wait
  }
  int.max(int.max(turn, wait), 1)
}

fn retry_after(wait: Int) -> Int {
  case wait <= retry_direct_ms {
    True -> int.max(wait, 1)
    False -> retry_direct_ms + { wait - retry_direct_ms } / 4
  }
}

fn take_token(aud: Audience, env: Env, rate: Int) -> Admission {
  let cap = rate * 1000
  let elapsed = int.max(env.now_ms - aud.bucket.at, 0)
  let tokens = int.min(cap, aud.bucket.tokens + elapsed * rate)
  case tokens >= 1000 {
    True ->
      Admitted(
        Audience(..aud, bucket: Bucket(tokens: tokens - 1000, at: env.now_ms)),
        0,
      )
    False -> {
      let wait = { 1000 - tokens + rate - 1 } / rate
      let hold = settings.join_hold_ms()
      case wait <= hold {
        True ->
          Admitted(
            Audience(
              ..aud,
              bucket: Bucket(tokens: tokens - 1000, at: env.now_ms),
            ),
            wait,
          )
        False ->
          Overflow(
            Audience(..aud, bucket: Bucket(tokens:, at: env.now_ms)),
            wait - hold,
          )
      }
    }
  }
}

fn mint_connection() -> ConnectionId {
  crypto.strong_random_bytes(10)
  |> bit_array.base16_encode
  |> string.lowercase
  |> voice_key.stage_connection_id
}

pub fn enqueue(
  run: Run,
  env: Env,
  channel: ChannelId,
  conn: ConnectionId,
) -> Run {
  let aud = stage_env.audience(run, env, channel)
  case set.contains(aud.held, conn) {
    True -> run
    False -> {
      let aud =
        Audience(
          ..aud,
          queue: [conn, ..aud.queue],
          held: set.insert(aud.held, conn),
        )
      let run = stage_env.put_audience(run, channel, aud)
      case at_least(aud.queue, settings.token_batch_size()) {
        True -> flush_tokens(run, env, channel)
        False ->
          stage_env.arm(
            run,
            env,
            TokenFlush(channel),
            settings.token_batch_ms(),
          )
      }
    }
  }
}

fn at_least(items: List(a), count: Int) -> Bool {
  case count <= 0, items {
    True, _ -> True
    False, [] -> False
    False, [_, ..rest] -> at_least(rest, count - 1)
  }
}

pub fn flush_tokens(run: Run, env: Env, channel: ChannelId) -> Run {
  let run = stage_env.disarm(run, TokenFlush(channel))
  let aud = stage_env.audience(run, env, channel)
  case in_flight(aud, env) {
    True -> run
    False -> {
      let #(batch, held, rest) =
        take_batch(
          list.reverse(aud.queue),
          aud,
          settings.token_batch_size(),
          [],
          aud.held,
        )
      let run =
        stage_env.put_audience(
          run,
          channel,
          Audience(
            ..aud,
            queue: list.reverse(rest),
            held:,
            tokens_sent_at: case batch {
              [] -> None
              _ -> Some(env.now_ms)
            },
          ),
        )
      case batch, stage_env.stage_engine(run, env, channel) {
        [], _ -> run
        _, engine.Mixed ->
          list.fold(batch, run, fn(acc, value) {
            refuse(
              acc,
              env,
              channel,
              value.connection,
              error.VoiceEngineUnavailable,
            )
          })
        _, room -> {
          request_tokens(env, channel, batch, room, fn(result) {
            Tokens(
              channel,
              list.map(batch, fn(value) { value.connection }),
              result,
            )
          })
          run
        }
      }
    }
  }
}

pub fn reissue_from(
  run: Run,
  env: Env,
  channel: ChannelId,
  server: String,
  limit: Int,
) -> #(Run, Int) {
  let aud = stage_env.audience(run, env, channel)
  let picked =
    dict.values(aud.listeners)
    |> list.filter(fn(found) {
      found.fluxer_voice
      && found.server_id == Some(server)
      && found.phase != Queued
      && !set.contains(aud.held, found.connection)
    })
    |> list.sort(fn(a, b) {
      int.compare(a.joined_at, b.joined_at)
      |> order.break_tie(string.compare(
        voice_key.connection_text(a.connection),
        voice_key.connection_text(b.connection),
      ))
    })
    |> list.take(limit)
  case picked, stage_env.stage_engine(run, env, channel) {
    [_, ..], engine.FluxerVoiceRoom -> {
      let moves =
        list.map(picked, fn(found) {
          #(
            found,
            Reissue(
              user: found.user,
              from: found.connection,
              to: mint_connection(),
              nonce: token.nonce(),
            ),
          )
        })
      let held =
        list.fold(picked, aud.held, fn(acc, found) {
          set.insert(acc, found.connection)
        })
      moves
      |> list.sized_chunk(settings.token_batch_size())
      |> list.each(fn(chunk) {
        let batch =
          list.map(chunk, fn(pair) {
            Listener(
              ..pair.0,
              connection: { pair.1 }.to,
              nonce: { pair.1 }.nonce,
            )
          })
        let moves = list.map(chunk, fn(pair) { pair.1 })
        request_tokens(env, channel, batch, engine.FluxerVoiceRoom, fn(result) {
          Reissued(channel, moves, result)
        })
      })
      #(
        stage_env.put_audience(run, channel, Audience(..aud, held:)),
        list.length(picked),
      )
    }
    _, _ -> #(run, 0)
  }
}

pub fn reissued(
  run: Run,
  env: Env,
  channel: ChannelId,
  moves: List(Reissue),
  result: Result(List(TokenResult), Nil),
) -> Run {
  let aud = stage_env.audience(run, env, channel)
  let held =
    list.fold(moves, aud.held, fn(acc, move) { set.delete(acc, move.from) })
  let run = stage_env.put_audience(run, channel, Audience(..aud, held:))
  case result {
    Error(Nil) -> run
    Ok(results) ->
      list.fold(results, run, fn(acc, found) {
        case found {
          FluxerVoiceTokenGranted(grant) ->
            case list.find(moves, fn(move) { move.to == grant.connection_id }) {
              Ok(move) -> moved(acc, env, channel, move, grant)
              Error(Nil) -> acc
            }
          TokenGranted(..) | TokenRefused(..) -> acc
        }
      })
  }
}

fn moved(
  run: Run,
  env: Env,
  channel: ChannelId,
  move: Reissue,
  grant: engine.FluxerVoiceGrant,
) -> Run {
  let aud = stage_env.audience(run, env, channel)
  case dict.get(aud.listeners, move.from) {
    Ok(current) if current.fluxer_voice -> {
      let next =
        Listener(
          ..current,
          connection: grant.connection_id,
          nonce: move.nonce,
          room: None,
          shard: None,
          region_id: Some(grant.region_id),
          server_id: grant.server_id,
          version: current.version + 1,
        )
      let #(aud, _) = model.drop_listener(aud, current.connection)
      let aud =
        model.put_listener(aud, next)
        |> model.granted_on(True)
      run
      |> stage_env.put_audience(channel, aud)
      |> dirty.queue_remove(env, current.user, current.connection)
      |> persist_if_confirmed(env, channel, next)
      |> dirty.retract(env, channel, current)
      |> dirty.publish(env, channel, next, True)
      |> dirty.changed(env, channel, Some(current), None)
      |> dirty.changed(env, channel, None, Some(next))
      |> stage_env.emit(Send(
        [next.session],
        "VOICE_SERVER_UPDATE",
        engine.server_update(grant, channel, Some(env.guild)),
      ))
    }
    _ -> {
      spawn_disconnect(env, channel, [unplaced(move, grant)])
      run
    }
  }
}

fn unplaced(move: Reissue, grant: engine.FluxerVoiceGrant) -> Listener {
  Listener(
    user: move.user,
    connection: grant.connection_id,
    session: "",
    nonce: move.nonce,
    geo: geo.unknown(),
    room: None,
    shard: None,
    region_id: Some(grant.region_id),
    server_id: grant.server_id,
    joined_at: 0,
    request: NoRequest,
    self_mute: True,
    self_deaf: False,
    is_mobile: False,
    mute: False,
    deaf: False,
    phase: Queued,
    moderator: False,
    version: 0,
    client: engine.unknown_client(),
    fluxer_voice: True,
    minor: False,
  )
}

fn take_batch(
  pending: List(ConnectionId),
  aud: Audience,
  room: Int,
  batch: List(Listener),
  held: set.Set(ConnectionId),
) -> #(List(Listener), set.Set(ConnectionId), List(ConnectionId)) {
  case room <= 0, pending {
    True, _ | _, [] -> #(list.reverse(batch), held, pending)
    False, [conn, ..rest] ->
      case set.contains(held, conn), dict.get(aud.listeners, conn) {
        True, Ok(found) ->
          take_batch(
            rest,
            aud,
            room - 1,
            [found, ..batch],
            set.delete(held, conn),
          )
        True, Error(Nil) ->
          take_batch(rest, aud, room, batch, set.delete(held, conn))
        False, _ -> take_batch(rest, aud, room, batch, held)
      }
  }
}

fn in_flight(aud: Audience, env: Env) -> Bool {
  case aud.tokens_sent_at {
    Some(at) -> env.now_ms - at < rollout.rpc_request_timeout_ms() + 1000
    None -> False
  }
}

fn request_tokens(
  env: Env,
  channel: ChannelId,
  batch: List(Listener),
  room: engine.RoomEngine,
  done: fn(Result(List(TokenResult), Nil)) -> Msg,
) -> Nil {
  let notify = env.notify
  let fields = [
    #("guild_id", id.guild_json(env.guild)),
    #("channel_id", id.channel_json(channel)),
    #("requests", json.array(batch, token_request)),
    #("voice_room_engine", json.string(engine.room_engine_text(room))),
  ]
  process.spawn_unlinked(fn() {
    let deadline = clock.deadline_in(rollout.rpc_request_timeout_ms())
    let result =
      api.call("voice_get_tokens", fields, deadline)
      |> result.replace_error(Nil)
      |> result.try(fn(data) {
        decode.run(data, results_decoder()) |> result.replace_error(Nil)
      })
    notify(done(result))
  })
  Nil
}

fn token_request(value: Listener) -> Json {
  json.object([
    #("user_id", id.user_json(value.user)),
    #("connection_id", voice_key.connection_json(value.connection)),
    #("session_id", json.string(value.session)),
    #("nonce", json.string(value.nonce)),
    #("deaf", json.bool(value.deaf)),
    #("shard", json.nullable(value.shard, json.string)),
    #("fluxer_voice_capable", json.bool(value.client.declared)),
    #("voice_client_os", json.string(engine.client_os_text(value.client.os))),
    ..list.append(held_server(value), token.geolocation(value.geo))
  ])
}

fn held_server(value: Listener) -> List(#(String, Json)) {
  case value.fluxer_voice, value.region_id, value.server_id {
    True, Some(region), Some(server) -> [
      #("held_region_id", json.string(region)),
      #("held_server_id", json.string(server)),
    ]
    _, _, _ -> []
  }
}

pub fn results_decoder() -> Decoder(List(TokenResult)) {
  decode.at(["results"], decode.list(result_decoder()))
}

fn result_decoder() -> Decoder(TokenResult) {
  use conn <- decode.field("connection_id", voice_key.decoder())
  use error_code <- decode.optional_field(
    "error",
    None,
    decode.optional(decode.string),
  )
  use fluxer_voice <- decode.optional_field(
    "fluxer_voice",
    False,
    decode.one_of(decode.bool, [decode.success(False)]),
  )
  case error_code, fluxer_voice {
    Some(reason), _ -> decode.success(TokenRefused(conn, reason))
    None, True ->
      decode.one_of(
        decode.map(token.listener_grant(), FluxerVoiceTokenGranted),
        [
          decode.success(TokenRefused(conn, "engine_unavailable")),
        ],
      )
    None, False -> {
      use token <- decode.field("token", decode.string)
      use endpoint <- decode.field("endpoint", decode.string)
      use room <- decode.optional_field("room", None, text())
      use shard <- decode.optional_field("shard", None, text())
      use region_id <- decode.optional_field("region_id", None, text())
      use server_id <- decode.optional_field("server_id", None, text())
      decode.success(TokenGranted(
        connection: conn,
        token:,
        endpoint:,
        room:,
        shard:,
        region_id:,
        server_id:,
      ))
    }
  }
}

fn text() -> Decoder(Option(String)) {
  decode.optional(decode.string)
  |> decode.map(fn(found) { option.then(found, stage_env.none_if_empty) })
}

pub fn tokens(
  run: Run,
  env: Env,
  channel: ChannelId,
  sent: List(ConnectionId),
  result: Result(List(TokenResult), Nil),
) -> Run {
  let aud = stage_env.audience(run, env, channel)
  let run =
    stage_env.put_audience(run, channel, Audience(..aud, tokens_sent_at: None))
  let run = case aud.queue {
    [] -> run
    _ -> flush_tokens(run, env, channel)
  }
  case result {
    Error(Nil) -> {
      release_ungranted(aud, env, channel, sent)
      list.fold(sent, run, fn(acc, conn) {
        refuse(acc, env, channel, conn, error.VoiceTokenFailed)
      })
    }
    Ok(results) -> {
      let returned =
        list.map(results, fn(found) {
          case found {
            TokenGranted(connection:, ..) | TokenRefused(connection:, ..) ->
              connection
            FluxerVoiceTokenGranted(grant) -> grant.connection_id
          }
        })
      let run =
        list.fold(results, run, fn(acc, found) {
          case found {
            TokenGranted(..) | FluxerVoiceTokenGranted(..) ->
              granted(acc, env, channel, found)
            TokenRefused(connection:, reason:) ->
              refuse(acc, env, channel, connection, refusal(reason))
          }
        })
      let returned = set.from_list(returned)
      let missing =
        list.filter(sent, fn(conn) { !set.contains(returned, conn) })
      release_ungranted(aud, env, channel, missing)
      list.fold(missing, run, fn(acc, conn) {
        refuse(acc, env, channel, conn, error.VoiceTokenFailed)
      })
    }
  }
}

fn release_ungranted(
  aud: Audience,
  env: Env,
  channel: ChannelId,
  sent: List(ConnectionId),
) -> Nil {
  sent
  |> list.filter_map(fn(conn) {
    case dict.get(aud.listeners, conn) {
      Ok(found) if found.phase == Queued -> Ok(found)
      _ -> Error(Nil)
    }
  })
  |> spawn_disconnect(env, channel, _)
}

fn refusal(reason: String) -> GatewayError {
  case reason {
    "stage_full" -> error.VoiceStageFull
    "engine_unavailable" -> error.VoiceEngineUnavailable
    "engine_unsupported" -> error.VoiceEngineUnsupported
    "channel_full" -> error.VoiceStageFull
    "ACCOUNT_VERIFICATION_REQUIRED" -> error.VoiceAccountVerificationRequired
    "verification_required" -> error.VoiceAccountVerificationRequired
    "NSFW_CONTENT_AGE_RESTRICTED" | "age_restricted" -> error.VoiceAgeRestricted
    "UNCLAIMED_ACCOUNT_CANNOT_JOIN_VOICE_CHANNELS" | "unclaimed" ->
      error.VoiceUnclaimedAccount
    _ -> error.VoiceTokenFailed
  }
}

fn refuse(
  run: Run,
  env: Env,
  channel: ChannelId,
  conn: ConnectionId,
  reason: GatewayError,
) -> Run {
  let aud = stage_env.audience(run, env, channel)
  case dict.get(aud.listeners, conn) {
    Ok(found) if found.phase == Queued -> {
      let #(aud, _) = model.drop_listener(aud, conn)
      run
      |> stage_env.put_audience(channel, aud)
      |> release_moved(env, conn)
      |> reject(found.session, reason)
    }
    Ok(found) ->
      case set.contains(aud.requested, found.user) {
        True ->
          run
          |> stage_env.put_audience(
            channel,
            Audience(..aud, requested: set.delete(aud.requested, found.user)),
          )
          |> reject(found.session, reason)
        False -> run
      }
    Error(Nil) -> run
  }
}

fn granted(run: Run, env: Env, channel: ChannelId, found: TokenResult) -> Run {
  case found {
    TokenRefused(..) -> run
    TokenGranted(
      connection:,
      token:,
      endpoint:,
      room:,
      shard:,
      region_id:,
      server_id:,
    ) ->
      issue(
        run,
        env,
        channel,
        connection,
        fn(current) {
          Listener(
            ..current,
            room: option.or(room, current.room),
            shard:,
            region_id: option.or(region_id, current.region_id),
            server_id: option.or(server_id, current.server_id),
            fluxer_voice: False,
          )
        },
        wire.server_update(
          env.guild,
          channel,
          connection,
          token,
          endpoint,
          room,
          shard,
        ),
      )
    FluxerVoiceTokenGranted(grant) ->
      issue(
        run,
        env,
        channel,
        grant.connection_id,
        fn(current) {
          Listener(
            ..current,
            room: None,
            shard: None,
            region_id: Some(grant.region_id),
            server_id: grant.server_id,
            fluxer_voice: True,
          )
        },
        engine.server_update(grant, channel, Some(env.guild)),
      )
  }
}

fn issue(
  run: Run,
  env: Env,
  channel: ChannelId,
  connection: ConnectionId,
  routed: fn(Listener) -> Listener,
  payload: RawJson,
) -> Run {
  let aud = stage_env.audience(run, env, channel)
  case dict.get(aud.listeners, connection) {
    Error(Nil) -> run
    Ok(current) -> {
      let first = current.phase == Queued
      let next =
        Listener(..routed(current), phase: case current.phase {
          Queued -> Issued(env.now_ms + settings.pending_ttl_ms())
          other -> other
        })
      let aud =
        Audience(
          ..model.put_listener(aud, next),
          requested: set.delete(aud.requested, current.user),
        )
        |> model.granted_on(next.fluxer_voice)
      let server = Send([current.session], "VOICE_SERVER_UPDATE", payload)
      let run = stage_env.put_audience(run, channel, aud)
      case first, next.fluxer_voice || env.stage_states(current.session) {
        True, True ->
          run
          |> dirty.publish(env, channel, next, True)
          |> stage_env.emit(server)
          |> watch.listener_joined(env, channel, next.session, next.user)
        True, False ->
          run
          |> stage_env.emit(server)
          |> dirty.publish(env, channel, next, True)
          |> watch.listener_joined(env, channel, next.session, next.user)
        False, _ -> stage_env.emit(run, server)
      }
    }
  }
}

pub fn leave(
  run: Run,
  env: Env,
  channel: ChannelId,
  found: Listener,
  force: Bool,
  departure: model.Departure,
) -> Run {
  case force {
    True -> spawn_disconnect(env, channel, [found])
    False -> Nil
  }
  let run =
    stage_env.map(run, model.settle_regrant(_, found.connection))
    |> release_moved(env, found.connection)
  let aud = stage_env.audience(run, env, channel)
  let #(aud, removed) = model.drop_listener(aud, found.connection)
  let aud = case departure, found.request {
    model.Departed, _ | model.MovedToVoice, _ ->
      Audience(..aud, recent: dict.delete(aud.recent, found.user))
    model.Dropped, NoRequest -> aud
    model.Dropped, request ->
      Audience(
        ..aud,
        recent: dict.insert(
          aud.recent,
          found.user,
          Recent(
            request:,
            shard: found.shard,
            left_at: env.now_ms,
            instance: model.instance_id(run.state, channel),
          ),
        ),
      )
  }
  case removed {
    None -> run
    Some(old) ->
      run
      |> stage_env.put_audience(channel, aud)
      |> departed(env, channel, old, departure)
      |> dirty.changed(env, channel, Some(old), None)
      |> moderator_left(env, channel, old)
  }
}

fn departed(
  run: Run,
  env: Env,
  channel: ChannelId,
  old: Listener,
  departure: model.Departure,
) -> Run {
  case departure {
    model.MovedToVoice ->
      run
      |> dirty.retract(env, channel, old)
      |> watch.listener_left(env, channel, old.session, old.user)
      |> dirty.forget(old.connection)
    model.Departed | model.Dropped ->
      run
      |> dirty.publish(env, channel, old, False)
      |> watch.listener_left(env, channel, old.session, old.user)
      |> dirty.queue_remove(env, old.user, old.connection)
  }
}

fn moderator_left(
  run: Run,
  env: Env,
  channel: ChannelId,
  old: Listener,
) -> Run {
  case old.moderator {
    True -> stage_env.moderator_presence(run, env, channel)
    False -> run
  }
}

pub fn spawn_disconnect(
  env: Env,
  channel: ChannelId,
  targets: List(Listener),
) -> Nil {
  spawn_removals(env, channel, targets, removal, [])
}

fn spawn_removals(
  env: Env,
  channel: ChannelId,
  targets: List(Listener),
  encode: fn(Listener) -> Json,
  reason: List(#(String, Json)),
) -> Nil {
  let guild = env.guild
  targets
  |> list.sized_chunk(remove_chunk)
  |> list.each(fn(chunk) {
    let fields = [
      #("guild_id", id.guild_json(guild)),
      #("channel_id", id.channel_json(channel)),
      #("listeners", json.array(chunk, encode)),
      ..reason
    ]
    process.spawn_unlinked(fn() { send_removal(fields, remove_attempts) })
  })
}

pub fn take_moved(
  run: Run,
  connection: ConnectionId,
) -> #(Run, List(MovedRoom)) {
  let #(state, found) = model.take_moved(run.state, connection)
  #(
    stage_env.Run(..run, state:),
    option.map(found, fn(value) { value.rooms }) |> option.unwrap([]),
  )
}

pub fn record_move(
  run: Run,
  env: Env,
  user: UserId,
  connection: ConnectionId,
  target: ChannelId,
  rooms: List(MovedRoom),
) -> Run {
  case
    list.filter(rooms, fn(room) { model.moved_room_channel(room) != target })
  {
    [] -> run
    left ->
      stage_env.map(run, model.put_moved(
        _,
        connection,
        MovedFrom(user, env.now_ms, left),
      ))
  }
}

pub fn arm_move(run: Run, env: Env, connection: ConnectionId) -> Run {
  case dict.get(run.state.moved, connection) {
    Ok(found) -> {
      env.notify_after(
        MoveGrace(connection, found.at),
        durations.voice().move_source_grace_ms,
      )
      run
    }
    Error(Nil) -> run
  }
}

pub fn rearm_moves(state: model.StageState, env: Env) -> Nil {
  dict.each(state.moved, fn(connection, found) {
    env.notify_after(
      MoveGrace(connection, found.at),
      int.max(0, found.at + durations.voice().move_source_grace_ms - env.now_ms),
    )
  })
}

pub fn arrived(
  run: Run,
  env: Env,
  channel: ChannelId,
  connection: ConnectionId,
) -> Run {
  let #(state, found) = model.take_moved(run.state, connection)
  case found {
    None -> run
    Some(value) -> {
      evict_moved(
        env,
        connection,
        MovedFrom(
          ..value,
          rooms: list.filter(value.rooms, fn(room) {
            model.moved_room_channel(room) != channel
          }),
        ),
        True,
      )
      stage_env.Run(..run, state:)
    }
  }
}

pub fn move_grace(
  run: Run,
  env: Env,
  connection: ConnectionId,
  at: Int,
) -> Run {
  case dict.get(run.state.moved, connection) {
    Ok(found) if found.at == at -> {
      let #(state, _) = model.take_moved(run.state, connection)
      evict_moved(env, connection, found, True)
      stage_env.Run(..run, state:)
    }
    _ -> run
  }
}

fn release_moved(run: Run, env: Env, connection: ConnectionId) -> Run {
  let #(state, found) = model.take_moved(run.state, connection)
  case found {
    None -> run
    Some(value) -> {
      evict_moved(env, connection, value, False)
      stage_env.Run(..run, state:)
    }
  }
}

fn evict_moved(
  env: Env,
  connection: ConnectionId,
  found: MovedFrom,
  moved: Bool,
) -> Nil {
  let reason = case moved {
    True -> [#("reason", json.string(guild_state.moved_reason))]
    False -> []
  }
  list.each(found.rooms, fn(room) {
    case room {
      ListenerRoom(channel:, listener:) ->
        spawn_removals(env, channel, [listener], bound_removal, reason)
      VoiceRoom(channel:, nonce:) ->
        guild_state.spawn_evict_sources(
          env.guild,
          found.user,
          [guild_state.Source(channel:, connection_id: connection, nonce:)],
          moved,
        )
    }
  })
}

fn send_removal(fields: List(#(String, Json)), attempts: Int) -> Nil {
  case token.api_send("stage_listeners_remove", fields), attempts > 1 {
    Ok(_), _ | Error(_), False -> Nil
    Error(_), True -> {
      process.sleep(remove_retry_ms)
      send_removal(fields, attempts - 1)
    }
  }
}

fn removal(value: Listener) -> Json {
  json.object(removal_fields(value))
}

fn bound_removal(value: Listener) -> Json {
  json.object([
    #("token_nonce", json.string(value.nonce)),
    ..removal_fields(value)
  ])
}

fn removal_fields(value: Listener) -> List(#(String, Json)) {
  [
    #("user_id", id.user_json(value.user)),
    #("connection_id", voice_key.connection_json(value.connection)),
    #("room", json.nullable(value.room, json.string)),
    #("region_id", json.nullable(value.region_id, json.string)),
    #("server_id", json.nullable(value.server_id, json.string)),
  ]
}

pub fn sweep_recent(aud: Audience, now: Int) -> Audience {
  Audience(
    ..aud,
    recent: dict.filter(aud.recent, fn(_, recent) {
      now - recent.left_at < recent_ttl_ms
    }),
  )
}

fn bypasses_capacity(granted: permissions.Permissions) -> Bool {
  permissions.has(granted, permissions.MoveMembers)
  || permissions.is_stage_moderator(granted)
}
