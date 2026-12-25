// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/api/client as api
import fluxer_gateway/config/rollout
import fluxer_gateway/core/channel as core_channel
import fluxer_gateway/core/clock
import fluxer_gateway/core/error.{type RpcError}
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/json_tree.{type JsonTree}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/stage_event
import fluxer_gateway/core/voice_key
import fluxer_gateway/core/voice_state as core_voice_state
import fluxer_gateway/voice/connection
import fluxer_gateway/voice/engine as voice_engine
import fluxer_gateway/voice/entry
import fluxer_gateway/voice/geo
import fluxer_gateway/voice/guild_rpc
import fluxer_gateway/voice/guild_state.{type StageCall, type Update}
import fluxer_gateway/voice/permission_sync
import fluxer_gateway/voice/stage/audience_list
import fluxer_gateway/voice/stage/dirty
import fluxer_gateway/voice/stage/env.{
  type Effect, type Env, type Msg, type Run, Loaded, ToViewers, Tokens, Woke,
} as stage_env
import fluxer_gateway/voice/stage/fifo
import fluxer_gateway/voice/stage/flush
import fluxer_gateway/voice/stage/join
import fluxer_gateway/voice/stage/model.{
  type Counts, type Listener, type StageState, Audience, Listener, Queued,
  StageState,
}
import fluxer_gateway/voice/stage/settings
import fluxer_gateway/voice/stage/speaker
import fluxer_gateway/voice/stage/sync
import fluxer_gateway/voice/stage/transition
import fluxer_gateway/voice/stage/watch
import fluxer_gateway/voice/stage/wire
import fluxer_gateway/voice/token
import gleam/bool
import gleam/dict
import gleam/dynamic/decode
import gleam/erlang/process
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/order
import gleam/result
import gleam/set

pub type Outcome {
  Outcome(state: StageState, effects: List(Effect))
}

fn finish(run: Run, env: Env) -> Outcome {
  let run = flush.rearm(run, env)
  Outcome(run.state, stage_env.effects(run))
}

pub fn route_update(
  state: StageState,
  env: Env,
  update: Update,
) -> Result(Outcome, Nil) {
  join.route(stage_env.start(state), env, update)
  |> result.map(finish(_, env))
}

pub fn handle_call(
  state: StageState,
  env: Env,
  call: StageCall,
) -> #(Outcome, Result(Json, RpcError)) {
  let run = stage_env.start(state)
  let #(run, reply) = case call {
    guild_state.InstancePut(instance, actor, promote_actor, update_only) -> {
      let #(run, reply) =
        transition.instance_put(
          run,
          env,
          instance,
          actor,
          promote_actor,
          update_only,
        )
      let run =
        dict.fold(run.state.audiences, run, fn(acc, channel, _) {
          dirty.flush_counts_soon(acc, env, channel)
        })
      #(run, reply)
    }
    guild_state.InstanceRemove(channel, instance_id, reason, disconnect_all) ->
      transition.instance_remove(
        run,
        env,
        channel,
        instance_id,
        reason,
        disconnect_all,
      )
    guild_state.StageUpdate(
      channel:,
      target:,
      actor:,
      suppress:,
      request:,
      actor_can_mute:,
      actor_can_request:,
      actor_is_moderator: _,
      target_is_bot:,
    ) -> {
      let #(run, reply) =
        transition.update(
          run,
          env,
          transition.Ask(
            channel:,
            target:,
            actor:,
            suppress:,
            request:,
            actor_can_mute:,
            actor_can_request:,
            target_is_bot:,
          ),
        )
      #(
        run
          |> dirty.flush_list_soon(env, channel)
          |> dirty.flush_moderators_soon(env, channel)
          |> dirty.flush_counts_soon(env, channel),
        reply,
      )
    }
    guild_state.ConfirmJoins(seen) -> sync.confirm(run, env, seen)
    guild_state.LeftBatch(seen) -> sync.left(run, env, seen)
    guild_state.ReissueListeners(channel:, server_id:, limit:) -> {
      let #(run, reissued) =
        join.reissue_from(run, env, channel, server_id, limit)
      #(run, Ok(json.object([#("reissued", json.int(reissued))])))
    }
    guild_state.SpeakerStates(channel) -> #(
      run,
      Ok(
        json.object([
          #(
            "voice_states",
            json.preprocessed_array(speaker_states(env, channel)),
          ),
        ]),
      ),
    )
  }
  #(finish(run, env), reply)
}

pub fn handle_msg(state: StageState, env: Env, msg: Msg) -> Outcome {
  let run = stage_env.start(state)
  let run = case msg {
    Woke(wake) -> {
      let run =
        stage_env.map(run, fn(state) {
          StageState(..state, armed: set.delete(state.armed, wake))
        })
      case wake {
        model.TokenFlush(channel) -> join.flush_tokens(run, env, channel)
        model.DeferredFlush(channel) -> join.flush_deferred(run, env, channel)
        model.PersistFlush -> sync.flush_persist(run, env)
        model.CountsFlush -> flush.counts(run, env)
        model.ListFlush -> audience_list.flush(run, env)
        model.ModeratorFlush -> flush.moderators(run, env)
        model.IdleTick -> flush.idle(run, env)
        model.ModeratorGrace(channel) ->
          flush.moderator_grace(run, env, channel)
        model.DisconnectWave -> transition.run_wave(run, env)
      }
    }
    Tokens(channel, sent, result) ->
      join.tokens(run, env, channel, sent, result)
    stage_env.Reissued(channel, moves, result) ->
      join.reissued(run, env, channel, moves, result)
    Loaded(result) -> loaded(run, env, result)
    stage_env.Stale(instances) ->
      list.fold(instances, run, fn(acc, pair) {
        transition.instance_remove(
          acc,
          env,
          pair.0,
          Some(pair.1),
          guild_state.AutoClosed,
          False,
        ).0
      })
    stage_env.Orphaned(session) -> drop_orphans(run, env, session)
    stage_env.MoveGrace(connection, at) ->
      join.move_grace(run, env, connection, at)
  }
  finish(run, env)
}

pub fn session_closed(state: StageState, env: Env, session: String) -> Outcome {
  case bound_to(state, session) {
    [] -> Nil
    _ -> env.notify_after(stage_env.Orphaned(session), orphan_grace_ms())
  }
  Outcome(state, [])
}

fn drop_orphans(run: Run, env: Env, session: String) -> Run {
  case env.session_alive(session) {
    True -> run
    False ->
      list.fold(bound_to(run.state, session), run, fn(acc, pair) {
        join.leave(acc, env, pair.0, pair.1, True, model.Dropped)
      })
  }
}

fn bound_to(
  state: StageState,
  session: String,
) -> List(#(ChannelId, Listener)) {
  listeners(state) |> list.filter(fn(pair) { { pair.1 }.session == session })
}

fn orphan_grace_ms() -> Int {
  connection.orphan_grace_ms()
}

fn watch_orphans(state: StageState, env: Env) -> Nil {
  listeners(state)
  |> list.map(fn(pair) { { pair.1 }.session })
  |> list.unique
  |> list.filter(fn(session) { !env.session_alive(session) })
  |> list.each(fn(session) {
    env.notify_after(stage_env.Orphaned(session), orphan_grace_ms())
  })
}

pub fn lazy_request(
  state: StageState,
  env: Env,
  session: String,
  user: UserId,
  data: JsonTree,
) -> Option(Outcome) {
  let guild = id.guild_id_to_int(env.guild)
  case
    env.stage_states(session),
    audience_list.parse(data, guild),
    watch.parse(data, guild)
  {
    True, _, _ | False, Error(Nil), Error(Nil) -> None
    False, wanted, watched -> {
      let run = stage_env.start(state)
      let run = case watched {
        Ok(channels) -> watch.set_watch(run, env, session, user, channels)
        Error(Nil) -> run
      }
      let run = case wanted {
        Ok(found) -> audience_list.subscribe(run, env, session, user, found)
        Error(Nil) -> run
      }
      Some(finish(run, env))
    }
  }
}

pub fn move_member(
  state: StageState,
  env: Env,
  user: UserId,
  moderator: UserId,
  target: Option(ChannelId),
  conn: Option(voice_key.ConnectionId),
) -> Option(#(Outcome, Json)) {
  let run = stage_env.start(state)
  let selected =
    model.listener_of_user(state, user)
    |> list.filter(fn(pair) {
      case conn {
        Some(wanted) -> { pair.1 }.connection == wanted
        None -> True
      }
    })
  let into_stage = case target {
    Some(channel) -> stage_env.is_stage_channel(env, channel)
    None -> False
  }
  case selected, target {
    [_, ..], None ->
      list.fold(selected, run, fn(acc, pair) {
        join.leave(acc, env, pair.0, pair.1, True, model.Departed)
      })
      |> moved
      |> Some
    [_, ..], Some(channel) if into_stage ->
      case stage_env.can_join(env, moderator, channel) {
        False -> Some(#(run, failure("moderator_missing_connect")))
        True -> {
          let sessions = list.map(selected, fn(pair) { { pair.1 }.session })
          let minor = list.any(selected, fn(pair) { { pair.1 }.minor })
          let fluxer_voice =
            list.any(selected, fn(pair) { { pair.1 }.fluxer_voice })
          case
            move_refusal(run, env, user, channel, sessions, minor, fluxer_voice)
          {
            Some(reason) -> Some(#(run, failure(reason)))
            None ->
              place_listeners(run, env, channel, selected) |> moved |> Some
          }
        }
      }
    [_, ..], Some(channel) ->
      Some(listeners_into_voice(run, env, user, moderator, channel, selected))
    [], Some(channel) if into_stage ->
      case
        stage_env.can_join(env, moderator, channel),
        entries_to_move(env, user, conn)
      {
        False, _ -> Some(#(run, failure("moderator_missing_connect")))
        True, [] -> None
        True, entries -> {
          let sessions =
            list.map(entries, fn(found) {
              option.unwrap(entry.session_id(found), "")
            })
          case
            move_refusal(
              run,
              env,
              user,
              channel,
              sessions,
              list.any(entries, entry.is_minor),
              list.any(entries, entry.is_fluxer_voice),
            )
          {
            Some(reason) -> Some(#(run, failure(reason)))
            None ->
              place_entries(run, env, user, channel, entries) |> moved |> Some
          }
        }
      }
    _, _ -> None
  }
  |> option.map(fn(pair) { #(finish(pair.0, env), pair.1) })
}

fn place_listeners(
  run: Run,
  env: Env,
  channel: ChannelId,
  selected: List(#(ChannelId, Listener)),
) -> Run {
  list.fold(selected, run, fn(acc, pair) {
    let #(from, found) = pair
    case from == channel {
      True -> acc
      False -> {
        let #(acc, taken) = join.take_moved(acc, found.connection)
        acc
        |> join.leave(env, from, found, !found.fluxer_voice, model.Departed)
        |> join.record_move(
          env,
          found.user,
          found.connection,
          channel,
          left_rooms(from, found, taken),
        )
        |> join.place(
          env,
          channel,
          found.user,
          found.session,
          found.geo,
          found.self_deaf,
          found.is_mobile,
          found.client,
          found.minor,
          0,
          Some(found.connection),
        )
        |> join.arm_move(env, found.connection)
      }
    }
  })
}

fn left_rooms(
  from: ChannelId,
  found: Listener,
  taken: List(model.MovedRoom),
) -> List(model.MovedRoom) {
  case found.fluxer_voice {
    True -> [model.ListenerRoom(from, found), ..taken]
    False -> taken
  }
}

fn voice_sources(
  connection: voice_key.ConnectionId,
  target: ChannelId,
  rooms: List(model.MovedRoom),
) -> List(guild_state.Source) {
  rooms
  |> list.filter(fn(room) { model.moved_room_channel(room) != target })
  |> list.map(fn(room) {
    case room {
      model.ListenerRoom(channel:, listener:) ->
        guild_state.Source(
          channel:,
          connection_id: connection,
          nonce: Some(listener.nonce),
        )
      model.VoiceRoom(channel:, nonce:) ->
        guild_state.Source(channel:, connection_id: connection, nonce:)
    }
  })
}

fn listeners_into_voice(
  run: Run,
  env: Env,
  user: UserId,
  moderator: UserId,
  channel: ChannelId,
  selected: List(#(ChannelId, Listener)),
) -> #(Run, Json) {
  let checked = {
    use Nil <- result.try(guild_rpc.target_refusal(env.channel(channel)))
    use <- bool.guard(
      !stage_env.can_join(env, moderator, channel),
      Error(error.VoiceModeratorMissingConnect),
    )
    use <- bool.guard(
      list.any(selected, fn(pair) {
        stage_env.minor_refused(
          env,
          user,
          channel,
          { pair.1 }.minor,
          { pair.1 }.fluxer_voice,
        )
      }),
      Error(error.VoiceAgeRestricted),
    )
    env.voice_admission(
      user,
      channel,
      list.map(selected, fn(pair) { speaker.voice_capable(pair.1) }),
    )
  }
  case checked {
    Error(reason) -> #(run, failure(guild_rpc.reason_text(reason)))
    Ok(Nil) ->
      list.fold(selected, run, fn(acc, pair) {
        let #(from, found) = pair
        let #(acc, taken) = join.take_moved(acc, found.connection)
        let sources =
          voice_sources(
            found.connection,
            channel,
            left_rooms(from, found, taken),
          )
        acc
        |> join.leave(env, from, found, False, model.MovedToVoice)
        |> stage_env.emit(
          stage_env.OnVoice(fn(step, ctx) {
            speaker.move_into_voice(step, ctx, found, from, channel, sources)
          }),
        )
      })
      |> moved
  }
}

fn place_entries(
  run: Run,
  env: Env,
  user: UserId,
  channel: ChannelId,
  entries: List(entry.Entry),
) -> Run {
  list.fold(entries, run, fn(acc, found) {
    let session = option.unwrap(entry.session_id(found), "")
    let connection = entry.connection_id(found)
    let #(acc, taken) = join.take_moved(acc, connection)
    let rooms = case entry.is_fluxer_voice(found), entry.channel(found) {
      True, Some(from) -> [
        model.VoiceRoom(from, env.entry_nonce(found)),
        ..taken
      ]
      _, _ -> taken
    }
    acc
    |> stage_env.emit(
      stage_env.OnVoice(fn(step, ctx) { speaker.release(step, ctx, connection) }),
    )
    |> join.record_move(env, user, connection, channel, rooms)
    |> join.place(
      env,
      channel,
      user,
      session,
      geo.unknown(),
      entry.has(found, core_voice_state.SelfDeaf),
      entry.has(found, core_voice_state.IsMobile),
      voice_engine.entry_client(found),
      entry.is_minor(found),
      0,
      Some(connection),
    )
    |> join.arm_move(env, connection)
  })
}

fn access_refusal(env: Env, sessions: List(String)) -> Option(String) {
  case stage_env.available(env), list.all(sessions, env.capable) {
    False, _ -> Some("stage_channels_unavailable")
    True, False -> Some("stage_client_unsupported")
    True, True -> None
  }
}

const age_restricted = "voice_age_restricted"

fn move_refusal(
  run: Run,
  env: Env,
  user: UserId,
  channel: ChannelId,
  sessions: List(String),
  marked: Bool,
  fluxer_voice: Bool,
) -> Option(String) {
  case
    access_refusal(env, sessions),
    stage_env.minor_refused(env, user, channel, marked, fluxer_voice)
  {
    Some(reason), _ -> Some(reason)
    None, True -> Some(age_restricted)
    None, False ->
      case join.move_capacity(run, env, user, channel) {
        Ok(Nil) -> None
        Error(_) -> Some("stage_full")
      }
  }
}

fn moved(run: Run) -> #(Run, Json) {
  #(run, json.object([#("success", json.bool(True))]))
}

fn failure(reason: String) -> Json {
  json.object([#("success", json.bool(False)), #("error", json.string(reason))])
}

fn entries_to_move(
  env: Env,
  user: UserId,
  conn: Option(voice_key.ConnectionId),
) -> List(entry.Entry) {
  env.entries_of(user)
  |> list.filter(fn(found) {
    case conn {
      Some(wanted) -> entry.connection_id(found) == wanted
      None -> True
    }
  })
}

pub fn member_voice(
  state: StageState,
  env: Env,
  user: UserId,
  mute: Bool,
  deaf: Bool,
) -> Outcome {
  model.listener_of_user(state, user)
  |> list.fold(stage_env.start(state), fn(acc, pair) {
    let #(channel, found) = pair
    case found.mute == mute && found.deaf == deaf {
      True -> acc
      False -> {
        permission_sync.enqueue_stage(
          env.guild,
          channel,
          user,
          permission_sync.StageTarget(
            connection: found.connection,
            room: found.room,
            region_id: found.region_id,
            server_id: found.server_id,
          ),
          mute,
          deaf,
          token.Permissions(
            can_speak: False,
            can_stream: False,
            can_video: False,
          ),
          permission_sync.Audience,
        )
        let next = Listener(..found, mute:, deaf:, version: found.version + 1)
        let aud = stage_env.audience(acc, env, channel)
        let acc =
          acc
          |> stage_env.put_audience(channel, model.put_listener(aud, next))
          |> dirty.publish(env, channel, next, True)
          |> dirty.queue_upsert(env, channel, next.connection)
          |> dirty.changed(env, channel, Some(found), Some(next))
        case found.deaf == deaf, found.phase, found.fluxer_voice {
          False, model.Issued(_), False -> join.reissue(acc, env, channel, next)
          _, _, _ -> acc
        }
      }
    }
  })
  |> finish(env)
}

pub fn speakers_changed(state: StageState, env: Env) -> Outcome {
  stage_env.start(state)
  |> dirty.touch_counts(env)
  |> stage_env.moderator_presences(env)
  |> finish(env)
}

pub fn channel_deleted(
  state: StageState,
  env: Env,
  channel: ChannelId,
) -> Outcome {
  let #(run, _) =
    transition.instance_remove(
      stage_env.start(state),
      env,
      channel,
      None,
      guild_state.ChannelDeleted,
      False,
    )
  finish(run, env)
}

pub type Scope {
  AllListeners
  FluxerVoiceOnly
  Users(List(UserId))
  Channels(List(ChannelId))
}

pub fn revalidate(state: StageState, env: Env, scope: Scope) -> Outcome {
  stage_env.start(state)
  |> recheck_scope(env, scope)
  |> finish(env)
}

fn recheck_scope(run: Run, env: Env, scope: Scope) -> Run {
  let state = run.state
  let run = case scope {
    AllListeners ->
      dict.fold(state.audiences, run, fn(acc, channel, aud) {
        recheck_all(acc, env, channel, aud)
      })
    FluxerVoiceOnly ->
      dict.fold(state.audiences, run, fn(acc, channel, aud) {
        dict.fold(aud.listeners, acc, fn(acc, _, found) {
          case found.fluxer_voice {
            True -> recheck(acc, env, channel, found)
            False -> acc
          }
        })
      })
    Channels(changed) -> {
      let changed = set.from_list(changed)
      dict.fold(state.audiences, run, fn(acc, channel, aud) {
        case affected(env, changed, channel) {
          True -> recheck_all(acc, env, channel, aud)
          False -> acc
        }
      })
    }
    Users(users) -> {
      let wanted = set.from_list(users)
      dict.fold(state.audiences, run, fn(acc, channel, aud) {
        recheck_users(acc, env, channel, aud, wanted)
      })
    }
  }
  let speaker_wanted = case scope {
    Users(users) -> {
      let wanted = set.from_list(users)
      fn(_channel, found) { set.contains(wanted, entry.user(found)) }
    }
    Channels(changed) -> {
      let changed = set.from_list(changed)
      fn(channel, _found) { affected(env, changed, channel) }
    }
    FluxerVoiceOnly -> fn(_channel, found) { entry.is_fluxer_voice(found) }
    AllListeners -> fn(_channel, _found) { True }
  }
  let run =
    list.fold(stage_channels(env, state), run, fn(acc, channel) {
      env.speakers(channel)
      |> list.filter(fn(found) {
        speaker_wanted(channel, found)
        && stage_env.is_timed_out(env, entry.user(found))
      })
      |> list.fold(acc, fn(acc, found) {
        transition.demote(acc, env, channel, found)
      })
    })
  run
}

fn affected(env: Env, changed: set.Set(ChannelId), channel: ChannelId) -> Bool {
  set.contains(changed, channel)
  || case env.channel(channel) |> option.then(core_channel.parent) {
    Some(parent) -> set.contains(changed, parent)
    None -> False
  }
}

fn recheck_all(
  run: Run,
  env: Env,
  channel: ChannelId,
  aud: model.Audience,
) -> Run {
  dict.fold(aud.listeners, run, fn(acc, _, found) {
    recheck(acc, env, channel, found)
  })
}

fn recheck_users(
  run: Run,
  env: Env,
  channel: ChannelId,
  aud: model.Audience,
  wanted: set.Set(UserId),
) -> Run {
  case set.size(wanted) < dict.size(aud.listeners) {
    True ->
      set.fold(wanted, run, fn(acc, user) {
        case
          dict.get(aud.by_user, user)
          |> result.try(dict.get(aud.listeners, _))
        {
          Ok(found) -> recheck(acc, env, channel, found)
          Error(Nil) -> acc
        }
      })
    False ->
      dict.fold(aud.listeners, run, fn(acc, _, found) {
        case set.contains(wanted, found.user) {
          True -> recheck(acc, env, channel, found)
          False -> acc
        }
      })
  }
}

fn stage_channels(env: Env, state: StageState) -> List(ChannelId) {
  list.append(dict.keys(state.instances), dict.keys(state.audiences))
  |> list.unique
  |> list.filter(stage_env.is_stage_channel(env, _))
}

fn recheck(run: Run, env: Env, channel: ChannelId, found: Listener) -> Run {
  case
    env.member(found.user),
    stage_env.is_stage_channel(env, channel)
    && stage_env.can_join(env, found.user, channel)
    && !stage_env.minor_refused(
      env,
      found.user,
      channel,
      found.minor,
      found.fluxer_voice,
    )
  {
    None, _ | _, False ->
      join.leave(run, env, channel, found, True, model.Departed)
    Some(_), True -> {
      let next =
        Listener(
          ..found,
          moderator: stage_env.is_moderator(env, found.user, channel),
          minor: stage_env.is_minor(env, found.user, found.minor),
        )
      let aud = stage_env.audience(run, env, channel)
      case next.moderator == found.moderator, next.minor == found.minor {
        True, True -> run
        True, False ->
          stage_env.put_audience(run, channel, model.put_listener(aud, next))
        False, _ ->
          run
          |> stage_env.put_audience(channel, model.put_listener(aud, next))
          |> dirty.touch_list(env, channel)
      }
    }
  }
}

pub fn reissue_channel(
  state: StageState,
  env: Env,
  channel: ChannelId,
) -> Outcome {
  let run = stage_env.start(state)
  let aud = stage_env.audience(run, env, channel)
  dict.values(aud.listeners)
  |> list.filter(fn(found) {
    model.in_origin(found) && !set.contains(aud.held, found.connection)
  })
  |> list.sort(fn(a, b) { int.compare(a.joined_at, b.joined_at) })
  |> list.map(fn(found) { found.connection })
  |> join.reissue_paced(run, env, channel, _)
  |> finish(env)
}

pub fn resume(state: StageState, env: Env) -> Outcome {
  watch_orphans(state, env)
  let run =
    stage_env.start(StageState(..state, armed: set.new(), loaded: True))
    |> recheck_scope(env, AllListeners)
  let run =
    dict.fold(run.state.audiences, run, fn(acc, channel, aud) {
      let queued =
        dict.values(aud.listeners)
        |> list.filter(fn(found) { found.phase == Queued })
        |> list.map(fn(found) { found.connection })
      let acc =
        stage_env.put_audience(
          acc,
          channel,
          model.rerank(
            Audience(
              ..aud,
              queue: queued,
              held: set.from_list(queued),
              deferred: fifo.new(),
              tokens_sent_at: None,
            ),
          ),
        )
        |> dirty.touch_list(env, channel)
      case queued {
        [] -> acc
        _ -> join.flush_tokens(acc, env, channel)
      }
    })
  let run = case state.wave {
    [] -> run
    _ -> stage_env.arm(run, env, model.DisconnectWave, 0)
  }
  let run = flush.rearm_grace(run, env)
  join.rearm_moves(run.state, env)
  let run = case dict.is_empty(state.upserts) && dict.is_empty(state.removes) {
    True -> run
    False -> sync.flush_persist(run, env)
  }
  let audiences = dict.values(state.audiences)
  let run = case audiences {
    [] -> run
    _ -> dirty.touch_counts(run, env)
  }
  let run = case list.any(audiences, fn(aud) { aud.list_dirty }) {
    True ->
      stage_env.arm(run, env, model.ListFlush, settings.audience_list_ms())
    False -> run
  }
  let run = case
    list.any(audiences, fn(aud) { !dict.is_empty(aud.moderator_dirty) })
  {
    True ->
      stage_env.arm(
        run,
        env,
        model.ModeratorFlush,
        settings.moderator_coalesce_ms(),
      )
    False -> run
  }
  finish(run, env)
}

pub fn load(env: Env) -> Nil {
  let notify = env.notify
  let fields = [
    #("guild_id", id.guild_json(env.guild)),
    #("collection", json.string("stage_instances")),
  ]
  process.spawn_unlinked(fn() {
    let deadline = clock.deadline_in(rollout.rpc_request_timeout_ms())
    let result =
      api.call("guild_collection", fields, deadline)
      |> result.replace_error(Nil)
      |> result.try(fn(data) {
        decode.run(
          data,
          decode.at(["stage_instances"], decode.list(decode.dynamic)),
        )
        |> result.replace_error(Nil)
      })
      |> result.map(
        list.map(_, fn(item) { json_tree.to_raw(json_tree.from_term(item)) }),
      )
    notify(Loaded(result))
  })
  Nil
}

fn loaded(run: Run, env: Env, result: Result(List(RawJson), Nil)) -> Run {
  let run = stage_env.map(run, fn(state) { StageState(..state, loaded: True) })
  case result {
    Error(Nil) -> run
    Ok(items) ->
      items
      |> list.filter_map(wire.instance_of)
      |> list.filter(fn(found) {
        stage_env.is_stage_channel(env, found.channel)
      })
      |> list.fold(run, fn(acc, found) {
        case model.instance(acc.state, found.channel) {
          Some(_) -> acc
          None -> {
            let aud = stage_env.audience(acc, env, found.channel)
            acc
            |> stage_env.map(fn(state) {
              StageState(
                ..state,
                instances: dict.insert(state.instances, found.channel, found),
              )
            })
            |> stage_env.put_audience(
              found.channel,
              Audience(..aud, last_speaker_at: env.now_ms),
            )
            |> stage_env.emit(ToViewers(
              found.channel,
              stage_event.instance_create,
              found.raw,
              False,
            ))
          }
        }
      })
  }
}

pub fn voice_state_of(
  state: StageState,
  env: Env,
  user: UserId,
) -> Option(Json) {
  model.listener_of_user(state, user)
  |> list.first
  |> option.from_result
  |> option.map(fn(pair) { wire.listener_external(env.guild, pair.0, pair.1) })
}

pub fn channel_states(
  state: StageState,
  env: Env,
  channel: ChannelId,
) -> List(Json) {
  let aud = model.audience(state, channel, env.now_ms)
  let listeners =
    dict.values(aud.listeners)
    |> list.map(fn(found) {
      json.object([
        #("connection_id", voice_key.connection_json(found.connection)),
        #("user_id", id.user_json(found.user)),
        #("channel_id", id.channel_json(channel)),
        #("region_id", json.nullable(found.region_id, json.string)),
        #("server_id", json.nullable(found.server_id, json.string)),
        #("room", json.nullable(found.room, json.string)),
        #("shard", json.nullable(found.shard, json.string)),
        #("stage_role", json.string("audience")),
        #("mute", json.bool(found.mute)),
        #("deaf", json.bool(found.deaf)),
        #("self_mute", json.bool(found.self_mute)),
        #("self_deaf", json.bool(found.self_deaf)),
        #("suppress", json.bool(True)),
      ])
    })
  list.append(speaker_states(env, channel), listeners)
}

fn speaker_states(env: Env, channel: ChannelId) -> List(Json) {
  env.speakers(channel)
  |> list.map(fn(found) {
    json.object([
      #("connection_id", voice_key.connection_json(entry.connection_id(found))),
      #("user_id", id.user_json(entry.user(found))),
      #("channel_id", id.channel_json(channel)),
      #("region_id", json.nullable(entry.region_id(found), json.string)),
      #("server_id", json.nullable(entry.server_id(found), json.string)),
      #("stage_role", json.string("speaker")),
      ..entry.mute_fields(found)
    ])
  })
}

pub fn passive_counts(
  state: StageState,
  env: Env,
) -> #(StageState, List(#(ChannelId, Counts))) {
  let #(run, changed) = flush.passive_counts(stage_env.start(state), env)
  #(run.state, changed)
}

pub fn snapshot_counts(
  state: StageState,
  env: Env,
  visible: fn(ChannelId) -> Bool,
) -> List(Json) {
  list.append(dict.keys(state.instances), dict.keys(state.audiences))
  |> list.unique
  |> list.filter(visible)
  |> list.map(fn(channel) {
    let aud = model.audience(state, channel, env.now_ms)
    wire.counts_entry(channel, flush.counts_of(env, channel, aud))
  })
}

pub fn snapshot_instances(
  state: StageState,
  visible: fn(ChannelId) -> Bool,
) -> List(RawJson) {
  dict.values(state.instances)
  |> list.filter(fn(found) { visible(found.channel) })
  |> list.map(fn(found) { found.raw })
}

pub fn snapshot_states(
  state: StageState,
  env: Env,
  user: UserId,
  visible: fn(ChannelId) -> Bool,
  watched: fn(ChannelId) -> Bool,
) -> List(Json) {
  dict.fold(state.audiences, [], fn(acc, channel, aud) {
    case visible(channel) {
      False -> acc
      True -> {
        let moderator =
          watched(channel) && stage_env.is_moderator(env, user, channel)
        let own =
          dict.get(aud.by_user, user)
          |> result.try(dict.get(aud.listeners, _))
          |> result.map(fn(found) { [found] })
          |> result.unwrap([])
        let requests = case moderator {
          True ->
            model.requesting(aud)
            |> list.filter(fn(found) { found.user != user })
          False -> []
        }
        list.append(own, requests)
        |> list.map(fn(found) {
          wire.listener_json(
            env.guild,
            Some(channel),
            found,
            env.member(found.user),
          )
        })
        |> list.append(acc)
      }
    }
  })
}

pub fn snapshot_audience(
  state: StageState,
  env: Env,
  user: UserId,
  visible: fn(ChannelId) -> Bool,
) -> List(Json) {
  dict.fold(state.audiences, [], fn(acc, channel, aud) {
    case visible(channel) {
      False -> acc
      True ->
        dict.values(aud.listeners)
        |> list.filter(fn(found) { found.phase != Queued || found.user == user })
        |> list.sort(fn(a, b) {
          int.compare(a.joined_at, b.joined_at)
          |> order.break_tie(int.compare(
            id.user_id_to_int(a.user),
            id.user_id_to_int(b.user),
          ))
        })
        |> list.map(fn(found) {
          wire.listener_json(
            env.guild,
            Some(channel),
            found,
            env.member(found.user),
          )
        })
        |> list.append(acc)
    }
  })
}

pub fn listener_count(state: StageState, channel: ChannelId) -> Int {
  case dict.get(state.audiences, channel) {
    Ok(aud) -> aud.confirmed
    Error(Nil) -> 0
  }
}

pub fn listeners(state: StageState) -> List(#(ChannelId, Listener)) {
  dict.fold(state.audiences, [], fn(acc, channel, aud) {
    list.append(
      list.map(dict.values(aud.listeners), fn(found) { #(channel, found) }),
      acc,
    )
  })
}
