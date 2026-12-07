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
import fluxer_gateway/voice/entry
import fluxer_gateway/voice/geo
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
import gleam/dict
import gleam/dynamic/decode
import gleam/erlang/process
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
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
  }
  finish(run, env)
}

pub fn lazy_request(
  state: StageState,
  env: Env,
  session: String,
  user: UserId,
  data: JsonTree,
) -> Option(Outcome) {
  let guild = id.guild_id_to_int(env.guild)
  case audience_list.parse(data, guild), watch.parse(data, guild) {
    Error(Nil), Error(Nil) -> None
    wanted, watched -> {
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
    [_, ..], Some(channel) ->
      case stage_env.can_join(env, moderator, channel), into_stage {
        False, _ -> Some(#(run, failure("moderator_missing_connect")))
        True, True ->
          case
            move_refusal(
              run,
              env,
              user,
              channel,
              list.map(selected, fn(pair) { { pair.1 }.session }),
            )
          {
            Some(reason) -> Some(#(run, failure(reason)))
            None ->
              list.fold(selected, run, fn(acc, pair) {
                let #(from, found) = pair
                case from == channel {
                  True -> acc
                  False ->
                    acc
                    |> join.leave(env, from, found, True, model.Departed)
                    |> join.place(
                      env,
                      channel,
                      found.user,
                      found.session,
                      found.geo,
                      found.self_deaf,
                      found.is_mobile,
                      0,
                      Some(found.connection),
                    )
                }
              })
              |> moved
              |> Some
          }
        True, False ->
          list.fold(selected, run, fn(acc, pair) {
            let #(from, found) = pair
            acc
            |> join.leave(env, from, found, False, model.Departed)
            |> stage_env.emit(
              stage_env.OnVoice(fn(step, ctx) {
                speaker.move_into_voice(step, ctx, found, channel)
              }),
            )
          })
          |> moved
          |> Some
      }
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
          case move_refusal(run, env, user, channel, sessions) {
            Some(reason) -> Some(#(run, failure(reason)))
            None ->
              list.fold(entries, run, fn(acc, found) {
                let session = option.unwrap(entry.session_id(found), "")
                acc
                |> stage_env.emit(
                  stage_env.OnVoice(fn(step, ctx) {
                    speaker.release(step, ctx, entry.connection_id(found))
                  }),
                )
                |> join.place(
                  env,
                  channel,
                  user,
                  session,
                  geo.unknown(),
                  entry.has(found, core_voice_state.SelfDeaf),
                  entry.has(found, core_voice_state.IsMobile),
                  0,
                  Some(entry.connection_id(found)),
                )
              })
              |> moved
              |> Some
          }
        }
      }
    _, _ -> None
  }
  |> option.map(fn(pair) { #(finish(pair.0, env), pair.1) })
}

fn access_refusal(env: Env, sessions: List(String)) -> Option(String) {
  case stage_env.available(env), list.all(sessions, env.capable) {
    False, _ -> Some("stage_channels_unavailable")
    True, False -> Some("stage_client_unsupported")
    True, True -> None
  }
}

fn move_refusal(
  run: Run,
  env: Env,
  user: UserId,
  channel: ChannelId,
  sessions: List(String),
) -> Option(String) {
  case access_refusal(env, sessions) {
    Some(reason) -> Some(reason)
    None ->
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
          |> dirty.send_own(env, Some(channel), next)
          |> dirty.queue_upsert(env, channel, next.connection)
          |> dirty.changed(env, channel, Some(found), Some(next))
        case found.deaf == deaf, found.phase {
          False, model.Issued(_) -> join.reissue(acc, env, channel, next)
          _, _ -> acc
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
  Users(List(UserId))
  Channels(List(ChannelId))
}

pub fn revalidate(state: StageState, env: Env, scope: Scope) -> Outcome {
  let run = stage_env.start(state)
  let run = case scope {
    AllListeners ->
      dict.fold(state.audiences, run, fn(acc, channel, aud) {
        recheck_all(acc, env, channel, aud)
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
        case set.size(wanted) < dict.size(aud.listeners) {
          True ->
            set.fold(wanted, acc, fn(acc, user) {
              case
                dict.get(aud.by_user, user)
                |> result.try(dict.get(aud.listeners, _))
              {
                Ok(found) -> recheck(acc, env, channel, found)
                Error(Nil) -> acc
              }
            })
          False ->
            dict.fold(aud.listeners, acc, fn(acc, _, found) {
              case set.contains(wanted, found.user) {
                True -> recheck(acc, env, channel, found)
                False -> acc
              }
            })
        }
      })
    }
  }
  let speaker_wanted = case scope {
    Users(users) -> {
      let wanted = set.from_list(users)
      fn(_channel, user) { set.contains(wanted, user) }
    }
    Channels(changed) -> {
      let changed = set.from_list(changed)
      fn(channel, _user) { affected(env, changed, channel) }
    }
    AllListeners -> fn(_channel, _user) { True }
  }
  let run =
    list.fold(stage_channels(env, state), run, fn(acc, channel) {
      env.speakers(channel)
      |> list.filter(fn(found) {
        speaker_wanted(channel, entry.user(found))
        && stage_env.is_timed_out(env, entry.user(found))
      })
      |> list.fold(acc, fn(acc, found) {
        transition.demote(acc, env, channel, found)
      })
    })
  finish(run, env)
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
  {
    None, _ | _, False ->
      join.leave(run, env, channel, found, True, model.Departed)
    Some(_), True -> {
      let moderator = stage_env.is_moderator(env, found.user, channel)
      case moderator == found.moderator {
        True -> run
        False -> {
          let next = Listener(..found, moderator:)
          let aud = stage_env.audience(run, env, channel)
          run
          |> stage_env.put_audience(channel, model.put_listener(aud, next))
          |> dirty.touch_list(env, channel)
        }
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
  let run = stage_env.start(StageState(..state, armed: set.new(), loaded: True))
  let run =
    dict.fold(state.audiences, run, fn(acc, channel, aud) {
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
