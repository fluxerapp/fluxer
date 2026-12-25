// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/error.{type RpcError}
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/stage_event
import fluxer_gateway/core/voice_key
import fluxer_gateway/core/voice_state
import fluxer_gateway/voice/engine
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/geo
import fluxer_gateway/voice/guild_state.{type RemoveReason, type RequestChange}
import fluxer_gateway/voice/stage/dirty
import fluxer_gateway/voice/stage/env.{type Env, type Run, OnVoice, ToViewers} as stage_env
import fluxer_gateway/voice/stage/join
import fluxer_gateway/voice/stage/model.{
  type Listener, Audience, Confirmed, IdleTick, Invited, Leaving, Listener,
  NoRequest, Queued, Raised, StageState,
}
import fluxer_gateway/voice/stage/settings
import fluxer_gateway/voice/stage/speaker
import fluxer_gateway/voice/stage/wire
import fluxer_gateway/voice/token
import gleam/dict
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set

pub type Transition {
  NoChange
  Raise
  Lower
  Invite
  Accept
  Decline
  Demote
  Promote
}

pub type Refusal {
  NotStage
  NotInChannel
  SpeakersFull
  QueueFull
  TimedOut
  NotLive
}

type Target {
  AsListener(Listener)
  AsSpeaker(Entry)
  Absent
}

pub type Ask {
  Ask(
    channel: ChannelId,
    target: UserId,
    actor: UserId,
    suppress: Option(Bool),
    request: RequestChange,
    actor_can_mute: Bool,
    actor_can_request: Bool,
    target_is_bot: Bool,
  )
}

fn name(transition: Transition) -> String {
  case transition {
    NoChange -> "none"
    Raise -> "raise"
    Lower -> "lower"
    Invite -> "invite"
    Accept -> "accept"
    Decline -> "decline"
    Demote -> "demote"
    Promote -> "promote"
  }
}

fn refusal(reason: Refusal) -> String {
  case reason {
    NotStage -> "not_stage"
    NotInChannel -> "not_in_channel"
    SpeakersFull -> "speakers_full"
    QueueFull -> "queue_full"
    TimedOut -> "timed_out"
    NotLive -> "not_live"
  }
}

pub fn failure(reason: String) -> Json {
  json.object([
    #("success", json.bool(False)),
    #("error", json.string(reason)),
  ])
}

pub fn update(run: Run, env: Env, ask: Ask) -> #(Run, Result(Json, RpcError)) {
  case stage_env.is_stage_channel(env, ask.channel) {
    False -> #(run, Ok(failure(refusal(NotStage))))
    True ->
      case decide(run, env, ask) {
        Error(reason) -> #(run, Ok(failure(refusal(reason))))
        Ok(#(run, transition)) -> #(
          run,
          Ok(
            json.object([
              #("success", json.bool(True)),
              #("transition", json.string(name(transition))),
            ]),
          ),
        )
      }
  }
}

fn target_of(run: Run, env: Env, channel: ChannelId, user: UserId) -> Target {
  let aud = stage_env.audience(run, env, channel)
  case dict.get(aud.by_user, user) |> result.try(dict.get(aud.listeners, _)) {
    Ok(found) -> AsListener(found)
    Error(Nil) ->
      case
        list.find(env.speakers(channel), fn(found) { entry.user(found) == user })
      {
        Ok(found) -> AsSpeaker(found)
        Error(Nil) -> Absent
      }
  }
}

fn decide(run: Run, env: Env, ask: Ask) -> Result(#(Run, Transition), Refusal) {
  let self = ask.actor == ask.target
  let timed_out = stage_env.is_timed_out(env, ask.target)
  let live = model.is_live(run.state, ask.channel)
  case target_of(run, env, ask.channel, ask.target) {
    Absent -> Error(NotInChannel)
    AsSpeaker(found) ->
      case ask.suppress {
        Some(True) -> Ok(#(demote(run, env, ask.channel, found), Demote))
        _ -> Ok(#(run, NoChange))
      }
    AsListener(found) ->
      case ask.suppress, ask.request, self {
        Some(True), _, _ ->
          case found.request {
            Invited(_) ->
              Ok(#(
                set_request(run, env, ask.channel, found, NoRequest),
                Decline,
              ))
            Raised(_) ->
              Ok(#(set_request(run, env, ask.channel, found, NoRequest), Lower))
            NoRequest -> Ok(#(run, NoChange))
          }
        Some(False), _, True if ask.actor_can_mute ->
          promote_checked(run, env, ask.channel, found, timed_out, Promote)
        Some(False), _, False if ask.target_is_bot ->
          promote_checked(run, env, ask.channel, found, timed_out, Promote)
        Some(False), _, False ->
          case found.request, timed_out {
            Invited(_), _ -> Ok(#(run, NoChange))
            _, True -> Error(TimedOut)
            request, False -> invite(run, env, ask, found, request)
          }
        Some(False), _, True ->
          case found.request {
            Invited(_) ->
              promote_checked(run, env, ask.channel, found, timed_out, Accept)
            _ -> Ok(#(run, NoChange))
          }
        None, guild_state.SetRequest(_), True if !live -> Error(NotLive)
        None, guild_state.SetRequest(at), True ->
          raise(run, env, ask, found, at, timed_out)
        None, guild_state.ClearRequest, True ->
          case found.request {
            Invited(_) ->
              promote_checked(run, env, ask.channel, found, timed_out, Accept)
            Raised(_) ->
              Ok(#(set_request(run, env, ask.channel, found, NoRequest), Lower))
            NoRequest -> Ok(#(run, NoChange))
          }
        None, _, _ -> Ok(#(run, NoChange))
      }
  }
}

fn invite(
  run: Run,
  env: Env,
  ask: Ask,
  found: Listener,
  request: model.Request,
) -> Result(#(Run, Transition), Refusal) {
  let uncapped = stage_env.uncapped(run, env, ask.channel)
  case
    !uncapped
    && stage_env.speaker_slots_used(run, env, ask.channel)
    >= settings.max_speakers()
  {
    True -> Error(SpeakersFull)
    False -> {
      let at = case request, uncapped {
        Raised(at), False -> at
        _, _ -> env.now_ms
      }
      Ok(#(set_request(run, env, ask.channel, found, Invited(at)), Invite))
    }
  }
}

fn raise(
  run: Run,
  env: Env,
  ask: Ask,
  found: Listener,
  at: Int,
  timed_out: Bool,
) -> Result(#(Run, Transition), Refusal) {
  let aud = stage_env.audience(run, env, ask.channel)
  case found.request, timed_out, ask.actor_can_request {
    Invited(_), _, _ ->
      Ok(#(set_request(run, env, ask.channel, found, NoRequest), Decline))
    _, True, _ -> Error(TimedOut)
    _, _, False -> Ok(#(run, NoChange))
    Raised(_), _, True -> Ok(#(run, NoChange))
    NoRequest, False, True ->
      case aud.hands >= request_budget(run, env, ask.channel) {
        True -> Error(QueueFull)
        False ->
          Ok(#(
            set_request(
              run,
              env,
              ask.channel,
              found,
              Raised(int.max(at, env.now_ms)),
            ),
            Raise,
          ))
      }
  }
}

fn request_budget(run: Run, env: Env, channel: ChannelId) -> Int {
  case stage_env.uncapped(run, env, channel) {
    True ->
      settings.request_budget(dict.size(
        stage_env.audience(run, env, channel).listeners,
      ))
    False -> settings.request_queue_max()
  }
}

fn promote_checked(
  run: Run,
  env: Env,
  channel: ChannelId,
  found: Listener,
  timed_out: Bool,
  transition: Transition,
) -> Result(#(Run, Transition), Refusal) {
  let own_invite = case found.request {
    Invited(_) -> 1
    _ -> 0
  }
  case
    timed_out,
    !stage_env.uncapped(run, env, channel)
    && stage_env.speaker_slots_used(run, env, channel) - own_invite
    >= settings.max_speakers()
  {
    True, _ -> Error(TimedOut)
    False, True -> Error(SpeakersFull)
    False, False -> Ok(#(promote(run, env, channel, found), transition))
  }
}

pub fn set_request(
  run: Run,
  env: Env,
  channel: ChannelId,
  found: Listener,
  request: model.Request,
) -> Run {
  let next = Listener(..found, request:, version: found.version + 1)
  let aud = stage_env.audience(run, env, channel)
  run
  |> stage_env.put_audience(channel, model.put_listener(aud, next))
  |> dirty.publish(env, channel, next, True)
  |> dirty.queue_upsert(env, channel, next.connection)
  |> dirty.touch_moderators(env, channel, next)
  |> dirty.touch_list(env, channel)
  |> dirty.touch_counts(env)
}

fn promote(run: Run, env: Env, channel: ChannelId, found: Listener) -> Run {
  let on_fluxer_voice =
    found.fluxer_voice
    || stage_env.stage_engine(run, env, channel) == engine.FluxerVoiceRoom
  let aud = stage_env.audience(run, env, channel)
  let #(aud, _) = model.drop_listener(aud, found.connection)
  run
  |> stage_env.put_audience(channel, aud)
  |> dirty.forget(found.connection)
  |> dirty.touch_counts(env)
  |> dirty.touch_list(env, channel)
  |> stage_env.emit(
    OnVoice(fn(step, ctx) {
      speaker.admit(step, ctx, channel, found, on_fluxer_voice)
    }),
  )
}

pub fn demote(run: Run, env: Env, channel: ChannelId, found: Entry) -> Run {
  let conn = entry.connection_id(found)
  let user = entry.user(found)
  let awaiting = env.awaiting(conn)
  let created =
    Listener(
      user:,
      connection: conn,
      session: option.unwrap(entry.session_id(found), ""),
      nonce: case awaiting {
        True -> token.nonce()
        False -> ""
      },
      geo: geo.unknown(),
      room: None,
      shard: None,
      region_id: entry.region_id(found),
      server_id: entry.server_id(found),
      joined_at: env.now_ms,
      request: NoRequest,
      self_mute: True,
      self_deaf: entry.has(found, voice_state.SelfDeaf),
      is_mobile: entry.has(found, voice_state.IsMobile),
      mute: entry.has(found, voice_state.Mute),
      deaf: entry.has(found, voice_state.Deaf),
      phase: case awaiting {
        True -> Queued
        False -> Confirmed
      },
      moderator: stage_env.is_moderator(env, user, channel),
      version: entry.version(found) + 2,
      client: engine.entry_client(found),
      fluxer_voice: !awaiting && entry.is_fluxer_voice(found),
      minor: stage_env.is_minor(env, user, entry.is_minor(found)),
    )
  let aud = stage_env.audience(run, env, channel)
  let aud = case awaiting {
    True -> model.put_listener(aud, created)
    False ->
      model.put_listener(aud, created)
      |> model.granted_on(created.fluxer_voice)
  }
  let run =
    run
    |> stage_env.emit(
      OnVoice(fn(step, ctx) { speaker.demote(step, ctx, conn) }),
    )
    |> stage_env.put_audience(channel, aud)
    |> dirty.publish(env, channel, created, True)
    |> dirty.touch_counts(env)
    |> dirty.touch_list(env, channel)
  case awaiting {
    True -> join.enqueue(run, env, channel, conn)
    False -> dirty.queue_upsert(run, env, channel, conn)
  }
}

pub fn instance_put(
  run: Run,
  env: Env,
  raw: RawJson,
  actor: Option(UserId),
  promote_actor: Bool,
  update_only: Bool,
) -> #(Run, Result(Json, RpcError)) {
  let current = case wire.instance_of(raw) {
    Ok(instance) ->
      case update_only, model.instance(run.state, instance.channel) {
        False, _ -> Ok(Some(instance))
        True, Some(old) if old.id == instance.id -> Ok(Some(instance))
        True, _ -> Ok(None)
      }
    Error(Nil) -> Error(Nil)
  }
  case current {
    Error(Nil) -> #(run, Error(error.InvalidParams))
    Ok(None) -> #(
      run,
      Ok(
        json.object([
          #("ok", json.bool(True)),
          #("actor_promoted", json.bool(False)),
        ]),
      ),
    )
    Ok(Some(instance)) -> {
      let channel = instance.channel
      let previous = model.instance(run.state, channel)
      let fresh = case previous {
        Some(old) -> old.id != instance.id
        None -> True
      }
      let event = case previous {
        None -> stage_event.instance_create
        Some(_) -> stage_event.instance_update
      }
      let run =
        run
        |> stage_env.map(fn(state) {
          StageState(
            ..state,
            instances: dict.insert(state.instances, channel, instance),
          )
        })
        |> stage_env.emit(ToViewers(channel, event, instance.raw, False))
      let run = case fresh {
        True -> {
          let aud = stage_env.audience(run, env, channel)
          run
          |> stage_env.map(fn(state) {
            StageState(..state, closing: set.delete(state.closing, channel))
          })
          |> stage_env.put_audience(
            channel,
            Audience(
              ..aud,
              recent: dict.new(),
              last_speaker_at: env.now_ms,
              moderator_seen_at: None,
              moderator_here: False,
            ),
          )
          |> stage_env.arm(env, IdleTick, settings.idle_tick_ms())
        }
        False -> run
      }
      let #(run, promoted) = case actor, promote_actor {
        Some(user), True ->
          case target_of(run, env, channel, user) {
            AsListener(found) ->
              case
                promote_checked(
                  run,
                  env,
                  channel,
                  found,
                  stage_env.is_timed_out(env, user),
                  Promote,
                )
              {
                Ok(#(promoted, _)) -> #(promoted, True)
                Error(_) -> #(run, False)
              }
            AsSpeaker(_) -> #(run, True)
            Absent -> #(run, False)
          }
        _, _ -> #(run, False)
      }
      #(
        run,
        Ok(
          json.object([
            #("ok", json.bool(True)),
            #("actor_promoted", json.bool(promoted)),
          ]),
        ),
      )
    }
  }
}

pub fn instance_remove(
  run: Run,
  env: Env,
  channel: ChannelId,
  instance_id: Option(Int),
  reason: RemoveReason,
  disconnect_all: Bool,
) -> #(Run, Result(Json, RpcError)) {
  let matching = case model.instance(run.state, channel) {
    Some(found) ->
      case instance_id {
        None -> Some(found)
        Some(wanted) if wanted == found.id -> Some(found)
        Some(_) -> None
      }
    None -> None
  }
  let reply = fn(removed) {
    Ok(
      json.object([#("ok", json.bool(True)), #("removed", json.bool(removed))]),
    )
  }
  case matching, reason {
    Some(found), _ -> {
      let run =
        run
        |> stage_env.map(fn(state) {
          StageState(..state, instances: dict.delete(state.instances, channel))
        })
        |> stage_env.emit(ToViewers(
          channel,
          stage_event.instance_delete,
          wire.instance_delete(env.guild, found),
          False,
        ))
      let run = case reason, disconnect_all {
        guild_state.ChannelDeleted, _ -> evict(run, env, channel, False)
        _, True -> evict(run, env, channel, True)
        _, False -> end(run, env, channel)
      }
      #(run, reply(True))
    }
    None, guild_state.ChannelDeleted -> #(
      evict(run, env, channel, False),
      reply(False),
    )
    None, guild_state.Deleted if disconnect_all ->
      case model.is_live(run.state, channel) {
        True -> #(run, reply(False))
        False -> #(evict(run, env, channel, True), reply(False))
      }
    None, _ -> #(run, reply(False))
  }
}

fn end(run: Run, env: Env, channel: ChannelId) -> Run {
  let run =
    list.fold(env.speakers(channel), run, fn(acc, found) {
      demote(acc, env, channel, found)
    })
  let aud = stage_env.audience(run, env, channel)
  let run =
    stage_env.put_audience(run, channel, Audience(..aud, recent: dict.new()))
  model.requesting(aud)
  |> list.fold(run, fn(acc, found) {
    set_request(acc, env, channel, found, NoRequest)
  })
}

pub fn evict(run: Run, env: Env, channel: ChannelId, close_rooms: Bool) -> Run {
  let aud = stage_env.audience(run, env, channel)
  let run =
    stage_env.put_audience(run, channel, Audience(..aud, recent: dict.new()))
  let leaving =
    dict.values(aud.listeners)
    |> list.map(fn(found) {
      Leaving(channel:, user: found.user, connection: found.connection)
    })
  let run =
    run
    |> stage_env.map(fn(state) {
      StageState(
        ..state,
        wave: list.append(state.wave, leaving),
        closing: case close_rooms {
          True -> set.insert(state.closing, channel)
          False -> state.closing
        },
      )
    })
    |> stage_env.emit(
      OnVoice(fn(step, ctx) { speaker.disconnect_all(step, ctx, channel) }),
    )
  stage_env.arm(run, env, model.DisconnectWave, 0)
}

pub fn run_wave(run: Run, env: Env) -> Run {
  let run = stage_env.disarm(run, model.DisconnectWave)
  let per_tick = int.max(settings.disconnect_rate() / 10, 1)
  let #(now, later) = list.split(run.state.wave, per_tick)
  let run = stage_env.map(run, fn(state) { StageState(..state, wave: later) })
  let #(run, gone) =
    list.fold(now, #(run, dict.new()), fn(acc, leaving) {
      let #(acc, gone) = acc
      let aud = stage_env.audience(acc, env, leaving.channel)
      case dict.get(aud.listeners, leaving.connection) {
        Ok(found) -> #(
          join.leave(acc, env, leaving.channel, found, False, model.Departed),
          dict.upsert(gone, leaving.channel, fn(held) {
            [found, ..option.unwrap(held, [])]
          }),
        )
        Error(Nil) -> #(acc, gone)
      }
    })
  dict.each(gone, fn(channel, group) {
    join.spawn_disconnect(env, channel, group)
  })
  case later {
    [] -> close_rooms(run, env)
    _ -> stage_env.arm(run, env, model.DisconnectWave, 100)
  }
}

fn close_rooms(run: Run, env: Env) -> Run {
  let closing = set.to_list(run.state.closing)
  let run =
    stage_env.map(run, fn(state) { StageState(..state, closing: set.new()) })
  closing
  |> list.filter(fn(channel) { !in_use(run, env, channel) })
  |> list.each(fn(channel) { spawn_rooms_close(env, channel) })
  run
}

fn in_use(run: Run, env: Env, channel: ChannelId) -> Bool {
  let aud = stage_env.audience(run, env, channel)
  model.is_live(run.state, channel)
  || !dict.is_empty(aud.listeners)
  || !set.is_empty(aud.held)
  || env.occupied(channel)
}

const close_margin_ms = 2000

fn spawn_rooms_close(env: Env, channel: ChannelId) -> Nil {
  let fields = [
    #("guild_id", id.guild_json(env.guild)),
    #("channel_id", id.channel_json(channel)),
    #("since", json.int(env.now_ms - close_margin_ms)),
  ]
  stage_env.api_spawn("stage_rooms_close", fields)
}

pub fn identity(user: UserId, connection: voice_key.ConnectionId) -> String {
  "user_"
  <> id.user_id_to_string(user)
  <> "_"
  <> voice_key.connection_text(connection)
}
