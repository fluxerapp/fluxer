// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/voice_key
import fluxer_gateway/core/voice_state
import fluxer_gateway/voice/e2ee
import fluxer_gateway/voice/engine
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/guild_state.{
  type Ctx, type Job, type Restore, type Source, type State, type Step, Pending,
  ReissueJob, State,
}
import fluxer_gateway/voice/lifecycle
import fluxer_gateway/voice/p2p
import fluxer_gateway/voice/permissions
import fluxer_gateway/voice/replace
import fluxer_gateway/voice/store
import fluxer_gateway/voice/token.{type Outcome, type Token}
import fluxer_gateway/voice/virtual_access
import gleam/bool
import gleam/dict
import gleam/json
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/pair
import gleam/result

fn pending_ttl_ms() -> Int {
  durations.voice().region_pending_ttl_ms
}

fn convert_to_sfu(step: Step, ctx: Ctx, channel: ChannelId) -> #(Step, Bool) {
  let converted =
    store.in_channel(step.state.states, channel)
    |> list.filter(fn(pair) { entry.is_p2p(pair.1) })
    |> list.map(fn(pair) { #(pair.0, entry.to_sfu(pair.1)) })
  case guild_state.pinned(ctx, channel) || converted == [] {
    True -> #(step, False)
    False -> {
      let step =
        guild_state.map_state(step, fn(state) {
          State(
            ..state,
            states: list.fold(converted, state.states, fn(acc, pair) {
              store.put(acc, pair.0, pair.1)
            }),
          )
        })
      let step =
        list.fold(converted, step, fn(acc, pair) {
          guild_state.broadcast(acc, pair.1, entry.channel(pair.1))
        })
      #(step, True)
    }
  }
}

pub fn switch_to_sfu(step: Step, ctx: Ctx, channel: ChannelId) -> Step {
  case convert_to_sfu(step, ctx, channel) {
    #(step, True) -> reissue_channel(step, ctx, channel)
    #(step, False) -> step
  }
}

pub fn switch_region(
  step: Step,
  ctx: Ctx,
  channel: ChannelId,
) -> Result(Step, GatewayError) {
  case ctx.channel(channel) {
    None -> Error(error.VoiceChannelNotFound)
    Some(value) ->
      case guild_state.channel_facts(value).is_voice {
        False -> Error(error.VoiceChannelNotVoice)
        True -> {
          let #(step, _) = convert_to_sfu(step, ctx, channel)
          Ok(reissue_channel(step, ctx, channel))
        }
      }
  }
}

fn reissue_channel(step: Step, ctx: Ctx, channel: ChannelId) -> Step {
  let room = room_of(step.state, channel)
  guild_state.channel_entries(step.state, channel)
  |> list.filter(fn(value) { !entry.is_p2p(value) })
  |> list.fold(#(step, room), fn(acc, value) {
    let #(step, room) = acc
    case entry.session_id(value) {
      None -> acc
      Some(_) ->
        reissue_in(
          step,
          ctx,
          ReissueJob(
            user: entry.user(value),
            channel:,
            session_id: entry.session_id(value),
            base: value,
            geo: guild_state.geo_of(step.state, entry.connection_id(value)),
            nonce: token.nonce(),
            moved: False,
            suppress: None,
            restore: None,
            sources: [],
          ),
          room,
        )
    }
  })
  |> pair.first
}

fn room_of(state: State, channel: ChannelId) -> engine.Room {
  engine.room(guild_state.room_entries(state, channel))
}

pub fn reissue(step: Step, ctx: Ctx, job: Job) -> Step {
  case job {
    ReissueJob(channel:, ..) ->
      reissue_in(step, ctx, job, room_of(step.state, channel)).0
    _ -> step
  }
}

fn reissue_in(
  step: Step,
  ctx: Ctx,
  job: Job,
  room: engine.Room,
) -> #(Step, engine.Room) {
  case job {
    ReissueJob(user:, channel:, base:, geo:, nonce:, ..) -> {
      let capable = engine.capable_entry(base)
      let admitted = {
        use facts <- result.try(engine.room_facts(
          room,
          capable,
          user,
          Some(entry.connection_id(base)),
        ))
        use Nil <- result.map(engine.join_decision(capable, facts.room_engine))
        facts
      }
      case admitted {
        Error(_) -> {
          let after = abandon_reissue(step, ctx, job)
          case
            after.state.states == step.state.states
            && after.state.pending == step.state.pending
          {
            True -> #(after, room)
            False -> #(after, room_of(after.state, channel))
          }
        }
        Ok(facts) -> {
          let request =
            token.Request(
              ..token.request(
                guild: Some(step.state.guild),
                channel:,
                user:,
                connection_id: Some(entry.connection_id(base)),
              ),
              geo:,
              permissions: Some(guild_state.join_permissions(
                ctx,
                step.state,
                user,
                channel,
                entry.fluxer_voice_capable(base),
              )),
              nonce: Some(nonce),
              facts: Some(facts),
            )
          #(guild_state.start_fetch(step, ctx, job, request), room)
        }
      }
    }
    _ -> #(step, room)
  }
}

pub fn cancel_reissues(step: Step, ctx: Ctx, matches: fn(Job) -> Bool) -> Step {
  let cancelled =
    dict.filter(step.state.fetches, fn(_nonce, fetch) {
      case fetch.job {
        ReissueJob(..) -> matches(fetch.job)
        _ -> False
      }
    })
  let step =
    guild_state.map_state(step, fn(state) {
      State(..state, fetches: dict.drop(state.fetches, dict.keys(cancelled)))
    })
  dict.fold(cancelled, step, fn(acc, _nonce, fetch) {
    case fetch.job {
      ReissueJob(moved: True, restore:, ..) ->
        disconnect_moved(
          acc,
          ctx,
          fetch.job,
          option.then(restore, fn(found) { found.nonce }),
        )
      _ -> abandon_reissue(acc, ctx, fetch.job)
    }
  })
}

type Issued {
  LiveKitIssued(Token)
  FluxerVoiceIssued(engine.FluxerVoiceGrant)
}

pub fn reissue_ready(
  step: Step,
  ctx: Ctx,
  job: Job,
  result: Result(Outcome, GatewayError),
) -> Step {
  case job {
    ReissueJob(..) ->
      case issued(result) {
        Error(Nil) -> fail_reissue(step, ctx, job, token.rejoin_refusal(result))
        Ok(issued) ->
          case admitted(step, ctx, job, issued) {
            False -> {
              release(step, job, issued)
              fail_reissue(step, ctx, job, lost_rejoin)
            }
            True -> store_reissue(step, ctx, job, issued)
          }
      }
    _ -> step
  }
}

fn issued(result: Result(Outcome, GatewayError)) -> Result(Issued, Nil) {
  case result {
    Ok(token.Granted(granted)) -> Ok(LiveKitIssued(granted))
    Ok(token.GrantedFluxerVoice(grant)) -> Ok(FluxerVoiceIssued(grant))
    Ok(token.GrantedP2p(_)) | Ok(token.Declined(_)) | Error(_) -> Error(Nil)
  }
}

fn issued_fluxer_voice(issued: Issued) -> Bool {
  case issued {
    FluxerVoiceIssued(_) -> True
    LiveKitIssued(_) -> False
  }
}

fn admitted(step: Step, ctx: Ctx, job: Job, issued: Issued) -> Bool {
  case job {
    ReissueJob(user:, channel:, base:, moved:, ..) ->
      case ctx.channel(channel), moved {
        None, _ -> False
        Some(_), False ->
          still_connected(step, user, channel, base)
          && entry.is_fluxer_voice(base) == issued_fluxer_voice(issued)
        Some(_), True -> target_admits(step, user, channel, base, issued)
      }
    _ -> False
  }
}

fn target_admits(
  step: Step,
  user: UserId,
  channel: ChannelId,
  base: Entry,
  issued: Issued,
) -> Bool {
  let capable = engine.capable_entry(base)
  let room =
    engine.facts(
      capable,
      guild_state.room_entries(step.state, channel),
      user,
      Some(entry.connection_id(base)),
    )
  case room, issued {
    Error(_), _ -> False
    Ok(facts), FluxerVoiceIssued(_) ->
      capable
      && {
        facts.room_engine == engine.Empty
        || facts.room_engine == engine.FluxerVoiceRoom
      }
    Ok(facts), LiveKitIssued(_) -> facts.room_engine != engine.FluxerVoiceRoom
  }
}

fn release(step: Step, job: Job, issued: Issued) -> Nil {
  case job, issued {
    ReissueJob(user:, channel:, nonce:, ..), FluxerVoiceIssued(grant) ->
      guild_state.spawn_force_disconnect_participant(
        step.state.guild,
        channel,
        user,
        grant.connection_id,
        Some(nonce),
      )
    _, _ -> Nil
  }
}

fn store_reissue(step: Step, ctx: Ctx, job: Job, issued: Issued) -> Step {
  case job {
    ReissueJob(
      user:,
      channel:,
      session_id:,
      base:,
      geo:,
      nonce:,
      moved:,
      suppress:,
      restore:,
      sources:,
    ) -> {
      let flags = entry.flags(base)
      let suppress = case suppress {
        Some(value) -> value
        None ->
          case guild_state.v2_rules(base), guild_state.is_stage(ctx, channel) {
            False, _ -> False
            True, True -> flags.suppress
            True, False ->
              !guild_state.voice_permissions(ctx, step.state, user, channel).can_speak
          }
      }
      let flags = entry.Flags(..flags, suppress:)
      let #(mute, deaf, member_raw) = case ctx.member(user) {
        Some(current) -> {
          let #(mute, deaf) = guild_state.member_mute_deaf(step.state, current)
          #(mute, deaf, Some(guild_state.member_raw(step.state, current)))
        }
        None -> #(
          entry.has(base, voice_state.Mute),
          entry.has(base, voice_state.Deaf),
          entry.member(base),
        )
      }
      let #(connection_id, routing, fluxer_voice) = case issued {
        LiveKitIssued(granted) -> #(
          granted.connection_id,
          #(granted.region_id, granted.server_id),
          False,
        )
        FluxerVoiceIssued(grant) -> #(
          grant.connection_id,
          #(Some(grant.region_id), grant.server_id),
          True,
        )
      }
      let fresh =
        entry.new(
          user:,
          guild: Some(step.state.guild),
          channel:,
          connection_id:,
          session_id:,
          flags:,
          mute:,
          deaf:,
        )
        |> entry.set_e2ee_capable(entry.e2ee_capable(base))
        |> entry.set_member(member_raw)
        |> entry.set_fluxer_voice_capable(
          fluxer_voice || engine.capable_entry(base),
        )
        |> entry.set_fluxer_voice(fluxer_voice)
        |> engine.with_client_os(engine.entry_os(base))
        |> entry.set_routing(routing.0, routing.1)
        |> entry.set_viewer_stream_keys(entry.viewer_stream_keys(base))
        |> entry.set_minor(entry.is_minor(base))
        |> entry.succeed(entry.version(base))
      let pending =
        Pending(
          user:,
          channel:,
          session_id:,
          entry: fresh,
          geo:,
          nonce: Some(nonce),
          created_at: ctx.now_ms,
          expires_at: ctx.now_ms + pending_ttl_ms(),
          moved:,
          sources: evicted_at_confirm(channel, base, sources),
        )
      case lifecycle.store_pending(step, ctx, pending) {
        Error(Nil) -> {
          release(step, job, issued)
          fail_reissue(step, ctx, job, lost_rejoin)
        }
        Ok(step) -> {
          let step =
            lifecycle.forget_key_if_idle(step, restored_channel(restore))
          case session_id {
            Some(session) -> {
              let #(step, payload) = case issued {
                LiveKitIssued(granted) -> {
                  let #(step, key) =
                    room_key(
                      step,
                      channel,
                      entry.e2ee_capable(fresh)
                        && e2ee.enabled_for_guild(ctx.facts),
                    )
                  #(step, server_update(step, channel, granted, key))
                }
                FluxerVoiceIssued(grant) -> #(
                  step,
                  engine.server_update(grant, channel, Some(step.state.guild)),
                )
              }
              step
              |> guild_state.emit(guild_state.ToSession(
                session,
                "VOICE_SERVER_UPDATE",
                payload,
              ))
              |> replaced(nonce, issued)
            }
            None -> replace.finish(step, nonce, replace.ReplaceFailed)
          }
        }
      }
    }
    _ -> step
  }
}

fn evicted_at_confirm(
  target: ChannelId,
  base: Entry,
  sources: List(Source),
) -> List(Source) {
  case entry.is_fluxer_voice(base) {
    True -> list.filter(sources, fn(source) { source.channel != target })
    False -> []
  }
}

fn evict_sources_besides(
  step: Step,
  job: Job,
  kept: Option(ChannelId),
  moved: Bool,
) -> Nil {
  case job {
    ReissueJob(user:, channel:, base:, sources:, ..) ->
      guild_state.spawn_evict_sources(
        step.state.guild,
        user,
        list.filter(evicted_at_confirm(channel, base, sources), fn(source) {
          Some(source.channel) != kept
        }),
        moved,
      )
    _ -> Nil
  }
}

fn replaced(step: Step, nonce: String, issued: Issued) -> Step {
  case issued {
    FluxerVoiceIssued(grant) ->
      replace.finish(step, nonce, replace.Replaced(grant))
    LiveKitIssued(_) -> replace.finish(step, nonce, replace.ReplaceFailed)
  }
}

fn restored_channel(restore: Option(Restore)) -> Option(ChannelId) {
  option.map(restore, fn(found) { found.channel })
}

fn still_connected(
  step: Step,
  user: UserId,
  channel: ChannelId,
  base: Entry,
) -> Bool {
  case store.key_of(step.state.states, entry.connection_id(base)) {
    Ok(key) -> voice_key.user(key) == user && voice_key.channel(key) == channel
    Error(Nil) -> False
  }
}

pub fn room_key(
  step: Step,
  channel: ChannelId,
  wanted: Bool,
) -> #(Step, Option(String)) {
  case wanted {
    False -> #(step, None)
    True -> {
      let #(key, keys) = e2ee.room_key(step.state.room_keys, channel)
      #(
        guild_state.map_state(step, fn(state) {
          State(..state, room_keys: keys)
        }),
        Some(key),
      )
    }
  }
}

pub fn server_update(
  step: Step,
  channel: ChannelId,
  granted: Token,
  key: Option(String),
) -> RawJson {
  let base = [
    #("token", json.string(granted.token)),
    #("endpoint", json.string(granted.endpoint)),
    #("guild_id", id.guild_json(step.state.guild)),
    #("channel_id", id.channel_json(channel)),
    #("connection_id", voice_key.connection_json(granted.connection_id)),
  ]
  let fields = case key {
    Some(key) -> list.append(base, [#("e2ee_key", json.string(key))])
    None -> base
  }
  json.object(fields) |> raw_json.from_json
}

type RestoreOutcome {
  Kept
  Restored
  Disconnected
}

const lost_rejoin = token.DropRejoin(error.VoiceConnectionNotFound)

fn fail_reissue(
  step: Step,
  ctx: Ctx,
  job: Job,
  refusal: token.RejoinRefusal,
) -> Step {
  case job {
    ReissueJob(moved: False, nonce:, base:, ..) ->
      case replace.of(step, nonce) {
        None -> abandon_reissue(step, ctx, job)
        Some(running) ->
          case
            rejoin_session(running, base),
            refusal,
            replace.off_down_node(base, ctx.server_down)
          {
            Some(session), token.KeepRejoin(reason), _ ->
              abandon_reissue(step, ctx, job)
              |> guild_state.send_error(session, reason)
            Some(session), token.DropRejoin(reason), True ->
              abandon_reissue(step, ctx, job)
              |> guild_state.send_rejoin_refusal(session, reason)
              |> drop_lost(ctx, base)
            _, _, True ->
              abandon_reissue(step, ctx, job)
              |> drop_lost(ctx, base)
            _, _, False -> abandon_reissue(step, ctx, job)
          }
      }
    _ -> abandon_reissue(step, ctx, job)
  }
}

fn rejoin_session(running: guild_state.Replace, base: Entry) -> Option(String) {
  case running.epoch == replace.rejoin_epoch {
    True -> entry.session_id(base)
    False -> None
  }
}

fn drop_lost(step: Step, ctx: Ctx, base: Entry) -> Step {
  case store.by_connection(step.state.states, entry.connection_id(base)) {
    Ok(#(key, old)) ->
      case entry.server_id(old) == entry.server_id(base) {
        True -> lifecycle.remove_one(step, ctx, key, old)
        False -> step
      }
    Error(Nil) -> step
  }
}

pub fn abandon_reissue(step: Step, ctx: Ctx, job: Job) -> Step {
  case job {
    ReissueJob(moved: True, restore: Some(restore), ..) ->
      case restore_outcome(step, ctx, job, restore) {
        Kept -> keep_moved(step, ctx, job)
        Restored -> {
          evict_sources_besides(step, job, Some(restore.channel), True)
          restore_moved(step, ctx, job, restore)
        }
        Disconnected -> disconnect_moved(step, ctx, job, restore.nonce)
      }
    ReissueJob(moved: True, ..) -> disconnect_moved(step, ctx, job, None)
    ReissueJob(user:, channel:, nonce:, ..) ->
      step
      |> replace.finish(nonce, replace.ReplaceFailed)
      |> lifecycle.abandon_transition(ctx, user, channel)
    _ -> step
  }
}

fn restore_outcome(
  step: Step,
  ctx: Ctx,
  job: Job,
  restore: Restore,
) -> RestoreOutcome {
  case job {
    ReissueJob(user:, base:, ..) -> {
      let state = step.state
      let session = entry.session_id(base)
      let session_back =
        option.is_some(session)
        && list.any(guild_state.entries(state), fn(value) {
          entry.session_id(value) == session
        })
      use <- bool.guard(
        store.has_connection(state.states, entry.connection_id(base)),
        Kept,
      )
      case
        !session_back
        && is_voice_channel(ctx, restore.channel)
        && permissions.rejoin_allowed(
          ctx,
          state,
          user,
          restore.channel,
          restore.had_access,
        )
        && admits_back(state, base, restore.channel)
      {
        True -> Restored
        False -> Disconnected
      }
    }
    _ -> Disconnected
  }
}

fn is_voice_channel(ctx: Ctx, channel: ChannelId) -> Bool {
  case ctx.channel(channel) {
    Some(found) -> guild_state.channel_facts(found).is_voice
    None -> False
  }
}

fn admits_back(state: State, base: Entry, channel: ChannelId) -> Bool {
  let conn = entry.connection_id(base)
  let others = fn(entries: List(Entry)) {
    list.filter(entries, fn(other) { entry.connection_id(other) != conn })
  }
  let room = [base, ..others(guild_state.room_entries(state, channel))]
  let active = [base, ..others(guild_state.channel_entries(state, channel))]
  engine.invariant_violation(room) == Ok(Nil)
  && p2p.invariant_violation(active, None) == Ok(Nil)
}

fn restore_moved(step: Step, ctx: Ctx, job: Job, restore: Restore) -> Step {
  case job {
    ReissueJob(user:, channel:, base:, geo:, ..) -> {
      let old = restore.channel
      let restored = entry.bump(base)
      let regrant =
        restore.had_access
        && !virtual_access.has_voice_access(step.state.access, user, old)
        && !permissions.rejoin_allowed(ctx, step.state, user, old, False)
      let step =
        guild_state.map_state(step, fn(state) {
          let state = guild_state.place(state, restored, geo)
          case restore.nonce, entry.is_fluxer_voice(base) {
            Some(nonce), True if nonce != "" ->
              State(
                ..state,
                nonces: dict.insert(
                  state.nonces,
                  entry.connection_id(base),
                  nonce,
                ),
              )
            _, _ -> state
          }
        })
      let step = case regrant {
        True ->
          step
          |> lifecycle.grant_access(ctx, user, old)
          |> lifecycle.clear_transition(user, old)
        False -> step
      }
      step
      |> guild_state.broadcast_move(restored, Some(channel))
      |> lifecycle.forget_key_if_idle(Some(channel))
      |> lifecycle.abandon_transition(ctx, user, channel)
    }
    _ -> step
  }
}

fn settle_moved(step: Step, ctx: Ctx, job: Job) -> Step {
  case job {
    ReissueJob(user:, channel:, restore:, ..) ->
      step
      |> lifecycle.forget_key_if_idle(Some(channel))
      |> lifecycle.forget_key_if_idle(restored_channel(restore))
      |> lifecycle.abandon_transition(ctx, user, channel)
    _ -> step
  }
}

fn keep_moved(step: Step, ctx: Ctx, job: Job) -> Step {
  case job {
    ReissueJob(base:, ..) -> {
      let kept =
        store.key_of(step.state.states, entry.connection_id(base))
        |> option.from_result
        |> option.map(voice_key.channel)
      evict_sources_besides(step, job, kept, True)
      settle_moved(step, ctx, job)
    }
    _ -> step
  }
}

fn disconnect_moved(
  step: Step,
  ctx: Ctx,
  job: Job,
  nonce: Option(String),
) -> Step {
  case job {
    ReissueJob(channel:, base:, ..) -> {
      use <- bool.lazy_guard(
        store.has_connection(step.state.states, entry.connection_id(base)),
        fn() { keep_moved(step, ctx, job) },
      )
      evict_sources_besides(step, job, entry.channel(base), False)
      guild_state.spawn_force_disconnect_bound(step.state.guild, base, nonce)
      step
      |> guild_state.broadcast(
        entry.disconnected(entry.set_channel(base, Some(channel))),
        Some(channel),
      )
      |> settle_moved(ctx, job)
    }
    _ -> step
  }
}
