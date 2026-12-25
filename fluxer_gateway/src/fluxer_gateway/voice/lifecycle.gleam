// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import fluxer_gateway/core/channel
import fluxer_gateway/core/guild
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/permissions
import fluxer_gateway/core/raw_json
import fluxer_gateway/core/voice_key.{type ConnectionId, type VoiceKey}
import fluxer_gateway/core/voice_state
import fluxer_gateway/voice/e2ee
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/guild_state.{
  type Ctx, type Pending, type State, type Step, Recent, State,
}
import fluxer_gateway/voice/store
import fluxer_gateway/voice/swept_join
import fluxer_gateway/voice/virtual_access
import gleam/dict.{type Dict}
import gleam/erlang/process
import gleam/int
import gleam/json
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import logging

fn force_disconnect_retry_ms() -> Int {
  durations.voice().lifecycle_force_disconnect_retry_ms
}

const pending_floor = 1000

const max_recent = 500

const max_room_keys = 1000

fn recent_ttl_ms() -> Int {
  durations.voice().lifecycle_recent_ttl_ms
}

fn sweep_recent_ttl_ms() -> Int {
  durations.voice().lifecycle_sweep_recent_ttl_ms
}

pub type Visibility {
  Add
  Remove
}

pub fn store_pending(
  step: Step,
  ctx: Ctx,
  pending: Pending,
) -> Result(Step, Nil) {
  case guild_state.v2_rules(pending.entry) {
    True -> store_v2_pending(step, ctx, pending)
    False -> store_livekit_pending(step, pending)
  }
}

fn store_livekit_pending(step: Step, pending: Pending) -> Result(Step, Nil) {
  let key = guild_state.pending_key(pending)
  let full =
    store.size(step.state.pending) >= pending_floor
    && !store.has_connection(step.state.pending, voice_key.connection(key))
  case full {
    True -> Error(Nil)
    False ->
      Ok(
        guild_state.map_state(step, fn(state) {
          State(..state, pending: store.put(state.pending, key, pending))
        }),
      )
  }
}

fn store_v2_pending(
  step: Step,
  ctx: Ctx,
  pending: Pending,
) -> Result(Step, Nil) {
  let key = guild_state.pending_key(pending)
  let connection = voice_key.connection(key)
  let held = store.key_of(step.state.pending, connection)
  let room = case held {
    Ok(_) -> Ok(step)
    Error(Nil) -> pending_room(step, ctx)
  }
  case room {
    Error(Nil) -> Error(Nil)
    Ok(step) -> {
      let step = case held {
        Ok(old) if old != key ->
          release_pending_connection(
            step,
            ctx,
            connection,
            voice_key.user(old),
            None,
          )
        _ -> step
      }
      Ok(
        guild_state.map_state(step, fn(state) {
          State(..state, pending: store.put(state.pending, key, pending))
        }),
      )
    }
  }
}

pub fn pending_bound(ctx: Ctx, state: State) -> Int {
  let members = guild.member_count(ctx.facts) + store.size(state.states)
  int.max(pending_floor, members * channel.default_connection_limit)
}

fn pending_room(step: Step, ctx: Ctx) -> Result(Step, Nil) {
  let bound = pending_bound(ctx, step.state)
  case store.size(step.state.pending) < bound {
    True -> Ok(step)
    False -> {
      let held =
        store.filter(step.state.pending, fn(_key, pending) {
          !guild_state.pending_lapsed(pending, ctx.now_ms)
        })
        |> store.size
      case held < bound {
        True -> Ok(step)
        False -> {
          logging.log(
            logging.Warning,
            "voice: pending join envelope reached in guild "
              <> int.to_string(id.guild_id_to_int(step.state.guild))
              <> " with "
              <> int.to_string(held)
              <> " of "
              <> int.to_string(bound),
          )
          Error(Nil)
        }
      }
    }
  }
}

pub fn abandon_transition(
  step: Step,
  ctx: Ctx,
  user: UserId,
  channel: ChannelId,
) -> Step {
  case guild_state.transition_in_use(step.state, user, channel) {
    True -> step
    False ->
      step
      |> clear_transition(user, channel)
      |> cleanup_access(ctx, user)
  }
}

pub fn forget_key_if_idle(step: Step, channel: Option(ChannelId)) -> Step {
  case channel {
    None -> step
    Some(channel) ->
      guild_state.map_state(step, fn(state) {
        let pending_e2ee =
          state.pending
          |> store.in_channel(channel)
          |> list.any(fn(pair) { entry.e2ee_capable({ pair.1 }.entry) })
        State(
          ..state,
          room_keys: e2ee.forget_if_idle(
            state.room_keys,
            channel,
            guild_state.entries(state),
            pending_e2ee || restoring_e2ee(state, channel),
          ),
        )
      })
  }
}

fn restoring_e2ee(state: State, channel: ChannelId) -> Bool {
  dict.values(state.fetches)
  |> list.any(fn(fetch) {
    case fetch.job {
      guild_state.ReissueJob(
        base:,
        restore: Some(guild_state.Restore(channel: old, ..)),
        ..,
      ) -> old == channel && entry.e2ee_capable(base)
      _ -> False
    }
  })
}

pub fn forget_keys_for(step: Step, removed: List(#(VoiceKey, Entry))) -> Step {
  list.fold(removed, step, fn(acc, pair) {
    forget_key_if_idle(acc, entry.channel(pair.1))
  })
}

pub fn cache_recent(
  step: Step,
  removed: List(#(VoiceKey, Entry)),
  now: Int,
) -> Step {
  guild_state.map_state(step, fn(state) {
    let kept =
      store.filter(state.recent, fn(_key, recent) {
        now - recent.disconnected_at < recent_ttl_ms()
      })
    let recent =
      list.fold(removed, kept, fn(acc, pair) {
        let #(key, value) = pair
        store.put(
          acc,
          key,
          Recent(
            value,
            guild_state.geo_of(state, voice_key.connection(key)),
            now,
          ),
        )
      })
    State(..state, recent:)
  })
}

pub fn rejoining_speakers(
  state: State,
  channel: ChannelId,
  now: Int,
) -> List(UserId) {
  store.in_channel(state.recent, channel)
  |> list.filter(fn(pair) {
    let recent = pair.1
    now - recent.disconnected_at < recent_ttl_ms()
    && !entry.has(recent.entry, voice_state.Suppress)
  })
  |> list.map(fn(pair) { voice_key.user(pair.0) })
}

pub fn forget_recent_in(step: Step, user: UserId, channel: ChannelId) -> Step {
  guild_state.map_state(step, fn(state) {
    State(
      ..state,
      recent: store.filter(state.recent, fn(key, _recent) {
        !{ voice_key.user(key) == user && voice_key.channel(key) == channel }
      }),
    )
  })
}

pub fn forget_recent_of_user(
  step: Step,
  user: UserId,
  session_id: Option(String),
) -> Step {
  guild_state.map_state(step, fn(state) {
    State(
      ..state,
      recent: store.filter(state.recent, fn(key, recent) {
        !{
          voice_key.user(key) == user
          && entry.is_fluxer_voice(recent.entry)
          && session_matches(entry.session_id(recent.entry), session_id)
        }
      }),
    )
  })
}

pub fn clear_recent(step: Step, connections: List(ConnectionId)) -> Step {
  guild_state.map_state(step, fn(state) {
    State(
      ..state,
      recent: list.fold(connections, state.recent, store.delete_connection),
    )
    |> guild_state.release_nonces(connections)
  })
}

pub fn remove_states(step: Step, removed: List(#(VoiceKey, Entry))) -> Step {
  guild_state.map_state(step, fn(state) {
    let gone = list.map(removed, fn(pair) { pair.0 })
    let connections = list.map(gone, voice_key.connection)
    State(
      ..state,
      states: store.drop(state.states, gone),
      geo: dict.drop(state.geo, connections),
    )
    |> guild_state.release_nonces(connections)
  })
}

pub fn connections_of(removed: List(#(VoiceKey, Entry))) -> List(ConnectionId) {
  list.map(removed, fn(pair) { voice_key.connection(pair.0) })
}

fn clear_pending_for_channel(step: Step, ctx: Ctx, channel: ChannelId) -> Step {
  release_pending(step, ctx, guild_state.retract_join, fn(key, _pending) {
    voice_key.channel(key) != channel
  })
}

fn clear_recent_for_channel(step: Step, channel: ChannelId) -> Step {
  guild_state.map_state(step, fn(state) {
    let #(kept, removed) =
      store.partition(state.recent, fn(key, _recent) {
        voice_key.channel(key) != channel
      })
    State(..state, recent: kept)
    |> guild_state.release_nonces(
      list.map(removed, fn(pair) { voice_key.connection(pair.0) }),
    )
  })
}

pub fn disconnect_channel(step: Step, ctx: Ctx, channel: ChannelId) -> Step {
  let step = clear_pending_for_channel(step, ctx, channel)
  let removed = store.in_channel(step.state.states, channel)
  case removed {
    [] -> forget_key_if_idle(step, Some(channel))
    _ -> {
      list.each(removed, fn(pair) {
        guild_state.spawn_force_disconnect_bound(
          step.state.guild,
          pair.1,
          guild_state.nonce_of(step.state, pair.1),
        )
      })
      let step =
        step
        |> remove_states(removed)
        |> clear_recent_for_channel(channel)
        |> forget_key_if_idle(Some(channel))
        |> guild_state.broadcast_disconnects(removed)
      removed
      |> list.map(fn(pair) { voice_key.user(pair.0) })
      |> list.unique
      |> list.fold(step, fn(acc, user) { cleanup_access(acc, ctx, user) })
    }
  }
}

fn release_pending(
  step: Step,
  ctx: Ctx,
  retract: fn(Step, Ctx, Pending) -> Step,
  keep: fn(VoiceKey, Pending) -> Bool,
) -> Step {
  let #(kept, removed) = store.partition(step.state.pending, keep)
  list.each(removed, fn(pair) {
    let #(_, pending) = pair
    guild_state.spawn_evict_sources(
      step.state.guild,
      pending.user,
      pending.sources,
      False,
    )
  })
  let connections = list.map(removed, fn(pair) { voice_key.connection(pair.0) })
  let left = guild_state.source_left_states(step.state, connections)
  let step =
    guild_state.map_state(step, fn(state) {
      State(..state, pending: kept)
      |> guild_state.release_nonces(connections)
      |> guild_state.forget_source_left(connections)
    })
  let step = broadcast_moved_removals(step, removed)
  let step =
    list.fold(removed, step, fn(acc, pair) { retract(acc, ctx, pair.1) })
  let step =
    list.fold(removed, step, fn(acc, pair) {
      let #(_, pending) = pair
      forget_key_if_idle(acc, Some(pending.channel))
    })
  release_transitions(step, ctx, list.map(removed, fn(pair) { pair.1 }))
  |> remove_source_left(ctx, left)
}

fn release_transitions(step: Step, ctx: Ctx, released: List(Pending)) -> Step {
  let cleared =
    released
    |> list.map(fn(pending) { #(pending.user, pending.channel) })
    |> list.unique
    |> list.filter(fn(pair) {
      !guild_state.transition_in_use(step.state, pair.0, pair.1)
    })
  let step =
    guild_state.map_state(step, fn(state) {
      State(
        ..state,
        access: virtual_access.clear_transitions(state.access, cleared),
      )
    })
  released
  |> list.map(fn(pending) { pending.user })
  |> list.unique
  |> list.fold(step, fn(acc, user) { cleanup_access(acc, ctx, user) })
}

fn broadcast_moved_removals(
  step: Step,
  removed: List(#(VoiceKey, Pending)),
) -> Step {
  list.fold(removed, step, fn(acc, pair) {
    let #(key, pending) = pair
    let connected =
      store.has_connection(acc.state.states, voice_key.connection(key))
    case pending.moved && !connected {
      True ->
        guild_state.broadcast(
          acc,
          entry.disconnected(pending.entry),
          Some(pending.channel),
        )
      False -> acc
    }
  })
}

pub fn clear_pending_connection(
  step: Step,
  ctx: Ctx,
  connection_id: ConnectionId,
  user: UserId,
) -> Step {
  release_pending(step, ctx, guild_state.retract_join, fn(key, _pending) {
    !{
      voice_key.connection(key) == connection_id && voice_key.user(key) == user
    }
  })
}

fn remove_source_left(
  step: Step,
  ctx: Ctx,
  left: List(#(VoiceKey, Entry)),
) -> Step {
  list.fold(left, step, fn(acc, pair) {
    remove_with_recent(acc, ctx, voice_key.user(pair.0), [pair])
  })
}

pub fn remove_with_recent(
  step: Step,
  ctx: Ctx,
  user: UserId,
  removed: List(#(VoiceKey, Entry)),
) -> Step {
  step
  |> cache_recent(removed, ctx.now_ms)
  |> remove_states(removed)
  |> forget_keys_for(removed)
  |> guild_state.broadcast_disconnects(removed)
  |> cleanup_access(ctx, user)
}

pub fn release_pending_connection(
  step: Step,
  ctx: Ctx,
  connection_id: ConnectionId,
  user: UserId,
  event_nonce: Option(String),
) -> Step {
  case guild_state.pending_of(step.state, connection_id) {
    Ok(pending) if pending.user == user ->
      case guild_state.stale_nonce(pending.nonce, event_nonce) {
        True -> step
        False -> {
          guild_state.spawn_force_disconnect_bound(
            step.state.guild,
            pending.entry,
            guild_state.pending_nonce(pending),
          )
          step
          |> guild_state.map_state(
            guild_state.forget_source_left(_, [
              connection_id,
            ]),
          )
          |> clear_pending_connection(ctx, connection_id, user)
        }
      }
    _ -> step
  }
}

pub fn clear_pending_for_user(
  step: Step,
  ctx: Ctx,
  user: UserId,
  session_id: Option(String),
) -> Step {
  clear_pending_sparing(step, ctx, user, session_id, [])
}

pub fn clear_pending_sparing(
  step: Step,
  ctx: Ctx,
  user: UserId,
  session_id: Option(String),
  spared: List(ConnectionId),
) -> Step {
  release_pending(step, ctx, guild_state.retract_join, fn(key, pending) {
    !{
      voice_key.user(key) == user
      && session_matches(pending.session_id, session_id)
      && !list.contains(spared, voice_key.connection(key))
    }
  })
}

pub fn clear_pending_for_user_channel(
  step: Step,
  ctx: Ctx,
  user: UserId,
  channel: ChannelId,
) -> Step {
  release_pending(step, ctx, guild_state.retract_join, fn(key, _pending) {
    !{ voice_key.user(key) == user && voice_key.channel(key) == channel }
  })
}

pub fn session_matches(
  stored: Option(String),
  requested: Option(String),
) -> Bool {
  case requested {
    None -> True
    Some(_) -> stored == requested
  }
}

pub fn sweep(state: State, now: Int) -> State {
  let recent =
    state.recent
    |> store.filter(fn(_key, recent) {
      now - recent.disconnected_at < sweep_recent_ttl_ms()
    })
    |> store.to_list
    |> list.take(max_recent)
    |> store.from_list
  let room_keys = cap(state.room_keys, max_room_keys)
  State(..state, recent:, room_keys:) |> guild_state.retain_nonces
}

fn cap(map: Dict(k, v), max: Int) -> Dict(k, v) {
  case dict.size(map) <= max {
    True -> map
    False ->
      map
      |> dict.to_list
      |> list.take(max)
      |> dict.from_list
  }
}

pub fn sweep_pending(step: Step, ctx: Ctx) -> Step {
  step
  |> evict_late_move_sources(ctx)
  |> sweep_lapsed_pending(ctx)
}

fn evict_late_move_sources(step: Step, ctx: Ctx) -> Step {
  let late = fn(pending: Pending) {
    pending.sources != []
    && ctx.now_ms - pending.created_at >= durations.voice().move_source_grace_ms
  }
  store.fold(step.state.pending, Nil, fn(_, _key, pending) {
    case late(pending) {
      True ->
        guild_state.spawn_evict_sources(
          step.state.guild,
          pending.user,
          pending.sources,
          True,
        )
      False -> Nil
    }
  })
  guild_state.map_state(step, fn(state) {
    State(
      ..state,
      pending: store.map_values(state.pending, fn(_key, pending) {
        case late(pending) {
          True -> guild_state.Pending(..pending, sources: [])
          False -> pending
        }
      }),
    )
  })
}

fn sweep_lapsed_pending(step: Step, ctx: Ctx) -> Step {
  let now = ctx.now_ms
  let expired =
    store.filter(step.state.pending, fn(_key, pending) {
      guild_state.pending_lapsed(pending, now)
    })
    |> store.to_list
  case expired {
    [] -> step
    _ -> {
      let guild = step.state.guild
      list.each(expired, fn(pair) {
        let #(key, pending) = pair
        process_force_disconnect(guild, key, guild_state.pending_nonce(pending))
      })
      swept_join.remember(
        list.filter_map(expired, fn(pair) {
          let #(key, pending) = pair
          case guild_state.v2_rules(pending.entry) {
            True -> Ok(#(voice_key.connection(key), pending.nonce))
            False -> Error(Nil)
          }
        }),
        now,
      )
      release_pending(step, ctx, guild_state.expire_join, fn(_key, pending) {
        !guild_state.pending_lapsed(pending, now)
      })
    }
  }
}

fn process_force_disconnect(
  guild: id.GuildId,
  key: VoiceKey,
  nonce: Option(String),
) -> Nil {
  process.spawn_unlinked(fn() { retry_force_disconnect(guild, key, nonce, 3) })
  Nil
}

fn retry_force_disconnect(
  guild: id.GuildId,
  key: VoiceKey,
  nonce: Option(String),
  retries: Int,
) -> Nil {
  case retries {
    0 -> Nil
    _ ->
      case
        guild_state.force_disconnect_expired(
          Some(guild),
          voice_key.channel(key),
          voice_key.user(key),
          voice_key.connection(key),
          nonce,
        )
      {
        Ok(Nil) -> Nil
        Error(Nil) -> {
          process.sleep(force_disconnect_retry_ms())
          retry_force_disconnect(guild, key, nonce, retries - 1)
        }
      }
  }
}

fn visibility(
  step: Step,
  ctx: Ctx,
  user: UserId,
  channel: ChannelId,
  change: Visibility,
) -> Step {
  let guild_id = id.guild_json(step.state.guild)
  let channel_id = id.channel_json(channel)
  let message = case change, ctx.channel(channel) {
    Add, Some(value) ->
      Ok(#("CHANNEL_CREATE", channel_with_ids(value, channel_id, guild_id)))
    Add, None -> Error(Nil)
    Remove, _ ->
      Ok(#(
        "CHANNEL_DELETE",
        json.object([#("id", channel_id), #("guild_id", guild_id)])
          |> raw_json.from_json,
      ))
  }
  case message {
    Error(Nil) -> step
    Ok(#(event, payload)) ->
      ctx.sessions_of(user)
      |> list.fold(step, fn(acc, session) {
        guild_state.emit(acc, guild_state.ToSession(session, event, payload))
      })
  }
}

fn channel_with_ids(
  value: channel.Channel,
  channel_id: json.Json,
  guild_id: json.Json,
) -> raw_json.RawJson {
  {
    use raw <- result.try(raw_json.with_field(
      channel.raw(value),
      "id",
      raw_json.from_json(channel_id),
    ))
    raw_json.with_field(raw, "guild_id", raw_json.from_json(guild_id))
  }
  |> result.lazy_unwrap(fn() {
    raw_json.from_json(
      json.object([#("guild_id", guild_id), #("id", channel_id)]),
    )
  })
}

pub fn grant_access(
  step: Step,
  ctx: Ctx,
  user: UserId,
  channel: ChannelId,
) -> Step {
  let step =
    guild_state.map_state(step, fn(state) {
      State(..state, access: virtual_access.grant(state.access, user, channel))
    })
  visibility(step, ctx, user, channel, Add)
}

pub fn cleanup_access(step: Step, ctx: Ctx, user: UserId) -> Step {
  virtual_access.channels(step.state.access, user)
  |> list.fold(step, fn(acc, channel) {
    let connected =
      store.keys_of_user(acc.state.states, user)
      |> list.any(fn(key) { voice_key.channel(key) == channel })
    let held = virtual_access.is_held(acc.state.access, user, channel)
    case connected || held {
      True -> acc
      False -> {
        let had = virtual_access.has_access(acc.state.access, user, channel)
        let acc =
          guild_state.map_state(acc, fn(state) {
            State(
              ..state,
              access: virtual_access.revoke(state.access, user, channel),
            )
          })
        let visible =
          permissions.has(
            guild_state.permissions_of(ctx, user, channel),
            permissions.ViewChannel,
          )
        case had && !visible {
          True -> visibility(acc, ctx, user, channel, Remove)
          False -> acc
        }
      }
    }
  })
}

pub fn cleanup_after_disconnect(
  step: Step,
  ctx: Ctx,
  user: UserId,
  channel: Option(ChannelId),
) -> Step {
  let held = case channel {
    Some(channel) -> virtual_access.is_held(step.state.access, user, channel)
    None -> False
  }
  case held {
    True -> step
    False -> cleanup_access(step, ctx, user)
  }
}

pub fn cleanup_if_gone(step: Step, ctx: Ctx, user: UserId) -> Step {
  case store.has_user(step.state.states, user) {
    True -> step
    False -> cleanup_access(step, ctx, user)
  }
}

pub fn drop_orphan_transitions(state: State) -> State {
  State(
    ..state,
    access: virtual_access.retain_transitions(state.access, fn(user, channel) {
      guild_state.transition_in_use(state, user, channel)
    }),
  )
}

pub fn clear_transition(step: Step, user: UserId, channel: ChannelId) -> Step {
  guild_state.map_state(step, fn(state) {
    case guild_state.transition_in_use(state, user, channel) {
      True -> state
      False ->
        State(
          ..state,
          access: virtual_access.clear_transition(state.access, user, channel),
        )
    }
  })
}

pub fn mark_transition(step: Step, user: UserId, channel: ChannelId) -> Step {
  guild_state.map_state(step, fn(state) {
    State(
      ..state,
      access: virtual_access.mark_transition(state.access, user, channel),
    )
  })
}

pub fn remove_one(step: Step, ctx: Ctx, key: VoiceKey, old: Entry) -> Step {
  guild_state.spawn_force_disconnect_bound(
    step.state.guild,
    old,
    guild_state.nonce_of(step.state, old),
  )
  release_one(step, ctx, key, old)
}

pub fn release_one(step: Step, ctx: Ctx, key: VoiceKey, old: Entry) -> Step {
  let removed = [#(key, old)]
  let step = case guild_state.v2_rules(old) {
    True ->
      release_pending_connection(
        step,
        ctx,
        voice_key.connection(key),
        entry.user(old),
        None,
      )
    False -> step
  }
  step
  |> remove_states(removed)
  |> clear_recent([voice_key.connection(key)])
  |> forget_key_if_idle(entry.channel(old))
  |> guild_state.broadcast_disconnects(removed)
  |> cleanup_after_disconnect(ctx, entry.user(old), entry.channel(old))
}
