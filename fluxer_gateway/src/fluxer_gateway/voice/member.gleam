// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/channel
import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/voice_key.{type ConnectionId, type VoiceKey}
import fluxer_gateway/core/voice_state
import fluxer_gateway/voice/connection
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/guild_state.{type Ctx, type Step, State}
import fluxer_gateway/voice/lifecycle
import fluxer_gateway/voice/permission_sync
import fluxer_gateway/voice/permissions
import fluxer_gateway/voice/store
import fluxer_gateway/voice/token
import gleam/dict
import gleam/list
import gleam/option.{None, Some}

pub fn update_member_voice(
  step: Step,
  ctx: Ctx,
  user: UserId,
  mute: Bool,
  deaf: Bool,
) -> Result(Step, GatewayError) {
  case ctx.member(user) {
    None -> Error(error.VoiceMemberNotFound)
    Some(_) -> {
      let step =
        guild_state.map_state(step, fn(state) {
          State(
            ..state,
            overrides: dict.insert(
              state.overrides,
              user,
              guild_state.VoiceOverride(mute:, deaf:),
            ),
          )
        })
      let mine = guild_state.user_entries(step.state, user)
      let connecting =
        store.of_user(step.state.pending, user)
        |> list.filter(fn(pair) {
          guild_state.v2_rules({ pair.1 }.entry)
          && !store.has_connection(
            step.state.states,
            voice_key.connection(pair.0),
          )
        })
        |> list.map(fn(pair) { { pair.1 }.entry })
      enforce(
        step,
        ctx,
        user,
        mute,
        deaf,
        list.append(list.map(mine, fn(pair) { pair.1 }), connecting),
      )
      let updated =
        list.map(mine, fn(pair) {
          #(
            pair.0,
            guild_state.set_member_voice(pair.1, mute, deaf) |> entry.bump,
          )
        })
      let step =
        guild_state.map_state(step, fn(state) {
          State(
            ..state,
            states: list.fold(updated, state.states, fn(acc, pair) {
              store.put(acc, pair.0, pair.1)
            }),
            pending: list.fold(
              store.of_user(state.pending, user),
              state.pending,
              fn(acc, pair) {
                store.put(
                  acc,
                  pair.0,
                  guild_state.Pending(
                    ..pair.1,
                    entry: guild_state.set_member_voice(
                      { pair.1 }.entry,
                      mute,
                      deaf,
                    ),
                  ),
                )
              },
            ),
          )
        })
      let step =
        list.fold(updated, step, fn(acc, pair) {
          guild_state.broadcast(acc, pair.1, entry.channel(pair.1))
        })
      Ok(
        store.of_user(step.state.pending, user)
        |> list.fold(step, fn(acc, pair) {
          guild_state.reannounce_join(acc, ctx, pair.1)
        }),
      )
    }
  }
}

fn enforce(
  step: Step,
  ctx: Ctx,
  user: UserId,
  mute: Bool,
  deaf: Bool,
  targets: List(Entry),
) -> Nil {
  targets
  |> list.filter_map(fn(value) { option.to_result(entry.channel(value), Nil) })
  |> list.unique
  |> list.each(fn(channel) {
    let perms = guild_state.voice_permissions(ctx, step.state, user, channel)
    case guild_state.is_stage(ctx, channel) {
      True ->
        targets
        |> list.filter(fn(value) { entry.channel(value) == Some(channel) })
        |> list.each(fn(value) {
          permissions.push_member_voice(
            ctx,
            step.state.guild,
            channel,
            value,
            mute,
            deaf,
            perms,
          )
        })
      False ->
        permission_sync.enqueue_participant(
          step.state.guild,
          channel,
          user,
          mute,
          deaf,
          perms,
        )
    }
  })
}

pub fn on_member_change(step: Step, ctx: Ctx, user: UserId) -> Step {
  let step =
    guild_state.map_state(step, fn(state) {
      State(..state, overrides: dict.delete(state.overrides, user))
    })
  case ctx.member(user) {
    None -> connection.disconnect_user(step, ctx, user, None)
    Some(_) -> {
      let step = rederive_pending(step, ctx, user)
      sync(step, ctx, guild_state.user_entries(step.state, user))
    }
  }
}

fn rederive_pending(step: Step, ctx: Ctx, user: UserId) -> Step {
  store.of_user(step.state.pending, user)
  |> list.fold(step, fn(acc, pair) {
    let #(key, pending) = pair
    let value = case guild_state.v2_rules(pending.entry) {
      True -> guild_state.member_voice(acc.state, ctx, pending.entry)
      False -> pending.entry
    }
    case value == pending.entry {
      True -> acc
      False -> {
        let pending = guild_state.Pending(..pending, entry: value)
        acc
        |> guild_state.map_state(fn(state) {
          State(..state, pending: store.put(state.pending, key, pending))
        })
        |> guild_state.reannounce_join(ctx, pending)
      }
    }
  })
}

pub fn on_permissions_change(step: Step, ctx: Ctx) -> Step {
  sync(step, ctx, store.to_list(step.state.states))
}

pub fn on_age_restricted(step: Step, ctx: Ctx) -> Step {
  store.to_list(step.state.states)
  |> list.filter(fn(pair) { guild_state.v2_rules(pair.1) })
  |> sync(step, ctx, _)
}

pub fn on_afk_channel_change(
  step: Step,
  ctx: Ctx,
  channels: List(ChannelId),
) -> Step {
  list.unique(channels)
  |> list.flat_map(store.in_channel(step.state.states, _))
  |> list.filter(fn(pair) { guild_state.v2_rules(pair.1) })
  |> sync(step, ctx, _)
}

pub fn on_channels_change(
  step: Step,
  ctx: Ctx,
  channels: List(ChannelId),
) -> Step {
  let channels = list.unique(channels)
  let categories =
    list.filter(channels, fn(found) {
      case ctx.channel(found) {
        Some(value) -> channel.kind(value) == channel.Category
        None -> False
      }
    })
  let children = case categories {
    [] -> []
    _ ->
      store.to_list(step.state.states)
      |> list.filter(fn(pair) { guild_state.v2_rules(pair.1) })
      |> list.filter(fn(pair) {
        case option.then(entry.channel(pair.1), ctx.channel) {
          Some(value) ->
            case channel.parent(value) {
              Some(parent) -> list.contains(categories, parent)
              None -> False
            }
          None -> False
        }
      })
  }
  channels
  |> list.flat_map(store.in_channel(step.state.states, _))
  |> list.append(children)
  |> sync(step, ctx, _)
}

pub fn on_users_change(step: Step, ctx: Ctx, users: List(UserId)) -> Step {
  users
  |> list.unique
  |> list.flat_map(guild_state.user_entries(step.state, _))
  |> sync(step, ctx, _)
}

fn sync(step: Step, ctx: Ctx, targets: List(#(VoiceKey, Entry))) -> Step {
  list.fold(targets, step, fn(acc, pair) {
    let #(key, value) = pair
    case store.has_key(acc.state.states, key), entry.channel(value) {
      False, _ | True, None -> acc
      True, Some(channel) -> sync_one(acc, ctx, key, value, channel)
    }
  })
}

fn sync_one(
  acc: Step,
  ctx: Ctx,
  key: VoiceKey,
  value: Entry,
  channel: ChannelId,
) -> Step {
  let user = voice_key.user(key)
  let kept =
    {
      guild_state.has_base_access(ctx, acc.state, user, channel)
      || {
        guild_state.is_stage(ctx, channel)
        && guild_state.can_view_and_connect(ctx, user, channel)
      }
    }
    && !guild_state.age_refused(ctx, value, channel)
  case kept, entry.is_p2p(value) {
    False, True -> lifecycle.remove_one(acc, ctx, key, value)
    False, False -> {
      guild_state.spawn_force_disconnect_bound(
        acc.state.guild,
        value,
        guild_state.nonce_of(acc.state, value),
      )
      acc
    }
    True, _ -> refresh_kept(acc, ctx, key, value, user, channel)
  }
}

fn refresh_kept(
  acc: Step,
  ctx: Ctx,
  key: VoiceKey,
  value: Entry,
  user: UserId,
  channel: ChannelId,
) -> Step {
  let perms = guild_state.voice_permissions(ctx, acc.state, user, channel)
  case guild_state.v2_rules(value) {
    True -> refresh_v2(acc, ctx, key, value, channel, perms)
    False -> refresh_livekit(acc, ctx, key, value, channel, perms)
  }
}

fn refresh_livekit(
  acc: Step,
  ctx: Ctx,
  key: VoiceKey,
  value: Entry,
  channel: ChannelId,
  perms: token.Permissions,
) -> Step {
  let acc = case perms.can_stream {
    True -> acc
    False -> drop_streams(acc, key, value, channel, True, True).0
  }
  permissions.push_member_voice(
    ctx,
    acc.state.guild,
    channel,
    value,
    entry.has(value, voice_state.Mute),
    entry.has(value, voice_state.Deaf),
    perms,
  )
  acc
}

fn refresh_v2(
  acc: Step,
  ctx: Ctx,
  key: VoiceKey,
  value: Entry,
  channel: ChannelId,
  perms: token.Permissions,
) -> Step {
  let stage = guild_state.is_stage(ctx, channel)
  let refreshed = refresh_flags(acc.state, ctx, value, perms, stage)
  let acc = case refreshed == value {
    True -> acc
    False ->
      acc
      |> guild_state.map_state(fn(state) {
        State(..state, states: store.put(state.states, key, refreshed))
      })
      |> guild_state.broadcast(refreshed, Some(channel))
  }
  let value = refreshed
  let acc = case stage, perms.can_stream {
    True, False -> drop_streams(acc, key, value, channel, True, True).0
    _, _ -> acc
  }
  permissions.push_member_voice(
    ctx,
    acc.state.guild,
    channel,
    value,
    entry.has(value, voice_state.Mute),
    entry.has(value, voice_state.Deaf),
    perms,
  )
  acc
}

fn refresh_flags(
  state: guild_state.State,
  ctx: Ctx,
  value: Entry,
  perms: token.Permissions,
  stage: Bool,
) -> Entry {
  let voiced = guild_state.member_voice(state, ctx, value)
  let voiced = case voiced == value {
    True -> value
    False -> entry.bump(voiced)
  }
  case stage {
    True -> voiced
    False ->
      entry.set_flags(
        voiced,
        guild_state.apply_permissions(entry.flags(voiced), perms),
      )
  }
}

pub fn clear_streams(
  step: Step,
  user: UserId,
  channel: ChannelId,
  connection: ConnectionId,
  stream: Bool,
  video: Bool,
) -> #(Step, Int) {
  guild_state.user_entries(step.state, user)
  |> list.filter(fn(pair) {
    voice_key.connection(pair.0) == connection
    && entry.channel(pair.1) == Some(channel)
  })
  |> list.fold(#(step, 0), fn(acc, pair) {
    let #(next, changed) =
      drop_streams(acc.0, pair.0, pair.1, channel, stream, video)
    #(next, acc.1 + changed)
  })
}

fn drop_streams(
  step: Step,
  key: VoiceKey,
  value: Entry,
  channel: ChannelId,
  stream: Bool,
  video: Bool,
) -> #(Step, Int) {
  let cleared = entry.without_streams(value, stream, video)
  case cleared == value {
    True -> #(step, 0)
    False -> #(
      step
        |> guild_state.map_state(fn(state) {
          State(..state, states: store.put(state.states, key, cleared))
        })
        |> guild_state.broadcast(cleared, Some(channel)),
      1,
    )
  }
}
