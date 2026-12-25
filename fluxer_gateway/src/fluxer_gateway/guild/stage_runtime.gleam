// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type ChannelId}
import fluxer_gateway/core/permissions
import fluxer_gateway/core/stage_event
import fluxer_gateway/guild/dispatch
import fluxer_gateway/guild/dispatch/filter
import fluxer_gateway/guild/dispatch/send
import fluxer_gateway/guild/sessions as table
import fluxer_gateway/guild/sessions/entry.{type Entry}
import fluxer_gateway/guild/stage_view
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import fluxer_gateway/guild/voice_fanout.{type Fanout}
import fluxer_gateway/perms/audience
import fluxer_gateway/session/control
import fluxer_gateway/voice/engine
import fluxer_gateway/voice/guild_state as voice_state
import fluxer_gateway/voice/stage/env.{type Effect} as stage_env
import gleam/list
import gleam/option.{Some}
import gleam/set

pub fn deliver(
  state: GuildState,
  fanout: Fanout,
  effects: List(Effect),
) -> #(
  GuildState,
  Fanout,
  List(fn(voice_state.Step, voice_state.Ctx) -> voice_state.Step),
) {
  list.fold(effects, #(state, fanout, []), fn(acc, effect) {
    let #(state, fanout, bodies) = acc
    case effect {
      stage_env.OnVoice(body) -> #(state, fanout, [body, ..bodies])
      stage_env.AudienceState(channel:, user:, connection:, present:, payload:) -> {
        let #(fanout, state) =
          voice_fanout.audience(
            fanout,
            state,
            channel,
            user,
            connection,
            present,
            payload,
          )
        #(state, fanout, bodies)
      }
      stage_env.Send(sessions, event, payload) -> {
        let refs =
          sessions
          |> list.filter_map(fn(key) {
            table.get_key(guild_state.sessions(state), key)
            |> option.to_result(Nil)
          })
          |> list.map(entry.ref)
        send.deliver(state, refs, event, payload)
        #(state, fanout, bodies)
      }
      stage_env.ToViewers(channel, event, payload, active_only) -> {
        let candidates = case stage_event.is_fluxer_only(event) {
          True -> stage_view.legacy_entries(state, active_only)
          False -> stage_view.capable_entries(state, active_only)
        }
        let #(state, recipients) =
          dispatch.viewers(state, event, channel, candidates)
        send.deliver(state, list.map(recipients, entry.ref), event, payload)
        #(state, fanout, bodies)
      }
      stage_env.ToModerators(channel, event, payloads) -> {
        let candidates = case stage_view.is_scoped(state, channel) {
          True -> stage_view.moderator_candidates(state, channel)
          False -> stage_view.legacy_entries(state, True)
        }
        let #(state, recipients) = stage_moderators(state, channel, candidates)
        let refs = list.map(recipients, entry.ref)
        list.each(payloads, fn(payload) {
          send.deliver(state, refs, event, payload)
        })
        #(state, fanout, bodies)
      }
      stage_env.Reject(key, reason) -> {
        case
          engine.reports_rejection(reason),
          table.get_key(guild_state.sessions(state), key)
        {
          True, Some(found) ->
            control.send(entry.ref(found), control.VoiceRejected(reason))
          _, _ -> Nil
        }
        #(state, fanout, bodies)
      }
    }
  })
  |> fn(found) { #(found.0, found.1, list.reverse(found.2)) }
}

fn stage_moderators(
  state: GuildState,
  channel: ChannelId,
  candidates: List(Entry),
) -> #(GuildState, List(Entry)) {
  let #(state, _, recipients) =
    list.fold(
      permissions.stage_moderator_grants(),
      #(state, set.new(), []),
      fn(acc, grant) {
        let #(state, keys, recipients) = acc
        let rest =
          list.filter(candidates, fn(found) {
            !set.contains(keys, entry.key(found))
          })
        let wanted = permissions.of([permissions.ViewChannel, ..grant])
        let #(state, matched) =
          filter.in_audience(state, channel, audience.ChannelBits(wanted), rest)
        let keys =
          list.fold(matched, keys, fn(keys, found) {
            set.insert(keys, entry.key(found))
          })
        #(state, keys, list.append(recipients, matched))
      },
    )
  #(state, recipients)
}
