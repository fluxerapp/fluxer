// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/permissions
import fluxer_gateway/guild/dispatch
import fluxer_gateway/guild/dispatch/filter
import fluxer_gateway/guild/dispatch/send
import fluxer_gateway/guild/sessions as table
import fluxer_gateway/guild/sessions/entry
import fluxer_gateway/guild/stage_view
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import fluxer_gateway/perms/audience
import fluxer_gateway/session/control
import fluxer_gateway/voice/guild_state as voice_state
import fluxer_gateway/voice/p2p
import fluxer_gateway/voice/stage/env.{type Effect} as stage_env
import gleam/list
import gleam/option.{Some}

pub fn deliver(
  state: GuildState,
  effects: List(Effect),
) -> #(
  GuildState,
  List(fn(voice_state.Step, voice_state.Ctx) -> voice_state.Step),
) {
  list.fold(effects, #(state, []), fn(acc, effect) {
    let #(state, bodies) = acc
    case effect {
      stage_env.OnVoice(body) -> #(state, [body, ..bodies])
      stage_env.Send(sessions, event, payload) -> {
        let refs =
          sessions
          |> list.filter_map(fn(key) {
            table.get_key(guild_state.sessions(state), key)
            |> option.to_result(Nil)
          })
          |> list.map(entry.ref)
        send.deliver(state, refs, event, payload)
        #(state, bodies)
      }
      stage_env.ToViewers(channel, event, payload, active_only) -> {
        let #(state, recipients) =
          dispatch.viewers(
            state,
            event,
            channel,
            stage_view.capable_entries(state, active_only),
          )
        send.deliver(state, list.map(recipients, entry.ref), event, payload)
        #(state, bodies)
      }
      stage_env.ToModerators(channel, event, payloads) -> {
        let wanted =
          permissions.of([
            permissions.ViewChannel,
            permissions.ManageChannels,
            permissions.MuteMembers,
            permissions.MoveMembers,
          ])
        let candidates = case stage_view.is_scoped(state, channel) {
          True -> stage_view.moderator_candidates(state, channel)
          False -> stage_view.capable_entries(state, True)
        }
        let #(state, recipients) =
          filter.in_audience(
            state,
            channel,
            audience.ChannelBits(wanted),
            candidates,
          )
        let refs = list.map(recipients, entry.ref)
        list.each(payloads, fn(payload) {
          send.deliver(state, refs, event, payload)
        })
        #(state, bodies)
      }
      stage_env.Reject(key, reason) -> {
        case
          p2p.reports_rejection(reason),
          table.get_key(guild_state.sessions(state), key)
        {
          True, Some(found) ->
            control.send(entry.ref(found), control.VoiceRejected(reason))
          _, _ -> Nil
        }
        #(state, bodies)
      }
    }
  })
  |> fn(pair) { #(pair.0, list.reverse(pair.1)) }
}
