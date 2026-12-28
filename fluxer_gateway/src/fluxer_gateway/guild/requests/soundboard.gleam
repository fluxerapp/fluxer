// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/cluster/relay
import fluxer_gateway/core/raw_json
import fluxer_gateway/core/session.{type SessionRef}
import fluxer_gateway/guild/data
import fluxer_gateway/guild/sessions as table
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import gleam/option.{None, Some}

pub fn handle(state: GuildState, ref: SessionRef) -> GuildState {
  case table.get(guild_state.sessions(state), ref.id) {
    Some(_) ->
      relay.send(
        [ref],
        session.guild_dispatch(
          guild_state.guild_id(state),
          "SOUNDBOARD_SOUNDS",
          raw_json.object([
            #("guild_id", guild_state.guild_id_json(state)),
            #(
              "soundboard_sounds",
              data.soundboard_sounds_or_empty(guild_state.guild_data(state)),
            ),
          ]),
        ),
      )
    None -> Nil
  }
  state
}
