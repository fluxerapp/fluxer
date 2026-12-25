// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/cluster/remote as cluster_remote
import fluxer_gateway/config/durations
import fluxer_gateway/core/id.{type GuildId}
import fluxer_gateway/core/node
import fluxer_gateway/guild/names
import gleam/erlang/atom.{type Atom}
import gleam/erlang/process.{type Pid, type Subject}

type Outcome {
  Reloaded
  NotRunning
  ReloadFailed
}

type ShardMessage {
  ReloadGuild(guild: GuildId, reply: Subject(Outcome))
}

@external(erlang, "erlang", "node")
fn pid_node(pid: Pid) -> Atom

pub fn on_node_of(owner: Pid, guild: GuildId, reply: Subject(Nil)) -> Nil {
  let target = node.from_atom(pid_node(owner))
  process.spawn_unlinked(fn() {
    let answer = process.new_subject()
    let sent =
      cluster_remote.send_named(
        target,
        names.shard(names.shard_of(guild)),
        ReloadGuild(guild, answer),
      )
    case sent {
      Ok(Nil) ->
        case
          process.receive(answer, durations.guild().freeze_resync_timeout_ms)
        {
          Ok(Reloaded) -> process.send(reply, Nil)
          Ok(NotRunning) | Ok(ReloadFailed) | Error(Nil) -> Nil
        }
      Error(_) -> Nil
    }
  })
  Nil
}
