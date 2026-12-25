// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/stage_channels
import fluxer_gateway/core/guild.{type GuildFacts}
import gleam/erlang/atom.{type Atom}
import gleam/int

@external(erlang, "application", "get_env")
fn get_env(app: Atom, key: Atom, default: a) -> a

fn int_env(key: String, default: Int) -> Int {
  get_env(atom.create("fluxer_gateway"), atom.create(key), default)
}

pub fn available(facts: GuildFacts) -> Bool {
  !guild.has_feature(facts, "STAGE_CHANNELS_DISABLED")
}

pub fn max_participants() -> Int {
  stage_channels.current().max_participants |> int.clamp(1, 100_000)
}

pub fn guild_audience_max() -> Int {
  stage_channels.current().guild_audience_max |> int.clamp(1, 1_000_000)
}

pub fn max_speakers() -> Int {
  stage_channels.current().max_speakers |> int.clamp(1, 500)
}

pub fn request_queue_max() -> Int {
  stage_channels.current().request_queue_max |> int.clamp(1, 100_000)
}

pub fn request_queue_share_pct() -> Int {
  int_env("stage_request_queue_share_pct", 10) |> int.clamp(1, 100)
}

pub fn request_budget(audience: Int) -> Int {
  int.max(request_queue_max(), audience * request_queue_share_pct() / 100)
}

pub fn join_rate() -> Int {
  stage_channels.current().join_rate |> int.clamp(1, 100_000)
}

pub fn shard_join_rate() -> Int {
  stage_channels.current().shard_join_rate |> int.clamp(1, 100_000)
}

pub fn token_batch_ms() -> Int {
  stage_channels.current().token_batch_ms |> int.clamp(1, 1000)
}

pub fn token_batch_size() -> Int {
  stage_channels.current().token_batch_size |> int.clamp(1, 5000)
}

pub fn persist_flush_ms() -> Int {
  stage_channels.current().persist_flush_ms |> int.clamp(50, 60_000)
}

pub fn counts_ms(large: Bool) -> Int {
  case large {
    True -> stage_channels.current().counts_large_ms
    False -> stage_channels.current().counts_ms
  }
  |> int.clamp(250, 120_000)
}

pub fn audience_list_ms() -> Int {
  stage_channels.current().audience_list_ms |> int.clamp(100, 60_000)
}

pub fn moderator_coalesce_ms() -> Int {
  stage_channels.current().moderator_coalesce_ms |> int.clamp(50, 10_000)
}

pub fn auto_close_ms() -> Int {
  stage_channels.current().auto_close_ms |> int.clamp(10_000, 86_400_000)
}

pub fn idle_tick_ms() -> Int {
  int_env("stage_idle_tick_ms", 30_000) |> int.clamp(1000, 600_000)
}

pub fn pending_ttl_ms() -> Int {
  int_env("stage_pending_ttl_ms", 30_000) |> int.clamp(1000, 600_000)
}

pub fn disconnect_rate() -> Int {
  int_env("stage_disconnect_rate", 500) |> int.clamp(1, 100_000)
}

pub fn default_max_video_users() -> Int {
  300
}

pub fn large_guild_members() -> Int {
  int_env("stage_large_guild_members", 5000) |> int.clamp(1, 10_000_000)
}

pub fn join_hold_ms() -> Int {
  stage_channels.current().join_hold_ms |> int.clamp(0, 4000)
}

pub fn join_held_max_ms() -> Int {
  int_env("stage_join_held_max_ms", 60_000) |> int.clamp(1000, 60_000)
}

pub fn watch_coalesce_ms() -> Int {
  stage_channels.current().watch_coalesce_ms |> int.clamp(50, 10_000)
}

pub fn moderator_grace_ms() -> Int {
  stage_channels.current().moderator_grace_ms |> int.clamp(5000, 3_600_000)
}

pub fn max_watched() -> Int {
  2
}
