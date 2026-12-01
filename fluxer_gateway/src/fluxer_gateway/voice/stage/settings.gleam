// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/guild.{type GuildFacts}
import gleam/erlang/atom.{type Atom}
import gleam/int

@external(erlang, "application", "get_env")
fn get_env(app: Atom, key: Atom, default: a) -> a

fn int_env(key: String, default: Int) -> Int {
  get_env(atom.create("fluxer_gateway"), atom.create(key), default)
}

fn bool_env(key: String, default: Bool) -> Bool {
  get_env(atom.create("fluxer_gateway"), atom.create(key), default)
}

pub fn enabled() -> Bool {
  bool_env("stage_channels_enabled", False)
}

pub fn general_availability() -> Bool {
  bool_env("stage_channels_ga", False)
}

pub fn available(facts: GuildFacts) -> Bool {
  enabled()
  && !guild.has_feature(facts, "STAGE_CHANNELS_DISABLED")
  && { general_availability() || guild.has_feature(facts, "STAGE_CHANNELS") }
}

pub fn max_participants() -> Int {
  int_env("stage_max_participants", 50_000) |> int.clamp(1, 100_000)
}

pub fn guild_audience_max() -> Int {
  int_env("stage_guild_audience_max", 100_000) |> int.clamp(1, 1_000_000)
}

pub fn max_speakers() -> Int {
  int_env("stage_max_speakers", 50) |> int.clamp(1, 500)
}

pub fn request_queue_max() -> Int {
  int_env("stage_request_queue_max", 1000) |> int.clamp(1, 100_000)
}

pub fn join_rate() -> Int {
  int_env("stage_join_rate", 1000) |> int.clamp(1, 100_000)
}

pub fn shard_join_rate() -> Int {
  int_env("stage_shard_join_rate", 250) |> int.clamp(1, 100_000)
}

pub fn token_batch_ms() -> Int {
  int_env("stage_token_batch_ms", 25) |> int.clamp(1, 1000)
}

pub fn token_batch_size() -> Int {
  int_env("stage_token_batch_size", 200) |> int.clamp(1, 5000)
}

pub fn persist_flush_ms() -> Int {
  int_env("stage_persist_flush_ms", 1000) |> int.clamp(50, 60_000)
}

pub fn counts_ms(large: Bool) -> Int {
  case large {
    True -> int_env("stage_counts_large_ms", 10_000)
    False -> int_env("stage_counts_ms", 2000)
  }
  |> int.clamp(250, 120_000)
}

pub fn audience_list_ms() -> Int {
  int_env("stage_audience_list_ms", 1000) |> int.clamp(100, 60_000)
}

pub fn moderator_coalesce_ms() -> Int {
  int_env("stage_moderator_coalesce_ms", 500) |> int.clamp(50, 10_000)
}

pub fn auto_close_ms() -> Int {
  int_env("stage_auto_close_ms", 300_000) |> int.clamp(10_000, 86_400_000)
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
  int_env("stage_join_hold_ms", 3000) |> int.clamp(0, 4000)
}

pub fn watch_coalesce_ms() -> Int {
  int_env("stage_watch_coalesce_ms", 1000) |> int.clamp(50, 10_000)
}

pub fn moderator_grace_ms() -> Int {
  int_env("stage_moderator_grace_ms", 60_000) |> int.clamp(5000, 3_600_000)
}

pub fn max_watched() -> Int {
  2
}
