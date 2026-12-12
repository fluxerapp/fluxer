// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/api/client as api
import fluxer_gateway/core/clock
import fluxer_gateway/core/guild.{
  type GuildRef, type JoinReply, type JoinRequest, Join, JoinRequest, NotMember,
}
import fluxer_gateway/core/id.{type GuildId}
import fluxer_gateway/guild/inbox.{type Control}
import fluxer_gateway/guild/metrics as guild_metrics
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import fluxer_gateway/telemetry/metrics
import gleam/dict.{type Dict}
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/erlang/atom.{type Atom}
import gleam/erlang/process.{type Subject}
import gleam/int
import gleam/option.{None, Some}
import gleam/result
import logging

type Guard {
  Guard(level: Int, at: Int, users: Dict(Int, Int))
}

type Key {
  FluxerGuildMemberLookup
}

@external(erlang, "erlang", "get")
fn pd_get(key: Key) -> Dynamic

@external(erlang, "erlang", "put")
fn pd_put(key: Key, value: Guard) -> Dynamic

@external(erlang, "erlang", "is_tuple")
fn is_tuple(value: Dynamic) -> Bool

@external(erlang, "gleam_stdlib", "identity")
fn to_guard(value: Dynamic) -> Guard

@external(erlang, "application", "get_env")
fn get_int_env(app: Atom, key: Atom, default: Int) -> Int

fn setting(name: String, default: Int) -> Int {
  get_int_env(atom.create("fluxer_gateway"), atom.create(name), default)
}

pub fn start(
  state: GuildState,
  request: JoinRequest,
  reply: Subject(JoinReply),
) -> Bool {
  let now = clock.monotonic_ms()
  case take(id.user_id_to_int(request.session.user), now) {
    False -> {
      metrics.counter(guild_metrics.member_lookups, [#("result", "limited")], 1)
      False
    }
    True -> {
      let guild_id = guild_state.guild_id(state)
      let control = guild_state.control(state)
      let self_ref = guild_state.self_ref(state)
      let _ =
        process.spawn_unlinked(fn() {
          run(guild_id, control, self_ref, request, reply, now)
        })
      True
    }
  }
}

fn take(user: Int, now: Int) -> Bool {
  let full = int.max(setting("guild_member_lookup_burst", 5), 0) * 1000
  let period = int.max(setting("guild_member_lookup_period_ms", 2000), 1)
  let window = setting("guild_member_lookup_user_window_ms", 60_000)
  let guard = load(full, now)
  let level = int.min(full, guard.level + { now - guard.at } * 1000 / period)
  let users = dict.filter(guard.users, fn(_, at) { now - at < window })
  case dict.has_key(users, user) || level < 1000 {
    True -> {
      save(Guard(level:, at: now, users:))
      False
    }
    False -> {
      save(Guard(
        level: level - 1000,
        at: now,
        users: dict.insert(users, user, now),
      ))
      True
    }
  }
}

fn load(full: Int, now: Int) -> Guard {
  let found = pd_get(FluxerGuildMemberLookup)
  case is_tuple(found) {
    True -> to_guard(found)
    False -> Guard(level: full, at: now, users: dict.new())
  }
}

fn save(guard: Guard) -> Nil {
  let _ = pd_put(FluxerGuildMemberLookup, guard)
  Nil
}

fn run(
  guild_id: GuildId,
  control: Subject(Control),
  self_ref: GuildRef,
  request: JoinRequest,
  reply: Subject(JoinReply),
  started: Int,
) -> Nil {
  let user = request.session.user
  let timeout =
    int.min(
      setting("guild_member_lookup_timeout_ms", 3000),
      int.max(request.remaining_ms, 0),
    )
  let found =
    api.call(
      "guild_member",
      [#("guild_id", id.guild_json(guild_id)), #("user_id", id.user_json(user))],
      clock.deadline_in(timeout),
    )
    |> result.replace_error(Nil)
    |> result.try(fn(data) {
      decode.run(data, decode.at(["member"], decode.optional(decode.dynamic)))
      |> result.replace_error(Nil)
    })
  case found {
    Ok(Some(member)) -> {
      metrics.counter(
        guild_metrics.member_lookups,
        [#("result", "restored")],
        1,
      )
      logging.log(
        logging.Warning,
        "guild_member_restored_from_api: guild_id="
          <> id.guild_id_to_string(guild_id)
          <> " user_id="
          <> id.user_id_to_string(user),
      )
      process.send(control, inbox.Dispatch("GUILD_MEMBER_ADD", member))
      let elapsed = clock.monotonic_ms() - started
      guild.send(
        self_ref,
        Join(
          JoinRequest(..request, remaining_ms: request.remaining_ms - elapsed),
          reply,
        ),
      )
    }
    Ok(None) -> {
      metrics.counter(
        guild_metrics.member_lookups,
        [#("result", "not_member")],
        1,
      )
      process.send(reply, NotMember(request.attempt))
    }
    Error(Nil) -> {
      metrics.counter(guild_metrics.member_lookups, [#("result", "error")], 1)
      process.send(reply, NotMember(request.attempt))
    }
  }
}
