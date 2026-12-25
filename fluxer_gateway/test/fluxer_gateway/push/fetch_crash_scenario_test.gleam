// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/settings.{Durations, PushDurations}
import fluxer_gateway/core/clock
import fluxer_gateway/push/fetch
import fluxer_gateway/push/recipients
import fluxer_gateway/push/settings as push_settings
import fluxer_gateway/push/throttle
import gleam/dict.{type Dict}
import gleam/erlang/process.{type Subject}
import gleam/int
import gleam/json
import gleam/list
import support/isolation
import support/push_api_stub.{type Call} as stub
import support/push_crash
import support/push_permit_probe as probe
import support/push_throttle

const fetch_module = "fluxer_gateway@push@fetch"

const recipients_module = "fluxer_gateway@push@recipients"

const reap_steps = 100

const reap_step_ms = 10

fn settings_rows(call: Call) -> stub.Reply {
  stub.data(
    json.object([
      #(
        "user_guild_settings",
        json.preprocessed_array(
          list.map(stub.user_ids(call), fn(_) {
            json.object([
              #("mobile_push", json.bool(True)),
              #("message_notifications", json.int(1)),
            ])
          }),
        ),
      ),
    ]),
  )
}

fn blocked_rows(call: Call) -> stub.Reply {
  stub.data(
    json.object(
      list.map(stub.user_ids(call), fn(user) {
        #(
          int.to_string(user),
          json.array([7], fn(other) { json.string(int.to_string(other)) }),
        )
      }),
    ),
  )
}

type Seen {
  Seen(kind: String, users: List(Int))
}

fn first_call_crashes(
  seen: Subject(Seen),
  kind: String,
  module: String,
  function: String,
  reply: fn(Call) -> stub.Reply,
) -> fn(Call) -> stub.Reply {
  let first = push_crash.once()
  use call <- stub.only(kind)
  process.send(
    seen,
    Seen(call.kind, list.sort(stub.user_ids(call), int.compare)),
  )
  case first() {
    True -> {
      let assert True = push_crash.kill_running(module, function) > 0
      Nil
    }
    False -> Nil
  }
  reply(call)
}

fn resolve(guild: Int, users: List(Int), wait_ms: Int) -> Dict(Int, fetch.Row) {
  fetch.resolve(guild:, users:, author: 0, deadline: clock.deadline_in(wait_ms))
}

fn reason(
  rows: Dict(Int, fetch.Row),
  user: Int,
) -> Result(fetch.Unresolved, Nil) {
  case dict.get(rows, user) {
    Ok(fetch.Unresolved(why)) -> Ok(why)
    _ -> Error(Nil)
  }
}

fn resolved(rows: Dict(Int, fetch.Row), user: Int) -> Bool {
  case dict.get(rows, user) {
    Ok(fetch.Resolved(found)) -> push_settings.mobile_push(found)
    _ -> False
  }
}

pub fn a_settings_fetcher_that_dies_mid_request_spares_the_caller_test() {
  push_throttle.calm(throttle.UserGuildSettings)
  let held = probe.held_count()
  let seen = process.new_subject()
  let api =
    stub.start(first_call_crashes(
      seen,
      "get_user_guild_settings",
      fetch_module,
      "fetch_chunk",
      settings_rows,
    ))
  let rows = resolve(7_200_001, [91, 92], 3000)
  assert reason(rows, 91) == Ok(fetch.WorkerLost)
  assert reason(rows, 92) == Ok(fetch.WorkerLost)
  let assert Ok(Seen(_, [91, 92])) = process.receive(seen, 100)
  let assert True = probe.eventually(fn() { probe.held_count() == held }, 100)
  let again = resolve(7_200_001, [91, 92], 3000)
  assert resolved(again, 91) && resolved(again, 92)
  let assert Ok(Seen(_, [91, 92])) = process.receive(seen, 100)
  let cached = resolve(7_200_001, [91, 92], 3000)
  assert resolved(cached, 91) && resolved(cached, 92)
  let assert Error(Nil) = process.receive(seen, 100)
  stub.stop(api)
}

pub fn a_fetch_past_its_deadline_reaps_its_workers_test() {
  push_throttle.calm(throttle.UserGuildSettings)
  isolation.set_durations(fn(durations) {
    Durations(
      ..durations,
      push: PushDurations(..durations.push, fetch_result_slack_ms: 50),
    )
  })
  let seen = process.new_subject()
  let guild = reap_frozen_fetch(7_200_002, 200, 6, seen)
  let api =
    stub.start({
      use call <- stub.only("get_user_guild_settings")
      process.send(seen, Seen(call.kind, stub.user_ids(call)))
      settings_rows(call)
    })
  let again = resolve(guild, [93], 3000)
  assert resolved(again, 93)
  let assert Ok(Seen(_, [93])) = process.receive(seen, 100)
  let cached = resolve(guild, [93], 3000)
  assert resolved(cached, 93)
  let assert Error(Nil) = process.receive(seen, 100)
  assert push_crash.mailbox_size(process.self()) == 0
  stub.stop(api)
}

fn reap_frozen_fetch(
  guild: Int,
  wait_ms: Int,
  attempts: Int,
  seen: Subject(Seen),
) -> Int {
  let held = probe.held_count()
  let froze = process.new_subject()
  let freeze_by = clock.monotonic_ms() + wait_ms
  let api =
    stub.start({
      use call <- stub.only("get_user_guild_settings")
      process.send(seen, Seen(call.kind, stub.user_ids(call)))
      let frozen = push_crash.freeze_running(fetch_module, "fetch_chunk")
      process.send(froze, frozen > 0 && clock.monotonic_ms() < freeze_by)
      settings_rows(call)
    })
  let started = clock.monotonic_ms()
  let deadline = clock.deadline_in(wait_ms)
  let out = process.new_subject()
  let _ =
    process.spawn_unlinked(fn() {
      let rows = fetch.resolve(guild:, users: [93], author: 0, deadline:)
      process.send(out, #(rows, clock.monotonic_ms()))
    })
  let assert Ok(#(rows, finished)) = await_reap(out, deadline, reap_steps)
  let elapsed = finished - started
  let left = push_crash.running(fetch_module, "fetch_chunk")
  let assert Ok(_) = process.receive(seen, 5000)
  let in_time = process.receive(froze, 5000) == Ok(True)
  stub.stop(api)
  let assert True = probe.eventually(fn() { probe.held_count() == held }, 100)
  case in_time || attempts <= 1 {
    False -> reap_frozen_fetch(guild + 1, wait_ms * 2, attempts - 1, seen)
    True -> {
      assert in_time
      assert elapsed >= wait_ms
      assert reason(rows, 93) == Ok(fetch.Timeout)
      assert left == []
      guild
    }
  }
}

fn await_reap(
  out: Subject(#(Dict(Int, fetch.Row), Int)),
  deadline: clock.Deadline,
  steps: Int,
) -> Result(#(Dict(Int, fetch.Row), Int), Nil) {
  case process.receive(out, clock.remaining_ms(deadline) + reap_step_ms) {
    Ok(reaped) -> Ok(reaped)
    Error(Nil) if steps <= 1 -> Error(Nil)
    Error(Nil) -> await_reap(out, deadline, steps - 1)
  }
}

pub fn a_blocked_ids_fetcher_that_dies_spares_the_caller_test() {
  push_throttle.calm(throttle.BlockedIds)
  let seen = process.new_subject()
  let api =
    stub.start(first_call_crashes(
      seen,
      "get_user_blocked_ids",
      recipients_module,
      "fetch_blocked_chunk",
      blocked_rows,
    ))
  let caller = process.new_subject()
  let pid =
    process.spawn_unlinked(fn() {
      process.send(caller, recipients.known_blocked([8_400_001, 8_400_002]))
    })
  let assert Ok(lost) = process.receive(caller, 3000)
  assert lost == dict.new()
  let assert True = probe.eventually(fn() { !process.is_alive(pid) }, 100)
  let assert Ok(Seen(_, [8_400_001, 8_400_002])) = process.receive(seen, 100)
  let again = recipients.known_blocked([8_400_001, 8_400_002])
  assert again == dict.from_list([#(8_400_001, [7]), #(8_400_002, [7])])
  let assert Ok(Seen(_, [8_400_001, 8_400_002])) = process.receive(seen, 100)
  let cached = recipients.known_blocked([8_400_001, 8_400_002])
  assert cached == again
  let assert Error(Nil) = process.receive(seen, 100)
  stub.stop(api)
}
