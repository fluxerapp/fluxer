// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import fluxer_gateway/core/clock
import fluxer_gateway/guild/push/admission.{type Admission}
import fluxer_gateway/guild/push/engagement.{type Change, type Engagement}
import fluxer_gateway/guild/push/grace
import fluxer_gateway/guild/push/guild_info
import fluxer_gateway/guild/push/masks
import fluxer_gateway/guild/push/plan.{type Capture, type Routed, Capture}
import fluxer_gateway/guild/push/profiles
import fluxer_gateway/guild/push/progress.{type Progress}
import fluxer_gateway/guild/push/state
import fluxer_gateway/push/fetch
import fluxer_gateway/push/message.{type MessageCreate}
import fluxer_gateway/push/metrics
import fluxer_gateway/push/permit
import fluxer_gateway/push/rule
import fluxer_gateway/push/server
import fluxer_gateway/push/settings.{type Settings}
import fluxer_gateway/util/spawn
import gleam/dict
import gleam/erlang/atom.{type Atom}
import gleam/erlang/process.{type Monitor, type Pid, type Subject}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set
import logging

fn settings_deadline_ms() -> Int {
  durations.guild().dispatch_settings_deadline_ms
}

pub type Message {
  Sync(engagement: Engagement)
  Changed(change: Change)
  Plan(seq: Int, capture: Capture)
  Stop
}

type Event {
  Received(Message)
  Query(state.HoldQuery)
  Down(process.Down)
}

type Worker {
  Worker(pid: Pid, seq: Int, started_ms: Int)
}

type Planner {
  Planner(
    owner: Monitor,
    engagement: Engagement,
    admission: Admission(Pid),
    workers: List(Worker),
    progress: Progress,
    handled: Int,
  )
}

@external(erlang, "erlang", "process_flag")
fn process_flag(flag: Atom, value: Atom) -> Atom

pub fn subject(pid: Pid) -> Subject(Message) {
  process.unsafely_create_subject(
    pid,
    atom.to_dynamic(atom.create("fluxer_gateway_guild_push_planner")),
  )
}

pub fn tell(link: Option(state.Planner), message: Message) -> Nil {
  case link {
    Some(found) -> process.send(subject(found.pid), message)
    None -> Nil
  }
}

pub fn start(
  owner: Pid,
  engagement: Engagement,
  progress: Progress,
  handled handled: Int,
) -> Pid {
  progress.set_handled(progress, handled)
  progress.set_open(progress, handled + 1)
  process.spawn_unlinked(fn() {
    loop(Planner(
      owner: process.monitor(owner),
      engagement:,
      admission: admission.new(),
      workers: [],
      progress:,
      handled:,
    ))
  })
}

fn loop(planner: Planner) -> Nil {
  let selector =
    process.new_selector()
    |> process.select_map(subject(process.self()), Received)
    |> process.select_map(state.holds_of(process.self()), Query)
    |> process.select_monitors(Down)
  case process.selector_receive_forever(selector) {
    Received(Stop) -> Nil
    Down(process.ProcessDown(monitor:, ..)) if monitor == planner.owner -> Nil
    Down(process.ProcessDown(pid:, ..)) ->
      loop(settle(
        Planner(
          ..planner,
          workers: list.filter(planner.workers, fn(found) { found.pid != pid }),
        ),
      ))
    Down(process.PortDown(..)) -> loop(planner)
    Query(state.ReleasedHolds(sessions:, reply:)) -> {
      process.send(
        reply,
        engagement.released_keys(planner.engagement, sessions),
      )
      loop(planner)
    }
    Received(Sync(engagement)) -> loop(Planner(..planner, engagement:))
    Received(Changed(change)) ->
      loop(
        Planner(
          ..planner,
          engagement: engagement.apply(planner.engagement, change),
        ),
      )
    Received(Plan(seq:, capture:)) -> {
      let capture =
        Capture(..capture, snapshot: engagement.snapshot(planner.engagement))
      let planner = run(planner, seq, capture)
      loop(settle(Planner(..planner, handled: seq)))
    }
  }
}

fn settle(planner: Planner) -> Planner {
  let now = clock.monotonic_ms()
  let workers =
    list.filter(planner.workers, fn(found) {
      now - found.started_ms < 3 * admission.max_age_ms()
    })
  let open =
    list.fold(workers, planner.handled + 1, fn(acc, found) {
      int.min(acc, found.seq)
    })
  progress.set_handled(planner.progress, planner.handled)
  progress.set_open(planner.progress, open)
  Planner(..planner, workers:)
}

fn run(planner: Planner, seq: Int, capture: Capture) -> Planner {
  case plan.is_light(capture) {
    False -> wide(planner, seq, capture, None)
    True ->
      case plan.work(capture) {
        plan.Idle -> planner
        plan.Narrow(_) as work -> {
          narrow(capture, work)
          planner
        }
        plan.Wide(_) as work -> wide(planner, seq, capture, Some(work))
      }
  }
}

fn narrow(capture: Capture, work: plan.Work) -> Nil {
  case guild_info.push_disabled(capture.info) {
    True -> Nil
    False ->
      case plan.routes(capture, work) {
        Ok(routes) ->
          list.each(routes, fn(route) {
            deliver(capture, route.0, route.1, False)
          })
        Error(reason) -> unavailable(capture, reason)
      }
  }
}

fn wide(
  planner: Planner,
  seq: Int,
  capture: Capture,
  work: Option(plan.Work),
) -> Planner {
  let now = clock.monotonic_ms()
  let #(verdict, pruned, counts) =
    admission.admit(
      planner.admission,
      now_ms: now,
      limits: admission.Limits(..admission.default_limits(), concurrency: 1),
      is_live: process.is_alive,
    )
  report_counts(counts)
  case verdict {
    admission.Drop -> {
      case option.lazy_unwrap(work, fn() { plan.work(capture) }) {
        plan.Narrow(_) as found -> narrow(capture, found)
        plan.Idle -> Nil
        plan.Wide(_) -> metrics.guild("dropped_at_limit")
      }
      Planner(
        ..planner,
        admission: admission.note_dropped(planner.admission, pruned),
      )
    }
    admission.Run ->
      start_worker(planner, seq, capture, work, pruned, None, now)
    admission.Wait(predecessor) ->
      start_worker(planner, seq, capture, work, pruned, Some(predecessor), now)
  }
}

fn report_counts(counts: admission.Counts) -> Nil {
  repeat(counts.queued, "queued")
  repeat(counts.slot_reclaimed, "slot_reclaimed")
  repeat(counts.slot_deduped, "slot_deduped")
}

fn repeat(times: Int, key: String) -> Nil {
  case times > 0 {
    True -> {
      metrics.guild(key)
      repeat(times - 1, key)
    }
    False -> Nil
  }
}

fn start_worker(
  planner: Planner,
  seq: Int,
  capture: Capture,
  work: Option(plan.Work),
  pruned: List(admission.Tracked(Pid)),
  gate: Option(Pid),
  now: Int,
) -> Planner {
  let #(worker, _) = spawn.monitored(fn() { run_wide(capture, work, gate) })
  metrics.guild("worker_started")
  Planner(
    ..planner,
    admission: admission.note_started(pruned, worker, now),
    workers: [Worker(worker, seq, now), ..planner.workers],
  )
}

fn run_wide(
  capture: Capture,
  work: Option(plan.Work),
  gate: Option(Pid),
) -> Nil {
  let _ = process_flag(atom.create("priority"), atom.create("low"))
  case guild_info.push_disabled(capture.info) {
    True -> metrics.guild("worker_completed")
    False ->
      case option.lazy_unwrap(work, fn() { plan.work(capture) }) {
        plan.Idle -> metrics.guild("worker_completed")
        plan.Narrow(_) as found -> {
          narrow(capture, found)
          metrics.guild("worker_completed")
        }
        plan.Wide(_) as found -> {
          wait_for_slot(gate)
          case permit.acquire(permit.GuildWide, admission.max_age_ms()) {
            Error(_) -> metrics.guild("permit_dropped")
            Ok(held) -> {
              scan(capture, found)
              permit.release(held)
              metrics.guild("worker_completed")
            }
          }
        }
      }
  }
}

fn wait_for_slot(gate: Option(Pid)) -> Nil {
  case gate {
    None -> Nil
    Some(predecessor) -> {
      let monitor = process.monitor(predecessor)
      let selector =
        process.new_selector()
        |> process.select_specific_monitor(monitor, fn(_) { Nil })
      case process.selector_receive(selector, admission.max_age_ms()) {
        Ok(Nil) -> Nil
        Error(Nil) -> {
          process.demonitor_process(monitor)
          Nil
        }
      }
    }
  }
}

fn scan(capture: Capture, work: plan.Work) -> Nil {
  case plan.routes(capture, work) {
    Ok(routes) ->
      list.each(routes, fn(route) { deliver(capture, route.0, route.1, True) })
    Error(reason) -> unavailable(capture, reason)
  }
}

fn unavailable(capture: Capture, reason: plan.Unavailable) -> Nil {
  let #(key, source) = case reason {
    plan.PermsUnavailable -> #("scan_perms_unavailable", "permission index")
    plan.MembersUnavailable -> #("scan_table_unavailable", "members table")
  }
  metrics.guild(key)
  logging.log(
    logging.Warning,
    "guild push skipped because the "
      <> source
      <> " was released before routing finished: guild_id="
      <> int.to_string(plan.guild_int(capture))
      <> " message_id="
      <> int.to_string(capture.message),
  )
}

fn deliver(
  capture: Capture,
  routed: Routed,
  forum: Bool,
  evaluate: Bool,
) -> Nil {
  case routed.eligible, routed.held {
    [], [] -> Nil
    _, _ -> {
      metrics.count_labelled(
        "guild_push_counters_total",
        [#("key", "planned_recipients")],
        list.length(routed.eligible) + list.length(routed.held),
      )
      let create = plan.build(capture, routed, forum)
      case routed.eligible, evaluate {
        [], _ -> Nil
        _, False -> server.handle_message_create(create)
        _, True -> evaluate_and_send(capture, create)
      }
      grace.hold(create, routed.held, capture.inbox)
    }
  }
}

fn evaluate_and_send(capture: Capture, create: MessageCreate) -> Nil {
  let guild = plan.guild_int(capture)
  let known = profiles.lookup_many(capture.profiles, create.recipients)
  let missing =
    list.filter_map(known, fn(pair) {
      case pair.1 {
        None -> Ok(pair.0)
        Some(_) -> Error(Nil)
      }
    })
  let fetch_started_ms = clock.monotonic_ms()
  let fetched =
    fetch.resolve(
      guild:,
      users: missing,
      author: create.author,
      deadline: clock.deadline_in(settings_deadline_ms()),
    )
  let canonical = plan.canonical(capture)
  let classes =
    dict.fold(fetched, [], fn(acc, user, row) {
      case row {
        fetch.Resolved(found) ->
          case
            profiles.put_fetched(
              capture.profiles,
              user,
              found,
              fetch_started_ms,
            )
          {
            True -> [
              state.FetchedClass(
                user:,
                settings: found,
                class: masks.class_of(found, canonical),
              ),
              ..acc
            ]
            False -> acc
          }
        fetch.Unresolved(_) -> acc
      }
    })
  case classes {
    [] -> Nil
    _ ->
      process.send(
        capture.inbox,
        state.ProfilesFetched(key: plan.mask_key(capture), classes:),
      )
  }
  let shape =
    rule.shape(
      data: create.data,
      guild:,
      channel: create.channel,
      author: create.author,
      guild_default_level: create.guild_default_level,
      large: create.large,
    )
  let #(direct, bulk) =
    classify(shape, create, known, clock.system_ms(), fn(user) {
      case dict.get(fetched, user) {
        Ok(fetch.Resolved(found)) -> Some(found)
        _ -> None
      }
    })
  send_class(create, direct, message.FilteredDirect)
  send_class(create, bulk, message.FilteredBulk)
}

pub fn classify(
  shape: rule.Shape,
  create: MessageCreate,
  known: List(#(Int, Option(Settings))),
  now_ms: Int,
  fetched: fn(Int) -> Option(Settings),
) -> #(List(Int), List(Int)) {
  let pass =
    Pass(
      shape:,
      create:,
      now_ms:,
      fetched:,
      roles: rule.reads_roles(shape),
      connected: rule.reads_connected(shape),
    )
  let defaults = settings.defaults()
  classify_loop(
    pass,
    list.reverse(known),
    [],
    [],
    defaults,
    rule.profile_verdict(shape, defaults),
  )
}

type Pass {
  Pass(
    shape: rule.Shape,
    create: MessageCreate,
    now_ms: Int,
    fetched: fn(Int) -> Option(Settings),
    roles: Bool,
    connected: Bool,
  )
}

fn classify_loop(
  pass: Pass,
  known: List(#(Int, Option(Settings))),
  direct: List(Int),
  bulk: List(Int),
  last: Settings,
  last_verdict: rule.ProfileVerdict,
) -> #(List(Int), List(Int)) {
  case known {
    [] -> #(direct, bulk)
    [#(user, cached), ..rest] -> {
      let row = case cached {
        Some(_) -> cached
        None -> pass.fetched(user)
      }
      case row {
        None -> classify_loop(pass, rest, direct, bulk, last, last_verdict)
        Some(found) -> {
          let verdict = case found == last {
            True -> last_verdict
            False -> rule.profile_verdict(pass.shape, found)
          }
          let facts =
            rule.Facts(
              user:,
              settings: found,
              connected: pass.connected
                && set.contains(pass.create.connected, user),
              roles: case pass.roles {
                True ->
                  dict.get(pass.create.user_roles, user) |> result.unwrap([])
                False -> []
              },
            )
          case rule.complete(verdict, pass.shape, facts, now_ms: pass.now_ms) {
            rule.Eligible(reason) ->
              case rule.class(reason) {
                rule.Direct ->
                  classify_loop(
                    pass,
                    rest,
                    [user, ..direct],
                    bulk,
                    found,
                    verdict,
                  )
                rule.Bulk ->
                  classify_loop(
                    pass,
                    rest,
                    direct,
                    [user, ..bulk],
                    found,
                    verdict,
                  )
              }
            rule.Ineligible(_) ->
              classify_loop(pass, rest, direct, bulk, found, verdict)
          }
        }
      }
    }
  }
}

fn send_class(
  create: MessageCreate,
  users: List(Int),
  prefilter: message.Prefilter,
) -> Nil {
  case users {
    [] -> Nil
    _ ->
      server.handle_message_create(
        message.MessageCreate(..create, recipients: users, prefilter:),
      )
  }
}
