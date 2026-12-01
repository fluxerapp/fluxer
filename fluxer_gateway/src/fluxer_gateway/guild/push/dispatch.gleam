// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import fluxer_gateway/core/channel.{type Channel}
import fluxer_gateway/core/clock
import fluxer_gateway/core/guild.{type GuildFacts, type GuildRef}
import fluxer_gateway/core/id.{type GuildId}
import fluxer_gateway/core/packed_ids
import fluxer_gateway/core/role.{type Role}
import fluxer_gateway/core/session.{type SessionId, type SessionRef}
import fluxer_gateway/guild/members.{type MembersTable}
import fluxer_gateway/guild/push/admission
import fluxer_gateway/guild/push/engagement
import fluxer_gateway/guild/push/guild_info
import fluxer_gateway/guild/push/masks
import fluxer_gateway/guild/push/opt_in_loader
import fluxer_gateway/guild/push/opt_ins
import fluxer_gateway/guild/push/plan.{type Capture, Capture}
import fluxer_gateway/guild/push/planner
import fluxer_gateway/guild/push/profiles
import fluxer_gateway/guild/push/progress
import fluxer_gateway/guild/push/state.{Planner, Sent}
import fluxer_gateway/guild/push/thread_scope.{type ThreadScope}
import fluxer_gateway/guild/state/members as member_change
import fluxer_gateway/member_list.{type MemberList}
import fluxer_gateway/perms
import fluxer_gateway/push/message
import fluxer_gateway/push/metrics
import gleam/dynamic.{type Dynamic}
import gleam/erlang/process.{type Subject}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}

fn profile_sweep_ms() -> Int {
  durations.guild().dispatch_profile_sweep_ms
}

pub type GuildPush =
  state.GuildPush

pub type PushGuildMsg =
  state.GuildMessage

pub type PushInputs {
  PushInputs(
    facts: GuildFacts,
    reader: perms.Reader,
    model: perms.Model,
    list: MemberList,
    members: MembersTable,
    roles: List(Role),
    sessions: fn() -> List(SessionRef),
    session_refs: Int,
    self_ref: GuildRef,
  )
}

pub fn new(guild: GuildId) -> GuildPush {
  state.new(guild)
}

pub fn subject(push: GuildPush) -> Subject(PushGuildMsg) {
  push.inbox
}

pub fn set_info(
  push: GuildPush,
  name name: Option(String),
  default_message_notifications default_message_notifications: Int,
  disabled_operations disabled_operations: Int,
  channels channels: List(Channel),
) -> GuildPush {
  state.GuildPush(
    ..push,
    info: guild_info.from_channels(
      name,
      default_message_notifications,
      disabled_operations,
      channels,
    ),
  )
}

pub fn busy(push: GuildPush, admitted_by admitted_by_ms: Int) -> Bool {
  case push.planner {
    None -> False
    Some(link) -> {
      let open = progress.open(link.progress)
      let now = clock.monotonic_ms()
      list.any(link.sent, fn(sent) {
        sent.seq >= open
        && sent.at_ms <= admitted_by_ms
        && now - sent.at_ms < 3 * admission.max_age_ms()
      })
    }
  }
}

pub fn release(push: GuildPush) -> Nil {
  case push.planner {
    Some(link) -> process.demonitor_process(link.monitor)
    None -> Nil
  }
  case push.opt_in_loader {
    Some(#(pid, monitor)) -> {
      process.demonitor_process(monitor)
      process.send(opt_in_loader.subject(pid), opt_in_loader.Stop)
    }
    None -> Nil
  }
  planner.tell(push.planner, planner.Stop)
  profiles.release(push.profiles)
}

pub fn planner_down(
  push: GuildPush,
  monitor: process.Monitor,
) -> Result(GuildPush, Nil) {
  case push.opt_in_loader {
    Some(#(_, found)) if found == monitor -> {
      metrics.guild("opt_ins_loader_down")
      Ok(state.GuildPush(..push, opt_in_loader: None))
    }
    _ -> link_down(push, monitor)
  }
}

fn link_down(
  push: GuildPush,
  monitor: process.Monitor,
) -> Result(GuildPush, Nil) {
  case push.planner {
    Some(link) if link.monitor == monitor -> {
      metrics.guild("planner_restarted")
      let handled = progress.handled(link.progress)
      let again =
        list.filter(link.sent, fn(sent) {
          sent.seq > handled && !{ sent.seq == handled + 1 && sent.resent }
        })
      let lost = int.max(0, link.seq - handled - list.length(again))
      case lost > 0 {
        True ->
          metrics.count_labelled(
            "guild_push_counters_total",
            [#("key", "planner_lost")],
            lost,
          )
        False -> Nil
      }
      let fresh = spawn_planner(push, handled)
      let again =
        list.sort(again, fn(a, b) { int.compare(a.seq, b.seq) })
        |> list.map(fn(sent) {
          case sent.resend {
            Some(resend) -> resend(fresh.pid)
            None -> Nil
          }
          Sent(..sent, resent: True)
        })
      Ok(
        state.GuildPush(
          ..push,
          planner: Some(Planner(..fresh, seq: link.seq, sent: again)),
        ),
      )
    }
    _ -> Error(Nil)
  }
}

pub fn apply_info(push: GuildPush, event: String, data: Dynamic) -> GuildPush {
  state.GuildPush(..push, info: guild_info.apply_event(push.info, event, data))
}

pub fn watch(
  push: GuildPush,
  members: MembersTable,
  facts: GuildFacts,
) -> GuildPush {
  case
    !guild_info.push_disabled(push.info)
    && message.is_large(
      Some(message.large_guild(guild.member_count(facts), guild.features(facts))),
    )
  {
    True -> watch_opt_ins(push, members)
    False -> push
  }
}

fn watch_opt_ins(push: GuildPush, members: MembersTable) -> GuildPush {
  case push.opt_in_loader {
    Some(_) -> push
    None -> {
      let pid =
        opt_in_loader.start(
          process.self(),
          id.guild_id_to_int(push.guild),
          members,
          push.inbox,
        )
      state.GuildPush(..push, opt_in_loader: Some(#(pid, process.monitor(pid))))
    }
  }
}

pub fn member_changed(
  push: GuildPush,
  change: member_change.Change,
) -> GuildPush {
  case change {
    member_change.Added(user) -> refetch_opt_in(push, id.user_id_to_int(user))
    member_change.Removed(user) -> {
      let user = id.user_id_to_int(user)
      case push.opt_in_loader {
        None -> push
        Some(_) ->
          state.GuildPush(
            ..push,
            opt_ins: opt_ins.touch(
                push.opt_ins,
                user,
                opt_in_loader.stamp(),
                clock.monotonic_ms(),
              )
              |> opt_ins.set(user, None),
          )
      }
    }
    member_change.Updated(_) | member_change.Unchanged -> push
  }
}

fn refetch_opt_in(push: GuildPush, user: Int) -> GuildPush {
  case push.opt_in_loader {
    None -> push
    Some(#(pid, _)) -> {
      let opt_ins =
        opt_ins.touch(
          push.opt_ins,
          user,
          opt_in_loader.stamp(),
          clock.monotonic_ms(),
        )
      process.send(opt_in_loader.subject(pid), opt_in_loader.Refetch([user]))
      state.GuildPush(..push, opt_ins:)
    }
  }
}

pub fn on_event(
  push: GuildPush,
  inputs: PushInputs,
  event: String,
  data: Dynamic,
  thread: Option(ThreadScope),
) -> GuildPush {
  case event {
    "MESSAGE_CREATE" -> on_message(push, inputs, data, thread)
    _ -> push
  }
}

fn on_message(
  push: GuildPush,
  inputs: PushInputs,
  data: Dynamic,
  thread: Option(ThreadScope),
) -> GuildPush {
  case message.decode_data(data) {
    Error(Nil) -> push
    Ok(decoded) ->
      case
        message.suppresses_notifications(decoded),
        decoded.author.id,
        decoded.channel_id,
        decoded.id
      {
        False, Some(author), Some(channel), Some(message_id) -> {
          let capture =
            Capture(
              guild: push.guild,
              data: decoded,
              channel:,
              message: message_id,
              author:,
              thread:,
              snapshot: engagement.empty(),
              masks: None,
              reader: inputs.reader,
              model: inputs.model,
              members: inputs.members,
              list: inputs.list,
              roles: inputs.roles,
              facts: inputs.facts,
              info: push.info,
              profiles: push.profiles,
              inbox: push.inbox,
            )
          let push =
            push
            |> reregister_profiles(inputs.list)
            |> sweep_profiles(inputs.list)
            |> refresh_masks(capture)
          let #(push, all_packed) = case plan.is_large(capture) {
            False -> #(push, packed_ids.empty())
            True -> {
              let push = watch_opt_ins(push, inputs.members)
              let #(opt_ins, found) = opt_ins.candidates(push.opt_ins, channel)
              #(state.GuildPush(..push, opt_ins:), found)
            }
          }
          case push.info.default_level > 3 {
            True -> push
            False ->
              push
              |> current(inputs)
              |> send_plan(
                Capture(
                  ..capture,
                  masks: plan.masks_with(capture, fn() { all_packed }),
                ),
              )
          }
        }
        _, _, _, _ -> push
      }
  }
}

fn current(push: GuildPush, inputs: PushInputs) -> GuildPush {
  case engagement.revision(push.engagement) == Some(inputs.session_refs) {
    True -> push
    False -> {
      metrics.guild("snapshot_rebuilt")
      let engagement =
        engagement.rebuild(
          push.engagement,
          inputs.sessions(),
          inputs.session_refs,
        )
      planner.tell(push.planner, planner.Sync(engagement))
      state.GuildPush(..push, engagement:)
    }
  }
}

fn send_plan(push: GuildPush, capture: Capture) -> GuildPush {
  let link = running(push)
  let seq = link.seq + 1
  let resend = fn(pid) {
    process.send(planner.subject(pid), planner.Plan(seq:, capture:))
  }
  resend(link.pid)
  let now = clock.monotonic_ms()
  let open = progress.open(link.progress)
  let handled = progress.handled(link.progress)
  let sent =
    list.filter_map(link.sent, fn(sent) {
      case sent.seq >= open && now - sent.at_ms < 3 * admission.max_age_ms() {
        False -> Error(Nil)
        True if sent.seq <= handled -> Ok(Sent(..sent, resend: None))
        True -> Ok(sent)
      }
    })
  state.GuildPush(
    ..push,
    planner: Some(
      Planner(..link, seq:, sent: [
        Sent(seq:, at_ms: now, resend: Some(resend), resent: False),
        ..sent
      ]),
    ),
  )
}

fn running(push: GuildPush) -> state.Planner {
  case push.planner {
    Some(link) -> link
    None -> spawn_planner(push, 0)
  }
}

fn spawn_planner(push: GuildPush, seq: Int) -> state.Planner {
  let tracker = progress.new()
  let pid =
    planner.start(process.self(), push.engagement, tracker, handled: seq)
  Planner(
    pid:,
    monitor: process.monitor(pid),
    progress: tracker,
    seq:,
    sent: [],
  )
}

fn reregister_profiles(push: GuildPush, member_list: MemberList) -> GuildPush {
  profiles.ensure_registered(push.profiles)
  |> uncertain(member_list, _)
  push
}

fn sweep_profiles(push: GuildPush, member_list: MemberList) -> GuildPush {
  let now = clock.monotonic_ms()
  case now < push.next_profile_sweep_ms {
    True -> push
    False -> {
      uncertain(member_list, profiles.expire(push.profiles))
      state.GuildPush(..push, next_profile_sweep_ms: now + profile_sweep_ms())
    }
  }
}

fn uncertain(member_list: MemberList, users: List(Int)) -> Nil {
  case users {
    [] -> Nil
    _ -> {
      let _ =
        list.map(users, masks.class_update(_, masks.ClassUncertain))
        |> masks.update(member_list, _)
      Nil
    }
  }
}

fn refresh_masks(push: GuildPush, capture: Capture) -> GuildPush {
  let wanted = plan.mask_key(capture)
  case push.mask_key == Some(wanted) {
    True -> push
    False -> {
      let canonical = plan.canonical(capture)
      let mask_key =
        masks.refresh(capture.list, push.mask_key, wanted, fn() {
          profiles.all(push.profiles)
          |> list.map(fn(row) {
            masks.class_update(row.0, masks.class_of(row.1, canonical))
          })
        })
      state.GuildPush(..push, mask_key:)
    }
  }
}

pub fn on_permit(
  push: GuildPush,
  member_list: MemberList,
  present: fn(SessionId) -> Bool,
  message: PushGuildMsg,
) -> GuildPush {
  case message {
    state.ProfileSynced(user) -> {
      uncertain(member_list, [user])
      refetch_opt_in(push, user)
    }
    state.ProfilesFetched(key:, classes:) -> {
      let current = push.mask_key == Some(key)
      let applied =
        list.filter_map(classes, fn(fetched) {
          case profiles.lookup(push.profiles, fetched.user) {
            Some(settings) if settings == fetched.settings && current ->
              Ok(#(fetched.user, fetched.class))
            Some(settings) if settings == fetched.settings ->
              Ok(#(fetched.user, masks.ClassUncertain))
            _ -> Error(Nil)
          }
        })
      let _ =
        list.map(applied, fn(row) { masks.class_update(row.0, row.1) })
        |> masks.update(member_list, _)
      push
    }
    state.OptInsFetched(stamp:, started_ms:, rows:) ->
      state.GuildPush(
        ..push,
        opt_ins: opt_ins.fetched(
          push.opt_ins,
          stamp,
          started_ms,
          rows,
          clock.monotonic_ms(),
        ),
      )
    state.PlannerOf(reply:) -> {
      process.send(reply, option.map(push.planner, fn(link) { link.pid }))
      push
    }
    state.HeldSessions(sessions:, reply:) -> {
      let ids =
        list.filter_map(sessions, fn(text) {
          session.session_id_from_string(text)
        })
      let released =
        engagement.released_holds(push.engagement, ids)
        |> list.map(session.session_id_to_string)
      let present =
        list.filter(ids, present)
        |> list.map(session.session_id_to_string)
      process.send(reply, state.Holds(present:, released:))
      push
    }
  }
}
