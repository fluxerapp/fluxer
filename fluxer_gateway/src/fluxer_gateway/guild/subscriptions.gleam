// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/clock
import fluxer_gateway/core/id
import fluxer_gateway/core/json_tree
import fluxer_gateway/core/session.{type ClientOp, type SessionRef}
import fluxer_gateway/guild/dispatch/send
import fluxer_gateway/guild/list_pacer
import fluxer_gateway/guild/metrics as guild_metrics
import fluxer_gateway/guild/presence/row
import fluxer_gateway/guild/presence/rows
import fluxer_gateway/guild/sessions as table
import fluxer_gateway/guild/sessions/entry
import fluxer_gateway/guild/sessions/passive
import fluxer_gateway/guild/sessions/presence as session_presence
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import fluxer_gateway/guild/subscriptions/mutual_channels
import fluxer_gateway/guild/subscriptions/unified.{type GuildSubscription}
import fluxer_gateway/guild/threads as guild_threads
import fluxer_gateway/guild/visitors
import fluxer_gateway/member_list
import fluxer_gateway/perms
import fluxer_gateway/telemetry/metrics as telemetry
import gleam/dynamic.{type Dynamic}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import logging

const guild_keys = [
  "active", "sync", "typing", "member_list_channels", "members",
  "focused_channel_id", "threads", "thread_member_lists",
]

pub fn handle(state: GuildState, ref: SessionRef, op: ClientOp) -> GuildState {
  case op {
    session.LazyRequest(data) ->
      case parse(state, data) {
        Some(subscription) -> apply(state, ref, subscription)
        None -> state
      }
    _ -> state
  }
}

fn parse(state: GuildState, data: Dynamic) -> Option(GuildSubscription) {
  let parsed = json_tree.from_term(data)
  let guild = id.guild_id_to_int(guild_state.guild_id(state))
  case
    unified.for_guild(parsed, guild),
    list.any(guild_keys, fn(key) { json_tree.field(parsed, key) != Error(Nil) })
  {
    Some(subscription), _ -> Some(subscription)
    None, True -> Some(unified.parse(parsed))
    None, False -> None
  }
}

pub fn is_member_session(state: GuildState, ref: SessionRef) -> Bool {
  table.get_key(
    guild_state.sessions(state),
    session.session_id_to_string(ref.id),
  )
  != None
}

fn apply(
  state: GuildState,
  ref: SessionRef,
  subscription: GuildSubscription,
) -> GuildState {
  let key = session.session_id_to_string(ref.id)
  case table.get_key(guild_state.sessions(state), key) {
    None ->
      case subscription.focus {
        Some(focus) -> visitors.set_focus(state, key, focus)
        None -> state
      }
    Some(found) -> {
      let state = apply_activity(state, ref, found, subscription)
      let ordered = unified.ordered(subscription)
      let state =
        list.fold(subscription.channels, state, fn(acc, pair) {
          subscribe_list(acc, ref, pair.0, pair.1, ordered)
        })
      apply_rest(state, ref, key, subscription)
    }
  }
}

fn apply_activity(
  state: GuildState,
  ref: SessionRef,
  found: entry.Entry,
  subscription: GuildSubscription,
) -> GuildState {
  let was_active = !entry.is_passive(found)
  let #(state, changed) = case subscription.active {
    Some(True) -> #(passive.set_active(state, ref.id), !was_active)
    Some(False) -> #(passive.set_passive(state, ref.id), was_active)
    None -> #(state, False)
  }
  let state = case subscription.sync_nonce {
    Some(nonce) -> passive.renew_sync(state, ref.id, nonce)
    None -> state
  }
  case subscription.sync || changed {
    True -> passive.send_guild_sync(state, ref.id)
    False -> state
  }
}

fn apply_rest(
  state: GuildState,
  ref: SessionRef,
  key: String,
  subscription: GuildSubscription,
) -> GuildState {
  let state = case subscription.members {
    Some(members) -> update_members(state, ref, members)
    None -> state
  }
  let state = case subscription.typing {
    Some(flag) -> passive.set_typing(state, ref.id, Some(flag))
    None -> state
  }
  case subscription.threads, subscription.thread_member_lists {
    None, None -> state
    threads, lists ->
      guild_threads.update_subscriptions(state, key, threads, lists)
  }
}

pub fn serve(state: GuildState, entries: List(list_pacer.Entry)) -> GuildState {
  let began = clock.monotonic_ms()
  let #(state, wanted) =
    list.fold(entries, #(state, []), fn(acc, found) {
      let #(state, wanted) = acc
      prepare(state, found, wanted)
    })
  let state = case list.reverse(wanted) {
    [] -> state
    wanted -> subscribe_many(state, wanted, began)
  }
  let now = clock.monotonic_ms()
  let #(served, coalesced) =
    list.fold(entries, #(0, 0), fn(acc, found) {
      let requests = list_pacer.requests(found)
      list.each(requests, fn(request) {
        telemetry.observe_ms(lazy_request_ms, [], now - request.at_ms)
      })
      let count = list.length(requests)
      let resync = case found.resync {
        True -> 1
        False -> 0
      }
      #(acc.0 + count + resync, acc.1 + int.max(0, count - 1))
    })
  telemetry.counter(list_pacer.served_total, [], served)
  case coalesced {
    0 -> Nil
    _ -> telemetry.counter(list_pacer.coalesced_total, [], coalesced)
  }
  state
}

pub const lazy_request_ms = "fluxer_gateway_guild_lazy_request_ms"

fn prepare(
  state: GuildState,
  found: list_pacer.Entry,
  wanted: List(member_list.Wanted),
) -> #(GuildState, List(member_list.Wanted)) {
  let ref = found.ref
  let key = session.session_id_to_string(ref.id)
  let #(state, pairs, ordered) =
    list.fold(list_pacer.requests(found), #(state, [], False), fn(acc, request) {
      let #(state, pairs, ordered) = acc
      case parse(state, request.data) {
        None -> acc
        Some(subscription) ->
          case table.get_key(guild_state.sessions(state), key) {
            None -> acc
            Some(entry) -> {
              let state =
                apply_activity(state, ref, entry, subscription)
                |> apply_rest(ref, key, subscription)
              let ordered = case subscription.channels {
                [] -> ordered
                _ -> unified.ordered(subscription)
              }
              #(state, list.append(pairs, subscription.channels), ordered)
            }
          }
      }
    })
  case is_member_session(state, ref) {
    False -> #(state, wanted)
    True -> {
      let current =
        member_list.subscribed_channel(guild_state.member_list(state), ref.id)
        |> option.map(id.channel_id_to_int)
      let outcome =
        list.fold(pairs, Held(current, [], False), fn(held, pair) {
          step_pair(state, ref, held, pair)
        })
      case outcome, current {
        Held(Some(channel_int), ranges, moved), _ if ranges != [] ->
          case outcome.channel != current || moved, id.channel_id(channel_int) {
            changed, Ok(channel) -> #(state, [
              member_list.Fresh(
                ref:,
                channel:,
                ranges:,
                full: found.resync || changed,
                ordered:,
              ),
              ..wanted
            ])
            _, Error(_) -> #(state, resync_current(found, wanted))
          }
        Held(None, _, True), Some(held) -> #(
          subscribe_list(state, ref, held, [], ordered),
          wanted,
        )
        _, _ -> #(state, resync_current(found, wanted))
      }
    }
  }
}

type Held {
  Held(channel: Option(Int), ranges: List(#(Int, Int)), moved: Bool)
}

fn step_pair(
  state: GuildState,
  ref: SessionRef,
  held: Held,
  pair: #(Int, List(#(Int, Int))),
) -> Held {
  let #(channel_int, ranges) = pair
  let allowed = case id.channel_id(channel_int) {
    Ok(channel) -> may_view_members(state, ref, channel)
    Error(_) -> False
  }
  case allowed, ranges {
    True, [_, ..] ->
      Held(
        channel: Some(channel_int),
        ranges:,
        moved: held.moved || held.channel != Some(channel_int),
      )
    _, [] if held.channel == Some(channel_int) ->
      Held(channel: None, ranges: [], moved: True)
    False, [_, ..] -> {
      guild_metrics.member_list_op(guild_metrics.Denied)
      held
    }
    _, _ -> held
  }
}

fn resync_current(
  found: list_pacer.Entry,
  wanted: List(member_list.Wanted),
) -> List(member_list.Wanted) {
  case found.resync {
    True -> [member_list.Current(found.ref), ..wanted]
    False -> wanted
  }
}

fn subscribe_many(
  state: GuildState,
  wanted: List(member_list.Wanted),
  began: Int,
) -> GuildState {
  case
    member_list.subscribe_many(
      guild_state.member_list(state),
      wanted,
      rows.lookup(state),
    )
  {
    Ok(dispatches) -> {
      let elapsed = clock.monotonic_ms() - began
      let count = list.length(wanted)
      list.each(wanted, fn(found) {
        case found {
          member_list.Fresh(ranges:, ..) ->
            guild_metrics.member_list_subscribed(
              list.length(ranges),
              elapsed / count,
            )
          member_list.Current(..) -> Nil
        }
      })
      send.list_dispatches(state, dispatches)
    }
    Error(error) -> {
      telemetry.counter(
        "fluxer_gateway_guild_member_list_errors_total",
        [#("reason", error_kind(error))],
        1,
      )
      logging.log(
        logging.Warning,
        "guild "
          <> id.guild_id_to_string(guild_state.guild_id(state))
          <> ": member list batch subscribe failed for "
          <> int.to_string(list.length(wanted))
          <> " sessions",
      )
    }
  }
  state
}

fn error_kind(error: member_list.MemberListError) -> String {
  case error {
    member_list.ListBadInput(_) -> "bad_input"
    member_list.ListBroken -> "broken"
  }
}

fn subscribe_list(
  state: GuildState,
  ref: SessionRef,
  channel_int: Int,
  ranges: List(#(Int, Int)),
  ordered: Bool,
) -> GuildState {
  case id.channel_id(channel_int) {
    Ok(channel_id) -> {
      let members = guild_state.member_list(state)
      let outcome = case may_view_members(state, ref, channel_id), ranges {
        True, _ -> {
          let began = clock.monotonic_ms()
          let outcome =
            member_list.subscribe(
              members,
              ref,
              channel_id,
              ranges,
              ordered,
              rows.lookup(state),
            )
          guild_metrics.member_list_subscribed(
            list.length(ranges),
            clock.monotonic_ms() - began,
          )
          outcome
        }
        False, [] ->
          case member_list.subscribed_channel(members, ref.id) {
            Some(current) if current == channel_id -> {
              guild_metrics.member_list_op(guild_metrics.Unsubscribe)
              member_list.unsubscribe(members, ref.id)
            }
            _ -> Ok([])
          }
        False, _ -> {
          guild_metrics.member_list_op(guild_metrics.Denied)
          Ok([])
        }
      }
      case outcome {
        Ok(dispatches) -> send.list_dispatches(state, dispatches)
        Error(error) -> report_list_error(state, ref, channel_id, error)
      }
      state
    }
    Error(_) -> state
  }
}

fn report_list_error(
  state: GuildState,
  ref: SessionRef,
  channel_id: id.ChannelId,
  error: member_list.MemberListError,
) -> Nil {
  let kind = error_kind(error)
  let detail = case error {
    member_list.ListBadInput(reason) -> reason
    member_list.ListBroken -> "member list unavailable"
  }
  telemetry.counter(
    "fluxer_gateway_guild_member_list_errors_total",
    [#("reason", kind)],
    1,
  )
  logging.log(
    logging.Warning,
    "guild "
      <> id.guild_id_to_string(guild_state.guild_id(state))
      <> ": member list subscribe failed for session "
      <> session.session_id_to_string(ref.id)
      <> " channel "
      <> id.channel_id_to_string(channel_id)
      <> ": "
      <> kind
      <> " ("
      <> detail
      <> ")",
  )
}

fn may_view_members(
  state: GuildState,
  ref: SessionRef,
  channel_id: id.ChannelId,
) -> Bool {
  let reader = guild_state.perms_reader(state)
  perms.can_view(reader, ref.user, channel_id) == Ok(True)
  && perms.can_view_members(reader, ref.user, channel_id) == Ok(True)
}

fn update_members(
  state: GuildState,
  ref: SessionRef,
  requested: List(Int),
) -> GuildState {
  let members = mutual_channels.filter(state, ref.user, requested)
  let #(sessions, added, removed) =
    table.replace_subscriptions(
      guild_state.sessions(state),
      session.session_id_to_string(ref.id),
      members,
    )
  let #(known, fresh) = list.partition(added, table.is_interested(sessions, _))
  let state =
    guild_state.set_sessions(
      state,
      list.fold(fresh, sessions, table.delete_row),
    )
  let guild = guild_state.guild_id(state)
  list.each(known, fn(user) {
    case table.presence_row(sessions, user) {
      Some(found) ->
        send.deliver(
          state,
          [ref],
          "PRESENCE_UPDATE",
          row.update_payload(found, guild),
        )
      None -> Nil
    }
  })
  let #(state, changes) = session_presence.watch(state, added)
  rows.apply_engagement(state, changes)
  |> session_presence.release(removed)
}
