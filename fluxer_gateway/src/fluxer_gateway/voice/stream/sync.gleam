// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/guild_state.{
  type Ctx, type Pending, type Recent, type State, type Step, Recent,
}
import fluxer_gateway/voice/store.{type Store}
import fluxer_gateway/voice/stream/close
import fluxer_gateway/voice/stream/model
import gleam/list
import gleam/option.{Some}

pub fn held(state: State, now: Int) -> List(Entry) {
  holding(state)
  |> list.filter(fn(recent: Recent) {
    now - recent.disconnected_at < model.park_ms
  })
  |> list.map(fn(recent: Recent) { recent.entry })
}

fn lapsed(state: State, now: Int) -> List(Entry) {
  holding(state)
  |> list.filter(fn(recent: Recent) {
    now - recent.disconnected_at >= model.park_ms
  })
  |> list.map(fn(recent: Recent) { recent.entry })
}

fn holding(state: State) -> List(Recent) {
  store.values(state.recent)
  |> list.filter(fn(recent: Recent) {
    entry.is_fluxer_voice(recent.entry)
    && {
      entry.streaming(recent.entry)
      || entry.viewer_stream_keys(recent.entry) != []
    }
  })
}

pub fn reconcile(
  step: Step,
  ctx: Ctx,
  before: Store(Entry),
  before_pending: Store(Pending),
) -> Step {
  let pending_entries = fn(found: Store(Pending)) {
    list.map(store.values(found), fn(pending: Pending) { pending.entry })
  }
  let held = held(step.state, ctx.now_ms)
  let model.Reconciled(
    rewrites:,
    parked:,
    notices:,
    closes:,
    consumed:,
    superseded:,
  ) =
    model.reconcile_pending(
      store.values(before),
      pending_entries(before_pending),
      store.values(step.state.states),
      pending_entries(step.state.pending),
      held,
      lapsed(step.state, ctx.now_ms),
    )
  close.send(closes)
  case
    list.any(holding(step.state), fn(recent: Recent) {
      recent.disconnected_at == ctx.now_ms
    })
  {
    True -> ctx.notify_after(guild_state.CleanupAccess([]), model.park_ms)
    False -> Nil
  }
  let step =
    list.fold(rewrites, step, fn(step, updated) {
      let previous =
        guild_state.connected(step.state, entry.connection_id(updated))
      let step = guild_state.map_state(step, guild_state.put_entry(_, updated))
      case previous {
        Ok(old) ->
          case
            entry.flags(old) != entry.flags(updated),
            entry.viewer_stream_keys(old) != entry.viewer_stream_keys(updated),
            list.contains(superseded, entry.connection_id(updated)),
            entry.channel(old)
          {
            True, _, False, _ ->
              guild_state.broadcast(step, updated, entry.channel(old))
            False, True, False, Some(channel) ->
              guild_state.broadcast_to_participants(step, updated, channel)
            True, _, True, _ | False, True, True, _ ->
              guild_state.record(step, updated)
            False, _, _, _ -> step
          }
        Error(Nil) -> step
      }
    })
  let step =
    list.fold(parked, step, fn(step, updated) {
      guild_state.map_state(step, fn(state) {
        case guild_state.pending_of(state, entry.connection_id(updated)) {
          Ok(pending) ->
            guild_state.State(
              ..state,
              pending: store.put(
                state.pending,
                guild_state.pending_key(pending),
                guild_state.Pending(..pending, entry: updated),
              ),
            )
          Error(Nil) -> state
        }
      })
    })
  let step =
    guild_state.map_state(step, fn(state) {
      guild_state.State(
        ..state,
        recent: list.fold(consumed, state.recent, fn(recent, connection) {
          case store.by_connection(recent, connection) {
            Ok(#(key, found)) ->
              store.put(
                recent,
                key,
                Recent(..found, entry: entry.without_stream_state(found.entry)),
              )
            Error(Nil) -> recent
          }
        }),
      )
    })
  list.fold(notices, step, fn(step, notice) {
    guild_state.emit(step, guild_state.stream_notice(notice))
  })
}
