// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/config/durations
import fluxer_gateway/config/rollout
import fluxer_gateway/core/error.{type GatewayError}
import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/session.{type SessionRef}
import fluxer_gateway/core/voice_key.{type ConnectionId, type VoiceKey}
import fluxer_gateway/core/voice_state
import fluxer_gateway/presence/client as presence
import fluxer_gateway/session/control
import fluxer_gateway/util/decode as edge
import fluxer_gateway/voice/api_work
import fluxer_gateway/voice/call/manager
import fluxer_gateway/voice/call/server as call_server
import fluxer_gateway/voice/call/state as call_state
import fluxer_gateway/voice/client_update.{
  type ViewerKeys, BadKeys, ClearKeys, KeepKeys, Keys,
}
import fluxer_gateway/voice/count_table
import fluxer_gateway/voice/dispatch_lane.{type Lane}
import fluxer_gateway/voice/e2ee
import fluxer_gateway/voice/engine
import fluxer_gateway/voice/entry.{type Entry, type Flags}
import fluxer_gateway/voice/geo.{type Geo}
import fluxer_gateway/voice/guild_state
import fluxer_gateway/voice/metrics as voice_metrics
import fluxer_gateway/voice/p2p
import fluxer_gateway/voice/permission_sync
import fluxer_gateway/voice/registry
import fluxer_gateway/voice/store.{type Store}
import fluxer_gateway/voice/stream_key
import fluxer_gateway/voice/token
import gleam/bool
import gleam/dict.{type Dict}
import gleam/dynamic/decode
import gleam/erlang/atom.{type Atom}
import gleam/erlang/process.{type Monitor, type Pid, type Subject}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/otp/actor
import gleam/result
import gleam/set.{type Set}

fn init_timeout_ms() -> Int {
  durations.voice().dm_server_init_timeout_ms
}

fn call_timeout_ms() -> Int {
  durations.voice().server_call_timeout_ms
}

fn handshake_timeout_ms() -> Int {
  durations.voice().server_handshake_timeout_ms
}

fn retry_sleep_ms() -> Int {
  durations.voice().server_retry_sleep_ms
}

fn orphan_grace_ms() -> Int {
  durations.voice().orphan_grace_ms
}

const connection_limit = 5

const join_retries = 10

const adopt_attempts = 3

pub type DmUpdate {
  DmUpdate(
    channel: Option(ChannelId),
    connection_id: Option(ConnectionId),
    flags: Flags,
    viewer_keys: ViewerKeys,
    geo: Geo,
    e2ee_capable: Bool,
    bot: Bool,
    p2p: Option(Bool),
    p2p_seq: Option(Int),
    country_code: Option(String),
    fluxer_voice: Bool,
    client_os: Option(engine.ClientOs),
    calls: List(ChannelId),
  )
}

pub opaque type Message {
  Update(DmUpdate)
  Forwarded(DmUpdate)
  ForceDisconnect(channel: ChannelId, connection_id: Option(ConnectionId))
  Converted(connection_id: ConnectionId)
  CallJoined(channel: ChannelId, call: Pid)
  CallMoved(channel: ChannelId, call: Pid)
  Down(process.Down)
  Adopted(view: call_state.View, session: SessionRef, reply: Subject(Bool))
  Detach(session: SessionRef)
  Close(session: SessionRef, keep_calls: Bool)
  OrphanExpired(connection: ConnectionId)
  Release(
    connection: ConnectionId,
    claimant: UserId,
    reply: Subject(Result(Entry, Nil)),
  )
}

type DmChannel {
  DmChannel(kind: Int, recipients: List(UserId))
}

type Dm {
  Dm(
    self: Subject(Message),
    calls: Subject(CallOp),
    session: SessionRef,
    session_monitor: Option(Monitor),
    states: Store(Entry),
    channels: Dict(Int, List(UserId)),
    watched: Dict(Pid, Watch),
    closed: Bool,
    orphans: Set(ConnectionId),
  )
}

type Watch {
  Watch(channel: ChannelId, monitor: Monitor, connections: Set(ConnectionId))
}

@external(erlang, "ets", "lookup")
fn ets_lookup(table: Atom, key: String) -> List(#(String, Subject(Message)))

@external(erlang, "ets", "insert_new")
fn ets_insert_new(table: Atom, row: #(String, Subject(Message))) -> Bool

@external(erlang, "ets", "delete_object")
fn ets_delete_object(table: Atom, row: #(String, Subject(Message))) -> Bool

fn key(ref: SessionRef) -> String {
  session.session_id_to_string(ref.id)
}

pub fn lookup(session: SessionRef) -> Result(Subject(Message), Nil) {
  lookup_key(key(session))
}

fn lookup_key(session_id: String) -> Result(Subject(Message), Nil) {
  let table = registry.dm_sessions_table()
  use <- bool.guard(!registry.exists(table), Error(Nil))
  case ets_lookup(table, session_id) {
    [#(_, subject)] ->
      case alive(subject) {
        True -> Ok(subject)
        False -> Error(Nil)
      }
    _ -> Error(Nil)
  }
}

fn alive(subject: Subject(Message)) -> Bool {
  case process.subject_owner(subject) {
    Ok(pid) -> process.is_alive(pid)
    Error(Nil) -> False
  }
}

pub fn ensure(session: SessionRef) -> Result(Subject(Message), Nil) {
  use <- result.lazy_or(lookup(session))
  case start(session) {
    Ok(subject) -> Ok(subject)
    Error(Nil) -> lookup(session)
  }
}

fn claim(table: Atom, row: #(String, Subject(Message)), attempts: Int) -> Bool {
  use <- bool.guard(ets_insert_new(table, row), True)
  use <- bool.guard(attempts <= 1, False)
  case ets_lookup(table, row.0) {
    [#(_, existing) as stale] ->
      case alive(existing) {
        True -> False
        False -> {
          ets_delete_object(table, stale)
          claim(table, row, attempts - 1)
        }
      }
    _ -> claim(table, row, attempts - 1)
  }
}

fn release(session: SessionRef, self: Subject(Message)) -> Nil {
  let table = registry.dm_sessions_table()
  case registry.exists(table) {
    True -> {
      ets_delete_object(table, #(key(session), self))
      Nil
    }
    False -> Nil
  }
}

fn start(session: SessionRef) -> Result(Subject(Message), Nil) {
  actor.new_with_initialiser(init_timeout_ms(), fn(self) {
    let selector =
      process.new_selector()
      |> process.select(self)
      |> process.select_map(call_state.notes(process.self()), noted)
      |> process.select_monitors(Down)
    let table = registry.dm_sessions_table()
    use Nil <- result.try(
      case registry.exists(table) && !claim(table, #(key(session), self), 3) {
        True -> Error("dm_session_already_registered")
        False -> Ok(Nil)
      },
    )
    let session_monitor =
      process.subject_owner(session.inbox)
      |> result.map(process.monitor)
      |> option.from_result
    use calls <- result.try(case start_call_worker(session, self) {
      Ok(calls) -> Ok(calls)
      Error(Nil) -> {
        release(session, self)
        Error("dm_call_worker_failed")
      }
    })
    actor.initialised(Dm(
      self:,
      calls:,
      session:,
      session_monitor:,
      states: store.new(),
      channels: dict.new(),
      watched: dict.new(),
      closed: False,
      orphans: set.new(),
    ))
    |> actor.selecting(selector)
    |> actor.returning(self)
    |> Ok
  })
  |> actor.on_message(handle)
  |> actor.start
  |> result.map(fn(started) {
    process.unlink(started.pid)
    started.data
  })
  |> result.replace_error(Nil)
}

pub fn update(subject: Subject(Message), update: DmUpdate) -> Nil {
  process.send(subject, Update(update))
}

pub fn close(
  subject: Subject(Message),
  session: SessionRef,
  keep_calls keep_calls: Bool,
) -> Nil {
  process.send(subject, Close(session, keep_calls))
}

pub fn detach(subject: Subject(Message), session: SessionRef) -> Nil {
  process.send(subject, Detach(session))
}

pub fn adopt(session: SessionRef, channels: List(ChannelId)) -> Nil {
  process.spawn_unlinked(fn() {
    list.each(channels, fn(channel) {
      case call_view(channel) {
        Some(view) ->
          case owned(session, view.connections) {
            [] -> Nil
            _ -> adopt_into(session, view, adopt_attempts)
          }
        None -> Nil
      }
    })
  })
  Nil
}

fn adopt_into(
  session: SessionRef,
  view: call_state.View,
  attempts: Int,
) -> Nil {
  case ensure(session) {
    Ok(subject) ->
      case hand_adopted(subject, session, view), attempts > 1 {
        True, _ -> Nil
        False, True -> adopt_into(session, view, attempts - 1)
        False, False -> Nil
      }
    Error(Nil) -> Nil
  }
}

fn hand_adopted(
  subject: Subject(Message),
  session: SessionRef,
  view: call_state.View,
) -> Bool {
  case process.subject_owner(subject) {
    Error(Nil) -> False
    Ok(owner) -> {
      let reply = process.new_subject()
      let monitor = process.monitor(owner)
      process.send(subject, Adopted(view:, session:, reply:))
      let selector =
        process.new_selector()
        |> process.select(reply)
        |> process.select_specific_monitor(monitor, fn(_) { False })
      let taken =
        process.selector_receive(selector, call_timeout_ms())
        |> result.unwrap(False)
      process.demonitor_process(monitor)
      taken
    }
  }
}

pub fn owned(session: SessionRef, connections: List(Entry)) -> List(Entry) {
  list.filter(connections, fn(value) {
    entry.user(value) == session.user
    && entry.session_id(value) == Some(key(session))
  })
}

fn handle(dm: Dm, message: Message) -> actor.Next(Dm, Message) {
  case message {
    Update(update) ->
      case update.channel {
        None ->
          case update.connection_id {
            None -> actor.continue(disconnect_all(dm))
            Some(conn) ->
              actor.continue(
                disconnect_one(dm, conn, update.calls) |> report(dm),
              )
          }
        Some(channel) ->
          actor.continue(connect(dm, channel, update, True) |> report(dm))
      }
    Forwarded(update) ->
      case dm.closed, update.channel {
        False, Some(channel) ->
          actor.continue(connect(dm, channel, update, False) |> report(dm))
        _, _ -> actor.continue(dm)
      }
    ForceDisconnect(channel, conn) ->
      after_close(force_disconnect(dm, channel, conn))
    Converted(conn) -> actor.continue(converted(dm, conn))
    CallJoined(channel, call) -> {
      let dm = watch_call(dm, channel, call)
      hold_orphans(dm, channel)
      actor.continue(dm)
    }
    CallMoved(channel, call) -> actor.continue(call_moved(dm, channel, call))
    Down(process.ProcessDown(monitor:, ..))
      if Some(monitor) == dm.session_monitor
    -> session_gone(dm, True)
    Down(process.ProcessDown(monitor:, pid:, reason:)) ->
      after_close(call_down(dm, pid, monitor, reason))
    Down(process.PortDown(..)) -> actor.continue(dm)
    Adopted(view:, session:, reply:) ->
      case dm.session.inbox == session.inbox {
        True -> {
          let dm = adopt_view(dm, view)
          process.send(reply, True)
          actor.continue(dm)
        }
        False -> {
          list.each(store.keys(dm.states), count_table.remove)
          unregister(dm)
          process.send(reply, False)
          actor.stop()
        }
      }
    Detach(session:) if session.inbox != dm.session.inbox -> actor.continue(dm)
    Detach(..) -> {
      list.each(store.keys(dm.states), count_table.remove)
      unregister(dm)
      actor.stop()
    }
    Close(session:, ..) if session.inbox != dm.session.inbox ->
      actor.continue(dm)
    Close(keep_calls:, ..) -> session_gone(dm, keep_calls)
    OrphanExpired(conn) -> after_close(expire_orphan(dm, conn))
    Release(connection:, claimant:, reply:) ->
      case
        dm.closed
        && claimant == user(dm)
        && set.contains(dm.orphans, connection),
        store.by_connection(dm.states, connection)
      {
        True, Ok(#(key, value)) -> {
          process.send(reply, Ok(value))
          after_close(
            Dm(
              ..dm,
              states: store.delete(dm.states, key),
              orphans: set.delete(dm.orphans, connection),
            ),
          )
        }
        _, _ -> {
          process.send(reply, Error(Nil))
          actor.continue(dm)
        }
      }
  }
}

fn session_gone(dm: Dm, keep_calls: Bool) -> actor.Next(Dm, Message) {
  use <- bool.guard(dm.closed, actor.continue(dm))
  option.map(dm.session_monitor, process.demonitor_process)
  let kept = case keep_calls {
    True -> orphan_candidates(dm)
    False -> []
  }
  let dm =
    Dm(
      ..disconnect_sparing(dm, kept),
      session_monitor: None,
      closed: True,
      orphans: set.from_list(kept),
    )
  list.each(kept, fn(conn) {
    process.send_after(dm.self, orphan_grace_ms(), OrphanExpired(conn))
  })
  store.keys(dm.states)
  |> list.map(voice_key.channel)
  |> list.unique
  |> list.each(hold_orphans(dm, _))
  after_close(dm)
}

fn orphan_candidates(dm: Dm) -> List(ConnectionId) {
  store.of_user(dm.states, user(dm))
  |> list.filter_map(fn(pair) {
    case
      entry.session_id(pair.1) == Some(session_text(dm))
      && entry.is_fluxer_voice(pair.1)
    {
      True -> Ok(voice_key.connection(pair.0))
      False -> Error(Nil)
    }
  })
}

fn hold_orphans(dm: Dm, channel: ChannelId) -> Nil {
  let held =
    store.in_channel(dm.states, channel)
    |> list.any(fn(pair) {
      set.contains(dm.orphans, voice_key.connection(pair.0))
    })
  case dm.closed && held {
    True -> process.send(dm.calls, HoldCall(channel))
    False -> Nil
  }
}

fn expire_orphan(dm: Dm, conn: ConnectionId) -> Dm {
  let held = set.contains(dm.orphans, conn)
  let dm = Dm(..dm, orphans: set.delete(dm.orphans, conn))
  case held, store.by_connection(dm.states, conn) {
    True, Ok(#(key, old)) -> {
      let dm = remove_connection(dm, #(key, old))
      release_connection(dm, key, lane_rules([old]), parting(old))
      guild_state.spawn_force_disconnect_expired(None, old, None)
      dm
    }
    _, _ -> dm
  }
}

fn after_close(dm: Dm) -> actor.Next(Dm, Message) {
  case dm.closed && store.is_empty(dm.states) {
    True -> {
      unregister(dm)
      actor.stop()
    }
    False -> actor.continue(dm)
  }
}

fn watch_call(dm: Dm, channel: ChannelId, call: Pid) -> Dm {
  let seen = held_by(dm, channel, call)
  case dict.get(dm.watched, call), store.in_channel(dm.states, channel) {
    Ok(watch), _ -> {
      let watch =
        Watch(..watch, connections: set.union(watch.connections, seen))
      Dm(..dm, watched: dict.insert(dm.watched, call, watch))
    }
    Error(Nil), [] -> dm
    Error(Nil), _ -> {
      let watch =
        Watch(channel:, monitor: process.monitor(call), connections: seen)
      Dm(..dm, watched: dict.insert(dm.watched, call, watch))
    }
  }
}

fn call_moved(dm: Dm, channel: ChannelId, call: Pid) -> Dm {
  let #(moved, kept) =
    dm.watched
    |> dict.to_list
    |> list.partition(fn(pair) {
      { pair.1 }.channel == channel && pair.0 != call
    })
  list.each(moved, fn(pair) {
    process.demonitor_process({ pair.1 }.monitor)
    process.send(dm.calls, MovedCall(from: pair.0, to: call))
  })
  let connections =
    list.fold(moved, set.new(), fn(acc, pair) {
      set.union(acc, { pair.1 }.connections)
    })
  let dm = Dm(..dm, watched: dict.from_list(kept))
  case moved, dict.get(dm.watched, call) {
    [], _ -> dm
    _, Ok(watch) -> {
      let watch =
        Watch(..watch, connections: set.union(watch.connections, connections))
      Dm(..dm, watched: dict.insert(dm.watched, call, watch))
    }
    _, Error(Nil) -> {
      let watch = Watch(channel:, monitor: process.monitor(call), connections:)
      Dm(..dm, watched: dict.insert(dm.watched, call, watch))
    }
  }
}

fn held_by(dm: Dm, channel: ChannelId, call: Pid) -> Set(ConnectionId) {
  let mine =
    store.in_channel(dm.states, channel)
    |> list.map(fn(pair) { voice_key.connection(pair.0) })
  use <- bool.guard(mine == [], set.new())
  let view = {
    use found <- result.try(
      manager.lookup(channel) |> result.replace_error(Nil),
    )
    use owner <- result.try(process.subject_owner(found))
    use <- bool.guard(owner != call, Error(Nil))
    call_server.get_state(found, call_timeout_ms())
  }
  case view {
    Ok(view) ->
      view.connections
      |> list.map(entry.connection_id)
      |> list.filter(list.contains(mine, _))
      |> set.from_list
    Error(Nil) -> set.new()
  }
}

fn call_down(
  dm: Dm,
  call: Pid,
  monitor: Monitor,
  reason: process.ExitReason,
) -> Dm {
  case dict.get(dm.watched, call) {
    Ok(watch) if watch.monitor == monitor -> {
      let dm = Dm(..dm, watched: dict.delete(dm.watched, call))
      let gone = held_in(dm, watch.channel, watch.connections)
      let vanished = is_noproc(reason) || call_server.soft_exit(reason)
      let exit = case is_handoff(reason), vanished, reason {
        True, _, _ -> HandedOff
        False, True, _ -> Vanished
        False, False, process.Normal -> Ended(watch.connections)
        False, False, _ ->
          case lane_rules(list.map(gone, fn(pair) { pair.1 })) {
            True ->
              Crashed(
                dropped: watch.connections,
                recipients: audience(dm, watch.channel),
                parting: list.flat_map(gone, fn(pair) { parting(pair.1) }),
              )
            False -> Ended(watch.connections)
          }
      }
      process.send(dm.calls, CallExited(watch.channel, call, exit))
      case exit {
        Ended(_) | Crashed(..) -> drop_connections(dm, gone)
        HandedOff | Vanished -> dm
      }
    }
    _ -> dm
  }
}

fn is_handoff(reason: process.ExitReason) -> Bool {
  case reason {
    process.Abnormal(term) -> {
      let shutdown = {
        use tag <- decode.field(0, atom.decoder())
        use detail <- decode.field(1, atom.decoder())
        decode.success(#(atom.to_string(tag), atom.to_string(detail)))
      }
      case decode.run(term, shutdown), decode.run(term, atom.decoder()) {
        Ok(#("shutdown", "handoff")), _ -> True
        _, Ok(tag) -> atom.to_string(tag) == "handoff"
        _, _ -> False
      }
    }
    process.Normal | process.Killed -> False
  }
}

fn is_noproc(reason: process.ExitReason) -> Bool {
  case reason {
    process.Abnormal(term) ->
      decode.run(term, atom.decoder()) == Ok(atom.create("noproc"))
    process.Normal | process.Killed -> False
  }
}

fn held_in(
  dm: Dm,
  channel: ChannelId,
  connections: Set(ConnectionId),
) -> List(#(VoiceKey, Entry)) {
  store.in_channel(dm.states, channel)
  |> list.filter(fn(pair) {
    set.contains(connections, voice_key.connection(pair.0))
  })
}

fn drop_connections(dm: Dm, gone: List(#(VoiceKey, Entry))) -> Dm {
  let keys = list.map(gone, fn(pair) { pair.0 })
  list.each(keys, count_table.remove)
  Dm(..dm, states: store.drop(dm.states, keys))
}

fn converted(dm: Dm, conn: ConnectionId) -> Dm {
  case store.by_connection(dm.states, conn) {
    Ok(#(key, value)) ->
      case entry.is_p2p(value) {
        True -> {
          let value = entry.to_sfu(value)
          count_table.upsert(value)
          Dm(..dm, states: store.put(dm.states, key, value))
        }
        False -> dm
      }
    Error(Nil) -> dm
  }
}

fn adopt_view(dm: Dm, view: call_state.View) -> Dm {
  let fresh =
    owned(dm.session, view.connections)
    |> list.filter_map(fn(value) {
      case store.has_connection(dm.states, entry.connection_id(value)) {
        True -> Error(Nil)
        False -> entry.key(value) |> result.map(fn(key) { #(key, value) })
      }
    })
  case fresh {
    [] -> dm
    _ -> {
      list.each(fresh, fn(pair) { count_table.upsert(pair.1) })
      let states =
        list.fold(fresh, dm.states, fn(acc, pair) {
          store.put(acc, pair.0, pair.1)
        })
      let recipients =
        list.filter(view.recipients, fn(other) { other != user(dm) })
      let channels =
        dict.insert(dm.channels, id.channel_id_to_int(view.channel), recipients)
      process.send(
        dm.calls,
        RebindCall(
          view.channel,
          session_text(dm),
          member(dm),
          list.map(fresh, fn(pair) { pair.1 }),
        ),
      )
      Dm(..dm, states:, channels:)
    }
  }
}

fn unregister(dm: Dm) -> Nil {
  release(dm.session, dm.self)
}

fn report(outcome: Result(Dm, GatewayError), fallback: Dm) -> Dm {
  case outcome {
    Ok(dm) -> dm
    Error(reason) -> {
      case engine.reports_rejection(reason) {
        True -> control.send(fallback.session, control.VoiceRejected(reason))
        False -> Nil
      }
      fallback
    }
  }
}

fn user(dm: Dm) -> UserId {
  dm.session.user
}

fn session_text(dm: Dm) -> String {
  key(dm.session)
}

fn disconnect_all(dm: Dm) -> Dm {
  disconnect_sparing(dm, [])
}

fn disconnect_sparing(dm: Dm, spared: List(ConnectionId)) -> Dm {
  let mine =
    store.of_user(dm.states, user(dm))
    |> list.filter(fn(pair) {
      {
        entry.session_id(pair.1) == None
        || entry.session_id(pair.1) == Some(session_text(dm))
      }
      && !list.contains(spared, voice_key.connection(pair.0))
    })
  let dm =
    Dm(..dm, states: store.drop(dm.states, list.map(mine, fn(pair) { pair.0 })))
  list.each(mine, fn(pair) { count_table.remove(pair.0) })
  mine
  |> list.map(fn(pair) { voice_key.channel(pair.0) })
  |> list.unique
  |> list.each(fn(channel) {
    let here =
      list.filter(mine, fn(pair) { voice_key.channel(pair.0) == channel })
    let kept = store.in_channel(dm.states, channel)
    let ordered =
      lane_rules(list.map(list.append(here, kept), fn(pair) { pair.1 }))
    case ordered, kept {
      False, _ | True, [] ->
        leave_call(
          dm,
          channel,
          ordered,
          list.flat_map(here, fn(pair) { parting(pair.1) }),
        )
      True, _ ->
        list.each(here, fn(pair) {
          drop_call(
            dm,
            channel,
            voice_key.connection(pair.0),
            True,
            parting(pair.1),
          )
        })
    }
  })
  dm
}

fn parting(value: Entry) -> List(Entry) {
  case entry.channel(value) {
    Some(_) -> [entry.disconnected(value)]
    None -> []
  }
}

fn lane_rules(values: List(Entry)) -> Bool {
  rollout.fluxer_voice_enabled() || list.any(values, entry.is_fluxer_voice)
}

fn leave_call(
  dm: Dm,
  channel: ChannelId,
  ordered: Bool,
  parting: List(Entry),
) -> Nil {
  case ordered {
    True ->
      process.send(dm.calls, LeaveCall(channel, audience(dm, channel), parting))
    False -> {
      spread(audience(dm, channel), parting)
      process.send(dm.calls, QuitCall(channel))
    }
  }
}

fn drop_call(
  dm: Dm,
  channel: ChannelId,
  conn: ConnectionId,
  ordered: Bool,
  parting: List(Entry),
) -> Nil {
  case ordered {
    True ->
      process.send(
        dm.calls,
        DropCall(channel, conn, audience(dm, channel), parting),
      )
    False -> {
      spread(audience(dm, channel), parting)
      process.send(dm.calls, ShedCall(channel, conn))
    }
  }
}

fn release_connection(
  dm: Dm,
  key: VoiceKey,
  ordered: Bool,
  parting: List(Entry),
) -> Nil {
  let channel = voice_key.channel(key)
  case store.in_channel(dm.states, channel) {
    [] -> leave_call(dm, channel, ordered, parting)
    _ -> drop_call(dm, channel, voice_key.connection(key), ordered, parting)
  }
}

fn sync_call(dm: Dm, channel: ChannelId, value: Entry) -> Nil {
  process.send(dm.calls, SyncCall(user(dm), channel, value))
}

fn disconnect_one(
  dm: Dm,
  conn: ConnectionId,
  calls: List(ChannelId),
) -> Result(Dm, GatewayError) {
  case store.by_connection(dm.states, conn) {
    Error(Nil) -> {
      disconnect_remote(dm, conn, calls)
      Ok(dm)
    }
    Ok(#(key, old)) ->
      case voice_key.user(key) == user(dm) {
        False -> Error(error.VoiceUserMismatch)
        True -> {
          let dm = remove_connection(dm, #(key, old))
          release_connection(dm, key, lane_rules([old]), parting(old))
          spawn_media_disconnect(key)
          Ok(dm)
        }
      }
  }
}

fn spawn_media_disconnect(key: VoiceKey) -> Nil {
  api_work.spawn(fn() { media_disconnect(key) })
}

fn media_disconnect(key: VoiceKey) -> Nil {
  let _ =
    guild_state.force_disconnect(
      None,
      voice_key.channel(key),
      voice_key.user(key),
      voice_key.connection(key),
    )
  Nil
}

fn disconnect_remote(
  dm: Dm,
  conn: ConnectionId,
  calls: List(ChannelId),
) -> Nil {
  let me = user(dm)
  let channels = known_calls(dm, calls)
  api_work.spawn(fn() {
    case remote_connection(channels, me, conn) {
      Ok(#(call, key)) -> {
        media_disconnect(key)
        let _ =
          call_server.disconnect_user(
            call,
            me,
            voice_key.channel(key),
            Some(conn),
            None,
            call_timeout_ms(),
          )
        Nil
      }
      Error(Nil) -> Nil
    }
  })
}

fn known_calls(dm: Dm, calls: List(ChannelId)) -> List(ChannelId) {
  dict.keys(dm.channels)
  |> list.filter_map(fn(channel) {
    id.channel_id(channel) |> result.replace_error(Nil)
  })
  |> list.append(calls, _)
  |> list.unique
}

fn forward_to_owner(
  dm: Dm,
  conn: ConnectionId,
  update: DmUpdate,
) -> Result(Nil, Nil) {
  use found <- result.try(
    list.find_map(known_calls(dm, update.calls), fn(channel) {
      use view <- result.try(option.to_result(call_view(channel), Nil))
      list.find(view.connections, fn(value) {
        entry.connection_id(value) == conn && entry.user(value) == user(dm)
      })
    }),
  )
  use <- bool.guard(!lane_rules([found]), Error(Nil))
  use owner <- result.try(option.to_result(entry.session_id(found), Nil))
  use <- bool.guard(owner == session_text(dm), Error(Nil))
  use holder <- result.try(lookup_key(owner))
  process.send(
    holder,
    Forwarded(
      DmUpdate(
        ..update,
        e2ee_capable: entry.e2ee_capable(found),
        fluxer_voice: entry.is_fluxer_voice(found),
      ),
    ),
  )
  Ok(Nil)
}

fn remote_connection(
  channels: List(ChannelId),
  me: UserId,
  conn: ConnectionId,
) -> Result(#(manager.CallRef, VoiceKey), Nil) {
  list.find_map(channels, fn(channel) {
    use call <- result.try(manager.lookup(channel) |> result.replace_error(Nil))
    use view <- result.try(call_server.get_state(call, call_timeout_ms()))
    view.connections
    |> list.find(fn(value) { entry.connection_id(value) == conn })
    |> result.try(entry.key)
    |> result.try(fn(key) {
      case voice_key.user(key) == me {
        True -> Ok(#(call, key))
        False -> Error(Nil)
      }
    })
  })
}

fn remove_connection(dm: Dm, pair: #(VoiceKey, Entry)) -> Dm {
  count_table.remove(pair.0)
  Dm(..dm, states: store.delete(dm.states, pair.0))
}

fn force_disconnect(
  dm: Dm,
  channel: ChannelId,
  conn: Option(ConnectionId),
) -> Dm {
  let targets = force_targets(dm.states, user(dm), channel, conn)
  let dm = list.fold(targets, dm, remove_connection)
  let gone = list.map(targets, fn(pair) { pair.1 })
  case conn, store.in_channel(dm.states, channel) {
    None, _ -> {
      control.call_unmonitor(dm.session, channel)
      list.each(gone, fn(old) {
        broadcast(dm, entry.channel(old), entry.disconnected(old))
      })
    }
    Some(_), [] ->
      leave_call(dm, channel, lane_rules(gone), list.flat_map(gone, parting))
    Some(_), _ ->
      list.each(gone, fn(old) {
        broadcast(dm, entry.channel(old), entry.disconnected(old))
      })
  }
  dm
}

pub fn force_targets(
  states: Store(Entry),
  user: UserId,
  channel: ChannelId,
  conn: Option(ConnectionId),
) -> List(#(VoiceKey, Entry)) {
  store.of_user(states, user)
  |> list.filter(fn(pair) {
    voice_key.channel(pair.0) == channel
    && case conn {
      Some(conn) -> conn == voice_key.connection(pair.0)
      None -> True
    }
  })
}

fn audience(dm: Dm, channel: ChannelId) -> List(UserId) {
  case dict.get(dm.channels, id.channel_id_to_int(channel)) {
    Error(Nil) -> []
    Ok(found) -> list.unique([user(dm), ..found])
  }
}

fn broadcast(dm: Dm, channel: Option(ChannelId), value: Entry) -> Nil {
  case channel {
    None -> Nil
    Some(channel) ->
      case audience(dm, channel), lane_rules([value]) {
        [], _ -> Nil
        recipients, True ->
          process.send(dm.calls, AnnounceCall(channel, recipients, value))
        recipients, False -> spread(recipients, [value])
      }
  }
}

fn spread(recipients: List(UserId), values: List(Entry)) -> Nil {
  case recipients {
    [] -> Nil
    _ ->
      list.each(values, fn(value) {
        let payload = entry.to_raw(value, entry.Broadcast)
        process.spawn_unlinked(fn() {
          list.each(recipients, fn(recipient) {
            presence.dispatch_to_user(recipient, "VOICE_STATE_UPDATE", payload)
          })
        })
      })
  }
}

fn fetch_channel(
  dm: Dm,
  channel: ChannelId,
) -> Result(DmChannel, GatewayError) {
  let fields = [
    #("channel_id", id.json(id.channel_id_to_int(channel))),
    #("user_id", id.json(id.user_id_to_int(user(dm)))),
  ]
  let decoder = {
    use found <- decode.field(
      "channel",
      decode.optional({
        use kind <- decode.optional_field("type", -1, decode.int)
        use recipients <- decode.optional_field(
          "recipients",
          [],
          decode.list(recipient_decoder()),
        )
        decode.success(DmChannel(kind:, recipients: option.values(recipients)))
      }),
    )
    decode.success(found)
  }
  let found =
    token.api_read("get_dm_channel", fields, decoder)
    |> result.replace_error(Nil)
    |> result.flatten
  case found {
    Ok(Some(found)) ->
      Ok(
        DmChannel(
          ..found,
          recipients: list.filter(found.recipients, fn(other) {
            other != user(dm)
          }),
        ),
      )
    _ -> Error(error.DmChannelNotFound)
  }
}

fn recipient_decoder() -> decode.Decoder(Option(UserId)) {
  decode.one_of(decode.at(["id"], edge.user_id()) |> decode.map(Some), [
    edge.user_id() |> decode.map(Some),
    decode.success(None),
  ])
}

fn call_view(channel: ChannelId) -> Option(call_state.View) {
  case manager.lookup(channel) {
    Ok(call) ->
      call_server.get_state(call, call_timeout_ms()) |> option.from_result
    Error(_) -> None
  }
}

fn region_for_rpc(view: Option(call_state.View)) -> Option(String) {
  case option.then(view, fn(view) { view.region }) {
    Some("automatic") -> None
    other -> other
  }
}

fn connect(
  dm: Dm,
  channel: ChannelId,
  update: DmUpdate,
  own: Bool,
) -> Result(Dm, GatewayError) {
  use found <- result.try(fetch_channel(dm, channel))
  let dm =
    Dm(
      ..dm,
      channels: dict.insert(
        dm.channels,
        id.channel_id_to_int(channel),
        found.recipients,
      ),
    )
  case found.kind {
    1 | 3 ->
      case update.connection_id {
        None -> new_connection(dm, channel, update)
        Some(conn) -> existing_connection(dm, channel, conn, update, own)
      }
    _ -> Error(error.DmInvalidChannelType)
  }
}

fn known_states(dm: Dm, view: Option(call_state.View)) -> Store(Entry) {
  let from_call = case view {
    Some(view) ->
      view.connections
      |> list.filter_map(fn(value) {
        entry.key(value) |> result.map(fn(key) { #(key, value) })
      })
      |> store.from_list
    None -> store.new()
  }
  store.fold(dm.states, from_call, store.put)
}

fn resolve_keys(
  keys: ViewerKeys,
  channel: ChannelId,
  states: Store(Entry),
  existing: List(String),
) -> Result(List(String), GatewayError) {
  case keys {
    KeepKeys -> Ok(existing)
    ClearKeys -> Ok([])
    BadKeys -> Error(error.VoiceInvalidState)
    Keys(keys) -> stream_key.validate_dm(keys, channel, states)
  }
}

fn e2ee_check(
  room: engine.RoomEngine,
  states: Store(Entry),
  channel: ChannelId,
  update: DmUpdate,
) -> Result(Nil, GatewayError) {
  case room {
    engine.FluxerVoiceRoom -> Ok(Nil)
    engine.Empty | engine.Other | engine.Mixed ->
      livekit_e2ee_check(states, channel, update)
  }
}

fn livekit_e2ee_check(
  states: Store(Entry),
  channel: ChannelId,
  update: DmUpdate,
) -> Result(Nil, GatewayError) {
  e2ee.check_join(
    store.values(states),
    channel,
    required: e2ee.enabled_for_dm(),
    capable: update.e2ee_capable,
    bot: update.bot,
  )
}

fn new_connection(
  dm: Dm,
  channel: ChannelId,
  update: DmUpdate,
) -> Result(Dm, GatewayError) {
  let own =
    store.keys_of_user(dm.states, user(dm))
    |> list.count(fn(key) { voice_key.channel(key) == channel })
  case own < connection_limit {
    False -> Error(error.VoiceConnectionLimitReached)
    True -> {
      let view = call_view(channel)
      let states = known_states(dm, view)
      let initial_keys = case update.viewer_keys {
        KeepKeys -> ClearKeys
        other -> other
      }
      use keys <- result.try(resolve_keys(initial_keys, channel, states, []))
      use facts <- result.try(engine_admission(
        dm,
        update,
        room_entries(states, channel, None),
        None,
      ))
      use Nil <- result.try(e2ee_check(
        facts.room_engine,
        states,
        channel,
        update,
      ))
      let decision = join_decision(dm, update, view)
      case decision {
        p2p.Reject(reason) -> Error(reason)
        _ ->
          admit(
            dm,
            channel,
            update,
            Admission(
              decision:,
              facts:,
              region: region_for_rpc(view),
              existing: None,
              states:,
            ),
            fn(conn, capable) {
              build(dm, channel, conn, update, keys, capable)
            },
          )
      }
    }
  }
}

fn room_entries(
  states: Store(Entry),
  channel: ChannelId,
  moving: Option(ConnectionId),
) -> List(Entry) {
  store.values(states)
  |> list.filter(fn(value) {
    entry.in_channel(value, channel)
    && Some(entry.connection_id(value)) != moving
  })
}

fn engine_admission(
  dm: Dm,
  update: DmUpdate,
  room: List(Entry),
  moving: Option(ConnectionId),
) -> Result(engine.Facts, GatewayError) {
  use facts <- result.try(engine.facts(
    update.fluxer_voice,
    room,
    user(dm),
    moving,
  ))
  engine.join_decision(update.fluxer_voice, facts.room_engine)
  |> result.replace(facts)
  |> result.replace_error(error.VoiceEngineUnsupported)
}

fn join_decision(
  dm: Dm,
  update: DmUpdate,
  view: Option(call_state.View),
) -> p2p.Decision {
  let others = case view {
    Some(view) ->
      list.filter(view.connections, fn(value) { entry.user(value) != user(dm) })
    None -> []
  }
  p2p.join_decision(
    agreed: p2p.agreed(update.p2p, update.bot),
    states: others,
    pending: False,
  )
}

type Admission {
  Admission(
    decision: p2p.Decision,
    facts: engine.Facts,
    region: Option(String),
    existing: Option(#(VoiceKey, Entry)),
    states: Store(Entry),
  )
}

type Granted {
  SfuToken(token.Token)
  FluxerVoiceToken(engine.FluxerVoiceGrant)
  P2pOnly
}

fn admit(
  dm: Dm,
  channel: ChannelId,
  update: DmUpdate,
  admission: Admission,
  make: fn(ConnectionId, Bool) -> Entry,
) -> Result(Dm, GatewayError) {
  let Admission(decision:, facts:, region:, existing:, states:) = admission
  let request =
    token.Request(
      ..token.request(
        guild: None,
        channel:,
        user: user(dm),
        connection_id: option.map(existing, fn(pair) {
          voice_key.connection(pair.0)
        }),
      ),
      geo: update.geo,
      region:,
      decision:,
      country_code: update.country_code,
      facts: Some(facts),
      client_os: update.client_os,
    )
  let direct =
    p2p.direct_consent(
      agreed: p2p.agreed(update.p2p, update.bot),
      fluxer_voice: update.fluxer_voice,
      enabled: rollout.fluxer_voice_direct(),
    )
    |> p2p.direct_fields(decision)
  use outcome <- result.try(token.fetch_with(request, False, direct))
  use #(admission, granted) <- result.try(case outcome {
    token.Granted(granted) ->
      Ok(#(p2p.admit(decision, p2p.SfuGrant), SfuToken(granted)))
    token.GrantedP2p(grant) -> Ok(#(p2p.admit(decision, grant), P2pOnly))
    token.GrantedFluxerVoice(grant) ->
      case existing, update.fluxer_voice {
        None, True ->
          Ok(#(p2p.admit(decision, p2p.SfuGrant), FluxerVoiceToken(grant)))
        _, _ -> Error(error.VoiceEngineUnsupported)
      }
    token.Declined(reason) -> Error(reason)
  })
  use Nil <- result.try(case granted {
    FluxerVoiceToken(_) -> Ok(Nil)
    SfuToken(_) | P2pOnly -> livekit_e2ee_check(states, channel, update)
  })
  let capable = update.e2ee_capable && e2ee.enabled_for_dm()
  case admission, granted {
    p2p.Refuse(reason), _ -> Error(reason)
    p2p.AdmitP2p(conn, ice, max), _ -> {
      let created = make(conn, capable) |> entry.set_p2p(True)
      let dm = place(dm, channel, created, existing)
      join_call(
        dm,
        channel,
        created,
        Some(max),
        Some(p2p.voice_server_update(conn, channel, None, ice)),
        update.geo,
      )
      Ok(dm)
    }
    p2p.AdmitSfu, FluxerVoiceToken(grant) -> {
      let created =
        make(grant.connection_id, False)
        |> entry.set_p2p(False)
        |> entry.set_fluxer_voice(True)
        |> entry.without_stream_state
        |> entry.set_fluxer_voice_capable(True)
        |> entry.set_routing(Some(grant.region_id), grant.server_id)
      let dm = place(dm, channel, created, existing)
      join_call(
        dm,
        channel,
        created,
        None,
        Some(engine.server_update(grant, channel, None)),
        update.geo,
      )
      Ok(dm)
    }
    p2p.AdmitSfu, SfuToken(granted) -> {
      use room_key <- result.try(case capable {
        True -> shared_room_key(channel, join_retries) |> result.map(Some)
        False -> Ok(None)
      })
      let created =
        make(granted.connection_id, capable)
        |> entry.set_p2p(False)
        |> entry.set_routing(granted.region_id, granted.server_id)
      let dm = place(dm, channel, created, existing)
      join_call(
        dm,
        channel,
        created,
        None,
        Some(call_server.server_update(channel, granted, room_key)),
        update.geo,
      )
      Ok(dm)
    }
    p2p.AdmitSfu, P2pOnly -> Error(error.VoiceTokenFailed)
  }
}

fn shared_room_key(
  channel: ChannelId,
  retries: Int,
) -> Result(String, GatewayError) {
  let found = case manager.lookup(channel) {
    Ok(call) -> call_server.room_key(call, call_timeout_ms())
    Error(manager.NotFound) ->
      manager.reserve_room_key(channel)
      |> result.try(option.to_result(_, Nil))
    Error(manager.Unavailable) -> Error(Nil)
  }
  case found, retries > 1 {
    Ok(key), _ -> Ok(key)
    Error(Nil), True -> {
      process.sleep(retry_sleep_ms())
      shared_room_key(channel, retries - 1)
    }
    Error(Nil), False -> Error(error.VoiceTokenFailed)
  }
}

fn place(
  dm: Dm,
  channel: ChannelId,
  created: Entry,
  existing: Option(#(VoiceKey, Entry)),
) -> Dm {
  case existing {
    None -> keep(dm, channel, created)
    Some(#(old_key, old)) -> {
      let old_conn = voice_key.connection(old_key)
      let renamed = old_conn != entry.connection_id(created)
      count_table.remove(old_key)
      let states = case renamed {
        True -> store.delete(dm.states, old_key)
        False ->
          case
            store.rekey(dm.states, old_conn, to: channel, with: fn(_) {
              created
            })
          {
            Ok(#(_, moved)) -> moved
            Error(Nil) -> store.delete(dm.states, old_key)
          }
      }
      let dm = keep(Dm(..dm, states:), channel, created)
      case voice_key.channel(old_key) != channel {
        True -> {
          release_connection(dm, old_key, lane_rules([old]), case renamed {
            True -> parting(old)
            False -> []
          })
          dm
        }
        False -> dm
      }
    }
  }
}

fn build(
  dm: Dm,
  channel: ChannelId,
  conn: ConnectionId,
  update: DmUpdate,
  keys: List(String),
  capable: Bool,
) -> Entry {
  entry.new(
    user: user(dm),
    guild: None,
    channel:,
    connection_id: conn,
    session_id: Some(session_text(dm)),
    flags: entry.Flags(..update.flags, suppress: False),
    mute: False,
    deaf: False,
  )
  |> entry.set_viewer_stream_keys(keys)
  |> entry.set_e2ee_capable(capable)
  |> entry.set_fluxer_voice_capable(update.fluxer_voice)
}

fn keep(dm: Dm, channel: ChannelId, value: Entry) -> Dm {
  let dm = store_entry(dm, value)
  broadcast(dm, Some(channel), value)
  dm
}

fn store_entry(dm: Dm, value: Entry) -> Dm {
  let states = case entry.key(value) {
    Ok(key) -> store.put(dm.states, key, value)
    Error(Nil) -> dm.states
  }
  count_table.upsert(value)
  Dm(..dm, states:)
}

fn existing_connection(
  dm: Dm,
  channel: ChannelId,
  conn: ConnectionId,
  update: DmUpdate,
  own: Bool,
) -> Result(Dm, GatewayError) {
  case known_connection(dm, channel, conn) {
    Error(reason) ->
      case forward_to_owner(dm, conn, update) {
        Ok(Nil) -> Ok(dm)
        Error(Nil) -> Error(reason)
      }
    Ok(#(dm, #(current_key, current), claimed)) ->
      owned_connection(
        dm,
        channel,
        current_key,
        current,
        update,
        own && !claimed,
      )
  }
}

fn owned_connection(
  dm: Dm,
  channel: ChannelId,
  current_key: VoiceKey,
  current: Entry,
  update: DmUpdate,
  held: Bool,
) -> Result(Dm, GatewayError) {
  case voice_key.user(current_key) == user(dm) {
    False -> Error(error.VoiceUserMismatch)
    True -> {
      let moving = !entry.in_channel(current, channel)
      let view = case moving || update.viewer_keys != KeepKeys {
        True -> call_view(channel)
        False -> None
      }
      let states = known_states(dm, view)
      use keys <- result.try(resolve_keys(
        update.viewer_keys,
        channel,
        states,
        entry.viewer_stream_keys(current),
      ))
      case moving {
        False -> Ok(update_in_place(dm, channel, current, update, keys, held))
        True -> {
          use facts <- result.try(move_admission(
            dm,
            channel,
            current,
            update,
            states,
          ))
          use Nil <- result.try(e2ee_check(
            facts.room_engine,
            states,
            channel,
            update,
          ))
          move_connection(
            dm,
            channel,
            current_key,
            current,
            update,
            keys,
            view,
            facts,
            states,
          )
        }
      }
    }
  }
}

fn move_admission(
  dm: Dm,
  channel: ChannelId,
  current: Entry,
  update: DmUpdate,
  states: Store(Entry),
) -> Result(engine.Facts, GatewayError) {
  let moving = entry.connection_id(current)
  use <- bool.guard(
    entry.is_fluxer_voice(current) || update.fluxer_voice,
    Error(error.VoiceEngineUnsupported),
  )
  engine_admission(
    dm,
    update,
    room_entries(states, channel, Some(moving)),
    Some(moving),
  )
}

fn known_connection(
  dm: Dm,
  channel: ChannelId,
  conn: ConnectionId,
) -> Result(#(Dm, #(VoiceKey, Entry), Bool), GatewayError) {
  case store.by_connection(dm.states, conn) {
    Ok(current) -> Ok(#(dm, current, False))
    Error(Nil) ->
      case call_view(channel) {
        None -> Error(error.VoiceConnectionNotFound)
        Some(view) -> {
          let dm = adopt_view(dm, view)
          case store.by_connection(dm.states, conn) {
            Ok(current) -> Ok(#(dm, current, False))
            Error(Nil) ->
              claim_orphan(dm, view, conn)
              |> result.map(fn(claimed) { #(claimed.0, claimed.1, True) })
              |> result.replace_error(error.VoiceConnectionNotFound)
          }
        }
      }
  }
}

fn claim_orphan(
  dm: Dm,
  view: call_state.View,
  conn: ConnectionId,
) -> Result(#(Dm, #(VoiceKey, Entry)), Nil) {
  use found <- result.try(
    list.find(view.connections, fn(value) {
      entry.connection_id(value) == conn && entry.user(value) == user(dm)
    }),
  )
  use <- bool.guard(!lane_rules([found]), Error(Nil))
  use from <- result.try(option.to_result(entry.session_id(found), Nil))
  use <- bool.guard(from == session_text(dm), Error(Nil))
  use <- bool.guard(!call_keeps_orphans(view.channel), Error(Nil))
  use holder <- result.try(lookup_key(from))
  use value <- result.try(ask_release(holder, conn, user(dm)))
  use key <- result.try(entry.key(value))
  let to = session_text(dm)
  let rebound = entry.with_session(value, Some(to))
  process.send(
    dm.calls,
    ReassignCall(voice_key.channel(key), conn, from, to, member(dm)),
  )
  Ok(#(Dm(..dm, states: store.put(dm.states, key, rebound)), #(key, rebound)))
}

fn call_keeps_orphans(channel: ChannelId) -> Bool {
  case manager.lookup(channel) {
    Ok(call) -> call_server.keeps_orphans(call)
    Error(_) -> False
  }
}

fn ask_release(
  holder: Subject(Message),
  conn: ConnectionId,
  claimant: UserId,
) -> Result(Entry, Nil) {
  use owner <- result.try(process.subject_owner(holder))
  let reply = process.new_subject()
  let monitor = process.monitor(owner)
  process.send(holder, Release(conn, claimant, reply))
  let selector =
    process.new_selector()
    |> process.select(reply)
    |> process.select_specific_monitor(monitor, fn(_) { Error(Nil) })
  let released =
    process.selector_receive(selector, call_timeout_ms())
    |> result.unwrap(Error(Nil))
  process.demonitor_process(monitor)
  released
}

fn refreshed(
  dm: Dm,
  channel: ChannelId,
  current: Entry,
  update: DmUpdate,
  keys: List(String),
) -> Entry {
  let session_id = case entry.session_id(current) {
    None -> Some(session_text(dm))
    other -> other
  }
  current
  |> entry.with_session(session_id)
  |> entry.set_channel(Some(channel))
  |> entry.set_flags(entry.Flags(..update.flags, suppress: False))
  |> entry.set_flag(voice_state.Mute, False)
  |> entry.set_flag(voice_state.Deaf, False)
  |> entry.set_viewer_stream_keys(keys)
  |> entry.bump
}

fn update_in_place(
  dm: Dm,
  channel: ChannelId,
  current: Entry,
  update: DmUpdate,
  keys: List(String),
  held: Bool,
) -> Dm {
  let updated =
    refreshed(dm, channel, current, update, keys)
    |> entry.set_p2p(entry.is_p2p(current) && !p2p.declined(update.p2p))
  case
    p2p.declined(update.p2p)
    && entry.is_fluxer_voice(current)
    && rollout.fluxer_voice_direct()
  {
    True ->
      permission_sync.enqueue_direct_consent(
        None,
        channel,
        user(dm),
        entry.connection_id(current),
        False,
        update.p2p_seq,
      )
    False -> Nil
  }
  let dm = case entry.is_fluxer_voice(current) {
    True -> store_entry(dm, updated)
    False -> keep(dm, channel, updated)
  }
  sync_call(dm, channel, updated)
  case
    held
    && update.fluxer_voice
    && entry.is_fluxer_voice(current)
    && entry.session_id(current) == Some(session_text(dm))
  {
    True ->
      process.send(dm.calls, RejoinCall(channel, entry.connection_id(current)))
    False -> Nil
  }
  dm
}

fn move_connection(
  dm: Dm,
  channel: ChannelId,
  current_key: VoiceKey,
  current: Entry,
  update: DmUpdate,
  keys: List(String),
  view: Option(call_state.View),
  facts: engine.Facts,
  states: Store(Entry),
) -> Result(Dm, GatewayError) {
  let decision = join_decision(dm, update, view)
  case decision {
    p2p.Reject(reason) -> Error(reason)
    _ -> {
      let moved = refreshed(dm, channel, current, update, keys)
      admit(
        dm,
        channel,
        update,
        Admission(
          decision:,
          facts:,
          region: region_for_rpc(view),
          existing: Some(#(current_key, current)),
          states:,
        ),
        fn(granted, capable) {
          case granted == voice_key.connection(current_key) {
            True -> entry.set_e2ee_capable(moved, capable)
            False -> build(dm, channel, granted, update, keys, capable)
          }
        },
      )
    }
  }
}

type CallOp {
  JoinCall(JoinAttempt)
  AnnounceCall(channel: ChannelId, recipients: List(UserId), value: Entry)
  LeaveCall(channel: ChannelId, recipients: List(UserId), parting: List(Entry))
  QuitCall(channel: ChannelId)
  ShedCall(channel: ChannelId, connection: ConnectionId)
  DropCall(
    channel: ChannelId,
    connection: ConnectionId,
    recipients: List(UserId),
    parting: List(Entry),
  )
  SyncCall(user: UserId, channel: ChannelId, value: Entry)
  RejoinCall(channel: ChannelId, connection: ConnectionId)
  RebindCall(
    channel: ChannelId,
    session_id: String,
    member: call_state.Member,
    connections: List(Entry),
  )
  HoldCall(channel: ChannelId)
  ReassignCall(
    channel: ChannelId,
    connection: ConnectionId,
    from: String,
    to: String,
    member: call_state.Member,
  )
  CallExited(channel: ChannelId, call: Pid, exit: Exit)
  MovedCall(from: Pid, to: Pid)
  OwnerGone
  Stray
}

type Exit {
  Ended(dropped: Set(ConnectionId))
  Crashed(
    dropped: Set(ConnectionId),
    recipients: List(UserId),
    parting: List(Entry),
  )
  HandedOff
  Vanished
}

type Worker {
  Worker(
    session: SessionRef,
    dm: Subject(Message),
    ops: Subject(CallOp),
    selector: process.Selector(CallOp),
    joined: Dict(Pid, Joined),
    lanes: Dict(Int, List(Lane)),
  )
}

type Joined {
  Joined(channel: ChannelId, connections: Set(ConnectionId))
}

fn start_call_worker(
  session: SessionRef,
  dm: Subject(Message),
) -> Result(Subject(CallOp), Nil) {
  let owner = process.self()
  let handshake = process.new_subject()
  process.spawn_unlinked(fn() {
    let ops = process.new_subject()
    let monitor = process.monitor(owner)
    process.send(handshake, ops)
    let selector =
      process.new_selector()
      |> process.select(ops)
      |> process.select_specific_monitor(monitor, fn(_down) { OwnerGone })
      |> process.select_other(fn(_) { Stray })
    call_worker(Worker(
      session:,
      dm:,
      ops:,
      selector:,
      joined: dict.new(),
      lanes: dict.new(),
    ))
  })
  process.receive(handshake, handshake_timeout_ms())
}

fn call_worker(worker: Worker) -> Nil {
  case process.selector_receive_forever(worker.selector) {
    OwnerGone -> Nil
    op -> call_worker(run_op(worker, op))
  }
}

fn run_op(worker: Worker, op: CallOp) -> Worker {
  let session = worker.session
  case op {
    OwnerGone | Stray -> worker
    JoinCall(attempt) ->
      case join_loop(attempt, join_retries) {
        Ok(#(call, pid)) -> {
          process.send(worker.dm, CallJoined(attempt.channel, pid))
          record(
            worker,
            attempt.channel,
            call,
            pid,
            [entry.connection_id(attempt.value)],
            lane_rules([attempt.value]),
          )
        }
        Error(Nil) -> worker
      }
    CallExited(channel, call, exit) -> settle(worker, channel, call, exit)
    MovedCall(from:, to:) -> moved(worker, from, to)
    AnnounceCall(channel, recipients, value) ->
      case lookup_call(channel, join_retries) {
        Ok(call) ->
          call_server.announce(call, recipients, value)
          |> published(worker, channel, recipients, [value], _)
        Error(Nil) -> publish_here(worker, channel, recipients, [value])
      }
    LeaveCall(channel, recipients, parting) -> {
      control.call_unmonitor(session, channel)
      let worker = case lookup_call(channel, join_retries) {
        Ok(call) ->
          call_server.part(call, key(session), None, recipients, parting)
          |> published(worker, channel, recipients, parting, _)
        Error(Nil) -> publish_here(worker, channel, recipients, parting)
      }
      forget_channel(worker, channel)
    }
    QuitCall(channel) -> {
      control.call_unmonitor(session, channel)
      case lookup_call(channel, join_retries) {
        Ok(call) -> call_server.leave(call, key(session))
        Error(Nil) -> Nil
      }
      forget_channel(worker, channel)
    }
    DropCall(channel, conn, recipients, parting) -> {
      let worker = case lookup_call(channel, join_retries) {
        Ok(call) ->
          call_server.part(call, key(session), Some(conn), recipients, parting)
          |> published(worker, channel, recipients, parting, _)
        Error(Nil) -> publish_here(worker, channel, recipients, parting)
      }
      forget_connection(worker, conn)
    }
    ShedCall(channel, conn) -> {
      case lookup_call(channel, join_retries) {
        Ok(call) -> call_server.drop_connection(call, key(session), conn)
        Error(Nil) -> Nil
      }
      forget_connection(worker, conn)
    }
    SyncCall(user, channel, value) -> {
      case lookup_call(channel, join_retries) {
        Ok(call) -> {
          let _ =
            call_server.update_voice_state(call, user, value, call_timeout_ms())
          Nil
        }
        Error(Nil) -> Nil
      }
      worker
    }
    RejoinCall(channel, conn) -> {
      case lookup_call(channel, join_retries) {
        Ok(call) -> call_server.rejoin(call, session.user, conn, key(session))
        Error(Nil) -> Nil
      }
      worker
    }
    HoldCall(channel) -> {
      case lookup_call(channel, join_retries) {
        Ok(call) -> call_server.hold_session(call, key(session))
        Error(Nil) -> Nil
      }
      worker
    }
    ReassignCall(channel, conn, from, to, member) ->
      case lookup_call(channel, join_retries) {
        Ok(call) -> {
          call_server.reassign(call, conn, from, to, member)
          case process.subject_owner(call) {
            Ok(pid) -> {
              control.call_monitor(session, channel, pid)
              process.send(worker.dm, CallJoined(channel, pid))
              record(worker, channel, call, pid, [conn], True)
            }
            Error(Nil) -> worker
          }
        }
        Error(Nil) -> worker
      }
    RebindCall(channel, session_id, member, connections) ->
      case lookup_call(channel, join_retries) {
        Ok(call) -> {
          call_server.rebind(call, session_id, member)
          case process.subject_owner(call) {
            Ok(pid) -> {
              control.call_monitor(session, channel, pid)
              process.send(worker.dm, CallJoined(channel, pid))
              record(
                worker,
                channel,
                call,
                pid,
                list.map(connections, entry.connection_id),
                lane_rules(connections),
              )
            }
            Error(Nil) -> worker
          }
        }
        Error(Nil) -> worker
      }
  }
}

fn moved(worker: Worker, from: Pid, to: Pid) -> Worker {
  case dict.get(worker.joined, from) {
    Error(Nil) -> worker
    Ok(found) -> {
      let held = case dict.get(worker.joined, to) {
        Ok(existing) -> existing.connections
        Error(Nil) -> set.new()
      }
      let found =
        Joined(..found, connections: set.union(found.connections, held))
      Worker(
        ..worker,
        joined: worker.joined |> dict.delete(from) |> dict.insert(to, found),
      )
    }
  }
}

fn forget_channel(worker: Worker, channel: ChannelId) -> Worker {
  Worker(
    ..worker,
    joined: dict.filter(worker.joined, fn(_call, found) {
      found.channel != channel
    }),
  )
}

fn forget_connection(worker: Worker, conn: ConnectionId) -> Worker {
  let joined =
    dict.map_values(worker.joined, fn(_call, found) {
      Joined(..found, connections: set.delete(found.connections, conn))
    })
  Worker(..worker, joined:)
}

fn record(
  worker: Worker,
  channel: ChannelId,
  call: manager.CallRef,
  pid: Pid,
  connections: List(ConnectionId),
  ordered: Bool,
) -> Worker {
  let held = case dict.get(worker.joined, pid) {
    Ok(found) -> found.connections
    Error(Nil) -> set.new()
  }
  let found =
    Joined(channel:, connections: set.union(held, set.from_list(connections)))
  let worker = Worker(..worker, joined: dict.insert(worker.joined, pid, found))
  case ordered {
    True ->
      case call_server.lane(call) {
        Ok(lane) -> learn(worker, channel, lane)
        Error(_) -> worker
      }
    False -> worker
  }
}

fn learn(worker: Worker, channel: ChannelId, lane: Lane) -> Worker {
  let worker = prune_lanes(worker, channel)
  let key = id.channel_id_to_int(channel)
  let known = dict.get(worker.lanes, key) |> result.unwrap([])
  case list.contains(known, lane) {
    True -> worker
    False ->
      Worker(..worker, lanes: dict.insert(worker.lanes, key, [lane, ..known]))
  }
}

fn published(
  worker: Worker,
  channel: ChannelId,
  recipients: List(UserId),
  values: List(Entry),
  outcome: Result(Lane, call_server.AskError),
) -> Worker {
  case outcome {
    Ok(lane) -> learn(worker, channel, lane)
    Error(call_server.CallFailed) -> worker
    Error(call_server.CallGone) ->
      publish_here(worker, channel, recipients, values)
  }
}

fn publish_here(
  worker: Worker,
  channel: ChannelId,
  recipients: List(UserId),
  values: List(Entry),
) -> Worker {
  let key = id.channel_id_to_int(channel)
  dict.get(worker.lanes, key)
  |> result.unwrap([])
  |> dispatch_lane.deliver_after(
    call_timeout_ms(),
    recipients,
    list.map(values, fn(value) {
      #("VOICE_STATE_UPDATE", entry.to_raw(value, entry.Broadcast))
    }),
  )
  |> keep_lanes(worker, key, _)
}

fn keep_lanes(worker: Worker, key: Int, lanes: List(Lane)) -> Worker {
  case lanes {
    [] -> Worker(..worker, lanes: dict.delete(worker.lanes, key))
    _ -> Worker(..worker, lanes: dict.insert(worker.lanes, key, lanes))
  }
}

fn prune_lanes(worker: Worker, channel: ChannelId) -> Worker {
  let key = id.channel_id_to_int(channel)
  dict.get(worker.lanes, key)
  |> result.unwrap([])
  |> dispatch_lane.live
  |> keep_lanes(worker, key, _)
}

fn settle(worker: Worker, channel: ChannelId, call: Pid, exit: Exit) -> Worker {
  let recorded = case dict.get(worker.joined, call) {
    Ok(found) -> found.connections
    Error(Nil) -> set.new()
  }
  let ordered =
    rollout.fluxer_voice_enabled()
    || dict.has_key(worker.lanes, id.channel_id_to_int(channel))
  let worker =
    Worker(..worker, joined: dict.delete(worker.joined, call))
    |> prune_lanes(channel)
  case exit {
    Ended(dropped) -> {
      evict(worker, channel, set.difference(recorded, dropped))
      worker
    }
    Crashed(dropped, recipients, parting) -> {
      evict(worker, channel, set.difference(recorded, dropped))
      publish_here(worker, channel, recipients, parting)
    }
    HandedOff ->
      case successor(channel, call) {
        Ok(#(next, pid)) ->
          rehome(worker, channel, next, pid, recorded, ordered)
        Error(Nil) -> worker
      }
    Vanished ->
      case successor(channel, call) {
        Ok(#(next, pid)) -> {
          let kept = still_held(next, recorded)
          evict(worker, channel, set.difference(recorded, kept))
          rehome(worker, channel, next, pid, kept, ordered)
        }
        Error(Nil) -> {
          evict(worker, channel, recorded)
          worker
        }
      }
  }
}

fn still_held(
  call: manager.CallRef,
  connections: Set(ConnectionId),
) -> Set(ConnectionId) {
  case call_server.get_state(call, call_timeout_ms()) {
    Ok(view) ->
      view.connections
      |> list.map(entry.connection_id)
      |> set.from_list
      |> set.intersection(connections)
    Error(Nil) -> connections
  }
}

fn successor(
  channel: ChannelId,
  gone: Pid,
) -> Result(#(manager.CallRef, Pid), Nil) {
  use call <- result.try(lookup_call(channel, join_retries))
  use pid <- result.try(process.subject_owner(call))
  use <- bool.guard(pid == gone, Error(Nil))
  Ok(#(call, pid))
}

fn rehome(
  worker: Worker,
  channel: ChannelId,
  call: manager.CallRef,
  pid: Pid,
  connections: Set(ConnectionId),
  ordered: Bool,
) -> Worker {
  process.send(worker.dm, CallJoined(channel, pid))
  record(worker, channel, call, pid, set.to_list(connections), ordered)
}

fn evict(
  worker: Worker,
  channel: ChannelId,
  connections: Set(ConnectionId),
) -> Nil {
  set.each(connections, fn(conn) {
    process.send(worker.dm, ForceDisconnect(channel, Some(conn)))
  })
}

fn lookup_call(
  channel: ChannelId,
  retries: Int,
) -> Result(manager.CallRef, Nil) {
  case manager.lookup(channel) {
    Ok(call) -> Ok(call)
    Error(manager.NotFound) -> Error(Nil)
    Error(manager.Unavailable) ->
      case retries > 1 {
        True -> {
          process.sleep(retry_sleep_ms())
          lookup_call(channel, retries - 1)
        }
        False -> Error(Nil)
      }
  }
}

type JoinAttempt {
  JoinAttempt(
    target: SessionRef,
    channel: ChannelId,
    value: Entry,
    session_id: String,
    member: call_state.Member,
    connection: Option(ConnectionId),
    max: Option(Int),
    server_update: Option(RawJson),
    geo: Geo,
  )
}

fn join_call(
  dm: Dm,
  channel: ChannelId,
  value: Entry,
  max: Option(Int),
  server_update: Option(RawJson),
  geo: Geo,
) -> Nil {
  let member = member(dm)
  let attempt =
    JoinAttempt(
      target: dm.session,
      channel:,
      value:,
      session_id: entry.session_id(value) |> option.unwrap(session_text(dm)),
      member:,
      connection: Some(entry.connection_id(value)),
      max:,
      server_update:,
      geo:,
    )
  process.send(dm.calls, JoinCall(attempt))
}

fn member(dm: Dm) -> call_state.Member {
  call_state.Member(
    user: user(dm),
    inbox: dm.session.inbox,
    monitor: None,
    owner: process.subject_owner(dm.self) |> option.from_result,
    owner_monitor: None,
  )
}

fn noted(note: call_state.MemberNote) -> Message {
  case note {
    call_state.ForceDisconnect(channel:, connection:) ->
      ForceDisconnect(channel, connection)
    call_state.Converted(connection:) -> Converted(connection)
    call_state.Moved(channel:, call:) -> CallMoved(channel, call)
  }
}

fn join_loop(
  attempt: JoinAttempt,
  retries: Int,
) -> Result(#(manager.CallRef, Pid), Nil) {
  case retries {
    0 -> {
      rollback(attempt)
      Error(Nil)
    }
    _ ->
      case manager.lookup(attempt.channel) {
        Ok(call) ->
          case
            call_server.join(
              call,
              attempt.member.user,
              attempt.value,
              attempt.session_id,
              attempt.member,
              attempt.connection,
              attempt.max,
              attempt.geo,
            )
          {
            Ok(Ok(Nil)) -> {
              option.map(attempt.server_update, fn(payload) {
                voice_metrics.server_updates(voice_metrics.CallScope, 1)
                session.send(
                  attempt.target,
                  session.Dispatch("VOICE_SERVER_UPDATE", payload),
                )
              })
              use pid <- result.map(process.subject_owner(call))
              control.call_monitor(attempt.target, attempt.channel, pid)
              #(call, pid)
            }
            Ok(Error(reason)) -> {
              case engine.reports_rejection(reason) {
                True ->
                  control.send(attempt.target, control.VoiceRejected(reason))
                False -> Nil
              }
              rollback(attempt)
              Error(Nil)
            }
            Error(Nil) -> retry(attempt, retries)
          }
        Error(manager.NotFound) -> retry(announce(attempt), retries)
        Error(manager.Unavailable) -> retry(attempt, retries)
      }
  }
}

fn announce(attempt: JoinAttempt) -> JoinAttempt {
  case attempt.server_update, entry.is_fluxer_voice(attempt.value) {
    Some(_), True -> attempt
    Some(payload), False -> {
      voice_metrics.server_updates(voice_metrics.CallScope, 1)
      session.send(
        attempt.target,
        session.Dispatch("VOICE_SERVER_UPDATE", payload),
      )
      JoinAttempt(..attempt, server_update: None)
    }
    None, _ -> attempt
  }
}

fn retry(
  attempt: JoinAttempt,
  retries: Int,
) -> Result(#(manager.CallRef, Pid), Nil) {
  process.sleep(retry_sleep_ms())
  join_loop(attempt, retries - 1)
}

fn rollback(attempt: JoinAttempt) -> Nil {
  case entry.key(attempt.value) {
    Ok(key) -> count_table.remove(key)
    Error(Nil) -> Nil
  }
  call_state.force_disconnect(
    attempt.member,
    attempt.channel,
    Some(entry.connection_id(attempt.value)),
  )
}
