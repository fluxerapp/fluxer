// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type UserId}
import fluxer_gateway/core/raw_json.{type RawJson}
import fluxer_gateway/core/voice_key.{type ConnectionId}
import fluxer_gateway/core/voice_state
import fluxer_gateway/voice/entry.{type Entry}
import fluxer_gateway/voice/stream/wire.{type Reason}
import fluxer_gateway/voice/stream_key.{type Owned}
import gleam/bool
import gleam/dict.{type Dict}
import gleam/dynamic/decode.{type Decoder}
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set

pub type StreamCall {
  Prepare(user: UserId, session_id: String, key: String, mode: Mode)
  Commit(
    user: UserId,
    session_id: String,
    key: String,
    connection: ConnectionId,
    mode: Mode,
  )
  Stop(user: UserId, session_id: String, key: String)
  Pause(user: UserId, session_id: String, key: String, paused: Bool)
}

pub type Mode {
  Publish
  View
  Ping
}

pub type Answer {
  Refused(Reason)
  Ready(
    connection: ConnectionId,
    owner_connection: ConnectionId,
    region: String,
    server_id: Option(String),
    down: Bool,
    authorized_us: Option(Int),
  )
  Created(wire.Object)
  Joining
  Done
}

pub type Stream {
  Stream(key: Owned, text: String, owner: Entry, viewers: List(Entry))
}

pub type Notice {
  Notice(session: String, event: String, payload: RawJson)
  AskServer(session: String, key: String)
}

pub type Close {
  Close(stream: Stream, target: Entry)
}

const max_watched = 16

pub fn key_of(owner: Entry) -> Result(Owned, Nil) {
  use channel <- result.map(entry.channel(owner) |> option.to_result(Nil))
  stream_key.owned(entry.guild(owner), channel, entry.user(owner))
}

pub fn live(entries: List(Entry)) -> List(Stream) {
  let watching =
    list.filter(entries, fn(found) {
      entry.is_fluxer_voice(found) && entry.viewer_stream_keys(found) != []
    })
  entries
  |> list.filter(entry.streaming)
  |> list.filter_map(fn(owner) {
    use key <- result.map(key_of(owner))
    let text = stream_key.owned_text(key)
    let channel = stream_key.owned_channel(key)
    let viewers =
      list.filter(watching, fn(found) {
        entry.in_channel(found, channel)
        && entry.connection_id(found) != entry.connection_id(owner)
        && list.contains(entry.viewer_stream_keys(found), text)
      })
    Stream(key:, text:, owner:, viewers:)
  })
}

pub fn find(entries: List(Entry), key: Owned) -> Result(Stream, Nil) {
  let text = stream_key.owned_text(key)
  live(entries) |> list.find(fn(stream) { stream.text == text })
}

pub fn viewer_ids(stream: Stream) -> List(UserId) {
  stream.viewers
  |> list.map(entry.user)
  |> list.unique
  |> list.sort(fn(a, b) {
    int.compare(id.user_id_to_int(a), id.user_id_to_int(b))
  })
}

pub fn region(owner: Entry) -> String {
  option.unwrap(entry.region_id(owner), "")
}

pub fn object(stream: Stream, created: Bool) -> wire.Object {
  let rtc = case created {
    True ->
      Some(wire.Rtc(
        server_id: wire.rtc_server_id(
          stream.text,
          voice_key.connection_text(entry.connection_id(stream.owner)),
        ),
        channel_id: stream_key.owned_channel(stream.key),
      ))
    False -> None
  }
  wire.Object(
    key: stream.text,
    rtc:,
    region: region(stream.owner),
    viewer_ids: viewer_ids(stream),
    paused: entry.stream_paused(stream.owner),
  )
}

fn session_entry(
  entries: List(Entry),
  key: Owned,
  user: UserId,
  session_id: String,
  connection: Option(ConnectionId),
) -> Result(Entry, Reason) {
  let channel = stream_key.owned_channel(key)
  let text = stream_key.owned_text(key)
  let candidates =
    list.filter(entries, fn(found) {
      entry.user(found) == user
      && entry.in_channel(found, channel)
      && entry.session_id(found) == Some(session_id)
    })
  list.find(candidates, fn(found) {
    case connection {
      Some(pinned) -> entry.connection_id(found) == pinned
      None ->
        entry.streaming(found)
        || list.contains(entry.viewer_stream_keys(found), text)
    }
  })
  |> result.lazy_or(fn() { list.first(candidates) })
  |> result.replace_error(wire.Unauthorized)
  |> result.try(fn(found) {
    case entry.is_fluxer_voice(found) {
      True -> Ok(found)
      False -> Error(wire.Unauthorized)
    }
  })
}

pub fn prepare(
  entries: List(Entry),
  key: Owned,
  user: UserId,
  session_id: String,
  mode: Mode,
  can_stream: Bool,
) -> Result(#(Entry, Entry), Reason) {
  prepare_for(entries, key, user, session_id, None, mode, can_stream)
}

fn prepare_for(
  entries: List(Entry),
  key: Owned,
  user: UserId,
  session_id: String,
  connection: Option(ConnectionId),
  mode: Mode,
  can_stream: Bool,
) -> Result(#(Entry, Entry), Reason) {
  use requester <- result.try(session_entry(
    entries,
    key,
    user,
    session_id,
    connection,
  ))
  let owner = stream_key.owned_owner(key) == user
  case mode, owner {
    Publish, False -> Error(wire.Unauthorized)
    Publish, True ->
      case can_stream && !entry.has(requester, voice_state.Suppress) {
        True -> Ok(#(requester, requester))
        False -> Error(wire.Unauthorized)
      }
    View, _ -> {
      use stream <- result.try(
        find(entries, key) |> result.replace_error(wire.StreamEnded),
      )
      case entry.connection_id(stream.owner) == entry.connection_id(requester) {
        True -> Error(wire.Unauthorized)
        False -> Ok(#(requester, stream.owner))
      }
    }
    Ping, _ -> {
      use stream <- result.try(
        find(entries, key) |> result.replace_error(wire.StreamEnded),
      )
      let member =
        entry.connection_id(stream.owner) == entry.connection_id(requester)
        || list.any(stream.viewers, fn(viewer) {
          entry.connection_id(viewer) == entry.connection_id(requester)
        })
      case member {
        True -> Ok(#(requester, stream.owner))
        False -> Error(wire.Unauthorized)
      }
    }
  }
}

pub fn commit(
  entries: List(Entry),
  key: Owned,
  user: UserId,
  session_id: String,
  connection: ConnectionId,
  mode: Mode,
  can_stream: Bool,
) -> Result(#(List(Entry), Stream), Reason) {
  use #(requester, _) <- result.try(prepare_for(
    entries,
    key,
    user,
    session_id,
    Some(connection),
    mode,
    can_stream,
  ))
  use <- guard(entry.connection_id(requester) != connection, wire.StreamEnded)
  let text = stream_key.owned_text(key)
  let channel = stream_key.owned_channel(key)
  let changed = case mode {
    Publish -> {
      let others =
        list.filter_map(entries, fn(found) {
          case
            entry.user(found) == user
            && entry.in_channel(found, channel)
            && entry.connection_id(found) != connection
            && entry.streaming(found)
          {
            True -> Ok(stop_stream(found))
            False -> Error(Nil)
          }
        })
      let started =
        requester
        |> entry.set_flag(voice_state.SelfStream, True)
        |> entry.set_flag(voice_state.StreamPaused, False)
        |> entry.bump
      let previous =
        find(entries, key)
        |> result.try(fn(stream) {
          case
            entry.connection_id(stream.owner) == connection
            || entry.session_id(stream.owner) == Some(session_id)
          {
            True -> Error(Nil)
            False -> Ok(stream)
          }
        })
      let replaced = case previous {
        Ok(stream) ->
          list.map(stream.viewers, fn(viewer) {
            entry.set_viewer_stream_keys(
              viewer,
              list.filter(entry.viewer_stream_keys(viewer), fn(found) {
                found != text
              }),
            )
            |> entry.bump
          })
        Error(Nil) -> []
      }
      [started, ..list.append(others, replaced)]
    }
    View -> {
      let keys = entry.viewer_stream_keys(requester)
      case list.contains(keys, text) {
        True -> []
        False -> [
          entry.set_viewer_stream_keys(
            requester,
            list.take([text, ..keys], max_watched),
          )
          |> entry.bump,
        ]
      }
    }
    Ping -> []
  }
  let after = replace(entries, changed)
  use stream <- result.map(
    find(after, key) |> result.replace_error(wire.StreamEnded),
  )
  #(changed, stream)
}

pub fn stop(
  entries: List(Entry),
  key: Owned,
  user: UserId,
  session_id: String,
) -> Result(List(Entry), Reason) {
  let owned = case stream_key.owned_owner(key) == user {
    True -> owned_by(entries, key, session_id)
    False -> Error(Nil)
  }
  case owned {
    Ok(stream) -> Ok([stop_stream(stream.owner)])
    Error(Nil) -> unwatch(entries, key, user, session_id)
  }
}

fn unwatch(
  entries: List(Entry),
  key: Owned,
  user: UserId,
  session_id: String,
) -> Result(List(Entry), Reason) {
  let text = stream_key.owned_text(key)
  use viewer <- result.try(session_entry(entries, key, user, session_id, None))
  let keys = entry.viewer_stream_keys(viewer)
  case list.contains(keys, text) {
    False -> Error(wire.StreamEnded)
    True ->
      Ok([
        entry.set_viewer_stream_keys(
          viewer,
          list.filter(keys, fn(found) { found != text }),
        )
        |> entry.bump,
      ])
  }
}

pub fn pause(
  entries: List(Entry),
  key: Owned,
  user: UserId,
  session_id: String,
  paused: Bool,
) -> Result(List(Entry), Reason) {
  use <- guard(stream_key.owned_owner(key) != user, wire.Unauthorized)
  use stream <- result.map(
    owned_by(entries, key, session_id)
    |> result.replace_error(wire.StreamEnded),
  )
  case entry.stream_paused(stream.owner) == paused {
    True -> []
    False -> [entry.set_flag(stream.owner, voice_state.StreamPaused, paused)]
  }
}

fn owned_by(
  entries: List(Entry),
  key: Owned,
  session_id: String,
) -> Result(Stream, Nil) {
  use stream <- result.try(find(entries, key))
  case entry.session_id(stream.owner) == Some(session_id) {
    True -> Ok(stream)
    False -> Error(Nil)
  }
}

fn stop_stream(owner: Entry) -> Entry {
  owner
  |> entry.set_flag(voice_state.SelfStream, False)
  |> entry.set_flag(voice_state.StreamPaused, False)
  |> entry.bump
}

fn guard(when: Bool, reason: Reason, next: fn() -> Result(a, Reason)) {
  case when {
    True -> Error(reason)
    False -> next()
  }
}

fn replace(entries: List(Entry), changed: List(Entry)) -> List(Entry) {
  let by_connection =
    dict.from_list(
      list.map(changed, fn(found) { #(entry.connection_id(found), found) }),
    )
  list.map(entries, fn(found) {
    dict.get(by_connection, entry.connection_id(found))
    |> result.unwrap(found)
  })
}

pub type Reconciled {
  Reconciled(
    rewrites: List(Entry),
    parked: List(Entry),
    notices: List(Notice),
    closes: List(Close),
    consumed: List(ConnectionId),
    superseded: List(ConnectionId),
  )
}

pub const park_ms = 10_000

pub fn reconcile(
  before: List(Entry),
  after: List(Entry),
) -> #(List(Entry), List(Notice), List(Close)) {
  let Reconciled(rewrites:, notices:, closes:, ..) =
    reconcile_pending(before, [], after, [], [], [])
  #(rewrites, notices, closes)
}

pub fn reconcile_pending(
  before: List(Entry),
  before_pending: List(Entry),
  after: List(Entry),
  after_pending: List(Entry),
  held: List(Entry),
  expired: List(Entry),
) -> Reconciled {
  let before_streams = live(before)
  let after_by_connection = by_connection(after)
  let before_by_connection = by_connection(before)
  let retained =
    before_pending
    |> list.filter(holds_streams)
    |> by_connection
  let cleared =
    list.filter_map(after, cleared_stream(_, before_by_connection, retained))
  let after = replace(after, cleared)
  let live_keys =
    live(after)
    |> list.map(fn(stream) { stream.text })
    |> set.from_list
  let held_ids = held |> list.map(entry.connection_id) |> set.from_list
  let held = list.map(held, fn(found) { unclaimed(found, live_keys) })
  let returning =
    list.filter(held, fn(found) {
      holds_streams(found)
      && !dict.has_key(before_by_connection, entry.connection_id(found))
    })
  let #(handed, parked, superseded) =
    handovers(before, returning, after, after_pending)
  let after = replace(after, handed)
  let after_pending = replace(after_pending, parked)
  let taken = taken_from(held, list.append(handed, parked))
  let consumed =
    held
    |> list.filter(fn(found) {
      set.contains(taken, entry.connection_id(found)) || !holds_streams(found)
    })
    |> list.append(expired)
    |> list.map(entry.connection_id)
  let waiting =
    held
    |> list.filter(fn(found) {
      entry.streaming(found) && !set.contains(taken, entry.connection_id(found))
    })
  let parked_keys =
    after_pending
    |> list.filter(entry.streaming)
    |> list.append(waiting)
    |> list.filter_map(fn(owner) {
      key_of(owner) |> result.map(stream_key.owned_text)
    })
    |> set.from_list
  let after_streams = live(after)
  let after_by_key =
    dict.from_list(
      list.map(after_streams, fn(stream) { #(stream.text, stream) }),
    )
  let spared = fn(old: Stream) {
    fn(viewer: Entry) {
      set.contains(held_ids, entry.connection_id(viewer))
      || list.any(after_pending, fn(next) {
        same_session(next, viewer)
        && list.contains(entry.viewer_stream_keys(next), old.text)
      })
    }
  }
  let notices =
    list.flat_map(before_streams, fn(old) {
      case dict.get(after_by_key, old.text) {
        Ok(new) ->
          case
            entry.connection_id(new.owner) == entry.connection_id(old.owner),
            same_session(new.owner, old.owner)
          {
            True, _ -> changed(old, new, after_by_connection, spared(old))
            False, True ->
              handed_over(old, new, after_by_connection, spared(old))
            False, False -> ended(old, after_by_connection)
          }
        Error(Nil) ->
          case set.contains(parked_keys, old.text) {
            True -> []
            False -> ended(old, after_by_connection)
          }
      }
    })
  let activated =
    list.flat_map(after_streams, fn(stream) {
      let fresh = fn(found: Entry) {
        !dict.has_key(before_by_connection, entry.connection_id(found))
        && dict.has_key(retained, entry.connection_id(found))
      }
      case fresh(stream.owner) {
        True -> moved_to(stream, [stream.owner, ..stream.viewers])
        False -> moved_to(stream, list.filter(stream.viewers, fresh))
      }
    })
  let resumed = resumed(handed, returning, after_by_key)
  let lapsed =
    list.flat_map(expired, fn(old) {
      case entry.streaming(old), key_of(old) {
        True, Ok(key) -> {
          let text = stream_key.owned_text(key)
          case
            dict.has_key(after_by_key, text) || set.contains(parked_keys, text)
          {
            True -> []
            False -> {
              let viewers =
                list.filter(after, fn(found) {
                  entry.is_fluxer_voice(found)
                  && entry.channel(found) == entry.channel(old)
                  && list.contains(entry.viewer_stream_keys(found), text)
                })
              ended(Stream(key:, text:, owner: old, viewers:), dict.new())
            }
          }
        }
        _, _ -> []
      }
    })
  let notices = list.flatten([notices, activated, resumed, lapsed])
  let closes =
    list.flat_map(before_streams, fn(old) {
      let targets = case dict.get(after_by_key, old.text) {
        Ok(new) ->
          case
            entry.connection_id(new.owner) == entry.connection_id(old.owner)
          {
            True -> departed(old, new).0
            False -> [old.owner, ..old.viewers]
          }
        Error(Nil) -> [old.owner, ..old.viewers]
      }
      list.map(targets, Close(old, _))
    })
  let revoked =
    before_streams
    |> list.filter(fn(old) {
      case dict.get(after_by_key, old.text) {
        Ok(new) ->
          entry.connection_id(new.owner) != entry.connection_id(old.owner)
          && !same_session(new.owner, old.owner)
        Error(Nil) -> False
      }
    })
    |> list.flat_map(fn(old) {
      list.map(old.viewers, fn(viewer) {
        #(entry.connection_id(viewer), old.text)
      })
    })
    |> set.from_list
  let stripped =
    list.filter_map(after, fn(found) {
      let keys = entry.viewer_stream_keys(found)
      case entry.is_fluxer_voice(found) && keys != [] {
        False -> Error(Nil)
        True -> {
          let kept =
            list.filter(keys, fn(text) {
              case dict.get(after_by_key, text) {
                Ok(stream) ->
                  entry.channel(stream.owner) == entry.channel(found)
                  && entry.connection_id(stream.owner)
                  != entry.connection_id(found)
                  && !set.contains(revoked, #(entry.connection_id(found), text))
                Error(Nil) -> set.contains(parked_keys, text)
              }
            })
          case kept == keys {
            True -> Error(Nil)
            False -> Ok(entry.set_viewer_stream_keys(found, kept) |> entry.bump)
          }
        }
      }
    })
  let rewrites =
    by_connection(cleared)
    |> dict.merge(by_connection(handed))
    |> dict.merge(by_connection(stripped))
    |> dict.values
  Reconciled(rewrites:, parked:, notices:, closes:, consumed:, superseded:)
}

pub fn parked_key(held: List(Entry), text: String) -> Bool {
  list.any(held, fn(found) {
    entry.streaming(found)
    && key_of(found) |> result.map(stream_key.owned_text) == Ok(text)
  })
}

fn unclaimed(found: Entry, live_keys: set.Set(String)) -> Entry {
  let own =
    key_of(found)
    |> result.map(stream_key.owned_text)
    |> result.map(set.contains(live_keys, _))
  case entry.streaming(found), own {
    True, Ok(True) ->
      found
      |> entry.set_flag(voice_state.SelfStream, False)
      |> entry.set_flag(voice_state.StreamPaused, False)
    _, _ -> found
  }
}

fn taken_from(
  held: List(Entry),
  rewrites: List(Entry),
) -> set.Set(ConnectionId) {
  held
  |> list.filter(fn(old) {
    list.any(rewrites, fn(found) { same_session(found, old) })
  })
  |> list.map(entry.connection_id)
  |> set.from_list
}

fn resumed(
  handed: List(Entry),
  held: List(Entry),
  after_by_key: Dict(String, Stream),
) -> List(Notice) {
  list.flat_map(handed, fn(next) {
    case list.find(held, fn(old) { same_session(old, next) }) {
      Error(Nil) -> []
      Ok(old) -> {
        let owned = case entry.streaming(old), key_of(next) {
          True, Ok(key) ->
            case dict.get(after_by_key, stream_key.owned_text(key)) {
              Ok(stream) -> moved_to(stream, [stream.owner, ..stream.viewers])
              Error(Nil) -> []
            }
          _, _ -> []
        }
        let watched =
          entry.viewer_stream_keys(old)
          |> list.filter_map(fn(text) { dict.get(after_by_key, text) })
          |> list.flat_map(fn(stream) {
            case
              list.any(stream.viewers, fn(viewer) {
                entry.connection_id(viewer) == entry.connection_id(next)
              })
            {
              True -> moved_to(stream, [next])
              False -> []
            }
          })
        list.append(owned, watched)
      }
    }
  })
}

fn same_session(left: Entry, right: Entry) -> Bool {
  entry.user(left) == entry.user(right)
  && entry.session_id(left) != None
  && entry.session_id(left) == entry.session_id(right)
}

fn holds_streams(found: Entry) -> Bool {
  entry.is_fluxer_voice(found)
  && { entry.streaming(found) || entry.viewer_stream_keys(found) != [] }
}

fn handovers(
  before: List(Entry),
  held: List(Entry),
  after: List(Entry),
  after_pending: List(Entry),
) -> #(List(Entry), List(Entry), List(ConnectionId)) {
  case list.append(list.filter(before, holds_streams), held) {
    [] -> #([], [], [])
    holders -> {
      let before_by_connection = by_connection(before)
      let after_by_connection = by_connection(after)
      let pending_by_connection = by_connection(after_pending)
      let after_by_session =
        list.fold(list.append(after, after_pending), dict.new(), fn(acc, found) {
          case entry.session_id(found) {
            Some(session) ->
              dict.upsert(acc, session, fn(existing) {
                [found, ..option.unwrap(existing, [])]
              })
            None -> acc
          }
        })
      let #(rewrites, superseded) =
        list.fold(holders, #([], []), fn(acc, old) {
          let #(rewrites, superseded) =
            hand_over(
              old,
              before_by_connection,
              after_by_connection,
              pending_by_connection,
              after_by_session,
            )
          #(list.append(acc.0, rewrites), list.append(acc.1, superseded))
        })
      let #(handed, parked) =
        list.partition(rewrites, fn(found) {
          !dict.has_key(pending_by_connection, entry.connection_id(found))
        })
      #(handed, parked, superseded)
    }
  }
}

fn hand_over(
  old: Entry,
  before_by_connection: Dict(ConnectionId, Entry),
  after_by_connection: Dict(ConnectionId, Entry),
  pending_by_connection: Dict(ConnectionId, Entry),
  after_by_session: Dict(String, List(Entry)),
) -> #(List(Entry), List(ConnectionId)) {
  let current = dict.get(after_by_connection, entry.connection_id(old))
  let stayed = case current {
    Ok(now) -> entry.channel(now) == entry.channel(old)
    Error(Nil) -> False
  }
  let siblings = case entry.session_id(old) {
    Some(session) -> dict.get(after_by_session, session) |> result.unwrap([])
    None -> []
  }
  let successor =
    list.find(siblings, fn(found) {
      entry.connection_id(found) != entry.connection_id(old)
      && same_session(found, old)
      && entry.channel(found) == entry.channel(old)
      && entry.is_fluxer_voice(found)
      && case dict.has_key(pending_by_connection, entry.connection_id(found)) {
        True -> !stayed
        False ->
          !stayed
          || !dict.has_key(before_by_connection, entry.connection_id(found))
      }
    })
  case successor {
    Error(Nil) -> #([], [])
    Ok(next) -> {
      let taken =
        next
        |> entry.set_flag(
          voice_state.SelfStream,
          entry.has(old, voice_state.SelfStream)
            || entry.has(next, voice_state.SelfStream),
        )
        |> entry.set_flag(
          voice_state.StreamPaused,
          case entry.has(old, voice_state.SelfStream) {
            True -> entry.stream_paused(old)
            False -> entry.stream_paused(next)
          },
        )
        |> entry.set_viewer_stream_keys(list.take(
          list.unique(list.append(
            entry.viewer_stream_keys(old),
            entry.viewer_stream_keys(next),
          )),
          max_watched,
        ))
        |> entry.bump
      case current, stayed {
        Ok(now), True -> #(
          [taken, now |> entry.without_stream_state |> entry.bump],
          [entry.connection_id(now)],
        )
        _, _ -> #([taken], [])
      }
    }
  }
}

fn cleared_stream(
  found: Entry,
  before_by_connection: Dict(ConnectionId, Entry),
  retained: Dict(ConnectionId, Entry),
) -> Result(Entry, Nil) {
  use <- bool.guard(!entry.streaming(found), Error(Nil))
  let connection = entry.connection_id(found)
  case
    dict.get(before_by_connection, connection),
    dict.get(retained, connection)
  {
    Ok(old), _ if old != found ->
      case entry.channel(old) == entry.channel(found) {
        True -> Error(Nil)
        False -> Ok(stop_stream(found))
      }
    Ok(_), _ -> Error(Nil)
    Error(Nil), Ok(held) ->
      case entry.streaming(held) {
        True -> Error(Nil)
        False -> Ok(stop_stream(found))
      }
    Error(Nil), Error(Nil) -> Ok(stop_stream(found))
  }
}

fn by_connection(entries: List(Entry)) -> Dict(ConnectionId, Entry) {
  list.fold(entries, dict.new(), fn(acc, found) {
    dict.insert(acc, entry.connection_id(found), found)
  })
}

fn present_in(
  found: Entry,
  after: Dict(ConnectionId, Entry),
  stream: Stream,
) -> Bool {
  case dict.get(after, entry.connection_id(found)) {
    Ok(now) -> entry.in_channel(now, stream_key.owned_channel(stream.key))
    Error(Nil) -> False
  }
}

fn ended(old: Stream, after: Dict(ConnectionId, Entry)) -> List(Notice) {
  let owner_reason = case present_in(old.owner, after, old) {
    True -> wire.UserRequested
    False -> wire.StreamEnded
  }
  [
    notice(
      old.owner,
      wire.delete_event,
      wire.delete(old.text, owner_reason, False),
    ),
    ..list.map(old.viewers, fn(viewer) {
      notice(
        viewer,
        wire.delete_event,
        wire.delete(old.text, wire.StreamEnded, False),
      )
    })
  ]
  |> option.values
}

fn changed(
  old: Stream,
  new: Stream,
  after: Dict(ConnectionId, Entry),
  spared: fn(Entry) -> Bool,
) -> List(Notice) {
  let #(left, kept) = departed(old, new)
  let staying =
    set.from_list(
      list.map(new.viewers, fn(viewer) { entry.session_id(viewer) }),
    )
  let departures =
    left
    |> list.filter(fn(viewer) {
      !set.contains(staying, entry.session_id(viewer)) && !spared(viewer)
    })
    |> list.map(fn(viewer) {
      let reason = case present_in(viewer, after, old) {
        True -> wire.UserRequested
        False -> wire.StreamEnded
      }
      notice(viewer, wire.delete_event, wire.delete(old.text, reason, False))
    })
  let update = case object(old, False) == object(new, False) {
    True -> []
    False -> {
      let payload = wire.object(object(new, False))
      [new.owner, ..kept]
      |> list.map(notice(_, wire.update_event, payload))
    }
  }
  option.values(list.append(departures, update))
}

fn moved_to(stream: Stream, targets: List(Entry)) -> List(Notice) {
  let created = wire.object(object(stream, True))
  targets
  |> list.flat_map(fn(target) {
    [
      notice(target, wire.create_event, created),
      ask_server(target, stream.text),
    ]
  })
  |> option.values
}

fn ask_server(target: Entry, key: String) -> Option(Notice) {
  entry.session_id(target)
  |> option.map(fn(session) { AskServer(session:, key:) })
}

fn handed_over(
  old: Stream,
  new: Stream,
  after: Dict(ConnectionId, Entry),
  spared: fn(Entry) -> Bool,
) -> List(Notice) {
  let staying =
    set.from_list(
      list.map(new.viewers, fn(viewer) { entry.session_id(viewer) }),
    )
  let departures =
    old.viewers
    |> list.filter(fn(viewer) {
      !set.contains(staying, entry.session_id(viewer)) && !spared(viewer)
    })
    |> list.map(fn(viewer) {
      let reason = case present_in(viewer, after, old) {
        True -> wire.UserRequested
        False -> wire.StreamEnded
      }
      notice(viewer, wire.delete_event, wire.delete(old.text, reason, False))
    })
  list.append(
    option.values(departures),
    moved_to(new, [new.owner, ..new.viewers]),
  )
}

fn departed(old: Stream, new: Stream) -> #(List(Entry), List(Entry)) {
  let staying = set.from_list(list.map(new.viewers, entry.connection_id))
  let #(kept, left) =
    list.partition(old.viewers, fn(viewer) {
      set.contains(staying, entry.connection_id(viewer))
    })
  #(left, kept)
}

pub fn close_fields(close: Close, decided_us: Int) -> List(#(String, Json)) {
  let Close(stream:, target:) = close
  let rtc =
    wire.rtc_server_id(
      stream.text,
      voice_key.connection_text(entry.connection_id(stream.owner)),
    )
  let base = [
    #("stream_key", json.string(stream.text)),
    #("rtc_server_id", json.string(rtc)),
    #("channel_id", id.channel_json(stream_key.owned_channel(stream.key))),
    #("user_id", id.user_json(entry.user(target))),
    #("connection_id", voice_key.connection_json(entry.connection_id(target))),
    #("region_id", json.string(region(stream.owner))),
    ..server_field(stream.owner, [#("decided_us", json.int(decided_us))])
  ]
  case stream_key.owned_guild(stream.key) {
    Some(guild) -> [#("guild_id", id.guild_json(guild)), ..base]
    None -> base
  }
}

fn server_field(
  owner: Entry,
  rest: List(#(String, Json)),
) -> List(#(String, Json)) {
  case entry.server_id(owner) {
    Some(server) -> [#("server_id", json.string(server)), ..rest]
    None -> rest
  }
}

fn notice(target: Entry, event: String, payload: RawJson) -> Option(Notice) {
  entry.session_id(target)
  |> option.map(fn(session) { Notice(session:, event:, payload:) })
}

pub fn lost(entries: List(Entry), found: Entry) -> List(Notice) {
  let connection = entry.connection_id(found)
  live(entries)
  |> list.flat_map(fn(stream) {
    let lost =
      wire.server_update(
        stream.text,
        stream_key.owned_guild(stream.key),
        "",
        None,
      )
    let viewing =
      list.any(stream.viewers, fn(viewer) {
        entry.connection_id(viewer) == connection
      })
    case entry.connection_id(stream.owner) == connection, viewing {
      True, _ ->
        [stream.owner, ..stream.viewers]
        |> list.map(notice(_, wire.server_update_event, lost))
      False, True -> [notice(found, wire.server_update_event, lost)]
      False, False -> []
    }
  })
  |> option.values
}

pub fn answer_json(answer: Answer) -> Json {
  case answer {
    Refused(reason) ->
      json.object([
        #("ok", json.bool(False)),
        #("reason", json.string(wire.reason_text(reason))),
      ])
    Ready(
      connection:,
      owner_connection:,
      region:,
      server_id:,
      down:,
      authorized_us:,
    ) ->
      json.object([
        #("ok", json.bool(True)),
        #("connection_id", voice_key.connection_json(connection)),
        #("owner_connection_id", voice_key.connection_json(owner_connection)),
        #("region", json.string(region)),
        #("server_id", json.nullable(server_id, json.string)),
        #("down", json.bool(down)),
        #("authorized_us", json.nullable(authorized_us, json.int)),
      ])
    Created(stream) ->
      json.object([
        #("ok", json.bool(True)),
        #("stream", wire.object_json(stream)),
      ])
    Joining ->
      json.object([#("ok", json.bool(True)), #("joining", json.bool(True))])
    Done -> json.object([#("ok", json.bool(True))])
  }
}

pub fn answer_decoder() -> Decoder(Answer) {
  use ok <- decode.field("ok", decode.bool)
  case ok {
    False -> {
      use text <- decode.field("reason", decode.string)
      case wire.reason_of(text) {
        Ok(reason) -> decode.success(Refused(reason))
        Error(Nil) -> decode.failure(Done, "reason")
      }
    }
    True ->
      decode.one_of(ready_decoder(), [
        created_decoder(),
        joining_decoder(),
        decode.success(Done),
      ])
  }
}

fn ready_decoder() -> Decoder(Answer) {
  use connection <- decode.field("connection_id", voice_key.decoder())
  use owner_connection <- decode.field(
    "owner_connection_id",
    voice_key.decoder(),
  )
  use region <- decode.field("region", decode.string)
  use server_id <- decode.field("server_id", decode.optional(decode.string))
  use down <- decode.field("down", decode.bool)
  use authorized_us <- decode.optional_field(
    "authorized_us",
    None,
    decode.optional(decode.int),
  )
  decode.success(Ready(
    connection:,
    owner_connection:,
    region:,
    server_id:,
    down:,
    authorized_us:,
  ))
}

fn joining_decoder() -> Decoder(Answer) {
  use joining <- decode.field("joining", decode.bool)
  case joining {
    True -> decode.success(Joining)
    False -> decode.failure(Done, "joining")
  }
}

pub fn joining(
  entries: List(Entry),
  pending: List(#(UserId, String, ConnectionId)),
  key: Owned,
  user: UserId,
  session_id: String,
) -> Bool {
  let channel = stream_key.owned_channel(key)
  let connected =
    list.filter_map(entries, fn(found) {
      case
        entry.user(found) == user
        && entry.in_channel(found, channel)
        && entry.session_id(found) == Some(session_id)
      {
        True -> Ok(entry.connection_id(found))
        False -> Error(Nil)
      }
    })
  list.any(pending, fn(join) {
    join.0 == user && join.1 == session_id && !list.contains(connected, join.2)
  })
}

fn created_decoder() -> Decoder(Answer) {
  use stream <- decode.field("stream", wire.object_decoder())
  decode.success(Created(stream))
}
