// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id
import fluxer_gateway/core/session.{type SessionId, type SessionRef}
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/set.{type Set}

pub type Snapshot {
  Snapshot(held: Dict(Int, List(SessionRef)), connected: Set(Int))
}

pub type Change {
  Active(user: Int, active: Bool)
  Hold(session: SessionId, hold: Bool)
  Joined(ref: SessionRef)
  Left(session: String)
  Rebound(ref: SessionRef)
}

pub opaque type Engagement {
  Engagement(
    holds: Dict(String, Bool),
    active: Set(Int),
    users: Dict(Int, Dict(String, SessionRef)),
    owners: Dict(String, Int),
    revision: Option(Int),
    snapshot: Snapshot,
  )
}

pub fn new() -> Engagement {
  Engagement(
    holds: dict.new(),
    active: set.new(),
    users: dict.new(),
    owners: dict.new(),
    revision: None,
    snapshot: empty(),
  )
}

pub fn empty() -> Snapshot {
  Snapshot(held: dict.new(), connected: set.new())
}

pub fn snapshot(engagement: Engagement) -> Snapshot {
  engagement.snapshot
}

pub fn revision(engagement: Engagement) -> Option(Int) {
  engagement.revision
}

pub fn size(engagement: Engagement) -> Int {
  dict.size(engagement.owners)
}

pub fn settle(
  engagement: Engagement,
  revision: Int,
  sessions: Int,
) -> Engagement {
  case engagement.revision, size(engagement) == sessions {
    Some(_), True -> Engagement(..engagement, revision: Some(revision))
    _, _ -> Engagement(..engagement, revision: None)
  }
}

pub fn apply(engagement: Engagement, change: Change) -> Engagement {
  case change {
    Active(user:, active:) -> set_active(engagement, user, active)
    Hold(session:, hold:) -> set_hold(engagement, session, hold)
    Joined(ref) -> put_ref(engagement, ref)
    Rebound(ref) ->
      case dict.has_key(engagement.owners, key(ref)) {
        True -> put_ref(engagement, ref)
        False -> engagement
      }
    Left(session) -> drop_ref(engagement, session)
  }
}

fn set_active(engagement: Engagement, user: Int, active: Bool) -> Engagement {
  case set.contains(engagement.active, user) == active {
    True -> engagement
    False ->
      Engagement(..engagement, active: case active {
        True -> set.insert(engagement.active, user)
        False -> set.delete(engagement.active, user)
      })
      |> refresh(user)
  }
}

fn set_hold(
  engagement: Engagement,
  holder: SessionId,
  hold: Bool,
) -> Engagement {
  let held = session.session_id_to_string(holder)
  case dict.get(engagement.holds, held) {
    Ok(existing) if existing == hold -> engagement
    _ -> {
      let engagement =
        Engagement(
          ..engagement,
          holds: dict.insert(engagement.holds, held, hold),
        )
      case dict.get(engagement.owners, held) {
        Ok(user) -> refresh(engagement, user)
        Error(Nil) -> engagement
      }
    }
  }
}

fn put_ref(engagement: Engagement, ref: SessionRef) -> Engagement {
  let held = key(ref)
  let user = id.user_id_to_int(ref.user)
  let engagement = case dict.get(engagement.owners, held) {
    Ok(previous) if previous != user ->
      forget(engagement, held, previous) |> refresh(previous)
    _ -> engagement
  }
  Engagement(
    ..engagement,
    users: dict.upsert(engagement.users, user, fn(existing) {
      option.unwrap(existing, dict.new()) |> dict.insert(held, ref)
    }),
    owners: dict.insert(engagement.owners, held, user),
  )
  |> refresh(user)
}

fn drop_ref(engagement: Engagement, held: String) -> Engagement {
  case dict.get(engagement.owners, held) {
    Ok(user) ->
      Engagement(
        ..forget(engagement, held, user),
        holds: dict.delete(engagement.holds, held),
      )
      |> refresh(user)
    Error(Nil) -> engagement
  }
}

fn forget(engagement: Engagement, held: String, user: Int) -> Engagement {
  let users = case dict.get(engagement.users, user) {
    Ok(refs) -> {
      let rest = dict.delete(refs, held)
      case dict.is_empty(rest) {
        True -> dict.delete(engagement.users, user)
        False -> dict.insert(engagement.users, user, rest)
      }
    }
    Error(Nil) -> engagement.users
  }
  Engagement(..engagement, users:, owners: dict.delete(engagement.owners, held))
}

fn refresh(engagement: Engagement, user: Int) -> Engagement {
  let Snapshot(held:, connected:) = engagement.snapshot
  let snapshot = case dict.get(engagement.users, user) {
    Error(Nil) ->
      Snapshot(
        held: dict.delete(held, user),
        connected: set.delete(connected, user),
      )
    Ok(refs) ->
      Snapshot(
        held: case
          list.filter(dict.values(refs), session_engaged(engagement, _))
        {
          [] -> dict.delete(held, user)
          engaged -> dict.insert(held, user, engaged)
        },
        connected: set.insert(connected, user),
      )
  }
  Engagement(..engagement, snapshot:)
}

pub fn rebuild(
  engagement: Engagement,
  sessions: List(SessionRef),
  revision: Int,
) -> Engagement {
  let present = list.map(sessions, key) |> set.from_list
  let fresh =
    Engagement(
      ..new(),
      holds: dict.filter(engagement.holds, fn(held, _) {
        set.contains(present, held)
      }),
      active: engagement.active,
    )
  let fresh =
    list.fold(sessions, fresh, fn(acc, ref) {
      let user = id.user_id_to_int(ref.user)
      Engagement(
        ..acc,
        users: dict.upsert(acc.users, user, fn(existing) {
          option.unwrap(existing, dict.new()) |> dict.insert(key(ref), ref)
        }),
        owners: dict.insert(acc.owners, key(ref), user),
      )
    })
  let built =
    dict.fold(fresh.users, fresh, fn(acc, user, _) { refresh(acc, user) })
  Engagement(..built, revision: Some(revision))
}

fn key(ref: SessionRef) -> String {
  session.session_id_to_string(ref.id)
}

fn session_engaged(engagement: Engagement, ref: SessionRef) -> Bool {
  case dict.get(engagement.holds, key(ref)) {
    Ok(hold) -> hold
    Error(Nil) -> set.contains(engagement.active, id.user_id_to_int(ref.user))
  }
}

pub fn released_holds(
  engagement: Engagement,
  sessions: List(SessionId),
) -> List(SessionId) {
  list.filter(sessions, fn(item) {
    dict.get(engagement.holds, session.session_id_to_string(item)) == Ok(False)
  })
}

pub fn released_keys(
  engagement: Engagement,
  sessions: List(String),
) -> List(String) {
  list.filter(sessions, fn(held) {
    dict.get(engagement.holds, held) == Ok(False)
  })
}

pub fn is_engaged(snapshot: Snapshot, user: Int) -> Bool {
  dict.has_key(snapshot.held, user)
}

pub fn is_connected(snapshot: Snapshot, user: Int) -> Bool {
  set.contains(snapshot.connected, user)
}

pub fn connected_set(snapshot: Snapshot) -> Set(Int) {
  snapshot.connected
}
