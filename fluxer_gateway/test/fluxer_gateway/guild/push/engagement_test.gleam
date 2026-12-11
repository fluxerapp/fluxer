// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id
import fluxer_gateway/core/session
import fluxer_gateway/guild/push/engagement
import gleam/erlang/process
import gleam/list

fn ref(user: Int) -> session.SessionRef {
  let assert Ok(user_id) = id.user_id(user)
  session.SessionRef(
    id: session.new_session_id(),
    user: user_id,
    inbox: process.new_subject(),
  )
}

fn joined(e: engagement.Engagement, refs: List(session.SessionRef)) {
  list.fold(refs, e, fn(acc, found) {
    engagement.apply(acc, engagement.Joined(found))
  })
}

pub fn presence_active_user_is_engaged_test() {
  let a = ref(10)
  let b = ref(20)
  let e =
    engagement.new()
    |> engagement.apply(engagement.Active(10, True))
    |> joined([a, b])
  let snapshot = engagement.snapshot(e)
  let assert True = engagement.is_engaged(snapshot, 10)
  let assert False = engagement.is_engaged(snapshot, 20)
  let assert True = engagement.is_connected(snapshot, 20)
}

pub fn released_hold_is_never_engaged_test() {
  let a = ref(10)
  let e =
    engagement.new()
    |> engagement.apply(engagement.Active(10, True))
    |> engagement.apply(engagement.Hold(a.id, False))
    |> joined([a])
  let snapshot = engagement.snapshot(e)
  let assert False = engagement.is_engaged(snapshot, 10)
  let assert [_] = engagement.released_holds(e, [a.id])
}

pub fn hold_engages_an_idle_user_test() {
  let a = ref(10)
  let e =
    engagement.new()
    |> engagement.apply(engagement.Hold(a.id, True))
    |> joined([a])
  let assert True = engagement.is_engaged(engagement.snapshot(e), 10)
}

pub fn snapshot_follows_changes_like_a_rebuild_test() {
  let a = ref(10)
  let e = joined(engagement.new(), [a])
  let assert False = engagement.is_engaged(engagement.snapshot(e), 10)
  let e = engagement.apply(e, engagement.Active(10, True))
  let assert True = engagement.is_engaged(engagement.snapshot(e), 10)
  let rebuilt = engagement.rebuild(e, [a], 1)
  let assert True = engagement.snapshot(rebuilt) == engagement.snapshot(e)
}
