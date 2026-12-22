// SPDX-License-Identifier: AGPL-3.0-or-later

import envoy
import fluxer_gateway/app/application
import fluxer_gateway/app/http as app_http
import fluxer_gateway/app/supervisor.{
  type Child, ClusterHandoff, ClusterMembership, GuildEtsOwner, GuildManager,
  HttpListener, NatsPool, PushPermit, PushServer, Rollout, RolloutChanges,
  RpcServer, SessionManager, SessionTransfer, StartGate,
}
import fluxer_gateway/config/build_info
import fluxer_gateway/config/draining
import fluxer_gateway/config/settings
import fluxer_gateway/core/node
import fluxer_gateway/infra/harness
import gleam/erlang/application as erlang_application
import gleam/erlang/process
import gleam/http/request
import gleam/http/response
import gleam/httpc
import gleam/int
import gleam/list
import gleam/result
import support/isolation

fn get(path: String) -> #(Int, String) {
  let #(status, body, _) = get_versioned(path)
  #(status, body)
}

fn get_versioned(path: String) -> #(Int, String, Result(String, Nil)) {
  let assert Ok(port) = app_http.bound_port()
  let assert Ok(req) =
    request.to("http://127.0.0.1:" <> int.to_string(port) <> path)
  let assert Ok(response) = httpc.send(req)
  let #(header, _) = build_info.version_header()
  #(response.status, response.body, response.get_header(response, header))
}

fn fast_drain() -> Nil {
  isolation.set_durations(fn(d) {
    settings.Durations(
      ..d,
      app: settings.AppDurations(
        drain_deadline_ms: 600_000,
        drain_frame_flush_ms: 20,
        drain_handoff_wait_ms: 2000,
        drain_socket_notice_delay_ms: 20,
      ),
    )
  })
}

fn index(children: List(Child), child: Child) -> Int {
  children
  |> list.index_map(fn(planned, at) { #(planned, at) })
  |> list.key_find(child)
  |> result.unwrap(-1)
}

fn before(children: List(Child), first: Child, second: Child) -> Bool {
  case index(children, first), index(children, second) {
    -1, _ | _, -1 -> True
    a, b -> a < b
  }
}

const roles = [
  node.AllRoles,
  node.Websocket,
  node.Sessions,
  node.Presence,
  node.Guilds,
  node.Calls,
  node.Push,
]

pub fn every_role_boots_dependencies_before_their_users_test() {
  list.each([True, False], fn(cluster) {
    list.each(roles, fn(role) {
      let children =
        supervisor.plan(
          settings.Settings(
            ..settings.defaults(),
            role:,
            cluster_enabled: cluster,
          ),
        )
      assert list.last(children) == Ok(HttpListener)
      assert list.unique(children) == children
      assert before(children, RpcServer, Rollout)
      assert before(children, NatsPool, Rollout)
      assert before(children, Rollout, StartGate)
      assert before(children, RolloutChanges, Rollout)
      assert before(children, RolloutChanges, StartGate)
      assert before(children, SessionTransfer, SessionManager)
      assert before(children, GuildEtsOwner, GuildManager)
      assert before(children, PushPermit, PushServer)
      assert before(children, ClusterMembership, ClusterHandoff)
    })
  })
}

pub fn every_planned_child_is_running_test() {
  let planned = supervisor.plan(isolation.pristine_settings())
  let running = harness.running()
  assert list.length(running) == list.length(planned)
  list.index_map(planned, fn(_, at) { at })
  |> list.each(fn(at) {
    let assert Ok(pid) = list.key_find(running, at)
    assert process.is_alive(pid)
  })
}

pub fn invalid_settings_refuse_to_boot_without_touching_the_running_app_test() {
  let before = settings.get()
  envoy.set("FLUXER_GATEWAY_PINNED_GUILD_IDS", "not-a-guild")
  let started = application.start(erlang_application.Normal, [])
  envoy.unset("FLUXER_GATEWAY_PINNED_GUILD_IDS")
  let assert Error(application.InvalidSettings(_)) = started
  assert settings.get() == before
}

pub fn health_routes_follow_drain_and_undrain_test() {
  assert get("/_health") == #(200, "OK")
  assert get("/_health/./") == #(200, "OK")
  let #(status, _) = get("/nope/../_metrics")
  assert status == 200
  assert get("/_health/drain") == #(200, "DRAINING")
  assert draining.is_draining()
  assert get("/_health/ready") == #(503, "DRAINING")
  assert get("/_health/undrain") == #(200, "READY")
  assert !draining.is_draining()
  let #(status, _) = get("/missing")
  assert status == 404
}

pub fn every_http_answer_carries_the_build_version_test() {
  let #(_, version) = build_info.version_header()
  let #(status, _, health) = get_versioned("/_health")
  assert status == 200
  assert health == Ok(version)
  let #(status, _, metrics) = get_versioned("/_metrics")
  assert status == 200
  assert metrics == Ok(version)
  let #(status, _, missing) = get_versioned("/missing")
  assert status == 404
  assert missing == Ok(version)
}

pub fn prep_stop_drains_once_and_flags_readiness_test() {
  fast_drain()
  assert application.prep_stop(Nil) == Nil
  assert draining.is_draining()
  assert get("/_health/ready") == #(503, "DRAINING")
  assert application.prep_stop(Nil) == Nil
  assert draining.is_draining()
}
