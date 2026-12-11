// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/api/client as api
import fluxer_gateway/config/durations
import fluxer_gateway/core/clock.{type Deadline}
import fluxer_gateway/core/id
import fluxer_gateway/push/chunks
import fluxer_gateway/push/metrics
import fluxer_gateway/push/permit
import fluxer_gateway/push/settings.{type Settings}
import fluxer_gateway/push/settings_cache
import fluxer_gateway/push/throttle
import gleam/dict.{type Dict}
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/json
import gleam/list
import gleam/option.{None, Some}
import gleam/result

@external(erlang, "lists", "usort")
fn usort_ints(ids: List(Int)) -> List(Int)

fn result_slack_ms() -> Int {
  durations.push().fetch_result_slack_ms
}

const chunk_size = 200

const max_in_flight = 4

fn max_chunk_ms() -> Int {
  durations.push().fetch_max_chunk_ms
}

pub type Unresolved {
  ApiError
  Timeout
  Throttled
  ApiOpen
  FailedEntryReason
  ShapeMismatch
  MalformedRow
  NodeQueueFull
  WorkerLost
}

pub type Row {
  Resolved(Settings)
  Unresolved(Unresolved)
}

fn reason_label(reason: Unresolved) -> String {
  case reason {
    ApiError -> "api_error"
    Timeout -> "timeout"
    Throttled -> "throttled"
    ApiOpen -> "api_open"
    FailedEntryReason -> "failed_entry"
    ShapeMismatch -> "shape_mismatch"
    MalformedRow -> "malformed_row"
    NodeQueueFull -> "node_queue_full"
    WorkerLost -> "worker_lost"
  }
}

pub fn resolve(
  guild guild: Int,
  users users: List(Int),
  author author: Int,
  deadline deadline: Deadline,
) -> Dict(Int, Row) {
  let #(known, missing) =
    list.filter(users, fn(user) { user != author })
    |> settings_cache.lookup_many(guild)
    |> list.fold(#([], []), fn(acc, pair) {
      let #(known, missing) = acc
      let #(user, found) = pair
      case found {
        settings_cache.Cached(found) -> #(
          [#(user, Resolved(found)), ..known],
          missing,
        )
        settings_cache.FailedEntry -> #(
          [#(user, Unresolved(FailedEntryReason)), ..known],
          missing,
        )
        settings_cache.Uncached -> #(known, [user, ..missing])
      }
    })
  let fill = settings_cache.new_fill()
  let #(fetched, _) =
    chunks.run(
      chunks: missing
        |> usort_ints
        |> list.sized_chunk(chunk_size),
      limit: max_in_flight,
      wait: fn() { clock.remaining_ms(deadline) + result_slack_ms() },
      work: fn(chunk) { fetch_chunk(fill, guild, chunk, deadline) },
      state: [],
      done: fn(rows, chunk, outcome) {
        case outcome {
          Ok(chunk_rows) -> [chunk_rows, ..rows]
          Error(lost) -> {
            settings_cache.release_settings(fill, chunk, guild)
            let reason = case lost {
              chunks.Crashed -> WorkerLost
              chunks.TimedOut -> Timeout
            }
            [unresolved(chunk, reason), ..rows]
          }
        }
      },
    )
  dict.from_list(list.append(known, list.flatten(list.reverse(fetched))))
}

fn unresolved(users: List(Int), reason: Unresolved) -> List(#(Int, Row)) {
  metrics.skipped(reason_label(reason), list.length(users))
  list.map(users, fn(user) { #(user, Unresolved(reason)) })
}

fn fetch_chunk(
  fill: settings_cache.Fill,
  guild: Int,
  users: List(Int),
  deadline: Deadline,
) -> List(#(Int, Row)) {
  case permit.acquire(permit.SettingsFetch, clock.remaining_ms(deadline)) {
    Error(_) -> unresolved(users, NodeQueueFull)
    Ok(held) -> {
      let rows = case throttle.offer(throttle.UserGuildSettings) {
        throttle.Rejected -> unresolved(users, Throttled)
        throttle.Admitted -> request_chunk(fill, guild, users, deadline)
      }
      permit.release(held)
      rows
    }
  }
}

fn request_chunk(
  fill: settings_cache.Fill,
  guild: Int,
  users: List(Int),
  deadline: Deadline,
) -> List(#(Int, Row)) {
  settings_cache.reserve_settings(fill, users, guild)
  case call(guild, users, deadline) {
    Ok(data) -> install(fill, guild, users, data)
    Error(reason) -> {
      settings_cache.fail_settings(fill, users, guild)
      unresolved(users, reason)
    }
  }
}

fn call(
  guild: Int,
  users: List(Int),
  deadline: Deadline,
) -> Result(Dynamic, Unresolved) {
  let chunk_deadline =
    clock.earliest(deadline, clock.deadline_in(max_chunk_ms()))
  let reply =
    api.call(
      "get_user_guild_settings",
      [
        #("user_ids", json.array(users, id.json)),
        #("guild_id", id.json(guild)),
      ],
      chunk_deadline,
    )
  case reply {
    Ok(data) -> {
      throttle.record_accept(throttle.UserGuildSettings)
      Ok(data)
    }
    Error(api.ApiTimeout) -> Error(Timeout)
    Error(api.ApiUnavailable) -> Error(ApiOpen)
    Error(api.ApiHttp(_))
    | Error(api.ApiRejected(..))
    | Error(api.ApiBadReply) -> Error(ApiError)
  }
}

fn parse(
  users: List(Int),
  data: Dynamic,
) -> Result(List(#(Int, Result(Settings, Nil))), Nil) {
  case
    decode.run(
      data,
      decode.at(["user_guild_settings"], decode.list(decode.dynamic)),
    )
  {
    Ok(rows) ->
      case list.length(rows) == list.length(users) {
        True ->
          Ok(
            list.zip(users, rows)
            |> list.map(fn(pair) { #(pair.0, parse_row(pair.1)) }),
          )
        False -> Error(Nil)
      }
    Error(_) -> Error(Nil)
  }
}

fn parse_row(raw: Dynamic) -> Result(Settings, Nil) {
  {
    use row <- result.try(decode.run(raw, decode.optional(decode.dynamic)))
    case row {
      None -> Ok(settings.defaults())
      Some(row) -> decode.run(row, settings.decoder())
    }
  }
  |> result.replace_error(Nil)
}

fn install(
  fill: settings_cache.Fill,
  guild: Int,
  users: List(Int),
  data: Dynamic,
) -> List(#(Int, Row)) {
  case parse(users, data) {
    Ok(rows) ->
      list.map(rows, fn(pair) {
        let #(user, parsed) = pair
        case parsed {
          Ok(found) -> {
            settings_cache.fill_settings(fill, user, guild, found)
            #(user, Resolved(found))
          }
          Error(Nil) -> {
            settings_cache.release_settings(fill, [user], guild)
            metrics.skipped(reason_label(MalformedRow), 1)
            #(user, Unresolved(MalformedRow))
          }
        }
      })
    Error(Nil) -> {
      settings_cache.release_settings(fill, users, guild)
      unresolved(users, ShapeMismatch)
    }
  }
}

pub fn load(
  guild guild: Int,
  users users: List(Int),
  deadline deadline: Deadline,
) -> Result(List(#(Int, Result(Settings, Nil))), Unresolved) {
  case permit.acquire(permit.SettingsFetch, clock.remaining_ms(deadline)) {
    Error(_) -> Error(NodeQueueFull)
    Ok(held) -> {
      let rows = case throttle.offer(throttle.UserGuildSettings) {
        throttle.Rejected -> Error(Throttled)
        throttle.Admitted ->
          call(guild, users, deadline)
          |> result.try(fn(data) {
            parse(users, data) |> result.replace_error(ShapeMismatch)
          })
      }
      permit.release(held)
      rows
    }
  }
}
