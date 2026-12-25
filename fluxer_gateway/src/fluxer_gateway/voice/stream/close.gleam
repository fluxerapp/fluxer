// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/api/client as api
import fluxer_gateway/telemetry/metrics
import fluxer_gateway/util/backoff
import fluxer_gateway/voice/api_work
import fluxer_gateway/voice/stream/model.{type Close}
import fluxer_gateway/voice/stream/stamp
import fluxer_gateway/voice/token
import gleam/bool
import gleam/erlang/process
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{type Option}
import logging

pub const kind = "voice_close_stream"

const retry_base_ms = 250

const retry_max_ms = 10_000

const max_attempts = 8

const dropped = "fluxer_gateway_voice_stream_close_dropped_total"

pub fn send(closes: List(Close)) -> Nil {
  use <- bool.guard(closes == [], Nil)
  let decided_us = stamp.next_us()
  list.each(closes, fn(close) {
    let fields = model.close_fields(close, decided_us)
    api_work.spawn(fn() { deliver(fields, 1) })
  })
}

fn deliver(fields: List(#(String, Json)), attempt: Int) -> Nil {
  case token.api_send_refused(kind, fields) {
    Ok(Nil) -> Nil
    Error(api.Refused(reason, retry_after_ms)) ->
      case api.is_retryable(reason) && attempt < max_attempts {
        True -> {
          process.sleep(retry_delay_ms(attempt, retry_after_ms))
          deliver(fields, attempt + 1)
        }
        False -> give_up(reason, attempt)
      }
  }
}

pub fn retry_delay_ms(attempt: Int, retry_after_ms: Option(Int)) -> Int {
  let floor =
    int.max(
      backoff.capped_ms(attempt - 1, retry_base_ms, retry_max_ms),
      option.unwrap(retry_after_ms, 0),
    )
  backoff.above_ms(floor, floor / 2)
}

fn give_up(reason: api.ApiError, attempts: Int) -> Nil {
  logging.log(
    logging.Error,
    "Voice stream close dropped: attempts="
      <> int.to_string(attempts)
      <> " reason="
      <> api.describe(reason),
  )
  metrics.counter(dropped, [], 1)
}
