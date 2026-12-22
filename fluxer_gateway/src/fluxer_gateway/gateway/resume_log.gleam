// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/clock
import fluxer_gateway/core/id.{type UserId}
import fluxer_gateway/gateway/counter_table
import gleam/option.{type Option, None, Some}
import logging

const sample_table = "gateway_resume_failure_log"

const per_second = 1

pub fn create_table() -> Nil {
  counter_table.create(sample_table)
}

pub fn prune() -> Nil {
  counter_table.prune_buckets_before(sample_table, second() - 1)
}

pub fn failed(reason: String, user: Option(UserId)) -> Nil {
  case counter_table.bump(sample_table, #(reason, second())) {
    Ok(count) if count <= per_second ->
      logging.log(
        logging.Info,
        "Resume failed: reason=" <> reason <> " user_id=" <> user_text(user),
      )
    _ -> Nil
  }
}

fn second() -> Int {
  clock.system_ms() / 1000
}

fn user_text(user: Option(UserId)) -> String {
  case user {
    Some(user) -> id.user_id_to_string(user)
    None -> "unknown"
  }
}
