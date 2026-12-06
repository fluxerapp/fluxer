// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/clock
import fluxer_gateway/core/id.{type UserId}
import fluxer_gateway/gateway/counter_table
import gleam/dynamic.{type Dynamic}
import gleam/erlang/charlist.{type Charlist}
import gleam/int
import gleam/option.{type Option, None, Some}
import gleam/string
import logging

const sample_table = "gateway_resume_failure_log"

const per_second = 1

@external(erlang, "inet", "parse_ipv4strict_address")
fn parse_ipv4(text: Charlist) -> Result(#(Int, Int, Int, Int), Dynamic)

@external(erlang, "inet", "parse_ipv6strict_address")
fn parse_ipv6(
  text: Charlist,
) -> Result(#(Int, Int, Int, Int, Int, Int, Int, Int), Dynamic)

pub fn create_table() -> Nil {
  counter_table.create(sample_table)
}

pub fn prune() -> Nil {
  counter_table.prune_buckets_before(sample_table, second() - 1)
}

pub fn failed(reason: String, user: Option(UserId), peer_ip: String) -> Nil {
  case counter_table.bump(sample_table, #(reason, second())) {
    Ok(count) if count <= per_second ->
      logging.log(
        logging.Info,
        "Resume failed: reason="
          <> reason
          <> " user_id="
          <> user_text(user)
          <> " peer="
          <> masked(peer_ip),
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

pub fn masked(peer_ip: String) -> String {
  let text = charlist.from_string(peer_ip)
  case parse_ipv4(text), parse_ipv6(text) {
    Ok(#(a, b, c, _)), _ ->
      string.join([int.to_string(a), int.to_string(b), int.to_string(c)], ".")
      <> ".0/24"
    _, Ok(#(a, b, c, _, _, _, _, _)) ->
      string.join([int.to_base16(a), int.to_base16(b), int.to_base16(c)], ":")
      |> string.lowercase
      <> "::/48"
    Error(_), Error(_) -> "unknown"
  }
}
