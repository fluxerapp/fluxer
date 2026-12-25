// SPDX-License-Identifier: AGPL-3.0-or-later

import gleam/bit_array
import gleam/crypto
import gleam/option.{type Option, None}
import gleam/string

const label = "fluxer.dave.static-client-session-id"

const hash_bytes = 32

pub fn static_client_session_id(auth_hash: BitArray) -> Result(String, Nil) {
  case bit_array.byte_size(auth_hash) == hash_bytes {
    False -> Error(Nil)
    True ->
      case
        crypto.hash(
          crypto.Sha256,
          bit_array.concat([bit_array.from_string(label), <<0>>, auth_hash]),
        )
      {
        <<
          time_low:size(48),
          _:size(4),
          time_high:size(12),
          _:size(2),
          rest:size(62),
          _:bits,
        >> ->
          <<
            time_low:size(48),
            8:size(4),
            time_high:size(12),
            2:size(2),
            rest:size(62),
          >>
          |> bit_array.base16_encode
          |> string.lowercase
          |> uuid_text
          |> Ok
        _ -> Error(Nil)
      }
  }
}

pub fn for_ready(bot: Bool, auth_hash: BitArray) -> Option(String) {
  case bot {
    False -> static_client_session_id(auth_hash) |> option.from_result
    True -> None
  }
}

fn uuid_text(hex: String) -> String {
  string.join(
    [
      string.slice(hex, 0, 8),
      string.slice(hex, 8, 4),
      string.slice(hex, 12, 4),
      string.slice(hex, 16, 4),
      string.slice(hex, 20, 12),
    ],
    "-",
  )
}
