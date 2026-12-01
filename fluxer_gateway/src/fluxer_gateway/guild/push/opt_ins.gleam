// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/packed_ids.{type PackedIds}
import fluxer_gateway/push/settings.{type Settings}
import gleam/dict.{type Dict}
import gleam/list
import gleam/option.{type Option, None, Some}

const touch_horizon_ms = 120_000

const max_cached_channels = 512

@external(erlang, "lists", "usort")
fn usort(ids: List(Int)) -> List(Int)

pub type OptIn {
  OptIn(guild: Bool, channels: Dict(Int, Bool))
}

pub opaque type OptIns {
  OptIns(
    users: Dict(Int, OptIn),
    touched: Dict(Int, #(Int, Int)),
    channels: Dict(Int, PackedIds),
  )
}

pub fn new() -> OptIns {
  OptIns(users: dict.new(), touched: dict.new(), channels: dict.new())
}

pub fn size(opt_ins: OptIns) -> Int {
  dict.size(opt_ins.users)
}

pub fn of_settings(found: Settings) -> Option(OptIn) {
  case
    settings.mobile_push(found) && settings.mute(found) != settings.MutedForever
  {
    False -> None
    True -> {
      let guild = settings.explicit_level(found, 0) == Some(0)
      let channels =
        list.fold(settings.override_channels(found), dict.new(), fn(acc, at) {
          case wants(found, at) {
            wanted if wanted == guild -> acc
            wanted -> dict.insert(acc, at, wanted)
          }
        })
      case guild || list.contains(dict.values(channels), True) {
        True -> Some(OptIn(guild:, channels:))
        False -> None
      }
    }
  }
}

fn wants(found: Settings, channel: Int) -> Bool {
  let muted = case settings.override_for(found, channel) {
    Some(override) -> settings.override_mute(override) == settings.MutedForever
    None -> False
  }
  !muted && settings.explicit_level(found, channel) == Some(0)
}

fn wanted_in(opt_in: OptIn, channel: Int) -> Bool {
  case dict.get(opt_in.channels, channel) {
    Ok(wanted) -> wanted
    Error(Nil) -> opt_in.guild
  }
}

pub fn candidates(opt_ins: OptIns, channel: Int) -> #(OptIns, PackedIds) {
  case dict.get(opt_ins.channels, channel) {
    Ok(found) -> #(opt_ins, found)
    Error(Nil) -> {
      let found =
        dict.fold(opt_ins.users, [], fn(acc, user, opt_in) {
          case wanted_in(opt_in, channel) {
            True -> [user, ..acc]
            False -> acc
          }
        })
        |> usort
        |> packed_ids.from_list
      let cached = case dict.size(opt_ins.channels) >= max_cached_channels {
        True -> dict.new()
        False -> opt_ins.channels
      }
      #(OptIns(..opt_ins, channels: dict.insert(cached, channel, found)), found)
    }
  }
}

pub fn set(opt_ins: OptIns, user: Int, opt_in: Option(OptIn)) -> OptIns {
  case dict.get(opt_ins.users, user), opt_in {
    Error(Nil), None -> opt_ins
    Ok(current), Some(next) if current == next -> opt_ins
    _, None ->
      OptIns(
        ..opt_ins,
        users: dict.delete(opt_ins.users, user),
        channels: dict.new(),
      )
    _, Some(next) ->
      OptIns(
        ..opt_ins,
        users: dict.insert(opt_ins.users, user, next),
        channels: dict.new(),
      )
  }
}

pub fn touch(opt_ins: OptIns, user: Int, stamp: Int, now_ms: Int) -> OptIns {
  OptIns(
    ..opt_ins,
    touched: dict.insert(opt_ins.touched, user, #(stamp, now_ms)),
  )
}

pub fn fetched(
  opt_ins: OptIns,
  stamp: Int,
  started_ms: Int,
  rows: List(#(Int, Option(OptIn))),
  now_ms: Int,
) -> OptIns {
  let touched =
    dict.filter(opt_ins.touched, fn(_, row) {
      now_ms - row.1 < touch_horizon_ms
    })
  let opt_ins = OptIns(..opt_ins, touched:)
  case now_ms - started_ms < touch_horizon_ms {
    False -> opt_ins
    True ->
      list.fold(rows, opt_ins, fn(acc, row) {
        case dict.get(touched, row.0) {
          Ok(#(since, _)) if since > stamp -> acc
          _ -> set(acc, row.0, row.1)
        }
      })
  }
}
