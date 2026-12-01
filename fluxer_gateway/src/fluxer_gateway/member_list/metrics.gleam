// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/member_list/native.{type FrameKind}
import fluxer_gateway/telemetry/metrics

pub const frames = "fluxer_gateway_guild_member_list_frames_total"

pub const frame_bytes = "fluxer_gateway_guild_member_list_frame_bytes_total"

pub const kinds = [
  "legacy", "ops", "scroll", "full_subscribe", "full_view", "full_barrier",
  "full_size", "full_check", "full_items", "full_evicted", "holes",
]

pub fn kind_name(kind: FrameKind) -> String {
  case kind {
    native.Legacy -> "legacy"
    native.Ops -> "ops"
    native.Scroll -> "scroll"
    native.FullSubscribe -> "full_subscribe"
    native.FullView -> "full_view"
    native.FullBarrier -> "full_barrier"
    native.FullSize -> "full_size"
    native.FullCheck -> "full_check"
    native.FullItems -> "full_items"
    native.FullEvicted -> "full_evicted"
    native.Holes -> "holes"
  }
}

pub fn sent(kind: FrameKind, sessions: Int, bytes: Int) -> Nil {
  case sessions > 0 {
    True -> {
      let labels = [#("kind", kind_name(kind))]
      metrics.counter(frames, labels, sessions)
      metrics.counter(frame_bytes, labels, sessions * bytes)
    }
    False -> Nil
  }
}
