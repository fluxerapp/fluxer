// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type GuildId}
import fluxer_gateway/guild/push/engagement.{type Engagement}
import fluxer_gateway/guild/push/guild_info.{type GuildInfo}
import fluxer_gateway/guild/push/masks.{type Class}
import fluxer_gateway/guild/push/opt_ins.{type OptIns}
import fluxer_gateway/guild/push/profiles.{type Profiles}
import fluxer_gateway/guild/push/progress.{type Progress}
import fluxer_gateway/push/settings.{type Settings}
import gleam/erlang/atom
import gleam/erlang/process.{type Monitor, type Pid, type Subject}
import gleam/option.{type Option, None}

pub type GuildMessage {
  HeldSessions(sessions: List(String), reply: Subject(Holds))
  PlannerOf(reply: Subject(Option(Pid)))
  ProfileSynced(user: Int)
  ProfilesFetched(key: masks.Key, classes: List(FetchedClass))
  OptInsFetched(
    stamp: Int,
    started_ms: Int,
    rows: List(#(Int, Option(opt_ins.OptIn))),
  )
}

pub type Holds {
  Holds(present: List(String), released: List(String))
}

pub type HoldQuery {
  ReleasedHolds(sessions: List(String), reply: Subject(List(String)))
}

pub fn holds_of(planner: Pid) -> Subject(HoldQuery) {
  process.unsafely_create_subject(
    planner,
    atom.to_dynamic(atom.create("fluxer_gateway_guild_push_holds")),
  )
}

pub type FetchedClass {
  FetchedClass(user: Int, settings: Settings, class: Class)
}

pub type GuildPush {
  GuildPush(
    guild: GuildId,
    inbox: Subject(GuildMessage),
    engagement: Engagement,
    planner: Option(Planner),
    info: GuildInfo,
    profiles: Profiles,
    mask_key: Option(masks.Key),
    opt_ins: OptIns,
    opt_in_loader: Option(#(Pid, Monitor)),
    next_profile_sweep_ms: Int,
  )
}

pub type Planner {
  Planner(
    pid: Pid,
    monitor: Monitor,
    progress: Progress,
    seq: Int,
    sent: List(Sent),
  )
}

pub type Sent {
  Sent(seq: Int, at_ms: Int, resend: Option(fn(Pid) -> Nil), resent: Bool)
}

pub fn inbox_of(guild: Pid) -> Subject(GuildMessage) {
  process.unsafely_create_subject(
    guild,
    atom.to_dynamic(atom.create("fluxer_gateway_guild_push")),
  )
}

pub fn new(guild: GuildId) -> GuildPush {
  let inbox = inbox_of(process.self())
  GuildPush(
    guild:,
    inbox:,
    engagement: engagement.new(),
    planner: None,
    info: guild_info.empty(),
    profiles: profiles.new(guild, fn(user) {
      process.send(inbox, ProfileSynced(user))
    }),
    mask_key: None,
    opt_ins: opt_ins.new(),
    opt_in_loader: None,
    next_profile_sweep_ms: 0,
  )
}
