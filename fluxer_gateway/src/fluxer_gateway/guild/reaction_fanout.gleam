// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/dispatch_facts.{
  type DispatchFacts, type ReactionFacts, DispatchFacts,
}
import fluxer_gateway/core/guild as core_guild
import fluxer_gateway/core/id.{type GuildId}
import fluxer_gateway/core/member
import fluxer_gateway/core/raw_json
import fluxer_gateway/core/session.{type SessionInbox}
import fluxer_gateway/guild/dispatch.{type HeldReaction}
import fluxer_gateway/guild/dispatch/send
import fluxer_gateway/guild/sessions as table
import fluxer_gateway/guild/sessions/entry.{type Entry}
import fluxer_gateway/guild/state.{type GuildState} as guild_state
import fluxer_gateway/session/reactions
import fluxer_gateway/telemetry/metrics
import fluxer_gateway/util/decode as id_decode
import gleam/dict.{type Dict}
import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/erlang/atom.{type Atom}
import gleam/erlang/process.{type Subject}
import gleam/int
import gleam/list
import gleam/option.{type Option, None, Some}
import gleam/result
import gleam/set

const default_interval_ms = 650

const default_members = 0

const max_batch = 512

const broadcast_fan_out = 64

pub opaque type Fanout {
  Fanout(
    pending: Dict(#(Int, Int), List(Item)),
    order: List(#(Int, Int)),
    seq: Int,
    marks: Dict(String, Int),
    scheduled: Bool,
  )
}

type Item {
  Item(seq: Int, held: HeldReaction)
}

pub opaque type Watch {
  Watch(seen: List(#(String, Option(Entry))))
}

@external(erlang, "application", "get_env")
fn get_int_env(app: Atom, key: Atom, default: Int) -> Int

fn setting(key: String, default: Int) -> Int {
  get_int_env(atom.create("fluxer_gateway"), atom.create(key), default)
}

pub fn new() -> Fanout {
  Fanout(
    pending: dict.new(),
    order: [],
    seq: 0,
    marks: dict.new(),
    scheduled: False,
  )
}

pub fn interval_ms() -> Int {
  setting("guild_reaction_coalesce_ms", default_interval_ms)
  |> int.clamp(250, 1000)
}

fn pack_bytes() -> Int {
  setting("guild_reaction_pack_bytes", 0)
}

pub fn applies(state: GuildState) -> Bool {
  let threshold = setting("guild_reaction_large_members", default_members)
  threshold > 0
  && core_guild.member_count(guild_state.facts(state)) >= threshold
}

pub fn is_empty(fanout: Fanout) -> Bool {
  dict.is_empty(fanout.pending)
}

pub fn hold(fanout: Fanout, held: HeldReaction) -> Fanout {
  let seq = fanout.seq + 1
  let key = #(held.channel, held.message)
  let #(items, order) = case dict.get(fanout.pending, key) {
    Ok(items) -> #(items, fanout.order)
    Error(Nil) -> #([], [key, ..fanout.order])
  }
  Fanout(
    ..fanout,
    pending: dict.insert(fanout.pending, key, [Item(seq:, held:), ..items]),
    order:,
    seq:,
  )
}

pub fn wants_tick(fanout: Fanout) -> #(Fanout, Bool) {
  case fanout.scheduled || is_empty(fanout) {
    True -> #(fanout, False)
    False -> #(Fanout(..fanout, scheduled: True), True)
  }
}

pub fn keeps_order(state: GuildState, event: String, payload: Dynamic) -> Bool {
  case event {
    "MESSAGE_CREATE"
    | "TYPING_START"
    | "PRESENCE_UPDATE"
    | "CHANNEL_PINS_UPDATE"
    | "WEBHOOKS_UPDATE"
    | "INVITE_CREATE"
    | "INVITE_DELETE"
    | "GUILD_AUDIT_LOG_ENTRY_CREATE" -> True
    "GUILD_MEMBER_UPDATE" -> same_roles(state, payload)
    _ -> False
  }
}

fn same_roles(state: GuildState, payload: Dynamic) -> Bool {
  let user = decode.run(payload, decode.at(["user", "id"], id_decode.user_id()))
  let roles =
    decode.run(payload, decode.at(["roles"], id_decode.snowflake_list()))
  case user, roles {
    Ok(user), Ok(roles) ->
      case guild_state.member(state, user) {
        Some(found) ->
          set.from_list(list.map(member.roles(found), id.role_id_to_int))
          == set.from_list(roles)
        None -> False
      }
    _, _ -> False
  }
}

pub fn flush(fanout: Fanout, state: GuildState) -> #(Fanout, GuildState) {
  case is_empty(fanout) {
    True -> #(new(), state)
    False -> {
      let state =
        list.fold(list.reverse(fanout.order), state, fn(state, key) {
          case dict.get(fanout.pending, key) {
            Ok(items) -> release(state, fanout.marks, list.reverse(items))
            Error(Nil) -> state
          }
        })
      #(new(), state)
    }
  }
}

fn release(
  state: GuildState,
  marks: Dict(String, Int),
  items: List(Item),
) -> GuildState {
  case items {
    [] -> state
    [first, ..] -> {
      let #(state, viewers) = dispatch.reaction_viewers(state, first.held)
      let actors =
        list.filter_map(items, fn(item) {
          option.to_result(item.held.exclude, Nil)
        })
        |> set.from_list
      let #(special, batching, plain) =
        list.fold(viewers, #([], [], []), fn(acc, found) {
          let #(special, batching, plain) = acc
          let key = entry.key(found)
          case
            set.contains(actors, key) || dict.has_key(marks, key),
            batches(found)
          {
            True, _ -> #([found, ..special], batching, plain)
            False, True -> #(special, [inbox(found), ..batching], plain)
            False, False -> #(special, batching, [inbox(found), ..plain])
          }
        })
      let state = case list.length(viewers) >= broadcast_fan_out {
        True -> send.with_broadcaster(state)
        False -> state
      }
      let guild = guild_state.guild_id(state)
      let pack = pack_bytes()
      send_all(state, batching, batched(guild, items, pack))
      send_all(state, plain, originals(guild, items))
      list.each(special, fn(found) {
        send_all(
          state,
          [inbox(found)],
          frames_for(
            guild,
            found,
            visible(items, marks, entry.key(found)),
            pack,
          ),
        )
      })
      let count = list.length(items)
      metrics.counter("gateway_guild_reaction_coalesced_total", [], count)
      metrics.observe_ms("gateway_guild_reaction_window_entries", [], count)
      state
    }
  }
}

pub fn watch(fanout: Fanout, state: GuildState, keys: List(String)) -> Watch {
  case is_empty(fanout) {
    True -> Watch([])
    False -> Watch(list.map(keys, fn(key) { #(key, active(state, key)) }))
  }
}

pub fn settle(
  fanout: Fanout,
  watched: Watch,
  before: GuildState,
  after: GuildState,
) -> Fanout {
  list.fold(watched.seen, fanout, fn(fanout, pair) {
    let #(key, was) = pair
    case was, active(after, key) {
      None, Some(_) -> mark(fanout, key)
      Some(found), None -> {
        case table.get_key(guild_state.sessions(after), key) {
          Some(now) -> release_one(fanout, before, after, found, now)
          None -> Nil
        }
        mark(fanout, key)
      }
      _, _ -> fanout
    }
  })
}

fn release_one(
  fanout: Fanout,
  before: GuildState,
  after: GuildState,
  found: Entry,
  now: Entry,
) -> Nil {
  let guild = guild_state.guild_id(after)
  let pack = pack_bytes()
  let key = entry.key(found)
  list.each(list.reverse(fanout.order), fn(message) {
    case dict.get(fanout.pending, message) {
      Ok([newest, ..] as items) ->
        case dispatch.reaction_viewer(before, newest.held, found) {
          True ->
            send_all(
              after,
              [inbox(now)],
              frames_for(
                guild,
                now,
                visible(list.reverse(items), fanout.marks, key),
                pack,
              ),
            )
          False -> Nil
        }
      _ -> Nil
    }
  })
}

fn mark(fanout: Fanout, key: String) -> Fanout {
  Fanout(..fanout, marks: dict.insert(fanout.marks, key, fanout.seq))
}

fn active(state: GuildState, key: String) -> Option(Entry) {
  case table.get_key(guild_state.sessions(state), key) {
    Some(found) ->
      case entry.is_passive(found) || entry.is_bot(found) {
        True -> None
        False -> Some(found)
      }
    None -> None
  }
}

fn visible(
  items: List(Item),
  marks: Dict(String, Int),
  key: String,
) -> List(Item) {
  let since = case dict.get(marks, key) {
    Ok(seq) -> seq
    Error(Nil) -> -1
  }
  list.filter(items, fn(item) {
    item.seq > since && item.held.exclude != Some(key)
  })
}

fn frames_for(
  guild: GuildId,
  found: Entry,
  items: List(Item),
  pack: Int,
) -> List(SessionInbox) {
  case batches(found) {
    True -> batched(guild, items, pack)
    False -> originals(guild, items)
  }
}

fn batches(found: Entry) -> Bool {
  entry.flags(found).debounce_message_reactions
}

fn inbox(found: Entry) -> Subject(SessionInbox) {
  entry.ref(found).inbox
}

fn send_all(
  state: GuildState,
  to: List(Subject(SessionInbox)),
  frames: List(SessionInbox),
) -> Nil {
  case to {
    [] -> Nil
    _ -> list.each(frames, send.dispatch(state, to, _))
  }
}

fn originals(guild: GuildId, items: List(Item)) -> List(SessionInbox) {
  list.map(net_votes(items), original(guild, _))
}

fn net_votes(items: List(Item)) -> List(Item) {
  let #(_, dropped) =
    list.fold(items, #(dict.new(), set.new()), fn(acc, item) {
      let #(open, dropped) = acc
      case item.held.answer {
        None -> acc
        Some(answer) -> {
          let key = #(item.held.reaction.user, answer)
          case dict.get(open, key) {
            Ok(#(seq, name)) if name != item.held.name -> #(
              dict.delete(open, key),
              set.insert(set.insert(dropped, seq), item.seq),
            )
            _ -> #(dict.insert(open, key, #(item.seq, item.held.name)), dropped)
          }
        }
      }
    })
  case set.is_empty(dropped) {
    True -> items
    False -> list.filter(items, fn(item) { !set.contains(dropped, item.seq) })
  }
}

fn original(guild: GuildId, item: Item) -> SessionInbox {
  session.GuildDispatch(
    guild:,
    event: item.held.name,
    payload: item.held.payload,
    facts: item.held.facts,
  )
}

fn batched(guild: GuildId, items: List(Item), pack: Int) -> List(SessionInbox) {
  let #(votes, reactions) =
    list.partition(net_votes(items), fn(item) {
      option.is_some(item.held.answer)
    })
  let #(removes, adds) =
    list.fold(reactions, #([], []), fn(acc, item) {
      let #(removes, adds) = acc
      case item.held.name {
        "MESSAGE_REACTION_ADD" -> #(removes, [item, ..adds])
        _ ->
          case cancel(list.reverse(adds), item.held.reaction, []) {
            Ok(kept) -> #(removes, list.reverse(kept))
            Error(Nil) -> #([item, ..removes], adds)
          }
      }
    })
  list.flatten([
    list.map(list.reverse(removes), original(guild, _)),
    vote_frames(guild, votes, "MESSAGE_POLL_VOTE_REMOVE", pack),
    vote_frames(guild, votes, "MESSAGE_POLL_VOTE_ADD", pack),
    list.reverse(adds)
      |> list.sized_chunk(max_batch)
      |> list.map(add_frame(guild, _, pack)),
  ])
}

fn vote_frames(
  guild: GuildId,
  votes: List(Item),
  name: String,
  pack: Int,
) -> List(SessionInbox) {
  list.filter(votes, fn(item) { item.held.name == name })
  |> list.sized_chunk(max_batch)
  |> list.map(fn(chunk) {
    case chunk {
      [single] -> original(guild, single)
      _ ->
        session.GuildDispatch(
          guild:,
          event: name <> "_MANY",
          payload: raw_json.pack(
            reactions.vote_batch(
              list.filter_map(chunk, fn(item) {
                option.to_result(item.held.answer, Nil)
                |> result.map(fn(answer) { #(item.held.reaction, answer) })
              }),
            ),
            pack,
          ),
          facts: plain(guild),
        )
    }
  })
}

fn cancel(
  oldest_first: List(Item),
  removal: ReactionFacts,
  seen: List(Item),
) -> Result(List(Item), Nil) {
  case oldest_first {
    [] -> Error(Nil)
    [item, ..rest] ->
      case matches(item.held.reaction, removal) {
        True -> Ok(list.append(list.reverse(seen), rest))
        False -> cancel(rest, removal, [item, ..seen])
      }
  }
}

fn matches(added: ReactionFacts, removal: ReactionFacts) -> Bool {
  added.message == removal.message
  && added.user == removal.user
  && added.emoji_id == removal.emoji_id
  && added.emoji_name == removal.emoji_name
}

fn add_frame(guild: GuildId, chunk: List(Item), pack: Int) -> SessionInbox {
  let #(event, payload) = case chunk {
    [single] -> #("MESSAGE_REACTION_ADD", single.held.payload)
    _ -> #(
      "MESSAGE_REACTION_ADD_MANY",
      reactions.batch(list.map(chunk, fn(item) { item.held.reaction }), True),
    )
  }
  session.GuildDispatch(
    guild:,
    event:,
    payload: raw_json.pack(payload, pack),
    facts: plain(guild),
  )
}

fn plain(guild: GuildId) -> DispatchFacts {
  DispatchFacts(
    guild_id: Some(id.guild_id_to_int(guild)),
    id: None,
    thread: dispatch_facts.Unmarked,
    detail: dispatch_facts.Plain,
  )
}
