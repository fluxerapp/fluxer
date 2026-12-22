// SPDX-License-Identifier: AGPL-3.0-or-later

import fluxer_gateway/core/id.{type ChannelId, type UserId}
import fluxer_gateway/core/json_tree.{type JsonTree}
import fluxer_gateway/core/member
import fluxer_gateway/core/raw_json
import fluxer_gateway/core/stage_event
import fluxer_gateway/core/user as core_user
import fluxer_gateway/core/voice_key
import fluxer_gateway/voice/stage/env.{type Env, type Run, Send} as stage_env
import fluxer_gateway/voice/stage/model.{
  type Audience, type Listener, Audience, ListFlush, StageState, Window,
}
import fluxer_gateway/voice/stage/ranking
import fluxer_gateway/voice/stage/wire
import gleam/dict
import gleam/int
import gleam/json.{type Json}
import gleam/list
import gleam/option.{None, Some}
import gleam/result

const max_windows = 3

const max_span = 100

pub type Wanted {
  Wanted(channel: ChannelId, ranges: List(#(Int, Int)))
}

pub fn parse(data: JsonTree, guild: Int) -> Result(Wanted, Nil) {
  let field =
    json_tree.field(data, "stage_audience")
    |> result.lazy_or(fn() {
      json_tree.field(data, "subscriptions")
      |> result.try(json_tree.fields)
      |> result.try(fn(entries) {
        list.find(entries, fn(pair) { id.parse(pair.0) == Ok(guild) })
      })
      |> result.try(fn(pair) { json_tree.field(pair.1, "stage_audience") })
    })
  use entries <- result.try(field |> result.try(json_tree.fields))
  use #(key, value) <- result.try(list.first(entries))
  use raw <- result.try(id.parse(key))
  use channel <- result.try(id.channel_id(raw) |> result.replace_error(Nil))
  let ranges =
    json_tree.items(value)
    |> result.unwrap([])
    |> list.filter_map(range)
    |> list.take(max_windows)
  Ok(Wanted(channel:, ranges:))
}

fn range(tree: JsonTree) -> Result(#(Int, Int), Nil) {
  case json_tree.items(tree) {
    Ok([start, end]) -> {
      use start <- result.try(json_tree.int(start))
      use end <- result.try(json_tree.int(end))
      case start >= 0 && end >= start {
        True -> Ok(#(start, int.min(end, start + max_span - 1)))
        False -> Error(Nil)
      }
    }
    _ -> Error(Nil)
  }
}

pub fn subscribe(
  run: Run,
  env: Env,
  session: String,
  user: UserId,
  wanted: Wanted,
) -> Run {
  let channel = wanted.channel
  let run = unsubscribe_elsewhere(run, session, channel)
  let allowed =
    stage_env.is_stage_channel(env, channel)
    && allowed(run, env, session, user, channel)
  let aud = stage_env.audience(run, env, channel)
  case allowed, wanted.ranges {
    False, _ | True, [] ->
      stage_env.put_audience(
        run,
        channel,
        Audience(..aud, subscribers: dict.delete(aud.subscribers, session)),
      )
    True, ranges -> {
      let previous = dict.get(aud.subscribers, session) |> result.unwrap([])
      let windows =
        list.map(ranges, fn(pair) {
          case
            list.find(previous, fn(window) {
              window.start == pair.0 && window.end == pair.1
            })
          {
            Ok(kept) -> kept
            Error(Nil) -> Window(user:, start: pair.0, end: pair.1, sent: None)
          }
        })
      let #(run, windows) = send_first(run, env, channel, aud, session, windows)
      let aud = stage_env.audience(run, env, channel)
      stage_env.put_audience(
        run,
        channel,
        Audience(
          ..aud,
          subscribers: dict.insert(aud.subscribers, session, windows),
        ),
      )
    }
  }
}

fn send_first(
  run: Run,
  env: Env,
  channel: ChannelId,
  aud: Audience,
  session: String,
  windows: List(model.Window),
) -> #(Run, List(model.Window)) {
  let fresh =
    list.filter(windows, fn(window) { window.sent == None })
    |> list.map(fn(window) { #(window.start, window.end) })
  case fresh {
    [] -> #(run, windows)
    _ -> {
      let pages = ranking.pages(aud.ranking, fresh)
      let items = fn(key) {
        dict.get(pages, key)
        |> result.unwrap([])
        |> list.filter_map(fn(connection) {
          dict.get(aud.listeners, connection)
        })
      }
      let sent =
        list.map(windows, fn(window) {
          case window.sent {
            Some(_) -> window
            None -> {
              let found = items(#(window.start, window.end))
              Window(
                ..window,
                sent: Some(
                  list.map(found, fn(item) { #(item.connection, item.version) }),
                ),
              )
            }
          }
        })
      let ops =
        list.map(fresh, fn(key) {
          raw_json.from_json(sync_op(env, key, items(key)))
        })
      let payload =
        raw_json.object([
          #("guild_id", raw_json.from_json(id.guild_json(env.guild))),
          #("channel_id", raw_json.from_json(id.channel_json(channel))),
          #("count", raw_json.from_json(json.int(ranking.size(aud.ranking)))),
          #("ops", raw_json.array(ops)),
        ])
      #(
        stage_env.emit(
          run,
          Send([session], stage_event.audience_list_update, payload),
        ),
        sent,
      )
    }
  }
}

fn allowed(
  run: Run,
  env: Env,
  session: String,
  user: UserId,
  channel: ChannelId,
) -> Bool {
  env.capable(session)
  && { present(run, env, user, channel) || moderator(env, user, channel) }
}

fn present(run: Run, env: Env, user: UserId, channel: ChannelId) -> Bool {
  dict.has_key(stage_env.audience(run, env, channel).by_user, user)
  || list.contains(env.speaker_users(channel), user)
}

fn moderator(env: Env, user: UserId, channel: ChannelId) -> Bool {
  stage_env.is_moderator(env, user, channel)
  && stage_env.can_join(env, user, channel)
}

fn unsubscribe_elsewhere(run: Run, session: String, keep: ChannelId) -> Run {
  stage_env.map(run, fn(state) {
    StageState(
      ..state,
      audiences: dict.map_values(state.audiences, fn(channel, aud) {
        case channel == keep {
          True -> aud
          False ->
            Audience(..aud, subscribers: dict.delete(aud.subscribers, session))
        }
      }),
    )
  })
}

pub fn flush(run: Run, env: Env) -> Run {
  let run =
    stage_env.disarm(run, ListFlush)
    |> stage_env.flushed(env, ListFlush)
  dict.fold(run.state.audiences, run, fn(acc, channel, aud) {
    case aud.list_dirty && !dict.is_empty(aud.subscribers) {
      True -> flush_one(acc, env, channel, aud)
      False -> acc
    }
  })
}

fn flush_one(run: Run, env: Env, channel: ChannelId, aud: Audience) -> Run {
  let count = ranking.size(aud.ranking)
  let count_changed = count != aud.list_count
  let #(subscribers, run) =
    dict.fold(aud.subscribers, #([], run), fn(acc, session, windows) {
      let #(kept, run) = acc
      let keep =
        env.session_alive(session)
        && case windows {
          [first, ..] -> allowed(run, env, session, first.user, channel)
          [] -> False
        }
      case keep {
        False -> acc
        True -> #([#(session, windows), ..kept], run)
      }
    })
  let pages =
    subscribers
    |> list.flat_map(fn(pair) {
      list.map(pair.1, fn(window) { #(window.start, window.end) })
    })
    |> ranking.pages(aud.ranking, _)
    |> dict.map_values(fn(_, connections) {
      let items =
        list.filter_map(connections, fn(connection) {
          dict.get(aud.listeners, connection)
        })
      let signature =
        list.map(items, fn(found) { #(found.connection, found.version) })
      #(items, signature)
    })
  let #(kept, groups, ops) =
    list.fold(subscribers, #(dict.new(), dict.new(), dict.new()), fn(acc, pair) {
      let #(kept, groups, ops) = acc
      let #(session, windows) = pair
      let #(changed, windows) =
        list.map_fold(windows, [], fn(changed, window) {
          let key = #(window.start, window.end)
          let #(_, signature) = dict.get(pages, key) |> result.unwrap(#([], []))
          case window.sent == Some(signature) {
            True -> #(changed, window)
            False -> #(
              [key, ..changed],
              Window(..window, sent: Some(signature)),
            )
          }
        })
      let kept = dict.insert(kept, session, windows)
      case changed, count_changed {
        [], False -> #(kept, groups, ops)
        _, _ -> {
          let changed = list.reverse(changed)
          let ops =
            list.fold(changed, ops, fn(ops, key) {
              case dict.has_key(ops, key) {
                True -> ops
                False -> {
                  let #(items, _) =
                    dict.get(pages, key) |> result.unwrap(#([], []))
                  dict.insert(
                    ops,
                    key,
                    raw_json.from_json(sync_op(env, key, items)),
                  )
                }
              }
            })
          let groups =
            dict.upsert(groups, changed, fn(held) {
              [session, ..option.unwrap(held, [])]
            })
          #(kept, groups, ops)
        }
      }
    })
  let run =
    dict.fold(groups, run, fn(run, changed, sessions) {
      let payload =
        raw_json.object([
          #("guild_id", raw_json.from_json(id.guild_json(env.guild))),
          #("channel_id", raw_json.from_json(id.channel_json(channel))),
          #("count", raw_json.from_json(json.int(count))),
          #(
            "ops",
            raw_json.array(
              list.filter_map(changed, fn(key) { dict.get(ops, key) }),
            ),
          ),
        ])
      stage_env.emit(
        run,
        Send(sessions, stage_event.audience_list_update, payload),
      )
    })
  stage_env.put_audience(
    run,
    channel,
    Audience(
      ..stage_env.audience(run, env, channel),
      subscribers: kept,
      list_dirty: False,
      list_count: count,
    ),
  )
}

fn sync_op(env: Env, window: #(Int, Int), items: List(Listener)) -> Json {
  json.object([
    #("op", json.string("SYNC")),
    #("range", json.array([window.0, window.1], json.int)),
    #("items", json.preprocessed_array(list.map(items, row(env, _)))),
  ])
}

fn row(env: Env, found: Listener) -> Json {
  let current = env.member(found.user)
  let user = case current {
    Some(value) ->
      pick(core_user.wire(member.user(value)), [
        "username", "discriminator", "global_name", "avatar", "avatar_color",
        "bot", "flags",
      ])
    None -> []
  }
  let display = case current {
    Some(value) -> pick(member.wire(value), ["nick", "avatar"])
    None -> []
  }
  let request = case model.request_at(found) {
    Some(at) -> [
      #(
        "request_to_speak_timestamp",
        raw_json.from_json(json.string(wire.timestamp(at))),
      ),
    ]
    None -> []
  }
  let moderator = case found.moderator {
    True -> [#("moderator", raw_json.from_json(json.bool(True)))]
    False -> []
  }
  raw_json.object(
    list.flatten([
      [
        #("user_id", raw_json.from_json(id.user_json(found.user))),
        #(
          "connection_id",
          raw_json.from_json(voice_key.connection_json(found.connection)),
        ),
        #("suppress", raw_json.from_json(json.bool(model.suppressed(found)))),
        #("user", raw_json.object(user)),
      ],
      request,
      moderator,
      display,
    ]),
  )
  |> raw_json.to_json
}

fn pick(
  raw: raw_json.RawJson,
  keys: List(String),
) -> List(#(String, raw_json.RawJson)) {
  list.filter_map(keys, fn(key) {
    case raw_json.field(raw, key) |> result.map(raw_json.to_bits) {
      Ok(<<"null">>) | Ok(<<"0">>) | Ok(<<"false">>) | Error(Nil) -> Error(Nil)
      Ok(bits) -> Ok(#(key, raw_json.wrap(bits)))
    }
  })
}
