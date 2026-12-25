// SPDX-License-Identifier: AGPL-3.0-or-later

import bouncer_proto/blob
import fluxer_gateway/core/guild as core_guild
import fluxer_gateway/core/session
import fluxer_gateway/guild/handoff/codec as guild_codec
import fluxer_gateway/guild/handoff/wire_v4
import fluxer_gateway/handoff/codec
import gleam/dynamic.{type Dynamic}
import gleam/erlang/process
import gleam/int
import gleam/list
import gleam/option.{None}
import support/guild_handoff_fixtures as fixtures

@external(erlang, "file", "read_file")
fn read_file(path: String) -> Result(BitArray, Dynamic)

@external(erlang, "filelib", "is_file")
fn is_file(path: String) -> Bool

fn fixture(part: String, version: Int) -> #(blob.Header, BitArray) {
  let assert Ok(bytes) = read_file(fixtures.path(part, version))
  let assert Ok(unwrapped) = blob.unwrap(bytes)
  unwrapped
}

fn versions() -> List(Int) {
  int.range(
    from: guild_codec.current,
    to: guild_codec.oldest_read - 1,
    with: [],
    run: list.prepend,
  )
}

pub fn every_readable_version_has_fixtures_test() {
  list.each(versions(), fn(version) {
    assert is_file(fixtures.path("tail", version))
  })
}

pub fn tail_fixtures_decode_upgrade_and_reencode_test() {
  list.each(versions(), fn(version) {
    let #(header, body) = fixture("tail", version)
    assert header.codec_version == version
    assert header.part == blob.Tail
    let assert Ok(record) = guild_codec.read_tail(version, body)
    assert record == fixtures.expected_tail()
    assert guild_codec.write_tail(record, version) == Ok(body)
    case version > guild_codec.oldest_read {
      True -> {
        let assert Ok(older) = guild_codec.write_tail(record, version - 1)
        assert guild_codec.read_tail(version - 1, older)
          == Ok(fixtures.expected_tail())
      }
      False -> Nil
    }
  })
}

pub fn a_tail_without_guild_state_is_refused_test() {
  list.each([4], fn(version) {
    let assert Ok(body) =
      guild_codec.write_tail(
        wire_v4.GuildTailV4(..fixtures.expected_tail(), loaded: None),
        version,
      )
    let assert Ok(bytes) =
      blob.wrap(
        ns: 0,
        codec_version: version,
        part: blob.Tail,
        flags: 0,
        epoch: 4,
        body:,
      )
    assert codec.decode(guild_codec.tail(), bytes)
      == Error(codec.Malformed("guild tail without state"))
  })
}

pub fn forwarded_inbox_messages_round_trip_test() {
  let assert Ok(session_id) =
    session.session_id_from_string("0123456789abcdef0123456789abcdef")
  let message = guild_codec.Public(core_guild.Leave(session_id, process.self()))
  let assert Ok(bytes) = codec.encode(guild_codec.inbox(), message, 4, 8)
  let assert Ok(#(header, decoded)) = codec.decode(guild_codec.inbox(), bytes)
  assert header.part == blob.Inbox
  assert decoded == message
}

pub fn corrupt_bodies_are_errors_not_crashes_test() {
  assert guild_codec.read_tail(4, codec.term_body(#("other", 1)))
    == Error(codec.Malformed("expected guild_tail_v4"))
  assert guild_codec.read_tail(13, <<>>) == Error(codec.UnreadableVersion(13))
}
