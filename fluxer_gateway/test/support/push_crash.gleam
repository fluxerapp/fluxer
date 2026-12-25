// SPDX-License-Identifier: AGPL-3.0-or-later

import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/erlang/atom
import gleam/erlang/process.{type Pid}
import gleam/list
import gleam/result
import gleam/string

type Encoding {
  Latin1
}

@external(erlang, "unicode", "characters_to_binary")
fn latin1_text(bytes: BitArray, from: Encoding) -> String

type InfoItem {
  Backtrace
  MessageQueueLen
}

@external(erlang, "erlang", "processes")
fn processes() -> List(Pid)

@external(erlang, "erlang", "process_info")
fn process_info(pid: Pid, item: InfoItem) -> Dynamic

@external(erlang, "sys", "suspend")
fn sys_suspend(pid: Pid) -> Dynamic

type AtomicsRef

type AtomicsOption {
  Signed(Bool)
}

@external(erlang, "atomics", "new")
fn atomics_new(arity: Int, options: List(AtomicsOption)) -> AtomicsRef

@external(erlang, "atomics", "add_get")
fn atomics_add_get(ref: AtomicsRef, index: Int, value: Int) -> Int

pub fn once() -> fn() -> Bool {
  let ref = atomics_new(1, [Signed(True)])
  fn() { atomics_add_get(ref, 1, 1) == 1 }
}

pub fn suspend(pid: Pid) -> Nil {
  let _ = sys_suspend(pid)
  Nil
}

pub fn running(module: String, function: String) -> List(Pid) {
  let frames = [
    "(" <> module <> ":" <> function <> "/",
    "('" <> module <> "':" <> function <> "/",
  ]
  let me = process.self()
  processes()
  |> list.filter(fn(pid) {
    pid != me
    && list.any(code_frames(pid), fn(line) {
      list.any(frames, string.contains(line, _))
    })
  })
}

@external(erlang, "erlang", "suspend_process")
fn suspend_process(pid: Pid) -> Bool

pub fn freeze_running(module: String, function: String) -> Int {
  let found = running(module, function)
  list.each(found, fn(pid) {
    let _ = suspend_process(pid)
    Nil
  })
  list.length(found)
}

pub fn kill_running(module: String, function: String) -> Int {
  let found = running(module, function)
  list.each(found, process.kill)
  list.length(found)
}

fn code_frames(pid: Pid) -> List(String) {
  let info = process_info(pid, Backtrace)
  case decode.run(info, decode.at([1], decode.bit_array)) {
    Error(_) -> {
      let assert Ok("undefined") =
        decode.run(info, atom.decoder()) |> result.map(atom.to_string)
        as "process backtrace did not parse"
      []
    }
    Ok(bytes) -> {
      let lines =
        string.split(latin1_text(bytes, Latin1), "\n")
        |> list.filter(fn(line) {
          string.starts_with(line, "Program counter: ")
          || string.contains(line, " Return addr ")
        })
      let assert [_, ..] = lines as "process backtrace has no code frames"
      lines
    }
  }
}

pub fn mailbox_size(pid: Pid) -> Int {
  case
    decode.run(process_info(pid, MessageQueueLen), decode.at([1], decode.int))
  {
    Ok(size) -> size
    Error(_) -> 0
  }
}
