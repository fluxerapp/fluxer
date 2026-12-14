// SPDX-License-Identifier: AGPL-3.0-or-later

import argv
import fluxer_lint/rules.{type Finding}
import glance
import gleam/bit_array
import gleam/dict.{type Dict}
import gleam/int
import gleam/io
import gleam/list
import gleam/result
import gleam/string
import simplifile
import tom

type Config {
  Config(
    include: List(String),
    ignore: List(String),
    disabled: List(String),
    max_depth: Int,
  )
}

type Report {
  Report(path: String, line: Int, rule: String, message: String)
}

@external(erlang, "erlang", "halt")
fn halt(status: Int) -> Nil

pub fn main() -> Nil {
  case argv.load().arguments {
    [root, config_path] -> run(root, config_path)
    _ -> fail("usage: fluxer_lint <repo root> <config.toml>")
  }
}

fn fail(message: String) -> Nil {
  io.println_error(message)
  halt(2)
}

fn run(root: String, config_path: String) -> Nil {
  case load_config(config_path) {
    Error(message) -> fail(config_path <> ": " <> message)
    Ok(config) ->
      case lint(root, config) {
        Ok(reports) -> finish(reports)
        Error(message) -> fail(message)
      }
  }
}

fn finish(reports: List(Report)) -> Nil {
  list.each(reports, fn(report) {
    io.println(
      report.path
      <> ":"
      <> int.to_string(report.line)
      <> " "
      <> report.rule
      <> " "
      <> report.message,
    )
  })
  case reports {
    [] -> Nil
    _ -> halt(1)
  }
}

fn load_config(path: String) -> Result(Config, String) {
  use text <- result.try(
    simplifile.read(path) |> result.replace_error("cannot read the file"),
  )
  use toml <- result.try(
    tom.parse(text) |> result.replace_error("is not valid TOML"),
  )
  use include <- result.try(strings(toml, "include"))
  use ignore <- result.try(strings(toml, "ignore"))
  use disabled <- result.try(strings(toml, "disabled"))
  use max_depth <- result.try(
    tom.get_int(toml, ["max_depth"])
    |> result.replace_error("max_depth must be an integer"),
  )
  Ok(Config(include:, ignore:, disabled:, max_depth:))
}

fn strings(
  toml: Dict(String, tom.Toml),
  key: String,
) -> Result(List(String), String) {
  let error = key <> " must be an array of strings"
  use items <- result.try(
    tom.get_array(toml, [key]) |> result.replace_error(error),
  )
  list.try_map(items, tom.as_string) |> result.replace_error(error)
}

fn lint(root: String, config: Config) -> Result(List(Report), String) {
  use files <- result.map(list.try_map(config.include, gleam_files(root, _)))
  list.flatten(files)
  |> list.filter(fn(path) { !list.any(config.ignore, is_under(path, _)) })
  |> list.sort(string.compare)
  |> list.flat_map(lint_file(root, _, config))
  |> list.filter(fn(report) { !list.contains(config.disabled, report.rule) })
}

fn is_under(path: String, ignored: String) -> Bool {
  let directory = case string.ends_with(ignored, "/") {
    True -> ignored
    False -> ignored <> "/"
  }
  path == ignored || string.starts_with(path, directory)
}

fn gleam_files(
  root: String,
  directory: String,
) -> Result(List(String), String) {
  let prefix = root <> "/"
  let length = string.length(prefix)
  use files <- result.map(
    simplifile.get_files(prefix <> directory)
    |> result.replace_error(
      "include directory " <> directory <> " cannot be read",
    ),
  )
  files
  |> list.filter(string.ends_with(_, ".gleam"))
  |> list.map(string.drop_start(_, length))
}

fn lint_file(root: String, path: String, config: Config) -> List(Report) {
  let parsed =
    simplifile.read(root <> "/" <> path)
    |> result.replace_error(Nil)
    |> result.try(fn(source) {
      glance.module(source)
      |> result.map(fn(module) { #(source, module) })
      |> result.replace_error(Nil)
    })
  case parsed {
    Error(Nil) -> [Report(path, 1, "parse", "cannot read or parse the file")]
    Ok(#(source, module)) ->
      rules.check(module, config.max_depth)
      |> list.map(to_report(path, line_starts(source), _))
      |> list.sort(fn(a, b) { int.compare(a.line, b.line) })
  }
}

fn line_starts(source: String) -> List(Int) {
  string.split(source, "\n")
  |> list.map_fold(0, fn(start, line) {
    #(start + bit_array.byte_size(bit_array.from_string(line)) + 1, start)
  })
  |> fn(pair) { pair.1 }
}

fn to_report(path: String, starts: List(Int), finding: Finding) -> Report {
  let line = list.count(starts, fn(start) { start <= finding.offset })
  Report(path, line, finding.rule, finding.message)
}
