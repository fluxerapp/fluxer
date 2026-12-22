// SPDX-License-Identifier: AGPL-3.0-or-later

import gleam/dynamic.{type Dynamic}
import gleam/dynamic/decode
import gleam/erlang/atom.{type Atom}
import gleam/erlang/charlist.{type Charlist}
import gleam/list
import gleam/result
import gleam/set.{type Set}
import gleam/string

type AppKey {
  Modules
  Applications
}

@external(erlang, "application", "load")
fn load_app(app: Atom) -> Dynamic

@external(erlang, "application", "get_key")
fn app_key(app: Atom, key: AppKey) -> Dynamic

@external(erlang, "code", "lib_dir")
fn lib_dir(app: Atom) -> Dynamic

@external(erlang, "code", "root_dir")
fn root_dir() -> Charlist

@external(erlang, "code", "ensure_modules_loaded")
fn ensure_modules_loaded(modules: List(Atom)) -> Dynamic

@external(erlang, "erlang", "is_list")
fn is_list(value: Dynamic) -> Bool

@external(erlang, "gleam_stdlib", "identity")
fn to_charlist(value: Dynamic) -> Charlist

pub fn modules(app: Atom) -> Nil {
  let root = charlist.to_string(root_dir())
  let #(_, found) = collect([app], set.new(), [], root)
  ensure_modules_loaded(found)
  Nil
}

fn collect(
  pending: List(Atom),
  seen: Set(Atom),
  found: List(Atom),
  root: String,
) -> #(Set(Atom), List(Atom)) {
  case pending {
    [] -> #(seen, found)
    [app, ..rest] ->
      case set.contains(seen, app) || is_system(app, root) {
        True -> collect(rest, set.insert(seen, app), found, root)
        False -> {
          load_app(app)
          collect(
            list.append(atoms(app, Applications), rest),
            set.insert(seen, app),
            list.append(atoms(app, Modules), found),
            root,
          )
        }
      }
  }
}

fn is_system(app: Atom, root: String) -> Bool {
  let dir = lib_dir(app)
  case is_list(dir) {
    True -> string.starts_with(charlist.to_string(to_charlist(dir)), root)
    False -> True
  }
}

fn atoms(app: Atom, key: AppKey) -> List(Atom) {
  app_key(app, key)
  |> decode.run(decode.at([1], decode.list(atom.decoder())))
  |> result.unwrap([])
}
