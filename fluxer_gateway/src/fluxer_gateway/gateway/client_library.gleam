// SPDX-License-Identifier: AGPL-3.0-or-later

import gleam/bool
import gleam/list
import gleam/string

pub type ClientLibrary {
  FluxerPy
  Fluxerjs
  Java
  DpyFork
  DjsFork
  OfficialClient
  Other
}

const all = [FluxerPy, Fluxerjs, Java, DpyFork, DjsFork, OfficialClient, Other]

const java_browsers = ["jda", "jfa", "j4fluxer", "java", "javacord"]

const official_browsers = [
  "fluxer", "chrome", "chromium", "firefox", "safari", "microsoft edge", "opera",
  "electron", "brave", "vivaldi", "samsung internet for android",
]

pub fn labels() -> List(String) {
  list.map(all, label)
}

pub fn label(library: ClientLibrary) -> String {
  case library {
    FluxerPy -> "fluxer_py"
    Fluxerjs -> "fluxerjs"
    Java -> "java"
    DpyFork -> "dpy_fork"
    DjsFork -> "djs_fork"
    OfficialClient -> "official_client"
    Other -> "other"
  }
}

pub fn from_browser(browser: String) -> ClientLibrary {
  let name = browser |> string.trim |> string.lowercase
  use <- bool.guard(name == "fluxer.py", FluxerPy)
  use <- bool.guard(name == "fluxerjs", Fluxerjs)
  use <- bool.guard(list.contains(java_browsers, name), Java)
  use <- bool.guard(string.ends_with(name, ".py"), DpyFork)
  use <- bool.guard(
    string.ends_with(name, ".js") || string.ends_with(name, "js/ws"),
    DjsFork,
  )
  use <- bool.guard(list.contains(official_browsers, name), OfficialClient)
  Other
}
