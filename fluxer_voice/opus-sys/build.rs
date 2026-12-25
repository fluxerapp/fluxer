// SPDX-License-Identifier: AGPL-3.0-or-later

use std::env;
use std::path::{Path, PathBuf};

const OPUS_DIRS: &[&str] = &["src", "celt", "silk", "silk/float"];

fn sources(root: &Path) -> Vec<PathBuf> {
    let mut files = Vec::new();
    for dir in OPUS_DIRS {
        let dir = root.join(dir);
        let entries = std::fs::read_dir(&dir).unwrap_or_else(|error| {
            panic!("cannot read {}: {error}", dir.display());
        });
        for entry in entries {
            let path = entry.expect("libopus source entry").path();
            if path.extension().is_some_and(|ext| ext == "c") {
                files.push(path);
            }
        }
    }
    files.sort();
    files
}

fn main() {
    let manifest = PathBuf::from(env::var("CARGO_MANIFEST_DIR").expect("manifest dir"));
    let root = manifest.join("../third-party/opus");
    println!("cargo:rerun-if-changed={}", root.display());
    println!("cargo:rerun-if-changed={}", manifest.join("shim").display());
    if env::var("CARGO_CFG_TARGET_ARCH").as_deref() != Ok("wasm32") {
        return;
    }
    let version = std::fs::read_to_string(root.join("package_version")).expect("package_version");
    let version = version
        .trim()
        .strip_prefix("PACKAGE_VERSION=")
        .expect("PACKAGE_VERSION line");
    let mut build = cc::Build::new();
    build
        .files(sources(&root))
        .include(root.join("include"))
        .include(root.join("celt"))
        .include(root.join("silk"))
        .include(root.join("silk/float"))
        .include(root.join("src"))
        .flag("-ffreestanding")
        .flag("-nostdlibinc")
        .flag(format!("-isystem{}", manifest.join("shim").display()))
        .define("OPUS_BUILD", None)
        .define("VAR_ARRAYS", None)
        .define("HAVE_LRINTF", None)
        .define("HAVE_LRINT", None)
        .define("NDEBUG", None)
        .define("PACKAGE_VERSION", version)
        .opt_level_str("s")
        .warnings(false);
    let compiler = build.get_compiler();
    let resource = std::process::Command::new(compiler.path())
        .arg("-print-resource-dir")
        .output()
        .expect("the wasm C compiler runs");
    let resource = String::from_utf8(resource.stdout).expect("resource dir is UTF-8");
    build.flag(format!("-isystem{}/include", resource.trim()));
    build.compile("fluxer_voice_opus");
}
