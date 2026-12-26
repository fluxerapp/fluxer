// SPDX-License-Identifier: AGPL-3.0-or-later

use std::path::{Path, PathBuf};

const BUILD_SETTINGS: &str = include_str!("../scripts/dave-build.env");
pub const BUILD_SETTINGS_FILE: &str = "scripts/dave-build.env";
pub const OPENSSL_CANDIDATES_ENV: &str = "FLUXER_VOICE_OPENSSL_CANDIDATES";
pub const LINUX_CRYPTO_ARCHIVE: &str = "fluxer_dave_crypto";

pub const MLSPP_STATIC_LIBS: [&str; 6] = [
    "mlspp",
    "mls_vectors",
    "mls_ds",
    "hpke",
    "tls_syntax",
    "bytes",
];

pub const MLSPP_TARGETS_FILE: &str = "share/MLSPP/MLSPPTargets.cmake";
pub const MLSPP_PQ_DEFINES: [&str; 2] = ["WITH_OPENSSL3", "WITH_PQ"];

const MSVC_CRYPTO_SYSTEM_LIBS: [&str; 5] = ["crypt32", "ws2_32", "advapi32", "user32", "gdi32"];

const LIBC_PARTS: [&str; 5] = ["c", "dl", "m", "pthread", "rt"];
const ANDROID_BUILTIN_LIBS: [&str; 2] = ["pthread", "rt"];

pub const ANDROID_JNI_FLAGS: [&str; 2] = ["-include", "jni.h"];

fn build_setting(name: &str) -> &'static str {
    BUILD_SETTINGS
        .lines()
        .map(str::trim)
        .filter(|line| !line.starts_with('#'))
        .filter_map(|line| line.split_once('='))
        .find(|(key, _)| *key == name)
        .map(|(_, value)| value.trim())
        .unwrap_or_else(|| panic!("{BUILD_SETTINGS_FILE} sets no {name}"))
}

pub fn dave_library() -> &'static str {
    build_setting("DAVE_LIBRARY")
}

pub fn dave_archives() -> [String; 2] {
    let library = dave_library();
    [format!("{library}.a"), format!("{library}.lib")]
}

fn dave_link_name(msvc: bool) -> &'static str {
    let library = dave_library();
    if msvc {
        library
    } else {
        library.strip_prefix("lib").unwrap_or(library)
    }
}

pub fn openssl_min_version() -> (u64, u64, u64) {
    let floor = build_setting("OPENSSL_MIN_VERSION");
    let mut parts = floor.split('.').map(|part| {
        part.parse::<u64>()
            .unwrap_or_else(|_| panic!("OPENSSL_MIN_VERSION {floor} is not major.minor.patch"))
    });
    let version = (
        parts.next().unwrap_or(0),
        parts.next().unwrap_or(0),
        parts.next().unwrap_or(0),
    );
    assert!(
        parts.next().is_none(),
        "OPENSSL_MIN_VERSION {floor} is not major.minor.patch"
    );
    version
}

pub fn openssl_root_override(value: Option<&str>) -> Option<PathBuf> {
    value.filter(|dir| !dir.is_empty()).map(PathBuf::from)
}

pub fn openssl_candidates(override_list: Option<&str>) -> Vec<PathBuf> {
    let list = override_list
        .filter(|list| !list.is_empty())
        .unwrap_or_else(|| build_setting("OPENSSL_CANDIDATES"));
    list.split(':')
        .filter(|path| !path.is_empty())
        .map(PathBuf::from)
        .collect()
}

pub const CMAKE_PROFILE: &str = "Release";
const MSVC_RELEASE_FLAGS: &str = "/O2 /Ob2 /DNDEBUG";

#[derive(Debug, PartialEq, Eq)]
pub struct CmakeSettings {
    pub defines: Vec<(&'static str, &'static str)>,
    pub cxx_flags: &'static [&'static str],
}

pub fn cmake_settings(os: &str, env: &str, target_features: &str) -> CmakeSettings {
    if os == "android" {
        return CmakeSettings {
            defines: vec![
                ("CMAKE_FIND_ROOT_PATH_MODE_PACKAGE", "BOTH"),
                ("CMAKE_FIND_ROOT_PATH_MODE_LIBRARY", "BOTH"),
                ("CMAKE_FIND_ROOT_PATH_MODE_INCLUDE", "BOTH"),
            ],
            cxx_flags: &ANDROID_JNI_FLAGS,
        };
    }
    if os != "windows" || env != "msvc" {
        return CmakeSettings {
            defines: Vec::new(),
            cxx_flags: &[],
        };
    }
    let crt_static = target_features
        .split(',')
        .any(|feature| feature == "crt-static");
    let runtime = if crt_static {
        "MultiThreaded"
    } else {
        "MultiThreadedDLL"
    };
    CmakeSettings {
        defines: vec![
            ("CMAKE_POLICY_DEFAULT_CMP0091", "NEW"),
            ("CMAKE_MSVC_RUNTIME_LIBRARY", runtime),
            ("CMAKE_C_FLAGS_RELEASE", MSVC_RELEASE_FLAGS),
            ("CMAKE_CXX_FLAGS_RELEASE", MSVC_RELEASE_FLAGS),
        ],
        cxx_flags: &["/EHsc"],
    }
}

pub fn dave_build_dirs(out: &Path) -> [PathBuf; 2] {
    let build = out.join("build");
    let config = build.join(CMAKE_PROFILE);
    [build, config]
}

pub struct LinkTarget<'a> {
    pub os: &'a str,
    pub env: &'a str,
    pub static_link: bool,
    pub openssl_lib_dir: Option<&'a Path>,
    pub crypto_private: &'a [PrivateLib<'a>],
}

#[derive(Debug, PartialEq, Eq)]
pub struct PrivateLib<'a> {
    pub name: &'a str,
    pub archive: bool,
}

pub fn pc_private_libs(pc: &str) -> Vec<&str> {
    pc.lines()
        .filter_map(|line| line.trim().strip_prefix("Libs.private:"))
        .flat_map(str::split_whitespace)
        .filter_map(|flag| match flag {
            "-pthread" => Some("pthread"),
            _ => flag.strip_prefix("-l").filter(|name| !name.is_empty()),
        })
        .collect()
}

pub fn private_libs<'a>(
    names: &[&'a str],
    has_archive: impl Fn(&str) -> bool,
) -> Vec<PrivateLib<'a>> {
    names
        .iter()
        .map(|&name| PrivateLib {
            name,
            archive: !LIBC_PARTS.contains(&name) && has_archive(name),
        })
        .collect()
}

fn private_line(lib: &PrivateLib<'_>) -> String {
    if lib.archive {
        format!("cargo:rustc-link-lib=static:-bundle={}", lib.name)
    } else {
        format!("cargo:rustc-link-lib=dylib={}", lib.name)
    }
}

pub fn link_lines(target: &LinkTarget<'_>) -> Vec<String> {
    let msvc = target.os == "windows" && target.env == "msvc";
    let apple = matches!(target.os, "macos" | "ios");
    let android = target.os == "android";
    let mut lines: Vec<String> = std::iter::once(dave_link_name(msvc))
        .chain(MLSPP_STATIC_LIBS)
        .map(|lib| format!("cargo:rustc-link-lib=static={lib}"))
        .collect();
    if let Some(dir) = target.openssl_lib_dir {
        lines.push(format!("cargo:rustc-link-search=native={}", dir.display()));
    }
    match (target.static_link, msvc, apple) {
        (true, true, _) => {
            lines.push("cargo:rustc-link-lib=static=libcrypto".to_owned());
            for lib in MSVC_CRYPTO_SYSTEM_LIBS {
                lines.push(format!("cargo:rustc-link-lib=dylib={lib}"));
            }
        }
        (true, false, true) => {
            lines.push("cargo:rustc-link-lib=static=crypto".to_owned());
            lines.extend(target.crypto_private.iter().map(private_line));
        }
        (true, false, false) if android => {
            lines.push("cargo:rustc-link-lib=static=crypto".to_owned());
            lines.extend(
                target
                    .crypto_private
                    .iter()
                    .filter(|lib| !ANDROID_BUILTIN_LIBS.contains(&lib.name))
                    .map(private_line),
            );
        }
        (true, false, false) => {
            lines.push(format!(
                "cargo:rustc-link-lib=static:-bundle={LINUX_CRYPTO_ARCHIVE}"
            ));
            lines.extend(target.crypto_private.iter().map(private_line));
        }
        (false, true, _) => lines.push("cargo:rustc-link-lib=dylib=libcrypto".to_owned()),
        (false, false, _) => lines.push("cargo:rustc-link-lib=dylib=crypto".to_owned()),
    }
    match (apple, msvc, target.static_link) {
        (true, _, _) => lines.push("cargo:rustc-link-lib=dylib=c++".to_owned()),
        (false, true, _) => {}
        (false, false, true) if android => {
            lines.push("cargo:rustc-link-lib=static:-bundle=c++_static".to_owned());
            lines.push("cargo:rustc-link-lib=static:-bundle=c++abi".to_owned());
        }
        (false, false, false) if android => {
            lines.push("cargo:rustc-link-lib=dylib=c++_shared".to_owned());
        }
        (false, false, true) => {
            lines.push("cargo:rustc-link-lib=static:-bundle=stdc++".to_owned());
            lines.push("cargo:rustc-link-arg=-static-libgcc".to_owned());
            lines.push("cargo:static_libgcc=1".to_owned());
        }
        (false, false, false) => lines.push("cargo:rustc-link-lib=dylib=stdc++".to_owned()),
    }
    lines
}

pub fn mlspp_exports_pq(targets: &str) -> bool {
    targets
        .lines()
        .filter_map(|line| line.trim().strip_prefix("INTERFACE_COMPILE_DEFINITIONS"))
        .any(|value| {
            value
                .trim()
                .trim_matches('"')
                .split(';')
                .any(|define| define == "WITH_PQ")
        })
}

pub fn static_link_requested(
    feature: bool,
    dave_static: Option<&str>,
    openssl_static: Option<&str>,
) -> bool {
    let enabled =
        |value: Option<&str>| value.is_some_and(|value| !value.is_empty() && value != "0");
    feature || enabled(dave_static) || enabled(openssl_static)
}
