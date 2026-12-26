// SPDX-License-Identifier: AGPL-3.0-or-later

#[allow(dead_code)]
#[path = "../src/link_lines.rs"]
mod link_lines;

use std::path::Path;

use link_lines::{LinkTarget, PrivateLib, cmake_settings, link_lines};

const CRYPTO_PRIVATE: [PrivateLib<'static>; 4] = [
    PrivateLib {
        name: "z",
        archive: true,
    },
    PrivateLib {
        name: "dl",
        archive: false,
    },
    PrivateLib {
        name: "pthread",
        archive: false,
    },
    PrivateLib {
        name: "rt",
        archive: false,
    },
];

fn lines(os: &str, env: &str, static_link: bool) -> Vec<String> {
    link_lines(&LinkTarget {
        os,
        env,
        static_link,
        openssl_lib_dir: Some(Path::new("/openssl/lib")),
        crypto_private: if static_link { &CRYPTO_PRIVATE } else { &[] },
    })
}

fn expected(dave: &str, tail: &[&str]) -> Vec<String> {
    [
        dave,
        "cargo:rustc-link-lib=static=mlspp",
        "cargo:rustc-link-lib=static=mls_vectors",
        "cargo:rustc-link-lib=static=mls_ds",
        "cargo:rustc-link-lib=static=hpke",
        "cargo:rustc-link-lib=static=tls_syntax",
        "cargo:rustc-link-lib=static=bytes",
        "cargo:rustc-link-search=native=/openssl/lib",
    ]
    .iter()
    .chain(tail)
    .map(|line| (*line).to_owned())
    .collect()
}

fn expected_unix(tail: &[&str]) -> Vec<String> {
    expected("cargo:rustc-link-lib=static=dave", tail)
}

#[test]
fn android_static_links_the_ndk_runtime() {
    assert_eq!(
        lines("android", "", true),
        expected_unix(&[
            "cargo:rustc-link-lib=static=crypto",
            "cargo:rustc-link-lib=static:-bundle=z",
            "cargo:rustc-link-lib=dylib=dl",
            "cargo:rustc-link-lib=static:-bundle=c++_static",
            "cargo:rustc-link-lib=static:-bundle=c++abi",
        ])
    );
}

#[test]
fn android_dynamic_links_the_shared_ndk_runtime() {
    assert_eq!(
        lines("android", "", false),
        expected_unix(&[
            "cargo:rustc-link-lib=dylib=crypto",
            "cargo:rustc-link-lib=dylib=c++_shared",
        ])
    );
}

#[test]
fn linux_static_links_the_gnu_runtime() {
    for env in ["gnu", "musl"] {
        assert_eq!(
            lines("linux", env, true),
            expected_unix(&[
                "cargo:rustc-link-lib=static:-bundle=fluxer_dave_crypto",
                "cargo:rustc-link-lib=static:-bundle=z",
                "cargo:rustc-link-lib=dylib=dl",
                "cargo:rustc-link-lib=dylib=pthread",
                "cargo:rustc-link-lib=dylib=rt",
                "cargo:rustc-link-lib=static:-bundle=stdc++",
                "cargo:rustc-link-arg=-static-libgcc",
                "cargo:static_libgcc=1",
            ])
        );
    }
}

#[test]
fn linux_dynamic_links_libstdcxx() {
    for env in ["gnu", "musl"] {
        assert_eq!(
            lines("linux", env, false),
            expected_unix(&[
                "cargo:rustc-link-lib=dylib=crypto",
                "cargo:rustc-link-lib=dylib=stdc++",
            ])
        );
    }
}

#[test]
fn apple_static_links_the_system_libcxx() {
    for os in ["macos", "ios"] {
        assert_eq!(
            lines(os, "", true),
            expected_unix(&[
                "cargo:rustc-link-lib=static=crypto",
                "cargo:rustc-link-lib=static:-bundle=z",
                "cargo:rustc-link-lib=dylib=dl",
                "cargo:rustc-link-lib=dylib=pthread",
                "cargo:rustc-link-lib=dylib=rt",
                "cargo:rustc-link-lib=dylib=c++",
            ])
        );
    }
}

#[test]
fn apple_dynamic_links_the_system_libcxx() {
    for os in ["macos", "ios"] {
        assert_eq!(
            lines(os, "", false),
            expected_unix(&[
                "cargo:rustc-link-lib=dylib=crypto",
                "cargo:rustc-link-lib=dylib=c++",
            ])
        );
    }
}

#[test]
fn msvc_links_the_windows_crypto_libs() {
    assert_eq!(
        lines("windows", "msvc", true),
        expected(
            "cargo:rustc-link-lib=static=libdave",
            &[
                "cargo:rustc-link-lib=static=libcrypto",
                "cargo:rustc-link-lib=dylib=crypt32",
                "cargo:rustc-link-lib=dylib=ws2_32",
                "cargo:rustc-link-lib=dylib=advapi32",
                "cargo:rustc-link-lib=dylib=user32",
                "cargo:rustc-link-lib=dylib=gdi32",
            ]
        )
    );
    assert_eq!(
        lines("windows", "msvc", false),
        expected(
            "cargo:rustc-link-lib=static=libdave",
            &["cargo:rustc-link-lib=dylib=libcrypto"]
        )
    );
}

#[test]
fn android_cmake_searches_outside_the_sysroot_and_includes_jni() {
    let settings = cmake_settings("android", "", "");
    assert_eq!(
        settings.defines,
        [
            ("CMAKE_FIND_ROOT_PATH_MODE_PACKAGE", "BOTH"),
            ("CMAKE_FIND_ROOT_PATH_MODE_LIBRARY", "BOTH"),
            ("CMAKE_FIND_ROOT_PATH_MODE_INCLUDE", "BOTH"),
        ]
    );
    assert_eq!(settings.cxx_flags, ["-include", "jni.h"]);
}

#[test]
fn other_unix_cmake_settings_stay_empty() {
    for (os, env) in [
        ("linux", "gnu"),
        ("linux", "musl"),
        ("macos", ""),
        ("ios", ""),
    ] {
        let settings = cmake_settings(os, env, "");
        assert!(settings.defines.is_empty());
        assert!(settings.cxx_flags.is_empty());
    }
}

#[test]
fn msvc_cmake_settings_follow_the_crt() {
    for (features, runtime) in [("crt-static", "MultiThreaded"), ("", "MultiThreadedDLL")] {
        let settings = cmake_settings("windows", "msvc", features);
        assert_eq!(
            settings.defines,
            [
                ("CMAKE_POLICY_DEFAULT_CMP0091", "NEW"),
                ("CMAKE_MSVC_RUNTIME_LIBRARY", runtime),
                ("CMAKE_C_FLAGS_RELEASE", "/O2 /Ob2 /DNDEBUG"),
                ("CMAKE_CXX_FLAGS_RELEASE", "/O2 /Ob2 /DNDEBUG"),
            ]
        );
        assert_eq!(settings.cxx_flags, ["/EHsc"]);
    }
}
