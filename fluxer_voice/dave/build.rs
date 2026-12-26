// SPDX-License-Identifier: AGPL-3.0-or-later

#[cfg(feature = "native")]
#[path = "src/link_lines.rs"]
mod link_lines;

#[cfg(feature = "native")]
mod native {
    use std::env;
    use std::path::{Path, PathBuf};

    use crate::link_lines::{
        BUILD_SETTINGS_FILE, CMAKE_PROFILE, CmakeSettings, LINUX_CRYPTO_ARCHIVE, LinkTarget,
        MLSPP_PQ_DEFINES, MLSPP_TARGETS_FILE, OPENSSL_CANDIDATES_ENV, cmake_settings,
        dave_archives, dave_build_dirs, dave_library, link_lines, mlspp_exports_pq,
        openssl_candidates, openssl_min_version, openssl_root_override, pc_private_libs,
        private_libs, static_link_requested,
    };

    fn third_party_dir() -> PathBuf {
        let manifest = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());
        manifest.join("third-party")
    }

    fn parse_define_u64(text: &str, name: &str) -> Option<u64> {
        assert!(!name.is_empty(), "macro name must not be empty");
        for raw in text.lines() {
            let Some(rest) = raw.trim_start().strip_prefix('#') else {
                continue;
            };
            let Some(rest) = rest.trim_start().strip_prefix("define") else {
                continue;
            };
            let mut tokens = rest.split_whitespace();
            if tokens.next() != Some(name) {
                continue;
            }
            let digits: String = tokens
                .next()
                .unwrap_or_default()
                .chars()
                .take_while(char::is_ascii_digit)
                .collect();
            if let Ok(value) = digits.parse::<u64>() {
                return Some(value);
            }
        }
        None
    }

    fn openssl_version(prefix: &Path) -> Option<(u64, u64, u64)> {
        let header = prefix.join("include/openssl/opensslv.h");
        let text = std::fs::read_to_string(header).ok()?;
        let major = parse_define_u64(&text, "OPENSSL_VERSION_MAJOR")?;
        let minor = parse_define_u64(&text, "OPENSSL_VERSION_MINOR").unwrap_or(0);
        let patch = parse_define_u64(&text, "OPENSSL_VERSION_PATCH").unwrap_or(0);
        Some((major, minor, patch))
    }

    fn openssl_root(target_os: &str) -> Option<PathBuf> {
        let floor = openssl_min_version();
        let (floor_major, floor_minor, floor_patch) = floor;
        for var in ["OPENSSL_ROOT_DIR", "DEP_OPENSSL_ROOT"] {
            let Some(path) = openssl_root_override(env_var(var).as_deref()) else {
                continue;
            };
            match openssl_version(&path) {
                Some(version) if version >= floor => return Some(path),
                Some((major, minor, patch)) => panic!(
                    "OpenSSL at {} (from {var}) is {major}.{minor}.{patch}; fluxer-voice-dave requires OpenSSL >= {floor_major}.{floor_minor}.{floor_patch}",
                    path.display()
                ),
                None => {
                    println!(
                        "cargo:warning=could not parse the OpenSSL version at {} (from {var}); proceeding without a version check",
                        path.display()
                    );
                    return Some(path);
                }
            }
        }
        assert!(
            target_os != "android",
            "Android builds need OPENSSL_ROOT_DIR or DEP_OPENSSL_ROOT set to an OpenSSL >= {floor_major}.{floor_minor}.{floor_patch} prefix built for the Android target"
        );
        openssl_candidates(env_var(OPENSSL_CANDIDATES_ENV).as_deref())
            .into_iter()
            .find(|path| {
                path.join("include/openssl/ssl.h").exists()
                    && openssl_version(path).is_some_and(|version| version >= floor)
            })
    }

    fn configure_common(
        cfg: &mut cmake::Config,
        settings: &CmakeSettings,
        prefix: &Path,
        openssl: &Path,
    ) {
        cfg.profile(CMAKE_PROFILE);
        cfg.define("CMAKE_PREFIX_PATH", prefix);
        cfg.define("CMAKE_INSTALL_PREFIX", prefix);
        cfg.define("OPENSSL_ROOT_DIR", openssl);
        for (name, value) in &settings.defines {
            cfg.define(name, value);
        }
        for flag in settings.cxx_flags {
            cfg.cxxflag(flag);
        }
        if settings.find_roots {
            let mut roots = prefix.as_os_str().to_owned();
            roots.push(";");
            roots.push(openssl);
            cfg.define("CMAKE_FIND_ROOT_PATH", roots);
        }
        if let Ok(target) = env::var("MACOSX_DEPLOYMENT_TARGET") {
            cfg.define("CMAKE_OSX_DEPLOYMENT_TARGET", target);
        }
    }

    const PREBUILT_DIR_ENV: &str = "FLUXER_VOICE_DAVE_PREBUILT_DIR";

    fn env_var(name: &str) -> Option<String> {
        println!("cargo:rerun-if-env-changed={name}");
        env::var(name).ok()
    }

    fn prebuilt_dir() -> Option<PathBuf> {
        let dir = env_var(PREBUILT_DIR_ENV).filter(|dir| !dir.is_empty())?;
        let dir = PathBuf::from(dir);
        let [unix, msvc] = dave_archives();
        let archive = [&unix, &msvc]
            .iter()
            .map(|name| dir.join("lib").join(name))
            .find(|path| path.exists())
            .unwrap_or_else(|| {
                panic!(
                    "{PREBUILT_DIR_ENV}={} has no lib/{unix} or lib/{msvc}, run fluxer_voice/dave/scripts/build-dave-prebuilt.sh first",
                    dir.display()
                )
            });
        println!("cargo:rerun-if-changed={}", archive.display());
        Some(dir)
    }

    struct Built {
        lib_dirs: Vec<PathBuf>,
        mlspp_include: PathBuf,
        mlspp_targets: PathBuf,
    }

    fn require_mlspp_pq(targets: &Path) {
        println!("cargo:rerun-if-changed={}", targets.display());
        let text = std::fs::read_to_string(targets).unwrap_or_else(|err| {
            panic!(
                "cannot read the mlspp CMake exports at {}: {err}",
                targets.display()
            )
        });
        assert!(
            mlspp_exports_pq(&text),
            "mlspp at {} was built without WITH_PQ; the post-quantum MLS suites need OpenSSL >= 3.5.0",
            targets.display()
        );
    }

    fn build_in_tree(tp: &Path, openssl: &Path) -> Built {
        let work = PathBuf::from(env::var("OUT_DIR").unwrap());
        let prefix = work.join("prefix");
        let settings = cmake_settings(
            &env::var("CARGO_CFG_TARGET_OS").unwrap_or_default(),
            &env::var("CARGO_CFG_TARGET_ENV").unwrap_or_default(),
            &env::var("CARGO_CFG_TARGET_FEATURE").unwrap_or_default(),
        );
        for dir in ["libdave/cpp", "mlspp", "nlohmann_json"] {
            println!("cargo:rerun-if-changed={}", tp.join(dir).display());
        }

        let mut json_cfg = cmake::Config::new(tp.join("nlohmann_json"));
        json_cfg.out_dir(work.join("nlohmann_json"));
        json_cfg.define("JSON_BuildTests", "OFF");
        configure_common(&mut json_cfg, &settings, &prefix, openssl);
        let _ = json_cfg.build();

        let mut mls_cfg = cmake::Config::new(tp.join("mlspp"));
        mls_cfg.out_dir(work.join("mlspp"));
        mls_cfg.define("TESTING", "OFF");
        mls_cfg.define("DISABLE_GREASE", "ON");
        mls_cfg.define("MLS_CXX_NAMESPACE", "mlspp");
        mls_cfg.define("DISABLE_PQ", "OFF");
        configure_common(&mut mls_cfg, &settings, &prefix, openssl);
        let _ = mls_cfg.build();

        let mut dave_cfg = cmake::Config::new(tp.join("libdave/cpp"));
        dave_cfg.out_dir(work.join("libdave"));
        dave_cfg.build_target(dave_library());
        dave_cfg.define("TESTING", "OFF");
        dave_cfg.define("BUILD_SHARED_LIBS", "OFF");
        configure_common(&mut dave_cfg, &settings, &prefix, openssl);
        let dave_out = dave_cfg.build();

        let mut lib_dirs: Vec<PathBuf> = ["lib", "lib64", "build"]
            .iter()
            .map(|dir| prefix.join(dir))
            .collect();
        lib_dirs.extend(dave_build_dirs(&dave_out));
        Built {
            lib_dirs,
            mlspp_include: prefix.join("include/mlspp"),
            mlspp_targets: prefix.join(MLSPP_TARGETS_FILE),
        }
    }

    pub fn build() {
        let tp = third_party_dir();
        println!("cargo:rerun-if-changed=src/link_lines.rs");
        println!("cargo:rerun-if-changed={BUILD_SETTINGS_FILE}");
        println!("cargo:rerun-if-env-changed=CARGO_CFG_TARGET_OS");
        println!("cargo:rerun-if-env-changed=CARGO_CFG_TARGET_FEATURE");
        println!("cargo:rerun-if-env-changed=DEP_OPENSSL_ROOT");
        println!("cargo:rerun-if-env-changed=MACOSX_DEPLOYMENT_TARGET");
        println!("cargo:rerun-if-env-changed=OPENSSL_ROOT_DIR");

        let target_os = env::var("CARGO_CFG_TARGET_OS").unwrap_or_default();
        let Some(openssl) = openssl_root(&target_os) else {
            let (major, minor, patch) = openssl_min_version();
            panic!(
                "OpenSSL >= {major}.{minor}.{patch} headers not found; install openssl@3 or set OPENSSL_ROOT_DIR to a prefix containing include/openssl/ssl.h"
            );
        };

        let built = match prebuilt_dir() {
            Some(dir) => Built {
                lib_dirs: vec![dir.join("lib")],
                mlspp_include: dir.join("include/mlspp"),
                mlspp_targets: dir.join(MLSPP_TARGETS_FILE),
            },
            None => build_in_tree(&tp, &openssl),
        };
        require_mlspp_pq(&built.mlspp_targets);
        for dir in &built.lib_dirs {
            println!("cargo:rustc-link-search=native={}", dir.display());
        }

        let manifest = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());
        let ext_src = manifest.join("cpp/dave_ext.cpp");
        let ext_header = manifest.join("cpp/dave_ext.h");
        let outbound_src = manifest.join("cpp/dave_outbound_encryptor.cpp");
        let outbound_header = manifest.join("cpp/dave_outbound_encryptor.h");
        let suites_src = manifest.join("cpp/dave_cipher_suites.cpp");
        let suites_header = manifest.join("cpp/dave_cipher_suites.h");
        let dave_header = tp.join("libdave/cpp/includes/dave/dave.h");
        for path in [
            &ext_src,
            &ext_header,
            &outbound_src,
            &outbound_header,
            &suites_src,
            &suites_header,
            &dave_header,
        ] {
            println!("cargo:rerun-if-changed={}", path.display());
        }

        let mut ext = cc::Build::new();
        ext.cpp(true)
            .cpp_link_stdlib(None::<&str>)
            .std("c++17")
            .file(&ext_src)
            .file(&outbound_src)
            .file(&suites_src)
            .include(manifest.join("cpp"))
            .include(tp.join("libdave/cpp/includes"))
            .include(tp.join("libdave/cpp/src"))
            .include(&built.mlspp_include)
            .include(openssl.join("include"));
        for define in MLSPP_PQ_DEFINES {
            ext.define(define, None);
        }
        ext.compile("dave_ext");

        let static_link = static_link_requested(
            &target_os,
            cfg!(feature = "static-link"),
            env_var("FLUXER_VOICE_DAVE_STATIC").as_deref(),
            env_var("OPENSSL_STATIC").as_deref(),
        );
        let openssl_lib_dir = env_var("OPENSSL_LIB_DIR")
            .filter(|dir| !dir.is_empty())
            .map_or_else(|| openssl.join("lib"), PathBuf::from);
        let target_env = env::var("CARGO_CFG_TARGET_ENV").unwrap_or_default();
        let crypto_pc = openssl_lib_dir.join("pkgconfig/libcrypto.pc");
        let crypto_pc_text = if static_link && crypto_pc.is_file() {
            println!("cargo:rerun-if-changed={}", crypto_pc.display());
            std::fs::read_to_string(&crypto_pc).unwrap_or_default()
        } else {
            String::new()
        };
        let crypto_private = private_libs(&pc_private_libs(&crypto_pc_text), |name| {
            openssl_lib_dir.join(format!("lib{name}.a")).is_file()
        });
        let link_dir = if static_link && target_os == "linux" && target_env != "msvc" {
            let dir = PathBuf::from(env::var("OUT_DIR").unwrap()).join("openssl-link");
            std::fs::create_dir_all(&dir).expect("cannot create the OpenSSL link directory");
            let archive = openssl_lib_dir.join("libcrypto.a");
            println!("cargo:rerun-if-changed={}", archive.display());
            std::fs::copy(&archive, dir.join(format!("lib{LINUX_CRYPTO_ARCHIVE}.a")))
                .unwrap_or_else(|error| panic!("cannot copy {}: {error}", archive.display()));
            dir
        } else {
            openssl_lib_dir.clone()
        };
        for line in link_lines(&LinkTarget {
            os: &target_os,
            env: &target_env,
            static_link,
            openssl_lib_dir: Some(&link_dir),
            crypto_private: &crypto_private,
        }) {
            println!("{line}");
        }

        let bindings = bindgen::Builder::default()
            .header(dave_header.to_string_lossy())
            .header(ext_header.to_string_lossy())
            .clang_arg(format!("-I{}", tp.join("libdave/cpp/includes").display()))
            .allowlist_function("dave.*")
            .allowlist_function("daveExt.*")
            .allowlist_type("DAVE.*")
            .allowlist_type("DaveExt.*")
            .allowlist_var("DAVE.*")
            .prepend_enum_name(false)
            .layout_tests(false)
            .generate()
            .expect("bindgen failed to generate libdave bindings");

        bindings
            .write_to_file(PathBuf::from(env::var("OUT_DIR").unwrap()).join("bindings.rs"))
            .expect("failed to write bindings.rs");
    }
}

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    #[cfg(feature = "native")]
    native::build();
}
