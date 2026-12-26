// SPDX-License-Identifier: AGPL-3.0-or-later

use std::env;

#[cfg(feature = "node-host")]
#[path = "src/ffmpeg_links.rs"]
mod ffmpeg_links;

#[cfg(feature = "node-host")]
mod ffmpeg {
    use std::env;
    use std::fs;
    use std::path::{Path, PathBuf};
    use std::process::Command;

    use super::ffmpeg_links::FfmpegLinks;

    const FFMPEG_PACKAGES: [&str; 3] = ["libavcodec", "libswscale", "libavutil"];
    const FFMPEG_LIBRARIES: [&str; 4] = ["avcodec", "swscale", "avutil", "avformat"];

    fn read_package(links: &mut FfmpegLinks, package: &Path) {
        println!("cargo:rerun-if-changed={}", package.display());
        let description = fs::read_to_string(package)
            .unwrap_or_else(|error| panic!("{} is unreadable: {error}", package.display()));
        let libs = description
            .lines()
            .find_map(|line| line.strip_prefix("Libs:"))
            .unwrap_or_else(|| panic!("{} has no Libs line", package.display()));
        links.read_libs(libs, &package.display().to_string());
    }

    fn static_archive(lib_dir: &Path, library: &str) -> bool {
        lib_dir.join(format!("lib{library}.a")).is_file()
            || lib_dir.join(format!("{library}.lib")).is_file()
            || lib_dir.join(format!("lib{library}.lib")).is_file()
    }

    pub fn link_ffmpeg() {
        println!("cargo:rerun-if-env-changed=FFMPEG_DIR");
        let Ok(ffmpeg_dir) = env::var("FFMPEG_DIR") else {
            link_system_codecs();
            return;
        };
        let lib_dir = PathBuf::from(ffmpeg_dir).join("lib");
        let pkgconfig = lib_dir.join("pkgconfig");
        if !pkgconfig.join("libavcodec.pc").is_file() {
            link_system_codecs();
            return;
        }
        let mut links = FfmpegLinks::default();
        for package in FFMPEG_PACKAGES {
            read_package(&mut links, &pkgconfig.join(format!("{package}.pc")));
        }
        let target_os = env::var("CARGO_CFG_TARGET_OS").unwrap_or_default();
        for directory in &links.search {
            println!("cargo:rustc-link-search=native={directory}");
        }
        println!("cargo:rustc-link-search=native={}", lib_dir.display());
        for framework in &links.frameworks {
            println!("cargo:rustc-link-lib=framework={framework}");
        }
        let dependencies: Vec<&String> = links
            .libraries
            .iter()
            .filter(|library| !FFMPEG_LIBRARIES.contains(&library.as_str()))
            .collect();
        if target_os == "linux" {
            println!("cargo:rustc-link-arg=-L{}", lib_dir.display());
            println!("cargo:rustc-link-arg=-Wl,--start-group");
            for library in FFMPEG_LIBRARIES.iter().take(3) {
                println!("cargo:rustc-link-arg=-l{library}");
            }
            for library in &dependencies {
                println!("cargo:rustc-link-arg=-l{library}");
            }
            println!("cargo:rustc-link-arg=-Wl,--end-group");
            if links.threads {
                println!("cargo:rustc-link-arg=-pthread");
            }
            return;
        }
        for library in dependencies {
            if static_archive(&lib_dir, library) {
                println!("cargo:rustc-link-lib=static={library}");
            } else {
                println!("cargo:rustc-link-lib={library}");
            }
        }
    }

    const SYSTEM_CODECS: [(&str, &str); 2] = [
        ("vpx", "vpx_codec_enc_config_set"),
        ("SvtAv1Enc", "the svt_av1_enc functions"),
    ];

    fn link_system_codecs() {
        println!("cargo:rerun-if-env-changed=PKG_CONFIG_PATH");
        for (package, symbols) in SYSTEM_CODECS {
            link_system_package(package, symbols);
        }
    }

    fn link_system_package(package: &str, symbols: &str) {
        let output = match Command::new("pkg-config")
            .args(["--libs", package])
            .output()
        {
            Ok(output) => output,
            Err(error) => {
                println!(
                    "cargo:warning=pkg-config could not run ({error}), so the system {package} is not linked and {symbols} stay unresolved"
                );
                return;
            }
        };
        if !output.status.success() {
            println!(
                "cargo:warning=pkg-config found no {package} ({}), so the system {package} is not linked and {symbols} stay unresolved",
                String::from_utf8_lossy(&output.stderr).trim()
            );
            return;
        }
        for word in String::from_utf8_lossy(&output.stdout).split_whitespace() {
            if let Some(directory) = word.strip_prefix("-L") {
                println!("cargo:rustc-link-search=native={directory}");
            } else if let Some(library) = word.strip_prefix("-l") {
                println!("cargo:rustc-link-lib={library}");
            }
        }
    }
}

fn main() {
    #[cfg(feature = "node-host")]
    napi_build::setup();
    println!("cargo:rerun-if-env-changed=DEP_DAVE_STATIC_LIBGCC");
    if env::var("DEP_DAVE_STATIC_LIBGCC").as_deref() == Ok("1") {
        println!("cargo:rustc-link-arg=-static-libgcc");
    }
    #[cfg(feature = "node-host")]
    ffmpeg::link_ffmpeg();
}
