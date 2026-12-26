// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::common::{
    CommandSpec, command_succeeds, env_string, output_text, output_text_with_live_stderr,
    run_command,
};
use crate::desktop::{MACOS_MINIMUM_SYSTEM_VERSION, MACOS_UNIVERSAL_ARCH};
use anyhow::{Context, Result, anyhow, bail, ensure};
use clap::Args;
use serde::Deserialize;
use sha2::{Digest, Sha256};
use std::collections::BTreeMap;
use std::env;
use std::ffi::{OsStr, OsString};
use std::fs;
use std::path::{Component, Path, PathBuf};

#[derive(Debug, Args, Clone)]
pub struct BuildDesktopNativeAddonArgs {
    #[arg(
        long,
        help = "Directory holding the addon crate to build, defaults to the current directory"
    )]
    addon_root: Option<PathBuf>,
}

#[derive(Debug, Args, Clone)]
pub struct VerifyDesktopNativeAddonArgs {
    #[arg(
        required = true,
        help = "Built addon files named <stem>.<platform tag>.node, for example fluxer-voice.win32-x64-msvc.node"
    )]
    files: Vec<PathBuf>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum DesktopNativeSpecialBuild {
    None,
    Webauthn,
    WinGameCapture,
    FluxerVoice,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct PkgConfigRequirement {
    platform: &'static str,
    package: &'static str,
    message: &'static str,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct DesktopNativeAddon {
    package_dir: &'static str,
    package_root: Option<&'static str>,
    package_name: &'static str,
    crate_name: &'static str,
    node_file_stem: &'static str,
    required_platform: Option<&'static str>,
    features: &'static [&'static str],
    pkg_config: &'static [PkgConfigRequirement],
    special: DesktopNativeSpecialBuild,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
struct AddonSizeBudget {
    code_bytes: u64,
    model_bytes: u64,
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct BuiltNodeAddon {
    out_file: PathBuf,
    source: PathBuf,
    target: String,
}

const NATIVE_PROFILE: &str = "desktop-native";
const DESKTOP_PROJECT_ROOT: &str = "fluxer_desktop";
const DESKTOP_NATIVE_ROOT: &str = "fluxer_desktop/native";
const LINUX_AUDIO_CAPTURE_PKG_CONFIG: &[PkgConfigRequirement] = &[PkgConfigRequirement {
    platform: "linux",
    package: "libpipewire-0.3",
    message: "@fluxer/linux-audio-capture requires libpipewire-0.3-dev (or your distro's equivalent: `apt install libpipewire-0.3-dev`, `dnf install pipewire-devel`, `apk add pipewire-dev`) to build. Install it on the build host, then re-run `pnpm build`.",
}];
const FLUXER_VOICE_PKG_CONFIG: &[PkgConfigRequirement] = &[
    PkgConfigRequirement {
        platform: "linux",
        package: "libpipewire-0.3",
        message: "@fluxer/fluxer-voice requires libpipewire-0.3-dev (or your distro's equivalent: `apt install libpipewire-0.3-dev`, `dnf install pipewire-devel`, `apk add pipewire-dev`) to build. Install it on the build host, then re-run `pnpm build`.",
    },
    PkgConfigRequirement {
        platform: "linux",
        package: "libva",
        message: "@fluxer/fluxer-voice requires libva-dev (or your distro's equivalent: `apt install libva-dev`, `dnf install libva-devel`, `apk add libva-dev`) to build. Install it on the build host, then re-run `pnpm build`.",
    },
    PkgConfigRequirement {
        platform: "linux",
        package: "libdrm",
        message: "@fluxer/fluxer-voice requires libdrm-dev (or your distro's equivalent: `apt install libdrm-dev`, `dnf install libdrm-devel`, `apk add libdrm-dev`) to build. Install it on the build host, then re-run `pnpm build`.",
    },
    PkgConfigRequirement {
        platform: "linux",
        package: "alsa",
        message: "@fluxer/fluxer-voice requires libasound2-dev (or your distro's equivalent: `apt install libasound2-dev`, `dnf install alsa-lib-devel`, `apk add alsa-lib-dev`) to build. Install it on the build host, then re-run `pnpm build`.",
    },
];
const FLUXER_VOICE_NATIVE_DEPS_SCRIPT: &str = "third-party/build-ffmpeg.sh";
const FLUXER_FFMPEG_DIR_ENV: &str = "FLUXER_FFMPEG_DIR";
const FLUXER_OPENSSL_DIR_ENV: &str = "FLUXER_OPENSSL_DIR";
const FLUXER_MSYS2_BASH_ENV: &str = "FLUXER_MSYS2_BASH";
const DEFAULT_MSYS2_BASH: &str = r"C:\msys64\usr\bin\bash.exe";
const FLUXER_VOICE_ADDON_SIZE_BUDGET: AddonSizeBudget = AddonSizeBudget {
    code_bytes: 64_000_000,
    model_bytes: 40_000_000,
};
const DEEP_FILTER_PACKAGE: &str = "deep_filter";
const DEEP_FILTER_MODELS_DIR: &str = "models";
const DEEP_FILTER_ARCHIVE_SUFFIX: &str = ".tar.gz";

const DESKTOP_NATIVE_ADDONS: &[DesktopNativeAddon] = &[
    DesktopNativeAddon {
        package_dir: "app-store",
        package_root: None,
        package_name: "@fluxer/app-store",
        crate_name: "fluxer_app_store",
        node_file_stem: "app-store",
        required_platform: None,
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "fluxer-voice",
        package_root: Some("../fluxer_voice/desktop"),
        package_name: "@fluxer/fluxer-voice",
        crate_name: "fluxer_voice_desktop",
        node_file_stem: "fluxer-voice",
        required_platform: None,
        features: &[],
        pkg_config: FLUXER_VOICE_PKG_CONFIG,
        special: DesktopNativeSpecialBuild::FluxerVoice,
    },
    DesktopNativeAddon {
        package_dir: "gateway-socket",
        package_root: None,
        package_name: "@fluxer/gateway-socket",
        crate_name: "fluxer_gateway_socket",
        node_file_stem: "gateway-socket",
        required_platform: None,
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "hardware-encoder",
        package_root: None,
        package_name: "@fluxer/hardware-encoder",
        crate_name: "fluxer_hardware_encoder",
        node_file_stem: "hardware-encoder",
        required_platform: None,
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "linux-audio-capture",
        package_root: None,
        package_name: "@fluxer/linux-audio-capture",
        crate_name: "fluxer_linux_audio_capture",
        node_file_stem: "linux-audio-capture",
        required_platform: Some("linux"),
        features: &[],
        pkg_config: LINUX_AUDIO_CAPTURE_PKG_CONFIG,
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "linux-evdev",
        package_root: None,
        package_name: "@fluxer/linux-evdev",
        crate_name: "fluxer_linux_evdev",
        node_file_stem: "linux-evdev",
        required_platform: Some("linux"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "linux-input-hook",
        package_root: None,
        package_name: "@fluxer/linux-input-hook",
        crate_name: "fluxer_linux_input_hook",
        node_file_stem: "linux-input-hook",
        required_platform: Some("linux"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "linux-notifications",
        package_root: None,
        package_name: "@fluxer/linux-notifications",
        crate_name: "fluxer_linux_notifications",
        node_file_stem: "linux-notifications",
        required_platform: Some("linux"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "linux-portals",
        package_root: None,
        package_name: "@fluxer/linux-portals",
        crate_name: "fluxer_linux_portals",
        node_file_stem: "linux-portals",
        required_platform: Some("linux"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "mac-app-audio",
        package_root: None,
        package_name: "@fluxer/mac-app-audio",
        crate_name: "fluxer_mac_app_audio",
        node_file_stem: "mac-app-audio",
        required_platform: Some("darwin"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "mac-clipboard",
        package_root: None,
        package_name: "@fluxer/mac-clipboard",
        crate_name: "fluxer_mac_clipboard",
        node_file_stem: "mac-clipboard",
        required_platform: Some("darwin"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "mac-screen-capture",
        package_root: None,
        package_name: "@fluxer/mac-screen-capture",
        crate_name: "fluxer_mac_screen_capture",
        node_file_stem: "mac-screen-capture",
        required_platform: Some("darwin"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "mac-sysctl",
        package_root: None,
        package_name: "@fluxer/mac-sysctl",
        crate_name: "fluxer_mac_sysctl",
        node_file_stem: "mac-sysctl",
        required_platform: Some("darwin"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "mac-tcc",
        package_root: None,
        package_name: "@fluxer/mac-tcc",
        crate_name: "fluxer_mac_tcc",
        node_file_stem: "mac-tcc",
        required_platform: Some("darwin"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "macos-input-hook",
        package_root: None,
        package_name: "@fluxer/macos-input-hook",
        crate_name: "fluxer_macos_input_hook",
        node_file_stem: "macos-input-hook",
        required_platform: Some("darwin"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "platform-info",
        package_root: None,
        package_name: "@fluxer/platform-info",
        crate_name: "fluxer_platform_info",
        node_file_stem: "platform-info",
        required_platform: None,
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "system-hunspell",
        package_root: None,
        package_name: "@fluxer/system-hunspell",
        crate_name: "fluxer_system_hunspell",
        node_file_stem: "system-hunspell",
        required_platform: Some("linux"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "webauthn",
        package_root: None,
        package_name: "@fluxer/webauthn",
        crate_name: "fluxer_webauthn",
        node_file_stem: "webauthn",
        required_platform: None,
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::Webauthn,
    },
    DesktopNativeAddon {
        package_dir: "win-clipboard",
        package_root: None,
        package_name: "@fluxer/win-clipboard",
        crate_name: "fluxer_win_clipboard",
        node_file_stem: "win-clipboard",
        required_platform: Some("win32"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "win-game-capture",
        package_root: None,
        package_name: "@fluxer/win-game-capture",
        crate_name: "fluxer_win_game_capture",
        node_file_stem: "win-game-capture",
        required_platform: Some("win32"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::WinGameCapture,
    },
    DesktopNativeAddon {
        package_dir: "win-process-loopback",
        package_root: None,
        package_name: "@fluxer/win-process-loopback",
        crate_name: "fluxer_win_process_loopback",
        node_file_stem: "win-process-loopback",
        required_platform: Some("win32"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "win-shell",
        package_root: None,
        package_name: "@fluxer/win-shell",
        crate_name: "fluxer_win_shell",
        node_file_stem: "win-shell",
        required_platform: Some("win32"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
    DesktopNativeAddon {
        package_dir: "windows-input-hook",
        package_root: None,
        package_name: "@fluxer/windows-input-hook",
        crate_name: "fluxer_windows_input_hook",
        node_file_stem: "windows-input-hook",
        required_platform: Some("win32"),
        features: &[],
        pkg_config: &[],
        special: DesktopNativeSpecialBuild::None,
    },
];

pub fn run_build_desktop_native_addon(args: BuildDesktopNativeAddonArgs) -> Result<()> {
    let addon_root = args
        .addon_root
        .map(Ok)
        .unwrap_or_else(|| env::current_dir().context("Failed to resolve current directory"))?;
    let addon_root = std::path::absolute(&addon_root)
        .with_context(|| format!("Failed to resolve {}", addon_root.display()))?;
    let addon = resolve_addon(&addon_root)?;
    build_desktop_native_addon(&addon_root, addon)
}

pub fn run_verify_desktop_native_addon(args: VerifyDesktopNativeAddonArgs) -> Result<()> {
    let cargo_dir = env::current_dir().context("Failed to resolve current directory")?;
    for file in &args.files {
        let (addon, platform, target) = addon_for_node_file(file)?;
        verify_node_addon(file, file, addon, platform, &target, &cargo_dir)?;
        println!(
            "[verifyDesktopNativeAddon] {} passed the {platform} gates of {}",
            file.display(),
            addon.package_name
        );
    }
    Ok(())
}

fn addon_for_node_file(file: &Path) -> Result<(&'static DesktopNativeAddon, &'static str, String)> {
    let stem_and_tag = file
        .file_name()
        .and_then(OsStr::to_str)
        .and_then(|name| name.strip_suffix(".node"))
        .ok_or_else(|| anyhow!("{} is not a .node file", file.display()))?;
    for addon in DESKTOP_NATIVE_ADDONS {
        let Some(tag) = stem_and_tag
            .strip_prefix(addon.node_file_stem)
            .and_then(|rest| rest.strip_prefix('.'))
        else {
            continue;
        };
        for platform in ["darwin", "linux", "win32"] {
            for arch in ["arm64", "x64"] {
                if platform_tag(platform, arch)? == tag {
                    return Ok((addon, platform, rust_target_for_platform(platform, arch)?));
                }
            }
        }
    }
    bail!(
        "{} is not named <registered addon stem>.<platform tag>.node",
        file.display()
    )
}

fn build_desktop_native_addon(addon_root: &Path, addon: &DesktopNativeAddon) -> Result<()> {
    let platform = current_platform();
    if let Some(required) = addon.required_platform {
        ensure!(
            platform == required,
            "{} can only be built on {}, got {}",
            addon.package_name,
            platform_display_name(required),
            platform
        );
    }
    for requirement in addon
        .pkg_config
        .iter()
        .filter(|requirement| requirement.platform == platform)
    {
        ensure_pkg_config(requirement)?;
    }

    let built = build_rust_node_addon(addon_root, addon)?;
    match addon.special {
        DesktopNativeSpecialBuild::None => {}
        DesktopNativeSpecialBuild::Webauthn => {
            copy_webauthn_linux_shared_libraries(&built.out_file, addon_root)?
        }
        DesktopNativeSpecialBuild::WinGameCapture => {
            remove_stale_win_game_capture_outputs(addon_root, &built.out_file)?
        }
        DesktopNativeSpecialBuild::FluxerVoice => {}
    }
    Ok(())
}

fn resolve_addon(addon_root: &Path) -> Result<&'static DesktopNativeAddon> {
    let resolved = fs::canonicalize(addon_root).unwrap_or_else(|_| addon_root.to_path_buf());
    if let Some(addon) = DESKTOP_NATIVE_ADDONS
        .iter()
        .find(|addon| resolved.ends_with(addon_dir(addon)))
    {
        return Ok(addon);
    }
    let package_dir = addon_root
        .file_name()
        .and_then(OsStr::to_str)
        .ok_or_else(|| {
            anyhow!(
                "Could not infer desktop native addon from {}",
                addon_root.display()
            )
        })?;
    DESKTOP_NATIVE_ADDONS
        .iter()
        .find(|addon| addon.package_root.is_none() && addon.package_dir == package_dir)
        .ok_or_else(|| anyhow!("Unsupported desktop native addon: {package_dir}"))
}

fn addon_dir(addon: &DesktopNativeAddon) -> PathBuf {
    let Some(package_root) = addon.package_root else {
        return Path::new(DESKTOP_NATIVE_ROOT).join(addon.package_dir);
    };
    let mut dir = PathBuf::from(DESKTOP_PROJECT_ROOT);
    for component in Path::new(package_root).components() {
        match component {
            Component::ParentDir => {
                dir.pop();
            }
            Component::Normal(part) => dir.push(part),
            Component::CurDir | Component::RootDir | Component::Prefix(_) => {}
        }
    }
    dir
}

fn ensure_pkg_config(requirement: &PkgConfigRequirement) -> Result<()> {
    if command_succeeds(CommandSpec::new("pkg-config").args(["--exists", requirement.package])) {
        return Ok(());
    }
    bail!("{}", requirement.message)
}

fn build_rust_node_addon(addon_root: &Path, addon: &DesktopNativeAddon) -> Result<BuiltNodeAddon> {
    let platform = current_platform();
    let arch = electron_arch();
    if platform == "darwin" && arch == MACOS_UNIVERSAL_ARCH {
        let arm64 = build_rust_node_addon_for_arch(addon_root, addon, &platform, "arm64")?;
        build_rust_node_addon_for_arch(addon_root, addon, &platform, "x64")?;
        return Ok(arm64);
    }
    build_rust_node_addon_for_arch(addon_root, addon, &platform, &arch)
}

fn build_rust_node_addon_for_arch(
    addon_root: &Path,
    addon: &DesktopNativeAddon,
    platform: &str,
    arch: &str,
) -> Result<BuiltNodeAddon> {
    let tag = platform_tag(platform, arch)?;
    let target = rust_target_for_platform(platform, arch)?;
    let target_root = cargo_target_root_for_build(addon_root, platform)?;
    let mut args = vec![
        OsString::from("build"),
        OsString::from("--profile"),
        OsString::from(NATIVE_PROFILE),
        OsString::from("--locked"),
        OsString::from("--target"),
        OsString::from(&target),
        OsString::from("--manifest-path"),
        OsString::from("Cargo.toml"),
    ];
    if !addon.features.is_empty() {
        args.push(OsString::from("--features"));
        args.push(OsString::from(addon.features.join(",")));
    }

    let mut command = CommandSpec::new(resolve_cargo_bin())
        .args(args)
        .current_dir(addon_root)
        .env("CARGO_TARGET_DIR", target_root.as_os_str());
    if platform == "win32" && arch == "arm64" {
        command = configure_windows_arm64_msvc_cc(command);
    }
    if platform == "darwin" {
        command = command.env("MACOSX_DEPLOYMENT_TARGET", MACOS_MINIMUM_SYSTEM_VERSION);
    }
    if addon.special == DesktopNativeSpecialBuild::FluxerVoice {
        command = configure_fluxer_voice_native_deps(command, addon_root, &target)?;
        if platform == "linux" {
            command = command.env("CARGO_PROFILE_DESKTOP_NATIVE_CODEGEN_UNITS", "1");
        }
        if platform == "win32" && arch == "arm64" {
            command = command.env(
                "CFLAGS_aarch64_pc_windows_msvc",
                "-DOPUS_ARM_MAY_HAVE_NEON_INTR",
            );
        }
    }

    println!("[buildRustNodeAddon] cwd={}", addon_root.display());
    println!(
        "[buildRustNodeAddon] CARGO_TARGET_DIR={}",
        target_root.display()
    );
    run_command(command)?;

    let source = target_root
        .join(&target)
        .join(NATIVE_PROFILE)
        .join(cargo_dynamic_library_file_name(addon.crate_name, platform)?);
    let out_file = addon_root.join(format!("{}.{}.node", addon.node_file_stem, tag));
    ensure!(
        source.exists(),
        "expected {} to exist after cargo build",
        source.display()
    );
    fs::copy(&source, &out_file).with_context(|| {
        format!(
            "Failed to copy {} to {}",
            source.display(),
            out_file.display()
        )
    })?;
    ensure!(
        out_file.exists(),
        "expected {} to exist after copy",
        out_file.display()
    );
    if let Some(command) = strip_local_symbols_command(&out_file, platform) {
        run_command(command).with_context(|| {
            format!("Failed to strip local symbols from {}", out_file.display())
        })?;
        println!(
            "[buildRustNodeAddon] {} keeps the unstripped build with the same image id for symbolication",
            source.display()
        );
    }
    sign_macos_node_addon(&out_file, platform)?;
    verify_node_addon(&out_file, &source, addon, platform, &target, addon_root)?;
    Ok(BuiltNodeAddon {
        out_file,
        source,
        target,
    })
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct NativeDepPrefixes {
    ffmpeg: PathBuf,
    openssl: PathBuf,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum NativeDepsBuild {
    FfmpegAndOpenssl,
    FfmpegOnly,
    OpensslOnly,
}

impl NativeDepsBuild {
    fn script_mode(self) -> Option<&'static str> {
        match self {
            Self::FfmpegAndOpenssl => None,
            Self::FfmpegOnly => Some("ffmpeg"),
            Self::OpensslOnly => Some("openssl"),
        }
    }
}

fn configure_fluxer_voice_native_deps(
    command: CommandSpec,
    addon_root: &Path,
    target: &str,
) -> Result<CommandSpec> {
    let prefixes = resolve_native_dep_prefixes(
        env_string(FLUXER_FFMPEG_DIR_ENV).map(PathBuf::from),
        env_string(FLUXER_OPENSSL_DIR_ENV).map(PathBuf::from),
        |build| build_fluxer_voice_native_deps(addon_root, target, build),
    )?;
    println!("[fluxer-voice] FFMPEG_DIR={}", prefixes.ffmpeg.display());
    println!(
        "[fluxer-voice] OPENSSL_ROOT_DIR={}",
        prefixes.openssl.display()
    );
    Ok(command
        .env("FFMPEG_DIR", prefixes.ffmpeg.as_os_str())
        .env("OPENSSL_ROOT_DIR", prefixes.openssl.as_os_str())
        .env("OPENSSL_STATIC", "1"))
}

fn resolve_native_dep_prefixes(
    ffmpeg: Option<PathBuf>,
    openssl: Option<PathBuf>,
    build: impl FnOnce(NativeDepsBuild) -> Result<String>,
) -> Result<NativeDepPrefixes> {
    let needed = match (&ffmpeg, &openssl) {
        (Some(ffmpeg), Some(openssl)) => {
            return Ok(NativeDepPrefixes {
                ffmpeg: ffmpeg.clone(),
                openssl: openssl.clone(),
            });
        }
        (Some(_), None) => NativeDepsBuild::OpensslOnly,
        (None, Some(_)) => NativeDepsBuild::FfmpegOnly,
        (None, None) => NativeDepsBuild::FfmpegAndOpenssl,
    };
    let output = build(needed)?;
    let (built_ffmpeg, built_openssl) = parse_native_dep_prefixes(&output)?;
    Ok(NativeDepPrefixes {
        ffmpeg: ffmpeg
            .or(built_ffmpeg)
            .ok_or_else(|| anyhow!("the native deps build printed no FFMPEG_DIR"))?,
        openssl: openssl
            .or(built_openssl)
            .ok_or_else(|| anyhow!("the native deps build printed no OPENSSL_ROOT_DIR"))?,
    })
}

fn build_fluxer_voice_native_deps(
    addon_root: &Path,
    target: &str,
    build: NativeDepsBuild,
) -> Result<String> {
    let script = addon_root.join(FLUXER_VOICE_NATIVE_DEPS_SCRIPT);
    let what = match build {
        NativeDepsBuild::FfmpegAndOpenssl => "FFmpeg and OpenSSL",
        NativeDepsBuild::FfmpegOnly => "FFmpeg, OpenSSL from FLUXER_OPENSSL_DIR",
        NativeDepsBuild::OpensslOnly => "OpenSSL, FFmpeg from FLUXER_FFMPEG_DIR",
    };
    println!(
        "[fluxer-voice] building or reusing the static {what} for {target} with {}",
        script.display()
    );
    output_text_with_live_stderr(native_deps_script_command(
        &script,
        build,
        target,
        addon_root,
        &current_platform(),
    ))
    .with_context(|| format!("{} {target} failed", script.display()))
}

fn native_deps_script_command(
    script: &Path,
    build: NativeDepsBuild,
    target: &str,
    addon_root: &Path,
    platform: &str,
) -> CommandSpec {
    let command = if platform == "win32" {
        CommandSpec::new(
            env_string(FLUXER_MSYS2_BASH_ENV).unwrap_or_else(|| DEFAULT_MSYS2_BASH.into()),
        )
        .arg("--login")
        .arg(script.to_string_lossy().replace('\\', "/"))
        .env("MSYSTEM", "MSYS")
        .env("MSYS2_PATH_TYPE", "inherit")
        .env("CHERE_INVOKING", "1")
    } else {
        CommandSpec::new("bash").arg(script.as_os_str())
    };
    command
        .args(build.script_mode())
        .arg(target)
        .current_dir(addon_root)
}

fn parse_native_dep_prefixes(output: &str) -> Result<(Option<PathBuf>, Option<PathBuf>)> {
    let mut ffmpeg = None;
    let mut openssl = None;
    for line in output.lines() {
        let (slot, value) = if let Some(value) = line.strip_prefix("FFMPEG_DIR=") {
            (&mut ffmpeg, value)
        } else if let Some(value) = line.strip_prefix("OPENSSL_ROOT_DIR=") {
            (&mut openssl, value)
        } else {
            continue;
        };
        ensure!(
            slot.replace(PathBuf::from(value)).is_none(),
            "the native deps build printed {} twice",
            line.split('=').next().unwrap_or_default()
        );
    }
    Ok((ffmpeg, openssl))
}

fn configure_windows_arm64_msvc_cc(command: CommandSpec) -> CommandSpec {
    let clang = windows_llvm_tool("clang.exe");
    command
        .env("CC_aarch64_pc_windows_msvc", clang.as_os_str())
        .env("CC_aarch64-pc-windows-msvc", clang.as_os_str())
        .env("CRATE_CC_NO_DEFAULTS", "1")
        .env(
            "CFLAGS_aarch64_pc_windows_msvc",
            "--target=aarch64-pc-windows-msvc -DHAVE_BUILTIN_CTZL=1",
        )
}

fn windows_llvm_tool(file_name: &str) -> PathBuf {
    let candidate = Path::new(r"C:\Program Files\LLVM\bin").join(file_name);
    if candidate.exists() {
        candidate
    } else {
        PathBuf::from(file_name)
    }
}

fn strip_local_symbols_command(out_file: &Path, platform: &str) -> Option<CommandSpec> {
    let out_file = out_file.as_os_str();
    match platform {
        "darwin" => Some(CommandSpec::new("xcrun").args([
            OsStr::new("strip"),
            OsStr::new("-x"),
            OsStr::new("-S"),
            out_file,
        ])),
        "linux" => Some(CommandSpec::new("strip").args([
            OsStr::new("--strip-debug"),
            OsStr::new("--discard-all"),
            out_file,
        ])),
        _ => None,
    }
}

fn sign_macos_node_addon(out_file: &Path, platform: &str) -> Result<()> {
    if platform != "darwin" {
        return Ok(());
    }

    run_command(CommandSpec::new("codesign").args([
        "--force",
        "--sign",
        "-",
        out_file.to_string_lossy().as_ref(),
    ]))
    .with_context(|| format!("Failed to ad-hoc sign {}", out_file.display()))
}

fn current_platform() -> String {
    match env::consts::OS {
        "macos" => "darwin",
        "windows" => "win32",
        other => other,
    }
    .to_string()
}

fn platform_display_name(platform: &str) -> &'static str {
    match platform {
        "darwin" => "macOS",
        "win32" => "Windows",
        "linux" => "Linux",
        _ => "the required platform",
    }
}

fn electron_arch() -> String {
    env::var("ELECTRON_ARCH")
        .ok()
        .filter(|value| !value.is_empty())
        .or_else(|| {
            env::var("npm_config_arch")
                .ok()
                .filter(|value| !value.is_empty())
        })
        .unwrap_or_else(|| match env::consts::ARCH {
            "x86_64" => "x64".to_string(),
            "aarch64" => "arm64".to_string(),
            other => other.to_string(),
        })
}

fn platform_tag(platform: &str, arch: &str) -> Result<String> {
    match platform {
        "darwin" => Ok(format!("darwin-{arch}")),
        "win32" => Ok(format!("win32-{arch}-msvc")),
        "linux" => Ok(format!("linux-{arch}-gnu")),
        _ => bail!("Unsupported platform: {platform}"),
    }
}

fn rust_target_for_platform(platform: &str, arch: &str) -> Result<String> {
    ensure!(
        arch == "x64" || arch == "arm64",
        "Unsupported architecture: {arch}"
    );
    match (platform, arch) {
        ("darwin", "arm64") => Ok("aarch64-apple-darwin".to_string()),
        ("darwin", "x64") => Ok("x86_64-apple-darwin".to_string()),
        ("win32", "arm64") => Ok("aarch64-pc-windows-msvc".to_string()),
        ("win32", "x64") => Ok("x86_64-pc-windows-msvc".to_string()),
        ("linux", "arm64") => Ok("aarch64-unknown-linux-gnu".to_string()),
        ("linux", "x64") => Ok("x86_64-unknown-linux-gnu".to_string()),
        _ => bail!("Unsupported platform: {platform}"),
    }
}

fn cargo_dynamic_library_file_name(crate_name: &str, platform: &str) -> Result<String> {
    let normalized = crate_name.replace('-', "_");
    match platform {
        "win32" => Ok(format!("{normalized}.dll")),
        "darwin" => Ok(format!("lib{normalized}.dylib")),
        "linux" => Ok(format!("lib{normalized}.so")),
        _ => bail!("Unsupported platform: {platform}"),
    }
}

pub(crate) fn resolve_cargo_bin() -> OsString {
    if let Some(cargo) = env::var_os("CARGO").filter(|value| !value.is_empty()) {
        return cargo;
    }
    if current_platform() != "win32" {
        return OsString::from("cargo");
    }
    let user_profile = env::var_os("USERPROFILE")
        .filter(|value| !value.is_empty())
        .or_else(|| {
            let drive = env::var_os("HOMEDRIVE")?;
            let path = env::var_os("HOMEPATH").unwrap_or_default();
            let mut combined = PathBuf::from(drive);
            combined.push(path);
            Some(combined.into_os_string())
        });
    if let Some(profile) = user_profile {
        let candidate = PathBuf::from(profile).join(".cargo/bin/cargo.exe");
        if candidate.exists() {
            return candidate.into_os_string();
        }
    }
    if let Some(path) = env::var_os("PATH") {
        for entry in env::split_paths(&path) {
            let candidate = entry.join("cargo.exe");
            if candidate.exists() {
                return candidate.into_os_string();
            }
        }
    }
    OsString::from("cargo.exe")
}

fn cargo_target_root_for_build(addon_root: &Path, platform: &str) -> Result<PathBuf> {
    if let Some(explicit) = env::var_os("CARGO_TARGET_DIR").filter(|value| !value.is_empty()) {
        let explicit = PathBuf::from(explicit);
        return Ok(if explicit.is_absolute() {
            explicit
        } else {
            addon_root.join(explicit)
        });
    }
    if platform == "win32" {
        return default_windows_cargo_target_root(addon_root);
    }
    Ok(addon_root.join("target"))
}

fn default_windows_cargo_target_root(addon_root: &Path) -> Result<PathBuf> {
    let base = env::var_os("FLUXER_CARGO_TARGET_BASE")
        .filter(|value| !value.is_empty())
        .map(PathBuf::from)
        .unwrap_or_else(|| {
            let drive = env::var("SystemDrive").unwrap_or_else(|_| "C:".to_string());
            PathBuf::from(format!("{}\\fcargo", drive.trim_end_matches(['\\', '/'])))
        });
    let resolved = fs::canonicalize(addon_root).unwrap_or_else(|_| addon_root.to_path_buf());
    let key = hex::encode(Sha256::digest(resolved.to_string_lossy().as_bytes()));
    Ok(base.join(&key[..12]))
}

fn copy_webauthn_linux_shared_libraries(native_path: &Path, root: &Path) -> Result<()> {
    if current_platform() != "linux" {
        return Ok(());
    }
    if env::var("FLUXER_SYSTEM_LIBS").as_deref() == Ok("1") {
        println!(
            "[webauthn] FLUXER_SYSTEM_LIBS=1, linking the system libfido2 without bundling it"
        );
        return Ok(());
    }
    for dependency in collect_linux_shared_library_dependencies(native_path)? {
        let target_path = root.join(&dependency.library_name);
        if target_path
            .exists()
            .then(|| fs::canonicalize(&target_path))
            .transpose()
            .with_context(|| format!("Failed to resolve {}", target_path.display()))?
            .as_deref()
            == Some(dependency.source_path.as_path())
        {
            continue;
        }
        fs::copy(&dependency.source_path, &target_path).with_context(|| {
            format!(
                "Failed to copy {} to {}",
                dependency.source_path.display(),
                target_path.display()
            )
        })?;
        println!(
            "[webauthn] bundled Linux runtime library {}",
            dependency.library_name
        );
    }
    Ok(())
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct LinuxSharedLibraryDependency {
    library_name: String,
    source_path: PathBuf,
}

fn collect_linux_shared_library_dependencies(
    native_path: &Path,
) -> Result<Vec<LinuxSharedLibraryDependency>> {
    let output = output_text(CommandSpec::new("ldd").arg(native_path.as_os_str()))?;
    let mut dependencies = BTreeMap::new();
    for line in output.lines() {
        let Some((name_part, target_part)) = line.trim().split_once("=>") else {
            continue;
        };
        let library_name = name_part.split_whitespace().next().unwrap_or("");
        let library_path = target_part.split_whitespace().next().unwrap_or("");
        if library_name.is_empty()
            || library_path.is_empty()
            || !library_path.starts_with('/')
            || !should_bundle_linux_library(library_name)
        {
            continue;
        }
        dependencies.insert(
            library_name.to_string(),
            LinuxSharedLibraryDependency {
                library_name: library_name.to_string(),
                source_path: fs::canonicalize(library_path)
                    .with_context(|| format!("Failed to resolve {library_path}"))?,
            },
        );
    }
    Ok(dependencies.into_values().collect())
}

fn should_bundle_linux_library(library_name: &str) -> bool {
    ![
        "ld-linux",
        "libc.so",
        "libdl.so",
        "libgcc_s.so",
        "libm.so",
        "libpthread.so",
        "libresolv.so",
        "librt.so",
        "linux-vdso.so",
    ]
    .iter()
    .any(|prefix| library_name.starts_with(prefix))
}

fn remove_stale_win_game_capture_outputs(root: &Path, primary_node: &Path) -> Result<()> {
    let primary_node_name = primary_node
        .file_name()
        .and_then(OsStr::to_str)
        .ok_or_else(|| {
            anyhow!(
                "Invalid win-game-capture output path: {}",
                primary_node.display()
            )
        })?;
    let mut stale = fs::read_dir(root)
        .with_context(|| format!("Failed to read {}", root.display()))?
        .map(|entry| entry.map(|entry| entry.path()))
        .collect::<std::result::Result<Vec<_>, _>>()?;
    stale.retain(|path| {
        if !path.is_file() {
            return false;
        }
        let Some(file_name) = path.file_name().and_then(OsStr::to_str) else {
            return false;
        };
        file_name.starts_with("fluxer-game-hook.")
            || file_name.starts_with("fluxer-inject-helper.")
            || file_name.starts_with("fluxer-vulkan-layer.")
            || (file_name.starts_with("win-game-capture.")
                && file_name.ends_with(".node")
                && file_name != primary_node_name)
    });
    stale.sort();
    for path in stale {
        fs::remove_file(&path).with_context(|| format!("Failed to remove {}", path.display()))?;
        println!("[win-game-capture] removed stale output {}", path.display());
    }
    Ok(())
}

fn assert_no_redistributable_runtime_imports(node_file_path: &Path, platform: &str) -> Result<()> {
    if platform != "win32" {
        return Ok(());
    }
    let offenders = find_redistributable_runtime_imports(node_file_path);
    if offenders.is_empty() {
        return Ok(());
    }
    bail!(
        "{} imports redistributable Microsoft runtime DLL(s) that are not on a clean Windows install:\n{}\nEnsure the crate is built with +crt-static so the C/C++ runtime is statically linked into the addon.\nSee fluxer_desktop/native/.cargo/config.toml for the cargo configuration that enables this for MSVC targets.",
        node_file_path.display(),
        offenders
            .iter()
            .map(|dll| format!("  - {dll}"))
            .collect::<Vec<_>>()
            .join("\n")
    )
}

const MACHO_MAGIC_64: u32 = 0xfeed_facf;
const MACHO_HEADER_64_SIZE: usize = 32;
const MACHO_PLATFORM_MACOS: u32 = 1;
const MACHO_LC_REQ_DYLD: u32 = 0x8000_0000;
const MACHO_LC_LOAD_DYLIB: u32 = 0x0c;
const MACHO_LC_LOAD_WEAK_DYLIB: u32 = 0x18 | MACHO_LC_REQ_DYLD;
const MACHO_LC_REEXPORT_DYLIB: u32 = 0x1f | MACHO_LC_REQ_DYLD;
const MACHO_LC_LAZY_LOAD_DYLIB: u32 = 0x20;
const MACHO_LC_LOAD_UPWARD_DYLIB: u32 = 0x23 | MACHO_LC_REQ_DYLD;
const MACHO_LC_VERSION_MIN_MACOSX: u32 = 0x24;
const MACHO_LC_BUILD_VERSION: u32 = 0x32;
const MACOS_SYSTEM_LIBRARY_ROOTS: &[&str] = &["/System/Library/", "/usr/lib/"];

#[derive(Debug, Default, PartialEq, Eq)]
struct MachOLoadInfo {
    minimum_macos: Option<u32>,
    dylibs: Vec<String>,
}

fn read_macho_load_info(buffer: &[u8]) -> Option<MachOLoadInfo> {
    let u32_at = |offset: usize| -> Option<u32> {
        let bytes = buffer.get(offset..offset.checked_add(4)?)?;
        Some(u32::from_le_bytes(bytes.try_into().ok()?))
    };
    if u32_at(0)? != MACHO_MAGIC_64 {
        return None;
    }
    let command_count = u32_at(16)?;
    let commands_end = MACHO_HEADER_64_SIZE.checked_add(u32_at(20)? as usize)?;
    if commands_end > buffer.len() {
        return None;
    }
    let mut info = MachOLoadInfo::default();
    let mut offset = MACHO_HEADER_64_SIZE;
    for _ in 0..command_count {
        let command = u32_at(offset)?;
        let end = offset.checked_add(u32_at(offset + 4)? as usize)?;
        if end < offset + 8 || end > commands_end {
            return None;
        }
        let field = |index: usize| -> Option<u32> {
            let at = offset + index * 4;
            if at + 4 > end {
                return None;
            }
            u32_at(at)
        };
        match command {
            MACHO_LC_LOAD_DYLIB
            | MACHO_LC_LOAD_WEAK_DYLIB
            | MACHO_LC_REEXPORT_DYLIB
            | MACHO_LC_LAZY_LOAD_DYLIB
            | MACHO_LC_LOAD_UPWARD_DYLIB => {
                let name_start = offset.checked_add(field(2)? as usize)?;
                let name = buffer.get(name_start..end)?;
                let name = name.split(|byte| *byte == 0).next()?;
                info.dylibs.push(String::from_utf8_lossy(name).into_owned());
            }
            MACHO_LC_VERSION_MIN_MACOSX => info.minimum_macos = Some(field(2)?),
            MACHO_LC_BUILD_VERSION if field(2)? == MACHO_PLATFORM_MACOS => {
                info.minimum_macos = Some(field(3)?);
            }
            _ => {}
        }
        offset = end;
    }
    Some(info)
}

fn pack_macos_version(version: &str) -> Option<u32> {
    let mut parts = version.split('.');
    let mut packed = 0;
    for (shift, limit) in [(16, 0xffff), (8, 0xff), (0, 0xff)] {
        let part = parts
            .next()
            .map_or(Some(0), |part| part.parse::<u32>().ok())?;
        if part > limit {
            return None;
        }
        packed |= part << shift;
    }
    parts.next().is_none().then_some(packed)
}

fn format_macos_version(packed: u32) -> String {
    format!(
        "{}.{}.{}",
        packed >> 16,
        (packed >> 8) & 0xff,
        packed & 0xff
    )
}

fn assert_macos_addon_loads_on_minimum_system(
    node_file_path: &Path,
    cargo_output_path: &Path,
    platform: &str,
) -> Result<()> {
    if platform != "darwin" {
        return Ok(());
    }
    let buffer = fs::read(node_file_path)
        .with_context(|| format!("Failed to read {}", node_file_path.display()))?;
    let info = read_macho_load_info(&buffer).ok_or_else(|| {
        anyhow!(
            "{} is not a single-architecture 64-bit Mach-O file",
            node_file_path.display()
        )
    })?;
    let expected = pack_macos_version(MACOS_MINIMUM_SYSTEM_VERSION).ok_or_else(|| {
        anyhow!("Unsupported macOS minimum system version: {MACOS_MINIMUM_SYSTEM_VERSION}")
    })?;
    ensure!(
        info.minimum_macos == Some(expected),
        "{} is linked for macOS {}, expected {}.\nThe addon build sets MACOSX_DEPLOYMENT_TARGET to the oldest macOS the app supports, and the linker picks library install names for that version.\nCargo keeps earlier output for crates that do not track that variable. Delete {} and build again.",
        node_file_path.display(),
        info.minimum_macos
            .map_or_else(|| "an unknown version".to_string(), format_macos_version),
        format_macos_version(expected),
        cargo_output_path
            .parent()
            .unwrap_or(cargo_output_path)
            .display()
    );
    let unresolved = info
        .dylibs
        .iter()
        .filter(|dylib| {
            !MACOS_SYSTEM_LIBRARY_ROOTS
                .iter()
                .any(|root| dylib.starts_with(root))
        })
        .map(|dylib| format!("  - {dylib}"))
        .collect::<Vec<_>>();
    ensure!(
        unresolved.is_empty(),
        "{} depends on libraries that macOS cannot find when the addon is loaded:\n{}\nA shipped addon has no LC_RPATH and bundles no dylib, so every dependency must be an absolute path under /System/Library/ or /usr/lib/.",
        node_file_path.display(),
        unresolved.join("\n")
    );
    Ok(())
}

const WINDOWS_PROCESS_INJECTION_MARKERS: &[&[u8]] = &[
    b"CreateRemoteThread",
    b"VirtualAllocEx",
    b"VirtualFreeEx",
    b"WriteProcessMemory",
    b"fluxer-inject-helper.",
];
const WINDOWS_GLOBAL_HOOK_MARKERS: &[&[u8]] = &[b"SetWindowsHookExW"];

const LOAD_LIBRARY_SEARCH_SYSTEM32: u16 = 0x0800;

fn read_dependent_load_flags(file_path: &Path) -> Option<u16> {
    let buffer = fs::read(file_path).ok()?;
    let pe = PeFile { buffer };
    let header = pe.parse_header()?;
    if header.load_config_directory_rva == 0 {
        return None;
    }
    let offset = pe.rva_to_offset(&header.sections, header.load_config_directory_rva)?;
    if offset + 4 > pe.buffer.len() {
        return None;
    }
    let size = pe.u32(offset) as usize;
    let flags_offset = if header.is_pe32_plus { 0x4e } else { 0x36 };
    if size <= flags_offset + 2 || offset + flags_offset + 2 > pe.buffer.len() {
        return None;
    }
    Some(pe.u16(offset + flags_offset))
}

fn assert_system32_dependent_load_flag(node_file_path: &Path, platform: &str) -> Result<()> {
    if platform != "win32" {
        return Ok(());
    }
    let flags = read_dependent_load_flags(node_file_path);
    ensure!(
        flags.is_some_and(|value| value & LOAD_LIBRARY_SEARCH_SYSTEM32 != 0),
        "{} does not set LOAD_LIBRARY_SEARCH_SYSTEM32 in its load config DependentLoadFlags (read {}).\nEvery import of a shipped addon must resolve from System32 so a planted DLL cannot be loaded in its place.\nSee fluxer_desktop/native/.cargo/config.toml for the /DEPENDENTLOADFLAG:0x800 link argument that sets it.",
        node_file_path.display(),
        flags.map_or_else(
            || "no load config".to_string(),
            |value| format!("{value:#06x}")
        )
    );
    Ok(())
}

fn verify_node_addon(
    node_file_path: &Path,
    cargo_output_path: &Path,
    addon: &DesktopNativeAddon,
    platform: &str,
    target: &str,
    cargo_dir: &Path,
) -> Result<()> {
    assert_macos_addon_loads_on_minimum_system(node_file_path, cargo_output_path, platform)?;
    assert_no_redistributable_runtime_imports(node_file_path, platform)?;
    assert_system32_dependent_load_flag(node_file_path, platform)?;
    assert_no_injection_markers(node_file_path, addon, platform)?;
    if addon.special == DesktopNativeSpecialBuild::FluxerVoice {
        assert_no_openssl_library_imports(node_file_path, platform)?;
        assert_no_vaapi_library_imports(node_file_path, platform)?;
        let archives = deep_filter_model_archives(cargo_dir, target)?;
        assert_within_size_budget(node_file_path, &archives, FLUXER_VOICE_ADDON_SIZE_BUDGET)?;
    }
    Ok(())
}

fn injection_markers(addon: &DesktopNativeAddon) -> Vec<&'static [u8]> {
    let mut markers = WINDOWS_PROCESS_INJECTION_MARKERS.to_vec();
    if matches!(
        addon.special,
        DesktopNativeSpecialBuild::WinGameCapture | DesktopNativeSpecialBuild::FluxerVoice
    ) {
        markers.extend_from_slice(WINDOWS_GLOBAL_HOOK_MARKERS);
    }
    markers
}

fn assert_no_injection_markers(
    node_file_path: &Path,
    addon: &DesktopNativeAddon,
    platform: &str,
) -> Result<()> {
    if platform != "win32" {
        return Ok(());
    }
    let binary = fs::read(node_file_path)
        .with_context(|| format!("Failed to read {}", node_file_path.display()))?;
    let present = injection_markers(addon)
        .into_iter()
        .filter(|marker| binary.windows(marker.len()).any(|window| window == *marker))
        .map(|marker| format!("  - {}", String::from_utf8_lossy(marker)))
        .collect::<Vec<_>>();
    ensure!(
        present.is_empty(),
        "{} contains process injection or global hook markers that no shipped addon may have:\n{}",
        node_file_path.display(),
        present.join("\n")
    );
    Ok(())
}

fn linked_libraries(buffer: Vec<u8>, platform: &str) -> Option<Vec<String>> {
    match platform {
        "darwin" => read_macho_load_info(&buffer).map(|info| info.dylibs),
        "linux" => read_elf_needed(&buffer),
        "win32" => pe_import_names(&PeFile { buffer }),
        _ => None,
    }
}

fn is_openssl_library(name: &str) -> bool {
    let file_name = name
        .rsplit(['/', '\\'])
        .next()
        .unwrap_or(name)
        .to_ascii_lowercase();
    file_name.starts_with("libcrypto") || file_name.starts_with("libssl")
}

fn assert_no_openssl_library_imports(node_file_path: &Path, platform: &str) -> Result<()> {
    let buffer = fs::read(node_file_path)
        .with_context(|| format!("Failed to read {}", node_file_path.display()))?;
    let libraries = linked_libraries(buffer, platform).ok_or_else(|| {
        anyhow!(
            "{} is not a {platform} shared library whose imports can be read",
            node_file_path.display()
        )
    })?;
    let offenders = libraries
        .iter()
        .filter(|library| is_openssl_library(library))
        .map(|library| format!("  - {library}"))
        .collect::<Vec<_>>();
    ensure!(
        offenders.is_empty(),
        "{} loads OpenSSL from a shared library:\n{}\nfluxer-voice links the static OpenSSL that fluxer_voice/desktop/third-party/build-ffmpeg.sh builds, so neither libcrypto nor libssl may be imported.",
        node_file_path.display(),
        offenders.join("\n")
    );
    Ok(())
}

fn is_vaapi_library(name: &str) -> bool {
    let file_name = name.rsplit('/').next().unwrap_or(name);
    ["libva.so", "libva-drm.so", "libdrm.so"]
        .iter()
        .any(|prefix| file_name.starts_with(prefix))
}

fn assert_no_vaapi_library_imports(node_file_path: &Path, platform: &str) -> Result<()> {
    if platform != "linux" {
        return Ok(());
    }
    let buffer = fs::read(node_file_path)
        .with_context(|| format!("Failed to read {}", node_file_path.display()))?;
    let libraries = linked_libraries(buffer, platform).ok_or_else(|| {
        anyhow!(
            "{} is not a {platform} shared library whose imports can be read",
            node_file_path.display()
        )
    })?;
    let offenders = libraries
        .iter()
        .filter(|library| is_vaapi_library(library))
        .map(|library| format!("  - {library}"))
        .collect::<Vec<_>>();
    ensure!(
        offenders.is_empty(),
        "{} links VA-API or DRM directly:\n{}\nfluxer-voice opens libva, libva-drm and libdrm at run time through the libfluxer-va loader that fluxer_voice/desktop/third-party/build-ffmpeg.sh builds, so a host without them loses only VA-API encoding.",
        node_file_path.display(),
        offenders.join("\n")
    );
    Ok(())
}

#[derive(Debug, Deserialize)]
struct CargoMetadata {
    packages: Vec<CargoMetadataPackage>,
}

#[derive(Debug, Deserialize)]
struct CargoMetadataPackage {
    name: String,
    manifest_path: PathBuf,
}

fn cargo_metadata_args(target: &str) -> [&str; 6] {
    [
        "metadata",
        "--format-version",
        "1",
        "--locked",
        "--filter-platform",
        target,
    ]
}

fn deep_filter_model_archives(cargo_dir: &Path, target: &str) -> Result<Vec<PathBuf>> {
    let output = CommandSpec::new(resolve_cargo_bin())
        .args(cargo_metadata_args(target))
        .current_dir(cargo_dir)
        .to_command()
        .output()
        .with_context(|| format!("Failed to run cargo metadata in {}", cargo_dir.display()))?;
    ensure!(
        output.status.success(),
        "cargo metadata failed in {}: {}",
        cargo_dir.display(),
        String::from_utf8_lossy(&output.stderr)
    );
    let metadata =
        String::from_utf8(output.stdout).context("cargo metadata output is not UTF-8")?;
    let models_dir = deep_filter_models_dir(&metadata)?;
    let mut archives = Vec::new();
    for entry in fs::read_dir(&models_dir)
        .with_context(|| format!("Failed to list {}", models_dir.display()))?
    {
        let path = entry?.path();
        if path
            .file_name()
            .and_then(OsStr::to_str)
            .is_some_and(|name| name.ends_with(DEEP_FILTER_ARCHIVE_SUFFIX))
        {
            archives.push(path);
        }
    }
    archives.sort();
    ensure!(
        !archives.is_empty(),
        "{} contains no {DEEP_FILTER_ARCHIVE_SUFFIX} model archive",
        models_dir.display()
    );
    Ok(archives)
}

fn deep_filter_models_dir(metadata: &str) -> Result<PathBuf> {
    let metadata: CargoMetadata =
        serde_json::from_str(metadata).context("cargo metadata output is not valid")?;
    let mut manifests = metadata
        .packages
        .iter()
        .filter(|package| package.name == DEEP_FILTER_PACKAGE)
        .map(|package| package.manifest_path.as_path());
    let manifest = manifests
        .next()
        .ok_or_else(|| anyhow!("cargo metadata lists no {DEEP_FILTER_PACKAGE} package"))?;
    ensure!(
        manifests.next().is_none(),
        "cargo metadata lists more than one {DEEP_FILTER_PACKAGE} package"
    );
    let checkout = manifest
        .parent()
        .and_then(Path::parent)
        .ok_or_else(|| anyhow!("{} has no checkout directory", manifest.display()))?;
    Ok(checkout.join(DEEP_FILTER_MODELS_DIR))
}

fn assert_within_size_budget(
    node_file_path: &Path,
    model_archives: &[PathBuf],
    budget: AddonSizeBudget,
) -> Result<()> {
    let addon = fs::read(node_file_path)
        .with_context(|| format!("Failed to read {}", node_file_path.display()))?;
    let size = addon.len() as u64;
    let mut model_bytes = 0u64;
    for archive_path in model_archives {
        let archive = fs::read(archive_path)
            .with_context(|| format!("Failed to read {}", archive_path.display()))?;
        if !archive.is_empty() && memchr::memmem::find(&addon, &archive).is_some() {
            println!(
                "[addonSize] {} embeds {} ({} bytes)",
                node_file_path.display(),
                archive_path.display(),
                archive.len()
            );
            model_bytes += archive.len() as u64;
        }
    }
    let code_bytes = size.checked_sub(model_bytes).ok_or_else(|| {
        anyhow!(
            "{} counts {model_bytes} bytes of noise models in {size} bytes",
            node_file_path.display()
        )
    })?;
    let megabyte = 1_000_000.0;
    let code_budget_bytes = budget.code_bytes;
    let model_budget_bytes = budget.model_bytes;
    println!(
        "[addonSize] {} is {size} bytes ({:.1} MB) uncompressed: bundled noise models {model_bytes} bytes ({:.1} MB) against their cap of {model_budget_bytes} bytes ({:.1} MB), the rest {code_bytes} bytes ({:.1} MB) against its budget of {code_budget_bytes} bytes ({:.1} MB)",
        node_file_path.display(),
        size as f64 / megabyte,
        model_bytes as f64 / megabyte,
        model_budget_bytes as f64 / megabyte,
        code_bytes as f64 / megabyte,
        code_budget_bytes as f64 / megabyte
    );
    ensure!(
        model_bytes <= model_budget_bytes,
        "{} bundles {model_bytes} bytes of noise models, above their {model_budget_bytes} byte cap",
        node_file_path.display()
    );
    ensure!(
        code_bytes <= code_budget_bytes,
        "{} is {size} bytes uncompressed, and {code_bytes} bytes besides its {model_bytes} bytes of bundled noise models are above the {code_budget_bytes} byte budget",
        node_file_path.display()
    );
    Ok(())
}

const ELF_CLASS_64: u8 = 2;
const ELF_DATA_LITTLE_ENDIAN: u8 = 1;
const ELF64_PROGRAM_HEADER_SIZE: usize = 56;
const ELF64_DYNAMIC_ENTRY_SIZE: usize = 16;
const ELF_PT_LOAD: u32 = 1;
const ELF_PT_DYNAMIC: u32 = 2;
const ELF_DT_NULL: u64 = 0;
const ELF_DT_NEEDED: u64 = 1;
const ELF_DT_STRTAB: u64 = 5;

fn read_elf_needed(buffer: &[u8]) -> Option<Vec<String>> {
    let bytes_at = |offset: usize, length: usize| buffer.get(offset..offset.checked_add(length)?);
    let u16_at = |offset: usize| Some(u16::from_le_bytes(bytes_at(offset, 2)?.try_into().ok()?));
    let u32_at = |offset: usize| Some(u32::from_le_bytes(bytes_at(offset, 4)?.try_into().ok()?));
    let u64_at = |offset: usize| Some(u64::from_le_bytes(bytes_at(offset, 8)?.try_into().ok()?));
    if bytes_at(0, 4)? != b"\x7fELF"
        || *buffer.get(4)? != ELF_CLASS_64
        || *buffer.get(5)? != ELF_DATA_LITTLE_ENDIAN
    {
        return None;
    }
    let program_headers = usize::try_from(u64_at(0x20)?).ok()?;
    let entry_size = usize::from(u16_at(0x36)?);
    if entry_size < ELF64_PROGRAM_HEADER_SIZE {
        return None;
    }
    let mut loads = Vec::new();
    let mut dynamic = None;
    for index in 0..usize::from(u16_at(0x38)?) {
        let header = program_headers.checked_add(index.checked_mul(entry_size)?)?;
        let field = |offset: usize| u64_at(header.checked_add(offset)?);
        let (offset, address, file_size) = (field(8)?, field(16)?, field(32)?);
        match u32_at(header)? {
            ELF_PT_LOAD => loads.push((address, offset, file_size)),
            ELF_PT_DYNAMIC => dynamic = Some((offset, file_size)),
            _ => {}
        }
    }
    let Some((dynamic_offset, dynamic_size)) = dynamic else {
        return Some(Vec::new());
    };
    let dynamic_offset = usize::try_from(dynamic_offset).ok()?;
    let mut needed = Vec::new();
    let mut string_table = None;
    for index in 0..usize::try_from(dynamic_size).ok()? / ELF64_DYNAMIC_ENTRY_SIZE {
        let entry = dynamic_offset.checked_add(index * ELF64_DYNAMIC_ENTRY_SIZE)?;
        let value = u64_at(entry.checked_add(8)?)?;
        match u64_at(entry)? {
            ELF_DT_NULL => break,
            ELF_DT_NEEDED => needed.push(value),
            ELF_DT_STRTAB => string_table = Some(value),
            _ => {}
        }
    }
    if needed.is_empty() {
        return Some(Vec::new());
    }
    let string_table = string_table?;
    let (address, offset, _) = loads.into_iter().find(|(address, _, file_size)| {
        string_table >= *address && string_table - *address < *file_size
    })?;
    let string_table = usize::try_from(string_table - address + offset).ok()?;
    needed
        .into_iter()
        .map(|name| {
            let start = string_table.checked_add(usize::try_from(name).ok()?)?;
            let bytes = buffer.get(start..)?;
            let end = bytes.iter().position(|byte| *byte == 0)?;
            Some(String::from_utf8_lossy(&bytes[..end]).into_owned())
        })
        .collect()
}

fn find_redistributable_runtime_imports(file_path: &Path) -> Vec<String> {
    read_pe_imports(file_path)
        .into_iter()
        .filter(|dll| is_redistributable_runtime_import(dll))
        .collect()
}

fn is_redistributable_runtime_import(dll_name: &str) -> bool {
    let lower = dll_name.to_ascii_lowercase();
    matches_numbered_runtime_dll(&lower, "vcruntime", true)
        || matches_numbered_runtime_dll(&lower, "msvcp", true)
        || matches_numbered_runtime_dll(&lower, "msvcr", true)
        || matches_numbered_runtime_dll(&lower, "concrt", false)
        || matches_numbered_runtime_dll(&lower, "vcamp", false)
        || matches_numbered_runtime_dll(&lower, "vcomp", false)
}

fn matches_numbered_runtime_dll(value: &str, prefix: &str, allow_suffix: bool) -> bool {
    let Some(rest) = value.strip_prefix(prefix) else {
        return false;
    };
    let Some(rest) = rest.strip_suffix(".dll") else {
        return false;
    };
    let (digits, suffix) = rest
        .char_indices()
        .find(|(_, ch)| !ch.is_ascii_digit())
        .map(|(index, _)| rest.split_at(index))
        .unwrap_or((rest, ""));
    !digits.is_empty()
        && suffix.strip_prefix('_').is_none_or(|tail| {
            allow_suffix && !tail.is_empty() && tail.chars().all(|ch| ch.is_ascii_digit())
        })
}

#[derive(Debug)]
struct PeFile {
    buffer: Vec<u8>,
}

#[derive(Debug)]
struct PeHeader {
    sections: Vec<PeSection>,
    import_directory_rva: u32,
    load_config_directory_rva: u32,
    is_pe32_plus: bool,
}

#[derive(Debug)]
struct PeSection {
    virtual_size: u32,
    virtual_address: u32,
    raw_size: u32,
    raw_pointer: u32,
}

fn read_pe_imports(file_path: &Path) -> Vec<String> {
    fs::read(file_path)
        .ok()
        .and_then(|buffer| pe_import_names(&PeFile { buffer }))
        .unwrap_or_default()
}

fn pe_import_names(pe: &PeFile) -> Option<Vec<String>> {
    let header = pe.parse_header()?;
    if header.import_directory_rva == 0 {
        return Some(Vec::new());
    }
    let import_table_offset = pe.rva_to_offset(&header.sections, header.import_directory_rva)?;
    let mut imports = Vec::new();
    for index in 0..1024 {
        let base = import_table_offset + index * 20;
        if base + 20 > pe.buffer.len() {
            break;
        }
        let lookup_rva = pe.u32(base);
        let name_rva = pe.u32(base + 12);
        let iat_rva = pe.u32(base + 16);
        if lookup_rva == 0 && name_rva == 0 && iat_rva == 0 {
            break;
        }
        let Some(name_offset) = pe.rva_to_offset(&header.sections, name_rva) else {
            continue;
        };
        let name = pe.read_c_string(name_offset);
        if !name.is_empty() && !imports.contains(&name) {
            imports.push(name);
        }
    }
    Some(imports)
}

impl PeFile {
    fn parse_header(&self) -> Option<PeHeader> {
        if self.buffer.len() < 0x40 {
            return None;
        }
        let pe_offset = self.u32(0x3c) as usize;
        if pe_offset == 0 || pe_offset + 24 >= self.buffer.len() || self.u32(pe_offset) != 0x4550 {
            return None;
        }
        let coff_offset = pe_offset + 4;
        let number_of_sections = self.u16(coff_offset + 2) as usize;
        let size_of_optional_header = self.u16(coff_offset + 16) as usize;
        let optional_header_offset = coff_offset + 20;
        if optional_header_offset + size_of_optional_header > self.buffer.len() {
            return None;
        }
        let magic = self.u16(optional_header_offset);
        let is_pe32_plus = magic == 0x20b;
        if magic != 0x10b && !is_pe32_plus {
            return None;
        }
        let data_directories_offset = optional_header_offset + if is_pe32_plus { 112 } else { 96 };
        let import_directory_entry_offset = data_directories_offset + 8;
        if import_directory_entry_offset + 8 > self.buffer.len() {
            return None;
        }
        let import_directory_rva = self.u32(import_directory_entry_offset);
        let load_config_directory_entry_offset = data_directories_offset + 10 * 8;
        if load_config_directory_entry_offset + 8 > self.buffer.len() {
            return None;
        }
        let load_config_directory_rva = self.u32(load_config_directory_entry_offset);
        let section_table_offset = optional_header_offset + size_of_optional_header;
        let mut sections = Vec::new();
        for index in 0..number_of_sections {
            let base = section_table_offset + index * 40;
            if base + 40 > self.buffer.len() {
                return None;
            }
            sections.push(PeSection {
                virtual_size: self.u32(base + 8),
                virtual_address: self.u32(base + 12),
                raw_size: self.u32(base + 16),
                raw_pointer: self.u32(base + 20),
            });
        }
        Some(PeHeader {
            sections,
            import_directory_rva,
            load_config_directory_rva,
            is_pe32_plus,
        })
    }

    fn rva_to_offset(&self, sections: &[PeSection], rva: u32) -> Option<usize> {
        for section in sections {
            let span = section.virtual_size.max(section.raw_size);
            if rva >= section.virtual_address && rva < section.virtual_address + span {
                return Some((rva - section.virtual_address + section.raw_pointer) as usize);
            }
        }
        None
    }

    fn read_c_string(&self, offset: usize) -> String {
        let bytes = self.buffer.get(offset..).unwrap_or_default();
        let end = bytes
            .iter()
            .position(|byte| *byte == 0)
            .unwrap_or(bytes.len());
        String::from_utf8_lossy(&bytes[..end]).into_owned()
    }

    fn u16(&self, offset: usize) -> u16 {
        u16::from_le_bytes([self.buffer[offset], self.buffer[offset + 1]])
    }

    fn u32(&self, offset: usize) -> u32 {
        u32::from_le_bytes([
            self.buffer[offset],
            self.buffer[offset + 1],
            self.buffer[offset + 2],
            self.buffer[offset + 3],
        ])
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_desktop_build_script_builds_and_verifies_every_registered_addon() {
        let build_script = repo_root().join("fluxer_desktop/scripts/build.mjs");
        let source = fs::read_to_string(&build_script)
            .unwrap_or_else(|error| panic!("failed to read {}: {error}", build_script.display()));
        for addon in DESKTOP_NATIVE_ADDONS {
            assert!(
                source.contains(&format!("dirName: '{}'", addon.package_dir)),
                "{} is registered but fluxer_desktop/scripts/build.mjs never builds it",
                addon.package_dir
            );
            assert!(
                source
                    .matches(&format!("label: '{}'", addon.package_name))
                    .count()
                    >= 2,
                "{} must appear in both the build list and the artifact verification list in fluxer_desktop/scripts/build.mjs",
                addon.package_name
            );
        }
    }

    #[test]
    fn addon_directory_names_stay_within_the_velopack_path_budget() {
        for addon in DESKTOP_NATIVE_ADDONS {
            assert!(
                addon.package_dir.len() <= 20,
                "{} exceeds the 20 character addon directory budget",
                addon.package_dir
            );
        }
    }

    fn repo_root() -> PathBuf {
        Path::new(env!("CARGO_MANIFEST_DIR")).join("../..")
    }

    #[test]
    fn the_registry_covers_every_shipped_addon_package() {
        let native_root = repo_root().join(DESKTOP_NATIVE_ROOT);
        let mut shipped = Vec::new();
        for entry in fs::read_dir(&native_root).expect("failed to read the native addon root") {
            let entry = entry.expect("failed to read a native addon directory entry");
            if entry.path().join("package.json").exists() {
                shipped.push(entry.file_name().to_string_lossy().into_owned());
            }
        }
        shipped.sort();
        let mut registered = DESKTOP_NATIVE_ADDONS
            .iter()
            .filter(|addon| addon.package_root.is_none())
            .map(|addon| addon.package_dir.to_string())
            .collect::<Vec<_>>();
        registered.sort();
        assert_eq!(
            shipped, registered,
            "every fluxer_desktop/native/* directory with a package.json must be registered in DESKTOP_NATIVE_ADDONS"
        );
    }

    #[cfg(target_os = "macos")]
    #[test]
    fn every_addon_ships_a_byte_identical_loader_diagnostics_copy() {
        let mut canonical: Option<(String, Vec<u8>)> = None;
        let mut checked = 0;
        for addon in DESKTOP_NATIVE_ADDONS {
            let path = repo_root()
                .join(addon_dir(addon))
                .join("loader-diagnostics.cjs");
            if !path.exists() {
                continue;
            }
            let contents = fs::read(&path)
                .unwrap_or_else(|error| panic!("failed to read {}: {error}", path.display()));
            match &canonical {
                None => canonical = Some((addon.package_dir.to_string(), contents)),
                Some((first_dir, first_contents)) => assert!(
                    first_contents == &contents,
                    "{} ships a loader-diagnostics.cjs that differs from {first_dir}",
                    addon.package_dir
                ),
            }
            checked += 1;
        }
        assert!(
            checked >= DESKTOP_NATIVE_ADDONS.len() - 1,
            "expected every addon but hardware-encoder to ship loader-diagnostics.cjs, checked {checked}"
        );
    }

    #[test]
    fn redistributable_runtime_import_detection_matches_legacy_patterns() {
        assert!(is_redistributable_runtime_import("vcruntime140.dll"));
        assert!(is_redistributable_runtime_import("vcruntime140_1.dll"));
        assert!(is_redistributable_runtime_import("msvcp140.dll"));
        assert!(is_redistributable_runtime_import("concrt140.dll"));
        assert!(!is_redistributable_runtime_import("kernel32.dll"));
        assert!(!is_redistributable_runtime_import("vcruntime.dll"));
    }

    fn synthetic_pe(pe32_plus: bool, dependent_load_flags: u16) -> Vec<u8> {
        let opt_size: usize = if pe32_plus { 240 } else { 224 };
        let load_config_size: usize = if pe32_plus { 0x140 } else { 0xc0 };
        let flags_offset: usize = if pe32_plus { 0x4e } else { 0x36 };
        let pe_offset: usize = 0x80;
        let opt_offset = pe_offset + 4 + 20;
        let section_offset = opt_offset + opt_size;
        let raw_pointer = section_offset + 40;
        let virtual_address: u32 = 0x1000;

        let mut buffer = vec![0u8; raw_pointer + load_config_size];
        buffer[0..2].copy_from_slice(b"MZ");
        buffer[0x3c..0x40].copy_from_slice(&(pe_offset as u32).to_le_bytes());
        buffer[pe_offset..pe_offset + 4].copy_from_slice(&0x4550u32.to_le_bytes());
        buffer[pe_offset + 6..pe_offset + 8].copy_from_slice(&1u16.to_le_bytes());
        buffer[pe_offset + 20..pe_offset + 22].copy_from_slice(&(opt_size as u16).to_le_bytes());
        let magic: u16 = if pe32_plus { 0x20b } else { 0x10b };
        buffer[opt_offset..opt_offset + 2].copy_from_slice(&magic.to_le_bytes());

        let data_dirs = opt_offset + if pe32_plus { 112 } else { 96 };
        let load_config_entry = data_dirs + 10 * 8;
        buffer[load_config_entry..load_config_entry + 4]
            .copy_from_slice(&virtual_address.to_le_bytes());
        buffer[load_config_entry + 4..load_config_entry + 8]
            .copy_from_slice(&(load_config_size as u32).to_le_bytes());

        buffer[section_offset + 8..section_offset + 12]
            .copy_from_slice(&(load_config_size as u32).to_le_bytes());
        buffer[section_offset + 12..section_offset + 16]
            .copy_from_slice(&virtual_address.to_le_bytes());
        buffer[section_offset + 16..section_offset + 20]
            .copy_from_slice(&(load_config_size as u32).to_le_bytes());
        buffer[section_offset + 20..section_offset + 24]
            .copy_from_slice(&(raw_pointer as u32).to_le_bytes());

        buffer[raw_pointer..raw_pointer + 4]
            .copy_from_slice(&(load_config_size as u32).to_le_bytes());
        let flags_at = raw_pointer + flags_offset;
        buffer[flags_at..flags_at + 2].copy_from_slice(&dependent_load_flags.to_le_bytes());
        buffer
    }

    #[test]
    fn dependent_load_flags_are_read_from_both_pe_widths() {
        for pe32_plus in [false, true] {
            let dir = tempfile::tempdir().expect("tempdir");
            let set = dir.path().join("set.bin");
            let unset = dir.path().join("unset.bin");
            fs::write(&set, synthetic_pe(pe32_plus, LOAD_LIBRARY_SEARCH_SYSTEM32)).expect("write");
            fs::write(&unset, synthetic_pe(pe32_plus, 0)).expect("write");

            assert_eq!(
                read_dependent_load_flags(&set),
                Some(LOAD_LIBRARY_SEARCH_SYSTEM32),
                "pe32_plus={pe32_plus}"
            );
            assert_eq!(
                read_dependent_load_flags(&unset),
                Some(0),
                "pe32_plus={pe32_plus}"
            );
            assert!(assert_system32_dependent_load_flag(&set, "win32").is_ok());
            assert!(assert_system32_dependent_load_flag(&unset, "win32").is_err());
            assert!(assert_system32_dependent_load_flag(&unset, "linux").is_ok());
        }
    }

    fn synthetic_macho(version_command: u32, minimum_macos: u32, dylibs: &[&str]) -> Vec<u8> {
        let words = |values: &[u32]| {
            values
                .iter()
                .flat_map(|value| value.to_le_bytes())
                .collect::<Vec<u8>>()
        };
        let mut commands = vec![if version_command == MACHO_LC_BUILD_VERSION {
            words(&[
                version_command,
                24,
                MACHO_PLATFORM_MACOS,
                minimum_macos,
                0,
                0,
            ])
        } else {
            words(&[version_command, 16, minimum_macos, 0])
        }];
        for dylib in dylibs {
            let size = (24 + dylib.len() + 1).next_multiple_of(8);
            let mut command = words(&[MACHO_LC_LOAD_DYLIB, size as u32, 24, 2, 0, 0]);
            command.extend_from_slice(dylib.as_bytes());
            command.resize(size, 0);
            commands.push(command);
        }
        let body = commands.concat();
        let mut buffer = words(&[
            MACHO_MAGIC_64,
            0,
            0,
            6,
            commands.len() as u32,
            body.len() as u32,
            0,
            0,
        ]);
        buffer.extend(body);
        buffer
    }

    #[test]
    fn macos_addons_must_target_the_app_minimum_and_link_only_system_libraries() {
        let minimum = pack_macos_version(MACOS_MINIMUM_SYSTEM_VERSION).expect("minimum");
        let sierra = pack_macos_version("10.12").expect("sierra");
        let core_media = "/System/Library/Frameworks/CoreMedia.framework/Versions/A/CoreMedia";
        let swift_overlay = "@rpath/libswiftCoreMedia.dylib";
        let dir = tempfile::tempdir().expect("tempdir");
        let cargo_output = dir.path().join("release/libaddon.dylib");
        let check = |bytes: Vec<u8>, platform: &str| {
            let path = dir.path().join("addon.node");
            fs::write(&path, bytes).expect("write");
            assert_macos_addon_loads_on_minimum_system(&path, &cargo_output, platform)
                .map_err(|error| error.to_string())
        };

        assert_eq!(pack_macos_version("10.14.4"), Some(0x000a_0e04));
        for version_command in [MACHO_LC_BUILD_VERSION, MACHO_LC_VERSION_MIN_MACOSX] {
            assert_eq!(
                read_macho_load_info(&synthetic_macho(
                    version_command,
                    sierra,
                    &[swift_overlay, "/usr/lib/libSystem.B.dylib"]
                )),
                Some(MachOLoadInfo {
                    minimum_macos: Some(sierra),
                    dylibs: vec![
                        swift_overlay.to_string(),
                        "/usr/lib/libSystem.B.dylib".to_string()
                    ],
                }),
                "version_command={version_command:#x}"
            );
            assert_eq!(
                check(
                    synthetic_macho(
                        version_command,
                        minimum,
                        &[core_media, "/usr/lib/libSystem.B.dylib"]
                    ),
                    "darwin"
                ),
                Ok(())
            );
            let rewritten = check(
                synthetic_macho(version_command, minimum, &[core_media, swift_overlay]),
                "darwin",
            )
            .expect_err("an @rpath dependency must fail the build");
            assert!(rewritten.contains("  - @rpath/libswiftCoreMedia.dylib"));
            assert!(!rewritten.contains("  - /System/Library/"));
            let older = check(
                synthetic_macho(version_command, sierra, &[core_media]),
                "darwin",
            )
            .expect_err("an addon linked for an older macOS must fail the build");
            assert!(older.contains("is linked for macOS 10.12.0"));
            assert!(older.contains(&dir.path().join("release").display().to_string()));
        }
        assert!(check(vec![0; 64], "darwin").is_err());
        assert_eq!(check(vec![0; 64], "linux"), Ok(()));
    }
}
