// SPDX-License-Identifier: AGPL-3.0-or-later

use crate::common::{CommandSpec, download_file};
use crate::desktop::workdir_path;
use crate::desktop_native::resolve_cargo_bin;
use anyhow::{Context, Result, anyhow, bail, ensure};
use clap::Args;
use serde::Deserialize;
use sha2::{Digest, Sha256};
use std::collections::{BTreeMap, BTreeSet};
use std::env;
use std::fmt::Write as _;
use std::fs;
use std::path::{Path, PathBuf};

const NOTICES_PATH: &str = "fluxer_voice/desktop/THIRD_PARTY_NOTICES.md";
const THIRD_PARTY_DIR: &str = "fluxer_voice/desktop/third-party";
const BUILD_SCRIPT: &str = "build-ffmpeg.sh";
const TARBALLS_LOCK: &str = "tarballs.lock";
const CHECK_SOURCE: &str = "check-ffmpeg.c";
const DAVE_LINK_LINES: &str = "fluxer_voice/dave/src/link_lines.rs";
const MSVC_SYSTEM_LIBS_LINE: &[u8] = b"const MSVC_CRYPTO_SYSTEM_LIBS: ";
const ADDON_CRATE: &str = "fluxer-voice-desktop";
const DEFAULT_MIRROR_BASE: &str = "https://pkgs.fluxer.com/sources/ffmpeg-desktop";
const BUILD_TOOLS: &[&str] = &["nasm"];
const X264_GRANT: &str = "either version 2 of the License, or (at your option) any later version";
const FFMPEG_BUILT_LICENSE: &str = "GPL version 2 or later";
const SOURCE_EXTENSIONS: &[&str] = &["c", "h", "asm", "S", "s", "cc", "cpp", "inc"];
const GPL_MARKER: &str = "General Public License";
const GPL_PARAGRAPH_MARKERS: &[&str] = &[
    GPL_MARKER,
    "This file is part of",
    "is free software",
    "distributed in the hope",
    "You should have received a copy",
    "Free Software Foundation",
];
const PERMISSIVE_GRANTS: &[&str] = &[
    "Redistribution and use",
    "Permission is hereby granted",
    "Permission is granted",
    "Permission to use",
    "Apache License",
];
const PERMISSIVE_NAMES: &[&str] = &["BSD", "MIT", "ISC"];
const IJG_MARKER: &str = "This file is part of the Independent JPEG Group's software.";

#[derive(Debug, Args, Clone)]
pub struct DesktopNativeNoticesArgs {
    #[arg(
        long,
        help = "Fail when fluxer_voice/desktop/THIRD_PARTY_NOTICES.md differs from what the inputs produce, instead of writing it"
    )]
    check: bool,
    #[arg(
        long,
        help = "Only fetch every source mirror URL and fail unless each answers 200 with the pinned sha256"
    )]
    check_mirror: bool,
    #[arg(long, default_value = DEFAULT_MIRROR_BASE, help = "Base URL of the source mirror")]
    mirror_base: String,
}

struct NativeTarget {
    triple: &'static str,
    label: &'static str,
    os: &'static str,
    components: &'static [&'static str],
}

const NATIVE_TARGETS: &[NativeTarget] = &[
    NativeTarget {
        triple: "aarch64-apple-darwin",
        label: "macOS arm64",
        os: "macOS",
        components: &["ffmpeg", "x264", "libvpx", "svt-av1", "openssl"],
    },
    NativeTarget {
        triple: "x86_64-apple-darwin",
        label: "macOS x64",
        os: "macOS",
        components: &["ffmpeg", "x264", "libvpx", "svt-av1", "openssl"],
    },
    NativeTarget {
        triple: "aarch64-unknown-linux-gnu",
        label: "Linux arm64",
        os: "Linux",
        components: &["ffmpeg", "x264", "libvpx", "svt-av1", "openssl"],
    },
    NativeTarget {
        triple: "x86_64-unknown-linux-gnu",
        label: "Linux x64",
        os: "Linux",
        components: &[
            "ffmpeg",
            "x264",
            "libvpx",
            "svt-av1",
            "openssl",
            "libvpl",
            "nv-codec-headers",
        ],
    },
    NativeTarget {
        triple: "aarch64-pc-windows-msvc",
        label: "Windows arm64",
        os: "Windows",
        components: &[
            "ffmpeg",
            "x264",
            "libvpx",
            "svt-av1",
            "openssl",
            "amf-headers",
        ],
    },
    NativeTarget {
        triple: "x86_64-pc-windows-msvc",
        label: "Windows x64",
        os: "Windows",
        components: &[
            "ffmpeg",
            "x264",
            "libvpx",
            "svt-av1",
            "openssl",
            "amf-headers",
            "libvpl",
            "nv-codec-headers",
        ],
    },
];

#[derive(Clone, Copy)]
enum LicenseSource {
    File(&'static str),
    LeadingComment(&'static str),
    HeaderComments(&'static str),
    SourceNotices(&'static [&'static str]),
}

struct ComponentSpec {
    name: &'static str,
    display: &'static str,
    licenses: &'static [LicenseSource],
}

const COMPONENTS: &[ComponentSpec] = &[
    ComponentSpec {
        name: "ffmpeg",
        display: "FFmpeg",
        licenses: &[
            LicenseSource::File("LICENSE.md"),
            LicenseSource::File("COPYING.GPLv2"),
            LicenseSource::File("COPYING.GPLv3"),
            LicenseSource::SourceNotices(&[
                "compat",
                "libavcodec",
                "libavformat",
                "libavutil",
                "libswscale",
            ]),
        ],
    },
    ComponentSpec {
        name: "x264",
        display: "x264",
        licenses: &[
            LicenseSource::File("COPYING"),
            LicenseSource::SourceNotices(&["common", "encoder"]),
        ],
    },
    ComponentSpec {
        name: "libvpx",
        display: "libvpx",
        licenses: &[
            LicenseSource::File("LICENSE"),
            LicenseSource::File("PATENTS"),
            LicenseSource::File("third_party/x86inc/LICENSE"),
            LicenseSource::SourceNotices(&[
                "third_party/x86inc",
                "vp8",
                "vp9",
                "vpx",
                "vpx_dsp",
                "vpx_mem",
                "vpx_ports",
                "vpx_scale",
                "vpx_util",
            ]),
        ],
    },
    ComponentSpec {
        name: "svt-av1",
        display: "SVT-AV1",
        licenses: &[
            LicenseSource::File("LICENSE.md"),
            LicenseSource::File("LICENSE-BSD2.md"),
            LicenseSource::File("PATENTS.md"),
            LicenseSource::File("third_party/fastfeat/LICENSE"),
            LicenseSource::File("third_party/safestringlib/LICENSE"),
            LicenseSource::SourceNotices(&[
                "Source/Lib",
                "third_party/aom",
                "third_party/aom_dsp",
                "third_party/fastfeat",
                "third_party/safestringlib",
            ]),
        ],
    },
    ComponentSpec {
        name: "openssl",
        display: "OpenSSL",
        licenses: &[LicenseSource::File("LICENSE.txt")],
    },
    ComponentSpec {
        name: "libvpl",
        display: "libvpl",
        licenses: &[LicenseSource::File("LICENSE")],
    },
    ComponentSpec {
        name: "nv-codec-headers",
        display: "nv-codec-headers",
        licenses: &[LicenseSource::HeaderComments("include")],
    },
    ComponentSpec {
        name: "amf-headers",
        display: "AMF headers",
        licenses: &[LicenseSource::HeaderComments("AMF")],
    },
];

#[derive(Clone, Copy)]
enum BundledVersion {
    DaveVersions(&'static str),
    Fixed(&'static str),
    PackageVersionFile(&'static str),
}

struct BundledCode {
    crate_name: &'static str,
    component: &'static str,
    version: BundledVersion,
    spdx: &'static str,
    upstream: &'static str,
    licenses: &'static [LicenseSource],
}

const DAVE_VERSIONS: &str = "third-party/VERSIONS";

const BUNDLED_CODE: &[BundledCode] = &[
    BundledCode {
        crate_name: "fluxer-voice-dave",
        component: "libdave",
        version: BundledVersion::DaveVersions("libdave"),
        spdx: "MIT",
        upstream: "https://github.com/discord/libdave",
        licenses: &[LicenseSource::File("third-party/libdave/LICENSE")],
    },
    BundledCode {
        crate_name: "fluxer-voice-dave",
        component: "mlspp",
        version: BundledVersion::DaveVersions("mlspp"),
        spdx: "BSD-2-Clause",
        upstream: "https://github.com/cisco/mlspp",
        licenses: &[LicenseSource::File("third-party/mlspp/LICENSE")],
    },
    BundledCode {
        crate_name: "fluxer-voice-dave",
        component: "nlohmann/json",
        version: BundledVersion::DaveVersions("nlohmann_json"),
        spdx: "MIT",
        upstream: "https://github.com/nlohmann/json",
        licenses: &[LicenseSource::File("third-party/nlohmann_json/LICENSE.MIT")],
    },
    BundledCode {
        crate_name: "fluxer-voice-dave",
        component: "MPark.Variant",
        version: BundledVersion::Fixed("copy inside mlspp"),
        spdx: "BSL-1.0",
        upstream: "https://github.com/mpark/variant",
        licenses: &[LicenseSource::LeadingComment(
            "third-party/mlspp/third_party/variant.hpp",
        )],
    },
    BundledCode {
        crate_name: "opusic-sys",
        component: "libopus",
        version: BundledVersion::PackageVersionFile("opus/package_version"),
        spdx: "BSD-3-Clause",
        upstream: "https://opus-codec.org",
        licenses: &[LicenseSource::File("opus/COPYING")],
    },
    BundledCode {
        crate_name: "deep_filter",
        component: "DeepFilterNet model weights",
        version: BundledVersion::Fixed("d375b2d8309e0935d165700c91da9de862a99c31"),
        spdx: "MIT OR Apache-2.0",
        upstream: "https://github.com/Rikorose/DeepFilterNet",
        licenses: &[
            LicenseSource::File("../LICENSE-MIT"),
            LicenseSource::File("../LICENSE-APACHE"),
        ],
    },
    BundledCode {
        crate_name: "fluxer-voice-protocol",
        component: "libwebrtc random FEC masks",
        version: BundledVersion::Fixed("ported to Rust"),
        spdx: "BSD-3-Clause",
        upstream: "https://webrtc.googlesource.com/src",
        licenses: &[LicenseSource::File("LICENSE-WEBRTC.txt")],
    },
];

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
enum FlagClass {
    Internal,
    System,
    Component(&'static str),
}

const FORBIDDEN_FEATURES: &[&str] = &["version3", "nonfree", "libx265", "libopenh264", "libdav1d"];
const FORBIDDEN_ENCODER_MARKERS: &[&str] = &["x265", "openh264", "dav1d"];

fn classify_feature(feature: &str) -> Result<FlagClass> {
    ensure!(
        !FORBIDDEN_FEATURES.contains(&feature),
        "--enable-{feature} is forbidden in the desktop FFmpeg build"
    );
    Ok(match feature {
        "gpl" | "static" | "pic" | "pthreads" | "w32threads" | "avcodec" | "avformat"
        | "avutil" | "swscale" | "cross-compile" | "encoder" => FlagClass::Internal,
        "videotoolbox" | "vaapi" | "libdrm" | "mediafoundation" | "d3d11va" | "d3d12va"
        | "bcrypt" => FlagClass::System,
        "libx264" => FlagClass::Component("x264"),
        "libvpx" => FlagClass::Component("libvpx"),
        "libsvtav1" => FlagClass::Component("svt-av1"),
        "libvpl" => FlagClass::Component("libvpl"),
        "ffnvcodec" | "nvenc" | "cuda" => FlagClass::Component("nv-codec-headers"),
        "amf" => FlagClass::Component("amf-headers"),
        other => bail!(
            "--enable-{other} adds a library with no row in LICENSES.json and no entry in the desktop notices table"
        ),
    })
}

fn classify_encoder(encoder: &str) -> Result<FlagClass> {
    for marker in FORBIDDEN_ENCODER_MARKERS {
        ensure!(
            !encoder.contains(marker),
            "encoder {encoder} is forbidden in the desktop FFmpeg build"
        );
    }
    Ok(match encoder {
        "libx264" => FlagClass::Component("x264"),
        "libvpx_vp8" | "libvpx_vp9" => FlagClass::Component("libvpx"),
        "libsvtav1" => FlagClass::Component("svt-av1"),
        _ if encoder.ends_with("_videotoolbox")
            || encoder.ends_with("_vaapi")
            || encoder.ends_with("_mf")
            || encoder.ends_with("_d3d12va") =>
        {
            FlagClass::System
        }
        _ if encoder.ends_with("_nvenc") => FlagClass::Component("nv-codec-headers"),
        _ if encoder.ends_with("_qsv") => FlagClass::Component("libvpl"),
        _ if encoder.ends_with("_amf") => FlagClass::Component("amf-headers"),
        other => bail!("encoder {other} has no entry in the desktop notices table"),
    })
}

#[derive(Debug, Clone, PartialEq, Eq)]
struct LockRow {
    name: String,
    version: String,
    spdx: String,
    sha256: String,
    file: String,
    source: String,
    upstream: String,
}

fn parse_lock(text: &str) -> Result<Vec<LockRow>> {
    let mut rows = Vec::new();
    for (index, line) in text.lines().enumerate() {
        if line.trim().is_empty() {
            continue;
        }
        let fields: Vec<&str> = line.split_whitespace().collect();
        ensure!(
            fields.len() == 7,
            "{TARBALLS_LOCK} line {} has {} fields, expected 7",
            index + 1,
            fields.len()
        );
        ensure!(
            fields[3].len() == 64 && fields[3].bytes().all(|byte| byte.is_ascii_hexdigit()),
            "{TARBALLS_LOCK} line {} has no sha256",
            index + 1
        );
        rows.push(LockRow {
            name: fields[0].to_string(),
            version: fields[1].to_string(),
            spdx: fields[2].to_string(),
            sha256: fields[3].to_string(),
            file: fields[4].to_string(),
            source: fields[5].to_string(),
            upstream: fields[6].to_string(),
        });
    }
    Ok(rows)
}

fn component_spec(name: &str) -> Result<&'static ComponentSpec> {
    COMPONENTS
        .iter()
        .find(|spec| spec.name == name)
        .ok_or_else(|| {
            anyhow!("{name} in {TARBALLS_LOCK} has no entry in the desktop notices table")
        })
}

fn shipped_rows(rows: &[LockRow]) -> Result<Vec<&LockRow>> {
    let shipped: Vec<&LockRow> = rows
        .iter()
        .filter(|row| !BUILD_TOOLS.contains(&row.name.as_str()))
        .collect();
    let linked: BTreeSet<&str> = NATIVE_TARGETS
        .iter()
        .flat_map(|target| target.components.iter().copied())
        .collect();
    for row in &shipped {
        component_spec(&row.name)?;
        ensure!(
            linked.contains(row.name.as_str()),
            "{} in {TARBALLS_LOCK} is linked on no desktop target",
            row.name
        );
    }
    for name in &linked {
        ensure!(
            shipped.iter().any(|row| row.name == *name),
            "{name} is linked on a desktop target but has no row in {TARBALLS_LOCK}"
        );
    }
    Ok(shipped)
}

fn function_body<'a>(script: &'a str, name: &str) -> Result<&'a str> {
    let header = format!("{name}() {{\n");
    let start = script
        .find(&header)
        .ok_or_else(|| anyhow!("{BUILD_SCRIPT} has no {name}() function"))?
        + header.len();
    let end = script[start..]
        .find("\n}\n")
        .ok_or_else(|| anyhow!("{BUILD_SCRIPT} {name}() is not closed"))?;
    Ok(&script[start..start + end])
}

fn enable_features(text: &str) -> Vec<String> {
    let mut features = Vec::new();
    let mut rest = text;
    while let Some(index) = rest.find("--enable-") {
        let after = &rest[index + "--enable-".len()..];
        let len = after
            .find(|character: char| {
                !(character.is_ascii_alphanumeric() || character == '_' || character == '-')
            })
            .unwrap_or(after.len());
        features.push(after[..len].to_string());
        rest = &after[len..];
    }
    features
}

fn script_encoders(body: &str) -> Vec<String> {
    let mut encoders = Vec::new();
    for marker in ["encoders=(", "encoders+=("] {
        let mut rest = body;
        while let Some(index) = rest.find(marker) {
            let after = &rest[index + marker.len()..];
            let close = after.find(')').unwrap_or(after.len());
            encoders.extend(after[..close].split_whitespace().map(str::to_string));
            rest = &after[close..];
        }
    }
    encoders
}

fn verify_build_script(script: &str, shipped: &[&LockRow]) -> Result<()> {
    let body = function_body(script, "ffmpeg_flags")?;
    let mut components = BTreeSet::new();
    for feature in enable_features(body) {
        if let FlagClass::Component(name) = classify_feature(&feature)? {
            components.insert(name);
        }
    }
    let encoders = script_encoders(body);
    ensure!(
        !encoders.is_empty(),
        "{BUILD_SCRIPT} ffmpeg_flags() lists no encoders"
    );
    for encoder in &encoders {
        if let FlagClass::Component(name) = classify_encoder(encoder)? {
            components.insert(name);
        }
    }
    for name in components {
        ensure!(
            shipped.iter().any(|row| row.name == name),
            "{BUILD_SCRIPT} enables {name}, which is missing from LICENSES.json"
        );
    }
    Ok(())
}

fn configuration_line(report: &str) -> Result<&str> {
    report
        .lines()
        .find_map(|line| line.strip_prefix("avutil_configuration "))
        .ok_or_else(|| anyhow!("check-ffmpeg.txt has no avutil_configuration line"))
}

fn configured_encoders(configuration: &str) -> Vec<String> {
    let mut encoders = Vec::new();
    let mut rest = configuration;
    while let Some(index) = rest.find("--enable-encoder=") {
        let after = &rest[index + "--enable-encoder=".len()..];
        let (value, tail) = match after.strip_prefix('\'') {
            Some(quoted) => {
                let close = quoted.find('\'').unwrap_or(quoted.len());
                (&quoted[..close], &quoted[close..])
            }
            None => {
                let close = after.find(char::is_whitespace).unwrap_or(after.len());
                (&after[..close], &after[close..])
            }
        };
        encoders.extend(
            value
                .split(',')
                .filter(|encoder| !encoder.is_empty())
                .map(str::to_string),
        );
        rest = tail;
    }
    encoders
}

fn verify_built_configuration(report: &str, licensed: &BTreeSet<String>) -> Result<()> {
    let license = report
        .lines()
        .find_map(|line| line.strip_prefix("avutil_license "))
        .ok_or_else(|| anyhow!("check-ffmpeg.txt has no avutil_license line"))?;
    ensure!(
        license == FFMPEG_BUILT_LICENSE,
        "the built FFmpeg reports the license {license}, expected {FFMPEG_BUILT_LICENSE}"
    );
    let configuration = configuration_line(report)?;
    let mut components = BTreeSet::new();
    for feature in enable_features(configuration) {
        if let FlagClass::Component(name) = classify_feature(&feature)? {
            components.insert(name);
        }
    }
    for encoder in configured_encoders(configuration) {
        if let FlagClass::Component(name) = classify_encoder(&encoder)? {
            components.insert(name);
        }
    }
    for name in components {
        ensure!(
            licensed.contains(name),
            "the built FFmpeg enables {name}, which is missing from its LICENSES.json"
        );
    }
    Ok(())
}

#[derive(Debug, Deserialize, PartialEq, Eq, PartialOrd, Ord)]
struct BuiltLicenseRow {
    name: String,
    version: String,
    spdx: String,
    sha256: String,
    source: String,
    upstream: String,
}

fn expected_license_rows(
    target: &NativeTarget,
    rows: &[LockRow],
) -> Result<BTreeSet<BuiltLicenseRow>> {
    target
        .components
        .iter()
        .map(|name| {
            let row = rows
                .iter()
                .find(|row| row.name == *name)
                .ok_or_else(|| anyhow!("{name} has no row in {TARBALLS_LOCK}"))?;
            Ok(BuiltLicenseRow {
                name: row.name.clone(),
                version: row.version.clone(),
                spdx: row.spdx.clone(),
                sha256: row.sha256.clone(),
                source: row.source.clone(),
                upstream: row.upstream.clone(),
            })
        })
        .collect()
}

struct KeyInputs {
    script: Vec<u8>,
    lock: Vec<u8>,
    check: Vec<u8>,
    dave_link_lines: Vec<u8>,
}

impl KeyInputs {
    fn cache_key(&self, target: &NativeTarget) -> String {
        let os = target.os.to_ascii_lowercase();
        let mut rows: Vec<&str> = target.components.to_vec();
        if target.triple.starts_with("x86_64-") {
            rows.extend(BUILD_TOOLS);
        }
        let mut hasher = Sha256::new();
        hasher.update(script_for_os(&self.script, &os));
        for line in awk_records(&self.lock) {
            let first = line
                .split(|byte| *byte == b' ' || *byte == b'\t')
                .find(|field| !field.is_empty());
            if first.is_some_and(|name| rows.iter().any(|row| row.as_bytes() == name)) {
                hasher.update(line);
                hasher.update(b"\n");
            }
        }
        hasher.update(&self.check);
        if os == "windows" {
            for line in awk_records(&self.dave_link_lines) {
                if line.starts_with(MSVC_SYSTEM_LIBS_LINE) {
                    hasher.update(line.strip_suffix(b"\r").unwrap_or(line));
                    hasher.update(b"\n");
                }
            }
        }
        hex::encode(hasher.finalize())[..16].to_string()
    }
}

fn awk_records(bytes: &[u8]) -> Vec<&[u8]> {
    if bytes.is_empty() {
        return Vec::new();
    }
    bytes
        .strip_suffix(b"\n")
        .unwrap_or(bytes)
        .split(|byte| *byte == b'\n')
        .collect()
}

fn os_functions<'a>(script: &'a [u8], os: &str) -> Vec<&'a [u8]> {
    let prefix = format!("{os}_functions=(");
    awk_records(script)
        .into_iter()
        .find_map(|line| line.strip_prefix(prefix.as_bytes())?.strip_suffix(b")"))
        .map(|names| {
            names
                .split(|byte| *byte == b' ')
                .filter(|name| !name.is_empty())
                .collect()
        })
        .unwrap_or_default()
}

fn heredoc_end(line: &[u8]) -> Option<&[u8]> {
    (0..line.len().saturating_sub(1)).find_map(|start| {
        if !line[start..].starts_with(b"<<") || (start > 0 && line[start - 1] == b'<') {
            return None;
        }
        let rest = &line[start + 2..];
        let rest = rest.strip_prefix(b"'").unwrap_or(rest);
        let len = rest
            .iter()
            .take_while(|byte| byte.is_ascii_alphabetic() || **byte == b'_')
            .count();
        (len > 0).then(|| &rest[..len])
    })
}

fn script_for_os(script: &[u8], os: &str) -> Vec<u8> {
    let foreign: Vec<&[u8]> = ["windows", "linux", "macos"]
        .into_iter()
        .filter(|other| *other != os)
        .flat_map(|other| os_functions(script, other))
        .collect();
    let mut out = Vec::with_capacity(script.len());
    let mut skip = false;
    let mut heredoc: Option<&[u8]> = None;
    for line in awk_records(script) {
        if let Some(end) = heredoc {
            if line == end {
                heredoc = None;
            }
            continue;
        }
        if skip {
            if line == b"}" {
                skip = false;
            } else {
                heredoc = heredoc_end(line);
            }
            continue;
        }
        let defines_foreign = line.strip_suffix(b"() {").is_some_and(|name| {
            !name.is_empty()
                && name
                    .iter()
                    .all(|byte| byte.is_ascii_lowercase() || byte.is_ascii_digit() || *byte == b'_')
                && foreign.contains(&name)
        });
        if defines_foreign {
            skip = true;
            continue;
        }
        out.extend_from_slice(line);
        out.push(b'\n');
    }
    out
}

struct Inputs {
    repo: PathBuf,
    script: String,
    rows: Vec<LockRow>,
    key_inputs: KeyInputs,
}

impl Inputs {
    fn read(repo: &Path) -> Result<Self> {
        let dir = repo.join(THIRD_PARTY_DIR);
        let key_inputs = KeyInputs {
            script: read_bytes(&dir.join(BUILD_SCRIPT))?,
            lock: read_bytes(&dir.join(TARBALLS_LOCK))?,
            check: read_bytes(&dir.join(CHECK_SOURCE))?,
            dave_link_lines: read_bytes(&repo.join(DAVE_LINK_LINES))?,
        };
        let script_bytes = lf_bytes(key_inputs.script.clone());
        let lock_bytes = lf_bytes(key_inputs.lock.clone());
        let script = String::from_utf8(script_bytes).context("build-ffmpeg.sh is not UTF-8")?;
        let rows =
            parse_lock(std::str::from_utf8(&lock_bytes).context("tarballs.lock is not UTF-8")?)?;
        Ok(Self {
            repo: repo.to_path_buf(),
            script,
            rows,
            key_inputs,
        })
    }

    fn cache_dir(&self) -> PathBuf {
        env::var_os("FLUXER_NATIVE_CACHE_DIR")
            .filter(|value| !value.is_empty())
            .map(PathBuf::from)
            .unwrap_or_else(|| self.repo.join("target/native-cache"))
    }
}

fn read_bytes(path: &Path) -> Result<Vec<u8>> {
    fs::read(path).with_context(|| format!("Failed to read {}", path.display()))
}

fn lf_bytes(bytes: Vec<u8>) -> Vec<u8> {
    let mut out = Vec::with_capacity(bytes.len());
    for (index, byte) in bytes.iter().enumerate() {
        if *byte == b'\r' && bytes.get(index + 1) == Some(&b'\n') {
            continue;
        }
        out.push(*byte);
    }
    out
}

fn read_text(path: &Path) -> Result<String> {
    fs::read_to_string(path).with_context(|| format!("Failed to read {}", path.display()))
}

fn sha256_hex(bytes: &[u8]) -> String {
    hex::encode(Sha256::digest(bytes))
}

fn verify_built_targets(inputs: &Inputs) -> Result<()> {
    let cache = inputs.cache_dir();
    for target in NATIVE_TARGETS {
        let key = inputs.key_inputs.cache_key(target);
        let prefix = cache.join("ffmpeg").join(target.triple).join(&key);
        if !prefix.join(".complete").is_file() {
            println!(
                "[desktop-native-notices] {}: no build for cache key {key} in {}, built checks skipped",
                target.triple,
                cache.display()
            );
            continue;
        }
        let built: Vec<BuiltLicenseRow> =
            serde_json::from_str(&read_text(&prefix.join("LICENSES.json"))?)
                .with_context(|| format!("{}/LICENSES.json is not valid", prefix.display()))?;
        let built: BTreeSet<BuiltLicenseRow> = built.into_iter().collect();
        ensure!(
            built == expected_license_rows(target, &inputs.rows)?,
            "{}/LICENSES.json does not list exactly the components the notices table links on {}",
            prefix.display(),
            target.triple
        );
        let licensed = built.iter().map(|row| row.name.clone()).collect();
        verify_built_configuration(&read_text(&prefix.join("check-ffmpeg.txt"))?, &licensed)
            .with_context(|| format!("{} FFmpeg build", target.triple))?;
        println!(
            "[desktop-native-notices] {}: LICENSES.json and avutil_configuration() verified",
            target.triple
        );
    }
    Ok(())
}

fn mirror_url(base: &str, row: &LockRow) -> String {
    format!("{}/{}/{}", base.trim_end_matches('/'), row.sha256, row.file)
}

async fn check_mirror(rows: &[&LockRow], base: &str) -> Result<()> {
    #[cfg(not(feature = "http"))]
    {
        _ = (rows, base);
        bail!("--check-mirror needs the http feature")
    }
    #[cfg(feature = "http")]
    {
        let client = crate::common::http_client()?;
        let mut failures = Vec::new();
        for row in rows {
            let url = mirror_url(base, row);
            match fetch_mirror(&client, &url).await {
                Ok(sum) if sum == row.sha256 => println!("[desktop-native-notices] {url}: ok"),
                Ok(sum) => failures.push(format!("{url}: sha256 {sum}, expected {}", row.sha256)),
                Err(error) => failures.push(format!("{url}: {error:#}")),
            }
        }
        ensure!(
            failures.is_empty(),
            "the source mirror is not complete:\n{}",
            failures.join("\n")
        );
        Ok(())
    }
}

#[cfg(feature = "http")]
async fn fetch_mirror(client: &reqwest::Client, url: &str) -> Result<String> {
    let response = client.get(url).send().await.context("request failed")?;
    ensure!(
        response.status() == reqwest::StatusCode::OK,
        "answered {}",
        response.status()
    );
    let body = response.bytes().await.context("body could not be read")?;
    Ok(sha256_hex(&body))
}

async fn archive_path(inputs: &Inputs, row: &LockRow) -> Result<PathBuf> {
    if !row.source.starts_with("https://") {
        let path = inputs.repo.join(&row.source);
        ensure!(
            sha256_hex(&read_bytes(&path)?) == row.sha256,
            "sha256 mismatch for {}",
            path.display()
        );
        return Ok(path);
    }
    let path = inputs.cache_dir().join("ffmpeg/src").join(&row.file);
    if path.is_file() && sha256_hex(&read_bytes(&path)?) == row.sha256 {
        return Ok(path);
    }
    let part = path.with_extension(format!("part.{}", std::process::id()));
    download_file(&row.source, &part).await?;
    let sum = sha256_hex(&read_bytes(&part)?);
    if sum != row.sha256 {
        fs::remove_file(&part).ok();
        bail!("sha256 mismatch for {}: {sum}", row.source);
    }
    fs::rename(&part, &path).with_context(|| format!("Failed to move {}", path.display()))?;
    Ok(path)
}

fn tar_output(spec: CommandSpec) -> Result<Vec<u8>> {
    let output = spec.to_command().output().context("Failed to run tar")?;
    ensure!(
        output.status.success(),
        "tar {:?} failed: {}",
        spec.args,
        String::from_utf8_lossy(&output.stderr)
    );
    Ok(output.stdout)
}

fn archive_tar(archive: &Path, mode: &str) -> Result<CommandSpec> {
    let parent = archive
        .parent()
        .filter(|parent| !parent.as_os_str().is_empty())
        .unwrap_or(Path::new("."));
    let name = archive
        .file_name()
        .ok_or_else(|| anyhow!("{} has no file name", archive.display()))?;
    Ok(CommandSpec::new("tar")
        .current_dir(parent)
        .arg(mode)
        .arg(name))
}

fn list_spec(archive: &Path) -> Result<CommandSpec> {
    archive_tar(archive, "-tf")
}

fn extract_spec(archive: &Path, dest: &Path, list: &Path) -> Result<CommandSpec> {
    Ok(archive_tar(archive, "-xf")?
        .arg("-C")
        .arg(dest)
        .arg("-T")
        .arg(list))
}

struct Extracted {
    _dir: tempfile::TempDir,
    root: PathBuf,
}

fn extract_members(archive: &Path, sources: &[LicenseSource], extra: &[&str]) -> Result<Extracted> {
    let listing =
        String::from_utf8(tar_output(list_spec(archive)?)?).context("tar listing is not UTF-8")?;
    let entries: Vec<&str> = listing.lines().collect();
    let top = entries
        .first()
        .and_then(|entry| entry.split('/').next())
        .filter(|top| !top.is_empty())
        .ok_or_else(|| anyhow!("{} is empty", archive.display()))?;
    let mut members = BTreeSet::new();
    let mut wanted: Vec<&str> = extra.to_vec();
    for source in sources {
        match source {
            LicenseSource::File(path) | LicenseSource::LeadingComment(path) => wanted.push(path),
            LicenseSource::HeaderComments(dir) => {
                let prefix = format!("{top}/{dir}/");
                let headers: Vec<&str> = entries
                    .iter()
                    .copied()
                    .filter(|entry| entry.starts_with(&prefix) && entry.ends_with(".h"))
                    .collect();
                ensure!(
                    !headers.is_empty(),
                    "{} has no headers under {dir}",
                    archive.display()
                );
                members.extend(headers.into_iter().map(str::to_string));
            }
            LicenseSource::SourceNotices(dirs) => {
                for dir in *dirs {
                    let prefix = format!("{top}/{dir}/");
                    let files: Vec<&str> = entries
                        .iter()
                        .copied()
                        .filter(|entry| entry.starts_with(&prefix) && is_source_file(entry))
                        .collect();
                    ensure!(
                        !files.is_empty(),
                        "{} has no source files under {dir}",
                        archive.display()
                    );
                    members.extend(files.into_iter().map(str::to_string));
                }
            }
        }
    }
    for path in wanted {
        let member = format!("{top}/{path}");
        ensure!(
            entries.contains(&member.as_str()),
            "{} has no {path}",
            archive.display()
        );
        members.insert(member);
    }
    let dir = tempfile::tempdir().context("Failed to create a temporary directory")?;
    let list_dir = tempfile::tempdir().context("Failed to create a temporary directory")?;
    let list = list_dir.path().join("members.txt");
    let mut listed = String::new();
    for member in &members {
        listed.push_str(member);
        listed.push('\n');
    }
    fs::write(&list, listed).with_context(|| format!("Failed to write {}", list.display()))?;
    tar_output(extract_spec(archive, dir.path(), &list)?)?;
    let root = dir.path().join(top);
    Ok(Extracted { _dir: dir, root })
}

fn normalize_text(text: &str) -> String {
    let lines: Vec<&str> = text
        .split('\n')
        .map(|line| line.trim_end_matches('\r').trim_end())
        .collect();
    let start = lines
        .iter()
        .position(|line| !line.is_empty())
        .unwrap_or(lines.len());
    let end = lines
        .iter()
        .rposition(|line| !line.is_empty())
        .map_or(start, |end| end + 1);
    lines[start..end].join("\n")
}

fn decorative(line: &str) -> bool {
    !line.is_empty()
        && line
            .chars()
            .all(|character| matches!(character, '*' | '/' | '-' | '=' | ' '))
}

fn is_source_file(path: &str) -> bool {
    Path::new(path)
        .extension()
        .and_then(|extension| extension.to_str())
        .is_some_and(|extension| SOURCE_EXTENSIONS.contains(&extension))
}

fn next_comment(text: &str) -> Option<(Vec<String>, &str)> {
    let text = text.trim_start_matches('\u{feff}').trim_start();
    if let Some(rest) = text.strip_prefix("/*") {
        let end = rest.find("*/")?;
        let lines = rest[..end]
            .lines()
            .map(|line| {
                let line = line.trim_start();
                let line = line.strip_prefix('*').unwrap_or(line);
                line.strip_prefix(' ').unwrap_or(line).to_string()
            })
            .collect();
        return Some((lines, &rest[end + 2..]));
    }
    let marker = if text.starts_with("//") {
        "//"
    } else if text.starts_with(';') {
        ";"
    } else {
        return None;
    };
    let mut lines = Vec::new();
    let mut rest = text;
    while let Some(line) = rest.split_inclusive('\n').next() {
        let Some(body) = line.trim_start().strip_prefix(marker) else {
            break;
        };
        let body = body.trim_end_matches(['\n', '\r']);
        let body = if marker == ";" {
            body.strip_prefix('*').unwrap_or(body)
        } else {
            body
        };
        lines.push(body.strip_prefix(' ').unwrap_or(body).to_string());
        rest = &rest[line.len()..];
    }
    Some((lines, rest))
}

fn comment_text(lines: Vec<String>) -> String {
    let kept: Vec<String> = lines
        .into_iter()
        .filter(|line| !decorative(line.trim()))
        .collect();
    normalize_text(&kept.join("\n"))
}

fn leading_comment(text: &str) -> Option<String> {
    let (lines, _) = next_comment(text)?;
    let normalized = comment_text(lines);
    (!normalized.is_empty()).then_some(normalized)
}

fn leading_comments(text: &str) -> Vec<String> {
    let mut comments = Vec::new();
    let mut rest = text;
    while let Some((lines, after)) = next_comment(rest) {
        let normalized = comment_text(lines);
        if !normalized.is_empty() {
            comments.push(normalized);
        }
        rest = after;
    }
    comments
}

fn starts_with_year(text: &str) -> bool {
    text.trim_start()
        .starts_with(|character: char| character.is_ascii_digit())
}

fn is_copyright_line(line: &str) -> bool {
    let line = line.trim_start();
    let lower = line.to_ascii_lowercase();
    if lower
        .match_indices("copyright (c)")
        .any(|(start, marker)| starts_with_year(&lower[start + marker.len()..]))
        || lower.strip_prefix("(c)").is_some_and(starts_with_year)
    {
        return true;
    }
    let Some(rest) = line
        .get(..9)
        .filter(|word| word.eq_ignore_ascii_case("copyright"))
        .and_then(|_| line.get(9..))
    else {
        return false;
    };
    let rest = rest.trim_start();
    if rest.starts_with(['(', '\u{a9}'])
        || rest.starts_with(|character: char| character.is_ascii_digit())
    {
        return true;
    }
    line.starts_with("Copyright")
        && !rest.split_whitespace().next().is_some_and(|word| {
            matches!(
                word.trim_end_matches([',', '.'])
                    .to_ascii_lowercase()
                    .as_str(),
                "notice"
                    | "notices"
                    | "holder"
                    | "holders"
                    | "owner"
                    | "owners"
                    | "and"
                    | "law"
                    | "laws"
            )
        })
}

fn flat(text: &str) -> String {
    text.split_whitespace().collect::<Vec<_>>().join(" ")
}

fn is_gpl_paragraph(paragraph: &str) -> bool {
    let flat = flat(paragraph);
    GPL_PARAGRAPH_MARKERS
        .iter()
        .any(|marker| flat.contains(marker))
}

fn grants_permissive_license(text: &str) -> bool {
    let flat = flat(text);
    PERMISSIVE_GRANTS.iter().any(|grant| flat.contains(grant))
        || flat
            .split(|character: char| !character.is_ascii_alphanumeric())
            .any(|word| PERMISSIVE_NAMES.contains(&word))
}

fn without_gpl_paragraphs(comment: &str) -> String {
    let mut kept: Vec<Vec<&str>> = Vec::new();
    let mut paragraph: Vec<&str> = Vec::new();
    for line in comment.lines().chain([""]) {
        if line.trim().is_empty() {
            if !paragraph.is_empty() && !is_gpl_paragraph(&paragraph.join("\n")) {
                kept.push(std::mem::take(&mut paragraph));
            }
            paragraph.clear();
        } else {
            paragraph.push(line);
        }
    }
    kept.iter()
        .map(|paragraph| paragraph.join("\n"))
        .collect::<Vec<_>>()
        .join("\n\n")
}

fn source_notices(text: &str) -> Vec<String> {
    leading_comments(text)
        .into_iter()
        .filter_map(|comment| {
            if flat(&comment).contains(GPL_MARKER) {
                let rest = without_gpl_paragraphs(&comment);
                grants_permissive_license(&rest).then_some(rest)
            } else {
                Some(comment)
            }
        })
        .filter(|comment| comment.lines().any(is_copyright_line))
        .collect()
}

fn merge_header_comments(comments: &[String]) -> Vec<String> {
    let mut groups: BTreeMap<Vec<Option<String>>, Vec<BTreeSet<String>>> = BTreeMap::new();
    for comment in comments {
        let mut template: Vec<Option<String>> = Vec::new();
        let mut slots: Vec<BTreeSet<String>> = Vec::new();
        for line in comment.lines() {
            if is_copyright_line(line) {
                if template.last() != Some(&None) {
                    template.push(None);
                    slots.push(BTreeSet::new());
                }
                if let Some(slot) = slots.last_mut() {
                    slot.insert(line.trim().to_string());
                }
            } else {
                template.push(Some(line.to_string()));
            }
        }
        let merged = groups
            .entry(template)
            .or_insert_with(|| vec![BTreeSet::new(); slots.len()]);
        for (merged, slot) in merged.iter_mut().zip(slots) {
            merged.extend(slot);
        }
    }
    groups
        .into_iter()
        .map(|(template, slots)| {
            let mut lines = Vec::new();
            let mut slots = slots.into_iter();
            for line in template {
                match line {
                    Some(line) => lines.push(line),
                    None => lines.extend(slots.next().unwrap_or_default()),
                }
            }
            lines.join("\n")
        })
        .collect()
}

#[derive(Default)]
struct LicenseTexts {
    groups: Vec<(String, BTreeSet<String>, String)>,
    index: BTreeMap<String, usize>,
}

impl LicenseTexts {
    fn add(&mut self, title: &str, user: &str, body: &str) -> Result<()> {
        let body = normalize_text(body);
        ensure!(
            !body.is_empty(),
            "the license text {title} of {user} is empty"
        );
        let key = body.split_whitespace().collect::<Vec<_>>().join(" ");
        match self.index.get(&key) {
            Some(&position) => {
                self.groups[position].1.insert(user.to_string());
            }
            None => {
                self.index.insert(key, self.groups.len());
                self.groups
                    .push((title.to_string(), BTreeSet::from([user.to_string()]), body));
            }
        }
        Ok(())
    }

    fn contain_ijg_code(&self) -> bool {
        self.groups.iter().any(|(_, users, body)| {
            users.iter().any(|user| user.starts_with("FFmpeg ")) && flat(body).contains(IJG_MARKER)
        })
    }

    fn add_sources(&mut self, root: &Path, sources: &[LicenseSource], user: &str) -> Result<()> {
        for source in sources {
            match source {
                LicenseSource::File(path) => {
                    let title = Path::new(path)
                        .file_name()
                        .and_then(|name| name.to_str())
                        .unwrap_or(path);
                    self.add(title, user, &read_text(&root.join(path))?)?;
                }
                LicenseSource::LeadingComment(path) => {
                    let text = read_text(&root.join(path))?;
                    let comment = leading_comment(&text).ok_or_else(|| {
                        anyhow!("{path} of {user} has no leading license comment")
                    })?;
                    let title = Path::new(path)
                        .file_name()
                        .and_then(|name| name.to_str())
                        .unwrap_or(path);
                    self.add(&format!("{title} header"), user, &comment)?;
                }
                LicenseSource::HeaderComments(dir) => {
                    let mut comments = Vec::new();
                    for entry in walkdir::WalkDir::new(root.join(dir)).sort_by_file_name() {
                        let entry = entry?;
                        if entry.file_type().is_file()
                            && entry
                                .path()
                                .extension()
                                .is_some_and(|extension| extension == "h")
                        {
                            let text = read_text(entry.path())?;
                            let comment = leading_comment(&text).ok_or_else(|| {
                                anyhow!(
                                    "{} of {user} has no leading license comment",
                                    entry.path().display()
                                )
                            })?;
                            comments.push(comment);
                        }
                    }
                    for merged in merge_header_comments(&comments) {
                        self.add(&format!("{dir}/ header notices"), user, &merged)?;
                    }
                }
                LicenseSource::SourceNotices(dirs) => {
                    let mut comments = Vec::new();
                    for dir in *dirs {
                        for entry in walkdir::WalkDir::new(root.join(dir)).sort_by_file_name() {
                            let entry = entry?;
                            if entry.file_type().is_file()
                                && entry.path().to_str().is_some_and(is_source_file)
                            {
                                let bytes = read_bytes(entry.path())?;
                                comments.extend(source_notices(&String::from_utf8_lossy(&bytes)));
                            }
                        }
                    }
                    for merged in merge_header_comments(&comments) {
                        self.add("source file notices", user, &merged)?;
                    }
                }
            }
        }
        Ok(())
    }
}

fn verify_x264_header(extracted: &Extracted) -> Result<()> {
    let header = read_text(&extracted.root.join("x264.h"))?;
    let comment =
        leading_comment(&header).ok_or_else(|| anyhow!("x264.h has no license comment"))?;
    let flat = comment.split_whitespace().collect::<Vec<_>>().join(" ");
    ensure!(
        flat.contains(X264_GRANT),
        "x264.h does not grant \"{X264_GRANT}\", so the AGPLv3 combination of NAT-D11 is not valid"
    );
    println!("[desktop-native-notices] x264.h grants GPL version 2 or any later version");
    Ok(())
}

#[derive(Debug, Deserialize)]
struct Metadata {
    packages: Vec<MetadataPackage>,
    workspace_members: Vec<String>,
}

#[derive(Debug, Deserialize)]
struct MetadataPackage {
    name: String,
    version: String,
    id: String,
    license: Option<String>,
    license_file: Option<String>,
    repository: Option<String>,
    source: Option<String>,
    manifest_path: PathBuf,
}

fn cargo_stdout(repo: &Path, args: &[&str]) -> Result<String> {
    let spec = CommandSpec::new(resolve_cargo_bin())
        .args(args.iter().copied())
        .current_dir(repo);
    let output = spec.to_command().output().context("Failed to run cargo")?;
    ensure!(
        output.status.success(),
        "cargo {} failed: {}",
        args.join(" "),
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8(output.stdout).context("cargo output is not UTF-8")
}

struct RustCrate<'a> {
    package: &'a MetadataPackage,
    targets: BTreeSet<usize>,
}

fn parse_tree_line(line: &str) -> Option<(&str, &str, Option<&str>)> {
    let line = line.trim().trim_end_matches(" (*)");
    let mut parts = line.splitn(3, ' ');
    let name = parts.next()?;
    let version = parts.next()?.strip_prefix('v')?;
    let origin = parts
        .next()
        .and_then(|rest| rest.strip_prefix('('))
        .and_then(|rest| rest.strip_suffix(')'));
    Some((name, version, origin))
}

fn find_package<'a>(
    metadata: &'a Metadata,
    name: &str,
    version: &str,
    origin: Option<&str>,
) -> Result<&'a MetadataPackage> {
    let candidates: Vec<&MetadataPackage> = metadata
        .packages
        .iter()
        .filter(|package| package.name == name && package.version == version)
        .collect();
    match candidates.as_slice() {
        [one] => Ok(one),
        [] => bail!("{name} {version} is not in cargo metadata"),
        many => many
            .iter()
            .copied()
            .find(|package| {
                origin.is_some_and(|origin| {
                    package
                        .source
                        .as_deref()
                        .is_some_and(|source| source.contains(origin))
                        || package
                            .manifest_path
                            .parent()
                            .is_some_and(|dir| dir == Path::new(origin))
                })
            })
            .ok_or_else(|| anyhow!("{name} {version} matches several packages in cargo metadata")),
    }
}

fn collect_rust_crates<'a>(
    repo: &Path,
    metadata: &'a Metadata,
    root: &str,
) -> Result<Vec<RustCrate<'a>>> {
    ensure!(
        metadata
            .packages
            .iter()
            .any(|package| package.name == root && metadata.workspace_members.contains(&package.id)),
        "{root} is not a member of the workspace"
    );
    let mut crates: BTreeMap<&str, RustCrate<'a>> = BTreeMap::new();
    for (index, target) in NATIVE_TARGETS.iter().enumerate() {
        let tree = cargo_stdout(
            repo,
            &[
                "tree",
                "--locked",
                "-p",
                root,
                "-e",
                "normal,no-proc-macro",
                "--target",
                target.triple,
                "--prefix",
                "none",
                "--format",
                "{p}",
            ],
        )?;
        for line in tree.lines().filter(|line| !line.trim().is_empty()) {
            let (name, version, origin) = parse_tree_line(line)
                .ok_or_else(|| anyhow!("cannot read cargo tree line {line}"))?;
            let package = find_package(metadata, name, version, origin)?;
            crates
                .entry(package.id.as_str())
                .or_insert_with(|| RustCrate {
                    package,
                    targets: BTreeSet::new(),
                })
                .targets
                .insert(index);
        }
    }
    let mut crates: Vec<RustCrate<'a>> = crates.into_values().collect();
    crates.sort_by(|left, right| {
        (left.package.name.as_str(), left.package.version.as_str())
            .cmp(&(right.package.name.as_str(), right.package.version.as_str()))
    });
    Ok(crates)
}

fn targets_label(targets: &BTreeSet<usize>) -> String {
    if targets.len() == NATIVE_TARGETS.len() {
        return "All".to_string();
    }
    let mut labels = Vec::new();
    let mut seen_os = BTreeSet::new();
    for (index, target) in NATIVE_TARGETS.iter().enumerate() {
        if !targets.contains(&index) {
            continue;
        }
        let whole_os = NATIVE_TARGETS
            .iter()
            .enumerate()
            .filter(|(_, other)| other.os == target.os)
            .all(|(other, _)| targets.contains(&other));
        if whole_os {
            if seen_os.insert(target.os) {
                labels.push(target.os.to_string());
            }
        } else {
            labels.push(target.label.to_string());
        }
    }
    labels.join(", ")
}

fn component_targets(name: &str) -> BTreeSet<usize> {
    NATIVE_TARGETS
        .iter()
        .enumerate()
        .filter(|(_, target)| target.components.contains(&name))
        .map(|(index, _)| index)
        .collect()
}

fn crate_license_files(dir: &Path, declared: Option<&str>) -> Result<Vec<String>> {
    let mut files = BTreeSet::new();
    for entry in fs::read_dir(dir).with_context(|| format!("Failed to list {}", dir.display()))? {
        let entry = entry?;
        let name = entry.file_name().to_string_lossy().to_string();
        let lower = name.to_ascii_lowercase();
        if entry.file_type()?.is_file()
            && [
                "license",
                "licence",
                "copying",
                "copyright",
                "notice",
                "unlicense",
                "patents",
            ]
            .iter()
            .any(|prefix| lower.starts_with(prefix))
        {
            files.insert(name);
        }
    }
    if let Some(declared) = declared {
        ensure!(
            dir.join(declared).is_file(),
            "{} declares the license file {declared}, which is missing",
            dir.display()
        );
        files.insert(declared.to_string());
    }
    Ok(files.into_iter().collect())
}

fn crate_source_label(repo: &Path, package: &MetadataPackage) -> String {
    match package.source.as_deref() {
        Some(source) if source.starts_with("registry+") => format!(
            "[crates.io](https://crates.io/crates/{}/{})",
            package.name, package.version
        ),
        Some(source) if source.starts_with("git+") => {
            let source = &source["git+".len()..];
            let (url, rev) = source.split_once('#').unwrap_or((source, ""));
            let url = url.split('?').next().unwrap_or(url);
            format!("{url} at `{rev}`")
        }
        Some(source) => source.to_string(),
        None => {
            let dir = package
                .manifest_path
                .parent()
                .unwrap_or(&package.manifest_path);
            let relative = dir.strip_prefix(repo).unwrap_or(dir);
            let relative = relative.display().to_string().replace('\\', "/");
            match &package.repository {
                Some(repository) => format!("vendored in `{relative}` from {repository}"),
                None => format!("vendored in `{relative}`"),
            }
        }
    }
}

fn dave_versions_field(text: &str, block: &str, keys: &[&str]) -> Result<String> {
    let mut in_block = false;
    let mut fields = BTreeMap::new();
    for line in text.lines() {
        if !line.starts_with(' ') && !line.is_empty() {
            in_block = line.split_whitespace().next() == Some(block);
            continue;
        }
        if in_block && let Some((key, value)) = line.trim().split_once(':') {
            fields
                .entry(key.trim().to_string())
                .or_insert_with(|| value.trim().to_string());
        }
    }
    keys.iter()
        .find_map(|key| fields.get(*key).cloned())
        .ok_or_else(|| {
            anyhow!(
                "{DAVE_VERSIONS} block {block} has none of {}",
                keys.join(", ")
            )
        })
}

struct BundledRow {
    component: &'static str,
    version: String,
    spdx: &'static str,
    crate_label: String,
    upstream: &'static str,
}

fn bundled_version(code: &BundledCode, dir: &Path, package: &MetadataPackage) -> Result<String> {
    match code.version {
        BundledVersion::Fixed(version) => Ok(version.to_string()),
        BundledVersion::DaveVersions(block) => {
            let text = read_text(&dir.join(DAVE_VERSIONS))?;
            let license = dave_versions_field(&text, block, &["license"])?;
            ensure!(
                license == code.spdx,
                "{DAVE_VERSIONS} gives {block} the license {license}, the notices table lists {}",
                code.spdx
            );
            dave_versions_field(&text, block, &["tag", "commit"])
        }
        BundledVersion::PackageVersionFile(path) => {
            let text = read_text(&dir.join(path))?;
            text.trim()
                .strip_prefix("PACKAGE_VERSION=")
                .map(|value| value.trim_matches('"').to_string())
                .ok_or_else(|| anyhow!("{path} of {} has no PACKAGE_VERSION", package.name))
        }
    }
}

fn markdown_cell(value: &str) -> String {
    value.replace('|', "\\|")
}

fn fence_for(body: &str) -> String {
    let mut longest = 0;
    let mut run = 0;
    for character in body.chars() {
        if character == '`' {
            run += 1;
            longest = longest.max(run);
        } else {
            run = 0;
        }
    }
    "`".repeat((longest + 1).max(3))
}

async fn render(inputs: &Inputs, shipped: &[&LockRow], mirror_base: &str) -> Result<String> {
    let mut texts = LicenseTexts::default();
    for row in shipped {
        let spec = component_spec(&row.name)?;
        let archive = archive_path(inputs, row).await?;
        let extra: &[&str] = if row.name == "x264" { &["x264.h"] } else { &[] };
        let extracted = extract_members(&archive, spec.licenses, extra)?;
        if row.name == "x264" {
            verify_x264_header(&extracted)?;
        }
        texts.add_sources(
            &extracted.root,
            spec.licenses,
            &format!("{} {}", spec.display, row.version),
        )?;
    }

    let metadata: Metadata = serde_json::from_str(&cargo_stdout(
        &inputs.repo,
        &["metadata", "--format-version", "1", "--locked"],
    )?)
    .context("cargo metadata output is not valid")?;
    let crates = collect_rust_crates(&inputs.repo, &metadata, ADDON_CRATE)?;

    let mut bundled = Vec::new();
    for code in BUNDLED_CODE {
        let Some(found) = crates
            .iter()
            .find(|candidate| candidate.package.name == code.crate_name)
        else {
            continue;
        };
        let dir = found
            .package
            .manifest_path
            .parent()
            .ok_or_else(|| anyhow!("{} has no manifest directory", code.crate_name))?;
        let version = bundled_version(code, dir, found.package)?;
        texts.add_sources(dir, code.licenses, &format!("{} {version}", code.component))?;
        bundled.push(BundledRow {
            component: code.component,
            version,
            spdx: code.spdx,
            crate_label: format!("`{}`", code.crate_name),
            upstream: code.upstream,
        });
    }

    let third_party: Vec<&RustCrate> = crates
        .iter()
        .filter(|candidate| !metadata.workspace_members.contains(&candidate.package.id))
        .collect();
    for candidate in &third_party {
        let package = candidate.package;
        let dir = package
            .manifest_path
            .parent()
            .ok_or_else(|| anyhow!("{} has no manifest directory", package.name))?;
        let user = format!("{} {}", package.name, package.version);
        for file in crate_license_files(dir, package.license_file.as_deref())? {
            texts.add(&file, &user, &read_text(&dir.join(&file))?)?;
        }
    }

    let mut out = String::new();
    writeln!(out, "# Third-party notices for the Fluxer voice addon\n")?;
    writeln!(
        out,
        "This file lists the third-party software inside the native voice addon of the Fluxer desktop app (`@fluxer/fluxer-voice`, built from `fluxer_voice/desktop`) and reproduces each license. `cargo run -p fluxer-ci -- desktop-native-notices` writes it from `{THIRD_PARTY_DIR}/{TARBALLS_LOCK}`, the pinned source archives, the vendored sources and the Rust crates the addon links. Don't edit it by hand.\n"
    )?;
    writeln!(out, "## License of the addon\n")?;
    writeln!(
        out,
        "Fluxer is licensed under AGPL-3.0-or-later, and its source code is at https://github.com/fluxerapp/fluxer. The addon links FFmpeg and x264 statically. Both are licensed under GPL-2.0-or-later, which allows their use under version 3 of the GPL, and version 3 of the GPL allows combining them with AGPL-3.0 code. The addon as a whole is distributed under AGPL-3.0-or-later. As section 13 of both licenses states, the terms of GPL-3.0-or-later continue to apply to the FFmpeg and x264 parts of the addon, and every other library keeps the license reproduced for it below.\n"
    )?;
    if texts.contain_ijg_code() {
        writeln!(
            out,
            "FFmpeg contains code of the Independent JPEG Group's software, whose license asks executable distributions to say so: this software is based in part on the work of the Independent JPEG Group.\n"
        )?;
    }
    writeln!(out, "## Source archives\n")?;
    writeln!(
        out,
        "The exact source archive of every C library below is mirrored at the address in this table. The path of each address is the archive's SHA-256, and the archive at that address must match it. The scripts that build the libraries from these archives are in `{THIRD_PARTY_DIR}`.\n"
    )?;
    writeln!(out, "| Library | Version | Archive | SHA-256 | Mirror |")?;
    writeln!(out, "| --- | --- | --- | --- | --- |")?;
    for row in shipped {
        let spec = component_spec(&row.name)?;
        writeln!(
            out,
            "| {} | {} | `{}` | `{}` | {} |",
            spec.display,
            row.version,
            row.file,
            row.sha256,
            mirror_url(mirror_base, row)
        )?;
    }
    writeln!(out, "\n## C and C++ libraries\n")?;
    writeln!(
        out,
        "| Library | Version | License (SPDX) | License files | Linked on | Upstream |"
    )?;
    writeln!(out, "| --- | --- | --- | --- | --- | --- |")?;
    for row in shipped {
        let spec = component_spec(&row.name)?;
        let files: Vec<String> = spec
            .licenses
            .iter()
            .map(|source| match source {
                LicenseSource::File(path) | LicenseSource::LeadingComment(path) => {
                    format!("`{path}`")
                }
                LicenseSource::HeaderComments(dir) => format!("notices in `{dir}/*.h`"),
                LicenseSource::SourceNotices(dirs) => format!(
                    "own notices of source files in {}",
                    dirs.iter()
                        .map(|dir| format!("`{dir}`"))
                        .collect::<Vec<_>>()
                        .join(", ")
                ),
            })
            .collect();
        writeln!(
            out,
            "| {} | {} | {} | {} | {} | {} |",
            spec.display,
            row.version,
            row.spdx,
            files.join(", "),
            targets_label(&component_targets(&row.name)),
            row.upstream
        )?;
    }
    if !bundled.is_empty() {
        writeln!(out, "\n## Third-party code inside Rust crates\n")?;
        writeln!(
            out,
            "| Code | Version | License (SPDX) | Crate | Upstream |"
        )?;
        writeln!(out, "| --- | --- | --- | --- | --- |")?;
        for row in &bundled {
            writeln!(
                out,
                "| {} | {} | {} | {} | {} |",
                row.component, row.version, row.spdx, row.crate_label, row.upstream
            )?;
        }
    }
    writeln!(out, "\n## Rust crates\n")?;
    writeln!(
        out,
        "| Crate | Version | License (SPDX) | Source | Linked on |"
    )?;
    writeln!(out, "| --- | --- | --- | --- | --- |")?;
    for candidate in &third_party {
        let package = candidate.package;
        let license = match (&package.license, &package.license_file) {
            (Some(license), _) => license.clone(),
            (None, Some(file)) => format!("see `{file}`"),
            (None, None) => bail!("{} {} declares no license", package.name, package.version),
        };
        writeln!(
            out,
            "| `{}` | {} | {} | {} | {} |",
            package.name,
            package.version,
            markdown_cell(&license),
            crate_source_label(&inputs.repo, package),
            targets_label(&candidate.targets)
        )?;
    }
    writeln!(out, "\n## License texts\n")?;
    writeln!(
        out,
        "Each text below is reproduced from the source listed with it. A crate that is not listed under any text publishes no license file, and its license is the SPDX expression in the table above.\n"
    )?;
    for (title, users, body) in &texts.groups {
        let fence = fence_for(body);
        let first = users.iter().next().map_or("", String::as_str);
        writeln!(out, "### {first}: {title}\n")?;
        writeln!(
            out,
            "Used by {}.\n",
            users.iter().cloned().collect::<Vec<_>>().join(", ")
        )?;
        writeln!(out, "{fence}text\n{body}\n{fence}\n")?;
    }
    Ok(format!("{}\n", out.trim_end()))
}

fn repo_root() -> Result<PathBuf> {
    resolve_repo_root(
        env_path("WORKDIR").map(|value| workdir_path(&value.to_string_lossy())),
        env::current_dir().ok(),
        env_path("GITHUB_WORKSPACE"),
    )
}

fn env_path(name: &str) -> Option<PathBuf> {
    env::var_os(name)
        .filter(|value| !value.is_empty())
        .map(PathBuf::from)
}

fn holds_third_party_lock(root: &Path) -> bool {
    root.join(THIRD_PARTY_DIR).join(TARBALLS_LOCK).is_file()
}

fn resolve_repo_root(
    workdir: Option<PathBuf>,
    cwd: Option<PathBuf>,
    workspace: Option<PathBuf>,
) -> Result<PathBuf> {
    if let Some(root) = workdir {
        ensure!(
            holds_third_party_lock(&root),
            "WORKDIR is {}, which has no {THIRD_PARTY_DIR}/{TARBALLS_LOCK}",
            root.display()
        );
        return Ok(root);
    }
    let candidates: Vec<PathBuf> = cwd.into_iter().chain(workspace).collect();
    if let Some(root) = candidates.iter().find(|root| holds_third_party_lock(root)) {
        return Ok(root.clone());
    }
    bail!(
        "run desktop-native-notices from the repository root or set WORKDIR to it, none of [{}] has {THIRD_PARTY_DIR}/{TARBALLS_LOCK}",
        candidates
            .iter()
            .map(|root| root.display().to_string())
            .collect::<Vec<_>>()
            .join(", ")
    )
}

pub async fn run(args: DesktopNativeNoticesArgs) -> Result<()> {
    let repo = repo_root()?;
    let inputs = Inputs::read(&repo)?;
    let shipped = shipped_rows(&inputs.rows)?;
    verify_build_script(&inputs.script, &shipped)?;
    verify_built_targets(&inputs)?;
    if args.check_mirror {
        return check_mirror(&shipped, &args.mirror_base).await;
    }
    let rendered = render(&inputs, &shipped, &args.mirror_base).await?;
    let path = repo.join(NOTICES_PATH);
    if args.check {
        let current = read_text(&path)?;
        ensure!(
            current == rendered,
            "{NOTICES_PATH} is out of date, run cargo run -p fluxer-ci -- desktop-native-notices"
        );
        println!("[desktop-native-notices] {NOTICES_PATH} is up to date");
        return Ok(());
    }
    fs::write(&path, &rendered).with_context(|| format!("Failed to write {}", path.display()))?;
    println!("[desktop-native-notices] wrote {NOTICES_PATH}");
    Ok(())
}
