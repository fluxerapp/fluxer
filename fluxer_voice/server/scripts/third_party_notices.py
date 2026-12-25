# SPDX-License-Identifier: AGPL-3.0-or-later

import argparse
import json
import operator
import re
import subprocess
import sys
from pathlib import Path

ROOT_PACKAGE = "fluxer-voice-server"
OWN_LICENSE = "AGPL-3.0-or-later"
DAVE_PACKAGE = "fluxer-voice-dave"
REPO_ROOT = Path(__file__).resolve().parents[3]
KEPT_LICENSES = Path(__file__).resolve().parent / "licenses"
DAVE_THIRD_PARTY = REPO_ROOT / "fluxer_voice" / "dave" / "third-party"
DAVE_LICENSE_FILES = (
    "NOTICE",
    "libdave/LICENSE",
    "mlspp/LICENSE",
    "nlohmann_json/LICENSE.MIT",
)
LICENSE_PREFIXES = ("license", "licence", "copying")
NOTICE_PREFIXES = ("notice",)
FORBIDDEN = re.compile(r"x264|x265|libavcodec|ffmpeg", re.IGNORECASE)
RULE = "=" * 80


def host_target():
    output = subprocess.run(
        ["rustc", "-vV"], check=True, capture_output=True, text=True
    ).stdout
    for line in output.splitlines():
        if line.startswith("host: "):
            return line.removeprefix("host: ").strip()
    raise SystemExit("rustc -vV printed no host line")


def cargo_metadata(target):
    command = [
        "cargo",
        "metadata",
        "--format-version",
        "1",
        "--locked",
        "--filter-platform",
        target,
        "--manifest-path",
        str(REPO_ROOT / "Cargo.toml"),
    ]
    return json.loads(
        subprocess.run(command, check=True, capture_output=True, text=True).stdout
    )


def normal_closure(metadata):
    packages = {package["id"]: package for package in metadata["packages"]}
    nodes = {node["id"]: node for node in metadata["resolve"]["nodes"]}
    roots = [
        package["id"]
        for package in metadata["packages"]
        if package["name"] == ROOT_PACKAGE and package["source"] is None
    ]
    if len(roots) != 1:
        raise SystemExit(f"expected one workspace package {ROOT_PACKAGE}, found {len(roots)}")
    seen = set()
    pending = list(roots)
    while pending:
        package_id = pending.pop()
        if package_id in seen:
            continue
        seen.add(package_id)
        for dep in nodes[package_id]["deps"]:
            if any(kind["kind"] is None for kind in dep["dep_kinds"]):
                pending.append(dep["pkg"])
    return sorted(
        (packages[package_id] for package_id in seen),
        key=lambda package: (package["name"], package["version"]),
    )


def files_in(directory, prefixes):
    if not directory.is_dir():
        return set()
    return {
        path
        for path in directory.iterdir()
        if path.is_file() and path.name.lower().startswith(prefixes)
    }


def license_files(package, kept_licenses):
    package_dir = Path(package["manifest_path"]).parent
    licences = files_in(package_dir, LICENSE_PREFIXES)
    notices = files_in(package_dir, NOTICE_PREFIXES)
    if package.get("license_file"):
        named = package_dir / package["license_file"]
        if named.is_file():
            licences.add(named)
            notices.discard(named)
    if not licences:
        kept_dir = kept_licenses / f"{package['name']}-{package['version']}"
        licences = files_in(kept_dir, LICENSE_PREFIXES)
        notices |= files_in(kept_dir, NOTICE_PREFIXES)
    by_name = operator.attrgetter("name")
    return sorted(licences, key=by_name), sorted(notices, key=by_name)


def read_text(path):
    return path.read_text(encoding="utf-8", errors="replace").rstrip() + "\n"


def crate_section(package, files):
    lines = [
        RULE,
        f"{package['name']} {package['version']}",
        RULE,
        f"  License: {package.get('license') or 'not declared'}",
    ]
    if package["source"] is None:
        lines.append("  Source:  this repository, https://github.com/fluxerapp/fluxer")
        if files and package.get("license") == OWN_LICENSE:
            lines.append("  Bundles: third-party code under the licences below")
    else:
        lines.append(f"  Source:  {package.get('repository') or package['source']}")
    text = "\n".join(lines) + "\n"
    for path in files:
        text += f"\n--- {path.name} ---\n\n{read_text(path)}"
    return text


def display_path(path):
    resolved = path.resolve()
    if resolved.is_relative_to(REPO_ROOT):
        return str(resolved.relative_to(REPO_ROOT))
    return str(path)


def file_section(title, paths):
    text = f"{RULE}\n{title}\n{RULE}\n"
    for path in paths:
        text += f"\n--- {display_path(path)} ---\n\n{read_text(path)}"
    return text


def forbidden_names(packages, vendored_texts):
    hits = [package["name"] for package in packages if FORBIDDEN.search(package["name"])]
    hits += [name for name, text in vendored_texts if FORBIDDEN.search(text)]
    return hits


def main():
    parser = argparse.ArgumentParser(
        description="Write THIRD-PARTY-NOTICES for the fluxer-voice binary."
    )
    parser.add_argument("--out", required=True, type=Path)
    parser.add_argument("--target", help="Rust target triple, the host by default")
    parser.add_argument(
        "--metadata",
        type=Path,
        help="Read cargo metadata JSON from this file instead of running cargo",
    )
    parser.add_argument(
        "--kept-licenses",
        type=Path,
        default=KEPT_LICENSES,
        help="Directory of upstream licence texts for crates that ship none, as <name>-<version>/",
    )
    parser.add_argument(
        "--openssl-license",
        action="append",
        default=[],
        type=Path,
        help="OpenSSL licence file of the linked build, repeatable",
    )
    parser.add_argument(
        "--libstdcxx-license",
        action="append",
        default=[],
        type=Path,
        help="libstdc++ licence file with the GCC Runtime Library Exception, repeatable",
    )
    args = parser.parse_args()

    if args.metadata:
        metadata = json.loads(args.metadata.read_text(encoding="utf-8"))
    else:
        metadata = cargo_metadata(args.target or host_target())
    packages = normal_closure(metadata)
    links_dave = any(
        package["name"] == DAVE_PACKAGE and package["source"] is None
        for package in packages
    )

    vendored = []
    if links_dave:
        if not args.openssl_license or not args.libstdcxx_license:
            raise SystemExit(
                f"{DAVE_PACKAGE} is in the tree, so --openssl-license and --libstdcxx-license are required"
            )
        dave_paths = [DAVE_THIRD_PARTY / name for name in DAVE_LICENSE_FILES]
        vendored = [(display_path(path), read_text(path)) for path in dave_paths]

    hits = forbidden_names(packages, vendored)
    if hits:
        print(
            "fluxer-voice must not ship x264, x265, libavcodec or FFmpeg, found: "
            + ", ".join(sorted(set(hits))),
            file=sys.stderr,
        )
        return 1

    sections = [
        "THIRD-PARTY NOTICES for fluxer-voice\n\n"
        "fluxer-voice is AGPL-3.0-or-later. It contains the Rust crates listed below,\n"
        "each under its own licence.\n"
    ]
    crate_licences = {
        package["id"]: license_files(package, args.kept_licenses)
        for package in packages
        if package["source"] is not None
    }
    missing = [
        f"{package['name']} {package['version']}"
        for package in packages
        if package["source"] is not None and not crate_licences[package["id"]][0]
    ]
    if missing:
        print(
            "these crates ship no licence text and none is kept under "
            f"{display_path(args.kept_licenses)}/<name>-<version>/: " + ", ".join(missing),
            file=sys.stderr,
        )
        return 1
    crate_files = {
        package_id: licences + notices
        for package_id, (licences, notices) in crate_licences.items()
    }
    crate_files |= {
        package["id"]: sorted(
            files_in(Path(package["manifest_path"]).parent, LICENSE_PREFIXES),
            key=operator.attrgetter("name"),
        )
        for package in packages
        if package["source"] is None
    }
    sections += [
        crate_section(package, crate_files.get(package["id"], [])) for package in packages
    ]
    if links_dave:
        sections.append(
            file_section(
                "libdave, mlspp, MPark.Variant and nlohmann/json (vendored C++, statically linked)",
                dave_paths,
            )
        )
        sections.append(
            file_section(
                "OpenSSL libcrypto (Apache-2.0, statically linked)", args.openssl_license
            )
        )
        sections.append(
            file_section(
                "libstdc++ (GPL-3.0 with the GCC Runtime Library Exception 3.1, statically linked)",
                args.libstdcxx_license,
            )
        )
    args.out.write_text("\n".join(sections), encoding="utf-8")
    return 0


if __name__ == "__main__":
    sys.exit(main())
