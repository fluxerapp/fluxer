#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

here="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo="$(cd "$here/../.." && pwd)"

RUST_PARTS=(server media-proxy)
if [ "${FLUXER_DIST_VOICE:-0}" = 1 ]; then
    RUST_PARTS+=(voice)
fi
declare -A RUST_CRATE=(
    [server]=fluxer-server
    [media-proxy]=fluxer-media-proxy
    [voice]=fluxer-voice-server
)
declare -A RUST_BIN=(
    [server]=fluxer-server
    [media-proxy]=fluxer-media-proxy
    [voice]=fluxer-voice
)
ALL_PARTS=(fluxerd "${RUST_PARTS[@]}" gateway api app valkey thirdparty share)
STATIC_ENTRIES=(avatars badges desktop email emoji web LICENSE THIRD_PARTY_LICENSES.md)
TOP_LEVEL=(bin lib gateway api app share tsconfigs)

log() { printf '==> %s\n' "$*" >&2; }

die() {
    printf 'build.sh: %s\n' "$*" >&2
    exit 1
}

usage() {
    cat >&2 <<EOF
usage: build.sh [--only part,...] [--into dist-dir] [--no-pack] <out-dir>

parts: ${ALL_PARTS[*]} rust
--into rebuilds the chosen parts inside an existing unpacked dist directory.
Without --into the dist directory is <out-dir>/fluxer-linux-<arch>, rebuilt from scratch.
The tarball fluxer-<version>-linux-<arch>.tar.zst and SHA256SUMS are written to <out-dir>.

environment: BUILD_VERSION, PROFILE (release or release-fast), FLUXER_TOOLCHAIN,
FLUXER_NATIVE_PREFIX, PNPM_STORE_DIR, JOBS or CARGO_BUILD_JOBS, ZSTD_LEVEL,
FLUXER_DIST_VOICE=1 to add the voice part (fluxer-voice and its notices)
EOF
    exit 64
}

need() {
    local tool
    for tool in "$@"; do
        command -v "$tool" >/dev/null 2>&1 || die "$tool is required but is not on PATH"
    done
}

only=""
into=""
pack=1
while [ "$#" -gt 0 ]; do
    case "$1" in
    --only)
        only="${2:?--only needs a list of parts}"
        shift 2
        ;;
    --only=*)
        only="${1#*=}"
        shift
        ;;
    --into)
        into="${2:?--into needs a directory}"
        shift 2
        ;;
    --into=*)
        into="${1#*=}"
        shift
        ;;
    --no-pack)
        pack=0
        shift
        ;;
    -h | --help)
        usage
        ;;
    -*)
        die "unknown option $1"
        ;;
    *)
        break
        ;;
    esac
done
[ "$#" -eq 1 ] || usage

declare -A want=()
if [ -z "$only" ]; then
    for part in "${ALL_PARTS[@]}"; do want[$part]=1; done
else
    IFS=, read -ra requested <<<"$only"
    for part in "${requested[@]}"; do
        if [ "$part" = rust ]; then
            for p in "${RUST_PARTS[@]}"; do want[$p]=1; done
            continue
        fi
        [[ " ${ALL_PARTS[*]} " == *" $part "* ]] || die "unknown part $part, expected one of: ${ALL_PARTS[*]} rust"
        want[$part]=1
    done
fi

selected() {
    local part
    for part in "$@"; do
        [ -z "${want[$part]:-}" ] || return 0
    done
    return 1
}

[ "$(uname -s)" = Linux ] || die "build.sh builds Linux releases only"
case "$(uname -m)" in
x86_64 | amd64) arch=amd64 ;;
aarch64 | arm64) arch=arm64 ;;
*) die "unsupported architecture $(uname -m)" ;;
esac

profile="${PROFILE:-release}"
case "$profile" in
dev | test | bench) die "PROFILE=$profile is not a release profile" ;;
esac
target_dir="$repo/target/$profile"

if [ -n "${FLUXER_TOOLCHAIN:-}" ]; then
    [ -d "$FLUXER_TOOLCHAIN/bin" ] || die "no toolchain in $FLUXER_TOOLCHAIN, run make toolchain first"
    export RUSTUP_HOME="$FLUXER_TOOLCHAIN/rustup" CARGO_HOME="$FLUXER_TOOLCHAIN/cargo"
    export PATH="$FLUXER_TOOLCHAIN/bin:$CARGO_HOME/bin:$PATH"
fi
native="${FLUXER_NATIVE_PREFIX:-}"
export CARGO_INCREMENTAL=0 ELECTRON_SKIP_BINARY_DOWNLOAD=1
export JOBS="${JOBS:-${CARGO_BUILD_JOBS:-$(nproc)}}"
store_args=()
[ -z "${PNPM_STORE_DIR:-}" ] || store_args=(--store-dir "$PNPM_STORE_DIR")

mkdir -p "$1"
out="$(cd "$1" && pwd)"
if [ -n "$into" ]; then
    [ -d "$into" ] || die "$into is not an unpacked dist directory"
    dist="$(cd "$into" && pwd)"
else
    dist="$out/fluxer-linux-$arch"
    rm -rf "$dist"
    mkdir -p "$dist"
fi

version="${BUILD_VERSION:-}"
if [ -z "$version" ] && [ -f "$dist/share/VERSION" ]; then
    version="$(cat "$dist/share/VERSION")"
fi
if [ -z "$version" ]; then
    read -r year monthday hms < <(date -u '+%Y %-m%d %H%M%S')
    version="$year.$monthday.$((10#$hms))"
fi
[[ "$version" =~ ^[0-9A-Za-z][0-9A-Za-z._+~-]*$ ]] || die "version $version is not usable in a file name"
if [ -n "$into" ] && [ -f "$dist/share/VERSION" ] && ! selected app; then
    built="$(cat "$dist/share/VERSION")"
    [ "$version" = "$built" ] || die "$dist holds release $built and its app bundle has that version, add app to --only to build $version"
fi
export BUILD_VERSION="$version"

run() {
    local name="$1" start=$SECONDS
    shift
    log "$name"
    "$@"
    log "$name done in $((SECONDS - start))s"
}

build_ci() {
    need cargo
    (cd "$repo" && cargo build --profile "$profile" --locked -p fluxer-ci --no-default-features)
    export FLUXER_CI_BIN="$target_dir/fluxer-ci"
}

pnpm_install() {
    need node pnpm
    (cd "$repo" && pnpm install --frozen-lockfile --config.confirm-modules-purge=false "${store_args[@]}")
}

require_native() {
    [ -n "$native" ] || die "set FLUXER_NATIVE_PREFIX to the install-native-deps.sh prefix"
    [ -f "$native/lib/pkgconfig/libheif.pc" ] || die "no libheif in $native, run make native-deps first"
    need pkg-config
    local prefix
    prefix="$(PKG_CONFIG_PATH="$native/lib/pkgconfig" pkg-config --variable=prefix libheif)"
    [ "$prefix" = "$native" ] || die "libheif resolves to $prefix instead of $native"
}

check_admin_assets() {
    local out_dir
    for out_dir in "$target_dir"/build/fluxer_admin/*/out/static; do
        [ -s "$out_dir/app.css" ] || continue
        [ "$(find "$out_dir/fonts" -maxdepth 1 -name '*.woff2' | wc -l)" -eq 16 ] || continue
        compgen -G "$out_dir/fonts/fonts.*.css" >/dev/null || continue
        return 0
    done
    die "fluxer_admin was built without its Tailwind CSS or its 16 bundled fonts"
}

build_rust() {
    local part pkgs=()
    for part in "${RUST_PARTS[@]}"; do
        [ "$part" != voice ] || continue
        selected "$part" && pkgs+=(-p "${RUST_CRATE[$part]}")
    done
    need cargo
    if selected media-proxy; then
        require_native
        (cd "$repo" && PKG_CONFIG_PATH="$native/lib/pkgconfig:$native/lib64/pkgconfig${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}" \
            LD_LIBRARY_PATH="$native/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}" \
            cargo build --profile "$profile" --locked "${pkgs[@]}")
    elif [ "${#pkgs[@]}" -gt 0 ]; then
        (cd "$repo" && cargo build --profile "$profile" --locked "${pkgs[@]}")
    fi
    if selected voice; then
        build_voice
    fi
    for part in "${RUST_PARTS[@]}"; do
        selected "$part" || continue
        install -D -m 0755 "$target_dir/${RUST_BIN[$part]}" "$dist/bin/fluxer-$part"
    done
    if selected server; then
        check_admin_assets
    fi
    if selected media-proxy; then
        rm -rf "${dist:?}/lib"
    fi
}

build_voice() {
    need cargo rustc readelf dpkg-query python3
    local openssl="${FLUXER_TOOLCHAIN:-}/openssl" cc="${CC:-cc}" host linker stdcxx pkg needed notices="$dist/share/LICENSES/fluxer-voice"
    [ -n "${FLUXER_TOOLCHAIN:-}" ] && [ -f "$openssl/lib/libcrypto.a" ] && [ -f "$openssl/LICENSE.txt" ] \
        || die "the voice part links the toolchain's static OpenSSL, set FLUXER_TOOLCHAIN and run make toolchain first"
    host="$(rustc -vV | sed -n 's/^host: //p')"
    linker="CARGO_TARGET_$(printf '%s' "$host" | tr 'a-z-' 'A-Z_')_LINKER"
    (cd "$repo" && env "$linker=$cc" OPENSSL_ROOT_DIR="$openssl" FLUXER_VOICE_DAVE_STATIC=1 \
        cargo build --profile "$profile" --locked -p "${RUST_CRATE[voice]}")
    needed="$(readelf -W -d "$target_dir/${RUST_BIN[voice]}" | sed -n 's/.*(NEEDED).*\[\(.*\)\]/\1/p')"
    if grep -E '^(libssl|libcrypto|libstdc\+\+)' <<<"$needed"; then
        die "${RUST_BIN[voice]} must link libdave, OpenSSL and libstdc++ statically"
    fi
    stdcxx="$(realpath "$("$cc" -print-file-name=libstdc++.a)")"
    [ -f "$stdcxx" ] || die "$cc has no libstdc++.a"
    pkg="$(dpkg-query -S "$stdcxx" | cut -d: -f1)"
    [ -f "/usr/share/doc/$pkg/copyright" ] || die "$stdcxx comes from $pkg, which has no /usr/share/doc/$pkg/copyright"
    rm -rf "$notices"
    mkdir -p "$notices"
    python3 -I "$repo/fluxer_voice/server/scripts/third_party_notices.py" --target "$host" \
        --out "$notices/THIRD-PARTY-NOTICES" \
        --openssl-license "$openssl/LICENSE.txt" \
        --libstdcxx-license "/usr/share/doc/$pkg/copyright"
}

build_gateway() {
    need gleam erl escript cargo strip
    local src="$repo/fluxer_gateway" gw="$dist/gateway" nif_target="$repo/target/gateway" shipment erts bundled apps listed app tool modules=()
    (cd "$src/rust" && CARGO_TARGET_DIR="$nif_target" cargo build --locked --release -p gateway_nif)
    (cd "$src" && gleam export erlang-shipment)
    shipment="$src/build/erlang-shipment"
    [ -d "$shipment/fluxer_gateway/ebin" ] || die "gleam export erlang-shipment did not produce $shipment/fluxer_gateway"
    erts="$(erl -noshell -eval 'io:put_chars([code:root_dir(), "/erts-", erlang:system_info(version)]), halt().')"
    [ -x "$erts/bin/beam.smp" ] || die "no ERTS at $erts to bundle with the gateway"
    rm -rf "$gw"
    mkdir -p "$gw/bin" "$gw/config" "$gw/lib" "$gw/packages"
    cp -a "$shipment"/*/ "$gw/packages/"
    find "$gw/packages" -type f ! -name '*.beam' ! -name '*.app' -delete
    find "$gw/packages" -depth -type d -empty -delete
    install -D -m 0755 "$nif_target/release/libgateway_nif.so" "$gw/packages/fluxer_gateway/priv/gateway_nif.so"
    strip --strip-unneeded "$gw/packages/fluxer_gateway/priv/gateway_nif.so"
    erl -noshell -eval '{ok, _} = beam_lib:strip_files(filelib:wildcard(hd(init:get_plain_arguments()) ++ "/*/ebin/*.beam")), halt().' \
        -extra "$gw/packages"
    apps="$("$here/gateway/otp_apps.escript" apps "$gw/packages")"
    listed="$("$here/gateway/otp_apps.escript" modules "$gw/packages")"
    mapfile -t modules <<<"$listed"
    while IFS= read -r app; do
        mkdir -p "$gw/lib/${app##*/}"
        cp -a "$app/ebin" "$gw/lib/${app##*/}/"
        [ ! -d "$app/priv" ] || cp -a "$app/priv" "$gw/lib/${app##*/}/"
    done <<<"$apps"
    bundled="$gw/${erts##*/}"
    for tool in beam.smp erlexec erl_child_setup inet_gethost; do
        install -D -m 0755 "$erts/bin/$tool" "$bundled/bin/$tool"
    done
    strip --strip-debug "$bundled/bin/beam.smp"
    install -m 0644 "${erts%/*}/bin/start.boot" "$gw/bin/start.boot"
    install -m 0644 "$here/gateway/vm.args" "$gw/config/vm.args"
    install -m 0644 "$here/gateway/sys.config" "$gw/config/sys.config"
    install -m 0644 "$here/gateway/inetrc" "$gw/config/inetrc"
    install -m 0755 "$here/gateway/fluxer_gateway.sh" "$gw/bin/fluxer_gateway"
    ROOTDIR="$gw" BINDIR="$bundled/bin" EMU=beam PROGNAME=erl "$bundled/bin/erlexec" -noshell -pa "$gw"/packages/*/ebin -eval '
        Mods = [list_to_atom(M) || M <- init:get_plain_arguments()],
        case [M || M <- Mods, code:ensure_loaded(M) =/= {module, M}] of
            [] -> halt(0);
            Missing -> io:format(standard_error, "the bundled gateway cannot load ~p~n", [Missing]), halt(1)
        end.' -extra "${modules[@]}" || die "the gateway bundle cannot load every module it calls"
}

build_api() {
    need node pnpm
    local node_bin
    (cd "$repo" && pnpm --filter fluxer_api run build)
    rm -rf "$dist/api" "$dist/tsconfigs"
    (cd "$repo" && pnpm deploy --legacy --filter=fluxer_api --prod --config.allow-unused-patches=true "${store_args[@]}" "$dist/api")
    rm -rf "$dist/api/pkgs" "$dist/api/dist" "$dist/api/bin"
    cp -a "$repo/fluxer_api/dist" "$dist/api/dist"
    cp -a "$repo/fluxer_api/bin" "$dist/api/bin"
    cp -a "$repo/tsconfigs" "$dist/tsconfigs"
    remove_escaping_links "$dist/api"
    node_bin="$(readlink -f "$(command -v node)")"
    install -D -m 0755 "$node_bin" "$dist/bin/node"
    install -D -m 0644 "$(dirname "$(dirname "$node_bin")")/LICENSE" "$dist/share/LICENSES/node/LICENSE"
}

escaping_links() {
    local link target root
    root="$(realpath "$dist")"
    while IFS= read -r link; do
        target="$(realpath -m "$link")"
        [[ "$target" == "$root"/* ]] || printf '%s\n' "$link"
    done < <(find "$@" -type l)
}

remove_escaping_links() {
    local link
    while IFS= read -r link; do
        log "removing $link, it points at $(readlink "$link") outside the dist"
        rm "$link"
    done < <(escaping_links "$1")
}

build_app() {
    need node pnpm brotli
    local static="$dist/app/static" entry
    (cd "$repo" && FLUXER_SELF_HOSTED=true PUBLIC_ASSET_BASE_URL="" BUNDLE_LOCAL_ASSETS=true pnpm --filter fluxer_app build)
    rm -rf "$dist/app"
    mkdir -p "$dist/app"
    cp -a "$repo/fluxer_app/dist" "$static"
    "$repo/fluxer_app_proxy/scripts/precompress_assets.sh" "$static"
    for entry in "${STATIC_ENTRIES[@]}"; do
        [ ! -e "$static/$entry" ] || die "the app build already has $entry, refusing to overwrite it with fluxer_static/$entry"
        cp -a "$repo/fluxer_static/$entry" "$static/$entry"
    done
    "$repo/fluxer_static/fetch-spellcheck-dictionaries.sh" "$static/desktop/spellcheck/dictionaries"
}

build_valkey() {
    need make cc
    "$here/valkey.sh" "$dist"
}

build_thirdparty() {
    need curl sha256sum
    "$here/fetch-thirdparty.sh" install "$arch" "$dist"
}

build_fluxerd() {
    need go
    local licenses="$dist/share/LICENSES/fluxerd" module dir file
    (cd "$repo/fluxer_native" && CGO_ENABLED=0 GOTOOLCHAIN=local go build -trimpath -ldflags='-s -w' -o "$dist/bin/fluxerd" ./cmd/fluxerd)
    mkdir -p "$dist/share"
    "$dist/bin/fluxerd" print-env --catalog --json >"$dist/share/settings.json"
    rm -rf "$licenses"
    install -D -m 0644 "$(go env GOROOT)/LICENSE" "$licenses/go/LICENSE"
    while read -r module dir; do
        [ "$dir" != "$repo/fluxer_native" ] || continue
        while IFS= read -r file; do
            install -D -m 0644 "$file" "$licenses/$module/$(basename "$file")"
        done < <(find "$dir" -maxdepth 1 -type f \( -iname 'LICENSE*' -o -iname 'COPYING*' -o -iname 'NOTICE*' \))
    done < <(cd "$repo/fluxer_native" && GOTOOLCHAIN=local go list -deps -f '{{with .Module}}{{.Path}} {{.Dir}}{{end}}' ./cmd/fluxerd | sort -u | sed '/^$/d')
}

bundle_libs() {
    need ldd readelf patchelf python3
    LD_LIBRARY_PATH="$dist/lib${native:+:$native/lib}" python3 "$here/elf.py" bundle "$dist"
}

build_share() {
    install -D -m 0644 "$repo/packaging/runtime-packages" "$dist/share/runtime-packages"
    install -D -m 0644 "$repo/packaging/fonts.conf" "$dist/share/fonts.conf"
    install -D -m 0644 /dev/null "$dist/share/gdk-pixbuf-loaders.cache"
    install -d -m 0755 "$dist/share/gio-modules"
    install -D -m 0644 "$repo/packaging/systemd/fluxerd.service" "$dist/share/systemd/fluxerd.service"
    install -D -m 0644 "$repo/LICENSE" "$dist/share/LICENSES/fluxer/LICENSE"
}

verify_layout() {
    local path missing=()
    local required=(
        bin/fluxerd bin/node bin/valkey-server bin/valkey-cli bin/weed bin/meilisearch bin/livekit-server
        lib/libheif.so.1
        gateway/bin/fluxer_gateway gateway/bin/start.boot gateway/config/vm.args gateway/config/sys.config gateway/config/inetrc
        gateway/packages/fluxer_gateway/ebin gateway/packages/fluxer_gateway/priv/gateway_nif.so
        api/package.json api/node_modules api/dist/AppEntrypoint.js api/bin
        app/static/index.html app/static/avatars app/static/web
        share/runtime-packages share/fonts.conf share/gdk-pixbuf-loaders.cache share/gio-modules share/systemd/fluxerd.service share/settings.json share/LICENSES/fluxer/LICENSE
        tsconfigs
    )
    for part in "${RUST_PARTS[@]}"; do
        required+=("bin/fluxer-$part")
    done
    if [[ " ${RUST_PARTS[*]} " == *" voice "* ]]; then
        required+=(share/LICENSES/fluxer-voice/THIRD-PARTY-NOTICES)
    fi
    for path in "${required[@]}"; do
        [ -e "$dist/$path" ] || missing+=("$path")
    done
    compgen -G "$dist/gateway/erts-*/bin/beam.smp" >/dev/null || missing+=("gateway/erts-*/bin/beam.smp")
    [ "${#missing[@]}" -eq 0 ] || die "$dist is incomplete, missing: ${missing[*]}"
    missing=()
    while IFS= read -r path; do missing+=("${path#"$dist"/}"); done < <(escaping_links "${TOP_LEVEL[@]/#/$dist/}")
    [ "${#missing[@]}" -eq 0 ] || die "these links point outside $dist, installers refuse them: ${missing[*]}"
    python3 "$here/elf.py" check "$dist"
}

pack() {
    need tar zstd sha256sum
    local name="fluxer-$version-linux-$arch.tar.zst"
    printf '%s\n' "$version" >"$dist/share/VERSION"
    verify_layout
    tar -C "$dist" --sort=name --owner=0 --group=0 --numeric-owner \
        --use-compress-program "zstd -T0 -${ZSTD_LEVEL:-10}" \
        -cf "$out/$name.part" "${TOP_LEVEL[@]}"
    mv "$out/$name.part" "$out/$name"
    (cd "$out" && sha256sum fluxer-*-linux-*.tar.zst >SHA256SUMS.part && mv SHA256SUMS.part SHA256SUMS)
    log "wrote $out/$name ($(du -h "$out/$name" | cut -f1))"
}

log "building fluxer $version for linux/$arch with profile $profile into $dist"
if selected app; then run "fluxer-ci" build_ci; fi
if selected api app server; then run "pnpm install" pnpm_install; fi
if selected "${RUST_PARTS[@]}"; then run "rust services" build_rust; fi
if selected gateway; then run "gateway" build_gateway; fi
if selected app; then run "app" build_app; fi
if selected api; then run "api" build_api; fi
if selected valkey; then run "valkey" build_valkey; fi
if selected thirdparty; then run "third-party binaries" build_thirdparty; fi
if selected fluxerd; then run "fluxerd" build_fluxerd; fi
if selected share; then run "share" build_share; fi
run "shared libraries" bundle_libs
if [ "$pack" = 1 ]; then run "tarball" pack; fi
