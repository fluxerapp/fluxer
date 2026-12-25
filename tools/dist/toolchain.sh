#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

RUST_VERSION=1.100.1
RUSTUP_VERSION=1.29.3
WASM_BINDGEN_VERSION=0.2.130
NODE_VERSION=26.15.1
PNPM_VERSION=11.27.0
OTP_VERSION=29.1.3
OTP_SHA256=44d8ee7f0964537ddb328fe2f6307d3338c3fdd1b2826938d490907771ba70d2
GLEAM_VERSION=1.19.2
OPENSSL_VERSION=3.5.9
OPENSSL_SHA256=603f5602e2eef00d77fbd429d34dcd5822bb301757a1bc9cdb24c670f1eb859a
GO_VERSION=1.27.3

APT_PACKAGES=(
    build-essential gcc-12 g++-12 pkg-config cmake meson ninja-build nasm yasm git curl ca-certificates xz-utils bzip2 zstd
    python3 brotli clang llvm patchelf perl libncurses-dev
    libssl-dev zlib1g-dev libbz2-dev liblzma-dev
    libwebp-dev liblcms2-dev libyuv-dev libde265-dev libaom-dev libbrotli-dev
    libglib2.0-dev libexpat1-dev libjpeg-dev libpng-dev libgif-dev libexif-dev libtiff-dev librsvg2-dev libimagequant-dev
)

log() { printf '==> %s\n' "$*" >&2; }

die() {
    printf 'toolchain.sh: %s\n' "$*" >&2
    exit 1
}

[ "$#" -eq 1 ] || {
    printf 'usage: toolchain.sh <prefix>\n' >&2
    exit 64
}
[ "$(uname -s)" = Linux ] || die "toolchain.sh installs Linux toolchains only"
[ "$(. /etc/os-release && echo "$ID $VERSION_ID")" = "ubuntu 22.04" ] \
    || die "the release tarball builds on Ubuntu 22.04, so it runs on every supported release. Build it with docker buildx build -f packaging/monolith/Dockerfile --target export --output dist . instead"

case "$(uname -m)" in
x86_64 | amd64)
    RUST_TRIPLE=x86_64-unknown-linux-gnu
    RUSTUP_SHA256=b1c8cb14e30889e7e2999e6b69e62d9e9b9ffc0f4df8180564d306d9680e6c55
    NODE_ARCH=x64
    NODE_SHA256=382e7f8a496c242fcfa2063d23d7904cb5b0629a6cb059e26548f047511e41ae
    GO_ARCH=amd64
    GO_SHA256=65efbc80fdc1fa2cd2631cad5b481777a68e8725f34e89f50fc6ac714e379b40
    GLEAM_ARCH=x86_64
    GLEAM_SHA256=2ba2afb66ca9f6dcc01a4a6e9169b6942963bad6483bec9571ddc078cfe6f41f
    ;;
aarch64 | arm64)
    RUST_TRIPLE=aarch64-unknown-linux-gnu
    RUSTUP_SHA256=9f608c142e0e38a78957d0661ba1dfaf0b6fb37184cfaa4b9a0aa57af6184282
    NODE_ARCH=arm64
    NODE_SHA256=47740c479c839dec174bfffccda8207540211c4d33031759fa168472f2fa6420
    GO_ARCH=arm64
    GO_SHA256=a06e99309dbcbdca1a8ccd2282c3ee146e55930886e26b4f1193269587165f49
    GLEAM_ARCH=aarch64
    GLEAM_SHA256=d1d1a9d53f6b317c0563a4806873c8ccace54291ead023373728af379402d4f1
    ;;
*)
    die "unsupported architecture $(uname -m)"
    ;;
esac

mkdir -p "$1"
PREFIX="$(cd "$1" && pwd)"
JOBS="${JOBS:-$(nproc)}"
export RUSTUP_HOME="$PREFIX/rustup" CARGO_HOME="$PREFIX/cargo"
export PATH="$PREFIX/bin:$CARGO_HOME/bin:$PATH"

work="$(mktemp -d "$PREFIX/.work.XXXXXX")"
trap 'rm -rf "$work"' EXIT

fetch() {
    local url="$1" sha="$2" dest actual
    dest="$work/$(basename "$url")"
    log "downloading $url"
    curl -fsSL --retry 3 --retry-delay 2 -o "$dest" "$url"
    actual="$(sha256sum "$dest" | cut -d' ' -f1)"
    [ "$actual" = "$sha" ] || die "sha256 mismatch for $url: expected $sha, got $actual"
    printf '%s\n' "$dest"
}

otp_version() {
    "$PREFIX/bin/erl" -noshell -eval '{ok, V} = file:read_file(filename:join([code:root_dir(), "releases", erlang:system_info(otp_release), "OTP_VERSION"])), io:put_chars(string:trim(V)), halt().' 2>/dev/null || true
}

missing_packages() {
    local pkg
    for pkg in "$@"; do
        [ "$(dpkg-query -W -f='${db:Status-Status}' "$pkg" 2>/dev/null)" = installed ] || printf '%s\n' "$pkg"
    done
}

install_apt_packages() {
    command -v dpkg-query >/dev/null 2>&1 || die "install these Debian packages first: $*"
    local missing
    mapfile -t missing < <(missing_packages "$@")
    [ "${#missing[@]}" -gt 0 ] || return 0
    log "installing ${missing[*]}"
    local sudo=()
    [ "$(id -u)" = 0 ] || sudo=(sudo)
    "${sudo[@]}" apt-get update
    "${sudo[@]}" env DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends "${missing[@]}"
}

install_rust() {
    if [ ! -x "$CARGO_HOME/bin/rustup" ]; then
        local init
        init="$(fetch "https://static.rust-lang.org/rustup/archive/${RUSTUP_VERSION}/${RUST_TRIPLE}/rustup-init" "$RUSTUP_SHA256")"
        chmod 0755 "$init"
        "$init" -y --no-modify-path --profile minimal --default-toolchain "$RUST_VERSION"
    fi
    rustup toolchain install "$RUST_VERSION" --profile minimal --no-self-update
    rustup target add --toolchain "$RUST_VERSION" wasm32-unknown-unknown
    rustup default "$RUST_VERSION"
    if [ "$(wasm-bindgen --version 2>/dev/null || true)" != "wasm-bindgen $WASM_BINDGEN_VERSION" ]; then
        cargo "+$RUST_VERSION" install wasm-bindgen-cli --version "$WASM_BINDGEN_VERSION" --locked --force
    fi
}

install_node() {
    local dir="$PREFIX/node" tarball
    if [ "$("$dir/bin/node" --version 2>/dev/null || true)" != "v$NODE_VERSION" ]; then
        tarball="$(fetch "https://nodejs.org/dist/v${NODE_VERSION}/node-v${NODE_VERSION}-linux-${NODE_ARCH}.tar.xz" "$NODE_SHA256")"
        rm -rf "$dir"
        mkdir -p "$dir"
        tar -xJf "$tarball" -C "$dir" --strip-components=1
    fi
    if [ "$("$dir/bin/pnpm" --version 2>/dev/null || true)" != "$PNPM_VERSION" ]; then
        PATH="$dir/bin:$PATH" npm install -g --prefix "$dir" --no-audit --no-fund "pnpm@$PNPM_VERSION"
    fi
    local tool
    for tool in node npm npx pnpm; do
        ln -sfn "../node/bin/$tool" "$PREFIX/bin/$tool"
    done
}

install_go() {
    local tarball
    if ! "$PREFIX/go/bin/go" version 2>/dev/null | grep -qF "go$GO_VERSION "; then
        tarball="$(fetch "https://go.dev/dl/go${GO_VERSION}.linux-${GO_ARCH}.tar.gz" "$GO_SHA256")"
        rm -rf "$PREFIX/go"
        tar -xzf "$tarball" -C "$PREFIX"
    fi
    ln -sfn ../go/bin/go "$PREFIX/bin/go"
    ln -sfn ../go/bin/gofmt "$PREFIX/bin/gofmt"
}

install_openssl() {
    local tarball src="$work/openssl"
    tarball="$(fetch "https://github.com/openssl/openssl/releases/download/openssl-${OPENSSL_VERSION}/openssl-${OPENSSL_VERSION}.tar.gz" "$OPENSSL_SHA256")"
    rm -rf "$PREFIX/openssl"
    mkdir -p "$src"
    tar -xzf "$tarball" -C "$src" --strip-components=1
    (
        cd "$src"
        ./Configure --prefix="$PREFIX/openssl" --libdir=lib --openssldir=/usr/lib/ssl no-shared no-tests no-docs -fPIC
        make -j"$JOBS"
        make install_sw
        install -m 0644 LICENSE.txt "$PREFIX/openssl/LICENSE.txt"
    )
}

install_otp() {
    local tarball src="$work/otp" tool
    tarball="$(fetch "https://github.com/erlang/otp/releases/download/OTP-${OTP_VERSION}/otp_src_${OTP_VERSION}.tar.gz" "$OTP_SHA256")"
    rm -rf "$PREFIX/otp"
    mkdir -p "$src"
    tar -xzf "$tarball" -C "$src" --strip-components=1
    (
        cd "$src"
        ./configure --prefix="$PREFIX/otp" --without-javac --without-jinterface --without-wx --without-odbc \
            --with-ssl="$PREFIX/openssl" --disable-dynamic-ssl-lib
        make -j"$JOBS"
        make install
    )
    for tool in "$PREFIX"/otp/bin/*; do
        ln -sfn "../otp/bin/$(basename "$tool")" "$PREFIX/bin/$(basename "$tool")"
    done
}

install_gleam() {
    local tarball
    if [ "$("$PREFIX/bin/gleam" --version 2>/dev/null || true)" = "gleam $GLEAM_VERSION" ]; then
        return
    fi
    tarball="$(fetch "https://github.com/gleam-lang/gleam/releases/download/v${GLEAM_VERSION}/gleam-v${GLEAM_VERSION}-${GLEAM_ARCH}-unknown-linux-musl.tar.gz" "$GLEAM_SHA256")"
    tar -xzf "$tarball" -C "$work" gleam
    install -m 0755 "$work/gleam" "$PREFIX/bin/gleam"
}

mkdir -p "$PREFIX/bin"

install_apt_packages "${APT_PACKAGES[@]}"
install_rust
install_node
install_go
if [ "$("$PREFIX/openssl/bin/openssl" version 2>/dev/null | cut -d' ' -f2)" != "$OPENSSL_VERSION" ] || [ ! -f "$PREFIX/openssl/LICENSE.txt" ]; then
    log "building OpenSSL ${OPENSSL_VERSION} into $PREFIX/openssl"
    install_openssl
    rm -rf "$PREFIX/otp"
fi
if [ "$(otp_version)" != "$OTP_VERSION" ]; then
    log "building OTP ${OTP_VERSION} into $PREFIX/otp"
    install_otp
fi
[ "$(otp_version)" = "$OTP_VERSION" ] || die "$PREFIX/bin/erl does not report OTP ${OTP_VERSION}"
install_gleam

log "toolchain ready in $PREFIX"
log "rust $(rustc --version), node $(node --version), pnpm $(pnpm --version), $(go version), OTP $(otp_version) with OpenSSL ${OPENSSL_VERSION}, $(gleam --version)"
