#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later

set -euo pipefail

script_dir="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
repo_root="$(cd "$script_dir/../.." && pwd)"
cargo_bin="${CARGO_BIN:-cargo}"
mode="${1:-}"

voice_crate_dirs=(
	protocol
	dave
	client-core
	wasm
	wasm-playout
	server
)

fail() {
	printf '%s\n' "$1" >&2
	exit 1
}

if [ "$#" -ne 1 ]; then
	fail "Usage: $0 clippy|test"
fi

case "$mode" in
clippy | test) ;;
*) fail "Unknown voice crate check: $mode" ;;
esac

packages=()
for dir in "${voice_crate_dirs[@]}"; do
	manifest="$repo_root/fluxer_voice/$dir/Cargo.toml"
	[ -f "$manifest" ] || continue
	name="$(sed -n 's/^name = "\(.*\)"$/\1/p' "$manifest" | head -n 1)"
	[ -n "$name" ] || fail "No package name in $manifest"
	packages+=(-p "$name")
done

if [ "${#packages[@]}" -eq 0 ]; then
	printf 'No voice crates in this tree\n'
	exit 0
fi

cd "$repo_root"
case "$mode" in
clippy) "$cargo_bin" clippy "${packages[@]}" --all-targets --all-features --locked -- -D warnings ;;
test)
	test_flags="--cfg tokio_unstable"
	if [ "$(uname -s)" = Linux ]; then
		test_flags="$test_flags -C link-arg=-Wl,--export-dynamic-symbol=getrandom"
	fi
	MALLOC_ARENA_MAX="${MALLOC_ARENA_MAX:-4}" RUSTFLAGS="${RUSTFLAGS:+$RUSTFLAGS }$test_flags" "$cargo_bin" test "${packages[@]}" --all-features --locked --no-fail-fast
	;;
esac
