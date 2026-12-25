#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
set -euo pipefail

echo ">> build.sh runs on Linux only (GNU coreutils), inside the emscripten/emsdk container"
if [ "$(uname -s)" != "Linux" ]; then
	echo "error: run this script on Linux, for example: docker run --rm -v \"\$PWD\":/src -w /src/fluxer_voice/dave/wasm emscripten/emsdk:6.0.3 bash build.sh" >&2
	exit 1
fi

OPENSSL_VERSION="3.5.7"
OPENSSL_SHA256="a8c0d28a529ca480f9f36cf5792e2cd21984552a3c8e4aa11a24aa31aeac98e8"
EXPECTED_EMCC_VERSION="6.0.3"
export SOURCE_DATE_EPOCH=0

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
DAVE_DIR="$(dirname "$SCRIPT_DIR")"
VOICE_DIR="$(dirname "$DAVE_DIR")"
THIRD_PARTY="$(cd "${THIRD_PARTY:-$DAVE_DIR/third-party}" && pwd)"
VENDOR_DIR="$SCRIPT_DIR/vendor"
BUILD_DIR="${BUILD_DIR:-$SCRIPT_DIR/build}"
PREFIX="$BUILD_DIR/prefix"
OPENSSL_PREFIX="$BUILD_DIR/openssl-install"
CLIENT_DIR="$VOICE_DIR/client"
OUT_DIR="$CLIENT_DIR/wasm/libdave"

sanitize_declarations() {
	local declarations="$1"
	local tmp
	tmp="$(mktemp)"
	grep -v -E \
		'^[[:space:]]+(SetPassthroughMode|TransitionToPassthroughMode)\(_0: boolean\): void;$|^[[:space:]]+kDisabledVersion: number;$' \
		"$declarations" >"$tmp"
	mv "$tmp" "$declarations"
	chmod 0644 "$declarations"
}

if [ -z "${EMSDK:-}" ]; then
	echo "error: EMSDK is not set; run 'source <emsdk>/emsdk_env.sh' first" >&2
	exit 1
fi
if ! command -v emcmake >/dev/null 2>&1; then
	echo "error: emcmake not found on PATH; activate emsdk first" >&2
	exit 1
fi

ACTUAL_EMCC_VERSION="$(emcc --version 2>/dev/null | head -1 | grep -oE '[0-9]+\.[0-9]+\.[0-9]+' | head -1 || true)"
if [ "$ACTUAL_EMCC_VERSION" != "$EXPECTED_EMCC_VERSION" ]; then
	echo "error: emcc version '$ACTUAL_EMCC_VERSION' does not match the pinned '$EXPECTED_EMCC_VERSION'. Activate the pinned emsdk." >&2
	exit 1
fi
echo ">> emcc $ACTUAL_EMCC_VERSION matches the pinned version"

mkdir -p "$BUILD_DIR" "$OUT_DIR"

OPENSSL_ARCHIVE="$VENDOR_DIR/openssl-$OPENSSL_VERSION.tar.gz"
OPENSSL_SRC="$BUILD_DIR/openssl-$OPENSSL_VERSION"

if [ ! -f "$OPENSSL_PREFIX/lib/libcrypto.a" ]; then
	if [ ! -f "$OPENSSL_ARCHIVE" ]; then
		echo "error: vendored build input is missing: $OPENSSL_ARCHIVE" >&2
		echo "error: every archive this build needs is committed beside this script under vendor/" >&2
		exit 1
	fi
	echo "$OPENSSL_SHA256  $OPENSSL_ARCHIVE" | sha256sum -c -
	rm -rf "$OPENSSL_SRC"
	tar -C "$BUILD_DIR" -xf "$OPENSSL_ARCHIVE"

	echo ">> configuring openssl for wasm32-emscripten (linux-generic32)"
	(
		cd "$OPENSSL_SRC"
		emconfigure ./Configure linux-generic32 \
			no-asm no-threads no-shared no-dso no-engine no-tests no-ui-console \
			no-deprecated no-comp no-legacy \
			--cross-compile-prefix= \
			--prefix="$OPENSSL_PREFIX"
		echo ">> generating openssl headers"
		emmake make -j"$(nproc)" build_generated CROSS_COMPILE=
		echo ">> building libcrypto.a"
		emmake make -j"$(nproc)" libcrypto.a CROSS_COMPILE=
		emmake make install_dev CROSS_COMPILE=
	)
fi

echo ">> building nlohmann_json"
emcmake cmake -S "$THIRD_PARTY/nlohmann_json" -B "$BUILD_DIR/build-json" \
	-G "Unix Makefiles" -DCMAKE_BUILD_TYPE=Release \
	-DJSON_BuildTests=OFF \
	-DCMAKE_INSTALL_PREFIX="$PREFIX" -DCMAKE_PREFIX_PATH="$PREFIX"
cmake --build "$BUILD_DIR/build-json" --target install

echo ">> building mlspp"
emcmake cmake -S "$THIRD_PARTY/mlspp" -B "$BUILD_DIR/build-mlspp" \
	-G "Unix Makefiles" -DCMAKE_BUILD_TYPE=Release \
	-DTESTING=OFF -DDISABLE_GREASE=ON -DDISABLE_PQ=OFF -DMLS_CXX_NAMESPACE=mlspp \
	-DCMAKE_CXX_FLAGS="-fwasm-exceptions -sWASM_LEGACY_EXCEPTIONS=1" \
	-DOPENSSL_ROOT_DIR="$OPENSSL_PREFIX" -DOPENSSL_USE_STATIC_LIBS=ON \
	-DCMAKE_INSTALL_PREFIX="$PREFIX" \
	-DCMAKE_PREFIX_PATH="$PREFIX;$OPENSSL_PREFIX" \
	-DCMAKE_FIND_ROOT_PATH="$PREFIX;$OPENSSL_PREFIX" \
	-DCMAKE_FIND_ROOT_PATH_MODE_PACKAGE=BOTH \
	-DCMAKE_FIND_ROOT_PATH_MODE_INCLUDE=BOTH \
	-DCMAKE_FIND_ROOT_PATH_MODE_LIBRARY=BOTH
cmake --build "$BUILD_DIR/build-mlspp" -j"$(nproc)"
cmake --install "$BUILD_DIR/build-mlspp"
if ! grep -Eq '^[[:space:]]*INTERFACE_COMPILE_DEFINITIONS "([^"]*;)?WITH_PQ(;[^"]*)?"' "$PREFIX/share/MLSPP/MLSPPTargets.cmake"; then
	echo "error: mlspp was built without WITH_PQ, the post-quantum MLS suites need OpenSSL >= 3.5.0" >&2
	exit 1
fi

echo ">> building libdave (embind) with the fluxer outbound encryptor"
emcmake cmake -S "$SCRIPT_DIR" -B "$BUILD_DIR/build-dave" \
	-G "Unix Makefiles" -DCMAKE_BUILD_TYPE=Release \
	-DLIBDAVE_SOURCE_DIR="$THIRD_PARTY/libdave/cpp" \
	-DTESTING=OFF -DBUILD_SHARED_LIBS=OFF \
	-DOPENSSL_ROOT_DIR="$OPENSSL_PREFIX" -DOPENSSL_USE_STATIC_LIBS=ON \
	-DCMAKE_INSTALL_PREFIX="$PREFIX" \
	-DCMAKE_PREFIX_PATH="$PREFIX;$OPENSSL_PREFIX" \
	-DCMAKE_FIND_ROOT_PATH="$PREFIX;$OPENSSL_PREFIX" \
	-DCMAKE_FIND_ROOT_PATH_MODE_PACKAGE=BOTH \
	-DCMAKE_FIND_ROOT_PATH_MODE_INCLUDE=BOTH \
	-DCMAKE_FIND_ROOT_PATH_MODE_LIBRARY=BOTH
cmake --build "$BUILD_DIR/build-dave" --target libdave -j"$(nproc)"

echo ">> staging artifacts to $OUT_DIR"
cp "$BUILD_DIR/build-dave/libdave/libdave.js" "$OUT_DIR/libdave.js"
cp "$BUILD_DIR/build-dave/libdave/libdave.wasm" "$OUT_DIR/libdave.wasm"
cp "$BUILD_DIR/build-dave/libdave/libdave.d.ts" "$OUT_DIR/libdave.d.ts"
chmod 0644 "$OUT_DIR/libdave.js" "$OUT_DIR/libdave.wasm"
sanitize_declarations "$OUT_DIR/libdave.d.ts"

WASM_SHA256="$(sha256sum "$OUT_DIR/libdave.wasm" | cut -d' ' -f1)"
echo ">> libdave.wasm sha256 $WASM_SHA256"

echo ">> done"
ls -la "$OUT_DIR"/libdave.*
