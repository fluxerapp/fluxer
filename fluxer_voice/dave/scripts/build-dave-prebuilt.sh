#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later

set -euo pipefail

if [ "$#" -ne 2 ]; then
	echo "usage: $0 <target-triple> <out-dir>" >&2
	exit 2
fi

triple=$1
dave_dir=$(cd "$(dirname "$0")/.." && pwd)
third_party="$dave_dir/third-party"
mkdir -p "$2"
out=$(cd "$2" && pwd)
if [ "$out" = / ]; then
	echo "refusing to build into /" >&2
	exit 2
fi
work="$out/build"

build_setting() {
	local value
	value=$(sed -n "s/^[[:space:]]*$1[[:space:]]*=[[:space:]]*//p" "$dave_dir/scripts/dave-build.env")
	if [ -z "$value" ]; then
		echo "scripts/dave-build.env sets no $1" >&2
		exit 2
	fi
	echo "$value"
}
DAVE_LIBRARY=$(build_setting DAVE_LIBRARY)
OPENSSL_MIN_VERSION=$(build_setting OPENSSL_MIN_VERSION)
OPENSSL_CANDIDATES=$(build_setting OPENSSL_CANDIDATES)
MACOS_MIN_VERSION=$(build_setting MACOS_MIN_VERSION)

macos_at_least() {
	local have_major have_minor want_major want_minor
	[[ $1 =~ ^([0-9]+)(\.([0-9]+))?(\.[0-9]+)?$ ]] || return 1
	have_major=${BASH_REMATCH[1]}
	have_minor=${BASH_REMATCH[3]:-0}
	[[ $2 =~ ^([0-9]+)(\.([0-9]+))?(\.[0-9]+)?$ ]] || return 1
	want_major=${BASH_REMATCH[1]}
	want_minor=${BASH_REMATCH[3]:-0}
	((10#$have_major > 10#$want_major || (10#$have_major == 10#$want_major && 10#$have_minor >= 10#$want_minor)))
}

openssl_define() {
	sed -n "/^[[:space:]]*#[[:space:]]*define[[:space:]][[:space:]]*$2[[:space:]][[:space:]]*\([0-9][0-9]*\).*/{s//\1/p;q;}" "$1"
}

openssl_version() {
	local header="$1/include/openssl/opensslv.h" major minor patch
	if [ ! -r "$header" ]; then
		return 0
	fi
	major=$(openssl_define "$header" OPENSSL_VERSION_MAJOR)
	if [ -z "$major" ]; then
		return 0
	fi
	minor=$(openssl_define "$header" OPENSSL_VERSION_MINOR)
	patch=$(openssl_define "$header" OPENSSL_VERSION_PATCH)
	echo "$((10#$major)).$((10#${minor:-0})).$((10#${patch:-0}))"
}

version_at_least() {
	local have want index
	IFS=. read -r -a have <<<"$1"
	IFS=. read -r -a want <<<"$2"
	for index in 0 1 2; do
		if [ "${have[index]:-0}" -ne "${want[index]:-0}" ]; then
			[ "${have[index]:-0}" -gt "${want[index]:-0}" ]
			return
		fi
	done
}

openssl_root=${OPENSSL_ROOT_DIR:-}
version=
if [ -n "$openssl_root" ]; then
	version=$(openssl_version "$openssl_root")
	if [ -z "$version" ]; then
		echo "warning: could not parse the OpenSSL version at $openssl_root (from OPENSSL_ROOT_DIR), proceeding without a version check" >&2
	elif ! version_at_least "$version" "$OPENSSL_MIN_VERSION"; then
		echo "OpenSSL at $openssl_root (from OPENSSL_ROOT_DIR) is $version, fluxer-voice-dave requires OpenSSL >= $OPENSSL_MIN_VERSION" >&2
		exit 1
	fi
else
	IFS=: read -r -a candidates <<<"${FLUXER_VOICE_OPENSSL_CANDIDATES:-$OPENSSL_CANDIDATES}"
	for candidate in ${candidates[@]+"${candidates[@]}"}; do
		if [ -z "$candidate" ] || [ ! -f "$candidate/include/openssl/ssl.h" ]; then
			continue
		fi
		version=$(openssl_version "$candidate")
		if [ -n "$version" ] && version_at_least "$version" "$OPENSSL_MIN_VERSION"; then
			openssl_root=$candidate
			break
		fi
	done
fi
if [ -z "$openssl_root" ]; then
	echo "OpenSSL >= $OPENSSL_MIN_VERSION headers not found, set OPENSSL_ROOT_DIR to a prefix containing include/openssl/ssl.h" >&2
	exit 1
fi
echo "using OpenSSL ${version:-of an unknown version} at $openssl_root" >&2

common=(
	-DCMAKE_BUILD_TYPE=Release
	-DCMAKE_PREFIX_PATH="$out"
	-DCMAKE_INSTALL_PREFIX="$out"
	-DCMAKE_INSTALL_LIBDIR=lib
	-DCMAKE_POSITION_INDEPENDENT_CODE=ON
)

case "$triple" in
aarch64-apple-darwin) osx_arch=arm64 ;;
x86_64-apple-darwin) osx_arch=x86_64 ;;
*-apple-*)
	echo "unsupported Apple triple $triple" >&2
	exit 2
	;;
*) osx_arch= ;;
esac

if [ -n "$osx_arch" ]; then
	deployment_target=${MACOSX_DEPLOYMENT_TARGET:-$MACOS_MIN_VERSION}
	if ! macos_at_least "$deployment_target" "$MACOS_MIN_VERSION"; then
		echo "MACOSX_DEPLOYMENT_TARGET=$deployment_target is not a macOS version at or above the voice engine floor $MACOS_MIN_VERSION" >&2
		exit 2
	fi
	common+=(-DCMAKE_OSX_ARCHITECTURES="$osx_arch" -DCMAKE_OSX_DEPLOYMENT_TARGET="$deployment_target")
elif [ -n "${CMAKE_TOOLCHAIN_FILE:-}" ]; then
	common+=(-DCMAKE_TOOLCHAIN_FILE="$CMAKE_TOOLCHAIN_FILE")
else
	host=$(rustc -vV | sed -n 's/^host: //p')
	if [ "$triple" != "$host" ]; then
		echo "$triple is not the host ($host), set CMAKE_TOOLCHAIN_FILE for a cross build" >&2
		exit 2
	fi
fi

rm -rf "$work" "${out:?}/lib" "${out:?}/include" "${out:?}/share"

cmake -S "$third_party/nlohmann_json" -B "$work/nlohmann_json" -DJSON_BuildTests=OFF "${common[@]}"
cmake --build "$work/nlohmann_json" --parallel
cmake --install "$work/nlohmann_json"

cmake -S "$third_party/mlspp" -B "$work/mlspp" -DTESTING=OFF -DDISABLE_GREASE=ON -DDISABLE_PQ=OFF -DMLS_CXX_NAMESPACE=mlspp -DOPENSSL_ROOT_DIR="$openssl_root" "${common[@]}"
cmake --build "$work/mlspp" --parallel
cmake --install "$work/mlspp"
if ! grep -Eq '^[[:space:]]*INTERFACE_COMPILE_DEFINITIONS "([^"]*;)?WITH_PQ(;[^"]*)?"' "$out/share/MLSPP/MLSPPTargets.cmake"; then
	echo "mlspp was built without WITH_PQ, the post-quantum MLS suites need OpenSSL >= 3.5.0" >&2
	exit 1
fi

cmake -S "$third_party/libdave/cpp" -B "$work/libdave" -DTESTING=OFF -DBUILD_SHARED_LIBS=OFF -DOPENSSL_ROOT_DIR="$openssl_root" "${common[@]}"
cmake --build "$work/libdave" --target "$DAVE_LIBRARY" --parallel

archive=$(find "$work/libdave" \( -name "$DAVE_LIBRARY.a" -o -name "$DAVE_LIBRARY.lib" \) -print -quit)
if [ -z "$archive" ]; then
	echo "$DAVE_LIBRARY archive not found under $work/libdave" >&2
	exit 1
fi
cp "$archive" "$out/lib/"
rm -rf "$work"

echo "prebuilt DAVE archives for $triple in $out/lib"
