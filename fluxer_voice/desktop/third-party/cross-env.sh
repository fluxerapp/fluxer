# SPDX-License-Identifier: AGPL-3.0-or-later
# shellcheck shell=bash

fluxer_cross_env_here=$(cd "$(dirname "${BASH_SOURCE[0]:-$0}")" && pwd)

fluxer_cross_env() {
	local triple=${1:-} here=$fluxer_cross_env_here repo_root cache prebuilt_root host_prebuilt ffmpeg_headers
	local triple_env arch multiarch sysroot llvm_bin intrinsics
	[ -n "$here" ] || return 1
	repo_root=$(cd "$here/../../.." && pwd) || return 1
	cache=${FLUXER_NATIVE_CACHE_DIR:-$repo_root/target/native-cache}
	prebuilt_root=${FLUXER_VOICE_DAVE_PREBUILT_ROOT:-$repo_root/target/dave-prebuilt}
	host_prebuilt="$prebuilt_root/aarch64-apple-darwin"
	triple_env=${triple//-/_}

	fluxer_cross_env_require() {
		[ -e "$1" ] && return 0
		echo "cross-env: $1 is missing, $2" >&2
		return 1
	}

	fluxer_cross_env_stable_copy() {
		local source=$1 dir=$2 name sum dest
		name=$(basename "$source")
		sum=$(shasum -a 256 "$source" | cut -c1-16) || return 1
		dest="$dir/${name%.*}-$sum.${name##*.}"
		if [ ! -f "$dest" ]; then
			mkdir -p "$dir" || return 1
			cp "$source" "$dest.$$" && mv "$dest.$$" "$dest" || return 1
		fi
		printf '%s\n' "$dest"
	}

	case "$triple" in
	aarch64-apple-darwin | x86_64-apple-darwin)
		local ffmpeg_prefix openssl_prefix
		ffmpeg_prefix=$(bash "$here/build-ffmpeg.sh" prefix "$triple") || return 1
		openssl_prefix=$(bash "$here/build-ffmpeg.sh" openssl-prefix "$triple") || return 1
		fluxer_cross_env_require "$ffmpeg_prefix/.complete" "run build-ffmpeg.sh $triple" || return 1
		fluxer_cross_env_require "$prebuilt_root/$triple/lib/libdave.a" \
			"run fluxer_voice/dave/scripts/build-dave-prebuilt.sh $triple $prebuilt_root/$triple" || return 1
		export FFMPEG_DIR="$ffmpeg_prefix"
		export OPENSSL_ROOT_DIR="$openssl_prefix"
		export OPENSSL_STATIC=1
		export FLUXER_VOICE_DAVE_PREBUILT_DIR="$prebuilt_root/$triple"
		export MACOSX_DEPLOYMENT_TARGET=13.0
		;;
	aarch64-unknown-linux-gnu | x86_64-unknown-linux-gnu)
		arch=${triple%%-*}
		multiarch="$arch-linux-gnu"
		sysroot="$cache/sysroot-linux-$arch"
		ffmpeg_headers=$(bash "$here/build-ffmpeg.sh" headers-dir) || return 1
		fluxer_cross_env_require "$sysroot/.complete" "run cross-setup.sh all" || return 1
		fluxer_cross_env_require "$cache/cmake/$triple.cmake" "run cross-setup.sh all" || return 1
		fluxer_cross_env_require "$cache/openssl-headers/$triple/.complete" "run cross-setup.sh all" || return 1
		fluxer_cross_env_require "$ffmpeg_headers/include/libavutil/avconfig.h" "run build-ffmpeg.sh headers" || return 1
		fluxer_cross_env_require "$host_prebuilt/lib/libdave.a" \
			"run fluxer_voice/dave/scripts/build-dave-prebuilt.sh aarch64-apple-darwin $host_prebuilt" || return 1
		command -v "$triple-gcc" >/dev/null 2>&1 || {
			echo "cross-env: $triple-gcc is not on PATH, run cross-setup.sh toolchains" >&2
			return 1
		}
		export "CC_$triple_env=$triple-gcc"
		export "CXX_$triple_env=$triple-g++"
		export "AR_$triple_env=$triple-ar"
		export "CMAKE_TOOLCHAIN_FILE_$triple_env=$cache/cmake/$triple.cmake"
		export "CFLAGS_$triple_env=--sysroot=$sysroot -idirafter $sysroot/usr/include/$multiarch"
		export "CXXFLAGS_$triple_env=--sysroot=$sysroot -idirafter $sysroot/usr/include/$multiarch"
		export "BINDGEN_EXTRA_CLANG_ARGS_$triple_env=--sysroot=$sysroot -isystem $sysroot/usr/include/$multiarch"
		export "PKG_CONFIG_LIBDIR_$triple_env=$sysroot/usr/local/lib/$multiarch/pkgconfig:$sysroot/usr/lib/$multiarch/pkgconfig:$sysroot/usr/share/pkgconfig"
		export "PKG_CONFIG_SYSROOT_DIR_$triple_env=$sysroot"
		export OPENSSL_ROOT_DIR="$cache/openssl-headers/$triple"
		export FFMPEG_DIR="$ffmpeg_headers"
		export FLUXER_VOICE_DAVE_PREBUILT_DIR="$host_prebuilt"
		;;
	x86_64-pc-windows-msvc | aarch64-pc-windows-msvc)
		llvm_bin=/opt/homebrew/opt/llvm/bin
		ffmpeg_headers=$(bash "$here/build-ffmpeg.sh" headers-dir) || return 1
		fluxer_cross_env_require "$llvm_bin/clang-cl" "run brew install llvm" || return 1
		fluxer_cross_env_require "$cache/openssl-headers/$triple/.complete" "run cross-setup.sh all" || return 1
		fluxer_cross_env_require "$ffmpeg_headers/include/libavutil/avconfig.h" "run build-ffmpeg.sh headers" || return 1
		fluxer_cross_env_require "$host_prebuilt/lib/libdave.a" \
			"run fluxer_voice/dave/scripts/build-dave-prebuilt.sh aarch64-apple-darwin $host_prebuilt" || return 1
		case ":$PATH:" in
		*":$llvm_bin:"*) ;;
		*) export PATH="$llvm_bin:$PATH" ;;
		esac
		export XWIN_CACHE_DIR="$cache/xwin"
		local xwin_env xwin_sdk gnu_flags
		xwin_env=$(cargo xwin env --target "$triple") || return 1
		eval "$xwin_env"
		if [ "$triple" = aarch64-pc-windows-msvc ]; then
			xwin_sdk="$cache/xwin/xwin"
			intrinsics=$(fluxer_cross_env_stable_copy "$here/msvc-arm64-intrinsics.h" "$cache/cross") || return 1
			gnu_flags="--target=$triple -Wno-unused-command-line-argument -isystem $xwin_sdk/crt/include"
			gnu_flags="$gnu_flags -isystem $xwin_sdk/sdk/include/ucrt -isystem $xwin_sdk/sdk/include/um"
			gnu_flags="$gnu_flags -isystem $xwin_sdk/sdk/include/shared -isystem $xwin_sdk/sdk/include/winrt"
			gnu_flags="$gnu_flags -Xclang -include -Xclang $intrinsics"
			export "CC_$triple_env=clang"
			export "CXX_$triple_env=clang++"
			export "CFLAGS_$triple_env=$gnu_flags"
			export "CXXFLAGS_$triple_env=$gnu_flags"
			export TARGET_CC=clang
			export TARGET_CXX=clang++
		fi
		export OPENSSL_ROOT_DIR="$cache/openssl-headers/$triple"
		export FFMPEG_DIR="$ffmpeg_headers"
		export FLUXER_VOICE_DAVE_PREBUILT_DIR="$host_prebuilt"
		;;
	*)
		echo "usage: . cross-env.sh <aarch64-apple-darwin|x86_64-apple-darwin|aarch64-unknown-linux-gnu|x86_64-unknown-linux-gnu|x86_64-pc-windows-msvc|aarch64-pc-windows-msvc>" >&2
		return 2
		;;
	esac
}

if fluxer_cross_env "$@"; then
	unset -f fluxer_cross_env fluxer_cross_env_require fluxer_cross_env_stable_copy
	unset fluxer_cross_env_here
else
	set -- "$?"
	unset -f fluxer_cross_env fluxer_cross_env_require fluxer_cross_env_stable_copy
	unset fluxer_cross_env_here
	return "$1"
fi
