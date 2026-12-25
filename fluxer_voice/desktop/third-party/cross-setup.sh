#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later

set -euo pipefail

usage() {
	cat >&2 <<EOF
usage: $0 all                       every step below for the four cross triples
       $0 toolchains                install the two Linux cross compilers
       $0 sysroot <aarch64|x86_64>  unpack the Ubuntu 22.04 sysroot and the PipeWire overlay
       $0 cmake <triple>            write the cmake toolchain file of a Linux triple
       $0 openssl-headers <triple>  generate the OpenSSL headers of a Linux or Windows triple
       $0 resolve <arm64|amd64>     print the Launchpad URLs of the -dev package closure, from an ubuntu:22.04 container
EOF
	exit 2
}

here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
repo_root=$(cd "$here/../../.." && pwd)
cache=${FLUXER_NATIVE_CACHE_DIR:-$repo_root/target/native-cache}
debs_lock="$here/sysroot-debs.lock"
tarballs_lock="$here/tarballs.lock"
toolchain_tap=messense/macos-cross-toolchains
linux_triples=(aarch64-unknown-linux-gnu x86_64-unknown-linux-gnu)
windows_triples=(x86_64-pc-windows-msvc aarch64-pc-windows-msvc)
openssl_options=(no-shared no-module no-engine no-apps no-tests no-docs no-autoload-config)
resolve_packages=(
	libc6-dev linux-libc-dev libstdc++-11-dev libgcc-11-dev libpipewire-0.3-dev libspa-0.2-dev
	libva-dev libdrm-dev libportal-dev libssl-dev libasound2-dev
)

die() {
	echo "cross-setup: $*" >&2
	exit 1
}

sha256_of() {
	shasum -a 256 "$1" | cut -d' ' -f1
}

setup_key() {
	cat "${BASH_SOURCE[0]}" "$debs_lock" | shasum -a 256 | cut -c1-16
}

fetch() {
	local url=$1 sum=$2 dest=$3 tmp
	if [ -f "$dest" ] && [ "$(sha256_of "$dest")" = "$sum" ]; then
		return
	fi
	mkdir -p "$(dirname "$dest")"
	tmp="$dest.part.$$"
	curl -fsSL --retry 3 -o "$tmp" "$url"
	[ "$(sha256_of "$tmp")" = "$sum" ] || {
		rm -f "$tmp"
		die "sha256 mismatch for $url"
	}
	mv "$tmp" "$dest"
}

debian_arch() {
	case "$1" in
	aarch64) echo arm64 ;;
	x86_64) echo amd64 ;;
	*) usage ;;
	esac
}

install_toolchains() {
	local triple
	for triple in "${linux_triples[@]}"; do
		if ! command -v "$triple-gcc" >/dev/null 2>&1; then
			brew install "$toolchain_tap/$triple"
		fi
		command -v "$triple-g++" >/dev/null 2>&1 || die "$triple-g++ is not on PATH after the install"
	done
}

unpack_deb() {
	local deb=$1 dest=$2 member work
	work=$(mktemp -d)
	(cd "$work" && ar x "$deb")
	member=$(cd "$work" && ls data.tar.*)
	case "$member" in
	data.tar.zst) zstd -dcq "$work/$member" | tar -xf - -C "$dest" ;;
	data.tar.xz | data.tar.gz) tar -xf "$work/$member" -C "$dest" ;;
	*) die "unknown deb payload $member in $deb" ;;
	esac
	rm -rf "$work"
}

write_pipewire_overlay() {
	local stage=$1 multiarch=$2 source=$3 pipewire_version
	local include="$stage/usr/local/include" pkgconfig="$stage/usr/local/lib/$multiarch/pkgconfig"
	pipewire_version=$(sed -n "s/^  version : '\([0-9.]*\)'.*/\1/p" "$source/meson.build" | head -n1)
	[ "$pipewire_version" = 0.3.65 ] || die "expected the PipeWire 0.3.65 source, found $pipewire_version"
	mkdir -p "$include/pipewire-0.3/pipewire/extensions/session-manager" "$include/spa-0.2" "$pkgconfig"
	cp -R "$source/spa/include/spa" "$include/spa-0.2/spa"
	sed -n "/^pipewire_headers = \[/,/^\]/s/^  '\(.*\.h\)',$/\1/p" "$source/src/pipewire/meson.build" |
		while IFS= read -r header; do
			cp "$source/src/pipewire/$header" "$include/pipewire-0.3/pipewire/$header"
		done
	cp "$source"/src/pipewire/extensions/*.h "$include/pipewire-0.3/pipewire/extensions/"
	cp "$source"/src/pipewire/extensions/session-manager/*.h \
		"$include/pipewire-0.3/pipewire/extensions/session-manager/"
	sed -e 's/@PIPEWIRE_VERSION_MAJOR@/0/g' -e 's/@PIPEWIRE_VERSION_MINOR@/3/g' -e 's/@PIPEWIRE_VERSION_MICRO@/65/g' \
		-e 's/@PIPEWIRE_API_VERSION@/"0.3"/g' "$source/src/pipewire/version.h.in" \
		>"$include/pipewire-0.3/pipewire/version.h"
	! grep -q '@[A-Z_]*@' "$include/pipewire-0.3/pipewire/version.h" || die "unsubstituted value in pipewire/version.h"
	cat >"$pkgconfig/libpipewire-0.3.pc" <<EOF
prefix=/usr/local
includedir=\${prefix}/include
libdir=\${prefix}/lib/$multiarch

moduledir=\${libdir}/pipewire-0.3

Name: libpipewire
Description: PipeWire Interface
Version: 0.3.65
Requires: libspa-0.2
Libs: -L\${libdir} -lpipewire-0.3
Cflags: -I\${includedir}/pipewire-0.3 -D_REENTRANT
EOF
	cat >"$pkgconfig/libspa-0.2.pc" <<EOF
prefix=/usr/local
includedir=\${prefix}/include
libdir=\${prefix}/lib/$multiarch

plugindir=\${libdir}/spa-0.2

Name: libspa
Description: Simple Plugin API
Version: 0.3.65
Cflags: -I\${includedir}/spa-0.2 -D_REENTRANT
EOF
}

build_sysroot() {
	local arch=$1 deb_arch multiarch sysroot stage key name sum url file source_dir
	deb_arch=$(debian_arch "$arch")
	multiarch="$arch-linux-gnu"
	sysroot="$cache/sysroot-linux-$arch"
	key=$(setup_key)
	if [ -f "$sysroot/.complete" ] && [ "$(cat "$sysroot/.complete")" = "$key" ]; then
		return
	fi
	stage="$sysroot.stage.$$"
	rm -rf "$stage"
	mkdir -p "$stage"
	while read -r row_arch name sum url; do
		case "$row_arch" in
		'#'* | '') continue ;;
		"$deb_arch")
			file="$cache/sysroot-debs/$deb_arch/${url##*/}"
			fetch "$url" "$sum" "$file"
			unpack_deb "$file" "$stage"
			;;
		source)
			[ "$name" = pipewire-0.3.65 ] || die "unknown source row $name"
			file="$cache/sysroot-debs/${url##*/}"
			fetch "$url" "$sum" "$file"
			source_dir=$(mktemp -d)
			tar -xzf "$file" -C "$source_dir" --strip-components=1
			write_pipewire_overlay "$stage" "$multiarch" "$source_dir"
			rm -rf "$source_dir"
			;;
		esac
	done <"$debs_lock"
	[ -f "$stage/usr/include/$multiarch/openssl/configuration.h" ] || die "no OpenSSL configuration.h in the $arch sysroot"
	[ -f "$stage/usr/include/stdlib.h" ] || die "no glibc headers in the $arch sysroot"
	rm -rf "$sysroot"
	mv "$stage" "$sysroot"
	printf '%s\n' "$key" >"$sysroot/.complete"
}

write_cmake_toolchain() {
	local triple=$1 arch dest
	arch=${triple%%-*}
	case "$triple" in
	aarch64-unknown-linux-gnu | x86_64-unknown-linux-gnu) ;;
	*) usage ;;
	esac
	dest="$cache/cmake/$triple.cmake"
	mkdir -p "$(dirname "$dest")"
	cat >"$dest" <<EOF
set(CMAKE_SYSTEM_NAME Linux)
set(CMAKE_SYSTEM_PROCESSOR $arch)
set(CMAKE_C_COMPILER $triple-gcc)
set(CMAKE_CXX_COMPILER $triple-g++)
set(CMAKE_SYSROOT $cache/sysroot-linux-$arch)
set(CMAKE_FIND_ROOT_PATH_MODE_PROGRAM NEVER)
set(CMAKE_FIND_ROOT_PATH_MODE_LIBRARY ONLY)
set(CMAKE_FIND_ROOT_PATH_MODE_INCLUDE ONLY)
set(CMAKE_FIND_ROOT_PATH_MODE_PACKAGE ONLY)
EOF
}

tarball_field() {
	awk -v n="$1" -v c="$2" '$1 == n { print $c; found = 1 } END { exit !found }' "$tarballs_lock" ||
		die "no $1 row in $tarballs_lock"
}

host_nasm() {
	local tools archive src
	tools="$cache/cross/nasm-$(tarball_field nasm 2)"
	if [ ! -x "$tools/bin/nasm" ]; then
		archive="$cache/ffmpeg/src/$(tarball_field nasm 5)"
		fetch "$(tarball_field nasm 6)" "$(tarball_field nasm 4)" "$archive"
		src=$(mktemp -d)
		tar -xf "$archive" -C "$src" --strip-components=1
		(
			cd "$src"
			unset MACOSX_DEPLOYMENT_TARGET
			{
				env CC=cc ./configure --prefix="$tools" &&
					make -j"$(sysctl -n hw.ncpu)" &&
					make install
			} >build.log 2>&1 || {
				tail -n 40 build.log >&2
				die "the host nasm build failed"
			}
		)
		rm -rf "$src"
	fi
	printf '%s\n' "$tools/bin"
}

openssl_headers_key() {
	printf '%s %s %s\n' "$(tarball_field openssl 4)" "$1" "${openssl_options[*]}"
}

generate_openssl_headers() {
	local triple=$1 target data_model archive dest work nasm_dir key
	case "$triple" in
	x86_64-pc-windows-msvc) target=VC-WIN64A data_model=SIXTY_FOUR_BIT ;;
	aarch64-pc-windows-msvc) target=VC-WIN64-CLANGASM-ARM data_model=SIXTY_FOUR_BIT ;;
	x86_64-unknown-linux-gnu) target=linux-x86_64 data_model=SIXTY_FOUR_BIT_LONG ;;
	aarch64-unknown-linux-gnu) target=linux-aarch64 data_model=SIXTY_FOUR_BIT_LONG ;;
	*) usage ;;
	esac
	archive="$repo_root/$(tarball_field openssl 6)"
	[ "$(sha256_of "$archive")" = "$(tarball_field openssl 4)" ] || die "sha256 mismatch for $archive"
	dest="$cache/openssl-headers/$triple"
	key=$(openssl_headers_key "$target")
	if [ -f "$dest/.complete" ] && [ "$(cat "$dest/.complete")" = "$key" ]; then
		return
	fi
	nasm_dir=$(host_nasm)
	work=$(mktemp -d)
	tar -xzf "$archive" -C "$work" --strip-components=1
	(
		cd "$work"
		PATH="$nasm_dir:$PATH" CONFIGURE_INSIST=1 perl Configure "$target" "${openssl_options[@]}" >/dev/null
		for template in include/openssl/*.h.in; do
			perl -I. -Mconfigdata util/dofile.pl -oMakefile "$template" >"${template%.in}"
		done
	)
	! grep -l '{-' "$work"/include/openssl/*.h >/dev/null || die "unexpanded template in the $triple OpenSSL headers"
	grep -q "^#  define $data_model\$" "$work/include/openssl/configuration.h" ||
		die "the $triple OpenSSL configuration.h does not define $data_model"
	rm -rf "$dest"
	mkdir -p "$dest"
	cp -R "$work/include" "$dest/include"
	rm -f "$dest"/include/openssl/*.h.in
	rm -rf "$work"
	printf '%s\n' "$key" >"$dest/.complete"
}

resolve_closure() {
	local deb_arch=$1 mirror
	case "$deb_arch" in
	arm64) mirror=http://ports.ubuntu.com/ubuntu-ports ;;
	amd64) mirror=http://archive.ubuntu.com/ubuntu ;;
	*) usage ;;
	esac
	docker run --rm --platform "linux/$deb_arch" ubuntu:22.04 bash -c '
		set -eu
		mirror=$1
		shift
		printf "deb %s jammy main universe\ndeb %s jammy-updates main universe\ndeb %s jammy-security main universe\n" \
			"$mirror" "$mirror" "$mirror" >/etc/apt/sources.list
		apt-get update -qq >/dev/null
		apt-get install -y -qq --no-install-recommends --print-uris "$@" |
			sed -n "s|^.[^ ]*/\([^/ ]*-dev_[^ ]*\.deb\). .*|https://launchpad.net/ubuntu/+archive/primary/+files/\1|p"
	' resolve "$mirror" "${resolve_packages[@]}"
}

[ "$#" -ge 1 ] || usage
case "$1" in
all)
	[ "$#" -eq 1 ] || usage
	install_toolchains
	for triple in "${linux_triples[@]}"; do
		build_sysroot "${triple%%-*}"
		write_cmake_toolchain "$triple"
		generate_openssl_headers "$triple"
	done
	for triple in "${windows_triples[@]}"; do
		generate_openssl_headers "$triple"
	done
	;;
toolchains)
	[ "$#" -eq 1 ] || usage
	install_toolchains
	;;
sysroot)
	[ "$#" -eq 2 ] || usage
	build_sysroot "$2"
	;;
cmake)
	[ "$#" -eq 2 ] || usage
	write_cmake_toolchain "$2"
	;;
openssl-headers)
	[ "$#" -eq 2 ] || usage
	generate_openssl_headers "$2"
	;;
resolve)
	[ "$#" -eq 2 ] || usage
	resolve_closure "$2"
	;;
*) usage ;;
esac
