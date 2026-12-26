#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later

set -euo pipefail
shopt -s inherit_errexit 2>/dev/null || true

usage() {
	cat >&2 <<EOF
usage: $0 <triple>                 build FFmpeg and OpenSSL static for <triple>
       $0 ffmpeg <triple>          build only FFmpeg and its codec libraries for <triple>
       $0 openssl <triple>         build only OpenSSL for <triple>
       $0 headers                  copy the aarch64-apple-darwin FFmpeg include tree for the cross checks
       $0 prefix <triple>          print the FFmpeg prefix of <triple>
       $0 openssl-prefix <triple>  print the OpenSSL prefix of <triple>
       $0 headers-dir              print the shared FFmpeg header prefix
       $0 key <triple>             print the cache key of <triple>
triples: aarch64-apple-darwin x86_64-apple-darwin aarch64-unknown-linux-gnu x86_64-unknown-linux-gnu
         x86_64-pc-windows-msvc aarch64-pc-windows-msvc
windows: run from MSYS2 bash (pacman packages make, pkgconf, perl, diffutils, tar, xz, bzip2) with
         MSYS2_PATH_TYPE=inherit inside a Visual Studio developer environment for the target (vcvarsall
         amd64 or amd64_arm64), with cmake, ninja and msbuild on PATH, a native Windows perl at
         FLUXER_WINDOWS_PERL (default C:/Strawberry/perl/bin/perl.exe), clang-cl, plus armasm64 for aarch64
EOF
	exit 2
}

here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
repo_root=$(cd "$here/../../.." && pwd)
lock_file="$here/tarballs.lock"
check_source="$here/check-ffmpeg.c"
dave_link_lines="$repo_root/fluxer_voice/dave/src/link_lines.rs"
case "$(uname -s)" in
MSYS_NT* | MINGW*) msys=1 ;;
*) msys=0 ;;
esac
cache=${FLUXER_NATIVE_CACHE_DIR:-$repo_root/target/native-cache}
source_mirror=${FLUXER_NATIVE_SOURCE_MIRROR-https://pkgs.fluxer.com/sources/ffmpeg-desktop}
macos_min=13.0
ffmpeg_neutral=/fluxer-ffmpeg
openssl_neutral=/fluxer-openssl
openssl_windows_prefix='C:\fluxer-openssl'
openssl_windows_ctx=fluxer
forbidden_flags=(--enable-version3 --enable-nonfree --enable-libx265 --enable-libopenh264 --enable-libdav1d)
forbidden_symbols='x265_|WelsCreate|dav1d_'
windows_forbidden_imports='mfplat|mf|mfreadwrite|mfcore|d3d11|d3d12|dxgi|nvcuda|nvencodeapi64|amfrt64|amfrtarm64|libmfx64|libvpl|vcruntime140[_0-9a-z]*|msvcp140[_0-9a-z]*|libcrypto[-_0-9a-z]*'
lock_poll_seconds=10
lock_notice_seconds=300
lock_heartbeat_seconds=30
lock_stale_minutes=5
want_ffmpeg=1
want_openssl=1
windows_dynamic_crt='/DEFAULTLIB:"?(MSVCRTD?|MSVCPRTD?|UCRTD?|VCRUNTIMED?|LIBCMTD|LIBCPMTD|LIBUCRTD|LIBVCRUNTIMED)(\.LIB)?"?([[:space:]]|$)|RUNTIMELIBRARY=MD'
windows_functions=(msys_path trimmed_cl winpath write_host_cl setup_windows_toolchain install_gas_preprocessor build_libvpx_msvc svt_av1_windows_args drop_svt_av1_dll_undef build_amf_headers build_openssl_msvc openssl_debug_info_in_objects msvc_args dave_msvc_system_libs build_check_windows no_link_warnings build_check_openssl_windows windows_runs_target dumpbin_of verify_windows_archive verify_windows_image verify_build_windows verify_openssl_build_windows)
linux_functions=(va_loader_source build_va_loader use_va_loader_in_pc verify_va_loader)
macos_functions=(macho_platform_nasm verify_archive_arch verify_macos_platform verify_macos_floor)
triple=''
key_rows=''

die() {
	echo "build-ffmpeg: $*" >&2
	exit 1
}

sha256_of() {
	if command -v sha256sum >/dev/null 2>&1; then
		sha256sum "$@" | cut -d' ' -f1
	else
		shasum -a 256 "$@" | cut -d' ' -f1
	fi
}

foreign_functions() {
	[ "$os" = windows ] || printf '%s\n' "${windows_functions[@]}"
	[ "$os" = linux ] || printf '%s\n' "${linux_functions[@]}"
	[ "$os" = macos ] || printf '%s\n' "${macos_functions[@]}"
}

script_for_os() {
	awk -v names=" $(foreign_functions | tr '\n' ' ')" '
		heredoc != "" { if ($0 == heredoc) heredoc = ""; next }
		skip {
			if ($0 == "}") {
				skip = 0
			} else if (match($0, /(^|[^<])<<'"'"'?[A-Za-z_]+/)) {
				heredoc = substr($0, RSTART, RLENGTH)
				sub(/^[^<]*<<'"'"'?/, "", heredoc)
			}
			next
		}
		/^[a-z0-9_]+\(\) \{$/ && index(names, " " substr($0, 1, length($0) - 4) " ") { skip = 1; next }
		{ print }
	' "${BASH_SOURCE[0]}"
}

key_components() {
	components
	if [ "$arch" = x86_64 ]; then
		echo nasm
	fi
}

cache_key() {
	{
		script_for_os
		awk -v names=" $key_rows " 'NF && index(names, " " $1 " ")' "$lock_file"
		cat "$check_source"
		if [ "$os" = windows ]; then
			awk '/^const MSVC_CRYPTO_SYSTEM_LIBS: / { sub(/\r$/, ""); print }' "$dave_link_lines"
		fi
	} | sha256_of - | cut -c1-16
}

lock_field() {
	local name=$1 column=$2 value
	[ -z "$triple" ] || [[ " $key_rows " == *" $name "* ]] || die "$triple does not use $name"
	value=$(awk -v n="$name" -v c="$column" '$1 == n { print $c; found = 1 } END { exit !found }' "$lock_file") ||
		die "no $name row in $lock_file"
	printf '%s\n' "$value"
}

host_jobs() {
	getconf _NPROCESSORS_ONLN 2>/dev/null || nproc 2>/dev/null || sysctl -n hw.ncpu
}

select_triple() {
	triple=$1
	msvc_arch='' vs_platform='' vpx_arch=''
	case "$triple" in
	aarch64-apple-darwin)
		os=macos arch=aarch64 apple_arch=arm64
		vpx_target=arm64-darwin22-gcc x264_host=aarch64-apple-darwin openssl_target=darwin64-arm64-cc
		;;
	x86_64-apple-darwin)
		os=macos arch=x86_64 apple_arch=x86_64
		vpx_target=x86_64-darwin22-gcc x264_host=x86_64-apple-darwin openssl_target=darwin64-x86_64-cc
		;;
	aarch64-unknown-linux-gnu)
		os=linux arch=aarch64 apple_arch=
		vpx_target=arm64-linux-gcc x264_host=aarch64-unknown-linux-gnu openssl_target=linux-aarch64
		;;
	x86_64-unknown-linux-gnu)
		os=linux arch=x86_64 apple_arch=
		vpx_target=x86_64-linux-gcc x264_host=x86_64-unknown-linux-gnu openssl_target=linux-x86_64
		;;
	x86_64-pc-windows-msvc)
		os=windows arch=x86_64 apple_arch='' msvc_arch=x64 vs_platform=x64 vpx_arch=x86_64-win64
		vpx_target='' x264_host=x86_64-w64-mingw32 openssl_target=VC-WIN64A
		;;
	aarch64-pc-windows-msvc)
		os=windows arch=aarch64 apple_arch='' msvc_arch=arm64 vs_platform=ARM64 vpx_arch=arm64-win64
		vpx_target='' x264_host=aarch64-w64-mingw32 openssl_target=VC-WIN64-CLANGASM-ARM
		;;
	*) usage ;;
	esac
	[ "$os" = windows ] || [ "$msys" = 0 ] || die "$triple does not build in MSYS2"
	local name
	for name in $(foreign_functions); do
		eval "$name() { die \"$name does not run for $triple\"; }"
	done
	key_rows=$(key_components | tr '\n' ' ')
	key=$(cache_key)
	ffmpeg_prefix=${FFMPEG_OUT:-$cache/ffmpeg/$triple/$key}
	openssl_prefix=${OPENSSL_OUT:-$cache/openssl/$triple/$key}
	if [ "$msys" = 1 ]; then
		ffmpeg_prefix=$(msys_path "$ffmpeg_prefix")
		openssl_prefix=$(msys_path "$openssl_prefix")
	fi
}

components() {
	echo ffmpeg x264 libvpx svt-av1 openssl
	if [ "$os" = windows ]; then
		echo amf-headers
	fi
	if [ "$os" != macos ] && [ "$arch" = x86_64 ]; then
		echo libvpl nv-codec-headers
	fi
}

source_urls() {
	local file=$1 sum=$2 source=$3
	if [ -n "$source_mirror" ]; then
		printf '%s\n' "${source_mirror%/}/$sum/$file"
	fi
	printf '%s\n' "$source"
}

download() {
	local file=$1 sum=$2 source=$3 dest=$4 tmp url tried=()
	mkdir -p "$(dirname "$dest")" || die "cannot create $(dirname "$dest")"
	tmp="$dest.part.$$"
	while IFS= read -r url; do
		tried+=("$url")
		rm -f "$tmp"
		if ! curl -fsSL --retry 3 -o "$tmp" "$url"; then
			echo "build-ffmpeg: could not download $url" >&2
			continue
		fi
		if [ "$(sha256_of "$tmp")" != "$sum" ]; then
			echo "build-ffmpeg: sha256 mismatch for $url" >&2
			continue
		fi
		mv "$tmp" "$dest" || die "cannot move $tmp to $dest"
		return 0
	done < <(source_urls "$file" "$sum" "$source")
	rm -f "$tmp"
	die "no source of $file has sha256 $sum, tried ${tried[*]}"
}

fetch() {
	local name=$1 file sum source dest
	file=$(lock_field "$name" 5) || exit 1
	sum=$(lock_field "$name" 4) || exit 1
	source=$(lock_field "$name" 6) || exit 1
	case "$source" in
	https://*)
		dest="$cache/ffmpeg/src/$file"
		if [ ! -f "$dest" ] || [ "$(sha256_of "$dest")" != "$sum" ]; then
			download "$file" "$sum" "$source" "$dest"
		fi
		;;
	*)
		dest="$repo_root/$source"
		[ -f "$dest" ] || die "$dest is missing"
		[ "$(sha256_of "$dest")" = "$sum" ] || die "sha256 mismatch for $dest"
		;;
	esac
	printf '%s\n' "$dest"
}

unpack() {
	local name=$1 archive
	archive=$(fetch "$name") || exit 1
	rm -rf "${work:?}/src/$name" || die "cannot remove $work/src/$name"
	mkdir -p "$work/src/$name" || die "cannot create $work/src/$name"
	tar -xf "$archive" -C "$work/src/$name" --strip-components=1 || die "could not unpack $archive for $name"
	printf '%s\n' "$work/src/$name"
}

assert_allowed_flags() {
	local flag forbidden
	for flag in "$@"; do
		for forbidden in "${forbidden_flags[@]}"; do
			[ "$flag" != "$forbidden" ] || die "forbidden configure flag $flag"
		done
	done
}

logged() {
	local log="$work/logs/$1.log"
	shift
	if ! "$@" >"$log" 2>&1; then
		tail -n 60 "$log" >&2
		die "step failed, full log in $log"
	fi
}

native() {
	MSYS2_ARG_CONV_EXCL='*' "$@"
}

trimmed_cl() {
	local root=$1
	shift
	MSYS2_ENV_CONV_EXCL=CL CL="/d1trimfile:$root" "$@"
}

winpath() {
	cygpath -w "$1"
}

msys_path() {
	cygpath -u "$1"
}

pc_path() {
	if [ "$os" = windows ]; then
		cygpath -m "$1"
	else
		printf '%s\n' "$1"
	fi
}

relocate() {
	local dir=$1 from=$2 to=$3 file
	[ -n "$from" ] || die "relocate needs a path to replace"
	while IFS= read -r file; do
		FROM=$from TO=$to awk '
			BEGIN { from = ENVIRON["FROM"]; to = ENVIRON["TO"] }
			{
				done_text = ""
				rest = $0
				while ((at = index(rest, from)) > 0) {
					done_text = done_text substr(rest, 1, at - 1)
					last = substr(done_text, length(done_text), 1)
					flag = substr(done_text, length(done_text) - 1, 2)
					libpath = substr(done_text, length(done_text) - 8, 9)
					if (done_text == "" || last == "=" || last == "\"" || last == " " || last == "\t" || flag == "-I" || flag == "-L" || libpath == "-libpath:") {
						done_text = done_text to
					} else {
						done_text = done_text from
					}
					rest = substr(rest, at + length(from))
				}
				print done_text rest
			}
		' "$file" >"$file.relocated"
		mv "$file.relocated" "$file"
	done < <(
		find "$dir/lib/pkgconfig" -maxdepth 1 -type f -name '*.pc' 2>/dev/null
		find "$dir/lib/cmake" -type f 2>/dev/null
	)
}

lock_host() {
	uname -n
}

lock_owner() {
	local host pid
	if read -r host pid _ 2>/dev/null <"$1/owner" && [ -n "$pid" ]; then
		echo "pid $pid on $host"
	else
		echo "no recorded owner"
	fi
}

lock_heartbeat_fresh() {
	[ -n "$(find "$1" -mmin "-$lock_stale_minutes" 2>/dev/null)" ]
}

process_start() {
	local pid=$1 stat fields=()
	if [ -r "/proc/$pid/stat" ] && stat=$(cat "/proc/$pid/stat" 2>/dev/null) && [ -n "$stat" ]; then
		read -r -a fields <<<"${stat##*) }"
		printf '%s\n' "${fields[19]:-}"
		return
	fi
	LC_ALL=C TZ=UTC0 ps -o lstart= -p "$pid" 2>/dev/null | awk '{ $1 = $1; gsub(/ /, "_"); print }'
}

lock_is_stale() {
	local dir=$1 host pid start current
	[ -d "$dir" ] || return 1
	if read -r host pid _ start 2>/dev/null <"$dir/owner" && [ "$host" = "$(lock_host)" ] && [ -n "$pid" ]; then
		if ! ps -p "$pid" >/dev/null 2>&1; then
			return 0
		fi
		if [ -n "$start" ]; then
			current=$(process_start "$pid")
			if [ -n "$current" ]; then
				[ "$current" != "$start" ]
				return
			fi
		fi
	fi
	! lock_heartbeat_fresh "$dir"
}

break_stale_lock() {
	local dir=$1 breaker="$1.break"
	if ! mkdir "$breaker" 2>/dev/null; then
		if [ -n "$(find "$breaker" -prune -mmin +1 2>/dev/null)" ]; then
			rmdir "$breaker" 2>/dev/null || true
		fi
		sleep 1
		return
	fi
	if lock_is_stale "$dir"; then
		echo "build-ffmpeg: removing stale lock $dir, $(lock_owner "$dir"), no heartbeat for $lock_stale_minutes minutes or holder gone" >&2
		rm -rf "$dir"
	fi
	rmdir "$breaker"
}

start_lock_heartbeat() {
	local dir=$1 owner=$$ token=$lock_token
	(
		while [ "$(cat "$dir/owner" 2>/dev/null)" = "$token" ] && ps -p "$owner" >/dev/null 2>&1; do
			touch "$dir/heartbeat" 2>/dev/null || exit 0
			sleep "$lock_heartbeat_seconds"
		done
	) </dev/null >/dev/null 2>&1 &
	lock_heartbeat_pid=$!
}

assert_lock_held() {
	[ -n "${held_lock:-}" ] || return 0
	[ "$(cat "$held_lock/owner" 2>/dev/null)" = "$lock_token" ] ||
		die "lost $held_lock to $(lock_owner "$held_lock") before $1, stopping without touching the cache"
}

acquire_lock() {
	local dir=$1 waited=0
	mkdir -p "$(dirname "$dir")"
	lock_token="$(lock_host) $$ $(date +%s)-$RANDOM-$RANDOM $(process_start $$)"
	lock_token=${lock_token% }
	until mkdir "$dir" 2>/dev/null; do
		if lock_is_stale "$dir"; then
			break_stale_lock "$dir"
			continue
		fi
		if [ $((waited % lock_notice_seconds)) = 0 ]; then
			echo "build-ffmpeg: waiting for $dir, held by $(lock_owner "$dir"), waited ${waited}s" >&2
		fi
		sleep "$lock_poll_seconds"
		waited=$((waited + lock_poll_seconds))
	done
	printf '%s\n' "$lock_token" >"$dir/owner.$$"
	mv "$dir/owner.$$" "$dir/owner"
	held_lock=$dir
	start_lock_heartbeat "$dir"
}

release_lock() {
	if [ -n "${lock_heartbeat_pid:-}" ]; then
		kill "$lock_heartbeat_pid" 2>/dev/null || true
		wait "$lock_heartbeat_pid" 2>/dev/null || true
		lock_heartbeat_pid=
	fi
	if [ -n "${held_lock:-}" ]; then
		if [ "$(cat "$held_lock/owner" 2>/dev/null)" = "$lock_token" ]; then
			rm -rf "$held_lock"
		fi
		held_lock=
	fi
}

require_tools() {
	local tool missing=()
	for tool in "$@"; do
		command -v "$tool" >/dev/null 2>&1 || missing+=("$tool")
	done
	[ "${#missing[@]}" = 0 ] || die "$triple needs ${missing[*]} on PATH"
}

write_host_cl() {
	local host_cl
	host_cl="$(cygpath -u "$VCToolsInstallDir")bin/Hostx64/x64/cl.exe"
	[ -x "$host_cl" ] || die "no x64 host cl.exe at $host_cl"
	{
		printf '%s\n' '#!/usr/bin/env bash'
		printf '%s\n' 'LIB=$(printf "%s" "$LIB" | sed -E "s/\\\\(arm64|ARM64)(;|\$)/\\\\x64\\2/g")'
		printf 'export LIB\nexec %q "$@"\n' "$host_cl"
	} >"$work/tools/bin/host-cl"
	chmod +x "$work/tools/bin/host-cl"
}

setup_windows_toolchain() {
	local vs_major
	[ "$msys" = 1 ] || die "$triple builds in MSYS2 on Windows only, this host checks it cross-target"
	require_tools cl.exe clang-cl.exe lib.exe link.exe dumpbin.exe nmake.exe msbuild.exe cmake ninja make pkg-config perl cygpath
	if [ "$arch" = aarch64 ]; then
		require_tools armasm64.exe
	fi
	[ "${VSCMD_ARG_TGT_ARCH:-}" = "$msvc_arch" ] ||
		die "$triple needs a Visual Studio developer environment targeting $msvc_arch, found '${VSCMD_ARG_TGT_ARCH:-none}'"
	vs_major=${VisualStudioVersion:-}
	vs_major=${vs_major%%.*}
	case "$vs_major" in
	17 | 18) vpx_target="$vpx_arch-vs$vs_major" ;;
	*) die "$triple needs Visual Studio 2022 or newer, VisualStudioVersion is '${VisualStudioVersion:-unset}'" ;;
	esac
	win_perl=${FLUXER_WINDOWS_PERL:-/c/Strawberry/perl/bin/perl.exe}
	[ "$("$win_perl" -e 'print $^O' 2>/dev/null)" = MSWin32 ] ||
		die "$win_perl is not a native Windows perl, set FLUXER_WINDOWS_PERL"
	unset MAKEFLAGS MFLAGS MAKELEVEL
	cflags="-MT"
	ldflags=""
}

setup_toolchain() {
	jobs=$(host_jobs)
	cflags=""
	ldflags=""
	if [ "$os" = macos ]; then
		[ "$(uname -s)" = Darwin ] || die "$triple builds on macOS only"
		export MACOSX_DEPLOYMENT_TARGET=$macos_min
		cflags="-arch $apple_arch -mmacosx-version-min=$macos_min"
		ldflags="-arch $apple_arch -mmacosx-version-min=$macos_min"
		export CC=clang CXX=clang++
	elif [ "$os" = linux ]; then
		[ "$(uname -s)" = Linux ] || die "$triple builds on Linux only, this host checks it cross-target"
		[ "$(uname -m)" = "$arch" ] || die "$triple builds natively on a $arch Linux host only"
		export CC=${CC:-cc} CXX=${CXX:-c++}
	else
		setup_windows_toolchain
	fi
	if [ "$os" != windows ]; then
		cflags="${cflags:+$cflags }-fPIC"
	fi
	if [ "$os" = linux ] && [ "$arch" = aarch64 ]; then
		cflags="$cflags -mno-outline-atomics"
	fi
	ffmpeg_stage="$work/stage$ffmpeg_neutral"
	openssl_stage="$work/openssl-stage$openssl_neutral"
	mkdir -p "$ffmpeg_stage" "$work/tools/bin"
	export PATH="$work/tools/bin:$PATH"
	use_pkg_config "$ffmpeg_stage"
}

use_pkg_config() {
	export PKG_CONFIG_PATH="$1/lib/pkgconfig"
	if [ "$os" != linux ]; then
		export PKG_CONFIG_LIBDIR="$1/lib/pkgconfig"
	fi
}

staged() {
	relocate "$ffmpeg_stage" "$ffmpeg_neutral" "$(pc_path "$ffmpeg_stage")"
}

build_nasm() {
	local src tools="$work/tools"
	src=$(unpack nasm)
	if [ "$os" = windows ]; then
		(
			cd "$src"
			logged nasm-build native nmake.exe -nologo -f Mkfiles/msvc.mak "PERL=$(winpath "$win_perl")" nasm.exe
		)
		cp "$src/nasm.exe" "$tools/bin/nasm.exe"
		nasm_bin="$tools/bin/nasm.exe"
		return
	fi
	local prefix=$tools
	if [ "$os" = macos ]; then
		prefix="$tools/nasm"
	fi
	(
		cd "$src"
		unset MACOSX_DEPLOYMENT_TARGET
		logged nasm-configure env CC=cc ./configure --prefix="$prefix"
		logged nasm-build make -j"$jobs"
		logged nasm-install make install
	)
	nasm_bin="$tools/bin/nasm"
	if [ "$os" = macos ]; then
		macho_platform_nasm "$prefix/bin/nasm" >"$nasm_bin"
		chmod +x "$nasm_bin"
	fi
}

macho_platform_nasm() {
	local real=$1
	cat <<EOF
#!/usr/bin/env bash
set -euo pipefail
"$real" "\$@"
out= format= prev=
for arg in "\$@"; do
	case "\$prev" in
	-o) out=\$arg ;;
	-f) format=\$arg ;;
	esac
	case "\$arg" in
	-o?*) out=\${arg#-o} ;;
	-f?*) format=\${arg#-f} ;;
	esac
	prev=\$arg
done
case "\$format" in
macho*) ;;
*) exit 0 ;;
esac
[ -n "\$out" ] && [ -f "\$out" ] || exit 0
[ "\$(od -An -N4 -tx1 "\$out" | tr -d ' \\n')" = cffaedfe ] || exit 0
if otool -l "\$out" | grep -Eq 'cmd (LC_BUILD_VERSION|LC_VERSION_MIN_MACOSX)\$'; then
	exit 0
fi
clang -r -arch $apple_arch -mmacosx-version-min=$macos_min -Wl,-keep_private_externs -nostdlib "\$out" -o "\$out.platform"
mv "\$out.platform" "\$out"
EOF
}

install_gas_preprocessor() {
	[ -f "$work/src/x264/tools/gas-preprocessor.pl" ] || die "x264 tarball has no tools/gas-preprocessor.pl"
	cp "$work/src/x264/tools/gas-preprocessor.pl" "$work/tools/bin/gas-preprocessor.pl"
	chmod +x "$work/tools/bin/gas-preprocessor.pl"
}

build_x264() {
	local src pic=(--enable-pic) x264_cc=()
	src=$(unpack x264)
	if [ "$os" = windows ]; then
		pic=()
		x264_cc=(CC=cl)
		if [ "$arch" = aarch64 ]; then
			install_gas_preprocessor
		fi
	fi
	(
		cd "$src"
		if [ "$arch" = x86_64 ]; then
			export AS=$nasm_bin
		fi
		logged x264-configure env ${x264_cc[@]+"${x264_cc[@]}"} ./configure \
			--prefix="$ffmpeg_neutral" --host="$x264_host" --enable-static ${pic[@]+"${pic[@]}"} --disable-cli \
			--disable-opencl --disable-avs --disable-swscale --disable-lavf --disable-ffms --disable-gpac --disable-lsmash \
			--extra-cflags="$cflags" --extra-ldflags="$ldflags"
		logged x264-build make -j"$jobs"
		logged x264-install make DESTDIR="$work/stage" install-lib-static
	)
	staged
}

build_libvpx() {
	local src as_flags=()
	src=$(unpack libvpx)
	if [ "$arch" = x86_64 ]; then
		as_flags=(--as=nasm)
	fi
	if [ "$os" = windows ]; then
		build_libvpx_msvc "$src"
		return
	fi
	(
		cd "$src"
		mkdir -p out
		cd out
		logged libvpx-configure ../configure \
			--prefix="$ffmpeg_neutral" --target="$vpx_target" ${as_flags[@]+"${as_flags[@]}"} \
			--enable-static --disable-shared --enable-pic --enable-vp8 --enable-vp9 \
			--disable-vp8-decoder --disable-vp9-decoder --enable-multithread --enable-runtime-cpu-detect \
			--disable-examples --disable-tools --disable-docs --disable-unit-tests --disable-install-bins \
			--disable-install-srcs --disable-debug --extra-cflags="$cflags" --extra-cxxflags="$cflags"
		logged libvpx-build make -j"$jobs"
		logged libvpx-install make DESTDIR="$work/stage" install
	)
	staged
}

build_libvpx_msvc() {
	local src=$1 as_flags=() version built props="$work/build/libvpx-z7.props"
	if [ "$arch" = x86_64 ]; then
		as_flags=(--as=nasm)
	fi
	cat >"$props" <<'EOF'
<Project xmlns="http://schemas.microsoft.com/developer/msbuild/2003">
  <ItemDefinitionGroup>
    <ClCompile>
      <DebugInformationFormat>OldStyle</DebugInformationFormat>
    </ClCompile>
  </ItemDefinitionGroup>
</Project>
EOF
	(
		cd "$src"
		mkdir -p out
		cd out
		logged libvpx-configure ../configure \
			--prefix="$ffmpeg_neutral" --target="$vpx_target" ${as_flags[@]+"${as_flags[@]}"} \
			--enable-static --disable-shared --enable-static-msvcrt --enable-vp8 --enable-vp9 \
			--disable-vp8-decoder --disable-vp9-decoder --enable-multithread --enable-runtime-cpu-detect \
			--disable-examples --disable-tools --disable-docs --disable-unit-tests --disable-install-bins \
			--disable-install-srcs --disable-debug --disable-debug-libs
		logged libvpx-generate make NO_LAUNCH_DEVENV=1 -j"$jobs"
		logged libvpx-build native msbuild.exe vpx.vcxproj -m -nologo -t:Build \
			-p:Configuration=Release "-p:Platform=$vs_platform" -p:WholeProgramOptimization=false \
			"-p:ForceImportBeforeCppTargets=$(winpath "$props")"
		logged libvpx-install make NO_LAUNCH_DEVENV=1 DESTDIR="$work/stage" install
	)
	built="$ffmpeg_stage/lib/$vs_platform/vpxmt.lib"
	[ -f "$built" ] || die "libvpx did not install $built"
	mv "$built" "$ffmpeg_stage/lib/vpx.lib"
	rm -rf "${ffmpeg_stage:?}/lib/$vs_platform"
	version=$(lock_field libvpx 2)
	mkdir -p "$ffmpeg_stage/lib/pkgconfig"
	cat >"$ffmpeg_stage/lib/pkgconfig/vpx.pc" <<EOF
prefix=$(pc_path "$ffmpeg_stage")
exec_prefix=\${prefix}
libdir=\${prefix}/lib
includedir=\${prefix}/include

Name: vpx
Description: WebM Project VPx codec implementation
Version: $version
Requires:
Conflicts:
Libs: -L\${libdir} -lvpx
Cflags: -I\${includedir}
EOF
}

cmake_common() {
	local args=(
		-DCMAKE_BUILD_TYPE=Release
		-DCMAKE_INSTALL_LIBDIR=lib
		-DCMAKE_POSITION_INDEPENDENT_CODE=ON
		-DBUILD_SHARED_LIBS=OFF
	)
	if [ "$os" = windows ]; then
		args+=(
			-G Ninja
			-DCMAKE_INSTALL_PREFIX="$(pc_path "$ffmpeg_stage")"
			-DCMAKE_PREFIX_PATH="$(pc_path "$ffmpeg_stage")"
			-DCMAKE_MSVC_RUNTIME_LIBRARY=MultiThreaded
			-DCMAKE_POLICY_DEFAULT_CMP0091=NEW
		)
	else
		args+=(-DCMAKE_INSTALL_PREFIX="$ffmpeg_neutral" -DCMAKE_PREFIX_PATH="$ffmpeg_stage")
	fi
	if [ "$os" = macos ]; then
		args+=(-DCMAKE_OSX_ARCHITECTURES="$apple_arch" -DCMAKE_OSX_DEPLOYMENT_TARGET="$macos_min")
	fi
	printf '%s\n' "${args[@]}"
}

cmake_install() {
	local name=$1 build=$2
	if [ "$os" = windows ]; then
		logged "$name-install" native cmake --install "$(pc_path "$build")"
	else
		logged "$name-install" env DESTDIR="$work/stage" cmake --install "$build"
	fi
}

source_relative_nasm() {
	local wrapper="$work/tools/source-relative/nasm"
	mkdir -p "$(dirname "$wrapper")"
	cat >"$wrapper" <<EOF
#!/usr/bin/env bash
set -euo pipefail
up=
case "\$PWD/" in
"$work"/*)
	IFS=/ read -r -a parts <<<"\${PWD#"$work"}"
	for part in "\${parts[@]}"; do
		[ -z "\$part" ] || up="../\$up"
	done
	;;
esac
args=()
for arg in "\$@"; do
	case "\$arg" in
	"$work"/src/*) args+=("\$up\${arg#"$work"/}") ;;
	*) args+=("\$arg") ;;
	esac
done
exec "$nasm_bin" "\${args[@]}"
EOF
	chmod +x "$wrapper"
	printf '%s\n' "$wrapper"
}

svt_av1_windows_args() {
	local src=$1 target="$arch-pc-windows-msvc" cflags
	cflags="/clang:-ffile-prefix-map=$(pc_path "$src")=svt-av1"
	if [ "$arch" = aarch64 ]; then
		cflags="$cflags /clang:-march=armv8-a+crc"
	fi
	printf '%s\n' -DCMAKE_C_COMPILER=clang-cl -DCMAKE_CXX_COMPILER=clang-cl \
		"-DCMAKE_C_COMPILER_TARGET=$target" "-DCMAKE_CXX_COMPILER_TARGET=$target" \
		"-DCMAKE_C_FLAGS=$cflags" "-DCMAKE_CXX_FLAGS=$cflags"
	if [ "$arch" = x86_64 ]; then
		printf '%s\n' "-DCMAKE_ASM_NASM_COMPILER=$(pc_path "$nasm_bin")"
	else
		printf '%s\n' -DCMAKE_SYSTEM_NAME=Windows -DCMAKE_SYSTEM_PROCESSOR=ARM64 \
			-DCMAKE_ASM_COMPILER=clang-cl "-DCMAKE_ASM_COMPILER_TARGET=$target" \
			-DENABLE_NEON_DOTPROD=OFF -DENABLE_NEON_I8MM=OFF -DENABLE_SVE=OFF -DENABLE_SVE2=OFF
	fi
}

build_svt_av1() {
	local src common=() extra=() line
	src=$(unpack svt-av1)
	while IFS= read -r line; do common+=("$line"); done < <(cmake_common)
	if [ "$os" = windows ]; then
		while IFS= read -r line; do extra+=("$line"); done < <(svt_av1_windows_args "$src")
		logged svt-av1-configure native cmake -S "$(pc_path "$src")" -B "$(pc_path "$work/build/svt-av1")" \
			"${common[@]}" "${extra[@]}" \
			-DBUILD_APPS=OFF -DBUILD_TESTING=OFF -DSVT_AV1_LTO=OFF -DNATIVE=OFF -DREPRODUCIBLE_BUILDS=ON
		logged svt-av1-build native cmake --build "$(pc_path "$work/build/svt-av1")" --parallel "$jobs"
		cmake_install svt-av1 "$work/build/svt-av1"
		drop_svt_av1_dll_undef
		return
	fi
	if [ "$arch" = x86_64 ]; then
		extra=(-DCMAKE_ASM_NASM_COMPILER="$(source_relative_nasm)")
	fi
	logged svt-av1-configure cmake -S "$src" -B "$work/build/svt-av1" "${common[@]}" ${extra[@]+"${extra[@]}"} \
		-DCMAKE_C_FLAGS="-ffile-prefix-map=$src=svt-av1" -DCMAKE_CXX_FLAGS="-ffile-prefix-map=$src=svt-av1" \
		-DBUILD_APPS=OFF -DBUILD_TESTING=OFF -DSVT_AV1_LTO=OFF -DNATIVE=OFF -DREPRODUCIBLE_BUILDS=ON
	logged svt-av1-build cmake --build "$work/build/svt-av1" --parallel "$jobs"
	cmake_install svt-av1 "$work/build/svt-av1"
	staged
}

drop_svt_av1_dll_undef() {
	local pc="$ffmpeg_stage/lib/pkgconfig/SvtAv1Enc.pc"
	[ -f "$pc" ] || die "SVT-AV1 did not install $pc"
	sed -E -e '/^Cflags\.private:/s/[[:space:]]+-UEB_DLL([[:space:]]|$)/\1/' -e '/^Cflags\.private:[[:space:]]*\r?$/d' "$pc" >"$pc.static"
	mv "$pc.static" "$pc"
	! grep -q -- '-UEB_DLL' "$pc" || die "$pc still passes -UEB_DLL"
}

build_libvpl() {
	local src common=() line pc
	src=$(unpack libvpl)
	while IFS= read -r line; do common+=("$line"); done < <(cmake_common)
	if [ "$os" = windows ]; then
		logged libvpl-configure native cmake -S "$(pc_path "$src")" -B "$(pc_path "$work/build/libvpl")" "${common[@]}" \
			-DCMAKE_C_COMPILER=cl -DCMAKE_CXX_COMPILER=cl -DUSE_MSVC_STATIC_RUNTIME=ON \
			-DBUILD_TESTS=OFF -DBUILD_EXAMPLES=OFF -DBUILD_TOOLS=OFF -DBUILD_EXPERIMENTAL=OFF
		logged libvpl-build native cmake --build "$(pc_path "$work/build/libvpl")" --parallel "$jobs"
		cmake_install libvpl "$work/build/libvpl"
		pc="$ffmpeg_stage/lib/pkgconfig/vpl.pc"
		[ -f "$pc" ] || die "libvpl did not install $pc"
		if grep -q '^Libs.private:' "$pc"; then
			sed 's/^Libs.private:\(.*\)$/Libs.private:\1 -ladvapi32 -lole32/' "$pc" >"$pc.windows"
		else
			{
				cat "$pc"
				echo "Libs.private: -ladvapi32 -lole32"
			} >"$pc.windows"
		fi
		mv "$pc.windows" "$pc"
		return
	fi
	logged libvpl-configure cmake -S "$src" -B "$work/build/libvpl" "${common[@]}" \
		-DCMAKE_C_FLAGS="-ffile-prefix-map=$src=libvpl" -DCMAKE_CXX_FLAGS="-ffile-prefix-map=$src=libvpl" \
		-DCXX_LIB=-lstdc++ -DBUILD_TESTS=OFF -DBUILD_EXAMPLES=OFF -DBUILD_TOOLS=OFF -DBUILD_EXPERIMENTAL=OFF
	logged libvpl-build cmake --build "$work/build/libvpl" --parallel "$jobs"
	cmake_install libvpl "$work/build/libvpl"
	staged
}

build_nv_codec_headers() {
	local src
	src=$(unpack nv-codec-headers)
	logged nv-codec-headers-install make -C "$src" OS= PREFIX="$ffmpeg_neutral" LIBDIR=lib DESTDIR="$work/stage" install
	staged
}

build_amf_headers() {
	local src
	src=$(unpack amf-headers)
	[ -f "$src/AMF/core/Version.h" ] || die "AMF header tarball has no AMF/core/Version.h"
	mkdir -p "$ffmpeg_stage/include"
	cp -R "$src/AMF" "$ffmpeg_stage/include/AMF"
}

va_loader_source() {
	cat <<'EOF'
#define _GNU_SOURCE
#include <dlfcn.h>
#include <errno.h>
#include <pthread.h>
#include <stddef.h>
#include <stdint.h>

#pragma GCC visibility push(hidden)
#include <va/va.h>
#include <va/va_drm.h>
#if VA_CHECK_VERSION(1, 0, 0)
#include <va/va_str.h>
#endif
#include <xf86drm.h>

enum fluxer_va_library { FLUXER_LIBVA, FLUXER_LIBVA_DRM, FLUXER_LIBDRM, FLUXER_LIBRARY_COUNT };

static const char *const fluxer_va_library_names[FLUXER_LIBRARY_COUNT] = {
	"libva.so.2",
	"libva-drm.so.2",
	"libdrm.so.2",
};

static const int fluxer_va_library_group[FLUXER_LIBRARY_COUNT] = { 0, 0, 1 };

#define FLUXER_VA_CORE(X, V) \
	X(FLUXER_LIBVA, VAStatus, vaInitialize, (VADisplay dpy, int *major, int *minor), (dpy, major, minor), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaTerminate, (VADisplay dpy), (dpy), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, const char *, vaQueryVendorString, (VADisplay dpy), (dpy), NULL) \
	X(FLUXER_LIBVA, const char *, vaErrorStr, (VAStatus status), (status), "libva is not available") \
	X(FLUXER_LIBVA, int, vaMaxNumProfiles, (VADisplay dpy), (dpy), 0) \
	X(FLUXER_LIBVA, int, vaMaxNumEntrypoints, (VADisplay dpy), (dpy), 0) \
	X(FLUXER_LIBVA, int, vaMaxNumImageFormats, (VADisplay dpy), (dpy), 0) \
	X(FLUXER_LIBVA, VAStatus, vaQueryConfigProfiles, (VADisplay dpy, VAProfile *profiles, int *count), (dpy, profiles, count), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaQueryConfigEntrypoints, (VADisplay dpy, VAProfile profile, VAEntrypoint *entrypoints, int *count), (dpy, profile, entrypoints, count), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaGetConfigAttributes, (VADisplay dpy, VAProfile profile, VAEntrypoint entrypoint, VAConfigAttrib *attributes, int count), (dpy, profile, entrypoint, attributes, count), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaCreateConfig, (VADisplay dpy, VAProfile profile, VAEntrypoint entrypoint, VAConfigAttrib *attributes, int count, VAConfigID *config), (dpy, profile, entrypoint, attributes, count, config), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaDestroyConfig, (VADisplay dpy, VAConfigID config), (dpy, config), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaQuerySurfaceAttributes, (VADisplay dpy, VAConfigID config, VASurfaceAttrib *attributes, unsigned int *count), (dpy, config, attributes, count), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaCreateSurfaces, (VADisplay dpy, unsigned int format, unsigned int width, unsigned int height, VASurfaceID *surfaces, unsigned int count, VASurfaceAttrib *attributes, unsigned int attribute_count), (dpy, format, width, height, surfaces, count, attributes, attribute_count), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaDestroySurfaces, (VADisplay dpy, VASurfaceID *surfaces, int count), (dpy, surfaces, count), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaCreateContext, (VADisplay dpy, VAConfigID config, int width, int height, int flag, VASurfaceID *targets, int target_count, VAContextID *context), (dpy, config, width, height, flag, targets, target_count, context), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaDestroyContext, (VADisplay dpy, VAContextID context), (dpy, context), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaCreateBuffer, (VADisplay dpy, VAContextID context, VABufferType type, unsigned int size, unsigned int count, void *data, VABufferID *buffer), (dpy, context, type, size, count, data, buffer), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaDestroyBuffer, (VADisplay dpy, VABufferID buffer), (dpy, buffer), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaMapBuffer, (VADisplay dpy, VABufferID buffer, void **data), (dpy, buffer, data), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaUnmapBuffer, (VADisplay dpy, VABufferID buffer), (dpy, buffer), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaBeginPicture, (VADisplay dpy, VAContextID context, VASurfaceID target), (dpy, context, target), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaRenderPicture, (VADisplay dpy, VAContextID context, VABufferID *buffers, int count), (dpy, context, buffers, count), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaEndPicture, (VADisplay dpy, VAContextID context), (dpy, context), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaSyncSurface, (VADisplay dpy, VASurfaceID target), (dpy, target), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaQueryImageFormats, (VADisplay dpy, VAImageFormat *formats, int *count), (dpy, formats, count), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaCreateImage, (VADisplay dpy, VAImageFormat *format, int width, int height, VAImage *image), (dpy, format, width, height, image), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaDestroyImage, (VADisplay dpy, VAImageID image), (dpy, image), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaGetImage, (VADisplay dpy, VASurfaceID surface, int x, int y, unsigned int width, unsigned int height, VAImageID image), (dpy, surface, x, y, width, height, image), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaPutImage, (VADisplay dpy, VASurfaceID surface, VAImageID image, int src_x, int src_y, unsigned int src_width, unsigned int src_height, int dest_x, int dest_y, unsigned int dest_width, unsigned int dest_height), (dpy, surface, image, src_x, src_y, src_width, src_height, dest_x, dest_y, dest_width, dest_height), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaDeriveImage, (VADisplay dpy, VASurfaceID surface, VAImage *image), (dpy, surface, image), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaGetDisplayAttributes, (VADisplay dpy, VADisplayAttribute *attributes, int count), (dpy, attributes, count), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA_DRM, VADisplay, vaGetDisplayDRM, (int fd), (fd), NULL) \
	X(FLUXER_LIBDRM, drmVersionPtr, drmGetVersion, (int fd), (fd), NULL) \
	V(FLUXER_LIBDRM, drmFreeVersion, (drmVersionPtr version), (version)) \
	X(FLUXER_LIBDRM, int, drmGetDevice, (int fd, drmDevicePtr *device), (fd, device), -ENOSYS) \
	V(FLUXER_LIBDRM, drmFreeDevice, (drmDevicePtr *device), (device)) \
	X(FLUXER_LIBDRM, int, drmGetNodeTypeFromFd, (int fd), (fd), (errno = ENOSYS, -1)) \
	X(FLUXER_LIBDRM, char *, drmGetRenderDeviceNameFromFd, (int fd), (fd), NULL)

#if VA_CHECK_VERSION(0, 36, 0)
#define FLUXER_VA_0_36(X, V) \
	X(FLUXER_LIBVA, VAStatus, vaAcquireBufferHandle, (VADisplay dpy, VABufferID buffer, VABufferInfo *info), (dpy, buffer, info), VA_STATUS_ERROR_UNIMPLEMENTED) \
	X(FLUXER_LIBVA, VAStatus, vaReleaseBufferHandle, (VADisplay dpy, VABufferID buffer), (dpy, buffer), VA_STATUS_ERROR_UNIMPLEMENTED)
#else
#define FLUXER_VA_0_36(X, V)
#endif

#if VA_CHECK_VERSION(0, 38, 0)
#define FLUXER_VA_0_38(X, V) \
	X(FLUXER_LIBVA, VAStatus, vaSetDriverName, (VADisplay dpy, char *driver_name), (dpy, driver_name), VA_STATUS_ERROR_UNIMPLEMENTED)
#else
#define FLUXER_VA_0_38(X, V)
#endif

#if VA_CHECK_VERSION(1, 0, 0)
#define FLUXER_VA_1_0(X, V) \
	X(FLUXER_LIBVA, VAMessageCallback, vaSetErrorCallback, (VADisplay dpy, VAMessageCallback callback, void *user_context), (dpy, callback, user_context), NULL) \
	X(FLUXER_LIBVA, VAMessageCallback, vaSetInfoCallback, (VADisplay dpy, VAMessageCallback callback, void *user_context), (dpy, callback, user_context), NULL) \
	X(FLUXER_LIBVA, const char *, vaProfileStr, (VAProfile profile), (profile), "<unknown profile>") \
	X(FLUXER_LIBVA, const char *, vaEntrypointStr, (VAEntrypoint entrypoint), (entrypoint), "<unknown entrypoint>")
#else
#define FLUXER_VA_1_0(X, V)
#endif

#if VA_CHECK_VERSION(1, 1, 0)
#define FLUXER_VA_1_1(X, V) \
	X(FLUXER_LIBVA, VAStatus, vaExportSurfaceHandle, (VADisplay dpy, VASurfaceID surface, uint32_t mem_type, uint32_t flags, void *descriptor), (dpy, surface, mem_type, flags, descriptor), VA_STATUS_ERROR_UNIMPLEMENTED)
#else
#define FLUXER_VA_1_1(X, V)
#endif

#if VA_CHECK_VERSION(1, 9, 0)
#define FLUXER_VA_1_9(X, V) \
	X(FLUXER_LIBVA, VAStatus, vaSyncBuffer, (VADisplay dpy, VABufferID buffer, uint64_t timeout_ns), (dpy, buffer, timeout_ns), VA_STATUS_ERROR_UNIMPLEMENTED)
#else
#define FLUXER_VA_1_9(X, V)
#endif

#if VA_CHECK_VERSION(1, 21, 0)
#define FLUXER_VA_1_21(X, V) \
	X(FLUXER_LIBVA, VAStatus, vaMapBuffer2, (VADisplay dpy, VABufferID buffer, void **data, uint32_t flags), (dpy, buffer, data, flags), VA_STATUS_ERROR_UNIMPLEMENTED)
#else
#define FLUXER_VA_1_21(X, V)
#endif

#define FLUXER_VA_ALL(X, V) \
	FLUXER_VA_CORE(X, V) \
	FLUXER_VA_0_36(X, V) \
	FLUXER_VA_0_38(X, V) \
	FLUXER_VA_1_0(X, V) \
	FLUXER_VA_1_1(X, V) \
	FLUXER_VA_1_9(X, V) \
	FLUXER_VA_1_21(X, V)

#define FLUXER_VA_INDEX(library, ret, name, params, args, fail) FLUXER_VA_INDEX_##name,
#define FLUXER_VA_INDEX_VOID(library, name, params, args) FLUXER_VA_INDEX_##name,
enum fluxer_va_index { FLUXER_VA_ALL(FLUXER_VA_INDEX, FLUXER_VA_INDEX_VOID) FLUXER_VA_SYMBOL_COUNT };

struct fluxer_va_symbol {
	int library;
	const char *name;
};

#define FLUXER_VA_ENTRY(library, ret, name, params, args, fail) { library, #name },
#define FLUXER_VA_ENTRY_VOID(library, name, params, args) { library, #name },
static const struct fluxer_va_symbol fluxer_va_symbols[FLUXER_VA_SYMBOL_COUNT] = {
	FLUXER_VA_ALL(FLUXER_VA_ENTRY, FLUXER_VA_ENTRY_VOID)
};

static pthread_once_t fluxer_va_once = PTHREAD_ONCE_INIT;
static void *fluxer_va_functions[FLUXER_VA_SYMBOL_COUNT];

static void fluxer_va_load(void)
{
	void *handles[FLUXER_LIBRARY_COUNT];
	void *resolved[FLUXER_VA_SYMBOL_COUNT];
	int group_ready[2] = { 1, 1 };
	int library;
	int index;

	for (library = 0; library < FLUXER_LIBRARY_COUNT; library++) {
		handles[library] = dlopen(fluxer_va_library_names[library], RTLD_NOW | RTLD_GLOBAL);
		if (!handles[library])
			group_ready[fluxer_va_library_group[library]] = 0;
	}
	for (index = 0; index < FLUXER_VA_SYMBOL_COUNT; index++) {
		library = fluxer_va_symbols[index].library;
		resolved[index] = handles[library] ? dlsym(handles[library], fluxer_va_symbols[index].name) : NULL;
		if (!resolved[index])
			group_ready[fluxer_va_library_group[library]] = 0;
	}
	for (index = 0; index < FLUXER_VA_SYMBOL_COUNT; index++) {
		library = fluxer_va_symbols[index].library;
		fluxer_va_functions[index] = group_ready[fluxer_va_library_group[library]] ? resolved[index] : NULL;
	}
	for (library = 0; library < FLUXER_LIBRARY_COUNT; library++) {
		if (handles[library] && !group_ready[fluxer_va_library_group[library]])
			dlclose(handles[library]);
	}
}

static void *fluxer_va_function(int index)
{
	if (pthread_once(&fluxer_va_once, fluxer_va_load) != 0)
		return NULL;
	return fluxer_va_functions[index];
}

#define FLUXER_VA_STUB(library, ret, name, params, args, fail) \
	ret name params \
	{ \
		__typeof__(name) *call = (__typeof__(name) *)fluxer_va_function(FLUXER_VA_INDEX_##name); \
		if (!call) \
			return fail; \
		return call args; \
	}

#define FLUXER_VA_STUB_VOID(library, name, params, args) \
	void name params \
	{ \
		__typeof__(name) *call = (__typeof__(name) *)fluxer_va_function(FLUXER_VA_INDEX_##name); \
		if (call) \
			call args; \
	}

FLUXER_VA_ALL(FLUXER_VA_STUB, FLUXER_VA_STUB_VOID)

#pragma GCC visibility pop
EOF
}

build_va_loader() {
	local dir="$work/build/fluxer-va" compile=() pc
	mkdir -p "$dir"
	va_loader_source >"$dir/fluxer-va.c"
	read -r -a compile <<<"$cflags $(pkg-config --cflags libva libva-drm libdrm)"
	(
		cd "$dir"
		logged va-loader-build "$CC" "${compile[@]}" -O2 -std=gnu11 -Wall -Wextra -Werror -fvisibility=hidden \
			-c fluxer-va.c -o fluxer-va.o
		logged va-loader-archive ar rcs "$ffmpeg_stage/lib/libfluxer-va.a" fluxer-va.o
	)
	for pc in "$ffmpeg_stage"/lib/pkgconfig/*.pc; do
		use_va_loader_in_pc "$pc" "$(basename "$pc")"
	done
}

use_va_loader_in_pc() {
	local pc=$1 name=$2
	awk -v loader="$([ "$name" = libavutil.pc ] && echo 1)" '
		/^Libs(\.private)?:/ {
			split($0, words, /[ \t]+/)
			line = words[1]
			for (i = 2; i in words; i++) {
				if (words[i] != "-lva" && words[i] != "-lva-drm" && words[i] != "-ldrm" && words[i] != "") {
					line = line " " words[i]
				}
			}
			if (loader && $1 == "Libs:") {
				line = line " -lfluxer-va -ldl"
			}
			print line
			next
		}
		{ print }
	' "$pc" >"$pc.va"
	mv "$pc.va" "$pc"
}

build_openssl() {
	local src extra=()
	src=$(unpack openssl)
	if [ "$os" = windows ]; then
		build_openssl_msvc "$src"
		return
	fi
	if [ "$os" = macos ]; then
		extra=("-mmacosx-version-min=$macos_min")
	fi
	(
		cd "$src"
		logged openssl-configure perl ./Configure "$openssl_target" \
			no-shared no-module no-engine no-apps no-tests no-docs no-autoload-config \
			--prefix="$openssl_neutral" --libdir=lib --openssldir=/etc/ssl ${extra[@]+"${extra[@]}"}
		logged openssl-build make -j"$jobs" build_libs
		logged openssl-install make DESTDIR="$work/openssl-stage" install_dev
	)
}

build_openssl_msvc() {
	local src=$1
	(
		cd "$src"
		logged openssl-configure native "$win_perl" Configure "$openssl_target" \
			no-shared no-module no-engine no-apps no-tests no-docs no-autoload-config \
			"-DOSSL_WINCTX=$openssl_windows_ctx" "--prefix=$openssl_windows_prefix" --libdir=lib
		openssl_debug_info_in_objects makefile
		logged openssl-build trimmed_cl "$(winpath "$work/src")\\" native nmake.exe -nologo build_libs
		logged openssl-install native nmake.exe -nologo "DESTDIR=$(winpath "$work/openssl-stage")" install_dev
	)
	[ -f "$openssl_stage/lib/libcrypto.lib" ] || die "OpenSSL did not install $openssl_stage/lib/libcrypto.lib"
}

openssl_debug_info_in_objects() {
	local makefile=$1
	perl -0777 -pe '
		s{/Zi /Fdossl_static\.pdb}{/Z7}g;
		s{\t\@if "\$\(SHLIBS\)"=="" \\\r?\n\t "\$\(PERL\)" "\$\(SRCDIR\)\\util\\copy\.pl" ossl_static\.pdb "\$\(libdir\)"\r?\n}{};
	' "$makefile" >"$makefile.z7"
	grep -q '^LIB_CFLAGS=/Z7 ' "$makefile.z7" || die "OpenSSL $makefile does not compile its libraries with /Zi /Fdossl_static.pdb"
	! grep -q 'copy\.pl" ossl_static\.pdb' "$makefile.z7" || die "OpenSSL $makefile still installs ossl_static.pdb"
	mv "$makefile.z7" "$makefile"
}

ffmpeg_flags() {
	encoders=(libx264 libvpx_vp8 libvpx_vp9 libsvtav1)
	flags=(
		--prefix="$ffmpeg_neutral" --pkg-config-flags=--static
		--disable-everything --disable-autodetect --disable-programs --disable-doc --disable-network
		--disable-avdevice --disable-avfilter --disable-swresample --disable-debug
		--enable-static --disable-shared --enable-pic
		--enable-avcodec --enable-avformat --enable-avutil --enable-swscale
		--enable-gpl --enable-libx264 --enable-libvpx --enable-libsvtav1
		--extra-cflags="$cflags" --extra-ldflags="$ldflags"
	)
	if [ "$os" = macos ]; then
		flags+=(--enable-pthreads)
		flags+=(--enable-cross-compile --target-os=darwin --arch="$arch" --cc=clang --cxx=clang++)
		flags+=(--enable-videotoolbox)
		encoders+=(h264_videotoolbox hevc_videotoolbox)
	elif [ "$os" = linux ]; then
		flags+=(--enable-pthreads)
		flags+=(--enable-vaapi --enable-libdrm)
		encoders+=(h264_vaapi hevc_vaapi av1_vaapi vp9_vaapi)
		if [ "$arch" = x86_64 ]; then
			flags+=(--enable-libvpl --enable-ffnvcodec --enable-cuda --enable-nvenc)
			encoders+=(h264_nvenc hevc_nvenc av1_nvenc h264_qsv hevc_qsv av1_qsv vp9_qsv)
		fi
	else
		flags+=(--toolchain=msvc --target-os=win32 --arch="$arch")
		if [ "$arch" = aarch64 ]; then
			write_host_cl
			flags+=(--enable-cross-compile --host-cc=host-cl)
		fi
		flags+=(--enable-w32threads --enable-d3d11va --enable-d3d12va --enable-mediafoundation --enable-amf)
		encoders+=(h264_mf hevc_mf av1_mf h264_amf hevc_amf av1_amf h264_d3d12va hevc_d3d12va av1_d3d12va)
		if [ "$arch" = x86_64 ]; then
			flags+=(--enable-libvpl --enable-ffnvcodec --enable-cuda --enable-nvenc)
			encoders+=(h264_nvenc hevc_nvenc av1_nvenc h264_qsv hevc_qsv av1_qsv vp9_qsv)
		fi
	fi
	if [ "$arch" = x86_64 ]; then
		flags+=(--x86asmexe=nasm)
	fi
	flags+=("--enable-encoder=$(
		IFS=,
		echo "${encoders[*]}"
	)")
	assert_allowed_flags "${flags[@]}"
}

build_ffmpeg() {
	local src
	src=$(unpack ffmpeg)
	ffmpeg_flags
	(
		cd "$src"
		if [ "$os" = windows ]; then
			INCLUDE="$(winpath "$ffmpeg_stage/include")${INCLUDE:+;$INCLUDE}"
			export INCLUDE
		fi
		logged ffmpeg-configure ./configure "${flags[@]}"
		if [ "$os" = windows ]; then
			logged ffmpeg-build trimmed_cl "$(pc_path "$work/src")/" make -j"$jobs"
		else
			logged ffmpeg-build make -j"$jobs"
		fi
		logged ffmpeg-install make DESTDIR="$work/stage" install
	)
	staged
}

write_licenses() {
	local out="$ffmpeg_prefix/LICENSES.json" name first=1
	{
		echo "["
		for name in $(components); do
			[ "$first" = 1 ] || echo ","
			first=0
			printf '  {"name": "%s", "version": "%s", "spdx": "%s", "sha256": "%s", "source": "%s", "upstream": "%s"}' \
				"$name" "$(lock_field "$name" 2)" "$(lock_field "$name" 3)" "$(lock_field "$name" 4)" \
				"$(lock_field "$name" 6)" "$(lock_field "$name" 7)"
		done
		printf '\n]\n'
	} >"$out"
}

msvc_args() {
	local arg
	for arg in "$@"; do
		case "$arg" in
		-L*) echo "-libpath:${arg#-L}" ;;
		-libpath:*) echo "$arg" ;;
		-lx264) echo libx264.lib ;;
		-lm | -lpthread | -lstdc++ | -ldl | -pthread) ;;
		-l*) echo "${arg#-l}.lib" ;;
		*) echo "$arg" ;;
		esac
	done
}

dave_msvc_system_libs() {
	local libs
	libs=$(sed -n 's/^const MSVC_CRYPTO_SYSTEM_LIBS: \[&str; [0-9]*\] = \[\(.*\)\];$/\1/p' "$dave_link_lines" | tr -d '" ' | tr ',' ' ')
	[ -n "$libs" ] || die "no MSVC_CRYPTO_SYSTEM_LIBS in $dave_link_lines"
	printf '%s\n' "$libs"
}

build_check_windows() {
	local dir="$work/build/check" compile=() link=() line
	mkdir -p "$dir" "$ffmpeg_prefix/bin"
	use_pkg_config "$ffmpeg_prefix"
	while IFS= read -r line; do compile+=("$line"); done < <(
		read -r -a raw <<<"$(pkg-config --cflags libavcodec libavformat libswscale libavutil)"
		msvc_args "${raw[@]}"
	)
	while IFS= read -r line; do link+=("$line"); done < <(
		read -r -a raw <<<"$(pkg-config --static --libs libavcodec libavformat libswscale libavutil)"
		msvc_args "${raw[@]}"
	)
	(
		cd "$dir"
		logged check-ffmpeg-build native cl.exe -nologo -MT -O2 "${compile[@]}" \
			"-Fe$(winpath "$ffmpeg_prefix/bin/check-ffmpeg.exe")" "$(winpath "$check_source")" \
			-link -nologo "${link[@]}" -debug "-pdb:$(winpath "$dir/check-ffmpeg.pdb")" -pdbaltpath:check-ffmpeg.pdb
	)
	no_link_warnings check-ffmpeg-build
}

no_link_warnings() {
	local log="$work/logs/$1.log" warnings
	warnings=$(grep -E 'warning LNK[0-9]+' "$log" | sort -u | head -n 20) || true
	[ -z "$warnings" ] || die "$1 links with warnings, full log in $log:
$warnings"
}

build_check_openssl_windows() {
	local dir="$work/build/check-openssl" lib system=()
	mkdir -p "$dir" "$openssl_prefix/bin"
	for lib in $(dave_msvc_system_libs); do system+=("$lib.lib"); done
	cat >"$dir/check-openssl.c" <<'EOF'
#include <stdio.h>
#include <openssl/crypto.h>
#include <openssl/evp.h>

int main(void) {
    unsigned char digest[EVP_MAX_MD_SIZE];
    unsigned int length = 0;
    if (EVP_Digest("fluxer", 6, digest, &length, EVP_sha256(), NULL) != 1 || length != 32) {
        return 1;
    }
    printf("openssl_version %s\n", OpenSSL_version(OPENSSL_VERSION));
    return 0;
}
EOF
	(
		cd "$dir"
		logged check-openssl-build native cl.exe -nologo -MT -O2 "-I$(pc_path "$openssl_prefix/include")" \
			"-Fe$(winpath "$openssl_prefix/bin/check-openssl.exe")" check-openssl.c \
			-link -nologo "-libpath:$(pc_path "$openssl_prefix/lib")" libcrypto.lib "${system[@]}" \
			-debug "-pdb:$(winpath "$dir/check-openssl.pdb")" -pdbaltpath:check-openssl.pdb
	)
	no_link_warnings check-openssl-build
}

build_check() {
	local compile=() link=()
	if [ "$os" = windows ]; then
		build_check_windows
		return
	fi
	use_pkg_config "$ffmpeg_prefix"
	read -r -a compile <<<"$cflags $(pkg-config --cflags libavcodec libavformat libswscale libavutil)"
	read -r -a link <<<"$ldflags $(pkg-config --static --libs libavcodec libavformat libswscale libavutil)"
	mkdir -p "$ffmpeg_prefix/bin"
	logged check-ffmpeg-build "$CC" "${compile[@]}" -o "$ffmpeg_prefix/bin/check-ffmpeg" "$check_source" "${link[@]}"
}

verify_archive_arch() {
	local lib=$1 info
	info=$(lipo -info "$lib")
	case "$info" in
	*"architecture: $apple_arch") ;;
	*) die "$lib is not a $apple_arch archive: $info" ;;
	esac
}

verify_macos_platform() {
	local lib=$1 missing
	missing=$(otool -l "$lib" | awk '
		/^.*\(.*\):$/ {
			if (member != "" && !seen) print member
			member = $0
			seen = 0
			next
		}
		$1 == "cmd" && ($2 == "LC_BUILD_VERSION" || $2 == "LC_VERSION_MIN_MACOSX") { seen = 1 }
		END { if (member != "" && !seen) print member }
	')
	[ -z "$missing" ] || die "$lib has objects without a macOS platform load command: $(tr '\n' ' ' <<<"$missing")"
}

verify_macos_floor() {
	local lib=$1 newest
	newest=$(otool -l "$lib" | awk '$1 == "minos" { print $2 } $1 == "version" && prev == "LC_VERSION_MIN_MACOSX" { print $2 } { if ($1 == "cmd") prev = $2 }' | sort -t. -k1,1n -k2,2n | tail -n 1)
	if [ -n "$newest" ] && [ "$(printf '%s\n%s\n' "$newest" "$macos_min" | sort -t. -k1,1n -k2,2n | tail -n 1)" != "$macos_min" ]; then
		die "$lib targets macOS $newest, above the $macos_min floor"
	fi
}

verify_symbols() {
	local symbols=$1
	grep -q 'x264_encoder_open' <<<"$symbols" || die "libavcodec does not reference x264_encoder_open"
	grep -q 'svt_av1_enc_init' <<<"$symbols" || die "libavcodec does not reference svt_av1_enc_init"
	if grep -Eq "$forbidden_symbols" <<<"$symbols"; then
		die "libavcodec carries a forbidden codec symbol"
	fi
}

verify_configuration() {
	local configuration=$1 flag required=(--enable-gpl --enable-libsvtav1 --enable-libx264 --enable-libvpx)
	if [ "$os" = windows ]; then
		required+=(--enable-mediafoundation --enable-amf --enable-d3d11va --enable-d3d12va)
	fi
	for flag in "${required[@]}"; do
		grep -q -- "$flag" <<<"$configuration" || die "configuration lacks $flag"
	done
	for flag in "${forbidden_flags[@]}" libx265 libopenh264 libdav1d; do
		if grep -q -- "$flag" <<<"$configuration"; then
			die "configuration contains $flag"
		fi
	done
}

required_encoder_names() {
	printf '%s\n' "${encoders[@]}" | sed 's/^libvpx_vp8$/libvpx/; s/^libvpx_vp9$/libvpx-vp9/' | tr '\n' ' '
}

verify_build() {
	local avcodec="$ffmpeg_prefix/lib/libavcodec.a" configuration output required=()
	if [ "$os" = windows ]; then
		verify_build_windows
		return
	fi
	verify_symbols "$(nm -g "$avcodec" 2>/dev/null)"
	read -r -a required <<<"$(required_encoder_names)"
	output=$("$ffmpeg_prefix/bin/check-ffmpeg" --require "${required[@]}") || die "check-ffmpeg failed"
	configuration=$(sed -n 's/^avutil_configuration //p' <<<"$output")
	verify_configuration "$configuration"
	verify_static_archives "$ffmpeg_prefix"
	if [ "$os" = linux ]; then
		verify_va_loader
	fi
	printf '%s\n' "$output" >"$ffmpeg_prefix/check-ffmpeg.txt"
}

verify_va_loader() {
	local loader="$ffmpeg_prefix/lib/libfluxer-va.a" exported needed
	[ -f "$loader" ] || die "$loader is missing"
	if grep -Eq -- '(^|[[:space:]])-l(va|va-drm|drm)([[:space:]]|$)' "$ffmpeg_prefix"/lib/pkgconfig/*.pc; then
		die "an FFmpeg pkg-config file still links libva or libdrm directly"
	fi
	grep -q -- '-lfluxer-va' "$ffmpeg_prefix/lib/pkgconfig/libavutil.pc" || die "libavutil.pc does not link the VA-API loader"
	exported=$(readelf -sW "$loader" | awk '$5 == "GLOBAL" && $7 != "UND" && $6 != "HIDDEN" { print $8 }')
	[ -z "$exported" ] || die "$loader exports $(tr '\n' ' ' <<<"$exported")with default visibility"
	needed=$(readelf -dW "$ffmpeg_prefix/bin/check-ffmpeg" | grep -Eo 'Shared library: \[lib(va|va-drm|drm)\.so[^]]*\]') || true
	[ -z "$needed" ] || die "check-ffmpeg still needs $needed"
}

verify_static_archives() {
	local prefix=$1 lib
	for lib in "$prefix"/lib/*.a; do
		if [ "$(strings -a "$lib" | grep -cF -e "$work" -e "$prefix")" != 0 ]; then
			die "$lib embeds a build path"
		fi
		if [ "$os" = macos ]; then
			verify_archive_arch "$lib"
			verify_macos_platform "$lib"
			verify_macos_floor "$lib"
		fi
	done
}

verify_openssl_build() {
	if [ "$os" = windows ]; then
		verify_openssl_build_windows
		return
	fi
	[ -f "$openssl_prefix/lib/libcrypto.a" ] || die "libcrypto.a missing in $openssl_prefix"
	verify_static_archives "$openssl_prefix"
}

windows_runs_target() {
	[ "$arch" = x86_64 ] || [ "${PROCESSOR_ARCHITECTURE:-}" = ARM64 ] || [ "${PROCESSOR_ARCHITEW6432:-}" = ARM64 ]
}

dumpbin_of() {
	native dumpbin.exe -nologo "$1" "$(winpath "$2")"
}

verify_windows_archive() {
	local lib=$1 machine machines
	case "$msvc_arch" in
	x64) machine='machine (x64)' ;;
	arm64) machine='machine (ARM64)' ;;
	esac
	machines=$(dumpbin_of -headers "$lib" | grep -o 'machine ([A-Za-z0-9]*)' | sort -u)
	[ "$machines" = "$machine" ] || die "$lib is not a $msvc_arch archive: $(tr '\n' ' ' <<<"$machines")"
	if dumpbin_of -directives "$lib" | tr '[:lower:]' '[:upper:]' | grep -Eq "$windows_dynamic_crt"; then
		die "$lib was compiled against the dynamic C runtime, the addon links /MT (+crt-static)"
	fi
}

verify_windows_image() {
	local image=$1 imports found
	if grep -aqF -e "$work" -e "$(cygpath -m "$work")" -e "$(cygpath -w "$work")" "$image"; then
		die "$image embeds a build path"
	fi
	imports=$(dumpbin_of -dependents "$image" | tr '[:upper:]' '[:lower:]')
	found=$(grep -Eo "(^|[[:space:]])($windows_forbidden_imports)\.dll" <<<"$imports" | tr -d ' \t' | sort -u | tr '\n' ' ') || true
	[ -z "$found" ] || die "$image imports $found"
}

verify_build_windows() {
	local src="$work/src/ffmpeg" configuration license encoder output lib required=()
	verify_symbols "$(dumpbin_of -symbols "$ffmpeg_prefix/lib/avcodec.lib")"
	configuration=$(sed -n 's/^#define FFMPEG_CONFIGURATION "\(.*\)"$/\1/p' "$src/config.h")
	license=$(sed -n 's/^#define FFMPEG_LICENSE "\(.*\)"$/\1/p' "$src/config.h")
	[ -n "$configuration" ] || die "no FFMPEG_CONFIGURATION in $src/config.h"
	verify_configuration "$configuration"
	for encoder in "${encoders[@]}"; do
		grep -qx "    &ff_${encoder}_encoder," "$src/libavcodec/codec_list.c" ||
			die "encoder $encoder is not in libavcodec/codec_list.c"
	done
	if windows_runs_target; then
		read -r -a required <<<"$(required_encoder_names)"
		output=$("$ffmpeg_prefix/bin/check-ffmpeg.exe" --require "${required[@]}" | tr -d '\r') || die "check-ffmpeg failed"
		[ "$(sed -n 's/^avutil_configuration //p' <<<"$output")" = "$configuration" ] ||
			die "check-ffmpeg reports a configuration other than config.h"
	else
		output=$(
			echo "avutil_configuration $configuration"
			echo "avutil_license $license"
			sed -n 's/^    &ff_\(.*\)_encoder,$/encoder_symbol \1/p' "$src/libavcodec/codec_list.c"
			echo "check-ffmpeg not run: $triple binaries do not run on this $(uname -m) host, encoders read from codec_list.c"
		)
	fi
	for lib in "$ffmpeg_prefix"/lib/*.lib; do
		verify_windows_archive "$lib"
	done
	verify_windows_image "$ffmpeg_prefix/bin/check-ffmpeg.exe"
	printf '%s\n' "$output" >"$ffmpeg_prefix/check-ffmpeg.txt"
}

verify_openssl_build_windows() {
	local lib
	[ -f "$openssl_prefix/lib/libcrypto.lib" ] || die "libcrypto.lib missing in $openssl_prefix"
	for lib in "$openssl_prefix"/lib/*.lib; do
		verify_windows_archive "$lib"
	done
	if windows_runs_target; then
		"$openssl_prefix/bin/check-openssl.exe" | tr -d '\r' >>"$work/logs/check-openssl.log" || die "check-openssl failed"
	fi
	verify_windows_image "$openssl_prefix/bin/check-openssl.exe"
}

print_env() {
	if [ "$want_ffmpeg" = 1 ]; then
		echo "FFMPEG_DIR=$(pc_path "$ffmpeg_prefix")"
	fi
	if [ "$want_openssl" = 1 ]; then
		echo "OPENSSL_ROOT_DIR=$(pc_path "$openssl_prefix")"
	fi
}

complete_marker() {
	printf '%s %s %s\n' "$1" "$triple" "$key"
}

prefix_complete() {
	local part=$1 prefix=$2
	[ -f "$prefix/.complete" ] && [ "$(cat "$prefix/.complete")" = "$(complete_marker "$part")" ]
}

mark_complete() {
	local part=$1 prefix=$2
	assert_lock_held "marking $prefix complete"
	complete_marker "$part" >"$prefix/.complete"
}

built() {
	{ [ "$want_ffmpeg" = 0 ] || prefix_complete ffmpeg "$ffmpeg_prefix"; } &&
		{ [ "$want_openssl" = 0 ] || prefix_complete openssl "$openssl_prefix"; }
}

run_steps() {
	local step
	for step in "$@"; do
		assert_lock_held "$step"
		"$step"
	done
}

install_prefix() {
	local stage=$1 prefix=$2
	rm -rf "$prefix"
	mkdir -p "$(dirname "$prefix")"
	mv "$stage" "$prefix"
}

install_ffmpeg_prefix() {
	install_prefix "$ffmpeg_stage" "$ffmpeg_prefix"
	relocate "$ffmpeg_prefix" "$(pc_path "$ffmpeg_stage")" "$(pc_path "$ffmpeg_prefix")"
	if [ "$os" = windows ]; then
		relocate "$ffmpeg_prefix" "$ffmpeg_stage" "$(pc_path "$ffmpeg_prefix")"
	fi
	verify_relocated "$ffmpeg_prefix" "$ffmpeg_stage"
}

verify_relocated() {
	local prefix=$1 stage=$2 file left=
	while IFS= read -r file; do
		if grep -qF -e "$stage" -e "$(pc_path "$stage")" "$file"; then
			left="$left$file "
		fi
	done < <(
		find "$prefix/lib/pkgconfig" -maxdepth 1 -type f -name '*.pc' 2>/dev/null
		find "$prefix/lib/cmake" -type f 2>/dev/null
	)
	[ -z "$left" ] || die "${left}still names the build stage $stage"
}

install_openssl_prefix() {
	install_prefix "$openssl_stage" "$openssl_prefix"
	if [ "$os" = windows ]; then
		relocate "$openssl_prefix" "$openssl_windows_prefix" "$(pc_path "$openssl_prefix")"
		relocate "$openssl_prefix" "${openssl_windows_prefix//\\//}" "$(pc_path "$openssl_prefix")"
	else
		relocate "$openssl_prefix" "$openssl_neutral" "$openssl_prefix"
	fi
}

openssl_steps() {
	echo build_openssl install_openssl_prefix
	if [ "$os" = windows ]; then
		echo build_check_openssl_windows
	fi
	echo verify_openssl_build
}

ffmpeg_steps() {
	echo build_x264 build_libvpx build_svt_av1
	if [ "$os" != macos ] && [ "$arch" = x86_64 ]; then
		echo build_libvpl build_nv_codec_headers
	fi
	if [ "$os" = windows ]; then
		echo build_amf_headers
	fi
	echo build_ffmpeg
	if [ "$os" = linux ]; then
		echo build_va_loader
	fi
	echo install_ffmpeg_prefix write_licenses build_check verify_build
}

build_openssl_part() {
	local steps=()
	assert_lock_held "the OpenSSL part"
	rm -f "$openssl_prefix/.complete"
	read -r -a steps <<<"$(openssl_steps | tr '\n' ' ')"
	run_steps "${steps[@]}"
	mark_complete openssl "$openssl_prefix"
}

build_ffmpeg_part() {
	local steps=()
	assert_lock_held "the FFmpeg part"
	rm -f "$ffmpeg_prefix/.complete"
	read -r -a steps <<<"$(ffmpeg_steps | tr '\n' ' ')"
	run_steps "${steps[@]}"
	mark_complete ffmpeg "$ffmpeg_prefix"
}

build_triple() {
	select_triple "$1"
	if built; then
		print_env
		return
	fi
	acquire_lock "$cache/ffmpeg/$triple/$key.lock"
	trap release_lock EXIT
	if ! built; then
		work="$cache/ffmpeg/build/$triple-$key"
		rm -rf "$work"
		mkdir -p "$work/logs" "$work/build"
		setup_toolchain
		nasm_bin=
		if [ "$arch" = x86_64 ] && { [ "$want_ffmpeg" = 1 ] || [ "$os" = windows ]; }; then
			build_nasm
		fi
		if [ "$want_openssl" = 1 ] && ! prefix_complete openssl "$openssl_prefix"; then
			build_openssl_part
		fi
		if [ "$want_ffmpeg" = 1 ] && ! prefix_complete ffmpeg "$ffmpeg_prefix"; then
			build_ffmpeg_part
		fi
		assert_lock_held "removing $work"
		rm -rf "$work"
		rmdir "$(dirname "$work")" 2>/dev/null || true
	fi
	release_lock
	print_env
}

copy_headers() {
	local source dest
	select_triple aarch64-apple-darwin
	source=$ffmpeg_prefix
	prefix_complete ffmpeg "$source" || die "build aarch64-apple-darwin first, $source is not complete for key $key"
	dest="$cache/ffmpeg/headers/$key"
	rm -rf "$dest"
	mkdir -p "$dest"
	cp -R "$source/include" "$dest/include"
	[ -f "$dest/include/libavutil/avconfig.h" ] || die "avconfig.h missing in $dest"
	echo "FFMPEG_DIR=$dest"
}

main() {
	[ "$#" -ge 1 ] || usage
	case "$1" in
	headers)
		[ "$#" -eq 1 ] || usage
		copy_headers
		;;
	headers-dir)
		[ "$#" -eq 1 ] || usage
		select_triple aarch64-apple-darwin
		echo "$cache/ffmpeg/headers/$key"
		;;
	key)
		[ "$#" -eq 2 ] || usage
		select_triple "$2"
		echo "$key"
		;;
	prefix)
		[ "$#" -eq 2 ] || usage
		select_triple "$2"
		echo "$ffmpeg_prefix"
		;;
	openssl-prefix)
		[ "$#" -eq 2 ] || usage
		select_triple "$2"
		echo "$openssl_prefix"
		;;
	ffmpeg)
		[ "$#" -eq 2 ] || usage
		want_openssl=0
		build_triple "$2"
		;;
	openssl)
		[ "$#" -eq 2 ] || usage
		want_ffmpeg=0
		build_triple "$2"
		;;
	*)
		[ "$#" -eq 1 ] || usage
		build_triple "$1"
		;;
	esac
}

[ "$msys" = 0 ] || cache=$(msys_path "$cache")

if [ "${BASH_SOURCE[0]}" = "$0" ]; then
	main "$@"
fi
