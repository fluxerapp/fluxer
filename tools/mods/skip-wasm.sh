#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Stands in for the Fluxer build tool when the WASM files came from the cache, so nothing is compiled again.
set -euo pipefail
if [ "${1:-}" = build-app-wasm ]; then
	echo "Using cached WASM files"
	exit 0
fi
echo "skip-wasm.sh cannot run: $*" >&2
exit 1
