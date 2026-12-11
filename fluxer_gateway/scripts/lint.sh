#!/usr/bin/env sh

# SPDX-License-Identifier: AGPL-3.0-or-later

set -eu

root="$(CDPATH='' cd "$(dirname "$0")/../.." && pwd -P)"

cd "$root/fluxer_gateway/lint"
exec gleam run --no-print-progress -- "$root" "${1:-$root/fluxer_gateway/lint/config.toml}"
