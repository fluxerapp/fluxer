#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later

set -euo pipefail

cd /workspaces/fluxer || exit 1
if [ ! -e .envrc ]; then
	printf 'source_env config/env/envrc\n' > .envrc
fi
direnv allow
