#!/usr/bin/env sh

# SPDX-License-Identifier: AGPL-3.0-or-later

set -eu

root="$(CDPATH='' cd "$(dirname "$0")/.." && pwd -P)"

"$root/scripts/nif.sh"
cd "$root"
if [ "${1:-}" != test ]; then
	exec gleam "$@"
fi
if [ "$#" -gt 1 ]; then
	echo 'gleam test: takes no arguments, set FLUXER_TEST_SHARDS, FLUXER_TEST_SEED or FLUXER_PROPERTY_SEED instead.' >&2
	exit 2
fi

export FLUXER_GATEWAY_PORT="${FLUXER_GATEWAY_PORT:-0}"
export FLUXER_GATEWAY_STATUS_PORT="${FLUXER_GATEWAY_STATUS_PORT:-0}"
export FLUXER_NATS_URL="${FLUXER_NATS_URL:-nats://127.0.0.1:1}"
export FLUXER_INTERNAL_API_ENDPOINT="${FLUXER_INTERNAL_API_ENDPOINT:-http://127.0.0.1:1}"
export FLUXER_GATEWAY_LOGGER_LEVEL="${FLUXER_GATEWAY_LOGGER_LEVEL:-error}"
export FLUXER_PROPERTY_SEED="${FLUXER_PROPERTY_SEED:-1}"
export FLUXER_TEST_SEED="${FLUXER_TEST_SEED:-1}"
shards="${FLUXER_TEST_SHARDS:-4}"
limit="${FLUXER_TEST_SHARD_TIMEOUT:-300}"
output="${FLUXER_TEST_OUTPUT:-$root/build/test-output}"

gleam build
mkdir -p "$output"
rm -f "$output"/shard-*
echo "gleam test: $shards shards, FLUXER_TEST_SEED=$FLUXER_TEST_SEED FLUXER_PROPERTY_SEED=$FLUXER_PROPERTY_SEED, output in $output"

shard=1
while [ "$shard" -le "$shards" ]; do
	FLUXER_TEST_SHARD="$shard/$shards" erl -pa build/dev/erlang/*/ebin -noshell \
		-eval "'fluxer_gateway@@main':run(fluxer_gateway_test)" \
		>"$output/shard-$shard.log" 2>&1 &
	pid=$!
	echo "$pid" >"$output/shard-$shard.pid"
	(
		sleep "$limit"
		if kill -0 "$pid" 2>/dev/null; then
			touch "$output/shard-$shard.timeout"
			kill -9 "$pid" 2>/dev/null || true
		fi
	) >/dev/null 2>&1 &
	echo "$!" >"$output/shard-$shard.watch"
	shard=$((shard + 1))
done

failed=0
ran=0
shard=1
while [ "$shard" -le "$shards" ]; do
	status=0
	wait "$(cat "$output/shard-$shard.pid")" || status=$?
	watch="$(cat "$output/shard-$shard.watch")"
	pkill -P "$watch" 2>/dev/null || true
	wait "$watch" 2>/dev/null || true
	sed "s/^/[shard $shard] /" "$output/shard-$shard.log"
	if [ -f "$output/shard-$shard.timeout" ]; then
		echo "gleam test: shard $shard was still running after ${limit}s and was killed." >&2
		failed=1
	elif [ "$status" != 0 ]; then
		echo "gleam test: shard $shard exited with status $status." >&2
		failed=1
	elif grep -Eq '[0-9]+ passed, no failures' "$output/shard-$shard.log"; then
		ran=1
	elif ! grep -q 'No tests found!' "$output/shard-$shard.log"; then
		echo "gleam test: shard $shard ended without its summary line, so the VM died partway through." >&2
		failed=1
	fi
	shard=$((shard + 1))
done
if [ "$ran" = 0 ]; then
	echo 'gleam test: no shard ran any tests.' >&2
	failed=1
fi
exit "$failed"
