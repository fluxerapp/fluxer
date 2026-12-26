#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
# Publishes a build for the in-app Builds page. Usage: publish-release.sh <version> <files...>
# Reads GH_TOKEN, GITHUB_REPOSITORY, GITHUB_SHA and TITLE from the environment.
set -euo pipefail
version="$1"
shift
prefix=mods-build-
keep=20

list_tags() {
	gh api "repos/$GITHUB_REPOSITORY/releases?per_page=100" --jq ".[] | select(.tag_name | startswith(\"$prefix\")) | .tag_name"
}

title="${TITLE:-}"
[ -n "$title" ] || title="$(git log -1 --format=%s "$GITHUB_SHA")"
notes="$(mktemp)"
previous="$(list_tags | head -n 1)"
range="$GITHUB_SHA"
if [ -n "$previous" ] && git fetch --quiet origin "refs/tags/$previous:refs/tags/$previous" && git merge-base --is-ancestor "$previous" "$GITHUB_SHA"; then
	range="$previous..$GITHUB_SHA"
	git log --max-count=30 --format='- %s' "$range" >"$notes"
else
	git log --max-count=1 --format='- %s' "$range" >"$notes"
fi

gh release create "$prefix$version" "$@" --target "$GITHUB_SHA" --title "$title" --notes-file "$notes"

list_tags | tail -n "+$((keep + 1))" | while read -r old; do
	gh release delete "$old" --cleanup-tag --yes || echo "Could not delete $old"
done
