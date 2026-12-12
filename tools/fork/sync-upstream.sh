#!/usr/bin/env bash
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# Prépare une mise à jour du fork depuis le dépôt upstream (fluxerapp/fluxer)
# SANS toucher à main : tout se passe sur une branche dédiée `sync/upstream-<date>`.
#
# Usage :
#   tools/fork/sync-upstream.sh            # rapport + merge sur une branche de sync
#   tools/fork/sync-upstream.sh --report   # rapport seul (aucune branche créée)
#
# Ne pousse jamais rien. Ouvre ensuite une PR depuis la branche de sync.
set -euo pipefail

UPSTREAM_URL="${UPSTREAM_URL:-https://github.com/fluxerapp/fluxer.git}"
UPSTREAM_BRANCH="${UPSTREAM_BRANCH:-main}"
BASE_BRANCH="${BASE_BRANCH:-main}"
REPORT_ONLY=0
[[ "${1:-}" == "--report" ]] && REPORT_ONLY=1

cd "$(git rev-parse --show-toplevel)"

if [[ -n "$(git status --porcelain --untracked-files=no)" ]]; then
	echo "✗ Working tree non propre : commit ou stash d'abord." >&2
	exit 1
fi

if ! git remote get-url upstream >/dev/null 2>&1; then
	git remote add upstream "$UPSTREAM_URL"
fi
git fetch --quiet upstream "$UPSTREAM_BRANCH"
UP="upstream/$UPSTREAM_BRANCH"
BASE="$(git merge-base "$BASE_BRANCH" "$UP")"

read -r AHEAD BEHIND < <(git rev-list --left-right --count "$BASE_BRANCH...$UP")
echo "== Fork vs upstream : $AHEAD commits d'avance, $BEHIND de retard =="

FORK_FILES="$(mktemp)"; UP_FILES="$(mktemp)"
trap 'rm -f "$FORK_FILES" "$UP_FILES"' EXIT
git diff --name-only "$BASE" "$BASE_BRANCH" | sort >"$FORK_FILES"
git diff --name-only "$BASE" "$UP" | sort >"$UP_FILES"

echo
echo "== Fichiers modifiés des DEUX côtés (risque de conflit) =="
comm -12 "$FORK_FILES" "$UP_FILES" | sed 's/^/  /'

echo
echo "== Fichiers fork supprimés/renommés par upstream =="
git diff --name-status "$BASE" "$UP" | awk '$1 ~ /^(D|R)/ {print $2}' | sort | comm -12 - "$FORK_FILES" | sed 's/^/  /'

if (( REPORT_ONLY )); then exit 0; fi

BRANCH="sync/upstream-$(date +%Y%m%d)"
git config rerere.enabled true
git checkout -b "$BRANCH" "$BASE_BRANCH"
echo
echo "== Merge de $UP dans $BRANCH =="
if git merge --no-ff --no-edit "$UP"; then
	echo "✓ Merge sans conflit."
else
	echo "⚠ Conflits à résoudre :"
	git diff --name-only --diff-filter=U | sed 's/^/  /'
	echo "Résous-les, puis : git add -A && git commit. (rerere mémorise tes résolutions.)"
	exit 2
fi

cat <<MSG

Prochaines étapes (voir docs/fork/UPSTREAM_SYNC.md) :
  1. Vérifs locales : pnpm install && pnpm typecheck && pnpm test (+ cargo check)
  2. git push -u origin $BRANCH  puis ouvrir une PR vers $BASE_BRANCH
  3. Ne merge qu'une fois la CI verte : un push sur main déploie en prod.
MSG
