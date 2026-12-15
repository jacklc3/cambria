#!/bin/bash
# Usage: bench/startup.sh [RUNS] > bench/startup.md
# Wall-clock time of cambria-chez compiling and running each example, at BASE (which compiles the
# prelude on every run) and in the working tree. The first row is start-up cost alone.

set -euo pipefail
cd "$(dirname "$0")/.."
export LC_ALL=C.UTF-8

RUNS="${1:-15}"
BASE="${BASE:-4309693}"
TAPE=test/random-tape.txt

WORK="$(mktemp -d)"
trap 'git worktree remove --force "$WORK/base" > /dev/null 2>&1 || true; rm -rf "$WORK"' EXIT

cabal build -v0 exe:cambria-chez
AFTER="$(cabal list-bin exe:cambria-chez)"
git worktree add -q --detach "$WORK/base" "$BASE"
(cd "$WORK/base" && cabal build -v0 exe:cambria-chez)
BEFORE="$(cd "$WORK/base" && cabal list-bin exe:cambria-chez)"

# The first run of the working tree's compiler fills the prelude cache.
"$AFTER" test/cases/core/function-app.cba > /dev/null

min_ms() {
  local best="" start end t
  for _ in $(seq "$RUNS"); do
    start=$(date +%s%N)
    timeout 600 "$@" > /dev/null
    end=$(date +%s%N)
    t=$(( (end - start) / 1000 ))
    if [ -z "$best" ] || [ "$t" -lt "$best" ]; then best=$t; fi
  done
  awk -v t="$best" 'BEGIN { printf "%.1f", t / 1000 }'
}

row() {
  local name="$1" file="$2"
  echo "| $name | $(CAMBRIA_PRELUDE="$WORK/base/runtime/chez/prelude.ss" min_ms "$BEFORE" --random-tape "$TAPE" "$file") | $(min_ms "$AFTER" --random-tape "$TAPE" "$file") |"
}

echo "| Example | Before ms | After ms |"
echo "|---|---:|---:|"
row "(empty: test/cases/core/function-app.cba)" test/cases/core/function-app.cba
for f in examples/*.cba; do
  [ "$f" = examples/local_state_gc.cba ] && continue
  row "$(basename "$f" .cba)" "$f"
done
