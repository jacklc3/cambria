#!/bin/bash
# Usage: [BASE=<commit>] bench/optimizer.sh [RUNS] [PROGRAMS...] > bench/optimizer.md
# Run time of each bench/optimizer program compiled at BASE and in the working tree: the time at
# its size less the time at size 0, so start-up and compiling the program cancel out. Each time is
# the minimum of RUNS runs of the emitted Scheme.

set -euo pipefail
cd "$(dirname "$0")/.."
export LC_ALL=C.UTF-8

RUNS="${1:-5}"
shift || true
BASE="${BASE:-3a03ae0}"
if [ "$#" -gt 0 ]; then PROGRAMS=("$@"); else PROGRAMS=(bench/optimizer/*.cba); fi

WORK="$(mktemp -d)"
trap 'git worktree remove --force "$WORK/base" > /dev/null 2>&1 || true; rm -rf "$WORK"' EXIT

cabal build -v0 exe:cambria-chez
AFTER="$(cabal list-bin exe:cambria-chez)"
git worktree add -q --detach "$WORK/base" "$BASE"
(cd "$WORK/base" && cabal build -v0 exe:cambria-chez)
BEFORE="$(cd "$WORK/base" && cabal list-bin exe:cambria-chez)"
CHEZ="$(command -v scheme || command -v chezscheme)"

min_us() {
  local best="" start end t
  for _ in $(seq "$RUNS"); do
    start=$(date +%s%N)
    timeout 600 "$@" > /dev/null
    end=$(date +%s%N)
    t=$(( (end - start) / 1000 ))
    if [ -z "$best" ] || [ "$t" -lt "$best" ]; then best=$t; fi
  done
  echo "$best"
}

# Prints the run time in ms of a program compiled by the given compiler and prelude.
run_ms() {
  local compiler="$1" prelude="$2" file="$3" name with without
  name="$(basename "$file" .cba)"
  sed -e 's/^let size = [0-9]* in/let size = 0 in/' "$file" > "$WORK/$name-0.cba"
  CAMBRIA_PRELUDE="$prelude" "$compiler" --emit "$WORK/with.ss" "$file"
  CAMBRIA_PRELUDE="$prelude" "$compiler" --emit "$WORK/without.ss" "$WORK/$name-0.cba"
  with=$(min_us "$CHEZ" --script "$WORK/with.ss")
  without=$(min_us "$CHEZ" --script "$WORK/without.ss")
  awk -v a="$with" -v b="$without" 'BEGIN { printf "%.1f", (a - b) / 1000 }'
}

echo "| Program | Size | Before ($BASE) ms | After ms |"
echo "|---|---:|---:|---:|"
for file in "${PROGRAMS[@]}"; do
  size="$(sed -n 's/^let size = \([0-9]*\) in/\1/p' "$file")"
  before=$(run_ms "$BEFORE" "$WORK/base/runtime/chez/prelude.ss" "$file")
  after=$(run_ms "$AFTER" runtime/chez/prelude.ss "$file")
  echo "| $(basename "$file" .cba) | $size | $before | $after |"
done
