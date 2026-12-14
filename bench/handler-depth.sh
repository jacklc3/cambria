#!/bin/bash
# Usage: bench/handler-depth.sh [RUNS] > bench/handler-depth.md (several minutes)
# Cost per operation of bench/handler-depth/{reader,state}.cba when the handler is under depth
# others, compiled by the M2 compiler (BASE, which searches the handler frames) and the current one.
# An operation's cost is the time with OPS operations (BEFORE_OPS for BASE) less the time with none,
# divided by that number.

set -euo pipefail
cd "$(dirname "$0")/.."
export LC_ALL=C.UTF-8

RUNS="${1:-5}"
OPS=2000000
BEFORE_OPS=100000
BASE=7fb88bf
DEPTHS=(0 1 10 100 1000)

WORK="$(mktemp -d)"
trap 'git worktree remove --force "$WORK/base" > /dev/null 2>&1 || true; rm -rf "$WORK"' EXIT

cabal build -v0 exe:cambria-chez
AFTER="$(cabal list-bin exe:cambria-chez)"
git worktree add -q --detach "$WORK/base" "$BASE"
(cd "$WORK/base" && cabal build -v0 exe:cambria-chez)
BEFORE="$(cd "$WORK/base" && cabal list-bin exe:cambria-chez)"
CHEZ="$(command -v scheme || command -v chezscheme)"

instantiate() {
  sed -e "s/^let depth = [0-9]* in/let depth = $2 in/" -e "s/^let ops = [0-9]* in/let ops = $3 in/" \
    "bench/handler-depth/$1.cba" > "$WORK/$1-$2-$3.cba"
  echo "$WORK/$1-$2-$3.cba"
}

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

# Prints nanoseconds per operation, given the compiler and the prelude it was built with.
per_op() {
  local compiler="$1" prelude="$2" bench="$3" depth="$4" ops="$5" with without
  for n in "$ops" 0; do
    CAMBRIA_PRELUDE="$prelude" "$compiler" --emit "$WORK/p-$n.ss" "$(instantiate "$bench" "$depth" "$n")"
  done
  with=$(min_us "$CHEZ" --script "$WORK/p-$ops.ss")
  without=$(min_us "$CHEZ" --script "$WORK/p-0.ss")
  awk -v a="$with" -v b="$without" -v n="$ops" 'BEGIN { printf "%.0f", 1000 * (a - b) / n }'
}

echo "| Workload | Depth | Before (M2) ns/op | After (M4) ns/op |"
echo "|---|---:|---:|---:|"
for bench in reader state; do
  for depth in "${DEPTHS[@]}"; do
    before=$(per_op "$BEFORE" "$WORK/base/runtime/chez/prelude.ss" "$bench" "$depth" "$BEFORE_OPS")
    after=$(per_op "$AFTER" runtime/chez/prelude.ss "$bench" "$depth" "$OPS")
    echo "| $bench | $depth | $before | $after |"
  done
done
