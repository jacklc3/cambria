#!/bin/bash
# Usage: bench/store.sh [RUNS] > bench/store.md (several minutes)
# Cost per store step of bench/store/{map,weak}.cba at several store sizes, compiled with the M1
# prelude (association lists) and the current one, and interpreted. A step's cost is the time with
# OPS steps less the time with none, divided by OPS, so building the store and start-up cancel out.

set -euo pipefail
cd "$(dirname "$0")/.."
export LC_ALL=C.UTF-8

RUNS="${1:-5}"
OPS=200000
BEFORE_OPS=20000
INTERP_OPS=2000
SIZES=(10 100 1000 10000 100000)
BEFORE_MAX=10000
INTERP_MAX=1000

cabal build -v0 exe:cambria exe:cambria-chez
CAMBRIA="$(cabal list-bin exe:cambria)"
CHEZ_COMPILER="$(cabal list-bin exe:cambria-chez)"
CHEZ="$(command -v scheme || command -v chezscheme)"

WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT
git show cbbf51d:runtime/chez/prelude.ss > "$WORK/prelude-m1.ss"

instantiate() {
  sed -e "s/^let size = [0-9]* in/let size = $2 in/" -e "s/^let ops = [0-9]* in/let ops = $3 in/" \
    "bench/store/$1.cba" > "$WORK/$1-$2-$3.cba"
  echo "$WORK/$1-$2-$3.cba"
}

min_ms() {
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

# Prints microseconds per step for a compiled program, given the prelude to emit it with.
compiled() {
  local prelude="$1" bench="$2" size="$3" ops="$4" with without
  for n in "$ops" 0; do
    CAMBRIA_PRELUDE="$prelude" "$CHEZ_COMPILER" --emit "$WORK/p-$n.ss" "$(instantiate "$bench" "$size" "$n")"
  done
  with=$(min_ms "$CHEZ" --script "$WORK/p-$ops.ss")
  without=$(min_ms "$CHEZ" --script "$WORK/p-0.ss")
  awk -v a="$with" -v b="$without" -v n="$ops" 'BEGIN { printf "%.2f", (a - b) / n }'
}

interpreted() {
  local bench="$1" size="$2" with without
  with=$(min_ms "$CAMBRIA" +RTS -M8g -RTS "$(instantiate "$bench" "$size" "$INTERP_OPS")")
  without=$(min_ms "$CAMBRIA" +RTS -M8g -RTS "$(instantiate "$bench" "$size" 0)")
  awk -v a="$with" -v b="$without" -v n="$INTERP_OPS" 'BEGIN { printf "%.2f", (a - b) / n }'
}

echo "| Workload | Store size | M1 compiled µs/step | M2 compiled µs/step | Interpreter µs/step |"
echo "|---|---:|---:|---:|---:|"
for bench in map weak; do
  for size in "${SIZES[@]}"; do
    before="-"; interp="-"
    if [ "$size" -le "$BEFORE_MAX" ]; then before=$(compiled "$WORK/prelude-m1.ss" "$bench" "$size" "$BEFORE_OPS"); fi
    after=$(compiled runtime/chez/prelude.ss "$bench" "$size" "$OPS")
    if [ "$size" -le "$INTERP_MAX" ]; then interp=$(interpreted "$bench" "$size"); fi
    echo "| $bench | $size | $before | $after | $interp |"
  done
done
