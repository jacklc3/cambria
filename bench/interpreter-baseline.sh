#!/bin/bash
# Times the interpreter on every example and prints a Markdown table.
#
# Each example runs RUNS times (default 15) as `cambria --random-tape`, so the
# random operations draw the same values as in the differential harness and
# every run does the same work. Times are wall-clock milliseconds for the whole
# process, start-up included; the "empty" row is a trivial programme and shows
# the start-up cost alone. The heap is capped with +RTS -M8g.
#
# Usage: bench/interpreter-baseline.sh [RUNS] > bench/interpreter-baseline.md

set -euo pipefail
cd "$(dirname "$0")/.."
export LC_ALL=C.UTF-8

RUNS="${1:-15}"
cabal build -v0 exe:cambria
BIN="$(cabal list-bin exe:cambria)"
TAPE=test/random-tape.txt

time_one() {
  local file="$1" times=() start end
  for _ in $(seq "$RUNS"); do
    start=$(date +%s%N)
    "$BIN" +RTS -M8g -RTS --random-tape "$TAPE" "$file" > /dev/null
    end=$(date +%s%N)
    times+=( $(( (end - start) / 1000 )) )
  done
  printf '%s\n' "${times[@]}" | sort -n | awk -v n="$RUNS" '
    { t[NR] = $1 }
    END { printf "%.1f | %.1f | %.1f", t[1] / 1000, t[int((n + 1) / 2)] / 1000, t[n] / 1000 }'
}

echo "| Example | min ms | median ms | max ms |"
echo "|---|---:|---:|---:|"
echo "| (empty: test/cases/core/function-app.cba) | $(time_one test/cases/core/function-app.cba) |"
for f in examples/*.cba; do
  echo "| $(basename "$f" .cba) | $(time_one "$f") |"
done
