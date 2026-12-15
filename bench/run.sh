#!/bin/bash
# Usage: bench/run.sh [RUNS] [BENCH...] > bench/results-raw.md (an hour or more with every system)
# Runs bench/suite and bench/multishot in the interpreter and the compiler, and the programs of
# bench/systems in Koka, Effekt and OCaml where they are installed, and prints a markdown table per
# benchmark: the median wall-clock time of RUNS runs at each size, and the result, which must agree.
#
# Tools come from the PATH or from KOKA, EFFEKT and OPAM (with OCAML_SWITCH, which needs multicont).
# Every system is compiled ahead and only its program's process is timed: for Cambria, `cambria-chez
# --emit` and Chez's compile-file make a .so, and the timed run is `scheme --script prog.so`. A second
# column times `cambria-chez file` end to end (front end, code generation, Chez compiling and running).

set -euo pipefail
cd "$(dirname "$0")/.."
export LC_ALL=C.UTF-8

RUNS="${1:-5}"
shift || true
CAP=300
INTERP_CAP=60
MEM_KB=8000000
KOKA="${KOKA:-$(command -v koka || true)}"
EFFEKT="${EFFEKT:-$(command -v effekt || true)}"
OPAM="${OPAM:-$(command -v opam || true)}"
OCAML_SWITCH="${OCAML_SWITCH:-5.3.0}"

# group name|interpreter sizes|further sizes: the interpreter runs only the first list. The further
# size of each suite benchmark is the large input of effect-handlers-bench.
BENCHES=(
  "suite countdown|1000 3000|200000000"
  "suite fibonacci_recursive|20 25|42"
  "suite product_early|10 100|100000"
  "suite iterator|1000 10000|40000000"
  "suite nqueens|6 8|12"
  "suite generator|10 15|25"
  "suite tree_explore|6 8|16"
  "suite triples|40 80|300"
  "suite parsing_dollars|50 100|20000"
  "suite resume_nontail|20 100|10000"
  "suite handler_sieve|200 1000|60000"
  "multishot nondet_state|12 16|24"
  "multishot jumps_loop|1000 10000|10000000"
  "multishot refs_backtrack|6 10|18"
  "multishot partialdiff_nth|4 6|8"
)
if [ "$#" -gt 0 ]; then
  wanted=" $* "
  selected=()
  for b in "${BENCHES[@]}"; do
    name="${b%%|*}"; name="${name#* }"
    if [[ "$wanted" == *" $name "* ]]; then selected+=("$b"); fi
  done
  BENCHES=("${selected[@]}")
fi

WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cabal build -v0 exe:cambria exe:cambria-chez
CAMBRIA="$(cabal list-bin exe:cambria)"
CAMBRIA_CHEZ="$(cabal list-bin exe:cambria-chez)"
CHEZ="$(command -v scheme || command -v chezscheme)"

ocaml() { "$OPAM" exec --switch="$OCAML_SWITCH" -- "$@"; }
HAVE_OCAML=""
if [ -n "$OPAM" ]; then
  MULTICONT="$("$OPAM" var --switch="$OCAML_SWITCH" lib 2> /dev/null || true)/multicont"
  if [ -d "$MULTICONT" ]; then HAVE_OCAML=1; fi
fi

# Builds bench/systems/<system>/<name> into $WORK/<system>/<name>, or fails if it has no such program.
build() {
  local system="$1" name="$2" out="$WORK/$1"
  mkdir -p "$out"
  case "$system" in
    koka)
      [ -n "$KOKA" ] && [ -f "bench/systems/koka/$name.kk" ] || return 1
      mkdir -p "$out/$name.d"
      cp "bench/systems/koka/$name.kk" "$out/$name.d/main.kk"
      (cd "$out/$name.d" && "$KOKA" -O3 --builddir="$out/build" -o "$out/$name" main.kk) > "$out/$name.log" 2>&1
      chmod +x "$out/$name" ;;
    effekt)
      [ -n "$EFFEKT" ] && [ -f "bench/systems/effekt/$name.effekt" ] || return 1
      (cd bench/systems/effekt && "$EFFEKT" --backend llvm -O --build -o "$out" "$name.effekt") > "$out/$name.log" 2>&1
      [ -x "$out/$name" ] ;;
    ocaml)
      [ -n "$HAVE_OCAML" ] && [ -f "bench/systems/ocaml/$name.ml" ] || return 1
      mkdir -p "$out/$name.d"
      cp "bench/systems/ocaml/$name.ml" "$out/$name.d/main.ml"
      (cd "$out/$name.d" && ocaml ocamlopt -O3 -I "$MULTICONT" multicont.cmxa main.ml -o "$out/$name") > "$out/$name.log" 2>&1 ;;
  esac
}

# Emits and compiles a Cambria program with the parameters Chez uses when cambria-chez runs it.
compile_cambria() {
  local so="${1%.cba}.so"
  "$CAMBRIA_CHEZ" --emit "${1%.cba}.ss" "$1"
  echo "(compile-file \"${1%.cba}.ss\" \"$so\")" | "$CHEZ" -q > /dev/null
  echo "$so"
}

instantiate() {
  sed "s/^let n = [0-9]* in/let n = $3 in/" "bench/$1/$2.cba" > "$WORK/$2-$3.cba"
  echo "$WORK/$2-$3.cba"
}

# The value alone: Cambria prints "Pure: v : type", and jumps_loop's handler wraps it in inl.
normalise() { sed -e 's/^Pure: //' -e 's/ : .*$//' -e 's/^inl //'; }

# Runs a command RUNS times, each within CAP seconds; prints "median_ms result", or "timeout",
# "memory" or "error".
measure() {
  local times=() out start end status
  for _ in $(seq "$RUNS"); do
    start=$(date +%s%N)
    set +e
    out=$( (ulimit -v "$MEM_KB"; timeout "$CAP" "$@") 2> "$WORK/stderr" | normalise)
    status=${PIPESTATUS[0]}
    set -e
    end=$(date +%s%N)
    if [ "$status" -eq 124 ]; then echo "timeout"; return; fi
    if grep -q -i -e 'heap exhausted' -e 'out of memory' -e 'cannot allocate' "$WORK/stderr"; then echo "memory"; return; fi
    if [ "$status" -ne 0 ] || [ -z "$out" ]; then echo "error"; return; fi
    times+=( $(( (end - start) / 1000 )) )
  done
  printf '%s\n' "${times[@]}" | sort -n | awk -v n="$RUNS" -v r="$out" '
    { t[NR] = $1 }
    END { m = (n % 2) ? t[(n + 1) / 2] : (t[n / 2] + t[n / 2 + 1]) / 2
          printf (m < 10000 ? "%.1f %s\n" : "%.0f %s\n"), m / 1000, r }'
}

version() { "$@" 2>&1 | grep -v -e '^Picked up' -e '^\[WARNING\]' | head -1; }

echo "Commit measured: \`$(git rev-parse --short HEAD)\`$(git diff --quiet HEAD -- src runtime || echo ' (with uncommitted changes to src or runtime)'), $(date -u '+%d %B %Y')."
echo
echo "Machine: $(nproc) vCPU $(grep -m1 'model name' /proc/cpuinfo | sed 's/.*: //'), $(free -g | awk '/Mem:/ { print $2 }') GB RAM, $(uname -sr)."
echo
echo "| System | Version |"
echo "|---|---|"
echo "| GHC (front end, interpreter) | $(version ghc --numeric-version) |"
echo "| Chez Scheme | $(version "$CHEZ" --version) |"
if [ -n "$KOKA" ]; then echo "| Koka | $(version "$KOKA" --version) |"; fi
if [ -n "$EFFEKT" ]; then echo "| Effekt | $(version "$EFFEKT" --version), LLVM backend, clang $(version clang -dumpversion) |"; fi
if [ -n "$HAVE_OCAML" ]; then echo "| OCaml | $(version ocaml ocamlopt -version), multicont $(version "$OPAM" show --switch="$OCAML_SWITCH" -f version multicont) |"; fi
echo
echo "Runs per cell: $RUNS, median wall-clock milliseconds. A run is capped at ${CAP} s (${INTERP_CAP} s for the interpreter) and 8 GB; once a system exceeds a cap, its larger sizes are not run."
echo

empty=test/cases/core/function-app.cba
cp "$empty" "$WORK/empty.cba"
echo '(display 0) (newline)' > "$WORK/nothing.ss"
echo "Start-up (empty program, $empty): interpreter $(measure "$CAMBRIA" +RTS -M8g -RTS "$empty" | cut -d' ' -f1) ms, compiled $(measure "$CHEZ" --script "$(compile_cambria "$WORK/empty.cba")" | cut -d' ' -f1) ms, end to end $(measure "$CAMBRIA_CHEZ" "$empty" | cut -d' ' -f1) ms; Chez running a one-line script $(measure "$CHEZ" --script "$WORK/nothing.ss" | cut -d' ' -f1) ms."
echo

SYSTEMS=(koka effekt ocaml)
for b in "${BENCHES[@]}"; do
  spec="${b%%|*}"; rest="${b#*|}"
  group="${spec% *}"; name="${spec#* }"
  interp_sizes="${rest%%|*}"; more_sizes="${rest#*|}"
  declare -A built=()
  for s in "${SYSTEMS[@]}"; do
    if build "$s" "$name"; then built[$s]=1; else built[$s]=""; fi
  done
  has_cambria=""; [ -f "bench/$group/$name.cba" ] && has_cambria=1

  echo "### $name"
  echo
  echo "| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |"
  echo "|---:|---:|---:|---:|---:|---:|---:|---:|"
  declare -A stopped=()
  for n in $interp_sizes $more_sizes; do
    cells=() results=()
    for sys in interp chez e2e "${SYSTEMS[@]}"; do
      cell="-"
      if [ -n "${stopped[$sys]:-}" ]; then
        cell="${stopped[$sys]}"
      else
        r=""
        case "$sys" in
          interp)
            if [ -n "$has_cambria" ] && [[ " $interp_sizes " == *" $n "* ]]; then
              r=$(CAP=$INTERP_CAP measure "$CAMBRIA" +RTS -M8g -RTS "$(instantiate "$group" "$name" "$n")")
            fi ;;
          chez)
            if [ -n "$has_cambria" ]; then r=$(measure "$CHEZ" --script "$(compile_cambria "$(instantiate "$group" "$name" "$n")")"); fi ;;
          e2e)
            if [ -n "$has_cambria" ]; then r=$(measure "$CAMBRIA_CHEZ" "$(instantiate "$group" "$name" "$n")"); fi ;;
          *)
            if [ -n "${built[$sys]}" ]; then r=$(measure "$WORK/$sys/$name" "$n"); fi ;;
        esac
        case "$r" in
          "") ;;
          timeout) cell="> $([ "$sys" = interp ] && echo "$INTERP_CAP" || echo "$CAP") s"; stopped[$sys]="$cell" ;;
          memory) cell="> 8 GB"; stopped[$sys]="$cell" ;;
          error) cell="error"; stopped[$sys]="error" ;;
          *) cell="${r%% *}"; results+=("${r#* }") ;;
        esac
      fi
      cells+=("$cell")
    done
    result="-"
    if [ "${#results[@]}" -gt 0 ]; then
      result="${results[0]}"
      for x in "${results[@]}"; do
        if [ "$x" != "$result" ]; then result="DISAGREE: $(printf '%s/' "${results[@]}")"; break; fi
      done
    fi
    echo "| $n | $result | $(IFS='|'; echo "${cells[*]}" | sed 's/|/ | /g') |"
  done
  unset built stopped
  echo
done
