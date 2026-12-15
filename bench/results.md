# Benchmarks (M6)

Compiled Cambria against the reference interpreter, Koka, Effekt and OCaml 5, on the community
effect-handlers benchmark suite and on multi-shot local-state workloads of Cambria's own.
`bench/run.sh 5 > raw.md` produces every table below.

## Layout

| Path | Contents |
|---|---|
| `bench/suite/*.cba` | Cambria ports of [effect-handlers-bench](https://github.com/effect-handlers/effect-handlers-bench) (commit `255d299`, MIT licence, copyright 2021 effect-handlers) |
| `bench/multishot/*.cba` | Multi-shot workloads under handlers that thread state, based on `examples/` |
| `bench/systems/koka/` | The suite's Koka programs, plus Koka versions of `nondet_state` and `jumps_loop` |
| `bench/systems/ocaml/` | The suite's OCaml programs, plus OCaml versions of `nondet_state` and `jumps_loop` |
| `bench/systems/effekt/` | The suite's programs as maintained in the Effekt repository at `v0.89.0` (MIT licence), plus `nondet_state` and `jumps_loop` |
| `bench/systems/LICENSE-*` | The two licences |
| `bench/run.sh` | Builds every program, runs every system, prints the tables |

Each `.cba` file starts with `let n = <size> in`; the committed size is the suite's small input
(or a small one for the extra workloads), and `bench/run.sh` substitutes the others. The
differential harness (`cabal test cambria-diff`) now also runs `bench/suite` and `bench/multishot`
at their committed sizes, so interpreter and compiler must agree on every benchmark.

Changes to the borrowed programs: the suite's Koka programs were written for Koka 2.4, so
`parse-int-default(n)` became `parse-int.default(n)` for Koka 3. The suite's own Effekt programs
are for Effekt 0.2.1 and no longer compile, so the Effekt column uses the copies that the Effekt
repository maintains (`examples/benchmarks/effect_handlers_bench`, and `fibonacci_recursive` from
`duality_of_compilation`), with a runner that prints the result instead of a time. The OCaml
programs are unchanged.

## Ported and skipped

Ported: countdown, fibonacci_recursive, product_early, iterator, nqueens, tree_explore, triples,
parsing_dollars, resume_nontail, handler_sieve (10 of 11). Each gives the suite's expected small
output in both back ends.

Skipped: **generator**. The benchmark returns the continuation of `yield` inside a stream,
`Empty | Thunk(Int, Unit -> generator)`, so the handler's result type contains a function that
returns that same type. Cambria has no user-defined types and no recursive types other than the
built-in lists and maps, and the occurs check rejects the direct encoding (`Occurs check fails:
_t126 in _t128 * (_t129 -> (Unit + _t126)!{_e127})` for
`yield x k -> return (inr (x, k))`). The other systems' generator rows are still reported.

How the ports differ from the other languages, all forced by the language:

- **No integer remainder.** Cambria's only division is `/ : Int * Int -> Double`, with no way back
  to `Int`. resume_nontail, tree_explore, triples and handler_sieve need `mod`, which the ports
  define in Cambria by doubling the divisor (O(log(a/b)) calls). In handler_sieve this runs once
  per handler visited, so a good share of Cambria's time there is `mod`, not handlers.
- **State is handler-threaded.** countdown, iterator, parsing_dollars and tree_explore use
  mutable variables in the other languages (`var` in Koka and Effekt, `ref` in OCaml). The ports
  use state handlers in the function-carrier form, whose clauses capture the continuation.
- **No algebraic data types.** The suite's DAG tree `Node (t, n, t)` is the list `n :: t`, which
  has the same sharing; triples are nested pairs.
- `read` and `flip` are built-in operations: parsing_dollars calls its operation `!getc`; triples
  keeps `!flip`, whose built-in type it matches, and handles it.

## Extra workloads

All four resume continuations more than once under handlers that thread state.

| Benchmark | Based on | What it does |
|---|---|---|
| `nondet_state` | `pick_max.cba`, `local_state_fun.cba` | All 2^n paths of binary choices, with a get/put state handler *inside* the choice handler, so each resumption sees the state as it was at capture; sums the final states |
| `jumps_loop` | `jumps_sum.cba`, `local_state_gc.cba` | A loop of n iterations written as one `!label` and repeated `!goto`s: each goto resumes the label's continuation again, under a store of references (a weak map over fresh names) threaded by a handler outside |
| `refs_backtrack` | `local_state_fun.cba` | Like `nondet_state`, but each choice allocates a reference in the closure-chain store of `local_state_fun.cba`, which is inside the choice handler; every leaf reads back all n references |
| `partialdiff_nth` | `partialdiff.cba` | The nth derivative of x^(n+1) at 2, the order chosen at run time: `mult` resumes twice, `deriv` draws fresh names and resumes twice |

`nondet_state` and `jumps_loop` also have Koka, Effekt and OCaml versions, written for this
report in each language's idiom: in Koka and Effekt the state is a `var` (which both languages
backtrack under multiple resumption), in OCaml a function-carrier state handler like Cambria's,
with `Multicont` to resume twice; `jumps_loop` uses plain mutable variables outside the jump
handler in all three. `refs_backtrack` and `partialdiff_nth` are Cambria only.

## Method

`bench/run.sh` times whole processes with `date +%s%N`, five runs per cell, and reports the
median in milliseconds. Compiled Cambria is timed end to end as `cambria-chez file.cba` runs it
(front end, code generation, loading the cached compiled prelude, Chez compiling and running the
program), so every compiled cell includes a start-up of about 80 ms; Koka, Effekt and OCaml are
compiled ahead and only their executables are timed (a few ms of start-up). Each benchmark runs at
two small sizes, where the interpreter can finish, and at the suite's large input (the extra
workloads at a size of a few seconds compiled); the interpreter does not run at the large size.
Every cell's printed result is compared across systems, and all agree (the Result column).
Runs are capped at 300 s (60 s for the interpreter) and 8 GB.

Systems, all installed inside the session:

| System | Version and build |
|---|---|
| Cambria interpreter | `cambria`, GHC 9.4.7, `-O1`, run with `+RTS -M8g` |
| Cambria compiler | `cambria-chez` at the commit below, Chez Scheme 9.5.8 |
| Koka | 3.2.9, built from source at tag `v3.2.9` (`facb793`) with GHC 9.4.7 (the GitHub release binaries are not reachable from the session), `koka -O3`, C backend through gcc 13.3 |
| Effekt | 0.89.0 from npm (`@effekt-lang/effekt`), Java 21, `--backend llvm -O`, clang 18.1.3 |
| OCaml | 5.3.0 (`ocaml-base-compiler`, opam 2.1.5 from Ubuntu, opam.ocaml.org reachable), multicont 1.0.3, `ocamlopt -O3` (ignored without flambda) |

Commit measured: `9955645` (`M5 complete: Optimizer`), 15 December 2026. Machine: 4 vCPU Intel
Xeon @ 2.10GHz, 15 GB RAM, Linux 6.18. The machine is a shared cloud VM, so differences under
about 10% are noise.

## Headline

At the large size. The ratio columns are compiled Cambria's time divided by the other system's
(below 1 means Cambria is faster).

| Benchmark | n | Compiled | Koka | Effekt | OCaml | ÷ Koka | ÷ Effekt | ÷ OCaml |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| countdown | 200000000 | 16140 | 2089 | 6.3 | 2898 | 7.7 | 2562 | 5.6 |
| fibonacci_recursive | 42 | 2598 | 1424 | 1228 | 1394 | 1.8 | 2.1 | 1.9 |
| product_early | 100000 | 3428 | 1570 | 300 | 169 | 2.2 | 11 | 20 |
| iterator | 40000000 | 1917 | 289 | 21 | 296 | 6.6 | 91 | 6.5 |
| nqueens | 12 | 3278 | 2085 | 387 | 915 | 1.6 | 8.5 | 3.6 |
| generator | 25 | - | 9032 | 886 | 1163 | - | - | - |
| tree_explore | 16 | 1937 | 297 | 168 | 214 | 6.5 | 12 | 9.1 |
| triples | 300 | 608 | 2041 | 32 | 474 | 0.3 | 19 | 1.3 |
| parsing_dollars | 20000 | 9158 | 3417 | 7.1 | 2065 | 2.7 | 1290 | 4.4 |
| resume_nontail | 10000 | 1829 | 1373 | 76 | 300 | 1.3 | 24 | 6.1 |
| handler_sieve | 60000 | 7718 | 2085 | 401 | 3506 | 3.7 | 19 | 2.2 |
| nondet_state | 24 | 5198 | 5238 | 67 | 4556 | 1.0 | 78 | 1.1 |
| jumps_loop | 10000000 | 4970 | 1506 | 6.2 | 3378 | 3.3 | 802 | 1.5 |
| refs_backtrack | 18 | 1538 | - | - | - | - | - | - |
| partialdiff_nth | 8 | 1693 | - | - | - | - | - | - |

Compiled Cambria is faster than Koka on triples (0.3x), level with Koka and OCaml on
`nondet_state` (1.0x and 1.1x), within 1.3x to 2.2x of Koka on resume_nontail, nqueens, fibonacci
and product_early, and 2.7x to 7.7x behind Koka elsewhere. Effekt is far ahead of everything on every
benchmark with effects. Against the interpreter, see the per-benchmark tables: at the sizes the
interpreter can finish, compiled time is mostly its 80 ms start-up, so the speed-ups there (2x to
35x) are lower bounds; the interpreter cannot run the large sizes at all.

## Where Cambria is slower or faster, and a guess why

- **Handler-threaded state is the main cost.** countdown (7.7x Koka), iterator (6.6x),
  tree_explore (6.5x) and parsing_dollars (2.7x) use mutable variables with tail-resumptive
  clauses in Koka and OCaml, which run in place. Cambria's state handlers return a function of the
  state, so every `get` and `set` captures the continuation, allocates a closure and calls it:
  about 80 ns per countdown step against Koka's 10 ns. Native stateful handlers (M3b, now landing
  on `compiler`) are aimed at exactly this; see the follow-up table at the end.
- **Multi-shot with local state is where Cambria is competitive.** In `nondet_state` every
  continuation is resumed twice with the state captured; Koka and OCaml must also copy or rebuild
  their state per resumption, and the three come out level. triples (flip resumed twice, fail
  aborting) is 3.4x faster than Koka: CPS continuations are ordinary closures, so resuming twice
  costs no copying, whereas Koka's multi-shot resumption copies its continuation. tree_explore is
  also multi-shot, but its state is global, which Koka and OCaml keep in a plain mutable variable.
- **Pure code.** fibonacci is 1.8x Koka: CPS on Chez costs about 2x direct style even after M4
  keeps pure code direct, and Cambria's integers are Chez's generic arithmetic.
- **handler_sieve (3.7x Koka)** pays for `mod` written in Cambria in every handler it visits.
- **Effekt's optimizer erases the effects** of countdown, parsing_dollars and jumps_loop: they take
  6 to 7 ms at every n, which is process start-up, so the ratios against Effekt there measure that
  optimization, not handler cost. Effekt also leads on iterator, triples, nondet_state and
  resume_nontail by 20x to 90x: its LLVM backend compiles known handlers to direct code and copies
  only small stack segments on multi-shot resumption.

## Compiler problems found

No mismatch, crash or pathological slowness in the compiler: every benchmark gives the same result
in both back ends at every size run (14 programs in the differential suite, and every cell of the
tables below), and no compiled run came near the time or memory cap. The one performance problem seen
is a regression in the in-progress M3b work: parsing_dollars is 1.55x slower at `635a489` than at
`9955645` (see the follow-up section).

The interpreter, however, leaks space under function-carrier state handlers, which makes it
quadratic: countdown takes 94 ms at n = 1000, 388 ms at 2000 and 1574 ms at 4000, holding 372 MB
live and spending 1.28 s of 1.5 s in GC at 4000, and exhausts 8 GB by n = 100000. jumps_loop and
iterator grow the same way. A likely cause is the lazy environment entries
(`def x (evalValue env v)` in `Interpreter/Semantics.hs`) keeping old environments reachable; not
investigated further, as the interpreter is out of scope.

## Results per benchmark

A `-` means the system was not run at that size (the interpreter at the large size) or has no
program for the benchmark (Cambria for generator, the others for the Cambria-only workloads).

Start-up, the empty program `test/cases/core/function-app.cba`: interpreter 17 ms, compiled 78 ms.

### countdown

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 1000 | 0 | 110 | 88 | 6.6 | 6.4 | 6.3 |
| 3000 | 0 | 823 | 90 | 6.6 | 6.7 | 7.0 |
| 200000000 | 0 | - | 16140 | 2089 | 6.3 | 2898 |

### fibonacci_recursive

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 20 | 6765 | 67 | 78 | 6.7 | 6.5 | 6.3 |
| 25 | 75025 | 587 | 77 | 6.9 | 6.6 | 6.6 |
| 42 | 267914296 | - | 2598 | 1424 | 1228 | 1394 |

### product_early

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 10 | 0 | 78 | 88 | 6.9 | 6.0 | 6.2 |
| 100 | 0 | 558 | 88 | 9.5 | 10 | 6.5 |
| 100000 | 0 | - | 3428 | 1570 | 300 | 169 |

### iterator

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 1000 | 500500 | 27 | 77 | 6.9 | 6.5 | 6.2 |
| 10000 | 50005000 | 918 | 94 | 6.7 | 7.5 | 6.8 |
| 40000000 | 800000020000000 | - | 1917 | 289 | 21 | 296 |

### nqueens

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 6 | 4 | 38 | 89 | 6.8 | 6.1 | 6.3 |
| 8 | 92 | 389 | 90 | 9.6 | 7.9 | 8.5 |
| 12 | 14200 | - | 3278 | 2085 | 387 | 915 |

### generator

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 10 | 2036 | - | - | 6.7 | 6.1 | 6.1 |
| 15 | 65519 | - | - | 14 | 6.9 | 8.7 |
| 25 | 67108837 | - | - | 9032 | 886 | 1163 |

### tree_explore

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 6 | 1001 | 189 | 118 | 7.0 | 6.3 | 6.7 |
| 8 | 1006 | 870 | 118 | 7.8 | 6.8 | 7.1 |
| 16 | 1005 | - | 1937 | 297 | 168 | 214 |

### triples

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 40 | 81921252 | 128 | 102 | 14 | 6.9 | 8.5 |
| 80 | 698125116 | 999 | 120 | 49 | 7.0 | 17 |
| 300 | 460212934 | - | 608 | 2041 | 32 | 474 |

### parsing_dollars

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 50 | 1275 | 38 | 88 | 7.4 | 6.9 | 7.3 |
| 100 | 5050 | 229 | 99 | 6.8 | 6.7 | 6.5 |
| 20000 | 200010000 | - | 9158 | 3417 | 7.1 | 2065 |

### resume_nontail

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 20 | 704 | 687 | 98 | 9.2 | 6.6 | 8.4 |
| 100 | 518 | 3629 | 118 | 19 | 7.1 | 10 |
| 10000 | 860 | - | 1829 | 1373 | 76 | 300 |

### handler_sieve

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 200 | 4227 | 59 | 98 | 6.6 | 7.0 | 6.4 |
| 1000 | 76127 | 767 | 88 | 7.1 | 6.1 | 7.9 |
| 60000 | 171848738 | - | 7718 | 2085 | 401 | 3506 |

### nondet_state

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 12 | 479232 | 77 | 87 | 7.7 | 6.7 | 8.5 |
| 16 | 13369344 | 1048 | 107 | 29 | 7.1 | 26 |
| 24 | 7549747200 | - | 5198 | 5238 | 67 | 4556 |

### jumps_loop

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 1000 | 500500 | 58 | 88 | 8.2 | 6.7 | 7.2 |
| 10000 | 50005000 | 3470 | 98 | 8.5 | 6.3 | 10.0 |
| 10000000 | 50000005000000 | - | 4970 | 1506 | 6.2 | 3378 |

### refs_backtrack

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 6 | 2016 | 27 | 107 | - | - | - |
| 10 | 84480 | 238 | 108 | - | - | - |
| 18 | 67239936 | - | 1538 | - | - | - |

### partialdiff_nth

| n | Result | Interpreter | Compiled | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|
| 4 | 240 | 180 | 232 | - | - | - |
| 6 | 10080 | 3069 | 228 | - | - | - |
| 8 | 725760 | - | 1693 | - | - | - |


## Follow-up: native stateful handlers in progress

M3b work landed on `compiler` while this report was being written. The compiled column again at
`635a489` (`Reuse captured frames on the first resumption of a capture across a native frame`,
measured as `a93a1cc`, which only adds this report), same method, same machine; the differential
suite there is 208 files, 0 mismatch, 0 error, and every result agrees with the table above. This
is a snapshot of unfinished work, not a milestone.

| Benchmark | n | Compiled at `9955645` | Compiled at `635a489` | Ratio | Koka |
|---|---:|---:|---:|---:|---:|
| countdown | 200000000 | 16140 | 5028 | 0.31 | 2089 |
| fibonacci_recursive | 42 | 2598 | 2499 | 0.96 | 1424 |
| product_early | 100000 | 3428 | 3289 | 0.96 | 1570 |
| iterator | 40000000 | 1917 | 867 | 0.45 | 289 |
| nqueens | 12 | 3278 | 3278 | 1.00 | 2085 |
| tree_explore | 16 | 1937 | 1748 | 0.90 | 297 |
| triples | 300 | 608 | 668 | 1.10 | 2041 |
| parsing_dollars | 20000 | 9158 | 14231 | 1.55 | 3417 |
| resume_nontail | 10000 | 1829 | 1807 | 0.99 | 1373 |
| handler_sieve | 60000 | 7718 | 9307 | 1.21 | 2085 |
| nondet_state | 24 | 5198 | 5999 | 1.15 | 5238 |
| jumps_loop | 10000000 | 4970 | 3627 | 0.73 | 1506 |
| refs_backtrack | 18 | 1538 | 1648 | 1.07 | - |
| partialdiff_nth | 8 | 1693 | 1629 | 0.96 | - |

Running function-carrier handlers with their state in a frame slot makes countdown 3.2x faster
(now 2.4x Koka) and iterator 2.2x faster, and jumps_loop 1.4x. But parsing_dollars is 1.55x
*slower* (9.2 s to 14.2 s, confirmed by two further runs at 14.0 s), and handler_sieve (1.21x) and
nondet_state (1.15x) also slowed. parsing_dollars has a state handler (`!getc`) whose clause performs
`!stop`, which escapes to an outer handler, inside a summing state handler; that combination may be
falling off the new fast path. Reported for the M3b work, not investigated here.

Later M3b commits (`5a302e0`, `228dbc7`) were not measured. At `228dbc7` the differential suite,
including every benchmark here at its committed size, is 209 files: 179 match, 29 rejected,
1 skipped, 0 mismatch, 0 error.
