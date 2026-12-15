# Benchmarks (M6)

Compiled Cambria against the reference interpreter, Koka, Effekt and OCaml 5, on the community
effect-handlers benchmark suite and on multi-shot local-state workloads of Cambria's own.
`bench/run.sh 5 > raw.md` produces the per-benchmark tables, from which the others are drawn.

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
median in milliseconds. Every system is compiled ahead and only its program's process is timed:

| System | Compiled ahead (not timed) | Timed region |
|---|---|---|
| Cambria compiler | `cambria-chez --emit` (front end, code generation), then Chez `compile-file` of the emitted Scheme (prelude and program) to a `.so`, with the default parameters that `cambria-chez` itself compiles with | `scheme --script prog.so`: Chez's process start-up and boot files (about 60 ms), loading the compiled code, the prelude's top-level initialisation, the run, printing the result |
| Koka | `koka -O3` to a native executable | the executable: process start-up, runtime initialisation, the run, printing |
| Effekt | `effekt --backend llvm -O --build` to a native executable | the same |
| OCaml | `ocamlopt -O3` to a native executable | the same |
| Cambria interpreter | nothing (it is an interpreter) | `cambria +RTS -M8g -RTS file.cba`: parsing, inference, evaluation |

A second Cambria column, "End to end", times `cambria-chez file.cba` as a user runs it: front end,
code generation, loading the cached compiled prelude, Chez compiling the program, and the run.
Each benchmark runs at two small sizes, where the interpreter can finish, and at the suite's large
input (the extra workloads at a size of a few seconds compiled); the interpreter does not run at
the large size. Every cell's printed result is compared across systems, and all agree (the Result
column). Runs are capped at 300 s (60 s for the interpreter) and 8 GB.

Systems, all installed inside the session:

| System | Version and build |
|---|---|
| Cambria interpreter | `cambria`, GHC 9.4.7, `-O1`, run with `+RTS -M8g` |
| Cambria compiler | `cambria-chez` at the commit below, Chez Scheme 9.5.8 |
| Koka | 3.2.9, built from source at tag `v3.2.9` (`facb793`) with GHC 9.4.7 (the GitHub release binaries are not reachable from the session), `koka -O3`, C backend through gcc 13.3 |
| Effekt | 0.89.0 from npm (`@effekt-lang/effekt`), Java 21, `--backend llvm -O`, clang 18.1.3 |
| OCaml | 5.3.0 (`ocaml-base-compiler`, opam 2.1.5 from Ubuntu, opam.ocaml.org reachable), multicont 1.0.3, `ocamlopt -O3` (ignored without flambda) |

Commit measured: `9cdd283`, whose compiler, prelude and front end are those of `228dbc7`, 15
December 2026. M3b (native stateful handlers) is not complete at that commit; M5 is. Machine: 4
vCPU Intel Xeon @ 2.10GHz, 15 GB RAM, Linux 6.18. The machine is a shared cloud VM, so differences
under about 10% are noise.

The four benchmarks that need a remainder (resume_nontail, tree_explore, triples, handler_sieve)
still use the `mod` written in Cambria: integer `div` and `mod` primitives are agreed but not yet
added, so their rows will change.

## Headline

Run-only times at the large size. The ratio columns are compiled Cambria's time divided by the
other system's (below 1 means Cambria is faster).

| Benchmark | n | Compiled | Koka | Effekt | OCaml | ÷ Koka | ÷ Effekt | ÷ OCaml |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| countdown | 200000000 | 4781 | 2081 | 6.0 | 2801 | 2.3 | 797 | 1.7 |
| fibonacci_recursive | 42 | 2559 | 1459 | 1194 | 1477 | 1.8 | 2.1 | 1.7 |
| product_early | 100000 | 3283 | 1628 | 322 | 170 | 2.0 | 10 | 19 |
| iterator | 40000000 | 860 | 291 | 21 | 294 | 3.0 | 41 | 2.9 |
| nqueens | 12 | 3381 | 2030 | 347 | 903 | 1.7 | 9.7 | 3.7 |
| generator | 25 | - | 8796 | 862 | 1169 | - | - | - |
| tree_explore | 16 | 1808 | 288 | 182 | 201 | 6.3 | 9.9 | 9.0 |
| triples | 300 | 642 | 1986 | 31 | 439 | 0.3 | 21 | 1.5 |
| parsing_dollars | 20000 | 8722 | 3377 | 6.0 | 2041 | 2.6 | 1454 | 4.3 |
| resume_nontail | 10000 | 1762 | 1386 | 72 | 314 | 1.3 | 24 | 5.6 |
| handler_sieve | 60000 | 8909 | 2156 | 400 | 3421 | 4.1 | 22 | 2.6 |
| nondet_state | 24 | 5835 | 4908 | 67 | 4505 | 1.2 | 87 | 1.3 |
| jumps_loop | 10000000 | 3594 | 1508 | 5.5 | 3151 | 2.4 | 653 | 1.1 |
| refs_backtrack | 18 | 1726 | - | - | - | - | - | - |
| partialdiff_nth | 8 | 1581 | - | - | - | - | - | - |

Compiled Cambria is faster than Koka on triples (0.3x), within 1.2x to 2.0x of Koka on
nondet_state, resume_nontail, nqueens, fibonacci and product_early, 2.3x to 4.1x on countdown,
jumps_loop, parsing_dollars, iterator and handler_sieve, and 6.3x on tree_explore. Against OCaml
it is level on jumps_loop (1.1x) and within 1.3x to 1.7x on nondet_state, triples, countdown and
fibonacci. Effekt is far ahead of everything on every benchmark with effects.

Run only against end to end: at the large sizes the two differ by less than the noise, as front
end, code generation and Chez compilation take about 20 ms in all.

| Benchmark | n | Compiled (run only) | End to end | Difference |
|---|---:|---:|---:|---:|
| countdown | 200000000 | 4781 | 4658 | -123 |
| fibonacci_recursive | 42 | 2559 | 2387 | -172 |
| product_early | 100000 | 3283 | 3522 | +239 |
| iterator | 40000000 | 860 | 858 | -2 |
| nqueens | 12 | 3381 | 3468 | +87 |
| tree_explore | 16 | 1808 | 1848 | +40 |
| triples | 300 | 642 | 709 | +67 |
| parsing_dollars | 20000 | 8722 | 8828 | +106 |
| resume_nontail | 10000 | 1762 | 1828 | +66 |
| handler_sieve | 60000 | 8909 | 8988 | +79 |
| nondet_state | 24 | 5835 | 5848 | +13 |
| jumps_loop | 10000000 | 3594 | 3428 | -166 |
| refs_backtrack | 18 | 1726 | 1659 | -67 |
| partialdiff_nth | 8 | 1581 | 1650 | +69 |

## Where Cambria is slower or faster, and a guess why

- **Handler-threaded state was the main cost, and M3b is removing it.** countdown, iterator,
  tree_explore and parsing_dollars use mutable variables with tail-resumptive clauses in Koka and
  OCaml. At `9955645` Cambria's function-carrier state handlers captured the continuation on every
  `get` and `set` (countdown 7.7x Koka, about 80 ns a step against 10 ns). M3b's native stateful
  handlers, keeping the state in a frame slot, bring countdown to 2.3x Koka (24 ns a step) and
  iterator from 6.6x to 3.0x. tree_explore is still 6.3x: its state is global, outside the
  multi-shot handler, which Koka and OCaml keep in a plain mutable variable.
- **Multi-shot is where Cambria is competitive.** triples (flip resumed twice, fail aborting) is
  3x faster than Koka, and nondet_state (every resumption sees its own captured state) is within
  1.2x of Koka and 1.3x of OCaml. CPS continuations are ordinary closures, so resuming twice copies
  nothing, while Koka and OCaml copy their continuation per resumption.
- **Pure code.** fibonacci is 1.8x Koka: CPS on Chez costs about 2x direct style even where M4
  keeps pure code direct, and Cambria's integers use Chez's generic arithmetic.
- **handler_sieve (4.1x Koka)** pays for the `mod` written in Cambria in every handler it visits.
- **Effekt's optimizer erases the effects** of countdown, parsing_dollars and jumps_loop: they take
  6 ms at every n, which is process start-up, so the ratios against Effekt there measure that
  optimization, not handler cost. Effekt also leads on iterator, triples, nondet_state and
  resume_nontail by 20x to 90x: its LLVM backend compiles known handlers to direct code and copies
  only small stack segments on multi-shot resumption.

## Compiler problems found

No mismatch or crash: every benchmark gives the same result in both back ends at every size run
(14 programs in the differential suite, and every cell of the tables), and no compiled run came
near the time or memory cap. One transient regression: at `635a489`, part-way through M3b,
parsing_dollars took 14.2 s against 9.2 s at `9955645`; at `228dbc7` it is back to 8.7 s.

The interpreter, however, leaks space under function-carrier state handlers, which makes it
quadratic: countdown takes 94 ms at n = 1000, 388 ms at 2000 and 1574 ms at 4000, holding 372 MB
live and spending 1.28 s of 1.5 s in GC at 4000, and exhausts 8 GB by n = 100000. jumps_loop and
iterator grow the same way. A likely cause is the lazy environment entries
(`def x (evalValue env v)` in `Interpreter/Semantics.hs`) keeping old environments reachable; not
investigated further, as the interpreter is out of scope.

## Compiled times across commits

Compiled Cambria at the large size at three commits, same machine and method except that the
first two columns are end to end (which at these sizes is within noise of run only).

| Benchmark | n | `9955645` (M5 complete) | `635a489` | `228dbc7` | Koka |
|---|---:|---:|---:|---:|---:|
| countdown | 200000000 | 16140 | 5028 | 4781 | 2081 |
| fibonacci_recursive | 42 | 2598 | 2499 | 2559 | 1459 |
| product_early | 100000 | 3428 | 3289 | 3283 | 1628 |
| iterator | 40000000 | 1917 | 867 | 860 | 291 |
| nqueens | 12 | 3278 | 3278 | 3381 | 2030 |
| tree_explore | 16 | 1937 | 1748 | 1808 | 288 |
| triples | 300 | 608 | 668 | 642 | 1986 |
| parsing_dollars | 20000 | 9158 | 14231 | 8722 | 3377 |
| resume_nontail | 10000 | 1829 | 1807 | 1762 | 1386 |
| handler_sieve | 60000 | 7718 | 9307 | 8909 | 2156 |
| nondet_state | 24 | 5198 | 5999 | 5835 | 4908 |
| jumps_loop | 10000000 | 4970 | 3627 | 3594 | 1508 |
| refs_backtrack | 18 | 1538 | 1648 | 1726 | - |
| partialdiff_nth | 8 | 1693 | 1629 | 1581 | - |

## Results per benchmark

A `-` means the system was not run at that size (the interpreter at the large size) or has no
program for the benchmark (Cambria for generator, the others for the Cambria-only workloads).

Start-up, the empty program `test/cases/core/function-app.cba`: interpreter 17 ms, compiled 69 ms, end to end 88 ms; Chez running a one-line script 63 ms.

### countdown

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 1000 | 0 | 123 | 69 | 78 | 7.0 | 6.5 | 6.8 |
| 3000 | 0 | 823 | 74 | 97 | 6.9 | 6.8 | 6.5 |
| 200000000 | 0 | - | 4781 | 4658 | 2081 | 6.0 | 2801 |

### fibonacci_recursive

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 20 | 6765 | 68 | 61 | 78 | 7.1 | 6.8 | 6.6 |
| 25 | 75025 | 589 | 68 | 78 | 6.9 | 6.5 | 6.3 |
| 42 | 267914296 | - | 2559 | 2387 | 1459 | 1194 | 1477 |

### product_early

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 10 | 0 | 68 | 61 | 89 | 7.0 | 7.2 | 6.6 |
| 100 | 0 | 518 | 72 | 87 | 8.4 | 6.2 | 6.4 |
| 100000 | 0 | - | 3283 | 3522 | 1628 | 322 | 170 |

### iterator

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 1000 | 500500 | 27 | 65 | 78 | 6.9 | 6.5 | 6.1 |
| 10000 | 50005000 | 879 | 68 | 88 | 7.3 | 6.9 | 6.7 |
| 40000000 | 800000020000000 | - | 860 | 858 | 291 | 21 | 294 |

### nqueens

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 6 | 4 | 37 | 65 | 88 | 6.7 | 6.1 | 5.9 |
| 8 | 92 | 388 | 75 | 97 | 9.8 | 6.9 | 8.0 |
| 12 | 14200 | - | 3381 | 3468 | 2030 | 347 | 903 |

### generator

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 10 | 2036 | - | - | - | 7.0 | 6.1 | 6.1 |
| 15 | 65519 | - | - | - | 13 | 7.3 | 8.5 |
| 25 | 67108837 | - | - | - | 8796 | 862 | 1169 |

### tree_explore

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 6 | 1001 | 178 | 66 | 98 | 6.9 | 6.3 | 6.2 |
| 8 | 1006 | 849 | 72 | 119 | 7.0 | 6.6 | 6.6 |
| 16 | 1005 | - | 1808 | 1848 | 288 | 182 | 201 |

### triples

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 40 | 81921252 | 118 | 70 | 88 | 11 | 6.7 | 7.5 |
| 80 | 698125116 | 948 | 82 | 107 | 47 | 7.1 | 17 |
| 300 | 460212934 | - | 642 | 709 | 1986 | 31 | 439 |

### parsing_dollars

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 50 | 1275 | 37 | 62 | 89 | 6.5 | 6.2 | 6.1 |
| 100 | 5050 | 218 | 61 | 87 | 6.6 | 5.9 | 6.3 |
| 20000 | 200010000 | - | 8722 | 8828 | 3377 | 6.0 | 2041 |

### resume_nontail

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 20 | 704 | 657 | 69 | 87 | 9.2 | 6.1 | 6.8 |
| 100 | 518 | 3388 | 85 | 109 | 18 | 7.5 | 10.0 |
| 10000 | 860 | - | 1762 | 1828 | 1386 | 72 | 314 |

### handler_sieve

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 200 | 4227 | 57 | 69 | 87 | 6.6 | 6.6 | 6.3 |
| 1000 | 76127 | 758 | 74 | 99 | 7.9 | 6.0 | 8.3 |
| 60000 | 171848738 | - | 8909 | 8988 | 2156 | 400 | 3421 |

### nondet_state

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 12 | 479232 | 88 | 84 | 99 | 8.2 | 7.1 | 8.5 |
| 16 | 13369344 | 1111 | 95 | 108 | 28 | 8.2 | 30 |
| 24 | 7549747200 | - | 5835 | 5848 | 4908 | 67 | 4505 |

### jumps_loop

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 1000 | 500500 | 58 | 70 | 98 | 7.4 | 6.0 | 6.9 |
| 10000 | 50005000 | 3339 | 70 | 98 | 8.4 | 6.2 | 11 |
| 10000000 | 50000005000000 | - | 3594 | 3428 | 1508 | 5.5 | 3151 |

### refs_backtrack

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 6 | 2016 | 27 | 65 | 97 | - | - | - |
| 10 | 84480 | 207 | 66 | 108 | - | - | - |
| 18 | 67239936 | - | 1726 | 1659 | - | - | - |

### partialdiff_nth

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 4 | 240 | 168 | 69 | 200 | - | - | - |
| 6 | 10080 | 2992 | 90 | 228 | - | - | - |
| 8 | 725760 | - | 1581 | 1650 | - | - | - |
