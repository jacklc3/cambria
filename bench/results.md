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

- **Remainders.** resume_nontail, tree_explore, triples and handler_sieve use the `mod` primitive
  (Haskell's floor semantics), added after the first measurement. Before it, the ports defined
  `mod` in Cambria by doubling the divisor; see "The mod primitive" below.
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

Commit measured: `2bb9ffb`, 15 December 2026: M5 and M3b (native stateful handlers) are complete,
and the integer `div` and `mod` primitives are in. Machine: 4 vCPU Intel Xeon @ 2.10GHz, 15 GB
RAM, Linux 6.18. The machine is a shared cloud VM, so differences under about 10% are noise.

## Headline

Run-only times at the large size. The ratio columns are compiled Cambria's time divided by the
other system's (below 1 means Cambria is faster).

| Benchmark | n | Compiled | Koka | Effekt | OCaml | ÷ Koka | ÷ Effekt | ÷ OCaml |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| countdown | 200000000 | 4820 | 2078 | 6.5 | 2858 | 2.3 | 742 | 1.7 |
| fibonacci_recursive | 42 | 2504 | 1443 | 1250 | 1472 | 1.7 | 2.0 | 1.7 |
| product_early | 100000 | 3249 | 1509 | 304 | 170 | 2.2 | 11 | 19 |
| iterator | 40000000 | 763 | 278 | 20 | 288 | 2.7 | 38 | 2.6 |
| nqueens | 12 | 3207 | 1966 | 359 | 861 | 1.6 | 8.9 | 3.7 |
| generator | 25 | - | 8907 | 829 | 1200 | - | - | - |
| tree_explore | 16 | 675 | 269 | 187 | 205 | 2.5 | 3.6 | 3.3 |
| triples | 300 | 619 | 2034 | 32 | 443 | 0.30 | 19 | 1.4 |
| parsing_dollars | 20000 | 9011 | 3217 | 5.9 | 1984 | 2.8 | 1527 | 4.5 |
| resume_nontail | 10000 | 584 | 1330 | 74 | 314 | 0.44 | 7.9 | 1.9 |
| handler_sieve | 60000 | 3611 | 2027 | 407 | 3339 | 1.8 | 8.9 | 1.1 |
| nondet_state | 24 | 4367 | 5028 | 65 | 4327 | 0.87 | 67 | 1.0 |
| jumps_loop | 10000000 | 3427 | 1567 | 6.4 | 3336 | 2.2 | 535 | 1.0 |
| refs_backtrack | 18 | 1517 | - | - | - | - | - | - |
| partialdiff_nth | 8 | 1564 | - | - | - | - | - | - |

Compiled Cambria is faster than Koka on triples (0.30x), resume_nontail (0.44x) and nondet_state
(0.87x), within 1.6x to 2.5x of Koka on nqueens, fibonacci, handler_sieve, jumps_loop, countdown,
product_early and tree_explore, and 2.7x to 2.8x on iterator and parsing_dollars. Against OCaml it
is level on nondet_state, jumps_loop and handler_sieve (1.0x to 1.1x) and within 1.4x to 1.9x on
triples, fibonacci, countdown and resume_nontail. Effekt is far ahead of everything on every
benchmark with effects.

Run only against end to end: at the large sizes the two differ by little more than the noise, as
front end, code generation and Chez compilation take 10 to 20 ms for these programs.

| Benchmark | n | Compiled (run only) | End to end | Difference |
|---|---:|---:|---:|---:|
| countdown | 200000000 | 4820 | 4787 | -33 |
| fibonacci_recursive | 42 | 2504 | 2478 | -26 |
| product_early | 100000 | 3249 | 3398 | +149 |
| iterator | 40000000 | 763 | 827 | +64 |
| nqueens | 12 | 3207 | 3289 | +82 |
| tree_explore | 16 | 675 | 718 | +43 |
| triples | 300 | 619 | 668 | +49 |
| parsing_dollars | 20000 | 9011 | 8989 | -22 |
| resume_nontail | 10000 | 584 | 677 | +93 |
| handler_sieve | 60000 | 3611 | 3859 | +248 |
| nondet_state | 24 | 4367 | 4347 | -20 |
| jumps_loop | 10000000 | 3427 | 3627 | +200 |
| refs_backtrack | 18 | 1517 | 1569 | +52 |
| partialdiff_nth | 8 | 1564 | 1769 | +205 |

## The mod primitive

The four benchmarks that need a remainder, run only at `2bb9ffb` (median of 5), with the `mod`
the ports first defined in Cambria (from `a27e882`) and with the primitive:

| Benchmark | n | Cambria `mod` | `mod` primitive | Speed-up |
|---|---:|---:|---:|---:|
| resume_nontail | 10000 | 1755 | 673 | 2.6x |
| tree_explore | 16 | 1796 | 704 | 2.6x |
| triples | 300 | 647 | 654 | 1.0x |
| handler_sieve | 60000 | 7968 | 3901 | 2.0x |

triples is unchanged because its remainders are of sums already below twice the divisor, which the
Cambria `mod` settled in one step. The headline rows differ slightly from these (they are another
set of five runs).

## Where Cambria is slower or faster, and a guess why

- **Multi-shot is where Cambria is competitive.** triples (flip resumed twice, fail aborting) is
  3.3x faster than Koka, and nondet_state (every resumption sees its own captured state) is faster
  than Koka and level with OCaml. CPS continuations are ordinary closures, so resuming twice copies
  nothing, while Koka and OCaml copy their continuation per resumption.
- **Resuming in non-tail position** (resume_nontail) is 2.3x faster than Koka, though 1.9x behind
  OCaml, whose resumption of a one-shot continuation is a stack switch.
- **Handler-threaded state was the main cost, and M3b removed most of it.** countdown, iterator,
  tree_explore and parsing_dollars use mutable variables with tail-resumptive clauses in Koka and
  OCaml. At `9955645` Cambria's function-carrier state handlers captured the continuation on every
  `get` and `set` (countdown 7.7x Koka, about 80 ns a step against 10 ns). With native stateful
  handlers countdown is 2.3x Koka (24 ns a step) and iterator 2.7x. parsing_dollars (2.8x) did not
  improve: its state handler's clause performs `!stop`, which escapes to an outer handler.
- **Pure code.** fibonacci is 1.7x Koka: CPS on Chez costs about 2x direct style even where M4
  keeps pure code direct, and Cambria's integers use Chez's generic arithmetic.
- **Effekt's optimizer erases the effects** of countdown, parsing_dollars and jumps_loop: they take
  6 ms at every n, which is process start-up, so the ratios against Effekt there measure that
  optimization, not handler cost. Effekt also leads on iterator, triples, nondet_state and
  resume_nontail by 8x to 70x: its LLVM backend compiles known handlers to direct code and copies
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

Compiled Cambria at the large size at four commits, same machine and method except that the first
two columns are end to end (which at these sizes is within noise of run only). The last column
also has the `mod` primitive, which accounts for most of the change in resume_nontail,
tree_explore and handler_sieve.

| Benchmark | n | `9955645` (M5 complete) | `635a489` | `228dbc7` | `2bb9ffb` (M3b complete, `mod`) | Koka |
|---|---:|---:|---:|---:|---:|---:|
| countdown | 200000000 | 16140 | 5028 | 4781 | 4820 | 2078 |
| fibonacci_recursive | 42 | 2598 | 2499 | 2559 | 2504 | 1443 |
| product_early | 100000 | 3428 | 3289 | 3283 | 3249 | 1509 |
| iterator | 40000000 | 1917 | 867 | 860 | 763 | 278 |
| nqueens | 12 | 3278 | 3278 | 3381 | 3207 | 1966 |
| tree_explore | 16 | 1937 | 1748 | 1808 | 675 | 269 |
| triples | 300 | 608 | 668 | 642 | 619 | 2034 |
| parsing_dollars | 20000 | 9158 | 14231 | 8722 | 9011 | 3217 |
| resume_nontail | 10000 | 1829 | 1807 | 1762 | 584 | 1330 |
| handler_sieve | 60000 | 7718 | 9307 | 8909 | 3611 | 2027 |
| nondet_state | 24 | 5198 | 5999 | 5835 | 4367 | 5028 |
| jumps_loop | 10000000 | 4970 | 3627 | 3594 | 3427 | 1567 |
| refs_backtrack | 18 | 1538 | 1648 | 1726 | 1517 | - |
| partialdiff_nth | 8 | 1693 | 1629 | 1581 | 1564 | - |

## Results per benchmark

A `-` means the system was not run at that size (the interpreter at the large size) or has no
program for the benchmark (Cambria for generator, the others for the Cambria-only workloads).

Start-up, the empty program `test/cases/core/function-app.cba`: interpreter 17 ms, compiled 68 ms, end to end 78 ms; Chez running a one-line script 64 ms.

### countdown

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 1000 | 0 | 110 | 67 | 88 | 6.7 | 6.7 | 6.6 |
| 3000 | 0 | 831 | 72 | 88 | 7.0 | 6.3 | 7.0 |
| 200000000 | 0 | - | 4820 | 4787 | 2078 | 6.5 | 2858 |

### fibonacci_recursive

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 20 | 6765 | 58 | 71 | 78 | 6.5 | 5.9 | 6.4 |
| 25 | 75025 | 527 | 70 | 88 | 7.0 | 6.5 | 6.5 |
| 42 | 267914296 | - | 2504 | 2478 | 1443 | 1250 | 1472 |

### product_early

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 10 | 0 | 77 | 71 | 88 | 8.9 | 6.9 | 6.3 |
| 100 | 0 | 559 | 74 | 89 | 8.2 | 6.6 | 6.2 |
| 100000 | 0 | - | 3249 | 3398 | 1509 | 304 | 170 |

### iterator

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 1000 | 500500 | 28 | 63 | 78 | 6.5 | 6.9 | 6.3 |
| 10000 | 50005000 | 889 | 65 | 78 | 6.7 | 6.6 | 6.7 |
| 40000000 | 800000020000000 | - | 763 | 827 | 278 | 20 | 288 |

### nqueens

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 6 | 4 | 37 | 65 | 89 | 6.7 | 6.2 | 6.3 |
| 8 | 92 | 357 | 76 | 98 | 9.3 | 6.6 | 7.2 |
| 12 | 14200 | - | 3207 | 3289 | 1966 | 359 | 861 |

### generator

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 10 | 2036 | - | - | - | 9.3 | 6.5 | 6.3 |
| 15 | 65519 | - | - | - | 16 | 7.5 | 8.3 |
| 25 | 67108837 | - | - | - | 8907 | 829 | 1200 |

### tree_explore

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 6 | 1001 | 67 | 68 | 108 | 6.8 | 7.0 | 7.5 |
| 8 | 1006 | 233 | 70 | 108 | 7.2 | 6.3 | 6.8 |
| 16 | 1005 | - | 675 | 718 | 269 | 187 | 205 |

### triples

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 40 | 81921252 | 88 | 69 | 98 | 12 | 6.4 | 7.5 |
| 80 | 698125116 | 710 | 82 | 98 | 44 | 6.6 | 16 |
| 300 | 460212934 | - | 619 | 668 | 2034 | 32 | 443 |

### parsing_dollars

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 50 | 1275 | 37 | 66 | 98 | 7.2 | 6.5 | 6.2 |
| 100 | 5050 | 229 | 64 | 87 | 6.9 | 6.1 | 6.2 |
| 20000 | 200010000 | - | 9011 | 8989 | 3217 | 5.9 | 1984 |

### resume_nontail

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 20 | 704 | 117 | 69 | 87 | 8.7 | 6.1 | 7.1 |
| 100 | 518 | 597 | 75 | 100 | 18 | 7.0 | 9.7 |
| 10000 | 860 | - | 584 | 677 | 1330 | 74 | 314 |

### handler_sieve

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 200 | 4227 | 17 | 66 | 87 | 6.2 | 6.0 | 5.9 |
| 1000 | 76127 | 138 | 72 | 77 | 7.3 | 6.1 | 7.9 |
| 60000 | 171848738 | - | 3611 | 3859 | 2027 | 407 | 3339 |

### nondet_state

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 12 | 479232 | 67 | 71 | 87 | 7.7 | 6.0 | 7.7 |
| 16 | 13369344 | 919 | 89 | 98 | 27 | 6.2 | 24 |
| 24 | 7549747200 | - | 4367 | 4347 | 5028 | 65 | 4327 |

### jumps_loop

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 1000 | 500500 | 48 | 70 | 100 | 8.5 | 6.5 | 7.1 |
| 10000 | 50005000 | 3389 | 77 | 100 | 8.0 | 6.4 | 10 |
| 10000000 | 50000005000000 | - | 3427 | 3627 | 1567 | 6.4 | 3336 |

### refs_backtrack

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 6 | 2016 | 27 | 65 | 97 | - | - | - |
| 10 | 84480 | 192 | 75 | 108 | - | - | - |
| 18 | 67239936 | - | 1517 | 1569 | - | - | - |

### partialdiff_nth

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 4 | 240 | 178 | 72 | 199 | - | - | - |
| 6 | 10080 | 2869 | 92 | 211 | - | - | - |
| 8 | 725760 | - | 1564 | 1769 | - | - | - |
