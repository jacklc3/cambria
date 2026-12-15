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

Commit measured: compiled Cambria and the interpreter at `e90b894`, 15 December 2026, with M7
(aborting clauses and flattened arguments) in; later M7 commits emit the same Scheme. Six benchmarks
were measured again at `d2d86d2` later the same day, in another session, after the merge of `main`'s product case and the
shared `_uncons` (see "Product case and shared `_uncons`" below). Koka, Effekt
and OCaml as measured at `2bb9ffb` the same day, with M5, M3b and the `div` and `mod` primitives.
Machine: 4 vCPU Intel Xeon @ 2.10GHz, 15 GB RAM, Linux 6.18. The machine is a shared cloud VM, so
differences under about 10% are noise.

## Headline

Run-only times at the large size. Compiled is the M7 code (`e90b894`), Before the same benchmarks
at `2e8f4a6` (M3b and `mod`, before M7), both measured on 15 December 2026 in the same session. The
Koka, Effekt and OCaml columns are carried over from the measurement at `2bb9ffb`, as none of them
could be installed in the M7 session; that session's machine ran the unchanged `2e8f4a6` code 5 to
15% slower than the `2bb9ffb` session did (countdown 5379 against 4820 ms), so the ratios, compiled
Cambria's time divided by the other system's (below 1 means Cambria is faster), lean against Cambria.

| Benchmark | n | Compiled | Before (`2e8f4a6`) | Koka | Effekt | OCaml | ÷ Koka | ÷ Effekt | ÷ OCaml |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| countdown | 200000000 | 5133 | 5379 | 2078 | 6.5 | 2858 | 2.5 | 790 | 1.8 |
| fibonacci_recursive | 42 | 3414 | 2738 | 1443 | 1250 | 1472 | 2.4 | 2.7 | 2.3 |
| product_early | 100000 | 3764 | 3666 | 1509 | 304 | 170 | 2.5 | 12 | 22 |
| iterator | 40000000 | 642 | 910 | 278 | 20 | 288 | 2.3 | 32 | 2.2 |
| nqueens | 12 | 2959 | 3632 | 1966 | 359 | 861 | 1.5 | 8.2 | 3.4 |
| generator | 25 | - | - | 8907 | 829 | 1200 | - | - | - |
| tree_explore | 16 | 671 | 708 | 269 | 187 | 205 | 2.5 | 3.6 | 3.3 |
| triples | 300 | 709 | 723 | 2034 | 32 | 443 | 0.35 | 22 | 1.6 |
| parsing_dollars | 20000 | 4547 | 10460 | 3217 | 5.9 | 1984 | 1.4 | 771 | 2.3 |
| resume_nontail | 10000 | 744 | 726 | 1330 | 74 | 314 | 0.56 | 10 | 2.4 |
| handler_sieve | 60000 | 4657 | 4451 | 2027 | 407 | 3339 | 2.3 | 11 | 1.4 |
| nondet_state | 24 | 5182 | 4899 | 5028 | 65 | 4327 | 1.0 | 80 | 1.2 |
| jumps_loop | 10000000 | 4192 | 3957 | 1567 | 6.4 | 3336 | 2.7 | 655 | 1.3 |
| refs_backtrack | 18 | 1653 | 1590 | - | - | - | - | - | - |
| partialdiff_nth | 8 | 1628 | 1488 | - | - | - | - | - | - |

M7 made parsing_dollars 2.3x faster (1.4x Koka, from 2.8x), nqueens 1.2x and iterator 1.4x.
Compiled Cambria is faster than Koka on triples (0.35x) and resume_nontail (0.56x) and level on
nondet_state (1.0x); within 1.4x to 2.7x of Koka everywhere else. fibonacci_recursive's slowdown is
not M7's: its program is unchanged, and the prelude's size moves it by up to 20% (see "M7" below).

Run only against end to end: at the large sizes the two differ by little more than the noise, as
front end, code generation and Chez compilation take 10 to 20 ms for these programs.

| Benchmark | n | Compiled (run only) | End to end | Difference |
|---|---:|---:|---:|---:|
| countdown | 200000000 | 5133 | 5177 | +44 |
| fibonacci_recursive | 42 | 3414 | 3397 | -17 |
| product_early | 100000 | 3764 | 3658 | -106 |
| iterator | 40000000 | 642 | 657 | +15 |
| nqueens | 12 | 2959 | 3190 | +231 |
| tree_explore | 16 | 671 | 727 | +56 |
| triples | 300 | 709 | 757 | +48 |
| parsing_dollars | 20000 | 4547 | 4479 | -68 |
| resume_nontail | 10000 | 744 | 690 | -54 |
| handler_sieve | 60000 | 4657 | 4607 | -50 |
| nondet_state | 24 | 5182 | 5181 | -1 |
| jumps_loop | 10000000 | 4192 | 4159 | -33 |
| refs_backtrack | 18 | 1653 | 1717 | +64 |
| partialdiff_nth | 8 | 1628 | 1699 | +71 |

## Product case and shared `_uncons`

`2240924` merges `main`'s product case, `case v of { (x, y) -> c }`, into the compiler; pair
patterns desugar to it instead of calls of `fst` and `snd`, and flattening recognizes it. `d2d86d2`
then desugars a list `case` so that its arms share one call of `_uncons` on the scrutinee instead
of one per pattern. Interleaved runs of `bench/run.sh 5` in the order before, merge, after, after,
merge, before, on 15 December 2026 in one session; each cell is the mean of the two medians,
run only, ms. Koka, Effekt and OCaml are carried over from the measurement at `2bb9ffb`, as none
of them is installed in this session; the ratios are the After column divided by theirs.

| Benchmark | n | Before (`bfcccf3`) | Merge (`2240924`) | After (`d2d86d2`) | Speed-up | Koka (`2bb9ffb`) | Effekt (`2bb9ffb`) | OCaml (`2bb9ffb`) | ÷ Koka |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| product_early | 100000 | 3508 | 3498 | 2504 | 1.40x | 1509 | 304 | 170 | 1.7 |
| nqueens | 12 | 2849 | 2863 | 2599 | 1.10x | 1966 | 359 | 861 | 1.3 |
| iterator | 40000000 | 598 | 608 | 650 | 0.92x | 278 | 20 | 288 | 2.3 |
| tree_explore | 16 | 583 | 589 | 566 | 1.03x | 269 | 187 | 205 | 2.1 |
| parsing_dollars | 20000 | 4198 | 4145 | 4365 | 0.96x | 3217 | 5.9 | 1984 | 1.4 |
| countdown | 200000000 | 4827 | 5036 | 5204 | 0.93x | 2078 | 6.5 | 2858 | 2.5 |

The merge alone changes no time beyond the noise: the Scheme it emits differs from `bfcccf3`'s
only by a temporary that Chez's optimizer removes, and every function that had a worker keeps it.
Sharing `_uncons` makes product_early 1.40x faster (the hand edit described under M7 below gave
3.8 to 2.8 s), and nqueens, whose `safe` matches a list, 1.10x. iterator, parsing_dollars and
countdown have no list match: their emitted Scheme and the prelude are byte-identical at
`2240924` and `d2d86d2`, so their 4 to 8% there is the VM drifting between passes (countdown's two
`bfcccf3` runs were 4981 and 4673 ms).

## M7: aborting clauses and flattened arguments

Two optimizations, each against the commit before it. Interleaved runs of `bench/run.sh 5` on the
affected benchmarks, in the order before, aborting, flattened, flattened, aborting, before, so that
drift over the hour cancels; each cell is the mean of the two medians, run only, ms.

| Benchmark | n | Before (`2e8f4a6`) | Aborting clauses (`aa52cf6`) | Flattened arguments (`e90b894`) | Aborting speed-up | Flattening speed-up |
|---|---:|---:|---:|---:|---:|---:|
| fibonacci_recursive | 42 | 2817 | 3396 | 3401 | 0.83x | 1.00x |
| product_early | 100000 | 3736 | 3866 | 3750 | 0.97x | 1.03x |
| iterator | 40000000 | 898 | 893 | 612 | 1.01x | 1.46x |
| nqueens | 12 | 3718 | 3764 | 2972 | 0.99x | 1.27x |
| tree_explore | 16 | 754 | 773 | 642 | 0.98x | 1.20x |
| triples | 300 | 761 | 702 | 656 | 1.08x | 1.07x |
| parsing_dollars | 20000 | 10400 | 4384 | 4364 | 2.37x | 1.00x |
| resume_nontail | 10000 | 730 | 768 | 678 | 0.95x | 1.13x |
| handler_sieve | 60000 | 4541 | 4546 | 4497 | 1.00x | 1.01x |
| refs_backtrack | 18 | 1656 | 1673 | 1666 | 0.99x | 1.00x |
| partialdiff_nth | 8 | 1591 | 1663 | 1558 | 0.96x | 1.07x |

**Aborting clauses.** A clause whose tail context decides by direct computations between tail calls
of its continuation and leaves where the continuation does not occur (`fail _ _ -> return 0`, or
parsing_dollars' getc, which resumes with a new state or performs `!stop`) runs at the operation with
no capture: a tail call continues the operation's continuation, and any other leaf first walks the
continuation to the handler's frame, dropping what is in between, and runs outside it. parsing_dollars
is 2.4x faster, as its getc no longer captures per character; triples gains a little from `fail`.
product_early does not move: it aborts once per 1000 list elements, and most of its time goes to
the list match, whose desugaring calls `_uncons` once per pattern (removing the second call from the
emitted Scheme by hand takes it from 3.8 s to 2.8 s). A loop of n handles that each abort at once
(`with h handle !done i`, n = 10^7) went from 933 to 819 ms; installing the handler is most of it.

**Flattened arguments.** A function whose parameter the body uses only through projections (a tuple
pattern, nested or not, or `fst` and `snd`) gets a worker taking the components; calls with an
explicit tuple, or a variable, call the worker, and the function itself remains for every other
use. nqueens (1.27x), iterator (1.46x), tree_explore (1.20x) and resume_nontail (1.13x) allocated a
pair or two per call. fibonacci_recursive's `fib` takes one integer and allocates no pair, so this
cannot help it; mutually recursive `let rec` functions are not split, as the front end encodes them
as a tuple of functions fetched on each call.

**fibonacci_recursive and code layout.** fibonacci_recursive is 17% slower from `aa52cf6` on, though
its emitted program is the same at all three commits; only the prelude grew (by `cb-escape` and one
entry kind), which fib never calls. Adding unused procedures to the `2e8f4a6` prelude moves fib at
n = 40 between 1.10 and 1.42 s by their number (median of 5: none 1124, one 1332, two 1098, three
1300, five 1423, eight 1155 ms), so this is where Chez places the code, not the work done. The
same effect is probably behind the few-percent changes in benchmarks whose programs are unchanged
(nondet_state, countdown).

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
  about 3x faster than Koka, and nondet_state (every resumption sees its own captured state) is level
  with Koka and close to OCaml. CPS continuations are ordinary closures, so resuming twice copies
  nothing, while Koka and OCaml copy their continuation per resumption.
- **Resuming in non-tail position** (resume_nontail) is about 2x faster than Koka, though 2x
  behind OCaml, whose resumption of a one-shot continuation is a stack switch.
- **Handler-threaded state was the main cost, and M3b removed most of it.** countdown, iterator,
  tree_explore and parsing_dollars use mutable variables with tail-resumptive clauses in Koka and
  OCaml. At `9955645` Cambria's function-carrier state handlers captured the continuation on every
  `get` and `set` (countdown 7.7x Koka, about 80 ns a step against 10 ns). With native stateful
  handlers countdown is 2.3x Koka (24 ns a step). parsing_dollars (2.8x) did not improve, as its
  state handler's clause performs `!stop` on one branch, so it still captured on every character;
  since M7 such a clause runs at the operation (1.4x Koka).
- **Pure code.** fibonacci is 1.7x to 2.4x Koka, depending on where Chez places its code (see M7):
  CPS on Chez costs about 2x direct style even where M4 keeps pure code direct, and Cambria's integers
  use Chez's generic arithmetic.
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

Compiled Cambria at the large size at six commits, same machine and method except that the first
two columns are end to end (which at these sizes is within noise of run only), and the M7 and
`d2d86d2` columns were measured in other sessions, the M7 one on a machine that ran unchanged code
5 to 15% slower. The `d2d86d2` column has only the six benchmarks measured after the product case
merge. The `2bb9ffb` column also has the `mod` primitive, which accounts for most of the change in
resume_nontail, tree_explore and handler_sieve.

| Benchmark | n | `9955645` (M5 complete) | `635a489` | `228dbc7` | `2bb9ffb` (M3b complete, `mod`) | `e90b894` (M7) | `d2d86d2` (shared `_uncons`) | Koka |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| countdown | 200000000 | 16140 | 5028 | 4781 | 4820 | 5133 | 5204 | 2078 |
| fibonacci_recursive | 42 | 2598 | 2499 | 2559 | 2504 | 3414 | - | 1443 |
| product_early | 100000 | 3428 | 3289 | 3283 | 3249 | 3764 | 2504 | 1509 |
| iterator | 40000000 | 1917 | 867 | 860 | 763 | 642 | 650 | 278 |
| nqueens | 12 | 3278 | 3278 | 3381 | 3207 | 2959 | 2599 | 1966 |
| tree_explore | 16 | 1937 | 1748 | 1808 | 675 | 671 | 566 | 269 |
| triples | 300 | 608 | 668 | 642 | 619 | 709 | - | 2034 |
| parsing_dollars | 20000 | 9158 | 14231 | 8722 | 9011 | 4547 | 4365 | 3217 |
| resume_nontail | 10000 | 1829 | 1807 | 1762 | 584 | 744 | - | 1330 |
| handler_sieve | 60000 | 7718 | 9307 | 8909 | 3611 | 4657 | - | 2027 |
| nondet_state | 24 | 5198 | 5999 | 5835 | 4367 | 5182 | - | 5028 |
| jumps_loop | 10000000 | 4970 | 3627 | 3594 | 3427 | 4192 | - | 1567 |
| refs_backtrack | 18 | 1538 | 1648 | 1726 | 1517 | 1653 | - | - |
| partialdiff_nth | 8 | 1693 | 1629 | 1581 | 1564 | 1628 | - | - |


## Results per benchmark

Result, Interpreter, Compiled and End to end at `e90b894`; Koka, Effekt and OCaml carried over from
`2bb9ffb`. A `-` means the system was not run at that size (the interpreter at the large size) or has no
program for the benchmark (Cambria for generator, the others for the Cambria-only workloads).

Start-up (empty program, test/cases/core/function-app.cba): interpreter 16 ms, compiled 75 ms, end to end 77 ms; Chez running a one-line script 64 ms.

### countdown

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 1000 | 0 | 108 | 71 | 96 | 6.7 | 6.7 | 6.6 |
| 3000 | 0 | 762 | 79 | 87 | 7.0 | 6.3 | 7.0 |
| 200000000 | 0 | - | 5133 | 5177 | 2078 | 6.5 | 2858 |

### fibonacci_recursive

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 20 | 6765 | 66 | 62 | 77 | 6.5 | 5.9 | 6.4 |
| 25 | 75025 | 577 | 65 | 87 | 7.0 | 6.5 | 6.5 |
| 42 | 267914296 | - | 3414 | 3397 | 1443 | 1250 | 1472 |

### product_early

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 10 | 0 | 87 | 67 | 87 | 8.9 | 6.9 | 6.3 |
| 100 | 0 | 567 | 76 | 97 | 8.2 | 6.6 | 6.2 |
| 100000 | 0 | - | 3764 | 3658 | 1509 | 304 | 170 |

### iterator

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 1000 | 500500 | 27 | 74 | 87 | 6.5 | 6.9 | 6.3 |
| 10000 | 50005000 | 938 | 64 | 87 | 6.7 | 6.6 | 6.7 |
| 40000000 | 800000020000000 | - | 642 | 657 | 278 | 20 | 288 |

### nqueens

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 6 | 4 | 37 | 63 | 97 | 6.7 | 6.2 | 6.3 |
| 8 | 92 | 407 | 72 | 107 | 9.3 | 6.6 | 7.2 |
| 12 | 14200 | - | 2959 | 3190 | 1966 | 359 | 861 |

### generator

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 10 | 2036 | - | - | - | 9.3 | 6.5 | 6.3 |
| 15 | 65519 | - | - | - | 16 | 7.5 | 8.3 |
| 25 | 67108837 | - | - | - | 8907 | 829 | 1200 |

### tree_explore

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 6 | 1001 | 77 | 67 | 107 | 6.8 | 7.0 | 7.5 |
| 8 | 1006 | 279 | 80 | 120 | 7.2 | 6.3 | 6.8 |
| 16 | 1005 | - | 671 | 727 | 269 | 187 | 205 |

### triples

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 40 | 81921252 | 97 | 74 | 118 | 12 | 6.4 | 7.5 |
| 80 | 698125116 | 797 | 88 | 117 | 44 | 6.6 | 16 |
| 300 | 460212934 | - | 709 | 757 | 2034 | 32 | 443 |

### parsing_dollars

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 50 | 1275 | 38 | 70 | 107 | 7.2 | 6.5 | 6.2 |
| 100 | 5050 | 259 | 75 | 107 | 6.9 | 6.1 | 6.2 |
| 20000 | 200010000 | - | 4547 | 4479 | 3217 | 5.9 | 1984 |

### resume_nontail

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 20 | 704 | 137 | 71 | 96 | 8.7 | 6.1 | 7.1 |
| 100 | 518 | 648 | 96 | 97 | 18 | 7.0 | 9.7 |
| 10000 | 860 | - | 744 | 690 | 1330 | 74 | 314 |

### handler_sieve

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 200 | 4227 | 27 | 73 | 107 | 6.2 | 6.0 | 5.9 |
| 1000 | 76127 | 157 | 90 | 99 | 7.3 | 6.1 | 7.9 |
| 60000 | 171848738 | - | 4657 | 4607 | 2027 | 407 | 3339 |

### nondet_state

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 12 | 479232 | 77 | 67 | 106 | 7.7 | 6.0 | 7.7 |
| 16 | 13369344 | 1059 | 89 | 116 | 27 | 6.2 | 24 |
| 24 | 7549747200 | - | 5182 | 5181 | 5028 | 65 | 4327 |

### jumps_loop

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 1000 | 500500 | 51 | 68 | 97 | 8.5 | 6.5 | 7.1 |
| 10000 | 50005000 | 3338 | 80 | 97 | 8.0 | 6.4 | 10 |
| 10000000 | 50000005000000 | - | 4192 | 4159 | 1567 | 6.4 | 3336 |

### refs_backtrack

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 6 | 2016 | 29 | 70 | 98 | - | - | - |
| 10 | 84480 | 227 | 87 | 108 | - | - | - |
| 18 | 67239936 | - | 1653 | 1717 | - | - | - |

### partialdiff_nth

| n | Result | Interpreter | Compiled | End to end | Koka | Effekt | OCaml |
|---:|---:|---:|---:|---:|---:|---:|---:|
| 4 | 240 | 188 | 77 | 238 | - | - | - |
| 6 | 10080 | 3080 | 90 | 221 | - | - | - |
| 8 | 725760 | - | 1628 | 1699 | - | - | - |
