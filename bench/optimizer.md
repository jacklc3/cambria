# Optimizer benchmark

`BASE=<commit> bench/optimizer.sh 5`: run time of each `bench/optimizer/*.cba` program compiled at
`BASE` and at the commit named, as the time at its size less the time at size 0 (so start-up and
compiling the program cancel out), minimum of 5 runs of the emitted Scheme, in ms.

| Program | What it exercises |
|---|---|
| fib | Pure recursion whose cost is primitive calls |
| tuple-loop | A pure loop taking and building a pair each step |
| countdown | A function-carrier state handler, whose clauses capture `k` |
| queens | A multi-shot `pick` handler resuming many times |
| reader | `!ask` in a loop under a tail-resumptive reader |
| reader-deep | The same with the reader 100 handlers out |
| layered | A `!tick` clause that asks a reader outside its handler |

All optimizations together, from `3a03ae0` (before any of them) to `88ba488`:

| Program | Size | Before (3a03ae0) ms | After ms |
|---|---:|---:|---:|
| countdown | 3000000 | 482.4 | 200.5 |
| fib | 32 | 152.0 | 10.2 |
| layered | 3000000 | 376.8 | 13.2 |
| queens | 11 | 892.2 | 448.5 |
| reader-deep | 3000000 | 370.6 | 15.1 |
| reader | 3000000 | 370.7 | 25.5 |
| tuple-loop | 10000000 | 598.6 | 220.8 |

Each optimization against the commit before it (from its commit message; `reader-deep` was added
with the last):

| Optimization | Commit | Program | Before ms | After ms |
|---|---|---|---:|---:|
| Primitive calls | `da95693` | fib | 153.2 | 15.6 |
| | | tuple-loop | 557.0 | 255.8 |
| | | reader | 310.0 | 171.6 |
| | | layered | 348.4 | 227.6 |
| Simplifier | `b79d651` | countdown | 404.0 | 200.9 |
| | | reader | 209.8 | 38.1 |
| | | layered | 234.9 | 79.4 |
| | | tuple-loop | 255.7 | 228.1 |
| Known handlers' clauses | `2614833` | layered | 76.2 | 31.0 |
| Specialization | `88ba488` | reader | 41.0 | 15.8 |
| | | reader-deep | 44.8 | 15.2 |
| | | layered | 37.5 | 16.9 |

Precompiling the prelude is measured separately, in `bench/startup.md`.

Programs below about 20 ms (fib after `da95693`) vary by several ms between runs.

Machine: 4 vCPU Intel Xeon @ 2.10GHz, Chez Scheme 9.5.8, GHC 9.4.7. 15 December 2026.
