# Native stateful handlers

A handler written with the function carrier (clauses returning `fun s -> ...`, or the stateful
sugar) is compiled with its state in a slot of its frame when `Compiler.State` recognizes it, and
with the carrier otherwise. Before is `9955645` (M5 complete, every such handler on the carrier);
after is the M3b completion commit. Machine: 4 vCPU Intel Xeon @ 2.30GHz, Chez Scheme 9.5.8,
GHC 9.4.7. 15 December 2026.

## State-heavy programs

`BASE=9955645 bench/optimizer.sh 5 bench/state/*.cba`: the time at the size less the time at size
0, minimum of 5 runs of the emitted Scheme, in ms.

| Program | What it exercises |
|---|---|
| counter | `!get`/`!put` in a loop on a stateful handler (sugar, `from 0`) |
| countdown | The same written by hand with the function carrier and `finally f -> f size` |
| counter-deep | counter with the stateful handler outside 20 others |
| store | A map-backed store of references, names from the allocator outside it |
| nondet | All 2^size paths of binary choices, the state handler inside the choice handler |
| nondet-work | nondet with 20 reads and writes of the state between choices |

| Program | Size | Before (9955645) ms | After ms |
|---|---:|---:|---:|
| countdown | 3000000 | 221.0 | 55.1 |
| counter-deep | 3000000 | 260.5 | 73.0 |
| counter | 3000000 | 198.2 | 56.1 |
| nondet-work | 14 | 53.8 | 20.1 |
| nondet | 16 | 17.2 | 14.4 |
| store | 1000000 | 455.5 | 367.7 |

## Suite programs

The large inputs of `bench/run.sh` (smaller for countdown), emitted Scheme run by
`scheme --script`, minimum of 5 runs in ms, start-up included. Results agree.

| Program | Size | Before (9955645) ms | After ms |
|---|---:|---:|---:|
| parsing_dollars | 20000 | 7844 | 8038 |
| handler_sieve | 60000 | 6702 | 6458 |
| nondet_state | 24 | 4332 | 3867 |
| countdown | 200000000 | 13389 | 4140 |
| iterator | 40000000 | 1602 | 725 |
| tree_explore | 16 | 1609 | 1548 |
| refs_backtrack | 18 | 1224 | 1285 |
| jumps_loop | 10000000 | 4387 | 3251 |

parsing_dollars and refs_backtrack remain 2 to 5% slower. Their native clauses capture on every
call (getc has a branch that does not resume, so it cannot run in place), and a resumption of a
native frame checks whether it may take the captured frame over and sets its state, where a
carrier frame is reinstated as it is.
