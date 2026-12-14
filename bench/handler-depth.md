# Handler-depth benchmark

`bench/handler-depth.sh 5`. In `bench/handler-depth/reader.cba` the outermost handler answers `!ask`
with the tail-resumptive clause `ask _ k -> k 1`; in `bench/handler-depth/state.cba` it handles
`!get`/`!put` in the function-carrier form, whose clauses capture the continuation. Either way the
operations are performed under `depth` handlers for another operation. An operation's cost is the
time with the operations less the time without them, divided by their number (2000000 for M4,
100000 for M2), so installing the handlers and start-up cancel out. Each time is the minimum of 5
runs.

Before is the compiler of `7fb88bf` (M2), which searches the handler frames for each operation.
After is evidence passing: `!ask` is a vector lookup and runs its clause in place, and `!get`
captures the intervening handlers once as a slice, which later captures step over whole. What
growth remains at depth 1000 does not come from the operation, which does no work proportional to
depth; it is most likely the collector tracing the longer live continuation.

Machine: 4 vCPU Intel Xeon @ 2.10GHz, Chez Scheme 9.5.8, GHC 9.4.7. 14 December 2026.

| Workload | Depth | Before (M2) ns/op | After (M4) ns/op |
|---|---:|---:|---:|
| reader | 0 | 140 | 124 |
| reader | 1 | 356 | 113 |
| reader | 10 | 284 | 124 |
| reader | 100 | 1653 | 131 |
| reader | 1000 | 13487 | 171 |
| state | 0 | 313 | 265 |
| state | 1 | 347 | 249 |
| state | 10 | 339 | 274 |
| state | 100 | 2936 | 269 |
| state | 1000 | 24370 | 311 |
