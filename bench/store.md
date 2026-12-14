# Store benchmark

`bench/store.sh 5`, measured with the prelude of `254303a`. `bench/store/map.cba` builds a `Map Int Int`
of the given size with `insert`, then runs lookup-and-update steps cycling through its keys.
`bench/store/weak.cba` allocates that many cells in a local-state handler over a weak map, then
runs `!get`/`!set` steps cycling through them. A step's cost is the time with the steps less the
time without them, divided by the number of steps (200000 for M2, 20000 for M1, 2000 for the
interpreter), so building the store and start-up cancel out. Each time is the minimum of 5 runs.

M1 is the association-list prelude of `cbbf51d`; M2 is the hash trie. The growth that remains in
M2 is the trie's depth, one level per factor of 32, and cache misses on a larger heap.

Machine: 4 vCPU Intel Xeon @ 2.10GHz, Chez Scheme 9.5.8, GHC 9.4.7. 14 December 2026.

| Workload | Store size | M1 compiled µs/step | M2 compiled µs/step | Interpreter µs/step |
|---|---:|---:|---:|---:|
| map | 10 | 0.44 | 0.35 | 10.93 |
| map | 100 | 1.41 | 0.39 | 20.69 |
| map | 1000 | 18.30 | 0.48 | 111.42 |
| map | 10000 | 156.59 | 0.56 | - |
| map | 100000 | - | 0.91 | - |
| weak | 10 | 0.36 | 0.55 | 60.35 |
| weak | 100 | 2.49 | 0.55 | 127.37 |
| weak | 1000 | 18.59 | 0.68 | 172.29 |
| weak | 10000 | 182.62 | 0.84 | - |
| weak | 100000 | - | 1.23 | - |
