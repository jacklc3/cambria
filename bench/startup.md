# Start-up benchmark

`bench/startup.sh 15`: wall-clock time of `cambria-chez --random-tape test/random-tape.txt <example>`,
front end, code generation and Chez together, minimum of 15 runs. Before is `4309693`, which prepends
the prelude's source to every program, so Chez compiles it on every run. After loads the prelude
compiled once into the cache (`$XDG_CACHE_HOME/cambria`, keyed by the prelude's text and the Chez
binary). Chez's own boot is about 52 ms of what remains.

`natural_deduction` and `partialdiff` are dominated by the front end (about 260 ms and 160 ms of
elaboration for `natural_deduction`), which the change does not touch, and vary by tens of ms between runs.

Machine: 4 vCPU Intel Xeon @ 2.10GHz, Chez Scheme 9.5.8, GHC 9.4.7. 15 December 2026.

| Example | Before ms | After ms |
|---|---:|---:|
| (empty: test/cases/core/function-app.cba) | 94.3 | 64.4 |
| autodiff_forward | 114.8 | 84.7 |
| autodiff_reverse | 155.4 | 135.5 |
| collect | 94.5 | 64.5 |
| jumps_callback | 104.5 | 64.5 |
| jumps_sum | 94.5 | 64.4 |
| local_state_fun | 104.5 | 64.9 |
| natural_deduction | 509.5 | 583.1 |
| partialdiff | 327.1 | 286.9 |
| pattern_matching | 94.5 | 64.4 |
| pick_max | 94.4 | 64.7 |
| poly_map | 126.5 | 95.5 |
| poly_pair | 135.4 | 85.4 |
| prob_graph_bias | 125.5 | 95.6 |
| prob_graph_cluster | 115.7 | 75.2 |
| prob_graph_erdos_renyi | 125.4 | 85.6 |
| prob_polya_bias | 115.5 | 75.2 |
| prob_polya_state | 125.8 | 75.4 |
| threads_child | 107.9 | 75.1 |
| threads_dag | 125.4 | 84.9 |
| threads_parent | 114.8 | 84.9 |
