# Interpreter baseline timings

Measured at commit `b7e6cc3` (interpreter sources unchanged from `f0a9a08`) with
`bench/interpreter-baseline.sh 15`: 15 runs of
`cambria +RTS -M8g -RTS --random-tape test/random-tape.txt <example>` each.
Wall-clock milliseconds for the whole process. The empty row is start-up alone.

Machine: 4 vCPU Intel Xeon @ 2.10GHz, 15 GB RAM, GHC 9.4.7, cabal-install
3.8.1, `-O1`, random 1.3.1. 14 December 2026.

| Example | min ms | median ms | max ms |
|---|---:|---:|---:|
| (empty: test/cases/core/function-app.cba) | 13.1 | 14.1 | 16.9 |
| autodiff_forward | 23.9 | 26.4 | 39.8 |
| autodiff_reverse | 44.7 | 55.0 | 65.4 |
| collect | 13.7 | 14.8 | 19.4 |
| jumps_callback | 13.6 | 14.2 | 18.8 |
| jumps_sum | 13.7 | 14.0 | 15.9 |
| local_state_fun | 13.6 | 14.4 | 17.1 |
| local_state_gc | 45.1 | 55.6 | 84.8 |
| natural_deduction | 288.9 | 367.3 | 420.5 |
| partialdiff | 257.4 | 307.4 | 348.2 |
| pattern_matching | 13.0 | 13.8 | 20.7 |
| pick_max | 13.6 | 14.1 | 24.8 |
| poly_map | 13.7 | 14.2 | 23.8 |
| poly_pair | 13.3 | 14.3 | 24.1 |
| prob_graph_bias | 13.4 | 14.3 | 24.1 |
| prob_graph_cluster | 13.7 | 14.2 | 21.3 |
| prob_graph_erdos_renyi | 13.2 | 14.3 | 24.5 |
| prob_polya_bias | 13.5 | 14.1 | 15.1 |
| prob_polya_state | 13.4 | 14.3 | 27.3 |
| threads_child | 13.6 | 14.1 | 15.5 |
| threads_dag | 14.3 | 24.4 | 27.7 |
| threads_parent | 13.3 | 14.6 | 24.2 |
