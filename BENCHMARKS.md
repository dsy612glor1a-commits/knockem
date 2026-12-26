# Benchmarks & Ablation Study

Measurements below were collected locally on Windows with OCaml 5.4.1 and Dune's `release` profile. Each result is the median of five independent trials; ranges show the observed min/max. The benchmark binary is built with `dune build --profile=release bin/main.exe`. No Linux PMU counters are reported because `perf stat` is not available on this host.

## 1. AoS vs. SoA Steady-State Baseline

Both variants use CFR+ without pruning and the same linear `Two_pass_linear` terminal kernel. Each measured run includes 1,000 iterations after a 20-iteration warm-up. The solver loop is measured without Best Response.

| Solver | Median wall time [min, max] | Throughput | Minor words / iteration | GC (minor / major) |
|---|---:|---:|---:|---:|
| AoS pointer tree (`aos_linear`) | 3,460.9 ms [2,679.2, 4,312.5] | 288.95 iter/s | 324,422.0 | 33,451 / 1,451 |
| Flat SoA (`soa_cfr`) | 854.7 ms [716.4, 1,180.6] | 1,169.93 iter/s | 0.0 | 0 / 0 |

The median end-to-end speedup is **4.05x** at equal iteration counts. The release test suite independently verifies strategy EV parity to `6.137e-12` on this 1,081-hand River game. The allocation measurement is reported as words per iteration; on a 64-bit runtime, the AoS rate is approximately 2.48 MiB per iteration.

## 2. Dense-Range Orthogonal Ablation

All rows use the default fully active ranges (`1,081/1,081` hands). `V1` through `V5` share the same `river-medium` or `river-deep` tree within each table.

### River-medium — 300 iterations, 20 warm-up, 5 trials

| Variant | Median ms [min, max] | Iters/s | Speedup vs V1 | Minor words / iteration | Exploitability (mbb/hand) |
|---|---:|---:|---:|---:|---:|
| V1: AoS + O(H) two-pass | 1,380.3 [1,151.7, 2,183.5] | 217.3 | 1.00x | 324,422.1 | — |
| V2: SoA + CFR+ two-pass | 299.6 [246.6, 444.4] | 1,001.4 | 4.61x | 0.1 | 10.51 |
| V3: SoA + SIL two-pass | 294.1 [240.7, 318.9] | 1,019.9 | 4.69x | 0.1 | 4.60 |
| V4: SoA + SIL FRB-1P | 309.1 [278.9, 317.6] | 970.4 | 4.46x | 0.1 | 4.60 |
| V5: SoA + SIL FRB-1P + pruning | 307.8 [245.1, 347.5] | 974.7 | 4.48x | 0.1 | 4.60 |

*Allocation note:* the small positive SoA values are short-window measurement
residuals: each is the median GC minor-word delta divided by the measured
iteration count, corresponding to roughly 25–30 words across the whole window
rather than one solver iteration. This distinction is confirmed by the
1,000-iteration isolated Section 1 SoA differential, which reports exactly
`0.0` words/iteration, and by the zero-allocation release tests.

### River-deep — 50 iterations, 10 warm-up, 5 trials

| Variant | Median ms [min, max] | Iters/s | Speedup vs V1 | Minor words / iteration | Exploitability (mbb/hand) |
|---|---:|---:|---:|---:|---:|
| V1: AoS + O(H) two-pass | 4,566.3 [4,384.9, 5,102.4] | 10.9 | 1.00x | 6,769,784.6 | — |
| V2: SoA + CFR+ two-pass | 1,053.0 [822.0, 1,092.1] | 47.5 | 4.34x | 0.5 | 576.59 |
| V3: SoA + SIL two-pass | 1,072.3 [827.8, 1,574.6] | 46.6 | 4.26x | 0.5 | 370.89 |
| V4: SoA + SIL FRB-1P | 1,066.5 [938.1, 2,598.0] | 46.9 | 4.28x | 0.5 | 390.88 |
| V5: SoA + SIL FRB-1P + pruning | 927.2 [843.9, 1,061.4] | 53.9 | 4.92x | 0.5 | 390.88 |

*Allocation note:* for the 50-iteration deep run, `0.5` words/iteration
corresponds to a median window residual of roughly 25 minor words. It is not
a per-iteration SoA solver allocation. The same differential method is used in
Section 1 and the test suite.

## 3. Polarized-Range Pruning Check

The `river-polarized` preset uses the deep-stack tree and parser-defined ranges with `227/1,081` OOP hands and `198/1,081` IP hands active. Measurements use 300 iterations, 20 warm-up iterations, and five trials.

| Variant | Median ms [min, max] | Iters/s | Speedup vs V1 | Minor words / iteration | Exploitability (mbb/hand) |
|---|---:|---:|---:|---:|---:|
| V1: AoS + O(H) two-pass | 25,356.6 [24,371.1, 28,595.5] | 11.8 | 1.00x | 6,769,784.1 | — |
| V2: SoA + CFR+ two-pass | 4,386.0 [3,477.0, 5,363.1] | 68.4 | 5.78x | 0.1 | 78.46 |
| V3: SoA + SIL two-pass | 4,389.0 [4,321.5, 4,685.1] | 68.4 | 5.78x | 0.1 | 24.82 |
| V4: SoA + SIL FRB-1P | 4,368.7 [4,266.2, 5,655.3] | 68.7 | 5.80x | 0.1 | 24.81 |
| V5: SoA + SIL FRB-1P + pruning | 5,172.2 [4,351.2, 5,557.5] | 58.0 | 4.90x | 0.1 | 24.81 |

*Allocation note:* `0.1` words/iteration for these 300-iteration runs likewise
corresponds to roughly 30 minor words across the measurement window, not 30
words per solver iteration. The 1,000-iteration differential and release tests
remain the authoritative zero-allocation checks.

## 4. Interpretation and Reproduction

- On the medium dense-range tree, V3's median is about 5% lower than V4's, but the trial ranges overlap; this does not establish a statistically reliable winner.
- On the deep dense-range tree, V5 has the best observed median. The sample ranges still overlap, so this is evidence to reproduce, not proof of a universal pruning win.
- On the tested polarized ranges, V3 and V4 are effectively tied by median, while V5 is about 18% slower than V3. The current measurements therefore do **not** show a sparse-range pruning crossover.
- Source and Cmm inspection found `unsafe_get`/`unsafe_set` in the hot loops and no OCaml heap-allocation expressions in `Cfr_solver.traverse`, the linear showdown kernels, or `Terminal.preaggregate_blockers`. FRB preaggregation clears 52 blocker slots and scans the opponent reach for each reached opponent-action child (and each chance branch); this is a plausible source of work, but the measurements alone do not isolate its exact CPU cost.
- Flambda is disabled in the installed compiler (`flambda: false`), so no `-O3` comparison was attempted.

Reproduce the checked-in trial counts with:

```sh
dune build --profile=release bin/main.exe
_build/default/bin/main.exe --mode ablation --preset river-medium --iters 300 --warmup 20 --trials 5
_build/default/bin/main.exe --mode ablation --preset river-deep --iters 50 --warmup 10 --trials 5
_build/default/bin/main.exe --mode ablation --preset river-polarized --iters 300 --warmup 20 --trials 5
_build/default/bin/main.exe --mode perf-target --preset river-medium --variant aos_linear --iters 1000 --warmup 20 --trials 5 --no-br
_build/default/bin/main.exe --mode perf-target --preset river-medium --variant soa_cfr --iters 1000 --warmup 20 --trials 5 --no-br
```

For LLC, L1, IPC, and branch counters, run [`scripts/bench_perf.sh`](scripts/bench_perf.sh) on Linux with `perf` permissions enabled. No counter values are inferred from wall-clock measurements.
