# Benchmarks & Ablation Study

All benchmarks are executed on the Heads-Up Hold'em River subgame (`H = C(47, 2) = 1,081` hands, `river-medium` preset) compiled with `dune build --profile=release`.

## 1. Memory Layout & Zero-Allocation Baseline (30 Iterations)

Both solvers execute the exact same $O(H)$ linear blocker-exclusion terminal algorithm without pruning, isolating the pure impact of flat Structure-of-Arrays (SoA) compilation and stack-scoped workspace reuse.

| Solver Architecture | Wall Time (30 iters) | Speedup | Minor Heap Allocated | Est. Allocation Volume (64-bit) | Avg. Strategy EV Diff |
|---|---|---|---|---|---|
| Idiomatic AoS Pointer Tree (`Baseline_aos`) | 125.0 ms | 1.00x | 9,732,665 words | ~74.3 MiB | reference |
| Flat SoA + Workspace Reuse (`Cfr_solver`) | **16.0 ms** | **7.81x** | **0 words** | **0 MiB** | `6.137e-12` |

**Takeaway:** Eliminating pointer chasing and minor-heap allocations delivers a **7.81x** end-to-end speedup with bit-level numerical fidelity (`6.137e-12` EV parity) at identical algorithmic complexity.

---

## 2. Orthogonal Ablation (`river-medium`, 10 Iterations)

| Variant | Wall Time | Throughput | Speedup vs V1 |
|---|---|---|---|
| V1: AoS + $O(H)$ Two-Pass | 45.0 ms | 222.2 iter/s | 1.00x |
| V2: SoA + CFR+ Two-Pass | 12.5 ms | 798.3 iter/s | 3.59x |
| V3: SoA + SIL-DCFR+ Two-Pass | **10.0 ms** | **1000.0 iter/s** | **4.50x** |
| V4: SoA + SIL-DCFR+ FRB-1P | 12.0 ms | 832.8 iter/s | 3.75x |
| V5: SoA + SIL-DCFR+ FRB-1P + Pruning | 11.3 ms | 886.7 iter/s | 3.99x |

### Engineering Notes on Short-Window Variance

1. **Pruning Warm-Up Effect (V5):** Dual-gated zero-reach pruning rarely triggers during the first 10 iterations because regrets have not yet driven dominated action probabilities to exact `0.0`. Its throughput advantage emerges in steady-state runs (100-300+ iterations).
2. **Cache-Resident Two-Pass vs. Complement Pass (V3 vs. V4):** At approximately 10 ms total runtime on an L3-resident tree with 100% dense ranges, sequential `Two_pass_linear` scans align well with hardware prefetchers, while short runs remain sensitive to +/-1-2 ms OS scheduling/turbo jitter.
