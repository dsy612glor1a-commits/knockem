# knockem (`holdem_cfr`)

[![CI](https://github.com/dsy612glor1a-commits/knockem/actions/workflows/ci.yml/badge.svg)](https://github.com/dsy612glor1a-commits/knockem/actions/workflows/ci.yml)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)

Zero-allocation, cache-friendly Texas Hold'em CFR+/DCFR+ subgame solver in pure OCaml (`Stdlib` + `Unix` only).

## Verified Highlights

| Metric | Verified Result | Scope |
|---|---|---|
| **Steady-State Speedup (`river-medium`)** | **4.05×** (`3,460.9 ms → 854.7 ms`) | 5-trial median, 1,000 iters, identical $O(H)$ kernel |
| **Deep-Stack Polarized Speedup** | **5.78×–5.80×** (`25,356.6 ms → 4,368.7 ms`) | 5-trial median, 300 iters (`6.77M words/iter` eliminated) |
| **Hot-Loop Allocations** | **0.0 words/iter** (`0 / 0` minor/major GCs) | Verified via `Gc.minor_words`, `Gc.quick_stat`, and Cmm audit |
| **AoS vs. SoA EV Parity** | **`6.137e-12`** | Exact average-strategy EV comparison |
| **63-Bit 7-Card Evaluator** | **2,598,960 / 2,598,960** exact | All $\binom{52}{5}$ hands (`7,462` classes) + 20k $\binom{7}{5}$ oracle |
| **Terminal Numerical Error** | Strictly within Higham bound | Verified by pure-`Stdlib` exact dyadic BigInt oracle |

The implementation compiles a public-state game DSL into a flat
Structure-of-Arrays (SoA) arena, reuses stack-scoped workspace buffers, and
uses linear blocker-exclusion terminal kernels. It uses OCaml `Stdlib` and
`Unix`; no third-party runtime dependencies are required.

These numbers describe the checked-in Windows/OCaml 5.4.1 five-trial run.
They are not Linux PMU measurements. See [BENCHMARKS.md](BENCHMARKS.md) for
trial ranges, dense/polarized ablations, and reproduction commands. See
[JOURNAL.md](JOURNAL.md) for design decisions and measured caveats.

---

## Architecture

```text
Game_spec
  Functional public-state game DSL
  E01-E04 compile-time validation
          |
          v
      Arena.compile
          |
          v
Flat SoA arena
  Contiguous primitive arrays
  Unboxed Float.Array storage
          |
          +--> Stack-scoped workspace
          |      Reach, blocker, CFV, and scalar buffers
          |
          +--> CFR / DCFR / SIL-DCFR traversal
          |      CFR+, lazy discounting, dual-gated pruning
          |
          +--> O(H) terminal kernels
                 Two-pass or FRB-1P blocker exclusion
```

`River_subgame` builds 1,081-hand River games.
`Turn_subgame` builds 1,128-hand Turn+River games with 48 physical
River-card Chance branches. Both use the private shared betting-tree
builder in `lib/betting_tree.ml`.

---

## Core Engineering Highlights

### Flat SoA Layout and Reusable Workspace

- Replaces recursive pointer-tree traversal with contiguous primitive arrays
  and unboxed `Float.Array.t` storage.
- Preallocates workspace buffers once per solver and partitions scratch
  offsets by tree depth.
- Keeps the measured River hot loop at 0.0 minor-heap words per iteration.

### CFR+, DCFR+, and Dual-Gated Pruning

- Implements CFR+, standard DCFR+, and scale-invariant lazy DCFR+.
- Uses a bounded global stake scale for lazy discounting.
- Separates opponent CFV reach from opponent behavioral reach before pruning,
  preserving average-strategy correctness.

### Linear Terminal Kernels

- Supports an idiomatic $O(H^2)$ naive kernel for differential testing.
- Provides ascending/descending two-pass and one-pass FRB blocker-exclusion
  kernels for linear-time terminal evaluation.
- Includes exact dyadic BigInt differential checks and AoS vs. SoA EV parity
  tests.

### Card Engine and Multi-Street Builders

- Encodes 52-card subsets in native 63-bit OCaml integers.
- Evaluates 5-, 6-, and 7-card hands through the unboxed 13-rank card engine.
- Parses PioSOLVER-style ranges and excludes board/card blockers.
- Supports River, Turn+River, Kuhn, and 6-card physical Leduc test domains.

---

## Repository Layout

```text
lib/
  game_spec.{mli,ml}     Public-state DSL and compile-time validation
  arena.{mli,ml}         Flat SoA arena and reusable workspace
  terminal.{mli,ml}      Naive, two-pass, and FRB terminal kernels
  cfr_solver.{mli,ml}    CFR+, DCFR+, SIL-DCFR+, and pruning
  best_response.{mli,ml} Exact best-response and exploitability evaluation
  card.{mli,ml}          63-bit card masks and hand evaluator
  river_subgame.{mli,ml} 1,081-hand River builder
  turn_subgame.{mli,ml}  1,128-hand Turn+River builder
  range_parser.{mli,ml}  PioSOLVER-style range parsing
  baseline_aos.{mli,ml}  Pointer-tree AoS benchmark
  betting_tree.{mli,ml}  Private shared betting-tree implementation
  games_toy.{mli,ml}     Kuhn and Leduc benchmarks

bin/
  main.ml                Benchmark, solve, and perf-target CLI

test/
  Contract, oracle, differential, and GC allocation suites

scripts/
  bench_perf.sh          Linux perf counter harness
```

---

## Build and Test

### Requirements

- OCaml >= 5.0
- Dune >= 3.20
- Unix library shipped with OCaml

### Full Verification

```sh
dune build @all
dune runtest --force
```

### Release Benchmarks

```sh
dune build --profile=release bin/main.exe

# Dense medium River, five trials
_build/default/bin/main.exe --mode ablation \
  --preset river-medium --iters 300 --warmup 20 --trials 5

# Dense deep-stack River, five trials
_build/default/bin/main.exe --mode ablation \
  --preset river-deep --iters 50 --warmup 10 --trials 5

# Polarized-range pruning check, five trials
_build/default/bin/main.exe --mode ablation \
  --preset river-polarized --iters 300 --warmup 20 --trials 5
```

Run `_build/default/bin/main.exe --help` for solve, range, board, and
benchmark options.

### Recent Verification Output

![Week 2 River and Turn+River verification](assets/week2-verification.png)

## Verification Guarantees

The test suite includes:

- Exhaustive 2,598,960-case five-card hand validation.
- Board suit-isomorphism and 20,000-case random seven-card oracle checks.
- Exact dyadic terminal-evaluation differential tests.
- Naive, two-pass, FRB-1P, and AoS terminal parity checks.
- Zero-allocation checks across tested Leduc, River, and Turn+River domains.
- Decoupled Kuhn and Leduc best-response validation.

Finally here... harder than the total of schoolwork of the semester.
