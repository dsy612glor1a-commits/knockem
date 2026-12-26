# Hold'em CFR Solver

A native OCaml implementation of a validated heads-up Hold'em game tree, CFR+ solvers, and exact terminal evaluators.

## Architecture at a Glance

```text
Betting / Chance DSL (Game_spec)
              |
              v
      Flat SoA Arena
              |
              v
 CFR+ / SIL-DCFR+ traversal
  + preallocated workspace
              |
              v
 O(H) blocker-exclusion terminal kernels
```

`River_subgame` builds 1,081-hand River games. `Turn_subgame` builds 1,128-hand Turn games with 48 physical River-card Chance branches. Both use the private shared betting-tree builder.

## Verified Performance

Release-profile, five-trial median on `river-medium` (1,000 measured iterations after 20 warm-up iterations):

| Metric | Result |
|---|---:|
| AoS to SoA throughput speedup, same CFR+ and O(H) terminal kernel | **4.05x** |
| AoS minor-heap allocation | 324,422.0 words / iteration |
| SoA minor-heap allocation | 0.0 words / iteration; 0 minor/major collections |
| Average-strategy EV difference (release test) | `6.137e-12` |
| Exhaustive five-card evaluator cases | 2,598,960 hands; 7,462 rank classes |

These numbers describe the checked-in Windows/OCaml 5.4.1 run; they are not Linux PMU measurements. See [BENCHMARKS.md](BENCHMARKS.md) for trial ranges, dense/polarized ablations, and exact reproduction commands. See [JOURNAL.md](JOURNAL.md) for design decisions and measured caveats.

## Build and Test

Requirements: OCaml >= 5.0, Dune >= 3.20, and the Unix library.

```sh
dune build @all
dune runtest --force
```

The CLI supports benchmark ablations, isolated `perf-target` runs, and custom River/Turn solves. Run `_build/default/bin/main.exe --help` for options.
