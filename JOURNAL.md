# Engineering Journal

## Representation and Terminal Evaluation

The solver keeps an idiomatic recursive AoS baseline beside the flat SoA arena solver. This makes the same-game, same-complexity memory-layout comparison possible. The SoA traversal uses reusable workspace buffers; the River terminal kernels support both two-pass blocker exclusion and the preaggregated FRB path.

`River_subgame` and `Turn_subgame` now share sizing, all-in snapping, and single-street recursion through a Dune-private `Betting_tree` module. River showdown leaves and Turn river-deal Chance nodes remain owned by their respective builders.

## Benchmark Method

The CLI takes independent trials and reports median/min/max instead of drawing conclusions from a single short run. It also includes a deep-stack polarized preset (227 active OOP hands and 198 active IP hands on the recorded board). The observed V3/V4 medians are close and trial ranges overlap in the dense runs; the tested polarized V5 run did not outperform V3. These observations are recorded without asserting a universal crossover.

The current release compiler is OCaml 5.4.1 with Flambda disabled. Cmm inspection found no OCaml allocation expressions inside `Cfr_solver.traverse`, the linear showdown kernels, or `Terminal.preaggregate_blockers`. FRB preaggregation performs repeated reach scans and 52-slot blocker clears; wall-clock data alone does not isolate their individual hardware cost. The host is Windows, so LLC/IPC and other Linux `perf stat` counters remain unmeasured.

See [BENCHMARKS.md](BENCHMARKS.md) for the raw trial summaries and reproduction commands.

## API Boundary Notes

Every library implementation currently has a matching `.mli`, and the betting-tree helper is private to the library. `Game_spec` intentionally exposes its node constructors as a game-description DSL, with `Game_spec.validate` required before compilation. `Arena.t` and `Arena.workspace` are now private records, so callers cannot forge them; their fields remain readable for current solver/test integration. Making the representations fully abstract would require a follow-up internal API migration.

The nonzero-dead-pot differential test preserves the current zero-sum showdown rule: a tied showdown has zero net payoff even when the pot includes dead money. The AoS tie path therefore retains only its general tie contribution and no longer computes an unused fold value.
