(* lib/baseline_aos.mli *)

(** Idiomatic OCaml Array-of-Structures (AoS) pointer-tree CFR+ baseline solver.
    Uses recursive algebraic data types and standard per-call [float array]
    allocations without flat SoA arena compilation or workspace reuse.
    Designed as a faithful, non-strawman baseline for Week 3 memory-layout and
    GC ablation benchmarks. *)

type terminal_mode =
  | Naive_n2        (** O(H^2) pairwise disjoint terminal evaluation *)
  | Linear_two_pass (** O(H) two-pass blocker-exclusion terminal evaluation *)

type t

val create : ?mode:terminal_mode -> Game_spec.t -> t
val reset : t -> unit
val run : t -> iterations:int -> unit
val iterations : t -> int

(** Evaluates the exact expected value for P0 under the current average strategy
    profile (normalized by the total disjoint prior mass). *)
val eval_avg_strategy_ev_p0 : t -> float
