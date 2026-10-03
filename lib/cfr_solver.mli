(* lib/cfr_solver.mli *)

(** Stage 1/2/3 Alternating CFR+ / Standard DCFR+ / SIL-DCFR+ solver. *)

type update_rule =
  | Cfr_plus
      (** Tammelin (2014): undiscounted R+, linear t^1 strategy weight. *)
  | Standard_dcfr_plus of {
      alpha : float;
      gamma : float;
    }
      (** Explicit per-infoset discounting by d_t and ((t-1)/t)^gamma.
          Cannot be combined with [enable_pruning = true]. *)
  | Sil_dcfr_plus of {
      alpha : float;
      gamma : float;
    }
      (** Scale-Invariant Lazy DCFR+ (Stage 2):
          Applies regret discounting via [stake_scale = rho_t] and strategy
          discounting via [strat_weight = t^gamma], eliminating per-infoset
          discount multiplications while remaining mathematically equivalent
          to [Standard_dcfr_plus]. *)

type config = {
  rule : update_rule;
  terminal_kernel : Terminal.kernel;
  enable_pruning : bool;
}

val default_config : config

type t

val create : ?config:config -> Arena.t -> t
val reset : t -> unit
val iterations : t -> int
val arena : t -> Arena.t

(** Executes one full alternating iteration (P0 pass then P1 pass). *)
val step : t -> unit

(** Runs [iterations] consecutive full iterations via [step]. *)
val run : t -> iterations:int -> unit

(** Writes normalized average strategy into [dst] (length [arena.total_infoset_actions]).
    Convention: zero-denominator infosets fall back to uniform [1 / arity]. *)
val write_average_strategy : t -> dst:Float.Array.t -> unit

(** Allocates and returns the normalized average strategy buffer. *)
val extract_average_strategy : t -> Float.Array.t

(** Cold-path inspection of raw cumulative strategy-sum denominator for [(node_id, hand)]. *)
val strategy_sum_denominator : t -> node_id:int -> hand:int -> float

(** Cold-path snapshot copies of internal regret and strategy-sum arrays. *)
val raw_regrets_snapshot : t -> Float.Array.t
val raw_strategy_sums_snapshot : t -> Float.Array.t
