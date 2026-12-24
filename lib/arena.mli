(* lib/arena.mli *)

(** Flat arena representation and pre-allocated workspace compiled from [Game_spec.t]. *)

val kind_fold_p0 : int
val kind_fold_p1 : int
val kind_showdown : int
val kind_chance : int
val kind_decision_p0 : int
val kind_decision_p1 : int

val scalar_stake_scale : int

type showdown_table = {
  blocked_mask : int;
  raw_ranks : int array;
  sorted_hands : int array;
  bucket_bounds : int array;
  num_buckets : int;
}

type workspace = private {
  cfv_pool : Float.Array.t;
  sigma : Float.Array.t;
  opp_cfv_reach : Float.Array.t;
  opp_behav_reach : Float.Array.t;
  blocker : Float.Array.t;
  bucket_blocker : Float.Array.t;
  reach_blocker : Float.Array.t;
  reach_total : Float.Array.t;
  scalars : Float.Array.t;
}

type t = private {
  name : string;
  deck_mask : int;
  dead_pot : float;
  big_blind : float;
  num_hands : int;
  cards_per_hand : int;
  hand_mask : int array;
  hand_c1 : int array;
  hand_c2 : int array;
  hand_feasible_p0 : int array;
  hand_feasible_p1 : int array;
  range_p0 : Float.Array.t;
  range_p1 : Float.Array.t;
  deal_mass : float;
  num_nodes : int;
  num_decision_nodes : int;
  num_edges : int;
  max_depth : int;
  max_actions : int;
  max_leaf_stake : float;
  (** Maximum terminal leaf stake [0.5 *. dead_pot +. commit] across the tree.
      Used by Stage 2 SIL-DCFR+ initialization to verify
      [W_inf *. max_leaf_stake] remains finite (E21). *)
  total_infoset_actions : int;
  node_kind : int array;
  node_edge_start : int array;
  (** For [Chance]/[Decision]: edge start index. For [Showdown]: [table_id]. *)
  node_arity : int array;
  node_data_offset : int array;
  (** For [Decision]: offset into [regrets]/[strategy_sums]; [-1] otherwise. *)
  node_board_mask : int array;
  node_deal_feasible : bool array;
  (** [true] iff >= 1 disjoint positive-prior hand pair avoids
      [node_board_mask.(u)]. Reflects deal/board feasibility ONLY;
      NOT strategy reachability and MUST NOT be used for CFR pruning (E07). *)
  node_stake : Float.Array.t;
  node_table_id : int array;
  edge_target : int array;
  edge_blocked_mask : int array;
  edge_cond_prob : Float.Array.t;
  showdown_tables : showdown_table array;
}

val compile : Game_spec.t -> t
val create_workspace : t -> workspace
val persistent_payload_bytes : t -> int
val workspace_payload_bytes : t -> int
