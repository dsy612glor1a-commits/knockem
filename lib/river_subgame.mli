(* lib/river_subgame.mli *)

(** Single-street Heads-Up Hold'em River subgame builder (H = C(47, 2) = 1,081).
    Pre-computes all 1,081 7-card hand strengths once via [Card.eval7_mask_unchecked]
    so the CFR+ hot loop performs zero hand evaluations. *)

type tree_config = {
  initial_pot : float;
      (** Total matched pot entering the River (> 0.0; split equally as initial commits). *)
  effective_stack : float;
      (** Remaining effective stack behind per player (> 0.0). *)
  big_blind : float;
      (** Big blind unit for mbb/hand reporting (> 0.0). *)
  bet_sizes : float list;
      (** Opening bet fractions of current pot (e.g. [0.33; 0.67; 1.25]). *)
  raise_sizes : float list;
      (** Raise fractions of pot-after-call (e.g. [0.33; 0.67; 1.25]). *)
  max_raises : int;
      (** Maximum number of bets/raises on the River street (>= 1). *)
  include_allin : bool;
      (** Always include an explicit All-in action when chips remain behind. *)
  allin_snap_ratio : float;
      (** Snap a bet/raise to All-in if remaining stack after it is
          [<= allin_snap_ratio *. pot_after_call] (avoids tiny leftover stacks). *)
}

(** Compact multi-sizing River tree (~25-40 decision nodes, ~1-2 MB state)
    for fast CI convergence and differential regression tests. *)
val medium_config : tree_config

(** Deep-stack multi-sizing River tree (0.33x / 0.67x / 1.25x / All-in,
    hundreds of decision nodes, > 15 MB persistent state) designed to exceed
    L2/L3 caches for Week 3 hardware memory/LLC ablation benchmarks. *)
val deep_stack_config : tree_config

(** Builds a validated [Game_spec.t] for a 5-card River [board_mask].
    If [range_p0] or [range_p1] is omitted, defaults to uniform [1.0] over all 1,081 hands.
    @raise Invalid_argument if [board_mask] does not have exactly 5 cards or config is invalid. *)
val build :
  ?name:string ->
  ?range_p0:float array ->
  ?range_p1:float array ->
  board_mask:Card.mask ->
  tree_config ->
  Game_spec.t

(** Convenience wrapper accepting 5 card strings, e.g. ["Qs"; "Js"; "9d"; "5c"; "2s"]. *)
val build_from_board_strings :
  ?name:string ->
  ?range_p0:float array ->
  ?range_p1:float array ->
  board:string list ->
  tree_config ->
  Game_spec.t
