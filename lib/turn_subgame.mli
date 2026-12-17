(* lib/turn_subgame.mli *)

(** Two-street Heads-Up Hold'em Turn+River subgame builder (H = C(48, 2) = 1,128).
    Models the 48-way public River deal via [Game_spec.Chance] nodes with exact
    physical-deck conditional probability [1.0 /. 44.0] per branch, and
    pre-computes all 48 * 1,128 = 54,144 7-card hand strengths at build time. *)

type street_betting = {
  bet_sizes : float list;
      (** Opening bet fractions of current pot. *)
  raise_sizes : float list;
      (** Raise fractions of pot-after-call. *)
  max_raises : int;
      (** Maximum number of bets/raises on this street (>= 1). *)
  include_allin : bool;
      (** Include an explicit All-in option when chips remain behind. *)
  allin_snap_ratio : float;
      (** Snap to All-in when remaining stack <= [allin_snap_ratio *. pot_after_call]. *)
}

type tree_config = {
  initial_pot : float;
  effective_stack : float;
  big_blind : float;
  turn : street_betting;
  river : street_betting;
}

(** Compact Turn+River configuration (~580 decision nodes, ~20 MB persistent state,
    exercises both Turn->Chance->River and Turn-All-in->Chance->Showdown paths)
    for CI convergence and multi-street GC verification. *)
val compact_config : tree_config

(** Builds a validated [Game_spec.t] for a 4-card Turn [board_mask].
    If [range_p0] or [range_p1] is omitted, defaults to uniform [1.0] over all 1,128 hands.
    @raise Invalid_argument if [board_mask] does not have exactly 4 cards or config is invalid. *)
val build :
  ?name:string ->
  ?range_p0:float array ->
  ?range_p1:float array ->
  board_mask:Card.mask ->
  tree_config ->
  Game_spec.t

(** Convenience wrapper accepting 4 card strings, e.g. ["Qs"; "Js"; "9d"; "5c"]. *)
val build_from_board_strings :
  ?name:string ->
  ?range_p0:float array ->
  ?range_p1:float array ->
  board:string list ->
  tree_config ->
  Game_spec.t
