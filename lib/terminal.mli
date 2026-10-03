(* lib/terminal.mli *)

(** Terminal leaf counterfactual value kernels.
    All hot-path functions pass only unboxed [int] offsets and pre-allocated
    records; [stake_scale] is read from [ws.scalars.(Arena.scalar_stake_scale)]. *)

type kernel =
  | Naive_pairwise_n2
      (** O(H^2) pairwise disjoint opponent scan (differential reference). *)
  | Two_pass_linear
      (** Uncached O(H) 2-pass Fold and forward/backward 2-pass Showdown. *)
  | Frb_one_pass
      (** Pre-aggregated Fast-Range-Blocker O(H) 1-pass Fold and Showdown. *)

val preaggregate_blockers : Arena.t -> Arena.workspace -> reach_lvl:int -> unit

val eval_fold :
  kernel:kernel ->
  Arena.t ->
  Arena.workspace ->
  traverser:int ->
  node_id:int ->
  reach_lvl:int ->
  out_off:int ->
  unit

val eval_showdown :
  kernel:kernel ->
  Arena.t ->
  Arena.workspace ->
  node_id:int ->
  reach_lvl:int ->
  out_off:int ->
  unit
