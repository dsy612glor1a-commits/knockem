(* lib/games_toy.mli *)

(** Standard Kuhn Poker (H=3, ante=1, bet=1; Nash EV_P0 = -1/18). *)
val kuhn : unit -> Game_spec.t

(** Standard 6-card physical Leduc Poker (H=6, ante=1, bet=2/4, max 2 bets/round;
    Nash EV_P0 approx -0.085606424). *)
val leduc : unit -> Game_spec.t
