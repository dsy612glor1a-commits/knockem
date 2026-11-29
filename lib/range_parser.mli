(* lib/range_parser.mli *)

(** Standard Hold'em range syntax parser (PioSOLVER / GTO+ compatible)
    mapping range strings onto the 1,081 valid river hole-card combos. *)

(** Parses a comma/whitespace-separated range string (e.g. ["AA-JJ,AKs,KQo:0.5,AhKh:0.75"])
    into a 1,081-element [float array] aligned with [Card.valid_hole_pairs ~board_mask].
    Combos blocked by [board_mask] are automatically excluded.
    Later tokens overwrite earlier weights for overlapping combos.
    @raise Invalid_argument on malformed syntax, invalid weights outside [[0.0, 1.0]],
           or invalid [board_mask]. *)
val parse : board_mask:Card.mask -> string -> float array

(** Convenience wrapper accepting 5 board card strings. *)
val parse_for_board : board:string list -> string -> float array

(** Returns [(active_combo_count, total_weight)] for a parsed range array. *)
val stats : float array -> int * float
