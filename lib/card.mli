(* lib/card.mli *)

(** Unboxed 63-bit [int] 52-card encoding and exact 5/6/7-card Hold'em hand evaluator.
    Card ID layout: [card = (rank lsl 2) lor suit], where:
    - [rank] in [0..12] maps to [2, 3, 4, 5, 6, 7, 8, 9, T, J, Q, K, A];
    - [suit] in [0..3] maps to [c, d, h, s]. *)

type t = int
type mask = int

val full_deck_mask : mask

val make : rank:int -> suit:int -> t
val rank : t -> int
val suit : t -> int
val bit : t -> mask

val of_string : string -> t
val to_string : t -> string
val mask_of_list : t list -> mask
val mask_of_string_list : string list -> mask
val popcount : mask -> int

(** Hand category tags embedded in the top bits [(score lsr 20)] of [eval_mask]. *)
val cat_high_card : int
val cat_one_pair : int
val cat_two_pair : int
val cat_three_of_a_kind : int
val cat_straight : int
val cat_flush : int
val cat_full_house : int
val cat_four_of_a_kind : int
val cat_straight_flush : int

(** Exact Hold'em strength rank for any bitmask with [5 <= popcount mask <= 7].
    Strictly preserves total preorder: [eval_mask m1 > eval_mask m2] iff [m1] beats [m2],
    and [eval_mask m1 = eval_mask m2] iff exact split pot.
    Raises [Invalid_argument] if [mask] is outside 52 cards or [popcount < 5 || > 7]. *)
val eval_mask : mask -> int

(** Fast unchecked variant for pre-validated 7-card masks (zero heap allocations). *)
val eval7_mask_unchecked : mask -> int

val category_of_score : int -> int

(** Generates all [C(47, 2) = 1,081] valid 2-card river hands disjoint from a 5-card
    [board_mask] in canonical lexicographical [(c1 < c2)] order. *)
val valid_hole_pairs : board_mask:mask -> (t * t) array
