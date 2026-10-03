(* lib/game_spec.mli *)

(** Pure functional specification of 2-player zero-sum public-state games.

    Scope & Formal Contracts:
    1. Pre-validated Betting Trees (E02): Enforces terminal chip commitment
       monotonicity, finite zero-sum stakes, and assumes legal betting trees
       are constructed by validated game builders.
    2. Perfect Recall Axioms for [(public_node_id, private_hand)] (E03):
       This representation guarantees perfect recall ONLY under four explicit
       domain restrictions:
       (a) Private hands are dealt once prior to [root] and remain immutable;
       (b) All [Chance] transitions are strictly public (observed by both players);
       (c) All player actions are strictly public (complete action history observed);
       (d) No private observations or hidden state transitions occur after [root].
    3. Complete Physical-Deck Chance Scope (E01/E04): Every [Chance] node must
       enumerate all [C(popcount(rem_deck), k)] distinct [k]-card subsets of
       [rem_deck = deck_mask land lnot path_mask] (physical completeness), and
       satisfy conditional probability normalization [= 1.0] across EVERY
       physically legal disjoint hand pair independent of [initial_range_p0/p1]. *)

type player =
  | P0
  | P1

val opponent : player -> player
val player_to_int : player -> int

type hand_cards =
  | One_card of int array
  | Two_card of {
      c1 : int array;
      c2 : int array;
    }

type hand_domain = {
  num_hands : int;
  cards : hand_cards;
  card_masks : int array;
}

val make_one_card_domain : int array -> hand_domain
val make_two_card_domain : (int * int) array -> hand_domain

type showdown_spec = {
  blocked_mask : int;
  hand_ranks : int array;
}

type chance_branch = {
  label : string;
  blocked_mask : int;
  cond_prob : float;
  next : node;
}

and node =
  | Fold of {
      folder : player;
      commit_p0 : float;
      commit_p1 : float;
    }
  | Showdown of {
      table_id : int;
      commit : float;
    }
  | Chance of chance_branch list
  | Decision of {
      player : player;
      actions : (string * node) list;
    }

type t = {
  name : string;
  deck_mask : int;
  dead_pot : float;
  initial_commit_p0 : float;
  initial_commit_p1 : float;
  big_blind : float;
  root_blocked_mask : int;
  domain : hand_domain;
  initial_range_p0 : float array;
  initial_range_p1 : float array;
  showdown_specs : showdown_spec array;
  root : node;
}

val validate : t -> (unit, string) result
val terminal_payoff_p0 : dead_pot:float -> cmp:int -> node -> float
