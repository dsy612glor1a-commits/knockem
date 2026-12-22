(* lib/river_subgame.ml *)

type tree_config = {
  initial_pot : float;
  effective_stack : float;
  big_blind : float;
  bet_sizes : float list;
  raise_sizes : float list;
  max_raises : int;
  include_allin : bool;
  allin_snap_ratio : float;
}

let medium_config : tree_config =
  {
    initial_pot = 20.0;
    effective_stack = 80.0;
    big_blind = 2.0;
    bet_sizes = [ 0.5; 1.0 ];
    raise_sizes = [ 0.75 ];
    max_raises = 2;
    include_allin = true;
    allin_snap_ratio = 0.15;
  }

let deep_stack_config : tree_config =
  {
    initial_pot = 10.0;
    effective_stack = 390.0;
    big_blind = 2.0;
    bet_sizes = [ 0.33; 0.67; 1.25 ];
    raise_sizes = [ 0.33; 0.67; 1.25 ];
    max_raises = 4;
    include_allin = true;
    allin_snap_ratio = 0.10;
  }

let validate_config (cfg : tree_config) : unit =
  if not (Float.is_finite cfg.initial_pot && cfg.initial_pot > 0.0) then
    invalid_arg "River_subgame: initial_pot must be finite and > 0";
  if not (Float.is_finite cfg.effective_stack && cfg.effective_stack > 0.0) then
    invalid_arg "River_subgame: effective_stack must be finite and > 0";
  if not (Float.is_finite cfg.big_blind && cfg.big_blind > 0.0) then
    invalid_arg "River_subgame: big_blind must be finite and > 0";
  if cfg.max_raises < 1 then
    invalid_arg "River_subgame: max_raises must be >= 1";
  if not (Float.is_finite cfg.allin_snap_ratio && cfg.allin_snap_ratio >= 0.0) then
    invalid_arg "River_subgame: allin_snap_ratio must be finite and >= 0";
  Betting_tree.validate_street
    ~context:"River_subgame"
    {
      Betting_tree.bet_sizes = cfg.bet_sizes;
      raise_sizes = cfg.raise_sizes;
      max_raises = cfg.max_raises;
      include_allin = cfg.include_allin;
      allin_snap_ratio = cfg.allin_snap_ratio;
    }

let build
    ?(name = "holdem_river_subgame")
    ?range_p0
    ?range_p1
    ~(board_mask : Card.mask)
    (cfg : tree_config) : Game_spec.t =
  validate_config cfg;
  if Card.popcount board_mask <> 5 then
    invalid_arg "River_subgame.build: board_mask must contain exactly 5 cards";
  let pairs = Card.valid_hole_pairs ~board_mask in
  let h_len = Array.length pairs in
  assert (h_len = 1081);
  let domain = Game_spec.make_two_card_domain pairs in
  let hand_ranks =
    Array.init h_len (fun i ->
      let c1, c2 = pairs.(i) in
      Card.eval7_mask_unchecked (board_mask lor (1 lsl c1) lor (1 lsl c2)))
  in
  let r0 =
    match range_p0 with
    | Some r ->
      if Array.length r <> h_len then
        invalid_arg "River_subgame.build: range_p0 length must be 1081";
      Array.copy r
    | None -> Array.make h_len 1.0
  in
  let r1 =
    match range_p1 with
    | Some r ->
      if Array.length r <> h_len then
        invalid_arg "River_subgame.build: range_p1 length must be 1081";
      Array.copy r
    | None -> Array.make h_len 1.0
  in
  let init_c = 0.5 *. cfg.initial_pot in
  {
    Game_spec.name;
    deck_mask = Card.full_deck_mask;
    dead_pot = 0.0;
    initial_commit_p0 = init_c;
    initial_commit_p1 = init_c;
    big_blind = cfg.big_blind;
    root_blocked_mask = board_mask;
    domain;
    initial_range_p0 = r0;
    initial_range_p1 = r1;
    showdown_specs = [| { Game_spec.blocked_mask = board_mask; hand_ranks } |];
    root =
      Betting_tree.build
        ~street:
          {
            Betting_tree.bet_sizes = cfg.bet_sizes;
            raise_sizes = cfg.raise_sizes;
            max_raises = cfg.max_raises;
            include_allin = cfg.include_allin;
            allin_snap_ratio = cfg.allin_snap_ratio;
          }
        ~initial_commit:init_c
        ~max_commit:(init_c +. cfg.effective_stack)
        ~big_blind:cfg.big_blind
        ~bet_prefix:"bet"
        ~raise_prefix:"raise"
        ~on_showdown:(fun ~commit -> Game_spec.Showdown { table_id = 0; commit });
  }

let build_from_board_strings ?name ?range_p0 ?range_p1 ~(board : string list) cfg =
  if List.length board <> 5 then
    invalid_arg "River_subgame.build_from_board_strings: expected 5 board cards";
  let board_mask = Card.mask_of_string_list board in
  build ?name ?range_p0 ?range_p1 ~board_mask cfg
