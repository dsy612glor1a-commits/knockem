(* lib/turn_subgame.ml *)

type street_betting = {
  bet_sizes : float list;
  raise_sizes : float list;
  max_raises : int;
  include_allin : bool;
  allin_snap_ratio : float;
}

type tree_config = {
  initial_pot : float;
  effective_stack : float;
  big_blind : float;
  turn : street_betting;
  river : street_betting;
}

let compact_config : tree_config =
  {
    initial_pot = 20.0;
    effective_stack = 80.0;
    big_blind = 2.0;
    turn =
      {
        bet_sizes = [ 0.75 ];
        raise_sizes = [];
        max_raises = 1;
        include_allin = true;
        allin_snap_ratio = 0.15;
      };
    river =
      {
        bet_sizes = [ 0.75 ];
        raise_sizes = [];
        max_raises = 1;
        include_allin = false;
        allin_snap_ratio = 0.15;
      };
  }

let betting_street (s : street_betting) : Betting_tree.street =
  {
    Betting_tree.bet_sizes = s.bet_sizes;
    raise_sizes = s.raise_sizes;
    max_raises = s.max_raises;
    include_allin = s.include_allin;
    allin_snap_ratio = s.allin_snap_ratio;
  }

let validate_config (cfg : tree_config) : unit =
  if not (Float.is_finite cfg.initial_pot && cfg.initial_pot > 0.0) then
    invalid_arg "Turn_subgame: initial_pot must be finite and > 0";
  if not (Float.is_finite cfg.effective_stack && cfg.effective_stack > 0.0) then
    invalid_arg "Turn_subgame: effective_stack must be finite and > 0";
  if not (Float.is_finite cfg.big_blind && cfg.big_blind > 0.0) then
    invalid_arg "Turn_subgame: big_blind must be finite and > 0";
  Betting_tree.validate_street ~context:"Turn_subgame.turn" (betting_street cfg.turn);
  Betting_tree.validate_street ~context:"Turn_subgame.river" (betting_street cfg.river)

let remaining_deck_cards ~(board_mask : Card.mask) : Card.t array =
  let out = Array.make 48 0 in
  let idx = ref 0 in
  for c = 0 to 51 do
    if (board_mask land (1 lsl c)) = 0 then begin
      out.(!idx) <- c;
      incr idx
    end
  done;
  assert (!idx = 48);
  out

let build_turn_river_tree (cfg : tree_config) ~(river_cards : Card.t array) : Game_spec.node =
  let init_c = 0.5 *. cfg.initial_pot in
  let max_c = init_c +. cfg.effective_stack in
  let cond_prob = 1.0 /. 44.0 in
  let build_river_deal ~(commit : float) : Game_spec.node =
    let is_allin = commit >= max_c -. Betting_tree.commit_eps in
    let branches =
      List.init 48 (fun tid ->
        let r_card = river_cards.(tid) in
        let next =
          if is_allin then Game_spec.Showdown { table_id = tid; commit }
          else
            Betting_tree.build
              ~street:(betting_street cfg.river)
              ~initial_commit:commit
              ~max_commit:max_c
              ~big_blind:cfg.big_blind
              ~bet_prefix:"rbet"
              ~raise_prefix:"rraise"
              ~on_showdown:(fun ~commit ->
                Game_spec.Showdown { table_id = tid; commit })
        in
        {
          Game_spec.label = Card.to_string r_card;
          blocked_mask = 1 lsl r_card;
          cond_prob;
          next;
        })
    in
    Game_spec.Chance branches
  in
  Betting_tree.build
    ~street:(betting_street cfg.turn)
    ~initial_commit:init_c
    ~max_commit:max_c
    ~big_blind:cfg.big_blind
    ~bet_prefix:"tbet"
    ~raise_prefix:"traise"
    ~on_showdown:(fun ~commit -> build_river_deal ~commit)

let build
    ?(name = "holdem_turn_river_subgame")
    ?range_p0
    ?range_p1
    ~(board_mask : Card.mask)
    (cfg : tree_config) : Game_spec.t =
  validate_config cfg;
  if Card.popcount board_mask <> 4 then
    invalid_arg "Turn_subgame.build: board_mask must contain exactly 4 cards";
  let pairs = Card.valid_hole_pairs ~board_mask in
  let h_len = Array.length pairs in
  assert (h_len = 1128);
  let domain = Game_spec.make_two_card_domain pairs in
  let river_cards = remaining_deck_cards ~board_mask in
  let showdown_specs =
    Array.init 48 (fun tid ->
      let r_card = river_cards.(tid) in
      let full_board = board_mask lor (1 lsl r_card) in
      let hand_ranks =
        Array.init h_len (fun h ->
          let c1, c2 = pairs.(h) in
          if c1 = r_card || c2 = r_card then 0
          else Card.eval7_mask_unchecked (full_board lor (1 lsl c1) lor (1 lsl c2)))
      in
      { Game_spec.blocked_mask = full_board; hand_ranks })
  in
  let r0 =
    match range_p0 with
    | Some r ->
      if Array.length r <> h_len then
        invalid_arg "Turn_subgame.build: range_p0 length must be 1128";
      Array.copy r
    | None -> Array.make h_len 1.0
  in
  let r1 =
    match range_p1 with
    | Some r ->
      if Array.length r <> h_len then
        invalid_arg "Turn_subgame.build: range_p1 length must be 1128";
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
    showdown_specs;
    root = build_turn_river_tree cfg ~river_cards;
  }

let build_from_board_strings ?name ?range_p0 ?range_p1 ~(board : string list) cfg =
  if List.length board <> 4 then
    invalid_arg "Turn_subgame.build_from_board_strings: expected 4 board cards";
  let board_mask = Card.mask_of_string_list board in
  build ?name ?range_p0 ?range_p1 ~board_mask cfg
