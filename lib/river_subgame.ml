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
  List.iter
    (fun f ->
      if not (Float.is_finite f && f > 0.0) then
        invalid_arg "River_subgame: bet_sizes must contain finite positive fractions")
    cfg.bet_sizes;
  List.iter
    (fun f ->
      if not (Float.is_finite f && f > 0.0) then
        invalid_arg "River_subgame: raise_sizes must contain finite positive fractions")
    cfg.raise_sizes

let commit_eps = 1e-6

let has_close_commit (xs : (string * float) list) (c : float) : bool =
  List.exists (fun (_, v) -> Float.abs (v -. c) <= commit_eps) xs

let build_sizing_targets
    ~(prefix : string)
    ~(sizes : float list)
    ~(base_commit : float)
    ~(pot_ref : float)
    ~(min_target : float)
    ~(max_commit : float)
    ~(include_allin : bool)
    ~(snap_ratio : float) : (string * float) list =
  let acc = ref [] in
  let idx = ref 0 in
  List.iter
    (fun frac ->
      let raw = base_commit +. (frac *. pot_ref) in
      let clamped = Float.min max_commit (Float.max min_target raw) in
      let snapped =
        if clamped >= max_commit -. commit_eps
           || (max_commit -. clamped) <= snap_ratio *. pot_ref
        then max_commit
        else clamped
      in
      if snapped > base_commit +. commit_eps && not (has_close_commit !acc snapped) then begin
        let lbl =
          if snapped >= max_commit -. commit_eps then "allin"
          else Printf.sprintf "%s_%d_%dp" prefix !idx (Int.of_float (Float.round (frac *. 100.0)))
        in
        incr idx;
        acc := (lbl, snapped) :: !acc
      end)
    sizes;
  if
    include_allin
    && max_commit > base_commit +. commit_eps
    && not (has_close_commit !acc max_commit)
  then acc := ("allin", max_commit) :: !acc;
  List.rev !acc

let build_betting_tree (cfg : tree_config) : Game_spec.node =
  let init_c = 0.5 *. cfg.initial_pot in
  let max_c = init_c +. cfg.effective_stack in
  let rec build_node
      ~(actor : Game_spec.player)
      ~(c0 : float)
      ~(c1 : float)
      ~(raises_used : int)
      ~(last_raise_sz : float)
      ~(p0_checked : bool) : Game_spec.node =
    let opp = Game_spec.opponent actor in
    let my_c, opp_c =
      match actor with
      | Game_spec.P0 -> (c0, c1)
      | Game_spec.P1 -> (c1, c0)
    in
    if Float.abs (my_c -. opp_c) <= commit_eps then begin
      (* Facing no bet: Check + optional Bets *)
      let check_node =
        if p0_checked then Game_spec.Showdown { table_id = 0; commit = my_c }
        else
          build_node
            ~actor:opp
            ~c0
            ~c1
            ~raises_used
            ~last_raise_sz
            ~p0_checked:true
      in
      let bet_actions =
        if raises_used >= cfg.max_raises || my_c >= max_c -. commit_eps then []
        else
          let pot = 2.0 *. my_c in
          let targets =
            build_sizing_targets
              ~prefix:"bet"
              ~sizes:cfg.bet_sizes
              ~base_commit:my_c
              ~pot_ref:pot
              ~min_target:(my_c +. cfg.big_blind)
              ~max_commit:max_c
              ~include_allin:cfg.include_allin
              ~snap_ratio:cfg.allin_snap_ratio
          in
          List.map
            (fun (lbl, target_c) ->
              let nc0, nc1 =
                match actor with
                | Game_spec.P0 -> (target_c, c1)
                | Game_spec.P1 -> (c0, target_c)
              in
              let child =
                build_node
                  ~actor:opp
                  ~c0:nc0
                  ~c1:nc1
                  ~raises_used:(raises_used + 1)
                  ~last_raise_sz:(target_c -. my_c)
                  ~p0_checked:false
              in
              (lbl, child))
            targets
      in
      Game_spec.Decision { player = actor; actions = ("check", check_node) :: bet_actions }
    end
    else begin
      (* Facing a bet: Fold + Call (Showdown) + optional Raises *)
      let fold_node =
        Game_spec.Fold { folder = actor; commit_p0 = c0; commit_p1 = c1 }
      in
      let call_node = Game_spec.Showdown { table_id = 0; commit = opp_c } in
      let raise_actions =
        if raises_used >= cfg.max_raises || opp_c >= max_c -. commit_eps then []
        else
          let pot_after_call = 2.0 *. opp_c in
          let min_raise_to = opp_c +. Float.max last_raise_sz cfg.big_blind in
          let targets =
            build_sizing_targets
              ~prefix:"raise"
              ~sizes:cfg.raise_sizes
              ~base_commit:opp_c
              ~pot_ref:pot_after_call
              ~min_target:min_raise_to
              ~max_commit:max_c
              ~include_allin:cfg.include_allin
              ~snap_ratio:cfg.allin_snap_ratio
          in
          List.map
            (fun (lbl, target_c) ->
              let nc0, nc1 =
                match actor with
                | Game_spec.P0 -> (target_c, c1)
                | Game_spec.P1 -> (c0, target_c)
              in
              let child =
                build_node
                  ~actor:opp
                  ~c0:nc0
                  ~c1:nc1
                  ~raises_used:(raises_used + 1)
                  ~last_raise_sz:(target_c -. opp_c)
                  ~p0_checked:false
              in
              (lbl, child))
            targets
      in
      Game_spec.Decision
        {
          player = actor;
          actions = ("fold", fold_node) :: ("call", call_node) :: raise_actions;
        }
    end
  in
  build_node
    ~actor:Game_spec.P0
    ~c0:init_c
    ~c1:init_c
    ~raises_used:0
    ~last_raise_sz:cfg.big_blind
    ~p0_checked:false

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
    root = build_betting_tree cfg;
  }

let build_from_board_strings ?name ?range_p0 ?range_p1 ~(board : string list) cfg =
  if List.length board <> 5 then
    invalid_arg "River_subgame.build_from_board_strings: expected 5 board cards";
  let board_mask = Card.mask_of_string_list board in
  build ?name ?range_p0 ?range_p1 ~board_mask cfg
