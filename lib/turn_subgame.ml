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

let validate_street (tag : string) (s : street_betting) : unit =
  if s.max_raises < 1 then
    invalid_arg ("Turn_subgame." ^ tag ^ ": max_raises must be >= 1");
  if not (Float.is_finite s.allin_snap_ratio && s.allin_snap_ratio >= 0.0) then
    invalid_arg ("Turn_subgame." ^ tag ^ ": allin_snap_ratio must be finite and >= 0");
  List.iter
    (fun f ->
      if not (Float.is_finite f && f > 0.0) then
        invalid_arg ("Turn_subgame." ^ tag ^ ": bet_sizes must be finite and > 0"))
    s.bet_sizes;
  List.iter
    (fun f ->
      if not (Float.is_finite f && f > 0.0) then
        invalid_arg ("Turn_subgame." ^ tag ^ ": raise_sizes must be finite and > 0"))
    s.raise_sizes

let validate_config (cfg : tree_config) : unit =
  if not (Float.is_finite cfg.initial_pot && cfg.initial_pot > 0.0) then
    invalid_arg "Turn_subgame: initial_pot must be finite and > 0";
  if not (Float.is_finite cfg.effective_stack && cfg.effective_stack > 0.0) then
    invalid_arg "Turn_subgame: effective_stack must be finite and > 0";
  if not (Float.is_finite cfg.big_blind && cfg.big_blind > 0.0) then
    invalid_arg "Turn_subgame: big_blind must be finite and > 0";
  validate_street "turn" cfg.turn;
  validate_street "river" cfg.river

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
          else
            Printf.sprintf
              "%s_%d_%dp"
              prefix
              !idx
              (Int.of_float (Float.round (frac *. 100.0)))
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

  (* River betting subtree for a fixed dealt river card [table_id] *)
  let rec build_river
      ~(table_id : int)
      ~(actor : Game_spec.player)
      ~(c0 : float)
      ~(c1 : float)
      ~(raises_used : int)
      ~(last_raise_sz : float)
      ~(p0_checked : bool) : Game_spec.node =
    let s = cfg.river in
    let opp = Game_spec.opponent actor in
    let my_c, opp_c =
      match actor with
      | Game_spec.P0 -> (c0, c1)
      | Game_spec.P1 -> (c1, c0)
    in
    if Float.abs (my_c -. opp_c) <= commit_eps then begin
      let check_node =
        if p0_checked then Game_spec.Showdown { table_id; commit = my_c }
        else
          build_river
            ~table_id
            ~actor:opp
            ~c0
            ~c1
            ~raises_used
            ~last_raise_sz
            ~p0_checked:true
      in
      let bet_actions =
        if raises_used >= s.max_raises || my_c >= max_c -. commit_eps then []
        else
          let targets =
            build_sizing_targets
              ~prefix:"rbet"
              ~sizes:s.bet_sizes
              ~base_commit:my_c
              ~pot_ref:(2.0 *. my_c)
              ~min_target:(my_c +. cfg.big_blind)
              ~max_commit:max_c
              ~include_allin:s.include_allin
              ~snap_ratio:s.allin_snap_ratio
          in
          List.map
            (fun (lbl, target_c) ->
              let nc0, nc1 =
                match actor with
                | Game_spec.P0 -> (target_c, c1)
                | Game_spec.P1 -> (c0, target_c)
              in
              let child =
                build_river
                  ~table_id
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
      let fold_node = Game_spec.Fold { folder = actor; commit_p0 = c0; commit_p1 = c1 } in
      let call_node = Game_spec.Showdown { table_id; commit = opp_c } in
      let raise_actions =
        if raises_used >= s.max_raises || opp_c >= max_c -. commit_eps then []
        else
          let targets =
            build_sizing_targets
              ~prefix:"rraise"
              ~sizes:s.raise_sizes
              ~base_commit:opp_c
              ~pot_ref:(2.0 *. opp_c)
              ~min_target:(opp_c +. Float.max last_raise_sz cfg.big_blind)
              ~max_commit:max_c
              ~include_allin:s.include_allin
              ~snap_ratio:s.allin_snap_ratio
          in
          List.map
            (fun (lbl, target_c) ->
              let nc0, nc1 =
                match actor with
                | Game_spec.P0 -> (target_c, c1)
                | Game_spec.P1 -> (c0, target_c)
              in
              let child =
                build_river
                  ~table_id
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

  (* 48-way public River deal Chance node *)
  let build_river_deal ~(commit : float) : Game_spec.node =
    let is_allin = commit >= max_c -. commit_eps in
    let branches =
      List.init 48 (fun tid ->
        let r_card = river_cards.(tid) in
        let next =
          if is_allin then Game_spec.Showdown { table_id = tid; commit }
          else
            build_river
              ~table_id:tid
              ~actor:Game_spec.P0
              ~c0:commit
              ~c1:commit
              ~raises_used:0
              ~last_raise_sz:cfg.big_blind
              ~p0_checked:false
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

  (* Turn betting tree *)
  let rec build_turn
      ~(actor : Game_spec.player)
      ~(c0 : float)
      ~(c1 : float)
      ~(raises_used : int)
      ~(last_raise_sz : float)
      ~(p0_checked : bool) : Game_spec.node =
    let s = cfg.turn in
    let opp = Game_spec.opponent actor in
    let my_c, opp_c =
      match actor with
      | Game_spec.P0 -> (c0, c1)
      | Game_spec.P1 -> (c1, c0)
    in
    if Float.abs (my_c -. opp_c) <= commit_eps then begin
      let check_node =
        if p0_checked then build_river_deal ~commit:my_c
        else
          build_turn
            ~actor:opp
            ~c0
            ~c1
            ~raises_used
            ~last_raise_sz
            ~p0_checked:true
      in
      let bet_actions =
        if raises_used >= s.max_raises || my_c >= max_c -. commit_eps then []
        else
          let targets =
            build_sizing_targets
              ~prefix:"tbet"
              ~sizes:s.bet_sizes
              ~base_commit:my_c
              ~pot_ref:(2.0 *. my_c)
              ~min_target:(my_c +. cfg.big_blind)
              ~max_commit:max_c
              ~include_allin:s.include_allin
              ~snap_ratio:s.allin_snap_ratio
          in
          List.map
            (fun (lbl, target_c) ->
              let nc0, nc1 =
                match actor with
                | Game_spec.P0 -> (target_c, c1)
                | Game_spec.P1 -> (c0, target_c)
              in
              let child =
                build_turn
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
      let fold_node = Game_spec.Fold { folder = actor; commit_p0 = c0; commit_p1 = c1 } in
      let call_node = build_river_deal ~commit:opp_c in
      let raise_actions =
        if raises_used >= s.max_raises || opp_c >= max_c -. commit_eps then []
        else
          let targets =
            build_sizing_targets
              ~prefix:"traise"
              ~sizes:s.raise_sizes
              ~base_commit:opp_c
              ~pot_ref:(2.0 *. opp_c)
              ~min_target:(opp_c +. Float.max last_raise_sz cfg.big_blind)
              ~max_commit:max_c
              ~include_allin:s.include_allin
              ~snap_ratio:s.allin_snap_ratio
          in
          List.map
            (fun (lbl, target_c) ->
              let nc0, nc1 =
                match actor with
                | Game_spec.P0 -> (target_c, c1)
                | Game_spec.P1 -> (c0, target_c)
              in
              let child =
                build_turn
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
  build_turn
    ~actor:Game_spec.P0
    ~c0:init_c
    ~c1:init_c
    ~raises_used:0
    ~last_raise_sz:cfg.big_blind
    ~p0_checked:false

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
