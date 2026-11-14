(* lib/arena.ml *)

let kind_fold_p0 = 0
let kind_fold_p1 = 1
let kind_showdown = 2
let kind_chance = 3
let kind_decision_p0 = 4
let kind_decision_p1 = 5

let scalar_stake_scale = 0

type showdown_table = {
  blocked_mask : int;
  raw_ranks : int array;
  sorted_hands : int array;
  bucket_bounds : int array;
  num_buckets : int;
}

type workspace = {
  cfv_pool : Float.Array.t;
  sigma : Float.Array.t;
  opp_cfv_reach : Float.Array.t;
  opp_behav_reach : Float.Array.t;
  blocker : Float.Array.t;
  bucket_blocker : Float.Array.t;
  reach_blocker : Float.Array.t;
  reach_total : Float.Array.t;
  scalars : Float.Array.t;
}

type t = {
  name : string;
  deck_mask : int;
  dead_pot : float;
  big_blind : float;
  num_hands : int;
  cards_per_hand : int;
  hand_mask : int array;
  hand_c1 : int array;
  hand_c2 : int array;
  hand_feasible_p0 : int array;
  hand_feasible_p1 : int array;
  range_p0 : Float.Array.t;
  range_p1 : Float.Array.t;
  deal_mass : float;
  num_nodes : int;
  num_decision_nodes : int;
  num_edges : int;
  max_depth : int;
  max_actions : int;
  max_leaf_stake : float;
  total_infoset_actions : int;
  node_kind : int array;
  node_edge_start : int array;
  node_arity : int array;
  node_data_offset : int array;
  node_board_mask : int array;
  node_deal_feasible : bool array;
  node_stake : Float.Array.t;
  node_table_id : int array;
  edge_target : int array;
  edge_blocked_mask : int array;
  edge_cond_prob : Float.Array.t;
  showdown_tables : showdown_table array;
}

let is_deal_feasible ~(card_masks : int array) ~(r0 : float array)
    ~(r1 : float array) ~(board_mask : int) : bool =
  let h_len = Array.length card_masks in
  let found = ref false in
  let i = ref 0 in
  while !i < h_len && not !found do
    if r0.(!i) > 0.0 then begin
      let m0 = card_masks.(!i) in
      if (m0 land board_mask) = 0 then begin
        let j = ref 0 in
        while !j < h_len && not !found do
          if r1.(!j) > 0.0 then begin
            let m1 = card_masks.(!j) in
            if (m1 land board_mask) = 0 && (m0 land m1) = 0 then
              found := true
          end;
          incr j
        done
      end
    end;
    incr i
  done;
  !found

let build_showdown_table ~(hand_mask : int array) (spec : Game_spec.showdown_spec) :
    showdown_table =
  let h_len = Array.length hand_mask in
  let raw_ranks = Array.copy spec.Game_spec.hand_ranks in
  let blocked_mask = spec.Game_spec.blocked_mask in
  let unblocked = ref [] in
  for h = 0 to h_len - 1 do
    if (hand_mask.(h) land blocked_mask) = 0 then
      unblocked := h :: !unblocked
  done;
  let sorted_hands = Array.of_list !unblocked in
  Array.sort
    (fun a b ->
      let c = Int.compare raw_ranks.(a) raw_ranks.(b) in
      if c <> 0 then c else Int.compare a b)
    sorted_hands;
  let len = Array.length sorted_hands in
  let bounds_rev = ref [ 0 ] in
  let num_buckets = ref 0 in
  if len > 0 then begin
    let cur_rank = ref raw_ranks.(sorted_hands.(0)) in
    for i = 1 to len - 1 do
      let r = raw_ranks.(sorted_hands.(i)) in
      if r <> !cur_rank then begin
        bounds_rev := i :: !bounds_rev;
        incr num_buckets;
        cur_rank := r
      end
    done;
    bounds_rev := len :: !bounds_rev;
    incr num_buckets
  end;
  let bucket_bounds = Array.of_list (List.rev !bounds_rev) in
  {
    blocked_mask;
    raw_ranks;
    sorted_hands;
    bucket_bounds;
    num_buckets = !num_buckets;
  }

let compile (spec : Game_spec.t) : t =
  (match Game_spec.validate spec with
  | Ok () -> ()
  | Error msg -> invalid_arg ("Arena.compile: " ^ msg));
  let num_hands = spec.domain.num_hands in
  let hand_mask = Array.copy spec.domain.card_masks in
  let cards_per_hand, hand_c1, hand_c2 =
    match spec.domain.cards with
    | Game_spec.One_card cs ->
      (1, Array.copy cs, Array.make num_hands 0)
    | Game_spec.Two_card { c1; c2 } ->
      (2, Array.copy c1, Array.copy c2)
  in
  let r0 = spec.initial_range_p0 in
  let r1 = spec.initial_range_p1 in
  let root_mask = spec.root_blocked_mask in
  let hand_feasible_p0 =
    Array.init num_hands (fun h ->
      if r0.(h) > 0.0 && (hand_mask.(h) land root_mask) = 0 then 1 else 0)
  in
  let hand_feasible_p1 =
    Array.init num_hands (fun h ->
      if r1.(h) > 0.0 && (hand_mask.(h) land root_mask) = 0 then 1 else 0)
  in
  let deal_mass_ref = ref 0.0 in
  for h0 = 0 to num_hands - 1 do
    let w0 = r0.(h0) in
    if w0 > 0.0 && (hand_mask.(h0) land root_mask) = 0 then
      let m0 = hand_mask.(h0) in
      for h1 = 0 to num_hands - 1 do
        let w1 = r1.(h1) in
        if w1 > 0.0 && (hand_mask.(h1) land root_mask) = 0 && (m0 land hand_mask.(h1)) = 0 then
          deal_mass_ref := !deal_mass_ref +. (w0 *. w1)
      done
  done;
  let deal_mass = !deal_mass_ref in
  let showdown_tables =
    Array.map (build_showdown_table ~hand_mask) spec.showdown_specs
  in
  let num_nodes_ref = ref 0 in
  let num_decision_nodes_ref = ref 0 in
  let num_edges_ref = ref 0 in
  let max_depth_ref = ref 0 in
  let max_actions_ref = ref 1 in
  let total_infoset_actions_ref = ref 0 in
  let rec measure depth (n : Game_spec.node) =
    incr num_nodes_ref;
    if depth > !max_depth_ref then max_depth_ref := depth;
    match n with
    | Game_spec.Fold _ | Game_spec.Showdown _ -> ()
    | Game_spec.Chance branches ->
      let arity = List.length branches in
      num_edges_ref := !num_edges_ref + arity;
      List.iter (fun (b : Game_spec.chance_branch) -> measure (depth + 1) b.next) branches
    | Game_spec.Decision { actions; _ } ->
      incr num_decision_nodes_ref;
      let arity = List.length actions in
      if arity > !max_actions_ref then max_actions_ref := arity;
      num_edges_ref := !num_edges_ref + arity;
      total_infoset_actions_ref := !total_infoset_actions_ref + (num_hands * arity);
      List.iter (fun (_, next) -> measure (depth + 1) next) actions
  in
  measure 0 spec.root;
  let num_nodes = !num_nodes_ref in
  let num_decision_nodes = !num_decision_nodes_ref in
  let num_edges = !num_edges_ref in
  let max_depth = !max_depth_ref in
  let max_actions = !max_actions_ref in
  let total_infoset_actions = !total_infoset_actions_ref in
  let node_kind = Array.make num_nodes 0 in
  let node_edge_start = Array.make num_nodes 0 in
  let node_arity = Array.make num_nodes 0 in
  let node_data_offset = Array.make num_nodes (-1) in
  let node_board_mask = Array.make num_nodes 0 in
  let node_deal_feasible = Array.make num_nodes false in
  let node_stake = Float.Array.make num_nodes 0.0 in
  let node_table_id = Array.make num_nodes (-1) in
  let edge_target = Array.make num_edges 0 in
  let edge_blocked_mask = Array.make num_edges 0 in
  let edge_cond_prob = Float.Array.make num_edges 0.0 in
  let next_node = ref 0 in
  let next_edge = ref 0 in
  let next_data = ref 0 in
  let max_leaf_stake_ref = ref 0.0 in
  let half_dead = 0.5 *. spec.dead_pot in
  let set_leaf_stake u stake =
    if not (Float.is_finite stake && stake >= 0.0) then
      invalid_arg "Arena.compile: non-finite leaf stake";
    if stake > !max_leaf_stake_ref then max_leaf_stake_ref := stake;
    Float.Array.set node_stake u stake
  in
  let rec emit_dfs path_mask (n : Game_spec.node) : int =
    let u = !next_node in
    incr next_node;
    node_board_mask.(u) <- path_mask;
    node_deal_feasible.(u) <-
      is_deal_feasible ~card_masks:hand_mask ~r0 ~r1 ~board_mask:path_mask;
    match n with
    | Game_spec.Fold { folder; commit_p0; commit_p1 } ->
      (match folder with
      | Game_spec.P0 ->
        node_kind.(u) <- kind_fold_p0;
        set_leaf_stake u (half_dead +. commit_p0)
      | Game_spec.P1 ->
        node_kind.(u) <- kind_fold_p1;
        set_leaf_stake u (half_dead +. commit_p1));
      u
    | Game_spec.Showdown { table_id; commit } ->
      node_kind.(u) <- kind_showdown;
      node_table_id.(u) <- table_id;
      node_edge_start.(u) <- table_id;
      set_leaf_stake u (half_dead +. commit);
      u
    | Game_spec.Chance branches ->
      let arity = List.length branches in
      let e_start = !next_edge in
      next_edge := e_start + arity;
      node_kind.(u) <- kind_chance;
      node_edge_start.(u) <- e_start;
      node_arity.(u) <- arity;
      List.iteri
        (fun i (b : Game_spec.chance_branch) ->
          let child = emit_dfs (path_mask lor b.blocked_mask) b.next in
          let e = e_start + i in
          edge_target.(e) <- child;
          edge_blocked_mask.(e) <- b.blocked_mask;
          Float.Array.set edge_cond_prob e b.cond_prob)
        branches;
      u
    | Game_spec.Decision { player; actions } ->
      let arity = List.length actions in
      let e_start = !next_edge in
      next_edge := e_start + arity;
      let d_off = !next_data in
      next_data := d_off + (num_hands * arity);
      node_kind.(u) <-
        (match player with
        | Game_spec.P0 -> kind_decision_p0
        | Game_spec.P1 -> kind_decision_p1);
      node_edge_start.(u) <- e_start;
      node_arity.(u) <- arity;
      node_data_offset.(u) <- d_off;
      List.iteri
        (fun i (_, child_node) ->
          let child = emit_dfs path_mask child_node in
          let e = e_start + i in
          edge_target.(e) <- child;
          edge_blocked_mask.(e) <- 0;
          Float.Array.set edge_cond_prob e 0.0)
        actions;
      u
  in
  let _root_id = emit_dfs root_mask spec.root in
  {
    name = spec.name;
    deck_mask = spec.deck_mask;
    dead_pot = spec.dead_pot;
    big_blind = spec.big_blind;
    num_hands;
    cards_per_hand;
    hand_mask;
    hand_c1;
    hand_c2;
    hand_feasible_p0;
    hand_feasible_p1;
    range_p0 = Float.Array.of_list (Array.to_list r0);
    range_p1 = Float.Array.of_list (Array.to_list r1);
    deal_mass;
    num_nodes;
    num_decision_nodes;
    num_edges;
    max_depth;
    max_actions;
    max_leaf_stake = !max_leaf_stake_ref;
    total_infoset_actions;
    node_kind;
    node_edge_start;
    node_arity;
    node_data_offset;
    node_board_mask;
    node_deal_feasible;
    node_stake;
    node_table_id;
    edge_target;
    edge_blocked_mask;
    edge_cond_prob;
    showdown_tables;
  }

let create_workspace (a : t) : workspace =
  let levels = a.max_depth + 1 in
  let h_len = a.num_hands in
  let pool_len = levels * a.max_actions * h_len in
  let reach_len = levels * h_len in
  let scalars = Float.Array.make 4 0.0 in
  Float.Array.set scalars scalar_stake_scale 1.0;
  {
    cfv_pool = Float.Array.make pool_len 0.0;
    sigma = Float.Array.make pool_len 0.0;
    opp_cfv_reach = Float.Array.make reach_len 0.0;
    opp_behav_reach = Float.Array.make reach_len 0.0;
    blocker = Float.Array.make 52 0.0;
    bucket_blocker = Float.Array.make 52 0.0;
    reach_blocker = Float.Array.make (levels * 52) 0.0;
    reach_total = Float.Array.make levels 0.0;
    scalars;
  }

let persistent_payload_bytes (a : t) : int =
  (* regrets + strategy_sums, 8 bytes per IEEE-754 float *)
  2 * a.total_infoset_actions * 8

let workspace_payload_bytes (a : t) : int =
  let levels = a.max_depth + 1 in
  let h_len = a.num_hands in
  let pool_len = levels * a.max_actions * h_len in
  let reach_len = levels * h_len in
  ((2 * pool_len) + (2 * reach_len) + 52 + 52 + (levels * 52) + levels + 4) * 8
