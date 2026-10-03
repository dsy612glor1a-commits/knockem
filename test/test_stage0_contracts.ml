(* test/test_stage0_contracts.ml *)

open Holdem_cfr

let checks_run = ref 0
let checks_failed = ref 0

let check (label : string) (cond : bool) : unit =
  incr checks_run;
  if not cond then begin
    incr checks_failed;
    Printf.eprintf "FAIL: %s\n%!" label
  end

(* Basic Kuhn poker contract sanity + E07 node_deal_feasible + E21 max_leaf_stake *)
let test_kuhn_valid_and_compiled () =
  let dom3 = Game_spec.make_one_card_domain [| 0; 1; 2 |] in
  let r = [| 1.0; 1.0; 1.0 |] in
  let sd_specs =
    [| { Game_spec.blocked_mask = 0; hand_ranks = [| 0; 1; 2 |] } |]
  in
  let p1_after_bet =
    Game_spec.Decision
      {
        player = Game_spec.P1;
        actions =
          [
            ("fold", Game_spec.Fold { folder = Game_spec.P1; commit_p0 = 2.0; commit_p1 = 1.0 });
            ("call", Game_spec.Showdown { table_id = 0; commit = 2.0 });
          ];
      }
  in
  let p0_after_check_bet =
    Game_spec.Decision
      {
        player = Game_spec.P0;
        actions =
          [
            ("fold", Game_spec.Fold { folder = Game_spec.P0; commit_p0 = 1.0; commit_p1 = 2.0 });
            ("call", Game_spec.Showdown { table_id = 0; commit = 2.0 });
          ];
      }
  in
  let root =
    Game_spec.Decision
      {
        player = Game_spec.P0;
        actions =
          [
            ( "check",
              Game_spec.Decision
                {
                  player = Game_spec.P1;
                  actions =
                    [
                      ("check", Game_spec.Showdown { table_id = 0; commit = 1.0 });
                      ("bet", p0_after_check_bet);
                    ];
                } );
            ("bet", p1_after_bet);
          ];
      }
  in
  let spec : Game_spec.t =
    {
      Game_spec.name = "kuhn_stage0";
      deck_mask = 0b111;
      dead_pot = 2.0;
      initial_commit_p0 = 1.0;
      initial_commit_p1 = 1.0;
      big_blind = 1.0;
      root_blocked_mask = 0;
      domain = dom3;
      initial_range_p0 = r;
      initial_range_p1 = r;
      showdown_specs = sd_specs;
      root;
    }
  in
  check "Kuhn spec validates" (Result.is_ok (Game_spec.validate spec));
  let a = Arena.compile spec in
  check "Kuhn max_leaf_stake = 3.0" (Float.abs (a.Arena.max_leaf_stake -. 3.0) < 1e-12);
  check "Kuhn root node_deal_feasible" a.Arena.node_deal_feasible.(0);
  let sd_node = Game_spec.Showdown { table_id = 0; commit = 2.0 } in
  check
    "terminal_payoff_p0 win = +3.0"
    (Float.abs (Game_spec.terminal_payoff_p0 ~dead_pot:2.0 ~cmp:1 sd_node -. 3.0) < 1e-12);
  check
    "terminal_payoff_p0 lose = -3.0"
    (Float.abs (Game_spec.terminal_payoff_p0 ~dead_pot:2.0 ~cmp:(-1) sd_node -. (-3.0)) < 1e-12);
  check
    "terminal_payoff_p0 tie = 0.0"
    (Float.abs (Game_spec.terminal_payoff_p0 ~dead_pot:2.0 ~cmp:0 sd_node) < 1e-12)

(* E01: union_mask = rem_deck is NOT sufficient when k = 2 and C(4,2) = 6 != 2 *)
let test_incomplete_2card_chance_rejected () =
  let dom4 = Game_spec.make_one_card_domain [| 0; 1; 2; 3 |] in
  let r = [| 1.0; 1.0; 1.0; 1.0 |] in
  let b01 = (1 lsl 0) lor (1 lsl 1) in
  let b23 = (1 lsl 2) lor (1 lsl 3) in
  let sd_specs =
    [|
      { Game_spec.blocked_mask = b01; hand_ranks = [| 0; 1; 2; 3 |] };
      { Game_spec.blocked_mask = b23; hand_ranks = [| 0; 1; 2; 3 |] };
    |]
  in
  let bad_2card_spec : Game_spec.t =
    {
      Game_spec.name = "incomplete_k2_chance";
      deck_mask = 0b1111;
      dead_pot = 0.0;
      initial_commit_p0 = 1.0;
      initial_commit_p1 = 1.0;
      big_blind = 1.0;
      root_blocked_mask = 0;
      domain = dom4;
      initial_range_p0 = r;
      initial_range_p1 = r;
      showdown_specs = sd_specs;
      root =
        Game_spec.Chance
          [
            {
              Game_spec.label = "01";
              blocked_mask = b01;
              cond_prob = 1.0;
              next = Game_spec.Showdown { table_id = 0; commit = 1.0 };
            };
            {
              Game_spec.label = "23";
              blocked_mask = b23;
              cond_prob = 1.0;
              next = Game_spec.Showdown { table_id = 1; commit = 1.0 };
            };
          ];
    }
  in
  check "E01 k=2 incomplete branches {{0,1},{2,3}} rejected" (Result.is_error (Game_spec.validate bad_2card_spec))

(* E21: dead_pot / 2 + commit overflow must be rejected *)
let test_stake_overflow_rejected () =
  let dom2 = Game_spec.make_one_card_domain [| 0; 1 |] in
  let overflow_stake_spec : Game_spec.t =
    {
      Game_spec.name = "stake_overflow";
      deck_mask = 0b11;
      dead_pot = 1e308;
      initial_commit_p0 = 0.0;
      initial_commit_p1 = 0.0;
      big_blind = 1.0;
      root_blocked_mask = 0;
      domain = dom2;
      initial_range_p0 = [| 1.0; 1.0 |];
      initial_range_p1 = [| 1.0; 1.0 |];
      showdown_specs = [| { Game_spec.blocked_mask = 0; hand_ranks = [| 0; 1 |] } |];
      root = Game_spec.Showdown { table_id = 0; commit = 1.5e308 };
    }
  in
  check "E21 leaf stake overflow rejected" (Result.is_error (Game_spec.validate overflow_stake_spec))

(* E08: Dynamic Ownership Debug Traversal verifying zero parent/sibling buffer aliasing
   across multi-round Decision + Chance trees where reach_lvl diverges from depth. *)
let run_debug_ownership_traversal (a : Arena.t) ~(traverser : int) : int =
  let levels = a.Arena.max_depth + 1 in
  let max_a = a.Arena.max_actions in
  let cfv_owner = Array.make (levels * max_a) None in
  let sigma_owner = Array.make levels None in
  let reach_owner = Array.make levels None in
  let blocker_owner = ref None in
  let visited_nodes = ref 0 in
  let cfv_idx d s = (d * max_a) + s in

  let acquire arr idx tag =
    check ("E08 acquire conflict: " ^ tag) (Option.is_none arr.(idx));
    arr.(idx) <- Some tag
  in
  let verify_live arr idx tag =
    check ("E08 live ownership violated: " ^ tag) (arr.(idx) = Some tag)
  in
  let release arr idx tag =
    check ("E08 release mismatch: " ^ tag) (arr.(idx) = Some tag);
    arr.(idx) <- None
  in

  let rec dfs ~u ~depth ~reach_lvl ~out_slot ~out_tag =
    incr visited_nodes;
    verify_live cfv_owner (cfv_idx depth out_slot) out_tag;
    check "E08 reach_lvl live" (Option.is_some reach_owner.(reach_lvl));
    let kind = a.Arena.node_kind.(u) in
    if kind = Arena.kind_fold_p0 || kind = Arena.kind_fold_p1 || kind = Arena.kind_showdown then begin
      check "E08 blocker exclusive" (Option.is_none !blocker_owner);
      blocker_owner := Some u;
      (* Simulate leaf write into (depth, out_slot) *)
      verify_live cfv_owner (cfv_idx depth out_slot) out_tag;
      blocker_owner := None
    end
    else if kind = Arena.kind_chance then begin
      let e_start = a.Arena.node_edge_start.(u) in
      let arity = a.Arena.node_arity.(u) in
      for i = 0 to arity - 1 do
        let child = a.Arena.edge_target.(e_start + i) in
        let r_tag = Printf.sprintf "chance_r_%d_%d" u i in
        let c_tag = Printf.sprintf "chance_c_%d_%d" u i in
        acquire reach_owner (reach_lvl + 1) r_tag;
        acquire cfv_owner (cfv_idx (depth + 1) 0) c_tag;
        dfs ~u:child ~depth:(depth + 1) ~reach_lvl:(reach_lvl + 1) ~out_slot:0 ~out_tag:c_tag;
        (* Verify parent output & parent reach survived child traversal *)
        verify_live cfv_owner (cfv_idx depth out_slot) out_tag;
        check "E08 parent reach survived" (Option.is_some reach_owner.(reach_lvl));
        release cfv_owner (cfv_idx (depth + 1) 0) c_tag;
        release reach_owner (reach_lvl + 1) r_tag
      done
    end
    else begin
      let actor = if kind = Arena.kind_decision_p0 then 0 else 1 in
      let e_start = a.Arena.node_edge_start.(u) in
      let arity = a.Arena.node_arity.(u) in
      let s_tag = Printf.sprintf "sigma_%d_d%d" u depth in
      acquire sigma_owner depth s_tag;
      if actor = traverser then begin
        (* Traverser: keep all sibling cfv slots (depth+1, 0..arity-1) simultaneously live *)
        let child_tags = Array.init arity (fun i -> Printf.sprintf "trav_c_%d_%d" u i) in
        for i = 0 to arity - 1 do
          let child = a.Arena.edge_target.(e_start + i) in
          acquire cfv_owner (cfv_idx (depth + 1) i) child_tags.(i);
          dfs ~u:child ~depth:(depth + 1) ~reach_lvl ~out_slot:i ~out_tag:child_tags.(i);
          (* Verify all prior sibling slots AND parent sigma AND parent reach stayed intact *)
          for prev = 0 to i do
            verify_live cfv_owner (cfv_idx (depth + 1) prev) child_tags.(prev)
          done;
          verify_live sigma_owner depth s_tag;
          verify_live cfv_owner (cfv_idx depth out_slot) out_tag;
          check "E08 traverser reach intact" (Option.is_some reach_owner.(reach_lvl))
        done;
        (* Consume all sibling slots to write parent out_slot, then release *)
        for i = 0 to arity - 1 do
          release cfv_owner (cfv_idx (depth + 1) i) child_tags.(i)
        done
      end
      else begin
        (* Opponent: reuse (depth+1, 0) and (reach_lvl+1) across branches *)
        for i = 0 to arity - 1 do
          let child = a.Arena.edge_target.(e_start + i) in
          let r_tag = Printf.sprintf "opp_r_%d_%d" u i in
          let c_tag = Printf.sprintf "opp_c_%d_%d" u i in
          acquire reach_owner (reach_lvl + 1) r_tag;
          acquire cfv_owner (cfv_idx (depth + 1) 0) c_tag;
          dfs ~u:child ~depth:(depth + 1) ~reach_lvl:(reach_lvl + 1) ~out_slot:0 ~out_tag:c_tag;
          verify_live sigma_owner depth s_tag;
          verify_live cfv_owner (cfv_idx depth out_slot) out_tag;
          check "E08 opp parent reach intact" (Option.is_some reach_owner.(reach_lvl));
          release cfv_owner (cfv_idx (depth + 1) 0) c_tag;
          release reach_owner (reach_lvl + 1) r_tag
        done
      end;
      release sigma_owner depth s_tag
    end
  in
  acquire reach_owner 0 "root_reach";
  acquire cfv_owner (cfv_idx 0 0) "root_cfv";
  dfs ~u:0 ~depth:0 ~reach_lvl:0 ~out_slot:0 ~out_tag:"root_cfv";
  release cfv_owner (cfv_idx 0 0) "root_cfv";
  release reach_owner 0 "root_reach";
  Array.iter (fun x -> check "E08 leaked cfv" (Option.is_none x)) cfv_owner;
  Array.iter (fun x -> check "E08 leaked sigma" (Option.is_none x)) sigma_owner;
  Array.iter (fun x -> check "E08 leaked reach" (Option.is_none x)) reach_owner;
  !visited_nodes

let test_e08_debug_ownership_multi_round () =
  (* 6-card 2-round Leduc-like tree: Dec(P0) -> Dec(P1) -> Chance(6 cards) -> Dec(P0) -> Dec(P1) -> Leaves *)
  let dom6 = Game_spec.make_one_card_domain [| 0; 1; 2; 3; 4; 5 |] in
  let u6 = Array.make 6 1.0 in
  let sd6 =
    Array.init 6 (fun c ->
      { Game_spec.blocked_mask = 1 lsl c; hand_ranks = [| 0; 0; 1; 1; 2; 2 |] })
  in
  let r2_sub c =
    Game_spec.Decision
      {
        player = Game_spec.P0;
        actions =
          [
            ("check", Game_spec.Showdown { table_id = c; commit = 2.0 });
            ( "bet",
              Game_spec.Decision
                {
                  player = Game_spec.P1;
                  actions =
                    [
                      ("fold", Game_spec.Fold { folder = Game_spec.P1; commit_p0 = 4.0; commit_p1 = 2.0 });
                      ("call", Game_spec.Showdown { table_id = c; commit = 4.0 });
                    ];
                } );
          ];
      }
  in
  let chance_flop =
    Game_spec.Chance
      (List.init 6 (fun c ->
         {
           Game_spec.label = Printf.sprintf "f%d" c;
           blocked_mask = 1 lsl c;
           cond_prob = 0.25;
           next = r2_sub c;
         }))
  in
  let root =
    Game_spec.Decision
      {
        player = Game_spec.P0;
        actions =
          [
            ("check", chance_flop);
            ( "bet",
              Game_spec.Decision
                {
                  player = Game_spec.P1;
                  actions =
                    [
                      ("fold", Game_spec.Fold { folder = Game_spec.P1; commit_p0 = 2.0; commit_p1 = 1.0 });
                      ("call", chance_flop);
                    ];
                } );
          ];
      }
  in
  let spec : Game_spec.t =
    {
      Game_spec.name = "e08_leduc_ownership";
      deck_mask = (1 lsl 6) - 1;
      dead_pot = 0.0;
      initial_commit_p0 = 1.0;
      initial_commit_p1 = 1.0;
      big_blind = 2.0;
      root_blocked_mask = 0;
      domain = dom6;
      initial_range_p0 = u6;
      initial_range_p1 = u6;
      showdown_specs = sd6;
      root;
    }
  in
  let a = Arena.compile spec in
  let v0 = run_debug_ownership_traversal a ~traverser:0 in
  let v1 = run_debug_ownership_traversal a ~traverser:1 in
  check "E08 P0 visited all nodes" (v0 = a.Arena.num_nodes);
  check "E08 P1 visited all nodes" (v1 = a.Arena.num_nodes)

let () =
  test_kuhn_valid_and_compiled ();
  test_incomplete_2card_chance_rejected ();
  test_stake_overflow_rejected ();
  test_e08_debug_ownership_multi_round ();
  if !checks_failed > 0 then begin
    Printf.eprintf "Stage 0 contracts FAILED: %d/%d checks failed.\n%!" !checks_failed !checks_run;
    exit 1
  end
  else
    Printf.printf "Stage 0 contracts PASSED: %d checks.\n%!" !checks_run
