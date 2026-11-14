(* test/test_week2_river.ml *)

open Holdem_cfr

let check (label : string) (cond : bool) : unit =
  if not cond then failwith ("TEST FAILED: " ^ label)

(* 1. H = 1,081 Differential test: Naive O(H^2) vs Two_pass_linear vs Frb_one_pass
      across 5 distinct River board textures (dry, monotone flush, paired, 4-straight, board-plays) *)
let test_river_1081_terminal_differential () =
  let boards =
    [
      ("dry_rainbow", [ "As"; "Kd"; "8c"; "4h"; "2s" ]);
      ("monotone_flush", [ "Qs"; "Js"; "9s"; "5s"; "2d" ]);
      ("paired_fullhouse", [ "Kc"; "Kd"; "Kh"; "7s"; "7d" ]);
      ("four_straight", [ "9c"; "8d"; "7h"; "6s"; "2c" ]);
      ("board_plays_royal", [ "As"; "Ks"; "Qs"; "Js"; "Ts" ]);
    ]
  in
  let rng = Random.State.make [| 1337 |] in
  List.iter
    (fun (b_name, b_cards) ->
      let spec =
        River_subgame.build_from_board_strings
          ~name:b_name
          ~board:b_cards
          River_subgame.medium_config
      in
      let a = Arena.compile spec in
      check (b_name ^ " H = 1081") (a.Arena.num_hands = 1081);
      (* Locate first Fold and first Showdown node in compiled Arena *)
      let fold_id = ref (-1) in
      let sd_id = ref (-1) in
      for u = 0 to a.Arena.num_nodes - 1 do
        let k = a.Arena.node_kind.(u) in
        if !fold_id < 0 && (k = Arena.kind_fold_p0 || k = Arena.kind_fold_p1) then
          fold_id := u;
        if !sd_id < 0 && k = Arena.kind_showdown then sd_id := u
      done;
      check (b_name ^ " found fold & showdown") (!fold_id >= 0 && !sd_id >= 0);
      let ws_n2 = Arena.create_workspace a in
      let ws_2p = Arena.create_workspace a in
      let ws_frb = Arena.create_workspace a in
      Float.Array.set ws_n2.Arena.scalars Arena.scalar_stake_scale 1.0;
      Float.Array.set ws_2p.Arena.scalars Arena.scalar_stake_scale 1.0;
      Float.Array.set ws_frb.Arena.scalars Arena.scalar_stake_scale 1.0;
      (* Normalized random polarized range (50% zero, sum = 1.0) *)
      let raw =
        Array.init 1081 (fun _ ->
          if Random.State.float rng 1.0 < 0.5 then 0.0 else Random.State.float rng 1.0)
      in
      let total = Array.fold_left ( +. ) 0.0 raw in
      for h = 0 to 1080 do
        let w = raw.(h) /. total in
        Float.Array.set ws_n2.Arena.opp_cfv_reach h w;
        Float.Array.set ws_2p.Arena.opp_cfv_reach h w;
        Float.Array.set ws_frb.Arena.opp_cfv_reach h w
      done;
      Terminal.preaggregate_blockers a ws_frb ~reach_lvl:0;
      (* Fold diff *)
      Terminal.eval_fold ~kernel:Terminal.Naive_pairwise_n2 a ws_n2 ~traverser:0 ~node_id:!fold_id ~reach_lvl:0 ~out_off:0;
      Terminal.eval_fold ~kernel:Terminal.Two_pass_linear a ws_2p ~traverser:0 ~node_id:!fold_id ~reach_lvl:0 ~out_off:0;
      Terminal.eval_fold ~kernel:Terminal.Frb_one_pass a ws_frb ~traverser:0 ~node_id:!fold_id ~reach_lvl:0 ~out_off:0;
      let max_f_2p = ref 0.0 and max_f_frb = ref 0.0 in
      for h = 0 to 1080 do
        let v0 = Float.Array.get ws_n2.Arena.cfv_pool h in
        let d2 = Float.abs (Float.Array.get ws_2p.Arena.cfv_pool h -. v0) in
        let df = Float.abs (Float.Array.get ws_frb.Arena.cfv_pool h -. v0) in
        if d2 > !max_f_2p then max_f_2p := d2;
        if df > !max_f_frb then max_f_frb := df
      done;
      (* Showdown diff *)
      Terminal.eval_showdown ~kernel:Terminal.Naive_pairwise_n2 a ws_n2 ~node_id:!sd_id ~reach_lvl:0 ~out_off:0;
      Terminal.eval_showdown ~kernel:Terminal.Two_pass_linear a ws_2p ~node_id:!sd_id ~reach_lvl:0 ~out_off:0;
      Terminal.eval_showdown ~kernel:Terminal.Frb_one_pass a ws_frb ~node_id:!sd_id ~reach_lvl:0 ~out_off:0;
      let max_s_2p = ref 0.0 and max_s_frb = ref 0.0 in
      for h = 0 to 1080 do
        let v0 = Float.Array.get ws_n2.Arena.cfv_pool h in
        let d2 = Float.abs (Float.Array.get ws_2p.Arena.cfv_pool h -. v0) in
        let df = Float.abs (Float.Array.get ws_frb.Arena.cfv_pool h -. v0) in
        if d2 > !max_s_2p then max_s_2p := d2;
        if df > !max_s_frb then max_s_frb := df
      done;
      Printf.printf
        "  [River 1081 %-18s buckets=%3d] fold_err(2p=%.2e frb=%.2e) sd_err(2p=%.2e frb=%.2e)\n"
        b_name
        a.Arena.showdown_tables.(0).Arena.num_buckets
        !max_f_2p !max_f_frb !max_s_2p !max_s_frb;
      check (b_name ^ " fold 2p < 1e-12") (!max_f_2p < 1e-12);
      check (b_name ^ " fold frb < 1e-12") (!max_f_frb < 1e-12);
      check (b_name ^ " showdown 2p < 1e-12") (!max_s_2p < 1e-12);
      check (b_name ^ " showdown frb < 1e-12") (!max_s_frb < 1e-12))
    boards

(* 2. Property Check: Board Suit-Isomorphism Permutation Invariance *)
let test_suit_isomorphism_invariance () =
  let b1 = [ "Qs"; "Js"; "9d"; "5c"; "2s" ] in
  (* Cyclic suit permutation: c->d, d->h, h->s, s->c *)
  let b2 = [ "Qc"; "Jc"; "9h"; "5d"; "2c" ] in
  let a1 = Arena.compile (River_subgame.build_from_board_strings ~board:b1 River_subgame.medium_config) in
  let a2 = Arena.compile (River_subgame.build_from_board_strings ~board:b2 River_subgame.medium_config) in
  let s1 = Cfr_solver.create ~config:Cfr_solver.default_config a1 in
  let s2 = Cfr_solver.create ~config:Cfr_solver.default_config a2 in
  Cfr_solver.run s1 ~iterations:100;
  Cfr_solver.run s2 ~iterations:100;
  let rep1 = Best_response.compute ~kernel:Terminal.Frb_one_pass a1 ~strategy:(Cfr_solver.extract_average_strategy s1) in
  let rep2 = Best_response.compute ~kernel:Terminal.Frb_one_pass a2 ~strategy:(Cfr_solver.extract_average_strategy s2) in
  let ev_diff = Float.abs (rep1.Best_response.ev_p0 -. rep2.Best_response.ev_p0) in
  let expl_diff =
    Float.abs (rep1.Best_response.exploitability_mbb -. rep2.Best_response.exploitability_mbb)
  in
  Printf.printf
    "  [Suit Isomorphism 100-iter] ev_diff=%.3e expl_mbb_diff=%.3e\n"
    ev_diff expl_diff;
  check "suit isomorphism EV invariant" (ev_diff < 1e-8);
  check "suit isomorphism exploitability invariant" (expl_diff < 1e-5)

(* 3. Hold'em River Convergence (CFR+ vs SIL-DCFR+) & H=1081 Zero-Allocation Check *)
let measure_run (solver : Cfr_solver.t) ~(iters : int) =
  Cfr_solver.reset solver;
  Cfr_solver.run solver ~iterations:5;
  let m0 = Gc.minor_words () in
  let s0 = Gc.quick_stat () in
  Cfr_solver.run solver ~iterations:iters;
  let m1 = Gc.minor_words () in
  let s1 = Gc.quick_stat () in
  ( m1 -. m0,
    s1.Gc.major_words -. s0.Gc.major_words,
    s1.Gc.minor_collections - s0.Gc.minor_collections,
    s1.Gc.major_collections - s0.Gc.major_collections )

let test_river_convergence_and_gc () =
  let spec =
    River_subgame.build_from_board_strings
      ~board:[ "Qs"; "Js"; "9d"; "5c"; "2s" ]
      River_subgame.medium_config
  in
  let a = Arena.compile spec in
  let s_cfr =
    Cfr_solver.create
      ~config:
        {
          Cfr_solver.rule = Cfr_solver.Cfr_plus;
          terminal_kernel = Terminal.Two_pass_linear;
          enable_pruning = false;
        }
      a
  in
  let s_sil = Cfr_solver.create ~config:Cfr_solver.default_config a in
  let iters = 300 in
  let t0 = Sys.time () in
  Cfr_solver.run s_cfr ~iterations:iters;
  let dt_cfr = (Sys.time () -. t0) *. 1000.0 in
  let t1 = Sys.time () in
  Cfr_solver.run s_sil ~iterations:iters;
  let dt_sil = (Sys.time () -. t1) *. 1000.0 in
  let rep_cfr = Best_response.compute a ~strategy:(Cfr_solver.extract_average_strategy s_cfr) in
  let rep_sil =
    Best_response.compute
      ~kernel:Terminal.Frb_one_pass
      a
      ~strategy:(Cfr_solver.extract_average_strategy s_sil)
  in
  Printf.printf
    "  [River medium %d-iter (%d dec nodes)] CFR+: %.2f mbb/h (%.1f ms) | SIL+FRB+Prune: %.2f mbb/h (%.1f ms)\n"
    iters
    a.Arena.num_decision_nodes
    rep_cfr.Best_response.exploitability_mbb
    dt_cfr
    rep_sil.Best_response.exploitability_mbb
    dt_sil;
  check "River CFR+ converges (< 20 mbb/h at 300 iters)" (rep_cfr.Best_response.exploitability_mbb < 20.0);
  check "River SIL-DCFR+ converges (< 10 mbb/h at 300 iters)" (rep_sil.Best_response.exploitability_mbb < 10.0);

  let min_s, maj_s, mc_s, mjc_s = measure_run s_sil ~iters:10 in
  let min_l, maj_l, mc_l, mjc_l = measure_run s_sil ~iters:60 in
  let net_minor = min_l -. min_s in
  let net_major = maj_l -. maj_s in
  let net_mc = mc_l - mc_s in
  let net_mjc = mjc_l - mjc_s in
  Printf.printf
    "  [GC River 1081 50-iter delta] net_minor=%.1f net_major=%.1f minor_gc=%d major_gc=%d\n"
    net_minor net_major net_mc net_mjc;
  check "River net_minor = 0.0" (Float.equal net_minor 0.0);
  check "River net_major = 0.0" (Float.equal net_major 0.0);
  check "River minor_gc = 0" (net_mc = 0);
  check "River major_gc = 0" (net_mjc = 0)

(* 4. Deep-Stack Tree Cache-Footprint Sizing Check (Week 3 LLC experiment target) *)
let test_deep_stack_cache_sizing () =
  let spec =
    River_subgame.build_from_board_strings
      ~name:"deep_stack_river"
      ~board:[ "Qs"; "Js"; "9d"; "5c"; "2s" ]
      River_subgame.deep_stack_config
  in
  let a = Arena.compile spec in
  let persist_mb = Float.of_int (Arena.persistent_payload_bytes a) /. (1024.0 *. 1024.0) in
  let ws_mb = Float.of_int (Arena.workspace_payload_bytes a) /. (1024.0 *. 1024.0) in
  Printf.printf
    "  [Deep-Stack Sizing] nodes=%d dec_nodes=%d max_depth=%d persist=%.2f MB ws=%.2f MB\n"
    a.Arena.num_nodes
    a.Arena.num_decision_nodes
    a.Arena.max_depth
    persist_mb
    ws_mb;
  check "deep_stack has >= 300 decision nodes" (a.Arena.num_decision_nodes >= 300);
  check "deep_stack persistent state > 15 MB (exceeds L2/L3)" (persist_mb > 15.0)

let () =
  Printf.printf "Running Week 2 Hold'em River subgame verification (OCaml %s)...\n" Sys.ocaml_version;
  test_river_1081_terminal_differential ();
  test_suit_isomorphism_invariance ();
  test_river_convergence_and_gc ();
  test_deep_stack_cache_sizing ();
  print_endline "[PASS] Week 2 River subgame differential, isomorphism, convergence & sizing verified."
