(* test/test_week2_turn.ml *)

open Holdem_cfr

let check (label : string) (cond : bool) : unit =
  if not cond then failwith ("TEST FAILED: " ^ label)

let measure_run (solver : Cfr_solver.t) ~(iters : int) =
  Cfr_solver.reset solver;
  Cfr_solver.run solver ~iterations:2;
  let m0 = Gc.minor_words () in
  let s0 = Gc.quick_stat () in
  Cfr_solver.run solver ~iterations:iters;
  let m1 = Gc.minor_words () in
  let s1 = Gc.quick_stat () in
  ( m1 -. m0,
    s1.Gc.major_words -. s0.Gc.major_words,
    s1.Gc.minor_collections - s0.Gc.minor_collections,
    s1.Gc.major_collections - s0.Gc.major_collections )

let test_polarized_range_zero_allocation () =
  let board = [ "Qs"; "Js"; "9d"; "5c" ] in
  let range_p0 =
    Range_parser.parse_for_board ~board
      "AA-66,AKs-A2s,KQs-K8s,QJs-Q8s,JTs-J8s,T9s-T8s,AKo-A9o,KQo-KTo,QJo-QTo"
  in
  let range_p1 =
    Range_parser.parse_for_board ~board
      "JJ-22,AQs-A2s,KQs-K9s,QJs-Q9s,JTs,T9s,AQo-A9o,KQo-KTo,QJo-QTo"
  in
  let spec =
    Turn_subgame.build_from_board_strings ~board ~range_p0 ~range_p1
      Turn_subgame.compact_config
  in
  (match Game_spec.validate spec with
  | Ok () -> ()
  | Error msg -> failwith ("Polarized Turn_subgame failed validation: " ^ msg));
  let active_p0, _ = Range_parser.stats range_p0 in
  let active_p1, _ = Range_parser.stats range_p1 in
  check "polarized Turn ranges are sparse" (active_p0 < 1128 && active_p1 < 1128);
  let arena = Arena.compile spec in
  check "polarized Turn hand count = 1128" (arena.Arena.num_hands = 1128);
  let solver = Cfr_solver.create ~config:Cfr_solver.default_config arena in
  let minor_short, major_short, minor_gc_short, major_gc_short =
    measure_run solver ~iters:2
  in
  let minor_long, major_long, minor_gc_long, major_gc_long =
    measure_run solver ~iters:12
  in
  let net_minor = minor_long -. minor_short in
  let net_major = major_long -. major_short in
  let net_minor_gc = minor_gc_long - minor_gc_short in
  let net_major_gc = major_gc_long - major_gc_short in
  check "polarized Turn steady-state traversal allocates no minor words"
    (Float.equal net_minor 0.0);
  check "polarized Turn steady-state traversal allocates no major words"
    (Float.equal net_major 0.0);
  check "polarized Turn steady-state traversal has no GC collections"
    (net_minor_gc = 0 && net_major_gc = 0);
  Printf.printf "  [Polarized Turn+River ranges] active=%d/%d, 0 minor words\n"
    active_p0 active_p1

let () =
  Printf.printf "Running Week 2 Turn+River two-street verification (OCaml %s)...\n" Sys.ocaml_version;
  test_polarized_range_zero_allocation ();
  let t0 = Sys.time () in
  let spec =
    Turn_subgame.build_from_board_strings
      ~board:[ "Qs"; "Js"; "9d"; "5c" ]
      Turn_subgame.compact_config
  in
  let dt_build_ms = (Sys.time () -. t0) *. 1000.0 in

  (* 1. Strict E01/E02/E03/E04 validation *)
  (match Game_spec.validate spec with
   | Ok () -> ()
   | Error msg -> failwith ("Turn_subgame failed Game_spec.validate: " ^ msg));

  let arena = Arena.compile spec in
  let persist_mb = Float.of_int (Arena.persistent_payload_bytes arena) /. (1024.0 *. 1024.0) in
  let ws_mb = Float.of_int (Arena.workspace_payload_bytes arena) /. (1024.0 *. 1024.0) in
  Printf.printf
    "  [Turn+River Build %.1f ms] H=%d tables=%d nodes=%d dec=%d depth=%d persist=%.2f MB ws=%.2f MB\n"
    dt_build_ms
    arena.Arena.num_hands
    (Array.length arena.Arena.showdown_tables)
    arena.Arena.num_nodes
    arena.Arena.num_decision_nodes
    arena.Arena.max_depth
    persist_mb
    ws_mb;
  check "H = C(48,2) = 1128" (arena.Arena.num_hands = 1128);
  check "48 showdown tables" (Array.length arena.Arena.showdown_tables = 48);

  (* 2. SIL-DCFR+ + FRB-1P + Pruning convergence across 48-way Chance nodes *)
  let solver = Cfr_solver.create ~config:Cfr_solver.default_config arena in
  let t1 = Sys.time () in
  Cfr_solver.run solver ~iterations:40;
  let dt_solve_ms = (Sys.time () -. t1) *. 1000.0 in
  let rep =
    Best_response.compute
      ~kernel:Terminal.Frb_one_pass
      arena
      ~strategy:(Cfr_solver.extract_average_strategy solver)
  in
  Printf.printf
    "  [Turn+River 40-iter %.1f ms] EV_P0=%.4f chips | Exploitability=%.2f mbb/hand\n"
    dt_solve_ms rep.Best_response.ev_p0 rep.Best_response.exploitability_mbb;
  check "Turn+River converges (< 150 mbb/hand at 40 iters)" (rep.Best_response.exploitability_mbb < 150.0);

  (* 3. Zero-allocation check across multi-street Chance traversal *)
  let min_s, maj_s, mc_s, mjc_s = measure_run solver ~iters:2 in
  let min_l, maj_l, mc_l, mjc_l = measure_run solver ~iters:12 in
  let net_minor = min_l -. min_s in
  let net_major = maj_l -. maj_s in
  let net_mc = mc_l - mc_s in
  let net_mjc = mjc_l - mjc_s in
  Printf.printf
    "  [GC Turn+River 10-iter delta] net_minor=%.1f net_major=%.1f minor_gc=%d major_gc=%d\n"
    net_minor net_major net_mc net_mjc;
  check "Turn+River net_minor = 0.0" (Float.equal net_minor 0.0);
  check "Turn+River net_major = 0.0" (Float.equal net_major 0.0);
  check "Turn+River minor_gc = 0" (net_mc = 0);
  check "Turn+River major_gc = 0" (net_mjc = 0);
  print_endline "[PASS] Week 2 Turn+River two-street subgame & multi-street zero-alloc verified."
