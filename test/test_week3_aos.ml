(* test/test_week3_aos.ml *)

open Holdem_cfr

let check (label : string) (cond : bool) : unit =
  if not cond then failwith ("TEST FAILED: " ^ label)

let () =
  Printf.printf "Running Week 3 Baseline_aos equivalence & GC contrast (OCaml %s)...\n" Sys.ocaml_version;
  let spec =
    River_subgame.build_from_board_strings
      ~name:"aos_vs_soa_river"
      ~board:[ "Qs"; "Js"; "9d"; "5c"; "2s" ]
      River_subgame.medium_config
  in
  let arena = Arena.compile spec in
  let iters = 30 in

  (* 1. Reference Flat SoA CFR+ (Two_pass_linear, no pruning) *)
  let soa_cfr =
    Cfr_solver.create
      ~config:
        {
          Cfr_solver.rule = Cfr_solver.Cfr_plus;
          terminal_kernel = Terminal.Two_pass_linear;
          enable_pruning = false;
        }
      arena
  in
  let m0_soa = Gc.minor_words () in
  let t0_soa = Sys.time () in
  Cfr_solver.run soa_cfr ~iterations:iters;
  let dt_soa_ms = (Sys.time () -. t0_soa) *. 1000.0 in
  let alloc_soa = Gc.minor_words () -. m0_soa in
  let rep_soa =
    Best_response.compute arena ~strategy:(Cfr_solver.extract_average_strategy soa_cfr)
  in

  (* 2. Idiomatic AoS CFR+ (Linear_two_pass) *)
  let aos_lin = Baseline_aos.create ~mode:Baseline_aos.Linear_two_pass spec in
  let m0_aos = Gc.minor_words () in
  let t0_aos = Sys.time () in
  Baseline_aos.run aos_lin ~iterations:iters;
  let dt_aos_ms = (Sys.time () -. t0_aos) *. 1000.0 in
  let alloc_aos = Gc.minor_words () -. m0_aos in
  let ev_aos = Baseline_aos.eval_avg_strategy_ev_p0 aos_lin in

  let ev_diff = Float.abs (rep_soa.Best_response.ev_p0 -. ev_aos) in
  Printf.printf
    "  [Equivalence %d-iter] SoA EV=%.8f | AoS EV=%.8f | diff=%.3e\n"
    iters rep_soa.Best_response.ev_p0 ev_aos ev_diff;
  Printf.printf
    "  [Perf & GC Contrast] SoA(O(H)): %.1f ms (minor_words=%.0f) | AoS(O(H)): %.1f ms (minor_words=%.0f) | speedup=%.2fx\n"
    dt_soa_ms alloc_soa dt_aos_ms alloc_aos (dt_aos_ms /. Float.max 1e-6 dt_soa_ms);

  check "AoS Linear_two_pass matches SoA CFR+ EV (< 1e-9)" (ev_diff < 1e-9);
  check "AoS allocates substantial minor heap words (> 1e6)" (alloc_aos > 1e6);

  (* 3. Quick 2-iter sanity check for AoS Naive_n2 vs Linear_two_pass *)
  let aos_n2 = Baseline_aos.create ~mode:Baseline_aos.Naive_n2 spec in
  let aos_l2 = Baseline_aos.create ~mode:Baseline_aos.Linear_two_pass spec in
  Baseline_aos.run aos_n2 ~iterations:2;
  Baseline_aos.run aos_l2 ~iterations:2;
  let n2_diff =
    Float.abs
      (Baseline_aos.eval_avg_strategy_ev_p0 aos_n2
       -. Baseline_aos.eval_avg_strategy_ev_p0 aos_l2)
  in
  Printf.printf "  [AoS Naive_n2 vs Linear_two_pass 2-iter] EV diff=%.3e\n" n2_diff;
  check "AoS Naive_n2 matches Linear_two_pass (< 1e-11)" (n2_diff < 1e-11);
  print_endline "[PASS] Week 3 Baseline_aos equivalence & GC contrast verified."
