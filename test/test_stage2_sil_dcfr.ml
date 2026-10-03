(* test/test_stage2_sil_dcfr.ml *)

open Holdem_cfr

let check (label : string) (cond : bool) : unit =
  if not cond then failwith ("TEST FAILED: " ^ label)

let max_abs_diff (a : Float.Array.t) (b : Float.Array.t) : float =
  let n = Float.Array.length a in
  check "length match" (n = Float.Array.length b);
  let mx = ref 0.0 in
  for i = 0 to n - 1 do
    let d = Float.abs (Float.Array.get a i -. Float.Array.get b i) in
    if d > !mx then mx := d
  done;
  !mx

let test_per_iter_differential ~(game_name : string) (a : Arena.t) ~(checkpoints : int list) =
  let alpha = 1.5 in
  let gamma = 2.0 in
  let std_cfg =
    {
      Cfr_solver.rule = Cfr_solver.Standard_dcfr_plus { alpha; gamma };
      terminal_kernel = Terminal.Two_pass_linear;
      enable_pruning = false;
    }
  in
  let sil_cfg =
    {
      Cfr_solver.rule = Cfr_solver.Sil_dcfr_plus { alpha; gamma };
      terminal_kernel = Terminal.Two_pass_linear;
      enable_pruning = false;
    }
  in
  let s_std = Cfr_solver.create ~config:std_cfg a in
  let s_sil = Cfr_solver.create ~config:sil_cfg a in
  let cur = ref 0 in
  List.iter
    (fun target ->
      let delta = target - !cur in
      Cfr_solver.run s_std ~iterations:delta;
      Cfr_solver.run s_sil ~iterations:delta;
      cur := target;
      let p_std = Cfr_solver.extract_average_strategy s_std in
      let p_sil = Cfr_solver.extract_average_strategy s_sil in
      let strat_diff = max_abs_diff p_std p_sil in
      let r_std = Best_response.compute a ~strategy:p_std in
      let r_sil = Best_response.compute a ~strategy:p_sil in
      let ev_diff = Float.abs (r_std.ev_p0 -. r_sil.ev_p0) in
      let expl_diff = Float.abs (r_std.exploitability_chips -. r_sil.exploitability_chips) in
      Printf.printf
        "  [%s iter=%d] max_strat_diff=%.3e ev_diff=%.3e expl_diff=%.3e (sil_expl=%.3e)\n"
        game_name target strat_diff ev_diff expl_diff r_sil.exploitability_chips;
      check
        (Printf.sprintf "%s iter=%d ev_diff < 1e-3" game_name target)
        (ev_diff < 1e-3);
      check
        (Printf.sprintf "%s iter=%d expl_diff < 1e-3" game_name target)
        (expl_diff < 1e-3))
    checkpoints

let measure_run (solver : Cfr_solver.t) ~(iters : int) =
  Cfr_solver.reset solver;
  Cfr_solver.run solver ~iterations:10; (* Warm-up *)
  let m0 = Gc.minor_words () in
  let s0 = Gc.quick_stat () in
  Cfr_solver.run solver ~iterations:iters;
  let m1 = Gc.minor_words () in
  let s1 = Gc.quick_stat () in
  ( m1 -. m0,
    s1.Gc.major_words -. s0.Gc.major_words,
    s1.Gc.minor_collections - s0.Gc.minor_collections,
    s1.Gc.major_collections - s0.Gc.major_collections )

let test_zero_allocation_sil () =
  let a = Arena.compile (Games_toy.leduc ()) in
  let cfg =
    {
      Cfr_solver.rule = Cfr_solver.Sil_dcfr_plus { alpha = 1.5; gamma = 2.0 };
      terminal_kernel = Terminal.Two_pass_linear;
      enable_pruning = false;
    }
  in
  let solver = Cfr_solver.create ~config:cfg a in
  let min_short, maj_short, mc_short, mjc_short = measure_run solver ~iters:100 in
  let min_long, maj_long, mc_long, mjc_long = measure_run solver ~iters:1_100 in
  let net_minor = min_long -. min_short in
  let net_major = maj_long -. maj_short in
  let net_mc = mc_long - mc_short in
  let net_mjc = mjc_long - mjc_short in
  Printf.printf
    "  [GC Leduc/Sil_dcfr_plus 1000-iter delta] net_minor=%.1f net_major=%.1f minor_gc=%d major_gc=%d\n"
    net_minor net_major net_mc net_mjc;
  check "Sil_dcfr_plus net_minor_words = 0.0" (Float.equal net_minor 0.0);
  check "Sil_dcfr_plus net_major_words = 0.0" (Float.equal net_major 0.0);
  check "Sil_dcfr_plus net_minor_collections = 0" (net_mc = 0);
  check "Sil_dcfr_plus net_major_collections = 0" (net_mjc = 0)

let () =
  Printf.printf "Running Stage 2 SIL-DCFR+ differential verification (OCaml %s)...\n" Sys.ocaml_version;
  test_per_iter_differential
    ~game_name:"Kuhn"
    (Arena.compile (Games_toy.kuhn ()))
    ~checkpoints:[ 1; 2; 5; 10; 50; 200; 1_000; 5_000 ];
  test_per_iter_differential
    ~game_name:"Leduc"
    (Arena.compile (Games_toy.leduc ()))
    ~checkpoints:[ 1; 2; 5; 10; 50; 200; 1_000 ];
  test_zero_allocation_sil ();
  print_endline "[PASS] Stage 2 SIL-DCFR+ differential & zero-allocation verified."
