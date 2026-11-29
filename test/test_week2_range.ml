(* test/test_week2_range.ml *)

open Holdem_cfr

let check (label : string) (cond : bool) : unit =
  if not cond then failwith ("TEST FAILED: " ^ label)

let approx ~eps a b = Float.abs (a -. b) <= eps

let () =
  Printf.printf "Running Week 2 Range_parser & Polarized River spot test...\n";
  let board = [ "Qs"; "Js"; "9d"; "5c"; "2s" ] in

  (* 1. Exact board-blocker-aware combo counts *)
  let c_aa, w_aa = Range_parser.stats (Range_parser.parse_for_board ~board "AA") in
  let c_qq, _ = Range_parser.stats (Range_parser.parse_for_board ~board "QQ") in
  let c_jj_plus, _ = Range_parser.stats (Range_parser.parse_for_board ~board "JJ+") in
  let c_aqs_ats, _ = Range_parser.stats (Range_parser.parse_for_board ~board "AQs-ATs") in
  let c_override, w_override =
    Range_parser.stats (Range_parser.parse_for_board ~board "AA,AsAd:0.5")
  in
  let c_blocked_exact, _ = Range_parser.stats (Range_parser.parse_for_board ~board "AsQs") in

  check "AA = 6 combos" (c_aa = 6 && approx ~eps:1e-12 w_aa 6.0);
  check "QQ = 3 combos (Qs blocked)" (c_qq = 3);
  check "JJ+ = 18 combos (6+6+3+3)" (c_jj_plus = 18);
  check "AQs-ATs = 10 combos (3+3+4)" (c_aqs_ats = 10);
  check "override AA,AsAd:0.5 -> 6 combos, sum=5.5"
    (c_override = 6 && approx ~eps:1e-12 w_override 5.5);
  check "blocked exact combo AsQs -> 0 combos" (c_blocked_exact = 0);

  (* 2. Realistic polarized OOP vs bluff-catcher IP River spot *)
  let range_oop =
    Range_parser.parse_for_board ~board "AA-TT,AsKs,AsTs,KsTs,AQs-ATs,KQo,76s:0.5"
  in
  let range_ip =
    Range_parser.parse_for_board ~board "QQ-99,AQs-A9s,KQs-KTs,QJs,AQo,KQo"
  in
  let spec =
    River_subgame.build_from_board_strings
      ~name:"polarized_river_spot"
      ~range_p0:range_oop
      ~range_p1:range_ip
      ~board
      River_subgame.medium_config
  in
  let arena = Arena.compile spec in
  let solver = Cfr_solver.create ~config:Cfr_solver.default_config arena in
  Cfr_solver.run solver ~iterations:400;
  let rep =
    Best_response.compute
      ~kernel:Terminal.Frb_one_pass
      arena
      ~strategy:(Cfr_solver.extract_average_strategy solver)
  in
  Printf.printf
    "  [Polarized River 400-iter] EV_OOP=%.4f chips | Exploitability=%.2f mbb/hand\n"
    rep.Best_response.ev_p0 rep.Best_response.exploitability_mbb;
  check "polarized river converges (< 5 mbb/hand)" (rep.Best_response.exploitability_mbb < 5.0);
  print_endline "[PASS] Week 2 Range_parser & polarized River spot verified."
