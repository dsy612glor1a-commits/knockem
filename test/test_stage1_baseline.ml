(* test/test_stage1_baseline.ml *)

open Holdem_cfr

let check (label : string) (cond : bool) : unit =
  if not cond then failwith ("TEST FAILED: " ^ label)

let approx_eq ?(tol = 1e-12) (a : float) (b : float) : bool =
  Float.abs (a -. b) <= tol

(* Independent brute-force joint-hand EV evaluator directly on Arena tree *)
let brute_force_ev_p0 (a : Arena.t) (strategy : Float.Array.t) : float =
  let h_len = a.Arena.num_hands in
  let rec eval_pair ~u ~h0 ~h1 =
    let kind = a.Arena.node_kind.(u) in
    if kind = Arena.kind_fold_p0 then -.Float.Array.get a.Arena.node_stake u
    else if kind = Arena.kind_fold_p1 then Float.Array.get a.Arena.node_stake u
    else if kind = Arena.kind_showdown then begin
      let st = a.Arena.showdown_tables.(a.Arena.node_edge_start.(u)) in
      let r0 = st.Arena.raw_ranks.(h0) in
      let r1 = st.Arena.raw_ranks.(h1) in
      let stake = Float.Array.get a.Arena.node_stake u in
      if r0 > r1 then stake else if r0 < r1 then -.stake else 0.0
    end
    else if kind = Arena.kind_chance then begin
      let e_start = a.Arena.node_edge_start.(u) in
      let arity = a.Arena.node_arity.(u) in
      let hands_mask = a.Arena.hand_mask.(h0) lor a.Arena.hand_mask.(h1) in
      let acc = ref 0.0 in
      for i = 0 to arity - 1 do
        let e = e_start + i in
        if (hands_mask land a.Arena.edge_blocked_mask.(e)) = 0 then
          let p = Float.Array.get a.Arena.edge_cond_prob e in
          acc := !acc +. (p *. eval_pair ~u:a.Arena.edge_target.(e) ~h0 ~h1)
      done;
      !acc
    end
    else begin
      let actor = if kind = Arena.kind_decision_p0 then 0 else 1 in
      let h_act = if actor = 0 then h0 else h1 in
      let e_start = a.Arena.node_edge_start.(u) in
      let arity = a.Arena.node_arity.(u) in
      let row = a.Arena.node_data_offset.(u) + (h_act * arity) in
      let acc = ref 0.0 in
      for act = 0 to arity - 1 do
        let p = Float.Array.get strategy (row + act) in
        acc := !acc +. (p *. eval_pair ~u:a.Arena.edge_target.(e_start + act) ~h0 ~h1)
      done;
      !acc
    end
  in
  let total = ref 0.0 in
  for h0 = 0 to h_len - 1 do
    let w0 = Float.Array.get a.Arena.range_p0 h0 in
    if w0 > 0.0 then
      for h1 = 0 to h_len - 1 do
        let w1 = Float.Array.get a.Arena.range_p1 h1 in
        if w1 > 0.0 && (a.Arena.hand_mask.(h0) land a.Arena.hand_mask.(h1)) = 0 then
          total := !total +. (w0 *. w1 *. eval_pair ~u:0 ~h0 ~h1)
      done
  done;
  !total /. a.Arena.deal_mass

(* 1. Terminal differential test: Naive_pairwise_n2 vs Two_pass_linear on 2-card domain *)
let test_terminal_differential () =
  let pairs =
    let lst = ref [] in
    for c1 = 0 to 11 do
      for c2 = c1 + 1 to 11 do
        lst := (c1, c2) :: !lst
      done
    done;
    Array.of_list (List.rev !lst)
  in
  let dom = Game_spec.make_two_card_domain pairs in
  let h_len = dom.Game_spec.num_hands in
  let rng = Random.State.make [| 1337 |] in
  let ranks = Array.init h_len (fun _ -> Random.State.int rng 15) in
  let u = Array.make h_len 1.0 in
  let spec : Game_spec.t =
    {
      Game_spec.name = "terminal_diff_2card";
      deck_mask = (1 lsl 12) - 1;
      dead_pot = 1.0;
      initial_commit_p0 = 2.0;
      initial_commit_p1 = 2.0;
      big_blind = 1.0;
      root_blocked_mask = 0;
      domain = dom;
      initial_range_p0 = u;
      initial_range_p1 = u;
      showdown_specs = [| { Game_spec.blocked_mask = 0; hand_ranks = ranks } |];
      root =
        Game_spec.Decision
          {
            player = Game_spec.P0;
            actions =
              [
                ("fold", Game_spec.Fold { folder = Game_spec.P0; commit_p0 = 2.0; commit_p1 = 5.0 });
                ("showdown", Game_spec.Showdown { table_id = 0; commit = 5.0 });
              ];
          };
    }
  in
  let a = Arena.compile spec in
  let ws_n2 = Arena.create_workspace a in
  let ws_2p = Arena.create_workspace a in
  Float.Array.set ws_n2.Arena.scalars Arena.scalar_stake_scale 1.0;
  Float.Array.set ws_2p.Arena.scalars Arena.scalar_stake_scale 1.0;
  for _trial = 1 to 10 do
    for h = 0 to h_len - 1 do
      let w = if Random.State.float rng 1.0 < 0.2 then 0.0 else Random.State.float rng 1.0 in
      Float.Array.set ws_n2.Arena.opp_cfv_reach h w;
      Float.Array.set ws_2p.Arena.opp_cfv_reach h w
    done;
    (* Fold node_id = 1 *)
    Terminal.eval_fold ~kernel:Terminal.Naive_pairwise_n2 a ws_n2 ~traverser:0 ~node_id:1 ~reach_lvl:0 ~out_off:0;
    Terminal.eval_fold ~kernel:Terminal.Two_pass_linear a ws_2p ~traverser:0 ~node_id:1 ~reach_lvl:0 ~out_off:0;
    for h = 0 to h_len - 1 do
      let v1 = Float.Array.get ws_n2.Arena.cfv_pool h in
      let v2 = Float.Array.get ws_2p.Arena.cfv_pool h in
      check "Fold N2 vs 2-pass diff < 1e-12" (approx_eq ~tol:1e-12 v1 v2)
    done;
    (* Showdown node_id = 2 *)
    Terminal.eval_showdown ~kernel:Terminal.Naive_pairwise_n2 a ws_n2 ~node_id:2 ~reach_lvl:0 ~out_off:0;
    Terminal.eval_showdown ~kernel:Terminal.Two_pass_linear a ws_2p ~node_id:2 ~reach_lvl:0 ~out_off:0;
    for h = 0 to h_len - 1 do
      let v1 = Float.Array.get ws_n2.Arena.cfv_pool h in
      let v2 = Float.Array.get ws_2p.Arena.cfv_pool h in
      check "Showdown N2 vs 2-pass diff < 1e-12" (approx_eq ~tol:1e-12 v1 v2)
    done
  done

(* 2 & 3. Kuhn & Leduc Nash convergence + brute-force EV match + strategy normalization *)
let check_strategy_normalized (a : Arena.t) (strat : Float.Array.t) =
  for u = 0 to a.Arena.num_nodes - 1 do
    let d_off = a.Arena.node_data_offset.(u) in
    if d_off >= 0 then
      let arity = a.Arena.node_arity.(u) in
      for h = 0 to a.Arena.num_hands - 1 do
        let row = d_off + (h * arity) in
        let s = ref 0.0 in
        for act = 0 to arity - 1 do
          let p = Float.Array.get strat (row + act) in
          check "strategy prob in [0,1]" (p >= 0.0 && p <= 1.0 +. 1e-15);
          s := !s +. p
        done;
        check "strategy row sums to 1" (approx_eq ~tol:1e-12 !s 1.0)
      done
  done

let test_kuhn_convergence () =
  let a = Arena.compile (Games_toy.kuhn ()) in
  let configs =
    [
      ("Cfr_plus", { Cfr_solver.rule = Cfr_solver.Cfr_plus; terminal_kernel = Terminal.Two_pass_linear; enable_pruning = false });
      ( "Standard_dcfr_plus",
        {
          Cfr_solver.rule = Cfr_solver.Standard_dcfr_plus { alpha = 1.5; gamma = 2.0 };
          terminal_kernel = Terminal.Two_pass_linear;
          enable_pruning = false;
        } );
    ]
  in
  List.iter
    (fun (name, config) ->
      let solver = Cfr_solver.create ~config a in
      Cfr_solver.run solver ~iterations:5_000;
      let strat = Cfr_solver.extract_average_strategy solver in
      check_strategy_normalized a strat;
      let rep = Best_response.compute a ~strategy:strat in
      let bf_ev = brute_force_ev_p0 a strat in
      check (name ^ " Kuhn EV matches brute-force") (approx_eq ~tol:1e-12 rep.ev_p0 bf_ev);
      check (name ^ " Kuhn NashConv >= -1e-12") (rep.nash_conv >= -1e-12);
      check (name ^ " Kuhn EV_P0 near -1/18") (approx_eq ~tol:5e-4 rep.ev_p0 (-1.0 /. 18.0));
      check (name ^ " Kuhn exploitability < 2e-4") (rep.exploitability_chips < 2e-4);
      Printf.printf
        "  [Kuhn/%s 5k] ev_p0=%.8f expl=%.3e chips (%.4f mbb/h)\n"
        name rep.ev_p0 rep.exploitability_chips rep.exploitability_mbb)
    configs

let test_leduc_convergence () =
  let a = Arena.compile (Games_toy.leduc ()) in
  let configs =
    [
      ("Cfr_plus", { Cfr_solver.rule = Cfr_solver.Cfr_plus; terminal_kernel = Terminal.Two_pass_linear; enable_pruning = false });
      ( "Standard_dcfr_plus",
        {
          Cfr_solver.rule = Cfr_solver.Standard_dcfr_plus { alpha = 1.5; gamma = 2.0 };
          terminal_kernel = Terminal.Two_pass_linear;
          enable_pruning = false;
        } );
    ]
  in
  List.iter
    (fun (name, config) ->
      let solver = Cfr_solver.create ~config a in
      Cfr_solver.run solver ~iterations:2_000;
      let strat = Cfr_solver.extract_average_strategy solver in
      check_strategy_normalized a strat;
      let rep = Best_response.compute a ~strategy:strat in
      let bf_ev = brute_force_ev_p0 a strat in
      check (name ^ " Leduc EV matches brute-force") (approx_eq ~tol:1e-11 rep.ev_p0 bf_ev);
      check (name ^ " Leduc NashConv >= -1e-11") (rep.nash_conv >= -1e-11);
      check (name ^ " Leduc EV_P0 near -0.085606") (approx_eq ~tol:1e-3 rep.ev_p0 (-0.085606424));
      check (name ^ " Leduc exploitability < 1e-3") (rep.exploitability_chips < 1e-3);
      Printf.printf
        "  [Leduc/%s 2k] ev_p0=%.8f expl=%.3e chips (%.4f mbb/h)\n"
        name rep.ev_p0 rep.exploitability_chips rep.exploitability_mbb)
    configs

(* 4. Two-step differential zero-allocation verification (isolates Gc.quick_stat overhead) *)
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

let test_zero_allocation_differential () =
  let a = Arena.compile (Games_toy.leduc ()) in
  let configs =
    [
      ("Cfr_plus", { Cfr_solver.rule = Cfr_solver.Cfr_plus; terminal_kernel = Terminal.Two_pass_linear; enable_pruning = false });
      ( "Standard_dcfr_plus",
        {
          Cfr_solver.rule = Cfr_solver.Standard_dcfr_plus { alpha = 1.5; gamma = 2.0 };
          terminal_kernel = Terminal.Two_pass_linear;
          enable_pruning = false;
        } );
    ]
  in
  List.iter
    (fun (name, config) ->
      let solver = Cfr_solver.create ~config a in
      let min_short, maj_short, mc_short, mjc_short = measure_run solver ~iters:100 in
      let min_long, maj_long, mc_long, mjc_long = measure_run solver ~iters:1_100 in
      let net_minor = min_long -. min_short in
      let net_major = maj_long -. maj_short in
      let net_mc = mc_long - mc_short in
      let net_mjc = mjc_long - mjc_short in
      Printf.printf
        "  [GC Leduc/%s 1000-iter delta] net_minor=%.1f net_major=%.1f minor_gc=%d major_gc=%d\n"
        name net_minor net_major net_mc net_mjc;
      check (name ^ " net_minor_words = 0.0") (Float.equal net_minor 0.0);
      check (name ^ " net_major_words = 0.0") (Float.equal net_major 0.0);
      check (name ^ " net_minor_collections = 0") (net_mc = 0);
      check (name ^ " net_major_collections = 0") (net_mjc = 0))
    configs

let () =
  Printf.printf "Running Stage 1 baseline verification (OCaml %s)...\n" Sys.ocaml_version;
  test_terminal_differential ();
  test_kuhn_convergence ();
  test_leduc_convergence ();
  test_zero_allocation_differential ();
  print_endline "[PASS] Stage 1 correctness & zero-allocation baseline verified."
