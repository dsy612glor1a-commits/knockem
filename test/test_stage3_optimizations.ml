(* test/test_stage3_optimizations.ml *)

open Holdem_cfr

let check (label : string) (cond : bool) : unit =
  if not cond then failwith ("TEST FAILED: " ^ label)

(* ========================================================================== *)
(* Exact Dyadic Multi-Precision BigInt Oracle (Pure Stdlib, Zero Rounding)    *)
(* Represents any finite binary64 float exactly as (-1)^neg * mag * 2^exp.    *)
(* ========================================================================== *)
module Exact_dyadic = struct
  let base_bits = 30
  let base = 1 lsl base_bits
  let base_mask = base - 1

  type nat = int array

  let norm (a : nat) : nat =
    let len = ref (Array.length a) in
    while !len > 0 && a.(!len - 1) = 0 do decr len done;
    if !len = Array.length a then a else Array.sub a 0 !len

  let nat_of_int64 (x : int64) : nat =
    let rec loop v acc =
      if Int64.equal v 0L then Array.of_list (List.rev acc)
      else
        let limb = Int64.to_int (Int64.logand v (Int64.of_int base_mask)) in
        loop (Int64.shift_right_logical v base_bits) (limb :: acc)
    in
    loop x []

  let nat_cmp (a : nat) (b : nat) : int =
    let la = Array.length a and lb = Array.length b in
    if la <> lb then Int.compare la lb
    else
      let rec loop i =
        if i < 0 then 0
        else
          let c = Int.compare a.(i) b.(i) in
          if c <> 0 then c else loop (i - 1)
      in
      loop (la - 1)

  let nat_add (a : nat) (b : nat) : nat =
    let la = Array.length a and lb = Array.length b in
    let n = Int.max la lb in
    let out = Array.make (n + 1) 0 in
    let carry = ref 0 in
    for i = 0 to n - 1 do
      let va = if i < la then a.(i) else 0 in
      let vb = if i < lb then b.(i) else 0 in
      let s = va + vb + !carry in
      out.(i) <- s land base_mask;
      carry := s lsr base_bits
    done;
    out.(n) <- !carry;
    norm out

  let nat_sub (a : nat) (b : nat) : nat =
    let la = Array.length a and lb = Array.length b in
    let out = Array.make la 0 in
    let borrow = ref 0 in
    for i = 0 to la - 1 do
      let va = a.(i) in
      let vb = if i < lb then b.(i) else 0 in
      let d = va - vb - !borrow in
      if d < 0 then begin
        out.(i) <- d + base;
        borrow := 1
      end
      else begin
        out.(i) <- d;
        borrow := 0
      end
    done;
    norm out

  let nat_shl (a : nat) (bits : int) : nat =
    if Array.length a = 0 || bits = 0 then a
    else
      let w_shift = bits / base_bits in
      let b_shift = bits mod base_bits in
      let la = Array.length a in
      let out = Array.make (la + w_shift + 1) 0 in
      let carry = ref 0 in
      for i = 0 to la - 1 do
        let v = a.(i) in
        out.(i + w_shift) <- ((v lsl b_shift) lor !carry) land base_mask;
        carry := if b_shift = 0 then 0 else v lsr (base_bits - b_shift)
      done;
      out.(la + w_shift) <- !carry;
      norm out

  let nat_mul (a : nat) (b : nat) : nat =
    let la = Array.length a and lb = Array.length b in
    if la = 0 || lb = 0 then [||]
    else
      let out = Array.make (la + lb) 0 in
      for i = 0 to la - 1 do
        let ai = Int64.of_int a.(i) in
        let carry = ref 0L in
        for j = 0 to lb - 1 do
          let prod =
            Int64.add
              (Int64.mul ai (Int64.of_int b.(j)))
              (Int64.add (Int64.of_int out.(i + j)) !carry)
          in
          out.(i + j) <- Int64.to_int (Int64.logand prod (Int64.of_int base_mask));
          carry := Int64.shift_right_logical prod base_bits
        done;
        out.(i + lb) <- out.(i + lb) + Int64.to_int !carry
      done;
      norm out

  type t = {
    neg : bool;
    mag : nat;
    exp : int;
  }

  let zero = { neg = false; mag = [||]; exp = 0 }

  let of_float (x : float) : t =
    if not (Float.is_finite x) then invalid_arg "Exact_dyadic.of_float: non-finite";
    let bits = Int64.bits_of_float x in
    let neg = Int64.compare bits 0L < 0 in
    let raw_exp = Int64.to_int (Int64.logand (Int64.shift_right_logical bits 52) 0x7ffL) in
    let frac = Int64.logand bits 0xfffffffffffffL in
    if raw_exp = 0 && Int64.equal frac 0L then zero
    else if raw_exp = 0 then { neg; mag = nat_of_int64 frac; exp = -1074 }
    else
      let mant = Int64.logor frac (Int64.shift_left 1L 52) in
      { neg; mag = nat_of_int64 mant; exp = raw_exp - 1023 - 52 }

  let neg_v (a : t) : t =
    if Array.length a.mag = 0 then zero else { a with neg = not a.neg }

  let add (a : t) (b : t) : t =
    if Array.length a.mag = 0 then b
    else if Array.length b.mag = 0 then a
    else
      let e = Int.min a.exp b.exp in
      let ma = nat_shl a.mag (a.exp - e) in
      let mb = nat_shl b.mag (b.exp - e) in
      if a.neg = b.neg then { neg = a.neg; mag = nat_add ma mb; exp = e }
      else
        let c = nat_cmp ma mb in
        if c = 0 then zero
        else if c > 0 then { neg = a.neg; mag = nat_sub ma mb; exp = e }
        else { neg = b.neg; mag = nat_sub mb ma; exp = e }

  let sub (a : t) (b : t) : t = add a (neg_v b)

  let mul (a : t) (b : t) : t =
    if Array.length a.mag = 0 || Array.length b.mag = 0 then zero
    else { neg = a.neg <> b.neg; mag = nat_mul a.mag b.mag; exp = a.exp + b.exp }

  let abs_to_float (a : t) : float =
    let len = Array.length a.mag in
    if len = 0 then 0.0
    else
      let acc = ref 0.0 in
      for i = len - 1 downto 0 do
        acc := (!acc *. Float.of_int base) +. Float.of_int a.mag.(i)
      done;
      Float.ldexp !acc a.exp
end

let exact_showdown_oracle
    (a : Arena.t)
    ~(node_id : int)
    ~(opp_reach : Float.Array.t) : Exact_dyadic.t array =
  let h_len = a.Arena.num_hands in
  let st = a.Arena.showdown_tables.(a.Arena.node_edge_start.(node_id)) in
  let stake = Exact_dyadic.of_float (Float.Array.get a.Arena.node_stake node_id) in
  let q_exact =
    Array.init h_len (fun h -> Exact_dyadic.of_float (Float.Array.get opp_reach h))
  in
  Array.init h_len (fun h ->
    let m_h = a.Arena.hand_mask.(h) in
    if (m_h land st.Arena.blocked_mask) <> 0 then Exact_dyadic.zero
    else begin
      let r_h = st.Arena.raw_ranks.(h) in
      let acc = ref Exact_dyadic.zero in
      for opp = 0 to h_len - 1 do
        if (m_h land a.Arena.hand_mask.(opp)) = 0 then begin
          let r_opp = st.Arena.raw_ranks.(opp) in
          if r_h > r_opp then acc := Exact_dyadic.add !acc q_exact.(opp)
          else if r_h < r_opp then acc := Exact_dyadic.sub !acc q_exact.(opp)
        end
      done;
      Exact_dyadic.mul stake !acc
    end)

(* Auxiliary binary64 Kahan-Babuška-Neumaier O(H^2) reference (comparison only,
   NOT used as the exact ground truth). *)
let kbn_showdown_ref
    (a : Arena.t)
    ~(node_id : int)
    ~(opp_reach : Float.Array.t) : float array =
  let h_len = a.Arena.num_hands in
  let st = a.Arena.showdown_tables.(a.Arena.node_edge_start.(node_id)) in
  let stake = Float.Array.get a.Arena.node_stake node_id in
  let kbn_add sum comp x =
    let t = !sum +. x in
    if Float.abs !sum >= Float.abs x then comp := !comp +. ((!sum -. t) +. x)
    else comp := !comp +. ((x -. t) +. !sum);
    sum := t
  in
  Array.init h_len (fun h ->
    let m_h = a.Arena.hand_mask.(h) in
    if (m_h land st.Arena.blocked_mask) <> 0 then 0.0
    else begin
      let r_h = st.Arena.raw_ranks.(h) in
      let sum = ref 0.0 in
      let comp = ref 0.0 in
      for opp = 0 to h_len - 1 do
        let q = Float.Array.get opp_reach opp in
        if q > 0.0 && (m_h land a.Arena.hand_mask.(opp)) = 0 then begin
          let r_opp = st.Arena.raw_ranks.(opp) in
          if r_h > r_opp then kbn_add sum comp q
          else if r_h < r_opp then kbn_add sum comp (-.q)
        end
      done;
      stake *. (!sum +. !comp)
    end)

(* 1. Adversarial numerical stability tests against Exact Dyadic BigInt Oracle *)
let test_frb_adversarial_exact_oracle () =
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
  let ranks = Array.init h_len (fun h -> h / 6) in
  let u = Array.make h_len 1.0 in
  let stakes = [| 1.0; 1e3; 1e6 |] in
  let u_mach = Float.ldexp 1.0 (-53) in
  let gamma_h =
    let nu = Float.of_int h_len *. u_mach in
    nu /. (1.0 -. nu)
  in
  Array.iter
    (fun stake_val ->
      let spec : Game_spec.t =
        {
          Game_spec.name = "frb_adversarial";
          deck_mask = (1 lsl 12) - 1;
          dead_pot = 0.0;
          initial_commit_p0 = 0.0;
          initial_commit_p1 = 0.0;
          big_blind = 1.0;
          root_blocked_mask = 0;
          domain = dom;
          initial_range_p0 = u;
          initial_range_p1 = u;
          showdown_specs = [| { Game_spec.blocked_mask = 0; hand_ranks = ranks } |];
          root = Game_spec.Showdown { table_id = 0; commit = stake_val };
        }
      in
      let a = Arena.compile spec in
      let ws_2p = Arena.create_workspace a in
      let ws_frb = Arena.create_workspace a in
      Float.Array.set ws_2p.Arena.scalars Arena.scalar_stake_scale 1.0;
      Float.Array.set ws_frb.Arena.scalars Arena.scalar_stake_scale 1.0;
      let scenarios =
        [
          ( "catastrophic_cancellation",
            Array.init h_len (fun h ->
              if h < 6 then 0.999999 /. 6.0
              else if h >= h_len - 2 then 5e-13
              else 0.0) );
          ( "ultra_sparse",
            Array.init h_len (fun h ->
              if h = 0 then 1e-14 else if h = h_len - 1 then 1e-8 else 0.0) );
          ( "uniform_random_dense",
            let rng = Random.State.make [| 42 |] in
            Array.init h_len (fun _ -> Random.State.float rng 1.0) );
        ]
      in
      List.iter
        (fun (sc_name, weights) ->
          let s_all = Array.fold_left ( +. ) 0.0 weights in
          for h = 0 to h_len - 1 do
            Float.Array.set ws_2p.Arena.opp_cfv_reach h weights.(h);
            Float.Array.set ws_frb.Arena.opp_cfv_reach h weights.(h)
          done;
          Terminal.preaggregate_blockers a ws_frb ~reach_lvl:0;
          Terminal.eval_showdown
            ~kernel:Terminal.Two_pass_linear
            a
            ws_2p
            ~node_id:0
            ~reach_lvl:0
            ~out_off:0;
          Terminal.eval_showdown
            ~kernel:Terminal.Frb_one_pass
            a
            ws_frb
            ~node_id:0
            ~reach_lvl:0
            ~out_off:0;
          let exact =
            exact_showdown_oracle a ~node_id:0 ~opp_reach:ws_2p.Arena.opp_cfv_reach
          in
          let kbn = kbn_showdown_ref a ~node_id:0 ~opp_reach:ws_2p.Arena.opp_cfv_reach in
          let max_err_2p = ref 0.0 in
          let max_err_frb = ref 0.0 in
          let max_err_kbn = ref 0.0 in
          for h = 0 to h_len - 1 do
            let err_of v =
              Exact_dyadic.abs_to_float
                (Exact_dyadic.sub (Exact_dyadic.of_float v) exact.(h))
            in
            let e2 = err_of (Float.Array.get ws_2p.Arena.cfv_pool h) in
            let ef = err_of (Float.Array.get ws_frb.Arena.cfv_pool h) in
            let ek = err_of kbn.(h) in
            if e2 > !max_err_2p then max_err_2p := e2;
            if ef > !max_err_frb then max_err_frb := ef;
            if ek > !max_err_kbn then max_err_kbn := ek
          done;
          let bound = 12.0 *. gamma_h *. stake_val *. s_all in
          Printf.printf
            "  [Oracle stake=%.0e %-25s] kbn=%.3e 2p=%.3e frb=%.3e bound=%.3e\n"
            stake_val sc_name !max_err_kbn !max_err_2p !max_err_frb bound;
          check ("2-pass within bound: " ^ sc_name) (!max_err_2p <= bound);
          check ("FRB-1P within bound: " ^ sc_name) (!max_err_frb <= bound))
        scenarios)
    stakes

(* 2. Dual-gated pruning exact 0.0 idempotency & Standard_dcfr_plus guard *)
let max_abs_diff (a : Float.Array.t) (b : Float.Array.t) : float =
  let n = Float.Array.length a in
  check "snapshot length equal" (n = Float.Array.length b);
  let m = ref 0.0 in
  for i = 0 to n - 1 do
    let d = Float.abs (Float.Array.get a i -. Float.Array.get b i) in
    if d > !m then m := d
  done;
  !m

let test_pruning_idempotency () =
  let a = Arena.compile (Games_toy.leduc ()) in
  check
    "Standard_dcfr_plus rejects pruning"
    (match
       Cfr_solver.create
         ~config:
           {
             Cfr_solver.rule =
               Cfr_solver.Standard_dcfr_plus { alpha = 1.5; gamma = 2.0 };
             terminal_kernel = Terminal.Two_pass_linear;
             enable_pruning = true;
           }
         a
     with
    | exception Invalid_argument _ -> true
    | _ -> false);

  let rules =
    [
      ("Cfr_plus", Cfr_solver.Cfr_plus);
      ("Sil_dcfr_plus", Cfr_solver.Sil_dcfr_plus { alpha = 1.5; gamma = 2.0 });
    ]
  in
  List.iter
    (fun (name, rule) ->
      let s_off =
        Cfr_solver.create
          ~config:
            {
              Cfr_solver.rule;
              terminal_kernel = Terminal.Two_pass_linear;
              enable_pruning = false;
            }
          a
      in
      let s_on =
        Cfr_solver.create
          ~config:
            {
              Cfr_solver.rule;
              terminal_kernel = Terminal.Two_pass_linear;
              enable_pruning = true;
            }
          a
      in
      Cfr_solver.run s_off ~iterations:500;
      Cfr_solver.run s_on ~iterations:500;
      let r_diff =
        max_abs_diff
          (Cfr_solver.raw_regrets_snapshot s_off)
          (Cfr_solver.raw_regrets_snapshot s_on)
      in
      let s_diff =
        max_abs_diff
          (Cfr_solver.raw_strategy_sums_snapshot s_off)
          (Cfr_solver.raw_strategy_sums_snapshot s_on)
      in
      Printf.printf
        "  [Pruning idempotency Leduc/%s 500-iter] max_regret_diff=%.3e max_strat_sum_diff=%.3e\n"
        name r_diff s_diff;
      check (name ^ " pruning regret exact 0.0") (Float.equal r_diff 0.0);
      check (name ^ " pruning strategy_sum exact 0.0") (Float.equal s_diff 0.0))
    rules

(* 3. Full Stage 3 stack (SIL-DCFR+ + Pruning + FRB-1P) convergence & 0.0 GC delta *)
let measure_run (solver : Cfr_solver.t) ~(iters : int) =
  Cfr_solver.reset solver;
  Cfr_solver.run solver ~iterations:10;
  let m0 = Gc.minor_words () in
  let s0 = Gc.quick_stat () in
  Cfr_solver.run solver ~iterations:iters;
  let m1 = Gc.minor_words () in
  let s1 = Gc.quick_stat () in
  ( m1 -. m0,
    s1.Gc.major_words -. s0.Gc.major_words,
    s1.Gc.minor_collections - s0.Gc.minor_collections,
    s1.Gc.major_collections - s0.Gc.major_collections )

let test_full_stage3_leduc_and_gc () =
  let a = Arena.compile (Games_toy.leduc ()) in
  let solver = Cfr_solver.create ~config:Cfr_solver.default_config a in
  Cfr_solver.run solver ~iterations:2_000;
  let strat = Cfr_solver.extract_average_strategy solver in
  let rep_2p =
    Best_response.compute ~kernel:Terminal.Two_pass_linear a ~strategy:strat
  in
  let rep_frb =
    Best_response.compute ~kernel:Terminal.Frb_one_pass a ~strategy:strat
  in
  let br_diff =
    Float.abs
      (rep_frb.Best_response.exploitability_chips
      -. rep_2p.Best_response.exploitability_chips)
  in
  Printf.printf
    "  [Stage3 Full Leduc 2k] ev_p0=%.8f expl=%.3e chips (%.4f mbb/h) br_kernel_diff=%.3e\n"
    rep_frb.Best_response.ev_p0
    rep_frb.Best_response.exploitability_chips
    rep_frb.Best_response.exploitability_mbb
    br_diff;
  check "FRB BR matches 2-pass BR" (br_diff < 1e-11);
  check
    "Stage3 Leduc EV near -0.085606"
    (Float.abs (rep_frb.Best_response.ev_p0 -. (-0.085606424)) < 1e-3);
  check
    "Stage3 Leduc expl < 5e-4"
    (rep_frb.Best_response.exploitability_chips < 5e-4);

  let min_s, maj_s, mc_s, mjc_s = measure_run solver ~iters:100 in
  let min_l, maj_l, mc_l, mjc_l = measure_run solver ~iters:1_100 in
  let net_minor = min_l -. min_s in
  let net_major = maj_l -. maj_s in
  let net_mc = mc_l - mc_s in
  let net_mjc = mjc_l - mjc_s in
  Printf.printf
    "  [GC Stage3 Full Leduc 1000-iter delta] net_minor=%.1f net_major=%.1f minor_gc=%d major_gc=%d\n"
    net_minor net_major net_mc net_mjc;
  check "Stage3 net_minor = 0.0" (Float.equal net_minor 0.0);
  check "Stage3 net_major = 0.0" (Float.equal net_major 0.0);
  check "Stage3 minor_gc = 0" (net_mc = 0);
  check "Stage3 major_gc = 0" (net_mjc = 0)

let () =
  Printf.printf
    "Running Stage 3 optimization & exact-oracle verification (OCaml %s)...\n"
    Sys.ocaml_version;
  test_frb_adversarial_exact_oracle ();
  test_pruning_idempotency ();
  test_full_stage3_leduc_and_gc ();
  print_endline
    "[PASS] Stage 3 FRB-1P oracle, pruning idempotency & zero-allocation verified."
