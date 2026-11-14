(* test/test_week2_card.ml *)

open Holdem_cfr

let check (label : string) (cond : bool) : unit =
  if not cond then failwith ("TEST FAILED: " ^ label)

(* Completely independent list-based 5-card evaluator (no bitmask logic) *)
let eval5_naive (cs : int array) : int =
  let ranks = Array.map Card.rank cs in
  let suits = Array.map Card.suit cs in
  Array.sort (fun a b -> Int.compare b a) ranks;
  let is_flush =
    suits.(0) = suits.(1)
    && suits.(1) = suits.(2)
    && suits.(2) = suits.(3)
    && suits.(3) = suits.(4)
  in
  let is_wheel =
    ranks.(0) = 12 && ranks.(1) = 3 && ranks.(2) = 2 && ranks.(3) = 1 && ranks.(4) = 0
  in
  let is_reg_straight =
    ranks.(0) = ranks.(1) + 1
    && ranks.(1) = ranks.(2) + 1
    && ranks.(2) = ranks.(3) + 1
    && ranks.(3) = ranks.(4) + 1
  in
  let is_straight = is_reg_straight || is_wheel in
  let straight_hi = if is_reg_straight then ranks.(0) else 3 in
  let counts = Array.make 13 0 in
  for i = 0 to 4 do counts.(ranks.(i)) <- counts.(ranks.(i)) + 1 done;
  let groups = ref [] in
  for r = 0 to 12 do
    if counts.(r) > 0 then groups := (counts.(r), r) :: !groups
  done;
  let sorted_groups =
    List.sort
      (fun (c1, r1) (c2, r2) ->
        let c = Int.compare c2 c1 in
        if c <> 0 then c else Int.compare r2 r1)
      !groups
  in
  let pack cat k0 k1 k2 k3 k4 =
    (cat lsl 20) lor (k0 lsl 16) lor (k1 lsl 12) lor (k2 lsl 8) lor (k3 lsl 4) lor k4
  in
  if is_flush && is_straight then pack Card.cat_straight_flush straight_hi 0 0 0 0
  else
    match sorted_groups with
    | [ (4, q); (1, k) ] -> pack Card.cat_four_of_a_kind q k 0 0 0
    | [ (3, t); (2, p) ] -> pack Card.cat_full_house t p 0 0 0
    | _ when is_flush ->
      pack Card.cat_flush ranks.(0) ranks.(1) ranks.(2) ranks.(3) ranks.(4)
    | _ when is_straight -> pack Card.cat_straight straight_hi 0 0 0 0
    | [ (3, t); (1, k1); (1, k2) ] -> pack Card.cat_three_of_a_kind t k1 k2 0 0
    | [ (2, p1); (2, p2); (1, k) ] -> pack Card.cat_two_pair p1 p2 k 0 0
    | [ (2, p); (1, k1); (1, k2); (1, k3) ] -> pack Card.cat_one_pair p k1 k2 k3 0
    | [ (1, r0); (1, r1); (1, r2); (1, r3); (1, r4) ] ->
      pack Card.cat_high_card r0 r1 r2 r3 r4
    | _ -> failwith "unreachable 5-card partition"

(* Exact C(7,5) = 21 combinatorial oracle *)
let eval7_naive_oracle (cards7 : int array) : int =
  let best = ref (-1) in
  let sub = Array.make 5 0 in
  for skip1 = 0 to 6 do
    for skip2 = skip1 + 1 to 6 do
      let p = ref 0 in
      for i = 0 to 6 do
        if i <> skip1 && i <> skip2 then begin
          sub.(!p) <- cards7.(i);
          incr p
        end
      done;
      let sc = eval5_naive sub in
      if sc > !best then best := sc
    done
  done;
  !best

(* 1. Parsing round-trip & 7-card corner cases *)
let test_roundtrip_and_corner_cases () =
  for c = 0 to 51 do
    let s = Card.to_string c in
    check ("roundtrip " ^ s) (Card.of_string s = c)
  done;
  let score ss = Card.eval_mask (Card.mask_of_string_list ss) in
  let royal = score [ "As"; "Ks"; "Qs"; "Js"; "Ts"; "2c"; "3d" ] in
  let wheel_sf = score [ "As"; "2s"; "3s"; "4s"; "5s"; "Kd"; "Qc" ] in
  let flush_plus_offsuit_straight = score [ "As"; "Ks"; "Qs"; "Js"; "9s"; "Th"; "2c" ] in
  let quads_with_trips_kicker = score [ "7c"; "7d"; "7h"; "7s"; "Kc"; "Kd"; "Kh" ] in
  let quads_with_ace_kicker = score [ "7c"; "7d"; "7h"; "7s"; "Ac"; "2d"; "3h" ] in
  let double_trips_fh_kq = score [ "Kc"; "Kd"; "Kh"; "Qc"; "Qd"; "Qh"; "2s" ] in
  let double_trips_fh_kj = score [ "Kc"; "Kd"; "Kh"; "Jc"; "Jd"; "Jh"; "As" ] in
  let three_pair_q_kicker = score [ "Ac"; "Ad"; "Kc"; "Kd"; "Qc"; "Qd"; "2s" ] in
  let three_pair_j_kicker = score [ "Ac"; "Ad"; "Kc"; "Kd"; "Jc"; "Jd"; "9s" ] in
  let six_hi_with_ace = score [ "Ac"; "2d"; "3h"; "4s"; "5c"; "6d"; "9h" ] in
  let wheel_only = score [ "Ac"; "2d"; "3h"; "4s"; "5c"; "Kd"; "9h" ] in

  check "royal is SF" (Card.category_of_score royal = Card.cat_straight_flush);
  check "wheel_sf is SF" (Card.category_of_score wheel_sf = Card.cat_straight_flush);
  check "royal > wheel_sf" (royal > wheel_sf);
  check "flush+offsuit straight is Flush, NOT SF"
    (Card.category_of_score flush_plus_offsuit_straight = Card.cat_flush);
  check "quads kicker comparison" (quads_with_ace_kicker > quads_with_trips_kicker);
  check "double trips FH: KKKQQ > KKKJJ" (double_trips_fh_kq > double_trips_fh_kj);
  check "3-pair uses 3rd pair as kicker" (three_pair_q_kicker > three_pair_j_kicker);
  check "A23456 is 6-high straight > wheel" (six_hi_with_ace > wheel_only);

  let board = Card.mask_of_string_list [ "As"; "Kd"; "7c"; "4h"; "2s" ] in
  let pairs = Card.valid_hole_pairs ~board_mask:board in
  check "C(47,2) = 1081 valid river hands" (Array.length pairs = 1081)

(* 2. Exhaustive enumeration of all C(52,5) = 2,598,960 5-card hands *)
let test_exhaustive_5card_combinatorics () =
  let cat_counts = Array.make 9 0 in
  let distinct = Hashtbl.create 8192 in
  let total = ref 0 in
  for c0 = 0 to 47 do
    let m0 = 1 lsl c0 in
    for c1 = c0 + 1 to 48 do
      let m1 = m0 lor (1 lsl c1) in
      for c2 = c1 + 1 to 49 do
        let m2 = m1 lor (1 lsl c2) in
        for c3 = c2 + 1 to 50 do
          let m3 = m2 lor (1 lsl c3) in
          for c4 = c3 + 1 to 51 do
            let sc = Card.eval7_mask_unchecked (m3 lor (1 lsl c4)) in
            let cat = Card.category_of_score sc in
            cat_counts.(cat) <- cat_counts.(cat) + 1;
            Hashtbl.replace distinct sc ();
            incr total
          done
        done
      done
    done
  done;
  let expected =
    [| 1_302_540; 1_098_240; 123_552; 54_912; 10_200; 5_108; 3_744; 624; 40 |]
  in
  check "total 5-card hands = 2,598,960" (!total = 2_598_960);
  for cat = 0 to 8 do
    check (Printf.sprintf "cat %d exact count" cat) (cat_counts.(cat) = expected.(cat))
  done;
  check "exact 7,462 distinct 5-card equivalence classes" (Hashtbl.length distinct = 7462);
  Printf.printf
    "  [Exhaustive 5-card] total=%d distinct_classes=%d (all 9 category counts exact)\n"
    !total (Hashtbl.length distinct)

(* 3. Differential test: Card.eval7_mask vs independent C(7,5) list oracle + suit invariance *)
let test_7card_differential_and_suit_invariance () =
  let rng = Random.State.make [| 1337 |] in
  let deck = Array.init 52 (fun i -> i) in
  let cards7 = Array.make 7 0 in
  for _trial = 1 to 20_000 do
    for i = 0 to 6 do
      let j = i + Random.State.int rng (52 - i) in
      let tmp = deck.(i) in
      deck.(i) <- deck.(j);
      deck.(j) <- tmp;
      cards7.(i) <- deck.(i)
    done;
    let m = ref 0 in
    for i = 0 to 6 do m := !m lor (1 lsl cards7.(i)) done;
    let fast = Card.eval_mask !m in
    let oracle = eval7_naive_oracle cards7 in
    check "eval7_mask = C(7,5) naive oracle" (fast = oracle);
    (* Suit permutation invariance: swap suits (0<->2, 1<->3) *)
    let perm_m = ref 0 in
    for i = 0 to 6 do
      let r = Card.rank cards7.(i) in
      let s = (Card.suit cards7.(i) + 2) land 3 in
      perm_m := !perm_m lor (1 lsl Card.make ~rank:r ~suit:s)
    done;
    check "suit permutation invariance" (Card.eval_mask !perm_m = fast)
  done;
  (* Quick preprocessing timing for 1,081 river hands *)
  let board = Card.mask_of_string_list [ "Qs"; "Js"; "9d"; "5c"; "2s" ] in
  let pairs = Card.valid_hole_pairs ~board_mask:board in
  let t0 = Sys.time () in
  let ranks =
    Array.init 1081 (fun i ->
      let c1, c2 = pairs.(i) in
      Card.eval7_mask_unchecked (board lor (1 lsl c1) lor (1 lsl c2)))
  in
  let dt_ms = (Sys.time () -. t0) *. 1000.0 in
  check "1081 ranks computed" (Array.length ranks = 1081);
  Printf.printf
    "  [7-card Oracle] 20,000 random hands exact match; 1,081 river evals in %.3f ms\n"
    dt_ms

let () =
  Printf.printf "Running Week 2 Card evaluator verification (OCaml %s)...\n" Sys.ocaml_version;
  test_roundtrip_and_corner_cases ();
  test_exhaustive_5card_combinatorics ();
  test_7card_differential_and_suit_invariance ();
  print_endline "[PASS] Week 2 Card module & E09 exact hand-evaluator oracle verified."
