(* lib/game_spec.ml *)

type player =
  | P0
  | P1

let opponent = function
  | P0 -> P1
  | P1 -> P0

let player_to_int = function
  | P0 -> 0
  | P1 -> 1

type hand_cards =
  | One_card of int array
  | Two_card of {
      c1 : int array;
      c2 : int array;
    }

type hand_domain = {
  num_hands : int;
  cards : hand_cards;
  card_masks : int array;
}

let chance_prob_tol = 1e-9

let max_card_index = Sys.int_size - 2

let is_valid_card c = c >= 0 && c <= max_card_index

let valid_mask m = m >= 0

let popcount x =
  let rec loop v acc =
    if v = 0 then acc else loop (v land (v - 1)) (acc + 1)
  in
  loop x 0

let is_nonneg_finite x = Float.is_finite x && x >= 0.0

let is_pos_finite x = Float.is_finite x && x > 0.0

let has_unique_nonempty_labels (labels : string list) : bool =
  let tbl = Hashtbl.create (List.length labels) in
  List.for_all
    (fun lbl ->
      if lbl = "" || Hashtbl.mem tbl lbl then false
      else begin
        Hashtbl.add tbl lbl ();
        true
      end)
    labels

let make_one_card_domain (arr : int array) : hand_domain =
  let n = Array.length arr in
  if n = 0 then invalid_arg "Game_spec.make_one_card_domain: empty domain";
  let seen = Hashtbl.create n in
  let cards = Array.copy arr in
  let card_masks =
    Array.init n (fun i ->
      let c = cards.(i) in
      if not (is_valid_card c) then
        invalid_arg "Game_spec.make_one_card_domain: card index out of range";
      let m = 1 lsl c in
      if Hashtbl.mem seen m then
        invalid_arg "Game_spec.make_one_card_domain: duplicate hand mask";
      Hashtbl.add seen m ();
      m)
  in
  { num_hands = n; cards = One_card cards; card_masks }

let make_two_card_domain (arr : (int * int) array) : hand_domain =
  let n = Array.length arr in
  if n = 0 then invalid_arg "Game_spec.make_two_card_domain: empty domain";
  let seen = Hashtbl.create n in
  let c1 = Array.make n 0 in
  let c2 = Array.make n 0 in
  let card_masks = Array.make n 0 in
  for i = 0 to n - 1 do
    let a, b = arr.(i) in
    if not (is_valid_card a && is_valid_card b) then
      invalid_arg "Game_spec.make_two_card_domain: card index out of range";
    if a = b then
      invalid_arg "Game_spec.make_two_card_domain: duplicate card within hand";
    let m = (1 lsl a) lor (1 lsl b) in
    if Hashtbl.mem seen m then
      invalid_arg "Game_spec.make_two_card_domain: duplicate hand mask";
    Hashtbl.add seen m ();
    c1.(i) <- a;
    c2.(i) <- b;
    card_masks.(i) <- m
  done;
  { num_hands = n; cards = Two_card { c1; c2 }; card_masks }

type showdown_spec = {
  blocked_mask : int;
  hand_ranks : int array;
}

type chance_branch = {
  label : string;
  blocked_mask : int;
  cond_prob : float;
  next : node;
}

and node =
  | Fold of {
      folder : player;
      commit_p0 : float;
      commit_p1 : float;
    }
  | Showdown of {
      table_id : int;
      commit : float;
    }
  | Chance of chance_branch list
  | Decision of {
      player : player;
      actions : (string * node) list;
    }

type t = {
  name : string;
  deck_mask : int;
  dead_pot : float;
  initial_commit_p0 : float;
  initial_commit_p1 : float;
  big_blind : float;
  root_blocked_mask : int;
  domain : hand_domain;
  initial_range_p0 : float array;
  initial_range_p1 : float array;
  showdown_specs : showdown_spec array;
  root : node;
}

(* Exact check whether C(n, k) = target without risking 63-bit integer overflow. *)
let binom_equals ~(n : int) ~(k : int) ~(target : int) : bool =
  if k < 0 || k > n || target < 0 then false
  else
    let k = Int.min k (n - k) in
    let rec loop i acc =
      if i > k then acc = target
      else
        let num = n - k + i in
        if acc > Int.max_int / num then false
        else
          let next = (acc * num) / i in
          if next > target then false
          else loop (i + 1) next
    in
    loop 1 1

(* Layer 1 (E01): Physical event completeness — exact enumeration of all C(|R|, k) subsets.
   Layer 2 (E04): Conditional probability normalization across all physically legal pairs. *)
let validate_physical_chance
    ~(deck_mask : int)
    ~(card_masks : int array)
    ~(path_mask : int)
    (branches : chance_branch list) : (unit, string) result =
  let rem_deck = deck_mask land lnot path_mask in
  let rem_count = popcount rem_deck in
  if branches = [] then Error "Chance node must have at least one branch"
  else if not (has_unique_nonempty_labels (List.map (fun b -> b.label) branches)) then
    Error "Chance branches must have unique non-empty labels"
  else
    let first_k = popcount (List.hd branches).blocked_mask in
    if first_k <= 0 || first_k > rem_count then
      Error "Chance branch card count k must satisfy 1 <= k <= popcount(rem_deck)"
    else
      let rec check_events seen_masks count = function
        | [] ->
          if not (binom_equals ~n:rem_count ~k:first_k ~target:count) then
            Error
              (Printf.sprintf
                 "Chance branches are physically incomplete: got %d distinct %d-card events for %d remaining cards"
                 count first_k rem_count)
          else Ok ()
        | b :: rest ->
          if not (valid_mask b.blocked_mask) then
            Error "Chance branch blocked_mask invalid"
          else if (b.blocked_mask land lnot rem_deck) <> 0 then
            Error "Chance branch reveals card outside remaining physical deck"
          else if popcount b.blocked_mask <> first_k then
            Error "Chance branches must reveal the same number of physical cards"
          else if
            (not (is_pos_finite b.cond_prob))
            || b.cond_prob > 1.0 +. chance_prob_tol
          then Error "Chance branch cond_prob must be in (0.0, 1.0]"
          else if List.mem b.blocked_mask seen_masks then
            Error "Chance node contains duplicate blocked_mask events"
          else check_events (b.blocked_mask :: seen_masks) (count + 1) rest
      in
      match check_events [] 0 branches with
      | Error _ as e -> e
      | Ok () ->
        let h_len = Array.length card_masks in
        let b_arr = Array.of_list branches in
        let m_len = Array.length b_arr in
        let phys_pairs = ref 0 in
        let err = ref None in
        let i = ref 0 in
        while !i < h_len && Option.is_none !err do
          let m0 = card_masks.(!i) in
          if (m0 land path_mask) = 0 then begin
            let j = ref 0 in
            while !j < h_len && Option.is_none !err do
              let m1 = card_masks.(!j) in
              if (m1 land path_mask) = 0 && (m0 land m1) = 0 then begin
                incr phys_pairs;
                let union_hands = m0 lor m1 in
                let prob_sum = ref 0.0 in
                for e = 0 to m_len - 1 do
                  let br = b_arr.(e) in
                  if (union_hands land br.blocked_mask) = 0 then
                    prob_sum := !prob_sum +. br.cond_prob
                done;
                if Float.abs (!prob_sum -. 1.0) > chance_prob_tol then
                  err :=
                    Some
                      (Printf.sprintf
                         "Chance physical probabilities sum to %.15g (expected 1.0) for pair (%d, %d)"
                         !prob_sum !i !j)
              end;
              incr j
            done
          end;
          incr i
        done;
        (match !err with
        | Some msg -> Error msg
        | None ->
          if !phys_pairs = 0 then
            Error "Chance node has zero physically legal disjoint hand pairs"
          else Ok ())

let validate_domain ~deck_mask (d : hand_domain) : (unit, string) result =
  let n = d.num_hands in
  if n <= 0 then Error "hand_domain.num_hands must be > 0"
  else if Array.length d.card_masks <> n then
    Error "hand_domain.card_masks length mismatch"
  else
    let expected_ok =
      match d.cards with
      | One_card cs ->
        if Array.length cs <> n then Error "One_card array length mismatch"
        else
          let rec loop i =
            if i = n then Ok ()
            else
              let c = cs.(i) in
              if not (is_valid_card c) then Error "One_card index out of range"
              else if d.card_masks.(i) <> (1 lsl c) then
                Error "One_card mask mismatch"
              else if (d.card_masks.(i) land lnot deck_mask) <> 0 then
                Error "Hand card outside deck_mask"
              else loop (i + 1)
          in
          loop 0
      | Two_card { c1; c2 } ->
        if Array.length c1 <> n || Array.length c2 <> n then
          Error "Two_card array length mismatch"
        else
          let rec loop i =
            if i = n then Ok ()
            else
              let a = c1.(i) in
              let b = c2.(i) in
              if not (is_valid_card a && is_valid_card b) then
                Error "Two_card index out of range"
              else if a = b then Error "Two_card contains duplicate card"
              else
                let m = (1 lsl a) lor (1 lsl b) in
                if d.card_masks.(i) <> m then Error "Two_card mask mismatch"
                else if (m land lnot deck_mask) <> 0 then
                  Error "Hand card outside deck_mask"
                else loop (i + 1)
          in
          loop 0
    in
    expected_ok

let validate_range ~label ~num_hands (r : float array) : (unit, string) result =
  if Array.length r <> num_hands then
    Error (Printf.sprintf "%s length mismatch" label)
  else
    let rec loop i =
      if i = num_hands then Ok ()
      else if not (is_nonneg_finite r.(i)) then
        Error (Printf.sprintf "%s contains non-finite or negative weight" label)
      else loop (i + 1)
    in
    loop 0

let validate_showdown_specs ~deck_mask ~num_hands (specs : showdown_spec array) :
    (unit, string) result =
  let n = Array.length specs in
  let rec loop i =
    if i = n then Ok ()
    else
      let s = specs.(i) in
      if not (valid_mask s.blocked_mask) then
        Error "showdown_spec blocked_mask invalid"
      else if (s.blocked_mask land lnot deck_mask) <> 0 then
        Error "showdown_spec blocked_mask outside deck_mask"
      else if Array.length s.hand_ranks <> num_hands then
        Error "showdown_spec hand_ranks length mismatch"
      else loop (i + 1)
  in
  loop 0

let validate (spec : t) : (unit, string) result =
  if spec.name = "" then Error "Game_spec name must be non-empty"
  else if not (valid_mask spec.deck_mask && spec.deck_mask > 0) then
    Error "deck_mask must be a positive valid bitmask"
  else if
    not (valid_mask spec.root_blocked_mask)
    || (spec.root_blocked_mask land lnot spec.deck_mask) <> 0
  then Error "root_blocked_mask must be a subset of deck_mask"
  else if not (is_nonneg_finite spec.dead_pot) then
    Error "dead_pot must be finite and >= 0"
  else if
    not
      (is_nonneg_finite spec.initial_commit_p0
      && is_nonneg_finite spec.initial_commit_p1)
  then Error "initial_commit must be finite and >= 0"
  else if not (is_pos_finite spec.big_blind) then
    Error "big_blind must be finite and > 0"
  else
    match validate_domain ~deck_mask:spec.deck_mask spec.domain with
    | Error _ as e -> e
    | Ok () -> (
      let num_hands = spec.domain.num_hands in
      match
        validate_range ~label:"initial_range_p0" ~num_hands spec.initial_range_p0
      with
      | Error _ as e -> e
      | Ok () -> (
        match
          validate_range ~label:"initial_range_p1" ~num_hands
            spec.initial_range_p1
        with
        | Error _ as e -> e
        | Ok () -> (
          match
            validate_showdown_specs ~deck_mask:spec.deck_mask ~num_hands
              spec.showdown_specs
          with
          | Error _ as e -> e
          | Ok () ->
            let num_tables = Array.length spec.showdown_specs in
            let half_dead = 0.5 *. spec.dead_pot in
            let min_showdown_commit =
              Float.max spec.initial_commit_p0 spec.initial_commit_p1
            in
            let rec check_tree path_mask = function
              | Fold { folder; commit_p0; commit_p1 } ->
                if
                  not (is_nonneg_finite commit_p0 && is_nonneg_finite commit_p1)
                then Error "Fold commitments must be finite and >= 0"
                else if
                  commit_p0 < spec.initial_commit_p0
                  || commit_p1 < spec.initial_commit_p1
                then Error "Fold commitments cannot be less than initial_commit"
                else begin
                  match folder with
                  | P0 ->
                    if commit_p0 > commit_p1 then
                      Error "Fold by P0 requires commit_p0 <= commit_p1"
                    else if not (Float.is_finite (half_dead +. commit_p0)) then
                      Error "Fold stake overflows binary64"
                    else Ok ()
                  | P1 ->
                    if commit_p1 > commit_p0 then
                      Error "Fold by P1 requires commit_p1 <= commit_p0"
                    else if not (Float.is_finite (half_dead +. commit_p1)) then
                      Error "Fold stake overflows binary64"
                    else Ok ()
                end
              | Showdown { table_id; commit } ->
                if table_id < 0 || table_id >= num_tables then
                  Error "Showdown table_id out of bounds"
                else if not (is_nonneg_finite commit) then
                  Error "Showdown commit must be finite and >= 0"
                else if commit < min_showdown_commit then
                  Error "Showdown commit cannot be less than max initial_commit"
                else if not (Float.is_finite (half_dead +. commit)) then
                  Error "Showdown stake overflows binary64"
                else if spec.showdown_specs.(table_id).blocked_mask <> path_mask
                then
                  Error
                    "Showdown table blocked_mask does not match accumulated path board mask"
                else Ok ()
              | Chance branches -> (
                match
                  validate_physical_chance ~deck_mask:spec.deck_mask
                    ~card_masks:spec.domain.card_masks ~path_mask branches
                with
                | Error _ as e -> e
                | Ok () ->
                  let rec check_branches = function
                    | [] -> Ok ()
                    | b :: rest -> (
                      match
                        check_tree (path_mask lor b.blocked_mask) b.next
                      with
                      | Error _ as e -> e
                      | Ok () -> check_branches rest)
                  in
                  check_branches branches)
              | Decision { player = _; actions } ->
                if actions = [] then
                  Error "Decision node must have at least one action"
                else if
                  not (has_unique_nonempty_labels (List.map fst actions))
                then Error "Decision actions must have unique non-empty labels"
                else
                  let rec check_actions = function
                    | [] -> Ok ()
                    | (_, next) :: rest -> (
                      match check_tree path_mask next with
                      | Error _ as e -> e
                      | Ok () -> check_actions rest)
                  in
                  check_actions actions
            in
            check_tree spec.root_blocked_mask spec.root)))

let terminal_payoff_p0 ~(dead_pot : float) ~(cmp : int) (n : node) : float =
  let half_dead = 0.5 *. dead_pot in
  match n with
  | Fold { folder = P0; commit_p0; _ } -> -. (half_dead +. commit_p0)
  | Fold { folder = P1; commit_p1; _ } -> half_dead +. commit_p1
  | Showdown { commit; _ } ->
    let stake = half_dead +. commit in
    if cmp > 0 then stake else if cmp < 0 then -. stake else 0.0
  | Chance _ | Decision _ ->
    invalid_arg "Game_spec.terminal_payoff_p0: non-terminal node"
