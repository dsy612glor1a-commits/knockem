(* lib/range_parser.ml *)

let rank_of_char = function
  | '2' -> 0
  | '3' -> 1
  | '4' -> 2
  | '5' -> 3
  | '6' -> 4
  | '7' -> 5
  | '8' -> 6
  | '9' -> 7
  | 'T' | 't' -> 8
  | 'J' | 'j' -> 9
  | 'Q' | 'q' -> 10
  | 'K' | 'k' -> 11
  | 'A' | 'a' -> 12
  | c -> invalid_arg (Printf.sprintf "Range_parser: invalid rank '%c'" c)

let is_suit_char = function
  | 'c' | 'C' | 'd' | 'D' | 'h' | 'H' | 's' | 'S' -> true
  | _ -> false

type suit_filter =
  | Any
  | Suited
  | Offsuit

let parse_hand_class (s : string) : int * int * suit_filter =
  let len = String.length s in
  if len < 2 || len > 3 then
    invalid_arg ("Range_parser: invalid hand class " ^ s);
  let r0 = rank_of_char s.[0] in
  let r1 = rank_of_char s.[1] in
  let hi, lo = if r0 >= r1 then (r0, r1) else (r1, r0) in
  if len = 2 then (hi, lo, Any)
  else
    match s.[2] with
    | 's' | 'S' ->
      if hi = lo then invalid_arg ("Range_parser: pocket pair cannot be suited: " ^ s);
      (hi, lo, Suited)
    | 'o' | 'O' ->
      if hi = lo then invalid_arg ("Range_parser: pocket pair cannot be offsuit: " ^ s);
      (hi, lo, Offsuit)
    | _ -> invalid_arg ("Range_parser: invalid suit qualifier in " ^ s)

let apply_class
    (pairs : (Card.t * Card.t) array)
    (weights : float array)
    ~(hi : int)
    ~(lo : int)
    ~(sf : suit_filter)
    ~(w : float) : unit =
  let n = Array.length pairs in
  for i = 0 to n - 1 do
    let c1, c2 = pairs.(i) in
    let r1 = Card.rank c1 and r2 = Card.rank c2 in
    let p_hi, p_lo = if r1 >= r2 then (r1, r2) else (r2, r1) in
    if p_hi = hi && p_lo = lo then begin
      let same_suit = Card.suit c1 = Card.suit c2 in
      let matched =
        match sf with
        | Any -> true
        | Suited -> same_suit
        | Offsuit -> not same_suit
      in
      if matched then weights.(i) <- w
    end
  done

let apply_exact_combo
    (pairs : (Card.t * Card.t) array)
    (weights : float array)
    ~(c_a : Card.t)
    ~(c_b : Card.t)
    ~(w : float) : unit =
  if c_a = c_b then invalid_arg "Range_parser: duplicate card in exact combo";
  let x, y = if c_a < c_b then (c_a, c_b) else (c_b, c_a) in
  let n = Array.length pairs in
  for i = 0 to n - 1 do
    let p1, p2 = pairs.(i) in
    if p1 = x && p2 = y then weights.(i) <- w
  done

let apply_token (pairs : (Card.t * Card.t) array) (weights : float array) (raw : string) : unit =
  let body, w =
    match String.split_on_char ':' raw with
    | [ b ] -> (b, 1.0)
    | [ b; ws ] ->
      let v =
        try Float.of_string ws
        with Failure _ -> invalid_arg ("Range_parser: invalid weight " ^ ws)
      in
      if not (Float.is_finite v && v >= 0.0 && v <= 1.0) then
        invalid_arg ("Range_parser: weight must be in [0.0, 1.0], got " ^ ws);
      (b, v)
    | _ -> invalid_arg ("Range_parser: malformed token " ^ raw)
  in
  let len = String.length body in
  if len = 0 then invalid_arg "Range_parser: empty hand token";
  (* Exact 4-char combo, e.g. "AsKd" *)
  if len = 4 && is_suit_char body.[1] && is_suit_char body.[3] then begin
    let c_a = Card.of_string (String.sub body 0 2) in
    let c_b = Card.of_string (String.sub body 2 2) in
    apply_exact_combo pairs weights ~c_a ~c_b ~w
  end
  (* Dash range, e.g. "QQ-99" or "AQs-ATs" *)
  else if String.contains body '-' then begin
    match String.split_on_char '-' body with
    | [ lhs; rhs ] ->
      let hi1, lo1, sf1 = parse_hand_class lhs in
      let hi2, lo2, sf2 = parse_hand_class rhs in
      if sf1 <> sf2 then
        invalid_arg ("Range_parser: mismatched suit qualifiers in range " ^ body);
      if hi1 = lo1 && hi2 = lo2 then begin
        let r_min = Int.min hi1 hi2 and r_max = Int.max hi1 hi2 in
        for r = r_min to r_max do
          apply_class pairs weights ~hi:r ~lo:r ~sf:Any ~w
        done
      end
      else if hi1 = hi2 then begin
        let l_min = Int.min lo1 lo2 and l_max = Int.max lo1 lo2 in
        for l = l_min to l_max do
          apply_class pairs weights ~hi:hi1 ~lo:l ~sf:sf1 ~w
        done
      end
      else
        invalid_arg ("Range_parser: unsupported dash range " ^ body)
    | _ -> invalid_arg ("Range_parser: malformed dash range " ^ body)
  end
  (* Plus range, e.g. "JJ+" or "ATs+" *)
  else if body.[len - 1] = '+' then begin
    let base = String.sub body 0 (len - 1) in
    let hi, lo, sf = parse_hand_class base in
    if hi = lo then
      for r = hi to 12 do
        apply_class pairs weights ~hi:r ~lo:r ~sf:Any ~w
      done
    else
      for l = lo to hi - 1 do
        apply_class pairs weights ~hi ~lo:l ~sf ~w
      done
  end
  else begin
    let hi, lo, sf = parse_hand_class body in
    apply_class pairs weights ~hi ~lo ~sf ~w
  end

let split_tokens (s : string) : string list =
  let n = String.length s in
  let rec loop i acc =
    if i >= n then List.rev acc
    else
      match s.[i] with
      | ',' | ' ' | '\t' | '\n' | '\r' -> loop (i + 1) acc
      | _ ->
        let j = ref (i + 1) in
        while
          !j < n
          &&
          match s.[!j] with
          | ',' | ' ' | '\t' | '\n' | '\r' -> false
          | _ -> true
        do
          incr j
        done;
        loop !j (String.sub s i (!j - i) :: acc)
  in
  loop 0 []

let parse ~(board_mask : Card.mask) (spec : string) : float array =
  if board_mask < 0 || (board_mask land lnot Card.full_deck_mask) <> 0
     || Card.popcount board_mask > 5
  then
    invalid_arg "Range_parser.parse: board_mask must contain 0..5 valid cards";
  let pairs = Card.valid_hole_pairs ~board_mask in
  let weights = Array.make (Array.length pairs) 0.0 in
  List.iter (apply_token pairs weights) (split_tokens spec);
  weights

let parse_for_board ~(board : string list) (spec : string) : float array =
  if List.length board > 5 then
    invalid_arg "Range_parser.parse_for_board: expected at most 5 board cards";
  parse ~board_mask:(Card.mask_of_string_list board) spec

let stats (weights : float array) : int * float =
  let active = ref 0 in
  let sum = ref 0.0 in
  for i = 0 to Array.length weights - 1 do
    let w = weights.(i) in
    if w > 0.0 then begin
      incr active;
      sum := !sum +. w
    end
  done;
  (!active, !sum)
