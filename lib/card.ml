(* lib/card.ml *)

let () = assert (Sys.int_size >= 63)

type t = int
type mask = int

let full_deck_mask = (1 lsl 52) - 1

let cat_high_card = 0
let cat_one_pair = 1
let cat_two_pair = 2
let cat_three_of_a_kind = 3
let cat_straight = 4
let cat_flush = 5
let cat_full_house = 6
let cat_four_of_a_kind = 7
let cat_straight_flush = 8

let rank_chars = "23456789TJQKA"
let suit_chars = "cdhs"

let nibble_popcount =
  [| 0; 1; 1; 2; 1; 2; 2; 3; 1; 2; 2; 3; 2; 3; 3; 4 |]

let make ~(rank : int) ~(suit : int) : t =
  if rank < 0 || rank >= 13 || suit < 0 || suit >= 4 then
    invalid_arg "Card.make: rank must be in [0..12] and suit in [0..3]";
  (rank lsl 2) lor suit

let rank (c : t) : int = c lsr 2
let suit (c : t) : int = c land 3

let bit (c : t) : mask =
  if c < 0 || c >= 52 then invalid_arg "Card.bit: card outside [0..51]";
  1 lsl c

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
  | _ -> invalid_arg "Card.of_string: invalid rank char"

let suit_of_char = function
  | 'c' | 'C' -> 0
  | 'd' | 'D' -> 1
  | 'h' | 'H' -> 2
  | 's' | 'S' -> 3
  | _ -> invalid_arg "Card.of_string: invalid suit char"

let of_string (s : string) : t =
  if String.length s <> 2 then
    invalid_arg ("Card.of_string: expected 2-char card, got " ^ s);
  make ~rank:(rank_of_char s.[0]) ~suit:(suit_of_char s.[1])

let to_string (c : t) : string =
  if c < 0 || c >= 52 then invalid_arg "Card.to_string: card outside [0..51]";
  let b = Bytes.create 2 in
  Bytes.set b 0 rank_chars.[c lsr 2];
  Bytes.set b 1 suit_chars.[c land 3];
  Bytes.unsafe_to_string b

let mask_of_list (cs : t list) : mask =
  List.fold_left
    (fun acc c ->
      let b = bit c in
      if (acc land b) <> 0 then invalid_arg "Card.mask_of_list: duplicate card";
      acc lor b)
    0
    cs

let mask_of_string_list (ss : string list) : mask =
  mask_of_list (List.map of_string ss)

let popcount (m : mask) : int =
  let v = ref m in
  let c = ref 0 in
  while !v <> 0 do
    v := !v land (!v - 1);
    incr c
  done;
  !c

let popcount13 (rm : int) : int =
  Array.unsafe_get nibble_popcount (rm land 0xf)
  + Array.unsafe_get nibble_popcount ((rm lsr 4) land 0xf)
  + Array.unsafe_get nibble_popcount ((rm lsr 8) land 0xf)
  + ((rm lsr 12) land 1)

let straight_high (rm : int) : int =
  let rec loop hi =
    if hi < 4 then
      if (rm land 0x100f) = 0x100f then 3 else -1
    else
      let pat = 0x1f lsl (hi - 4) in
      if (rm land pat) = pat then hi else loop (hi - 1)
  in
  loop 12

let top1 (rm : int) : int =
  let rec loop r =
    if r < 0 then 0
    else if (rm land (1 lsl r)) <> 0 then r
    else loop (r - 1)
  in
  loop 12

(* Packs the highest [k] set bits of 13-bit mask [rm] into [k] 4-bit nibbles,
   left-aligned inside the 20-bit kicker field [(k0<<16)|(k1<<12)|...]. *)
let pack_top_k (rm : int) ~(k : int) : int =
  let acc = ref 0 in
  let rem = ref k in
  let r = ref 12 in
  while !rem > 0 && !r >= 0 do
    if (rm land (1 lsl !r)) <> 0 then begin
      acc := (!acc lsl 4) lor !r;
      decr rem
    end;
    decr r
  done;
  !acc lsl ((5 - k) lsl 2)

let pack ~cat ~k0 ~k1 ~k2 ~k3 ~k4 : int =
  (cat lsl 20) lor (k0 lsl 16) lor (k1 lsl 12) lor (k2 lsl 8) lor (k3 lsl 4) lor k4

let eval7_mask_unchecked (m : mask) : int =
  let all_ranks = ref 0 in
  let s0 = ref 0 in
  let s1 = ref 0 in
  let s2 = ref 0 in
  let s3 = ref 0 in
  let quad = ref (-1) in
  let t1 = ref (-1) in
  let t2 = ref (-1) in
  let p1 = ref (-1) in
  let p2 = ref (-1) in
  for r = 12 downto 0 do
    let nib = (m lsr (r lsl 2)) land 0xf in
    if nib <> 0 then begin
      let rb = 1 lsl r in
      all_ranks := !all_ranks lor rb;
      if (nib land 1) <> 0 then s0 := !s0 lor rb;
      if (nib land 2) <> 0 then s1 := !s1 lor rb;
      if (nib land 4) <> 0 then s2 := !s2 lor rb;
      if (nib land 8) <> 0 then s3 := !s3 lor rb;
      match Array.unsafe_get nibble_popcount nib with
      | 4 -> quad := r
      | 3 -> if !t1 < 0 then t1 := r else if !t2 < 0 then t2 := r
      | 2 -> if !p1 < 0 then p1 := r else if !p2 < 0 then p2 := r
      | _ -> ()
    end
  done;
  let flush_rm =
    if popcount13 !s0 >= 5 then !s0
    else if popcount13 !s1 >= 5 then !s1
    else if popcount13 !s2 >= 5 then !s2
    else if popcount13 !s3 >= 5 then !s3
    else 0
  in
  if flush_rm <> 0 then begin
    let sf_hi = straight_high flush_rm in
    if sf_hi >= 0 then pack ~cat:cat_straight_flush ~k0:sf_hi ~k1:0 ~k2:0 ~k3:0 ~k4:0
    else if !quad >= 0 then
      let k = top1 (!all_ranks lxor (1 lsl !quad)) in
      pack ~cat:cat_four_of_a_kind ~k0:!quad ~k1:k ~k2:0 ~k3:0 ~k4:0
    else if !t1 >= 0 && (!t2 >= 0 || !p1 >= 0) then
      let pair_r = if !t2 > !p1 then !t2 else !p1 in
      pack ~cat:cat_full_house ~k0:!t1 ~k1:pair_r ~k2:0 ~k3:0 ~k4:0
    else
      (cat_flush lsl 20) lor pack_top_k flush_rm ~k:5
  end
  else if !quad >= 0 then
    let k = top1 (!all_ranks lxor (1 lsl !quad)) in
    pack ~cat:cat_four_of_a_kind ~k0:!quad ~k1:k ~k2:0 ~k3:0 ~k4:0
  else if !t1 >= 0 && (!t2 >= 0 || !p1 >= 0) then
    let pair_r = if !t2 > !p1 then !t2 else !p1 in
    pack ~cat:cat_full_house ~k0:!t1 ~k1:pair_r ~k2:0 ~k3:0 ~k4:0
  else begin
    let st_hi = straight_high !all_ranks in
    if st_hi >= 0 then pack ~cat:cat_straight ~k0:st_hi ~k1:0 ~k2:0 ~k3:0 ~k4:0
    else if !t1 >= 0 then
      let rem = !all_ranks lxor (1 lsl !t1) in
      (cat_three_of_a_kind lsl 20) lor (!t1 lsl 16) lor (pack_top_k rem ~k:2 lsr 4)
    else if !p1 >= 0 && !p2 >= 0 then
      let k = top1 (!all_ranks lxor (1 lsl !p1) lxor (1 lsl !p2)) in
      pack ~cat:cat_two_pair ~k0:!p1 ~k1:!p2 ~k2:k ~k3:0 ~k4:0
    else if !p1 >= 0 then
      let rem = !all_ranks lxor (1 lsl !p1) in
      (cat_one_pair lsl 20) lor (!p1 lsl 16) lor (pack_top_k rem ~k:3 lsr 4)
    else
      (cat_high_card lsl 20) lor pack_top_k !all_ranks ~k:5
  end

let eval_mask (m : mask) : int =
  if m < 0 || (m land lnot full_deck_mask) <> 0 then
    invalid_arg "Card.eval_mask: mask outside 52-card deck";
  let n = popcount m in
  if n < 5 || n > 7 then
    invalid_arg "Card.eval_mask: requires 5, 6, or 7 cards";
  eval7_mask_unchecked m

let category_of_score (score : int) : int = score lsr 20

let valid_hole_pairs ~(board_mask : mask) : (t * t) array =
  if board_mask < 0 || (board_mask land lnot full_deck_mask) <> 0 then
    invalid_arg "Card.valid_hole_pairs: invalid board_mask";
  let rem = Array.make 52 0 in
  let n_rem = ref 0 in
  for c = 0 to 51 do
    if (board_mask land (1 lsl c)) = 0 then begin
      rem.(!n_rem) <- c;
      incr n_rem
    end
  done;
  let k = !n_rem in
  let n_pairs = (k * (k - 1)) / 2 in
  let out = Array.make n_pairs (0, 0) in
  let idx = ref 0 in
  for i = 0 to k - 1 do
    let c1 = rem.(i) in
    for j = i + 1 to k - 1 do
      out.(!idx) <- (c1, rem.(j));
      incr idx
    done
  done;
  out
