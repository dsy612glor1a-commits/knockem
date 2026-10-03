(* lib/terminal.ml *)

type kernel =
  | Naive_pairwise_n2
  | Two_pass_linear
  | Frb_one_pass

let zero_slice (arr : Float.Array.t) ~(off : int) ~(len : int) : unit =
  for i = 0 to len - 1 do
    Float.Array.unsafe_set arr (off + i) 0.0
  done

let preaggregate_blockers (a : Arena.t) (ws : Arena.workspace) ~(reach_lvl : int) : unit =
  let h_len = a.Arena.num_hands in
  let r_off = reach_lvl * h_len in
  let b_off = reach_lvl * 52 in
  let opp_reach = ws.Arena.opp_cfv_reach in
  let rb = ws.Arena.reach_blocker in
  let c1_arr = a.Arena.hand_c1 in
  let c2_arr = a.Arena.hand_c2 in
  let two_cards = a.Arena.cards_per_hand = 2 in
  zero_slice rb ~off:b_off ~len:52;
  let s_all = ref 0.0 in
  if two_cards then begin
    for opp = 0 to h_len - 1 do
      let q = Float.Array.unsafe_get opp_reach (r_off + opp) in
      if q > 0.0 then begin
        s_all := !s_all +. q;
        let i1 = b_off + Array.unsafe_get c1_arr opp in
        let i2 = b_off + Array.unsafe_get c2_arr opp in
        Float.Array.unsafe_set rb i1 (Float.Array.unsafe_get rb i1 +. q);
        Float.Array.unsafe_set rb i2 (Float.Array.unsafe_get rb i2 +. q)
      end
    done
  end
  else begin
    for opp = 0 to h_len - 1 do
      let q = Float.Array.unsafe_get opp_reach (r_off + opp) in
      if q > 0.0 then begin
        s_all := !s_all +. q;
        let i1 = b_off + Array.unsafe_get c1_arr opp in
        Float.Array.unsafe_set rb i1 (Float.Array.unsafe_get rb i1 +. q)
      end
    done
  end;
  Float.Array.unsafe_set ws.Arena.reach_total reach_lvl !s_all

let[@inline] eval_fold_naive
    (a : Arena.t)
    (ws : Arena.workspace)
    ~(signed_stake : float)
    ~(board_mask : int)
    ~(r_off : int)
    ~(out_off : int) : unit =
  let h_len = a.Arena.num_hands in
  let hand_mask = a.Arena.hand_mask in
  let opp_reach = ws.Arena.opp_cfv_reach in
  let cfv = ws.Arena.cfv_pool in
  for h = 0 to h_len - 1 do
    let m_h = Array.unsafe_get hand_mask h in
    if (m_h land board_mask) <> 0 then
      Float.Array.unsafe_set cfv (out_off + h) 0.0
    else begin
      let acc = ref 0.0 in
      for opp = 0 to h_len - 1 do
        let q = Float.Array.unsafe_get opp_reach (r_off + opp) in
        if q > 0.0 && (m_h land Array.unsafe_get hand_mask opp) = 0 then
          acc := !acc +. q
      done;
      Float.Array.unsafe_set cfv (out_off + h) (signed_stake *. !acc)
    end
  done

let[@inline] eval_fold_two_pass
    (a : Arena.t)
    (ws : Arena.workspace)
    ~(signed_stake : float)
    ~(board_mask : int)
    ~(r_off : int)
    ~(out_off : int) : unit =
  let h_len = a.Arena.num_hands in
  let hand_mask = a.Arena.hand_mask in
  let c1_arr = a.Arena.hand_c1 in
  let c2_arr = a.Arena.hand_c2 in
  let two_cards = a.Arena.cards_per_hand = 2 in
  let opp_reach = ws.Arena.opp_cfv_reach in
  let blocker = ws.Arena.blocker in
  let cfv = ws.Arena.cfv_pool in
  zero_slice blocker ~off:0 ~len:52;
  let s_all = ref 0.0 in
  if two_cards then begin
    for opp = 0 to h_len - 1 do
      let q = Float.Array.unsafe_get opp_reach (r_off + opp) in
      if q > 0.0 then begin
        s_all := !s_all +. q;
        let c1 = Array.unsafe_get c1_arr opp in
        let c2 = Array.unsafe_get c2_arr opp in
        Float.Array.unsafe_set blocker c1 (Float.Array.unsafe_get blocker c1 +. q);
        Float.Array.unsafe_set blocker c2 (Float.Array.unsafe_get blocker c2 +. q)
      end
    done;
    let total = !s_all in
    for h = 0 to h_len - 1 do
      if (Array.unsafe_get hand_mask h land board_mask) <> 0 then
        Float.Array.unsafe_set cfv (out_off + h) 0.0
      else begin
        let c1 = Array.unsafe_get c1_arr h in
        let c2 = Array.unsafe_get c2_arr h in
        let q_self = Float.Array.unsafe_get opp_reach (r_off + h) in
        let q_valid =
          total
          -. Float.Array.unsafe_get blocker c1
          -. Float.Array.unsafe_get blocker c2
          +. q_self
        in
        Float.Array.unsafe_set cfv (out_off + h) (signed_stake *. q_valid)
      end
    done
  end
  else begin
    for opp = 0 to h_len - 1 do
      let q = Float.Array.unsafe_get opp_reach (r_off + opp) in
      if q > 0.0 then begin
        s_all := !s_all +. q;
        let c1 = Array.unsafe_get c1_arr opp in
        Float.Array.unsafe_set blocker c1 (Float.Array.unsafe_get blocker c1 +. q)
      end
    done;
    let total = !s_all in
    for h = 0 to h_len - 1 do
      if (Array.unsafe_get hand_mask h land board_mask) <> 0 then
        Float.Array.unsafe_set cfv (out_off + h) 0.0
      else begin
        let c1 = Array.unsafe_get c1_arr h in
        let q_valid = total -. Float.Array.unsafe_get blocker c1 in
        Float.Array.unsafe_set cfv (out_off + h) (signed_stake *. q_valid)
      end
    done
  end

let[@inline] eval_fold_frb
    (a : Arena.t)
    (ws : Arena.workspace)
    ~(signed_stake : float)
    ~(board_mask : int)
    ~(reach_lvl : int)
    ~(r_off : int)
    ~(out_off : int) : unit =
  let h_len = a.Arena.num_hands in
  let hand_mask = a.Arena.hand_mask in
  let c1_arr = a.Arena.hand_c1 in
  let c2_arr = a.Arena.hand_c2 in
  let two_cards = a.Arena.cards_per_hand = 2 in
  let opp_reach = ws.Arena.opp_cfv_reach in
  let rb = ws.Arena.reach_blocker in
  let b_off = reach_lvl * 52 in
  let total = Float.Array.unsafe_get ws.Arena.reach_total reach_lvl in
  let cfv = ws.Arena.cfv_pool in
  if two_cards then begin
    for h = 0 to h_len - 1 do
      if (Array.unsafe_get hand_mask h land board_mask) <> 0 then
        Float.Array.unsafe_set cfv (out_off + h) 0.0
      else begin
        let c1 = Array.unsafe_get c1_arr h in
        let c2 = Array.unsafe_get c2_arr h in
        let q_self = Float.Array.unsafe_get opp_reach (r_off + h) in
        let q_valid =
          total
          -. Float.Array.unsafe_get rb (b_off + c1)
          -. Float.Array.unsafe_get rb (b_off + c2)
          +. q_self
        in
        Float.Array.unsafe_set cfv (out_off + h) (signed_stake *. q_valid)
      end
    done
  end
  else begin
    for h = 0 to h_len - 1 do
      if (Array.unsafe_get hand_mask h land board_mask) <> 0 then
        Float.Array.unsafe_set cfv (out_off + h) 0.0
      else begin
        let c1 = Array.unsafe_get c1_arr h in
        let q_valid = total -. Float.Array.unsafe_get rb (b_off + c1) in
        Float.Array.unsafe_set cfv (out_off + h) (signed_stake *. q_valid)
      end
    done
  end

let eval_fold
    ~(kernel : kernel)
    (a : Arena.t)
    (ws : Arena.workspace)
    ~(traverser : int)
    ~(node_id : int)
    ~(reach_lvl : int)
    ~(out_off : int) : unit =
  let scale = Float.Array.unsafe_get ws.Arena.scalars Arena.scalar_stake_scale in
  let stake = Float.Array.unsafe_get a.Arena.node_stake node_id *. scale in
  let kind = Array.unsafe_get a.Arena.node_kind node_id in
  let folder = if kind = Arena.kind_fold_p0 then 0 else 1 in
  let signed_stake = if folder = traverser then -.stake else stake in
  let board_mask = Array.unsafe_get a.Arena.node_board_mask node_id in
  let r_off = reach_lvl * a.Arena.num_hands in
  match kernel with
  | Naive_pairwise_n2 ->
    eval_fold_naive a ws ~signed_stake ~board_mask ~r_off ~out_off
  | Two_pass_linear ->
    eval_fold_two_pass a ws ~signed_stake ~board_mask ~r_off ~out_off
  | Frb_one_pass ->
    eval_fold_frb a ws ~signed_stake ~board_mask ~reach_lvl ~r_off ~out_off

let[@inline] eval_showdown_naive
    (a : Arena.t)
    (ws : Arena.workspace)
    ~(eff_stake : float)
    ~(st : Arena.showdown_table)
    ~(r_off : int)
    ~(out_off : int) : unit =
  let h_len = a.Arena.num_hands in
  let hand_mask = a.Arena.hand_mask in
  let board_mask = st.Arena.blocked_mask in
  let ranks = st.Arena.raw_ranks in
  let opp_reach = ws.Arena.opp_cfv_reach in
  let cfv = ws.Arena.cfv_pool in
  for h = 0 to h_len - 1 do
    let m_h = Array.unsafe_get hand_mask h in
    if (m_h land board_mask) <> 0 then
      Float.Array.unsafe_set cfv (out_off + h) 0.0
    else begin
      let r_h = Array.unsafe_get ranks h in
      let acc = ref 0.0 in
      for opp = 0 to h_len - 1 do
        let q = Float.Array.unsafe_get opp_reach (r_off + opp) in
        if q > 0.0 && (m_h land Array.unsafe_get hand_mask opp) = 0 then begin
          let r_opp = Array.unsafe_get ranks opp in
          if r_h > r_opp then acc := !acc +. q
          else if r_h < r_opp then acc := !acc -. q
        end
      done;
      Float.Array.unsafe_set cfv (out_off + h) (eff_stake *. !acc)
    end
  done

let[@inline] eval_showdown_two_pass
    (a : Arena.t)
    (ws : Arena.workspace)
    ~(eff_stake : float)
    ~(st : Arena.showdown_table)
    ~(r_off : int)
    ~(out_off : int) : unit =
  let h_len = a.Arena.num_hands in
  let c1_arr = a.Arena.hand_c1 in
  let c2_arr = a.Arena.hand_c2 in
  let two_cards = a.Arena.cards_per_hand = 2 in
  let sorted = st.Arena.sorted_hands in
  let bounds = st.Arena.bucket_bounds in
  let n_buckets = st.Arena.num_buckets in
  let opp_reach = ws.Arena.opp_cfv_reach in
  let blocker = ws.Arena.blocker in
  let cfv = ws.Arena.cfv_pool in
  zero_slice cfv ~off:out_off ~len:h_len;
  (* Pass 1: strictly weaker prefix -> Q_win *)
  zero_slice blocker ~off:0 ~len:52;
  let s_lt = ref 0.0 in
  if two_cards then begin
    for b = 0 to n_buckets - 1 do
      let start_i = Array.unsafe_get bounds b in
      let stop_i = Array.unsafe_get bounds (b + 1) in
      let pref = !s_lt in
      for i = start_i to stop_i - 1 do
        let h = Array.unsafe_get sorted i in
        let c1 = Array.unsafe_get c1_arr h in
        let c2 = Array.unsafe_get c2_arr h in
        let q_win =
          pref -. Float.Array.unsafe_get blocker c1 -. Float.Array.unsafe_get blocker c2
        in
        Float.Array.unsafe_set cfv (out_off + h) q_win
      done;
      for i = start_i to stop_i - 1 do
        let h = Array.unsafe_get sorted i in
        let q = Float.Array.unsafe_get opp_reach (r_off + h) in
        if q > 0.0 then begin
          s_lt := !s_lt +. q;
          let c1 = Array.unsafe_get c1_arr h in
          let c2 = Array.unsafe_get c2_arr h in
          Float.Array.unsafe_set blocker c1 (Float.Array.unsafe_get blocker c1 +. q);
          Float.Array.unsafe_set blocker c2 (Float.Array.unsafe_get blocker c2 +. q)
        end
      done
    done;
    (* Pass 2: strictly stronger suffix -> Q_lose & final payoff *)
    zero_slice blocker ~off:0 ~len:52;
    let s_gt = ref 0.0 in
    for b = n_buckets - 1 downto 0 do
      let start_i = Array.unsafe_get bounds b in
      let stop_i = Array.unsafe_get bounds (b + 1) in
      let suff = !s_gt in
      for i = start_i to stop_i - 1 do
        let h = Array.unsafe_get sorted i in
        let c1 = Array.unsafe_get c1_arr h in
        let c2 = Array.unsafe_get c2_arr h in
        let q_lose =
          suff -. Float.Array.unsafe_get blocker c1 -. Float.Array.unsafe_get blocker c2
        in
        let q_win = Float.Array.unsafe_get cfv (out_off + h) in
        Float.Array.unsafe_set cfv (out_off + h) (eff_stake *. (q_win -. q_lose))
      done;
      for i = start_i to stop_i - 1 do
        let h = Array.unsafe_get sorted i in
        let q = Float.Array.unsafe_get opp_reach (r_off + h) in
        if q > 0.0 then begin
          s_gt := !s_gt +. q;
          let c1 = Array.unsafe_get c1_arr h in
          let c2 = Array.unsafe_get c2_arr h in
          Float.Array.unsafe_set blocker c1 (Float.Array.unsafe_get blocker c1 +. q);
          Float.Array.unsafe_set blocker c2 (Float.Array.unsafe_get blocker c2 +. q)
        end
      done
    done
  end
  else begin
    for b = 0 to n_buckets - 1 do
      let start_i = Array.unsafe_get bounds b in
      let stop_i = Array.unsafe_get bounds (b + 1) in
      let pref = !s_lt in
      for i = start_i to stop_i - 1 do
        let h = Array.unsafe_get sorted i in
        let c1 = Array.unsafe_get c1_arr h in
        let q_win = pref -. Float.Array.unsafe_get blocker c1 in
        Float.Array.unsafe_set cfv (out_off + h) q_win
      done;
      for i = start_i to stop_i - 1 do
        let h = Array.unsafe_get sorted i in
        let q = Float.Array.unsafe_get opp_reach (r_off + h) in
        if q > 0.0 then begin
          s_lt := !s_lt +. q;
          let c1 = Array.unsafe_get c1_arr h in
          Float.Array.unsafe_set blocker c1 (Float.Array.unsafe_get blocker c1 +. q)
        end
      done
    done;
    zero_slice blocker ~off:0 ~len:52;
    let s_gt = ref 0.0 in
    for b = n_buckets - 1 downto 0 do
      let start_i = Array.unsafe_get bounds b in
      let stop_i = Array.unsafe_get bounds (b + 1) in
      let suff = !s_gt in
      for i = start_i to stop_i - 1 do
        let h = Array.unsafe_get sorted i in
        let c1 = Array.unsafe_get c1_arr h in
        let q_lose = suff -. Float.Array.unsafe_get blocker c1 in
        let q_win = Float.Array.unsafe_get cfv (out_off + h) in
        Float.Array.unsafe_set cfv (out_off + h) (eff_stake *. (q_win -. q_lose))
      done;
      for i = start_i to stop_i - 1 do
        let h = Array.unsafe_get sorted i in
        let q = Float.Array.unsafe_get opp_reach (r_off + h) in
        if q > 0.0 then begin
          s_gt := !s_gt +. q;
          let c1 = Array.unsafe_get c1_arr h in
          Float.Array.unsafe_set blocker c1 (Float.Array.unsafe_get blocker c1 +. q)
        end
      done
    done
  end

(* Single-pass Fast-Range-Blocker Showdown:
   Uses Q_win - Q_lose = 2 * Q_win + Q_tie - Q_valid with pre-aggregated
   [ws.reach_total.(reach_lvl)] and [ws.reach_blocker.(reach_lvl * 52 ..)]. *)
let[@inline] eval_showdown_frb
    (a : Arena.t)
    (ws : Arena.workspace)
    ~(eff_stake : float)
    ~(st : Arena.showdown_table)
    ~(reach_lvl : int)
    ~(r_off : int)
    ~(out_off : int) : unit =
  let h_len = a.Arena.num_hands in
  let c1_arr = a.Arena.hand_c1 in
  let c2_arr = a.Arena.hand_c2 in
  let two_cards = a.Arena.cards_per_hand = 2 in
  let sorted = st.Arena.sorted_hands in
  let bounds = st.Arena.bucket_bounds in
  let n_buckets = st.Arena.num_buckets in
  let opp_reach = ws.Arena.opp_cfv_reach in
  let blocker = ws.Arena.blocker in
  let bucket_blocker = ws.Arena.bucket_blocker in
  let rb = ws.Arena.reach_blocker in
  let b_off = reach_lvl * 52 in
  let total = Float.Array.unsafe_get ws.Arena.reach_total reach_lvl in
  let cfv = ws.Arena.cfv_pool in
  zero_slice cfv ~off:out_off ~len:h_len;
  zero_slice blocker ~off:0 ~len:52;
  zero_slice bucket_blocker ~off:0 ~len:52;
  let s_lt = ref 0.0 in
  if two_cards then begin
    for b = 0 to n_buckets - 1 do
      let start_i = Array.unsafe_get bounds b in
      let stop_i = Array.unsafe_get bounds (b + 1) in
      let pref = !s_lt in
      let b_tot = ref 0.0 in
      for i = start_i to stop_i - 1 do
        let h = Array.unsafe_get sorted i in
        let q = Float.Array.unsafe_get opp_reach (r_off + h) in
        if q > 0.0 then begin
          b_tot := !b_tot +. q;
          let c1 = Array.unsafe_get c1_arr h in
          let c2 = Array.unsafe_get c2_arr h in
          Float.Array.unsafe_set bucket_blocker c1 (Float.Array.unsafe_get bucket_blocker c1 +. q);
          Float.Array.unsafe_set bucket_blocker c2 (Float.Array.unsafe_get bucket_blocker c2 +. q)
        end
      done;
      let bt = !b_tot in
      for i = start_i to stop_i - 1 do
        let h = Array.unsafe_get sorted i in
        let c1 = Array.unsafe_get c1_arr h in
        let c2 = Array.unsafe_get c2_arr h in
        let q_self = Float.Array.unsafe_get opp_reach (r_off + h) in
        let q_win =
          pref -. Float.Array.unsafe_get blocker c1 -. Float.Array.unsafe_get blocker c2
        in
        let q_tie =
          bt
          -. Float.Array.unsafe_get bucket_blocker c1
          -. Float.Array.unsafe_get bucket_blocker c2
          +. q_self
        in
        let q_valid =
          total
          -. Float.Array.unsafe_get rb (b_off + c1)
          -. Float.Array.unsafe_get rb (b_off + c2)
          +. q_self
        in
        Float.Array.unsafe_set
          cfv
          (out_off + h)
          (eff_stake *. ((2.0 *. q_win) +. q_tie -. q_valid))
      done;
      if bt > 0.0 then begin
        s_lt := pref +. bt;
        for i = start_i to stop_i - 1 do
          let h = Array.unsafe_get sorted i in
          let q = Float.Array.unsafe_get opp_reach (r_off + h) in
          if q > 0.0 then begin
            let c1 = Array.unsafe_get c1_arr h in
            let c2 = Array.unsafe_get c2_arr h in
            Float.Array.unsafe_set blocker c1 (Float.Array.unsafe_get blocker c1 +. q);
            Float.Array.unsafe_set blocker c2 (Float.Array.unsafe_get blocker c2 +. q);
            Float.Array.unsafe_set bucket_blocker c1 0.0;
            Float.Array.unsafe_set bucket_blocker c2 0.0
          end
        done
      end
    done
  end
  else begin
    for b = 0 to n_buckets - 1 do
      let start_i = Array.unsafe_get bounds b in
      let stop_i = Array.unsafe_get bounds (b + 1) in
      let pref = !s_lt in
      let b_tot = ref 0.0 in
      for i = start_i to stop_i - 1 do
        let h = Array.unsafe_get sorted i in
        let q = Float.Array.unsafe_get opp_reach (r_off + h) in
        if q > 0.0 then begin
          b_tot := !b_tot +. q;
          let c1 = Array.unsafe_get c1_arr h in
          Float.Array.unsafe_set bucket_blocker c1 (Float.Array.unsafe_get bucket_blocker c1 +. q)
        end
      done;
      let bt = !b_tot in
      for i = start_i to stop_i - 1 do
        let h = Array.unsafe_get sorted i in
        let c1 = Array.unsafe_get c1_arr h in
        let q_win = pref -. Float.Array.unsafe_get blocker c1 in
        let q_tie = bt -. Float.Array.unsafe_get bucket_blocker c1 in
        let q_valid = total -. Float.Array.unsafe_get rb (b_off + c1) in
        Float.Array.unsafe_set
          cfv
          (out_off + h)
          (eff_stake *. ((2.0 *. q_win) +. q_tie -. q_valid))
      done;
      if bt > 0.0 then begin
        s_lt := pref +. bt;
        for i = start_i to stop_i - 1 do
          let h = Array.unsafe_get sorted i in
          let q = Float.Array.unsafe_get opp_reach (r_off + h) in
          if q > 0.0 then begin
            let c1 = Array.unsafe_get c1_arr h in
            Float.Array.unsafe_set blocker c1 (Float.Array.unsafe_get blocker c1 +. q);
            Float.Array.unsafe_set bucket_blocker c1 0.0
          end
        done
      end
    done
  end

let eval_showdown
    ~(kernel : kernel)
    (a : Arena.t)
    (ws : Arena.workspace)
    ~(node_id : int)
    ~(reach_lvl : int)
    ~(out_off : int) : unit =
  let scale = Float.Array.unsafe_get ws.Arena.scalars Arena.scalar_stake_scale in
  let eff_stake = Float.Array.unsafe_get a.Arena.node_stake node_id *. scale in
  let table_id = Array.unsafe_get a.Arena.node_edge_start node_id in
  let st = Array.unsafe_get a.Arena.showdown_tables table_id in
  let r_off = reach_lvl * a.Arena.num_hands in
  match kernel with
  | Naive_pairwise_n2 ->
    eval_showdown_naive a ws ~eff_stake ~st ~r_off ~out_off
  | Two_pass_linear ->
    eval_showdown_two_pass a ws ~eff_stake ~st ~r_off ~out_off
  | Frb_one_pass ->
    eval_showdown_frb a ws ~eff_stake ~st ~reach_lvl ~r_off ~out_off
