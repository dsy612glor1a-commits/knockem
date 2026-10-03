(* lib/best_response.ml *)

type report = {
  ev_p0 : float;
  br_ev_p0 : float;
  br_ev_p1 : float;
  nash_conv : float;
  exploitability_chips : float;
  exploitability_mbb : float;
}

let zero_slice (arr : Float.Array.t) ~(off : int) ~(len : int) : unit =
  for i = 0 to len - 1 do
    Float.Array.unsafe_set arr (off + i) 0.0
  done

let check_strategy_length (a : Arena.t) (strategy : Float.Array.t) : unit =
  if Float.Array.length strategy <> a.Arena.total_infoset_actions then
    invalid_arg "Best_response: strategy length mismatch"

let rec traverse_eval
    ~(kernel : Terminal.kernel)
    (a : Arena.t)
    (ws : Arena.workspace)
    (strategy : Float.Array.t)
    ~(target_player : int)
    ~(is_br : bool)
    ~(u : int)
    ~(depth : int)
    ~(reach_lvl : int)
    ~(out_off : int) : unit =
  let kind = Array.unsafe_get a.Arena.node_kind u in
  if kind = Arena.kind_fold_p0 || kind = Arena.kind_fold_p1 then
    Terminal.eval_fold
      ~kernel
      a
      ws
      ~traverser:target_player
      ~node_id:u
      ~reach_lvl
      ~out_off
  else if kind = Arena.kind_showdown then
    Terminal.eval_showdown ~kernel a ws ~node_id:u ~reach_lvl ~out_off
  else if kind = Arena.kind_chance then begin
    let h_len = a.Arena.num_hands in
    let max_a = a.Arena.max_actions in
    let hand_mask = a.Arena.hand_mask in
    let e_start = Array.unsafe_get a.Arena.node_edge_start u in
    let arity = Array.unsafe_get a.Arena.node_arity u in
    let cur_r_off = reach_lvl * h_len in
    let next_lvl = reach_lvl + 1 in
    let next_r_off = next_lvl * h_len in
    let child_out_off = (depth + 1) * max_a * h_len in
    let cfv_reach = ws.Arena.opp_cfv_reach in
    let cfv = ws.Arena.cfv_pool in
    zero_slice cfv ~off:out_off ~len:h_len;
    for i = 0 to arity - 1 do
      let e = e_start + i in
      let b_mask = Array.unsafe_get a.Arena.edge_blocked_mask e in
      let c_prob = Float.Array.unsafe_get a.Arena.edge_cond_prob e in
      let child = Array.unsafe_get a.Arena.edge_target e in
      for h = 0 to h_len - 1 do
        if (Array.unsafe_get hand_mask h land b_mask) <> 0 then
          Float.Array.unsafe_set cfv_reach (next_r_off + h) 0.0
        else
          Float.Array.unsafe_set
            cfv_reach
            (next_r_off + h)
            (Float.Array.unsafe_get cfv_reach (cur_r_off + h) *. c_prob)
      done;
      if kernel = Terminal.Frb_one_pass then
        Terminal.preaggregate_blockers a ws ~reach_lvl:next_lvl;
      traverse_eval
        ~kernel
        a
        ws
        strategy
        ~target_player
        ~is_br
        ~u:child
        ~depth:(depth + 1)
        ~reach_lvl:next_lvl
        ~out_off:child_out_off;
      for h = 0 to h_len - 1 do
        if (Array.unsafe_get hand_mask h land b_mask) = 0 then
          Float.Array.unsafe_set
            cfv
            (out_off + h)
            (Float.Array.unsafe_get cfv (out_off + h)
            +. Float.Array.unsafe_get cfv (child_out_off + h))
      done
    done
  end
  else begin
    let h_len = a.Arena.num_hands in
    let max_a = a.Arena.max_actions in
    let actor = if kind = Arena.kind_decision_p0 then 0 else 1 in
    let e_start = Array.unsafe_get a.Arena.node_edge_start u in
    let arity = Array.unsafe_get a.Arena.node_arity u in
    let d_off = Array.unsafe_get a.Arena.node_data_offset u in
    let cfv = ws.Arena.cfv_pool in
    if actor = target_player then begin
      let child_base = (depth + 1) * max_a * h_len in
      for act = 0 to arity - 1 do
        let child = Array.unsafe_get a.Arena.edge_target (e_start + act) in
        traverse_eval
          ~kernel
          a
          ws
          strategy
          ~target_player
          ~is_br
          ~u:child
          ~depth:(depth + 1)
          ~reach_lvl
          ~out_off:(child_base + (act * h_len))
      done;
      let board_mask = Array.unsafe_get a.Arena.node_board_mask u in
      let hand_mask = a.Arena.hand_mask in
      if is_br then begin
        for h = 0 to h_len - 1 do
          if (Array.unsafe_get hand_mask h land board_mask) <> 0 then
            Float.Array.unsafe_set cfv (out_off + h) 0.0
          else begin
            let best = ref (Float.Array.unsafe_get cfv (child_base + h)) in
            for act = 1 to arity - 1 do
              let v = Float.Array.unsafe_get cfv (child_base + (act * h_len) + h) in
              if v > !best then best := v
            done;
            Float.Array.unsafe_set cfv (out_off + h) !best
          end
        done
      end
      else begin
        for h = 0 to h_len - 1 do
          if (Array.unsafe_get hand_mask h land board_mask) <> 0 then
            Float.Array.unsafe_set cfv (out_off + h) 0.0
          else begin
            let row = d_off + (h * arity) in
            let acc = ref 0.0 in
            for act = 0 to arity - 1 do
              let p = Float.Array.unsafe_get strategy (row + act) in
              let v = Float.Array.unsafe_get cfv (child_base + (act * h_len) + h) in
              acc := !acc +. (p *. v)
            done;
            Float.Array.unsafe_set cfv (out_off + h) !acc
          end
        done
      end
    end
    else begin
      let cur_r_off = reach_lvl * h_len in
      let next_lvl = reach_lvl + 1 in
      let next_r_off = next_lvl * h_len in
      let child_out_off = (depth + 1) * max_a * h_len in
      let cfv_reach = ws.Arena.opp_cfv_reach in
      zero_slice cfv ~off:out_off ~len:h_len;
      for act = 0 to arity - 1 do
        let child = Array.unsafe_get a.Arena.edge_target (e_start + act) in
        for h = 0 to h_len - 1 do
          let p = Float.Array.unsafe_get strategy (d_off + (h * arity) + act) in
          Float.Array.unsafe_set
            cfv_reach
            (next_r_off + h)
            (Float.Array.unsafe_get cfv_reach (cur_r_off + h) *. p)
        done;
        if kernel = Terminal.Frb_one_pass then
          Terminal.preaggregate_blockers a ws ~reach_lvl:next_lvl;
        traverse_eval
          ~kernel
          a
          ws
          strategy
          ~target_player
          ~is_br
          ~u:child
          ~depth:(depth + 1)
          ~reach_lvl:next_lvl
          ~out_off:child_out_off;
        for h = 0 to h_len - 1 do
          Float.Array.unsafe_set
            cfv
            (out_off + h)
            (Float.Array.unsafe_get cfv (out_off + h)
            +. Float.Array.unsafe_get cfv (child_out_off + h))
        done
      done
    end
  end

let eval_one_side
    ~(kernel : Terminal.kernel)
    (a : Arena.t)
    (ws : Arena.workspace)
    (strategy : Float.Array.t)
    ~(target_player : int)
    ~(is_br : bool) : float =
  let h_len = a.Arena.num_hands in
  let opp_range = if target_player = 0 then a.Arena.range_p1 else a.Arena.range_p0 in
  let self_range = if target_player = 0 then a.Arena.range_p0 else a.Arena.range_p1 in
  Float.Array.unsafe_set ws.Arena.scalars Arena.scalar_stake_scale 1.0;
  for h = 0 to h_len - 1 do
    Float.Array.unsafe_set ws.Arena.opp_cfv_reach h (Float.Array.unsafe_get opp_range h)
  done;
  if kernel = Terminal.Frb_one_pass then
    Terminal.preaggregate_blockers a ws ~reach_lvl:0;
  traverse_eval
    ~kernel
    a
    ws
    strategy
    ~target_player
    ~is_br
    ~u:0
    ~depth:0
    ~reach_lvl:0
    ~out_off:0;
  let total = ref 0.0 in
  for h = 0 to h_len - 1 do
    total :=
      !total
      +. (Float.Array.unsafe_get self_range h *. Float.Array.unsafe_get ws.Arena.cfv_pool h)
  done;
  !total /. a.Arena.deal_mass

let evaluate_ev_p0_with_ws
    ?(kernel = Terminal.Two_pass_linear)
    (a : Arena.t)
    (ws : Arena.workspace)
    ~(strategy : Float.Array.t) : float =
  check_strategy_length a strategy;
  eval_one_side ~kernel a ws strategy ~target_player:0 ~is_br:false

let evaluate_ev_p0
    ?(kernel = Terminal.Two_pass_linear)
    (a : Arena.t)
    ~(strategy : Float.Array.t) : float =
  let ws = Arena.create_workspace a in
  evaluate_ev_p0_with_ws ~kernel a ws ~strategy

let compute_with_ws
    ?(kernel = Terminal.Two_pass_linear)
    (a : Arena.t)
    (ws : Arena.workspace)
    ~(strategy : Float.Array.t) : report =
  check_strategy_length a strategy;
  let ev_p0 = eval_one_side ~kernel a ws strategy ~target_player:0 ~is_br:false in
  let br_ev_p0 = eval_one_side ~kernel a ws strategy ~target_player:0 ~is_br:true in
  let br_ev_p1 = eval_one_side ~kernel a ws strategy ~target_player:1 ~is_br:true in
  let nash_conv = br_ev_p0 +. br_ev_p1 in
  let exploitability_chips = 0.5 *. nash_conv in
  let exploitability_mbb = (exploitability_chips /. a.Arena.big_blind) *. 1000.0 in
  {
    ev_p0;
    br_ev_p0;
    br_ev_p1;
    nash_conv;
    exploitability_chips;
    exploitability_mbb;
  }

let compute
    ?(kernel = Terminal.Two_pass_linear)
    (a : Arena.t)
    ~(strategy : Float.Array.t) : report =
  let ws = Arena.create_workspace a in
  compute_with_ws ~kernel a ws ~strategy
