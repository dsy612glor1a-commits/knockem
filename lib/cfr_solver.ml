(* lib/cfr_solver.ml *)

type update_rule =
  | Cfr_plus
  | Standard_dcfr_plus of {
      alpha : float;
      gamma : float;
    }
  | Sil_dcfr_plus of {
      alpha : float;
      gamma : float;
    }

type config = {
  rule : update_rule;
  terminal_kernel : Terminal.kernel;
  enable_pruning : bool;
}

let default_config =
  {
    rule = Sil_dcfr_plus { alpha = 1.5; gamma = 2.0 };
    terminal_kernel = Terminal.Frb_one_pass;
    enable_pruning = true;
  }

let param_regret_disc = 0
let param_strat_disc = 1
let param_strat_weight = 2

type t = {
  arena : Arena.t;
  config : config;
  ws : Arena.workspace;
  regrets : Float.Array.t;
  strategy_sums : Float.Array.t;
  params : Float.Array.t;
  mutable iter : int;
}

let create ?(config = default_config) (arena : Arena.t) : t =
  (match config.rule with
  | Cfr_plus -> ()
  | Standard_dcfr_plus { alpha; gamma } ->
    if config.enable_pruning then
      invalid_arg
        "Cfr_solver.create: enable_pruning is not supported with Standard_dcfr_plus";
    if not (Float.is_finite alpha && alpha > 0.0) then
      invalid_arg "Cfr_solver.create: alpha must be finite and > 0";
    if not (Float.is_finite gamma && gamma >= 0.0) then
      invalid_arg "Cfr_solver.create: gamma must be finite and >= 0"
  | Sil_dcfr_plus { alpha; gamma } ->
    if not (Float.is_finite alpha && alpha > 0.0) then
      invalid_arg "Cfr_solver.create: alpha must be finite and > 0";
    if not (Float.is_finite gamma && gamma >= 0.0) then
      invalid_arg "Cfr_solver.create: gamma must be finite and >= 0");
  let n = arena.Arena.total_infoset_actions in
  let params = Float.Array.make 3 1.0 in
  let ws = Arena.create_workspace arena in
  Float.Array.set ws.Arena.scalars Arena.scalar_stake_scale 1.0;
  {
    arena;
    config;
    ws;
    regrets = Float.Array.make n 0.0;
    strategy_sums = Float.Array.make n 0.0;
    params;
    iter = 0;
  }

let reset (s : t) : unit =
  let n = s.arena.Arena.total_infoset_actions in
  for i = 0 to n - 1 do
    Float.Array.unsafe_set s.regrets i 0.0;
    Float.Array.unsafe_set s.strategy_sums i 0.0
  done;
  Float.Array.unsafe_set s.ws.Arena.scalars Arena.scalar_stake_scale 1.0;
  s.iter <- 0

let iterations (s : t) : int = s.iter
let arena (s : t) : Arena.t = s.arena

let zero_slice (arr : Float.Array.t) ~(off : int) ~(len : int) : unit =
  for i = 0 to len - 1 do
    Float.Array.unsafe_set arr (off + i) 0.0
  done

(* Dual-gate zero-reach check: returns [true] iff both [opp_cfv_reach] and
   [opp_behav_reach] are strictly 0.0 across all hands at [reach_lvl]. *)
let[@inline] both_reaches_zero
    (ws : Arena.workspace)
    ~(reach_lvl : int)
    ~(h_len : int) : bool =
  let off = reach_lvl * h_len in
  let cfv_reach = ws.Arena.opp_cfv_reach in
  let behav_reach = ws.Arena.opp_behav_reach in
  let i = ref 0 in
  let all_zero = ref true in
  while !i < h_len && !all_zero do
    if
      Float.Array.unsafe_get cfv_reach (off + !i) <> 0.0
      || Float.Array.unsafe_get behav_reach (off + !i) <> 0.0
    then all_zero := false;
    incr i
  done;
  !all_zero

let compute_sigma
    (a : Arena.t)
    (regrets : Float.Array.t)
    (sigma : Float.Array.t)
    ~(d_off : int)
    ~(arity : int)
    ~(sigma_base : int) : unit =
  let h_len = a.Arena.num_hands in
  let unif = 1.0 /. Float.of_int arity in
  for h = 0 to h_len - 1 do
    let row = d_off + (h * arity) in
    let pos_sum = ref 0.0 in
    for act = 0 to arity - 1 do
      let r = Float.Array.unsafe_get regrets (row + act) in
      if r > 0.0 then pos_sum := !pos_sum +. r
    done;
    let denom = !pos_sum in
    if denom > 0.0 then begin
      let inv = 1.0 /. denom in
      for act = 0 to arity - 1 do
        let r = Float.Array.unsafe_get regrets (row + act) in
        let p = if r > 0.0 then r *. inv else 0.0 in
        Float.Array.unsafe_set sigma (sigma_base + (act * h_len) + h) p
      done
    end
    else
      for act = 0 to arity - 1 do
        Float.Array.unsafe_set sigma (sigma_base + (act * h_len) + h) unif
      done
  done

let rec traverse
    (s : t)
    ~(traverser : int)
    ~(u : int)
    ~(depth : int)
    ~(reach_lvl : int)
    ~(out_off : int) : unit =
  let a = s.arena in
  let ws = s.ws in
  let h_len = a.Arena.num_hands in
  if s.config.enable_pruning && both_reaches_zero ws ~reach_lvl ~h_len then
    zero_slice ws.Arena.cfv_pool ~off:out_off ~len:h_len
  else
    let kind = Array.unsafe_get a.Arena.node_kind u in
    if kind = Arena.kind_fold_p0 || kind = Arena.kind_fold_p1 then
      Terminal.eval_fold
        ~kernel:s.config.terminal_kernel
        a
        ws
        ~traverser
        ~node_id:u
        ~reach_lvl
        ~out_off
    else if kind = Arena.kind_showdown then
      Terminal.eval_showdown
        ~kernel:s.config.terminal_kernel
        a
        ws
        ~node_id:u
        ~reach_lvl
        ~out_off
    else if kind = Arena.kind_chance then begin
      let max_a = a.Arena.max_actions in
      let hand_mask = a.Arena.hand_mask in
      let e_start = Array.unsafe_get a.Arena.node_edge_start u in
      let arity = Array.unsafe_get a.Arena.node_arity u in
      let cur_r_off = reach_lvl * h_len in
      let next_lvl = reach_lvl + 1 in
      let next_r_off = next_lvl * h_len in
      let child_out_off = (depth + 1) * max_a * h_len in
      let cfv_reach = ws.Arena.opp_cfv_reach in
      let behav_reach = ws.Arena.opp_behav_reach in
      let cfv = ws.Arena.cfv_pool in
      let use_frb = s.config.terminal_kernel = Terminal.Frb_one_pass in
      zero_slice cfv ~off:out_off ~len:h_len;
      for i = 0 to arity - 1 do
        let e = e_start + i in
        let b_mask = Array.unsafe_get a.Arena.edge_blocked_mask e in
        let c_prob = Float.Array.unsafe_get a.Arena.edge_cond_prob e in
        let child = Array.unsafe_get a.Arena.edge_target e in
        for h = 0 to h_len - 1 do
          if (Array.unsafe_get hand_mask h land b_mask) <> 0 then begin
            Float.Array.unsafe_set cfv_reach (next_r_off + h) 0.0;
            Float.Array.unsafe_set behav_reach (next_r_off + h) 0.0
          end
          else begin
            Float.Array.unsafe_set
              cfv_reach
              (next_r_off + h)
              (Float.Array.unsafe_get cfv_reach (cur_r_off + h) *. c_prob);
            Float.Array.unsafe_set
              behav_reach
              (next_r_off + h)
              (Float.Array.unsafe_get behav_reach (cur_r_off + h))
          end
        done;
        if use_frb then
          Terminal.preaggregate_blockers a ws ~reach_lvl:next_lvl;
        traverse
          s
          ~traverser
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
      let max_a = a.Arena.max_actions in
      let actor = if kind = Arena.kind_decision_p0 then 0 else 1 in
      let e_start = Array.unsafe_get a.Arena.node_edge_start u in
      let arity = Array.unsafe_get a.Arena.node_arity u in
      let d_off = Array.unsafe_get a.Arena.node_data_offset u in
      let sigma_base = depth * max_a * h_len in
      let sigma = ws.Arena.sigma in
      let cfv = ws.Arena.cfv_pool in
      compute_sigma a s.regrets sigma ~d_off ~arity ~sigma_base;
      if actor = traverser then begin
        let child_base = (depth + 1) * max_a * h_len in
        for act = 0 to arity - 1 do
          let child = Array.unsafe_get a.Arena.edge_target (e_start + act) in
          traverse
            s
            ~traverser
            ~u:child
            ~depth:(depth + 1)
            ~reach_lvl
            ~out_off:(child_base + (act * h_len))
        done;
        let board_mask = Array.unsafe_get a.Arena.node_board_mask u in
        let hand_mask = a.Arena.hand_mask in
        let trav_feas =
          if traverser = 0 then a.Arena.hand_feasible_p0 else a.Arena.hand_feasible_p1
        in
        let r_disc = Float.Array.unsafe_get s.params param_regret_disc in
        let regrets = s.regrets in
        for h = 0 to h_len - 1 do
          if
            (Array.unsafe_get hand_mask h land board_mask) <> 0
            || Array.unsafe_get trav_feas h = 0
          then Float.Array.unsafe_set cfv (out_off + h) 0.0
          else begin
            let node_v = ref 0.0 in
            for act = 0 to arity - 1 do
              let sig_a = Float.Array.unsafe_get sigma (sigma_base + (act * h_len) + h) in
              let v_a = Float.Array.unsafe_get cfv (child_base + (act * h_len) + h) in
              node_v := !node_v +. (sig_a *. v_a)
            done;
            let nv = !node_v in
            Float.Array.unsafe_set cfv (out_off + h) nv;
            let row = d_off + (h * arity) in
            for act = 0 to arity - 1 do
              let idx = row + act in
              let r_old = Float.Array.unsafe_get regrets idx in
              let v_a = Float.Array.unsafe_get cfv (child_base + (act * h_len) + h) in
              let r_new = (r_old *. r_disc) +. (v_a -. nv) in
              Float.Array.unsafe_set regrets idx (if r_new > 0.0 then r_new else 0.0)
            done
          end
        done
      end
      else begin
        let cur_r_off = reach_lvl * h_len in
        let next_lvl = reach_lvl + 1 in
        let next_r_off = next_lvl * h_len in
        let child_out_off = (depth + 1) * max_a * h_len in
        let cfv_reach = ws.Arena.opp_cfv_reach in
        let behav_reach = ws.Arena.opp_behav_reach in
        let strat_sums = s.strategy_sums in
        let s_disc = Float.Array.unsafe_get s.params param_strat_disc in
        let s_w = Float.Array.unsafe_get s.params param_strat_weight in
        let use_frb = s.config.terminal_kernel = Terminal.Frb_one_pass in
        for h = 0 to h_len - 1 do
          let br = Float.Array.unsafe_get behav_reach (cur_r_off + h) in
          let row = d_off + (h * arity) in
          for act = 0 to arity - 1 do
            let idx = row + act in
            let sig_a = Float.Array.unsafe_get sigma (sigma_base + (act * h_len) + h) in
            let s_old = Float.Array.unsafe_get strat_sums idx in
            Float.Array.unsafe_set strat_sums idx ((s_old *. s_disc) +. (s_w *. br *. sig_a))
          done
        done;
        zero_slice cfv ~off:out_off ~len:h_len;
        for act = 0 to arity - 1 do
          let child = Array.unsafe_get a.Arena.edge_target (e_start + act) in
          for h = 0 to h_len - 1 do
            let sig_a = Float.Array.unsafe_get sigma (sigma_base + (act * h_len) + h) in
            Float.Array.unsafe_set
              cfv_reach
              (next_r_off + h)
              (Float.Array.unsafe_get cfv_reach (cur_r_off + h) *. sig_a);
            Float.Array.unsafe_set
              behav_reach
              (next_r_off + h)
              (Float.Array.unsafe_get behav_reach (cur_r_off + h) *. sig_a)
          done;
          if use_frb then
            Terminal.preaggregate_blockers a ws ~reach_lvl:next_lvl;
          traverse
            s
            ~traverser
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

let init_root_reach (a : Arena.t) (ws : Arena.workspace) ~(traverser : int) : unit =
  let h_len = a.Arena.num_hands in
  let opp_range = if traverser = 0 then a.Arena.range_p1 else a.Arena.range_p0 in
  let opp_feas =
    if traverser = 0 then a.Arena.hand_feasible_p1 else a.Arena.hand_feasible_p0
  in
  let cfv_reach = ws.Arena.opp_cfv_reach in
  let behav_reach = ws.Arena.opp_behav_reach in
  for h = 0 to h_len - 1 do
    Float.Array.unsafe_set cfv_reach h (Float.Array.unsafe_get opp_range h);
    Float.Array.unsafe_set
      behav_reach
      h
      (if Array.unsafe_get opp_feas h = 1 then 1.0 else 0.0)
  done

let renormalize_regrets (s : t) ~(scale : float) : unit =
  let inv = 1.0 /. scale in
  let n = s.arena.Arena.total_infoset_actions in
  for i = 0 to n - 1 do
    Float.Array.unsafe_set
      s.regrets
      i
      (Float.Array.unsafe_get s.regrets i *. inv)
  done;
  Float.Array.unsafe_set s.ws.Arena.scalars Arena.scalar_stake_scale 1.0

let update_iteration_params (s : t) ~(iter : int) : unit =
  match s.config.rule with
  | Cfr_plus ->
    Float.Array.unsafe_set s.ws.Arena.scalars Arena.scalar_stake_scale 1.0;
    Float.Array.unsafe_set s.params param_regret_disc 1.0;
    Float.Array.unsafe_set s.params param_strat_disc 1.0;
    Float.Array.unsafe_set s.params param_strat_weight (Float.of_int iter)
  | Standard_dcfr_plus { alpha; gamma } ->
    Float.Array.unsafe_set s.ws.Arena.scalars Arena.scalar_stake_scale 1.0;
    if iter = 1 then begin
      Float.Array.unsafe_set s.params param_regret_disc 0.0;
      Float.Array.unsafe_set s.params param_strat_disc 0.0;
      Float.Array.unsafe_set s.params param_strat_weight 1.0
    end
    else begin
      let tm1 = Float.of_int (iter - 1) in
      let tf = Float.of_int iter in
      let x = Float.pow tm1 alpha in
      let d_t = x /. (x +. 1.0) in
      let c_t = Float.pow (tm1 /. tf) gamma in
      Float.Array.unsafe_set s.params param_regret_disc d_t;
      Float.Array.unsafe_set s.params param_strat_disc c_t;
      Float.Array.unsafe_set s.params param_strat_weight 1.0
    end
  | Sil_dcfr_plus { alpha; gamma } ->
    Float.Array.unsafe_set s.params param_regret_disc 1.0;
    Float.Array.unsafe_set s.params param_strat_disc 1.0;
    if iter = 1 then begin
      Float.Array.unsafe_set s.ws.Arena.scalars Arena.scalar_stake_scale 1.0;
      Float.Array.unsafe_set s.params param_strat_weight 1.0
    end
    else begin
      let tm1 = Float.of_int (iter - 1) in
      let tf = Float.of_int iter in
      let x = Float.pow tm1 alpha in
      let d_t = x /. (x +. 1.0) in
      let prev_rho = Float.Array.unsafe_get s.ws.Arena.scalars Arena.scalar_stake_scale in
      let next_rho = prev_rho /. d_t in
      let max_s = s.arena.Arena.max_leaf_stake in
      let safe_rho =
        if next_rho > 1e100 || not (Float.is_finite (next_rho *. max_s)) then begin
          renormalize_regrets s ~scale:prev_rho;
          1.0 /. d_t
        end
        else next_rho
      in
      Float.Array.unsafe_set s.ws.Arena.scalars Arena.scalar_stake_scale safe_rho;
      Float.Array.unsafe_set s.params param_strat_weight (Float.pow tf gamma)
    end

let step (s : t) : unit =
  s.iter <- s.iter + 1;
  update_iteration_params s ~iter:s.iter;
  let use_frb = s.config.terminal_kernel = Terminal.Frb_one_pass in
  init_root_reach s.arena s.ws ~traverser:0;
  if use_frb then Terminal.preaggregate_blockers s.arena s.ws ~reach_lvl:0;
  traverse s ~traverser:0 ~u:0 ~depth:0 ~reach_lvl:0 ~out_off:0;
  init_root_reach s.arena s.ws ~traverser:1;
  if use_frb then Terminal.preaggregate_blockers s.arena s.ws ~reach_lvl:0;
  traverse s ~traverser:1 ~u:0 ~depth:0 ~reach_lvl:0 ~out_off:0

let run (s : t) ~(iterations : int) : unit =
  for _ = 1 to iterations do
    step s
  done

let write_average_strategy (s : t) ~(dst : Float.Array.t) : unit =
  let a = s.arena in
  if Float.Array.length dst <> a.Arena.total_infoset_actions then
    invalid_arg "Cfr_solver.write_average_strategy: dst length mismatch";
  let h_len = a.Arena.num_hands in
  let strat_sums = s.strategy_sums in
  for u = 0 to a.Arena.num_nodes - 1 do
    let d_off = Array.unsafe_get a.Arena.node_data_offset u in
    if d_off >= 0 then begin
      let arity = Array.unsafe_get a.Arena.node_arity u in
      let unif = 1.0 /. Float.of_int arity in
      for h = 0 to h_len - 1 do
        let row = d_off + (h * arity) in
        let sum = ref 0.0 in
        for act = 0 to arity - 1 do
          sum := !sum +. Float.Array.unsafe_get strat_sums (row + act)
        done;
        let denom = !sum in
        if denom > 0.0 then begin
          let inv = 1.0 /. denom in
          for act = 0 to arity - 1 do
            Float.Array.unsafe_set
              dst
              (row + act)
              (Float.Array.unsafe_get strat_sums (row + act) *. inv)
          done
        end
        else
          for act = 0 to arity - 1 do
            Float.Array.unsafe_set dst (row + act) unif
          done
      done
    end
  done

let extract_average_strategy (s : t) : Float.Array.t =
  let dst = Float.Array.make s.arena.Arena.total_infoset_actions 0.0 in
  write_average_strategy s ~dst;
  dst

let strategy_sum_denominator (s : t) ~(node_id : int) ~(hand : int) : float =
  let a = s.arena in
  let d_off = a.Arena.node_data_offset.(node_id) in
  if d_off < 0 then invalid_arg "Cfr_solver.strategy_sum_denominator: not a decision node";
  let arity = a.Arena.node_arity.(node_id) in
  let row = d_off + (hand * arity) in
  let sum = ref 0.0 in
  for act = 0 to arity - 1 do
    sum := !sum +. Float.Array.get s.strategy_sums (row + act)
  done;
  match s.config.rule with
  | Sil_dcfr_plus { gamma; _ } when s.iter > 0 && gamma > 0.0 ->
    !sum /. Float.pow (Float.of_int s.iter) gamma
  | _ -> !sum

let raw_regrets_snapshot (s : t) : Float.Array.t =
  Float.Array.copy s.regrets

let raw_strategy_sums_snapshot (s : t) : Float.Array.t =
  Float.Array.copy s.strategy_sums
