(* lib/baseline_aos.ml *)

type terminal_mode =
  | Naive_n2
  | Linear_two_pass

type showdown_table = {
  blocked_mask : int;
  hand_ranks : int array;
  (* Buckets sorted in strictly ascending order of hand rank *)
  bucket_hands : int array array;
}

type aos_chance_branch = {
  blocked_mask : int;
  cond_prob : float;
  next : aos_node;
}

and aos_node =
  | Aos_fold of {
      payoff_p0 : float;
    }
  | Aos_showdown of {
      table_id : int;
      win_p0 : float;
      tie_p0 : float;
      lose_p0 : float;
    }
  | Aos_chance of aos_chance_branch array
  | Aos_decision of {
      player : int;
      num_actions : int;
      children : aos_node array;
      (* Idiomatic AoS: per-node heap-allocated 2D float arrays [hand][action] *)
      regrets : float array array;
      strategy_sum : float array array;
    }

type t = {
  spec : Game_spec.t;
  mode : terminal_mode;
  num_hands : int;
  max_card_slots : int;
  card_masks : int array;
  hand_cards : Game_spec.hand_cards;
  tables : showdown_table array;
  root : aos_node;
  root_p0_reach : float array;
  root_p1_reach : float array;
  prior_norm : float;
  mutable iter : int;
}

let compile_showdown_table (spec : Game_spec.t) (sd : Game_spec.showdown_spec) : showdown_table =
  let h_len = spec.Game_spec.domain.Game_spec.num_hands in
  let masks = spec.Game_spec.domain.Game_spec.card_masks in
  let valid = ref [] in
  for h = 0 to h_len - 1 do
    if (masks.(h) land sd.Game_spec.blocked_mask) = 0 then
      valid := (sd.Game_spec.hand_ranks.(h), h) :: !valid
  done;
  let sorted = List.sort (fun (r1, h1) (r2, h2) ->
    let c = Int.compare r1 r2 in
    if c <> 0 then c else Int.compare h1 h2) !valid
  in
  let rec group acc cur_r cur_hs = function
    | [] ->
      let acc = if cur_hs = [] then acc else Array.of_list (List.rev cur_hs) :: acc in
      Array.of_list (List.rev acc)
    | (r, h) :: tl ->
      if cur_hs = [] then group acc r [ h ] tl
      else if r = cur_r then group acc cur_r (h :: cur_hs) tl
      else group (Array.of_list (List.rev cur_hs) :: acc) r [ h ] tl
  in
  {
    blocked_mask = sd.Game_spec.blocked_mask;
    hand_ranks = Array.copy sd.Game_spec.hand_ranks;
    bucket_hands = group [] 0 [] sorted;
  }

let rec compile_node (spec : Game_spec.t) (num_hands : int) (n : Game_spec.node) : aos_node =
  let dead_pot = spec.Game_spec.dead_pot in
  match n with
  | Game_spec.Fold _ ->
    Aos_fold { payoff_p0 = Game_spec.terminal_payoff_p0 ~dead_pot ~cmp:0 n }
  | Game_spec.Showdown { table_id; _ } ->
    Aos_showdown
      {
        table_id;
        win_p0 = Game_spec.terminal_payoff_p0 ~dead_pot ~cmp:1 n;
        tie_p0 = Game_spec.terminal_payoff_p0 ~dead_pot ~cmp:0 n;
        lose_p0 = Game_spec.terminal_payoff_p0 ~dead_pot ~cmp:(-1) n;
      }
  | Game_spec.Chance branches ->
    let arr =
      Array.of_list
        (List.map
           (fun (b : Game_spec.chance_branch) ->
             {
               blocked_mask = b.Game_spec.blocked_mask;
               cond_prob = b.Game_spec.cond_prob;
               next = compile_node spec num_hands b.Game_spec.next;
             })
           branches)
    in
    Aos_chance arr
  | Game_spec.Decision { player; actions } ->
    let children =
      Array.of_list (List.map (fun (_, child) -> compile_node spec num_hands child) actions)
    in
    let num_actions = Array.length children in
    let regrets = Array.init num_hands (fun _ -> Array.make num_actions 0.0) in
    let strategy_sum = Array.init num_hands (fun _ -> Array.make num_actions 0.0) in
    Aos_decision
      {
        player = Game_spec.player_to_int player;
        num_actions;
        children;
        regrets;
        strategy_sum;
      }

let compute_max_card_slots (hc : Game_spec.hand_cards) : int =
  let m = ref 51 in
  (match hc with
   | Game_spec.One_card cs ->
     Array.iter (fun c -> if c > !m then m := c) cs
   | Game_spec.Two_card { c1; c2 } ->
     Array.iter (fun c -> if c > !m then m := c) c1;
     Array.iter (fun c -> if c > !m then m := c) c2);
  !m + 1

let create ?(mode = Linear_two_pass) (spec : Game_spec.t) : t =
  (match Game_spec.validate spec with
   | Ok () -> ()
   | Error msg -> invalid_arg ("Baseline_aos.create: " ^ msg));
  let num_hands = spec.Game_spec.domain.Game_spec.num_hands in
  let card_masks = Array.copy spec.Game_spec.domain.Game_spec.card_masks in
  let root_b = spec.Game_spec.root_blocked_mask in
  let root_p0_reach =
    Array.init num_hands (fun h ->
      if (card_masks.(h) land root_b) <> 0 then 0.0 else spec.Game_spec.initial_range_p0.(h))
  in
  let root_p1_reach =
    Array.init num_hands (fun h ->
      if (card_masks.(h) land root_b) <> 0 then 0.0 else spec.Game_spec.initial_range_p1.(h))
  in
  let norm = ref 0.0 in
  for h0 = 0 to num_hands - 1 do
    let w0 = root_p0_reach.(h0) in
    if w0 > 0.0 then begin
      let m0 = card_masks.(h0) in
      for h1 = 0 to num_hands - 1 do
        let w1 = root_p1_reach.(h1) in
        if w1 > 0.0 && (m0 land card_masks.(h1)) = 0 then norm := !norm +. (w0 *. w1)
      done
    end
  done;
  {
    spec;
    mode;
    num_hands;
    max_card_slots = compute_max_card_slots spec.Game_spec.domain.Game_spec.cards;
    card_masks;
    hand_cards = spec.Game_spec.domain.Game_spec.cards;
    tables = Array.map (compile_showdown_table spec) spec.Game_spec.showdown_specs;
    root = compile_node spec num_hands spec.Game_spec.root;
    root_p0_reach;
    root_p1_reach;
    prior_norm = !norm;
    iter = 0;
  }

let rec reset_node = function
  | Aos_fold _ | Aos_showdown _ -> ()
  | Aos_chance branches -> Array.iter (fun b -> reset_node b.next) branches
  | Aos_decision { children; regrets; strategy_sum; _ } ->
    Array.iter (fun row -> Array.fill row 0 (Array.length row) 0.0) regrets;
    Array.iter (fun row -> Array.fill row 0 (Array.length row) 0.0) strategy_sum;
    Array.iter reset_node children

let reset (s : t) : unit =
  reset_node s.root;
  s.iter <- 0

let iterations (s : t) : int = s.iter

let regret_matching (reg : float array) : float array =
  let n = Array.length reg in
  let out = Array.make n 0.0 in
  let sum = ref 0.0 in
  for a = 0 to n - 1 do
    let r = reg.(a) in
    if r > 0.0 then begin
      out.(a) <- r;
      sum := !sum +. r
    end
  done;
  if !sum > 0.0 then begin
    let inv = 1.0 /. !sum in
    for a = 0 to n - 1 do out.(a) <- out.(a) *. inv done
  end
  else begin
    let u = 1.0 /. Float.of_int n in
    for a = 0 to n - 1 do out.(a) <- u done
  end;
  out

let eval_fold_naive (s : t) ~(payoff : float) ~(path_mask : int) ~(opp_reach : float array) :
    float array =
  let n = s.num_hands in
  let cfv = Array.make n 0.0 in
  for h = 0 to n - 1 do
    let mh = s.card_masks.(h) in
    if (mh land path_mask) = 0 then begin
      let acc = ref 0.0 in
      for j = 0 to n - 1 do
        let w = opp_reach.(j) in
        if w <> 0.0 && (mh land s.card_masks.(j)) = 0 then acc := !acc +. w
      done;
      cfv.(h) <- !acc *. payoff
    end
  done;
  cfv

let eval_fold_linear (s : t) ~(payoff : float) ~(path_mask : int) ~(opp_reach : float array) :
    float array =
  let n = s.num_hands in
  let cfv = Array.make n 0.0 in
  let card_sum = Array.make s.max_card_slots 0.0 in
  let total = ref 0.0 in
  (match s.hand_cards with
   | Game_spec.One_card cs ->
     for j = 0 to n - 1 do
       let w = opp_reach.(j) in
       if w <> 0.0 then begin
         total := !total +. w;
         let c = cs.(j) in
         card_sum.(c) <- card_sum.(c) +. w
       end
     done;
     for h = 0 to n - 1 do
       if (s.card_masks.(h) land path_mask) = 0 then
         cfv.(h) <- (!total -. card_sum.(cs.(h))) *. payoff
     done
   | Game_spec.Two_card { c1; c2 } ->
     for j = 0 to n - 1 do
       let w = opp_reach.(j) in
       if w <> 0.0 then begin
         total := !total +. w;
         let a = c1.(j) and b = c2.(j) in
         card_sum.(a) <- card_sum.(a) +. w;
         card_sum.(b) <- card_sum.(b) +. w
       end
     done;
     for h = 0 to n - 1 do
       if (s.card_masks.(h) land path_mask) = 0 then
         let disj = !total -. card_sum.(c1.(h)) -. card_sum.(c2.(h)) +. opp_reach.(h) in
         cfv.(h) <- disj *. payoff
     done);
  cfv

let eval_showdown_naive
    (s : t)
    ~(tbl : showdown_table)
    ~(win_pay : float)
    ~(tie_pay : float)
    ~(lose_pay : float)
    ~(opp_reach : float array) : float array =
  let n = s.num_hands in
  let cfv = Array.make n 0.0 in
  let ranks = tbl.hand_ranks in
  let bmask = tbl.blocked_mask in
  for h = 0 to n - 1 do
    let mh = s.card_masks.(h) in
    if (mh land bmask) = 0 then begin
      let rh = ranks.(h) in
      let acc = ref 0.0 in
      for j = 0 to n - 1 do
        let w = opp_reach.(j) in
        if w <> 0.0 && (mh land s.card_masks.(j)) = 0 then begin
          let rj = ranks.(j) in
          if rh > rj then acc := !acc +. (w *. win_pay)
          else if rh < rj then acc := !acc +. (w *. lose_pay)
          else if tie_pay <> 0.0 then acc := !acc +. (w *. tie_pay)
        end
      done;
      cfv.(h) <- !acc
    end
  done;
  cfv

let eval_showdown_linear
    (s : t)
    ~(tbl : showdown_table)
    ~(win_pay : float)
    ~(tie_pay : float)
    ~(lose_pay : float)
    ~(opp_reach : float array) : float array =
  let n = s.num_hands in
  let cfv = Array.make n 0.0 in
  let buckets = tbl.bucket_hands in
  let nb = Array.length buckets in
  let card_sum = Array.make s.max_card_slots 0.0 in
  (* Pass 1 (ascending): strictly worse opponent hands -> win_pay *)
  let prefix_sum = ref 0.0 in
  for b = 0 to nb - 1 do
    let hs = buckets.(b) in
    let m = Array.length hs in
    (match s.hand_cards with
     | Game_spec.One_card cs ->
       for i = 0 to m - 1 do
         let h = hs.(i) in
         let disj_win = !prefix_sum -. card_sum.(cs.(h)) in
         cfv.(h) <- disj_win *. win_pay
       done;
       for i = 0 to m - 1 do
         let h = hs.(i) in
         let w = opp_reach.(h) in
         if w <> 0.0 then begin
           prefix_sum := !prefix_sum +. w;
           let c = cs.(h) in
           card_sum.(c) <- card_sum.(c) +. w
         end
       done
     | Game_spec.Two_card { c1; c2 } ->
       for i = 0 to m - 1 do
         let h = hs.(i) in
         let disj_win = !prefix_sum -. card_sum.(c1.(h)) -. card_sum.(c2.(h)) in
         cfv.(h) <- disj_win *. win_pay
       done;
       for i = 0 to m - 1 do
         let h = hs.(i) in
         let w = opp_reach.(h) in
         if w <> 0.0 then begin
           prefix_sum := !prefix_sum +. w;
           let a = c1.(h) and b_c = c2.(h) in
           card_sum.(a) <- card_sum.(a) +. w;
           card_sum.(b_c) <- card_sum.(b_c) +. w
         end
       done)
  done;
  (* Pass 2 (descending): strictly better opponent hands -> lose_pay *)
  Array.fill card_sum 0 s.max_card_slots 0.0;
  let suffix_sum = ref 0.0 in
  for b = nb - 1 downto 0 do
    let hs = buckets.(b) in
    let m = Array.length hs in
    (match s.hand_cards with
     | Game_spec.One_card cs ->
       for i = 0 to m - 1 do
         let h = hs.(i) in
         let disj_lose = !suffix_sum -. card_sum.(cs.(h)) in
         cfv.(h) <- cfv.(h) +. (disj_lose *. lose_pay)
       done;
       for i = 0 to m - 1 do
         let h = hs.(i) in
         let w = opp_reach.(h) in
         if w <> 0.0 then begin
           suffix_sum := !suffix_sum +. w;
           let c = cs.(h) in
           card_sum.(c) <- card_sum.(c) +. w
         end
       done
     | Game_spec.Two_card { c1; c2 } ->
       for i = 0 to m - 1 do
         let h = hs.(i) in
         let disj_lose = !suffix_sum -. card_sum.(c1.(h)) -. card_sum.(c2.(h)) in
         cfv.(h) <- cfv.(h) +. (disj_lose *. lose_pay)
       done;
       for i = 0 to m - 1 do
         let h = hs.(i) in
         let w = opp_reach.(h) in
         if w <> 0.0 then begin
           suffix_sum := !suffix_sum +. w;
           let a = c1.(h) and b_c = c2.(h) in
           card_sum.(a) <- card_sum.(a) +. w;
           card_sum.(b_c) <- card_sum.(b_c) +. w
         end
       done)
  done;
  (* Optional tie_pay contribution when dead_pot <> 0 *)
  if tie_pay <> 0.0 then begin
    let all_fold = eval_fold_linear s ~payoff:1.0 ~path_mask:tbl.blocked_mask ~opp_reach in
    let tie_arr = Array.make n 0.0 in
    Array.fill card_sum 0 s.max_card_slots 0.0;
    for b = 0 to nb - 1 do
      let hs = buckets.(b) in
      let m = Array.length hs in
      let bsum = ref 0.0 in
      (match s.hand_cards with
       | Game_spec.One_card cs ->
         for i = 0 to m - 1 do
           let h = hs.(i) in
           let w = opp_reach.(h) in
           bsum := !bsum +. w;
           card_sum.(cs.(h)) <- card_sum.(cs.(h)) +. w
         done;
         for i = 0 to m - 1 do
           let h = hs.(i) in
           tie_arr.(h) <- !bsum -. card_sum.(cs.(h))
         done;
         for i = 0 to m - 1 do card_sum.(cs.(hs.(i))) <- 0.0 done
       | Game_spec.Two_card { c1; c2 } ->
         for i = 0 to m - 1 do
           let h = hs.(i) in
           let w = opp_reach.(h) in
           bsum := !bsum +. w;
           card_sum.(c1.(h)) <- card_sum.(c1.(h)) +. w;
           card_sum.(c2.(h)) <- card_sum.(c2.(h)) +. w
         done;
         for i = 0 to m - 1 do
           let h = hs.(i) in
           tie_arr.(h) <- !bsum -. card_sum.(c1.(h)) -. card_sum.(c2.(h)) +. opp_reach.(h)
         done;
         for i = 0 to m - 1 do
           let h = hs.(i) in
           card_sum.(c1.(h)) <- 0.0;
           card_sum.(c2.(h)) <- 0.0
         done)
    done;
    ignore all_fold;
    for h = 0 to n - 1 do cfv.(h) <- cfv.(h) +. (tie_arr.(h) *. tie_pay) done
  end;
  cfv

let rec traverse
    (s : t)
    ~(traverser : int)
    ~(avg_weight : float)
    ~(path_mask : int)
    ~(opp_cfv_reach : float array)
    ~(opp_behav_reach : float array)
    (node : aos_node) : float array =
  match node with
  | Aos_fold { payoff_p0 } ->
    let payoff = if traverser = 0 then payoff_p0 else -.payoff_p0 in
    (match s.mode with
     | Naive_n2 -> eval_fold_naive s ~payoff ~path_mask ~opp_reach:opp_cfv_reach
     | Linear_two_pass -> eval_fold_linear s ~payoff ~path_mask ~opp_reach:opp_cfv_reach)
  | Aos_showdown { table_id; win_p0; tie_p0; lose_p0 } ->
    let tbl = s.tables.(table_id) in
    let win_pay, tie_pay, lose_pay =
      if traverser = 0 then (win_p0, tie_p0, lose_p0)
      else (-.lose_p0, -.tie_p0, -.win_p0)
    in
    (match s.mode with
     | Naive_n2 ->
       eval_showdown_naive s ~tbl ~win_pay ~tie_pay ~lose_pay ~opp_reach:opp_cfv_reach
     | Linear_two_pass ->
       eval_showdown_linear s ~tbl ~win_pay ~tie_pay ~lose_pay ~opp_reach:opp_cfv_reach)
  | Aos_chance branches ->
    let n = s.num_hands in
    let cfv = Array.make n 0.0 in
    Array.iter
      (fun br ->
        let bmask = br.blocked_mask in
        let next_mask = path_mask lor bmask in
        let next_cfv_r =
          Array.init n (fun h ->
            if (s.card_masks.(h) land bmask) <> 0 then 0.0
            else opp_cfv_reach.(h) *. br.cond_prob)
        in
        let next_behav_r =
          Array.init n (fun h ->
            if (s.card_masks.(h) land bmask) <> 0 then 0.0 else opp_behav_reach.(h))
        in
        let sub =
          traverse
            s
            ~traverser
            ~avg_weight
            ~path_mask:next_mask
            ~opp_cfv_reach:next_cfv_r
            ~opp_behav_reach:next_behav_r
            br.next
        in
        for h = 0 to n - 1 do
          if (s.card_masks.(h) land bmask) = 0 then cfv.(h) <- cfv.(h) +. sub.(h)
        done)
      branches;
    cfv
  | Aos_decision { player; num_actions; children; regrets; strategy_sum } ->
    let n = s.num_hands in
    let strat =
      Array.init n (fun h ->
        if (s.card_masks.(h) land path_mask) <> 0 then [||]
        else regret_matching regrets.(h))
    in
    if player = traverser then begin
      let action_cfvs =
        Array.init num_actions (fun a ->
          traverse s ~traverser ~avg_weight ~path_mask ~opp_cfv_reach ~opp_behav_reach children.(a))
      in
      let node_cfv = Array.make n 0.0 in
      for h = 0 to n - 1 do
        if (s.card_masks.(h) land path_mask) = 0 then begin
          let st = strat.(h) in
          let v = ref 0.0 in
          for a = 0 to num_actions - 1 do
            v := !v +. (st.(a) *. action_cfvs.(a).(h))
          done;
          node_cfv.(h) <- !v;
          let reg = regrets.(h) in
          for a = 0 to num_actions - 1 do
            let nr = reg.(a) +. (action_cfvs.(a).(h) -. !v) in
            reg.(a) <- if nr > 0.0 then nr else 0.0
          done
        end
      done;
      node_cfv
    end
    else begin
      (* Opponent node: update opponent average strategy sum & propagate reach *)
      let node_cfv = Array.make n 0.0 in
      for h = 0 to n - 1 do
        if (s.card_masks.(h) land path_mask) = 0 then begin
          let w_behav = opp_behav_reach.(h) *. avg_weight in
          if w_behav > 0.0 then begin
            let st = strat.(h) in
            let ssum = strategy_sum.(h) in
            for a = 0 to num_actions - 1 do
              ssum.(a) <- ssum.(a) +. (w_behav *. st.(a))
            done
          end
        end
      done;
      for a = 0 to num_actions - 1 do
        let child_cfv_r =
          Array.init n (fun h ->
            if (s.card_masks.(h) land path_mask) <> 0 then 0.0
            else opp_cfv_reach.(h) *. strat.(h).(a))
        in
        let child_behav_r =
          Array.init n (fun h ->
            if (s.card_masks.(h) land path_mask) <> 0 then 0.0
            else opp_behav_reach.(h) *. strat.(h).(a))
        in
        let sub =
          traverse
            s
            ~traverser
            ~avg_weight
            ~path_mask
            ~opp_cfv_reach:child_cfv_r
            ~opp_behav_reach:child_behav_r
            children.(a)
        in
        for h = 0 to n - 1 do
          if (s.card_masks.(h) land path_mask) = 0 then node_cfv.(h) <- node_cfv.(h) +. sub.(h)
        done
      done;
      node_cfv
    end

let run (s : t) ~(iterations : int) : unit =
  if iterations < 0 then invalid_arg "Baseline_aos.run: iterations must be >= 0";
  let root_mask = s.spec.Game_spec.root_blocked_mask in
  let unit_reach =
    Array.init s.num_hands (fun h -> if (s.card_masks.(h) land root_mask) <> 0 then 0.0 else 1.0)
  in
  for _ = 1 to iterations do
    s.iter <- s.iter + 1;
    let avg_w = Float.of_int s.iter in
    ignore
      (traverse
         s
         ~traverser:0
         ~avg_weight:avg_w
         ~path_mask:root_mask
         ~opp_cfv_reach:s.root_p1_reach
         ~opp_behav_reach:unit_reach
         s.root);
    ignore
      (traverse
         s
         ~traverser:1
         ~avg_weight:avg_w
         ~path_mask:root_mask
         ~opp_cfv_reach:s.root_p0_reach
         ~opp_behav_reach:unit_reach
         s.root)
  done

let avg_policy (ssum : float array) : float array =
  let n = Array.length ssum in
  let out = Array.make n 0.0 in
  let sum = ref 0.0 in
  for a = 0 to n - 1 do sum := !sum +. ssum.(a) done;
  if !sum > 0.0 then begin
    let inv = 1.0 /. !sum in
    for a = 0 to n - 1 do out.(a) <- ssum.(a) *. inv done
  end
  else begin
    let u = 1.0 /. Float.of_int n in
    for a = 0 to n - 1 do out.(a) <- u done
  end;
  out

let eval_avg_strategy_ev_p0 (s : t) : float =
  let rec eval_node ~(path_mask : int) ~(r0 : float array) ~(r1 : float array) = function
    | Aos_fold { payoff_p0 } ->
      let cfv0 = eval_fold_linear s ~payoff:payoff_p0 ~path_mask ~opp_reach:r1 in
      let acc = ref 0.0 in
      for h = 0 to s.num_hands - 1 do acc := !acc +. (r0.(h) *. cfv0.(h)) done;
      !acc
    | Aos_showdown { table_id; win_p0; tie_p0; lose_p0 } ->
      let tbl = s.tables.(table_id) in
      let cfv0 =
        eval_showdown_linear s ~tbl ~win_pay:win_p0 ~tie_pay:tie_p0 ~lose_pay:lose_p0 ~opp_reach:r1
      in
      let acc = ref 0.0 in
      for h = 0 to s.num_hands - 1 do acc := !acc +. (r0.(h) *. cfv0.(h)) done;
      !acc
    | Aos_chance branches ->
      let acc = ref 0.0 in
      Array.iter
        (fun br ->
          let bm = br.blocked_mask in
          let nr0 =
            Array.init s.num_hands (fun h -> if (s.card_masks.(h) land bm) <> 0 then 0.0 else r0.(h))
          in
          let nr1 =
            Array.init s.num_hands (fun h ->
              if (s.card_masks.(h) land bm) <> 0 then 0.0 else r1.(h) *. br.cond_prob)
          in
          acc := !acc +. eval_node ~path_mask:(path_mask lor bm) ~r0:nr0 ~r1:nr1 br.next)
        branches;
      !acc
    | Aos_decision { player; num_actions; children; strategy_sum; _ } ->
      let pol =
        Array.init s.num_hands (fun h ->
          if (s.card_masks.(h) land path_mask) <> 0 then [||] else avg_policy strategy_sum.(h))
      in
      let acc = ref 0.0 in
      for a = 0 to num_actions - 1 do
        if player = 0 then begin
          let nr0 =
            Array.init s.num_hands (fun h ->
              if (s.card_masks.(h) land path_mask) <> 0 then 0.0 else r0.(h) *. pol.(h).(a))
          in
          acc := !acc +. eval_node ~path_mask ~r0:nr0 ~r1 children.(a)
        end
        else begin
          let nr1 =
            Array.init s.num_hands (fun h ->
              if (s.card_masks.(h) land path_mask) <> 0 then 0.0 else r1.(h) *. pol.(h).(a))
          in
          acc := !acc +. eval_node ~path_mask ~r0 ~r1:nr1 children.(a)
        end
      done;
      !acc
  in
  let total =
    eval_node
      ~path_mask:s.spec.Game_spec.root_blocked_mask
      ~r0:s.root_p0_reach
      ~r1:s.root_p1_reach
      s.root
  in
  total /. s.prior_norm
