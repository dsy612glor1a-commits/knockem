type street = {
  bet_sizes : float list;
  raise_sizes : float list;
  max_raises : int;
  include_allin : bool;
  allin_snap_ratio : float;
}

let commit_eps = 1e-6

let validate_street ~(context : string) (s : street) : unit =
  if s.max_raises < 1 then
    invalid_arg (context ^ ": max_raises must be >= 1");
  if not (Float.is_finite s.allin_snap_ratio && s.allin_snap_ratio >= 0.0) then
    invalid_arg (context ^ ": allin_snap_ratio must be finite and >= 0");
  List.iter
    (fun f ->
      if not (Float.is_finite f && f > 0.0) then
        invalid_arg (context ^ ": bet_sizes must contain finite positive fractions"))
    s.bet_sizes;
  List.iter
    (fun f ->
      if not (Float.is_finite f && f > 0.0) then
        invalid_arg (context ^ ": raise_sizes must contain finite positive fractions"))
    s.raise_sizes

let has_close_commit (xs : (string * float) list) (c : float) : bool =
  List.exists (fun (_, v) -> Float.abs (v -. c) <= commit_eps) xs

let build_sizing_targets
    ~(prefix : string)
    ~(sizes : float list)
    ~(base_commit : float)
    ~(pot_ref : float)
    ~(min_target : float)
    ~(max_commit : float)
    ~(include_allin : bool)
    ~(snap_ratio : float) : (string * float) list =
  let acc = ref [] in
  let idx = ref 0 in
  List.iter
    (fun frac ->
      let raw = base_commit +. (frac *. pot_ref) in
      let clamped = Float.min max_commit (Float.max min_target raw) in
      let snapped =
        if clamped >= max_commit -. commit_eps
           || (max_commit -. clamped) <= snap_ratio *. pot_ref
        then max_commit
        else clamped
      in
      if snapped > base_commit +. commit_eps && not (has_close_commit !acc snapped) then begin
        let lbl =
          if snapped >= max_commit -. commit_eps then "allin"
          else
            Printf.sprintf "%s_%d_%dp" prefix !idx
              (Int.of_float (Float.round (frac *. 100.0)))
        in
        incr idx;
        acc := (lbl, snapped) :: !acc
      end)
    sizes;
  if
    include_allin
    && max_commit > base_commit +. commit_eps
    && not (has_close_commit !acc max_commit)
  then acc := ("allin", max_commit) :: !acc;
  List.rev !acc

let build
    ~(street : street)
    ~(initial_commit : float)
    ~(max_commit : float)
    ~(big_blind : float)
    ~(bet_prefix : string)
    ~(raise_prefix : string)
    ~(on_showdown : commit:float -> Game_spec.node) : Game_spec.node =
  let rec build_node
      ~(actor : Game_spec.player)
      ~(c0 : float)
      ~(c1 : float)
      ~(raises_used : int)
      ~(last_raise_sz : float)
      ~(p0_checked : bool) : Game_spec.node =
    let opp = Game_spec.opponent actor in
    let my_c, opp_c =
      match actor with
      | Game_spec.P0 -> (c0, c1)
      | Game_spec.P1 -> (c1, c0)
    in
    if Float.abs (my_c -. opp_c) <= commit_eps then begin
      let check_node =
        if p0_checked then on_showdown ~commit:my_c
        else
          build_node ~actor:opp ~c0 ~c1 ~raises_used ~last_raise_sz
            ~p0_checked:true
      in
      let bet_actions =
        if raises_used >= street.max_raises || my_c >= max_commit -. commit_eps then []
        else
          let targets =
            build_sizing_targets
              ~prefix:bet_prefix
              ~sizes:street.bet_sizes
              ~base_commit:my_c
              ~pot_ref:(2.0 *. my_c)
              ~min_target:(my_c +. big_blind)
              ~max_commit
              ~include_allin:street.include_allin
              ~snap_ratio:street.allin_snap_ratio
          in
          List.map
            (fun (lbl, target_c) ->
              let nc0, nc1 =
                match actor with
                | Game_spec.P0 -> (target_c, c1)
                | Game_spec.P1 -> (c0, target_c)
              in
              let child =
                build_node ~actor:opp ~c0:nc0 ~c1:nc1
                  ~raises_used:(raises_used + 1)
                  ~last_raise_sz:(target_c -. my_c) ~p0_checked:false
              in
              (lbl, child))
            targets
      in
      Game_spec.Decision { player = actor; actions = ("check", check_node) :: bet_actions }
    end
    else begin
      let fold_node =
        Game_spec.Fold { folder = actor; commit_p0 = c0; commit_p1 = c1 }
      in
      let call_node = on_showdown ~commit:opp_c in
      let raise_actions =
        if raises_used >= street.max_raises || opp_c >= max_commit -. commit_eps then []
        else
          let targets =
            build_sizing_targets
              ~prefix:raise_prefix
              ~sizes:street.raise_sizes
              ~base_commit:opp_c
              ~pot_ref:(2.0 *. opp_c)
              ~min_target:(opp_c +. Float.max last_raise_sz big_blind)
              ~max_commit
              ~include_allin:street.include_allin
              ~snap_ratio:street.allin_snap_ratio
          in
          List.map
            (fun (lbl, target_c) ->
              let nc0, nc1 =
                match actor with
                | Game_spec.P0 -> (target_c, c1)
                | Game_spec.P1 -> (c0, target_c)
              in
              let child =
                build_node ~actor:opp ~c0:nc0 ~c1:nc1
                  ~raises_used:(raises_used + 1)
                  ~last_raise_sz:(target_c -. opp_c) ~p0_checked:false
              in
              (lbl, child))
            targets
      in
      Game_spec.Decision
        {
          player = actor;
          actions = ("fold", fold_node) :: ("call", call_node) :: raise_actions;
        }
    end
  in
  build_node ~actor:Game_spec.P0 ~c0:initial_commit ~c1:initial_commit
    ~raises_used:0 ~last_raise_sz:big_blind ~p0_checked:false
