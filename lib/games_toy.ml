(* lib/games_toy.ml *)

let kuhn () : Game_spec.t =
  let domain = Game_spec.make_one_card_domain [| 0; 1; 2 |] in
  let uniform3 = [| 1.0; 1.0; 1.0 |] in
  let showdown_specs =
    [| { Game_spec.blocked_mask = 0; hand_ranks = [| 0; 1; 2 |] } |]
  in
  let after_check =
    Game_spec.Decision
      {
        player = Game_spec.P1;
        actions =
          [
            ("check", Game_spec.Showdown { table_id = 0; commit = 1.0 });
            ( "bet",
              Game_spec.Decision
                {
                  player = Game_spec.P0;
                  actions =
                    [
                      ( "fold",
                        Game_spec.Fold
                          { folder = Game_spec.P0; commit_p0 = 1.0; commit_p1 = 2.0 } );
                      ("call", Game_spec.Showdown { table_id = 0; commit = 2.0 });
                    ];
                } );
          ];
      }
  in
  let after_bet =
    Game_spec.Decision
      {
        player = Game_spec.P1;
        actions =
          [
            ( "fold",
              Game_spec.Fold
                { folder = Game_spec.P1; commit_p0 = 2.0; commit_p1 = 1.0 } );
            ("call", Game_spec.Showdown { table_id = 0; commit = 2.0 });
          ];
      }
  in
  let root =
    Game_spec.Decision
      {
        player = Game_spec.P0;
        actions = [ ("check", after_check); ("bet", after_bet) ];
      }
  in
  {
    Game_spec.name = "kuhn_poker";
    deck_mask = 0b111;
    dead_pot = 0.0;
    initial_commit_p0 = 1.0;
    initial_commit_p1 = 1.0;
    big_blind = 1.0;
    root_blocked_mask = 0;
    domain;
    initial_range_p0 = uniform3;
    initial_range_p1 = uniform3;
    showdown_specs;
    root;
  }

let leduc () : Game_spec.t =
  (* 6 physical cards: 0,1 = J; 2,3 = Q; 4,5 = K *)
  let domain = Game_spec.make_one_card_domain [| 0; 1; 2; 3; 4; 5 |] in
  let uniform6 = Array.make 6 1.0 in
  let showdown_specs =
    Array.init 6 (fun board ->
      let board_rank = board / 2 in
      let hand_ranks =
        Array.init 6 (fun h ->
          if h = board then 0
          else
            let r = h / 2 in
            if r = board_rank then 10 + r else r)
      in
      { Game_spec.blocked_mask = 1 lsl board; hand_ranks })
  in
  let build_betting_round ~(base_commit : float) ~(bet_size : float) ~(on_match : float -> Game_spec.node) =
    let c1 = base_commit +. bet_size in
    let c2 = base_commit +. (2.0 *. bet_size) in
    let p0_faces_bet =
      Game_spec.Decision
        {
          player = Game_spec.P0;
          actions =
            [
              ( "fold",
                Game_spec.Fold
                  { folder = Game_spec.P0; commit_p0 = base_commit; commit_p1 = c1 } );
              ("call", on_match c1);
              ( "raise",
                Game_spec.Decision
                  {
                    player = Game_spec.P1;
                    actions =
                      [
                        ( "fold",
                          Game_spec.Fold
                            { folder = Game_spec.P1; commit_p0 = c2; commit_p1 = c1 } );
                        ("call", on_match c2);
                      ];
                  } );
            ];
        }
    in
    let after_p0_check =
      Game_spec.Decision
        {
          player = Game_spec.P1;
          actions = [ ("check", on_match base_commit); ("bet", p0_faces_bet) ];
        }
    in
    let after_p0_bet =
      Game_spec.Decision
        {
          player = Game_spec.P1;
          actions =
            [
              ( "fold",
                Game_spec.Fold
                  { folder = Game_spec.P1; commit_p0 = c1; commit_p1 = base_commit } );
              ("call", on_match c1);
              ( "raise",
                Game_spec.Decision
                  {
                    player = Game_spec.P0;
                    actions =
                      [
                        ( "fold",
                          Game_spec.Fold
                            { folder = Game_spec.P0; commit_p0 = c1; commit_p1 = c2 } );
                        ("call", on_match c2);
                      ];
                  } );
            ];
        }
    in
    Game_spec.Decision
      {
        player = Game_spec.P0;
        actions = [ ("check", after_p0_check); ("bet", after_p0_bet) ];
      }
  in
  let flop_chance ~(matched_commit : float) : Game_spec.node =
    let branches =
      List.init 6 (fun board ->
        let r2 =
          build_betting_round
            ~base_commit:matched_commit
            ~bet_size:4.0
            ~on_match:(fun final_c ->
              Game_spec.Showdown { table_id = board; commit = final_c })
        in
        {
          Game_spec.label = Printf.sprintf "b%d" board;
          blocked_mask = 1 lsl board;
          cond_prob = 0.25;
          next = r2;
        })
    in
    Game_spec.Chance branches
  in
  let root =
    build_betting_round
      ~base_commit:1.0
      ~bet_size:2.0
      ~on_match:(fun matched_commit -> flop_chance ~matched_commit)
  in
  {
    Game_spec.name = "leduc_poker_6card";
    deck_mask = (1 lsl 6) - 1;
    dead_pot = 0.0;
    initial_commit_p0 = 1.0;
    initial_commit_p1 = 1.0;
    big_blind = 2.0;
    root_blocked_mask = 0;
    domain;
    initial_range_p0 = uniform6;
    initial_range_p1 = uniform6;
    showdown_specs;
    root;
  }
