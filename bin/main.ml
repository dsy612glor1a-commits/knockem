open Holdem_cfr

type preset =
  | River_medium
  | River_deep
  | Turn_compact

type variant =
  | V0_aos_n2
  | V1_aos_linear
  | V2_soa_cfr
  | V3_soa_sil_2p
  | V4_soa_sil_frb
  | V5_soa_full

let preset_of_string = function
  | "river-medium" -> River_medium
  | "river-deep" -> River_deep
  | "turn-compact" -> Turn_compact
  | s ->
    failwith
      ("Unknown preset: " ^ s
       ^ " (expected river-medium | river-deep | turn-compact)")

let variant_of_string = function
  | "aos_n2" -> V0_aos_n2
  | "aos_linear" -> V1_aos_linear
  | "soa_cfr" -> V2_soa_cfr
  | "soa_sil_2p" -> V3_soa_sil_2p
  | "soa_sil_frb" -> V4_soa_sil_frb
  | "soa_full" -> V5_soa_full
  | s ->
    failwith
      ("Unknown variant: " ^ s
       ^ " (expected aos_n2 | aos_linear | soa_cfr | soa_sil_2p | soa_sil_frb | soa_full)")

let variant_label = function
  | V0_aos_n2 -> "V0: AoS + O(H^2)"
  | V1_aos_linear -> "V1: AoS + O(H) 2P"
  | V2_soa_cfr -> "V2: SoA + CFR+ 2P"
  | V3_soa_sil_2p -> "V3: SoA + SIL 2P"
  | V4_soa_sil_frb -> "V4: SoA + SIL FRB-1P"
  | V5_soa_full -> "V5: SoA + SIL FRB+Prune"

let split_board s =
  List.filter (fun x -> String.length x > 0)
    (String.split_on_char ',' s)

let build_spec ~preset ~board_opt ~range_oop_opt ~range_ip_opt : Game_spec.t =
  match preset with
  | River_medium | River_deep ->
    let board =
      match board_opt with
      | Some s -> split_board s
      | None -> [ "Qs"; "Js"; "9d"; "5c"; "2s" ]
    in
    let cfg =
      match preset with
      | River_medium -> River_subgame.medium_config
      | River_deep -> River_subgame.deep_stack_config
      | Turn_compact -> assert false
    in
    let range_p0 = Option.map (Range_parser.parse_for_board ~board) range_oop_opt in
    let range_p1 = Option.map (Range_parser.parse_for_board ~board) range_ip_opt in
    River_subgame.build_from_board_strings ~board ?range_p0 ?range_p1 cfg
  | Turn_compact ->
    let board =
      match board_opt with
      | Some s -> split_board s
      | None -> [ "Qs"; "Js"; "9d"; "5c" ]
    in
    let range_p0 = Option.map (Range_parser.parse_for_board ~board) range_oop_opt in
    let range_p1 = Option.map (Range_parser.parse_for_board ~board) range_ip_opt in
    Turn_subgame.build_from_board_strings ~board ?range_p0 ?range_p1
      Turn_subgame.compact_config

let soa_config_of_variant = function
  | V2_soa_cfr ->
    {
      Cfr_solver.rule = Cfr_solver.Cfr_plus;
      terminal_kernel = Terminal.Two_pass_linear;
      enable_pruning = false;
    }
  | V3_soa_sil_2p ->
    {
      Cfr_solver.default_config with
      terminal_kernel = Terminal.Two_pass_linear;
      enable_pruning = false;
    }
  | V4_soa_sil_frb ->
    {
      Cfr_solver.default_config with
      terminal_kernel = Terminal.Frb_one_pass;
      enable_pruning = false;
    }
  | V5_soa_full -> Cfr_solver.default_config
  | V0_aos_n2 | V1_aos_linear -> invalid_arg "not an SoA variant"

type bench_result = {
  variant : variant;
  iters : int;
  wall_ms : float;
  iters_per_sec : float;
  minor_words_per_iter : float;
  minor_gcs : int;
  major_gcs : int;
  ev_p0 : float option;
  expl_mbb : float option;
}

let run_single_variant ~spec ~arena ~variant ~warmup ~iters ~compute_br =
  match variant with
  | V0_aos_n2 | V1_aos_linear ->
    let mode =
      match variant with
      | V0_aos_n2 -> Baseline_aos.Naive_n2
      | V1_aos_linear -> Baseline_aos.Linear_two_pass
      | _ -> assert false
    in
    let solver = Baseline_aos.create ~mode spec in
    if warmup > 0 then Baseline_aos.run solver ~iterations:warmup;
    Gc.full_major ();
    let m0 = Gc.minor_words () in
    let s0 = Gc.quick_stat () in
    let t0 = Unix.gettimeofday () in
    Baseline_aos.run solver ~iterations:iters;
    let wall_s = Unix.gettimeofday () -. t0 in
    let m1 = Gc.minor_words () in
    let s1 = Gc.quick_stat () in
    let ev_p0 =
      if compute_br then Some (Baseline_aos.eval_avg_strategy_ev_p0 solver) else None
    in
    {
      variant;
      iters;
      wall_ms = wall_s *. 1000.0;
      iters_per_sec = Float.of_int iters /. Float.max 1e-9 wall_s;
      minor_words_per_iter =
        (m1 -. m0) /. Float.of_int (Int.max 1 iters);
      minor_gcs = s1.Gc.minor_collections - s0.Gc.minor_collections;
      major_gcs = s1.Gc.major_collections - s0.Gc.major_collections;
      ev_p0;
      expl_mbb = None;
    }
  | V2_soa_cfr | V3_soa_sil_2p | V4_soa_sil_frb | V5_soa_full ->
    let config = soa_config_of_variant variant in
    let solver = Cfr_solver.create ~config arena in
    if warmup > 0 then Cfr_solver.run solver ~iterations:warmup;
    Gc.full_major ();
    let m0 = Gc.minor_words () in
    let s0 = Gc.quick_stat () in
    let t0 = Unix.gettimeofday () in
    Cfr_solver.run solver ~iterations:iters;
    let wall_s = Unix.gettimeofday () -. t0 in
    let m1 = Gc.minor_words () in
    let s1 = Gc.quick_stat () in
    let ev_p0, expl_mbb =
      if compute_br then
        let rep =
          Best_response.compute
            ~kernel:Terminal.Frb_one_pass
            arena
            ~strategy:(Cfr_solver.extract_average_strategy solver)
        in
        (Some rep.Best_response.ev_p0, Some rep.Best_response.exploitability_mbb)
      else
        (None, None)
    in
    {
      variant;
      iters;
      wall_ms = wall_s *. 1000.0;
      iters_per_sec =
        Float.of_int iters /. Float.max 1e-9 wall_s;
      minor_words_per_iter =
        (m1 -. m0) /. Float.of_int (Int.max 1 iters);
      minor_gcs = s1.Gc.minor_collections - s0.Gc.minor_collections;
      major_gcs = s1.Gc.major_collections - s0.Gc.major_collections;
      ev_p0;
      expl_mbb;
    }

let print_arena_header (arena : Arena.t) ~(preset_name : string) =
  let persist_mb =
    Float.of_int (Arena.persistent_payload_bytes arena) /. (1024.0 *. 1024.0)
  in
  let ws_mb =
    Float.of_int (Arena.workspace_payload_bytes arena) /. (1024.0 *. 1024.0)
  in
  Printf.printf "=== Hold'em CFR+ Benchmark [%s] (OCaml %s) ===\n"
    preset_name Sys.ocaml_version;
  Printf.printf
    "Hands=%d | Nodes=%d | DecisionNodes=%d | Depth=%d | Persistent=%.2f MB | Workspace=%.2f MB\n\n%!"
    arena.Arena.num_hands arena.Arena.num_nodes
    arena.Arena.num_decision_nodes arena.Arena.max_depth persist_mb ws_mb

let () =
  let mode = ref "ablation" in
  let preset_str = ref "river-medium" in
  let variant_str = ref "soa_full" in
  let iters = ref 50 in
  let warmup = ref 5 in
  let include_n2 = ref false in
  let compute_br = ref true in
  let board_opt = ref None in
  let range_oop_opt = ref None in
  let range_ip_opt = ref None in
  let specs =
    [
      ("--mode", Arg.Set_string mode,
       " Mode: ablation | perf-target | solve (default: ablation)");
      ("--preset", Arg.Set_string preset_str,
       " Preset: river-medium | river-deep | turn-compact");
      ("--variant", Arg.Set_string variant_str,
       " Variant for perf-target: aos_n2 | aos_linear | soa_cfr | soa_sil_2p | soa_sil_frb | soa_full");
      ("--iters", Arg.Set_int iters,
       " Measured iterations (default: 50)");
      ("--warmup", Arg.Set_int warmup,
       " Warmup iterations before timing/GC (default: 5)");
      ("--include-n2", Arg.Set include_n2,
       " Include V0 AoS O(H^2) in ablation");
      ("--no-br", Arg.Clear compute_br,
       " Skip Best-Response evaluation (recommended for perf stat)");
      ("--board", Arg.String (fun s -> board_opt := Some s),
       " Comma-separated board cards");
      ("--range-oop", Arg.String (fun s -> range_oop_opt := Some s),
       " OOP range string");
      ("--range-ip", Arg.String (fun s -> range_ip_opt := Some s),
       " IP range string");
    ]
  in
  Arg.parse specs (fun _ -> ()) "holdem-cfr benchmark & solver CLI";

  let preset = preset_of_string !preset_str in
  let spec =
    build_spec
      ~preset
      ~board_opt:!board_opt
      ~range_oop_opt:!range_oop_opt
      ~range_ip_opt:!range_ip_opt
  in
  let arena = Arena.compile spec in
  match !mode with
  | "ablation" ->
    print_arena_header arena ~preset_name:!preset_str;
    let variants =
      let base =
        [ V1_aos_linear; V2_soa_cfr; V3_soa_sil_2p;
          V4_soa_sil_frb; V5_soa_full ]
      in
      if !include_n2 then V0_aos_n2 :: base else base
    in
    let results =
      List.map
        (fun v ->
          run_single_variant ~spec ~arena ~variant:v
            ~warmup:!warmup ~iters:!iters ~compute_br:!compute_br)
        variants
    in
    let ref_ms =
      match List.find_opt (fun r -> r.variant = V1_aos_linear) results with
      | Some r -> r.wall_ms
      | None -> (List.hd results).wall_ms
    in
    Printf.printf
      "| Variant | Time (ms) | Iters/s | Speedup vs V1 | Minor Words/Iter | GC (min/maj) | Expl (mbb/h) |\n";
    Printf.printf "|---|---|---|---|---|---|---|\n";
    List.iter
      (fun r ->
        let expl_s =
          match r.expl_mbb with
          | Some e -> Printf.sprintf "%.2f" e
          | None -> "-"
        in
        Printf.printf
          "| %-23s | %9.1f | %7.1f | %12.2fx | %16.1f | %4d / %-4d | %12s |\n%!"
          (variant_label r.variant) r.wall_ms r.iters_per_sec
          (ref_ms /. Float.max 1e-6 r.wall_ms)
          r.minor_words_per_iter r.minor_gcs r.major_gcs expl_s)
      results
  | "perf-target" ->
    let v = variant_of_string !variant_str in
    let r =
      run_single_variant ~spec ~arena ~variant:v
        ~warmup:!warmup ~iters:!iters ~compute_br:false
    in
    Printf.printf
      "[perf-target] preset=%s variant=%s iters=%d wall_ms=%.1f iters_per_sec=%.2f minor_words/iter=%.1f gc=%d/%d\n%!"
      !preset_str !variant_str r.iters r.wall_ms r.iters_per_sec
      r.minor_words_per_iter r.minor_gcs r.major_gcs
  | "solve" ->
    print_arena_header arena ~preset_name:!preset_str;
    let r =
      run_single_variant ~spec ~arena ~variant:V5_soa_full
        ~warmup:0 ~iters:!iters ~compute_br:true
    in
    let ev = Option.value r.ev_p0 ~default:0.0 in
    let expl = Option.value r.expl_mbb ~default:0.0 in
    Printf.printf
      "[solve] iters=%d | time=%.1f ms (%.1f iters/s) | EV_OOP=%.4f chips | Exploitability=%.2f mbb/hand\n%!"
      r.iters r.wall_ms r.iters_per_sec ev expl
  | m -> failwith ("Unknown mode: " ^ m)
