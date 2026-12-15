open Quant_risk

let splitmix64 state =
  let open Int64 in
  let z = add state 0x9e3779b97f4a7c15L in
  let z = logxor z (shift_right_logical z 30) in
  let z = mul z 0xbf58476d1ce4e5b9L in
  let z = logxor z (shift_right_logical z 27) in
  let z = mul z 0x94d049bb133111ebL in
  let out = logxor z (shift_right_logical z 31) in
  (out, out)

let uniform01 state =
  let next_state, raw = splitmix64 state in
  let top53 = Int64.shift_right_logical raw 11 in
  let u = Int64.to_float top53 /. 9007199254740992.0 in
  (next_state, u)

let standard_normal state =
  let s1, u1 = uniform01 state in
  let s2, u2 = uniform01 s1 in
  let u1_safe = if u1 < 1e-12 then 1e-12 else u1 in
  let z = sqrt (-2.0 *. log u1_safe) *. cos (2.0 *. Float.pi *. u2) in
  (s2, z)

let synthetic_returns ~seed ~n_assets ~n_obs =
  let state = ref (Int64.of_int seed) in
  let factor = Array.make n_obs 0.0 in
  for t = 0 to n_obs - 1 do
    let next_s, z_f = standard_normal !state in
    state := next_s;
    factor.(t) <- 0.012 *. z_f
  done;
  Array.init n_assets (fun i ->
      let beta = 0.6 +. (0.25 *. float_of_int i) in
      let idio_scale = 0.008 +. (0.002 *. float_of_int (i mod 3)) in
      Array.init n_obs (fun t ->
          let next_s, z_e = standard_normal !state in
          state := next_s;
          0.0004 +. (beta *. factor.(t)) +. (idio_scale *. z_e)))

let load_returns_csv (path : string) : (float array array, Types.error) result =
  if not (Sys.file_exists path) then
    Error (Types.Invalid_argument ("CSV file not found: " ^ path))
  else
    let ic = open_in path in
    let parse_row line_no line =
      let cells =
        line |> String.split_on_char ',' |> List.map String.trim
      in
      let parse_cell cell =
        try
          let v = float_of_string cell in
          if Float.is_finite v then `Ok v
          else `Bad ("CSV line " ^ string_of_int line_no ^ " has non-finite value: " ^ cell)
        with Failure _ -> `Non_float
      in
      let parsed = List.map parse_cell cells in
      let has_bad =
        List.exists (function `Bad _ -> true | _ -> false) parsed
      in
      match
        List.find_opt (function `Bad _ -> true | _ -> false) parsed
      with
      | Some (`Bad msg) -> `Err msg
      | _ when not has_bad && List.for_all (function `Ok _ -> true | _ -> false) parsed ->
          let vals =
            Array.of_list
              (List.map (function `Ok v -> v | _ -> assert false) parsed)
          in
          `Data vals
      | _ when line_no = 1 -> `Header
      | _ ->
          `Err
            ("CSV line " ^ string_of_int line_no ^ " has non-numeric return entry: " ^ line)
    in
    let rec read_lines line_no acc_rows expected_cols =
      match input_line ic with
      | line ->
          let trimmed = String.trim line in
          if trimmed = "" || trimmed.[0] = '#' then
            read_lines (line_no + 1) acc_rows expected_cols
          else (
            match parse_row line_no trimmed with
            | `Err msg ->
                close_in ic;
                Error (Types.Invalid_argument msg)
            | `Header ->
                read_lines (line_no + 1) acc_rows expected_cols
            | `Data row ->
                let n_cols = Array.length row in
                if n_cols = 0 then (
                  close_in ic;
                  Error
                    (Types.Invalid_argument
                       ("CSV line " ^ string_of_int line_no ^ " is empty")))
                else (
                  match expected_cols with
                  | Some exp when exp <> n_cols ->
                      close_in ic;
                      Error
                        (Types.Invalid_argument
                           (Printf.sprintf
                              "CSV line %d has %d columns, expected %d"
                              line_no n_cols exp))
                  | _ ->
                      read_lines (line_no + 1) (row :: acc_rows)
                        (Some n_cols)))
      | exception End_of_file ->
          close_in ic;
          let rows = Array.of_list (List.rev acc_rows) in
          if Array.length rows = 0 then
            Error
              (Types.Invalid_argument
                 ("CSV file has no return observations: " ^ path))
          else
            (* Transpose observation rows (time x asset) into asset x time *)
            let n_obs_csv = Array.length rows in
            let n_assets_csv = Array.length rows.(0) in
            let by_asset =
              Array.init n_assets_csv (fun a ->
                  Array.init n_obs_csv (fun t -> rows.(t).(a)))
            in
            Ok by_asset
    in
    read_lines 1 [] None

let format_strategy_json (m : Backtest.strategy_metrics) =
  Printf.sprintf
    "{\n      \"breach_count\": %d,\n      \"breach_rate\": %.6f,\n      \"mean_gross_return\": %.6f,\n      \"mean_net_return\": %.6f,\n      \"realized_vol\": %.6f,\n      \"max_drawdown\": %.6f,\n      \"avg_one_way_turnover\": %.6f,\n      \"total_transaction_cost\": %.6f,\n      \"cumulative_gross_return\": %.6f,\n      \"cumulative_net_return\": %.6f,\n      \"kupiec_lr_pof\": %.6f,\n      \"christoffersen_lr_ind\": %.6f,\n      \"christoffersen_lr_cc\": %.6f\n    }"
    m.breach_count m.breach_rate m.mean_gross_return m.mean_net_return m.realized_vol
    m.max_drawdown m.avg_one_way_turnover m.total_transaction_cost
    m.cumulative_gross_return m.cumulative_net_return m.coverage.kupiec_lr_pof
    m.coverage.christoffersen_lr_ind m.coverage.christoffersen_lr_cc

let print_json (bt : Backtest.backtest_summary) =
  let scheme_str =
    match bt.scheme with
    | Backtest.Rolling { window } ->
        Printf.sprintf "{\"type\": \"rolling\", \"window\": %d}" window
    | Backtest.Expanding { min_history } ->
        Printf.sprintf "{\"type\": \"expanding\", \"min_history\": %d}" min_history
  in
  Printf.printf
    "{\n  \"scheme\": %s,\n  \"confidence\": %.4f,\n  \"steps\": %d,\n  \"breach_count\": %d,\n  \"breach_rate\": %.6f,\n  \"mean_realized_return\": %.6f,\n  \"mean_realized_loss\": %.6f,\n  \"cumulative_return\": %.6f,\n  \"avg_one_way_turnover\": %.6f,\n  \"total_transaction_cost\": %.6f,\n  \"cumulative_net_return\": %.6f,\n  \"baselines\": {\n    \"equal_weight\": %s,\n    \"inverse_vol\": %s,\n    \"erc\": %s\n  }\n}\n"
    scheme_str bt.confidence (Array.length bt.steps) bt.breach_count bt.breach_rate
    bt.mean_realized_return bt.mean_realized_loss bt.cumulative_return
    bt.avg_one_way_turnover bt.total_transaction_cost bt.cumulative_net_return
    (format_strategy_json bt.equal_weight_metrics)
    (format_strategy_json bt.inverse_vol_metrics)
    (format_strategy_json bt.erc_metrics)

let print_text (bt : Backtest.backtest_summary) =
  let scheme_label =
    match bt.scheme with
    | Backtest.Rolling { window } -> Printf.sprintf "rolling(window=%d)" window
    | Backtest.Expanding { min_history } ->
        Printf.sprintf "expanding(min_history=%d)" min_history
  in
  Printf.printf "ocaml-quant-risk backtest summary\n";
  Printf.printf "  scheme:                %s\n" scheme_label;
  Printf.printf "  confidence:            %.2f\n" bt.confidence;
  Printf.printf "  out-of-sample steps:   %d\n" (Array.length bt.steps);
  Printf.printf "  VaR breaches:          %d (%.2f%%)\n" bt.breach_count
    (bt.breach_rate *. 100.0);
  Printf.printf "  mean realized return:  %.6f\n" bt.mean_realized_return;
  Printf.printf "  mean realized loss:    %.6f\n" bt.mean_realized_loss;
  Printf.printf "  cumulative gross ret:  %.6f\n" bt.cumulative_return;
  Printf.printf "  cumulative net ret:    %.6f\n" bt.cumulative_net_return;
  Printf.printf "  avg one-way turnover:  %.6f\n" bt.avg_one_way_turnover;
  Printf.printf "  total tx cost:         %.6f\n" bt.total_transaction_cost;
  Printf.printf "  baselines (net cum / maxDD / TO / Kupiec LR_pof):\n";
  List.iter
    (fun (m : Backtest.strategy_metrics) ->
      Printf.printf "    %-13s net=%.6f  maxDD=%.6f  TO=%.6f  LR_pof=%.4f\n" m.name
        m.cumulative_net_return m.max_drawdown m.avg_one_way_turnover
        m.coverage.kupiec_lr_pof)
    [ bt.equal_weight_metrics; bt.inverse_vol_metrics; bt.erc_metrics ]

let () =
  let format = ref "text" in
  let scheme_name = ref "rolling" in
  let confidence = ref 0.95 in
  let window = ref 30 in
  let rebalance_every = ref 1 in
  let cost_bps = ref 0.0 in
  let seed = ref 20261215 in
  let n_assets = ref 4 in
  let n_obs = ref 120 in
  let csv_path = ref "" in
  let usage =
    "ocaml-quant-risk [--format text|json] [--scheme rolling|expanding] [--confidence FLOAT] [--window INT] [--rebalance-every INT] [--cost-bps FLOAT] [--seed INT] [--csv PATH]"
  in
  let specs =
    [
      ("--format", Arg.Set_string format, "Output format (text or json)");
      ("--scheme", Arg.Set_string scheme_name, "Walk-forward scheme (rolling or expanding)");
      ("--confidence", Arg.Set_float confidence, "Confidence level in (0, 1) for VaR/CVaR");
      ("--window", Arg.Set_int window, "Rolling window or expanding min_history size");
      ("--rebalance-every", Arg.Set_int rebalance_every, "Rebalance every K steps (>= 1)");
      ("--cost-bps", Arg.Set_float cost_bps, "One-way transaction cost in basis points");
      ("--seed", Arg.Set_int seed, "Deterministic seed for synthetic return series");
      ("--assets", Arg.Set_int n_assets, "Number of synthetic assets");
      ("--obs", Arg.Set_int n_obs, "Number of return observations");
      ("--csv", Arg.Set_string csv_path, "Path to CSV matrix of asset returns (rows=obs, cols=assets)");
    ]
  in
  Arg.parse specs (fun _ -> raise (Arg.Bad "unexpected positional argument")) usage;
  let fmt_res =
    match !format with
    | "text" | "json" -> Ok !format
    | other ->
        Error
          (Types.Invalid_argument
             ("unsupported format '" ^ other ^ "', expected text or json"))
  in
  let scheme_res =
    match !scheme_name with
    | "rolling" -> Ok (Backtest.Rolling { window = !window })
    | "expanding" -> Ok (Backtest.Expanding { min_history = !window })
    | other ->
        Error
          (Types.Invalid_argument
             ("unsupported scheme '" ^ other ^ "', expected rolling or expanding"))
  in
  let returns_res =
    if String.trim !csv_path <> "" then load_returns_csv (String.trim !csv_path)
    else Ok (synthetic_returns ~seed:!seed ~n_assets:!n_assets ~n_obs:!n_obs)
  in
  let cov_method = Covariance.Ledoit_wolf { ddof = 1 } in
  let erc_config = Allocation.default_erc_config in
  let backtest_config =
    { Backtest.rebalance_every = !rebalance_every; cost_bps = !cost_bps }
  in
  let res =
    match (fmt_res, scheme_res, returns_res) with
    | Error e, _, _ | _, Error e, _ | _, _, Error e -> Error e
    | Ok f, Ok scheme, returns_res -> (match returns_res with Error e -> Error e | Ok returns_by_asset -> 
        match
          Backtest.run_erc_backtest_with_config ~scheme ~confidence:!confidence
            ~cov_method ~erc_config ~budgets:None ~backtest_config ~returns_by_asset
        with
        | Error e -> Error e
        | Ok bt ->
            if f = "json" then print_json bt else print_text bt;
            Ok ())
  in
  match res with
  | Ok () -> ()
  | Error err ->
      prerr_endline ("Error: " ^ Types.string_of_error err);
      exit 1
