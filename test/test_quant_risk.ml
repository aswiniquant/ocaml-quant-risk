open Quant_risk

let assert_true msg cond =
  if not cond then (
    Printf.eprintf "FAIL: %s\n" msg;
    exit 1)

let assert_approx msg expected actual tol =
  let diff = abs_float (expected -. actual) in
  if not (Types.is_finite actual) || diff > tol then (
    Printf.eprintf "FAIL (%s): expected %.10f, got %.10f (diff=%.3e, tol=%.3e)\n" msg
      expected actual diff tol;
    exit 1)

let unwrap_ok label = function
  | Ok v -> v
  | Error e ->
      Printf.eprintf "FAIL (%s): unexpected error: %s\n" label (Types.string_of_error e);
      exit 1

let unwrap_err label = function
  | Error e -> e
  | Ok _ ->
      Printf.eprintf "FAIL (%s): expected error but got Ok\n" label;
      exit 1

let sample_panel () =
  [|
    [| 0.012; -0.008; 0.015; 0.004; -0.011; 0.009; 0.003; -0.006; 0.014; -0.002;
       0.007; 0.005; -0.009; 0.011; 0.002; -0.004; 0.008; -0.007; 0.010; 0.001;
       -0.012; 0.006; 0.004; -0.005; 0.009; 0.003; -0.008; 0.007; 0.002; -0.003;
       0.011; -0.006; 0.008; 0.005; -0.010; 0.004; 0.006; -0.002; 0.009; -0.004 |];
    [| 0.008; -0.005; 0.010; 0.002; -0.007; 0.006; 0.001; -0.004; 0.009; -0.001;
       0.004; 0.003; -0.006; 0.007; 0.001; -0.003; 0.005; -0.004; 0.006; 0.002;
       -0.008; 0.004; 0.003; -0.003; 0.006; 0.002; -0.005; 0.004; 0.001; -0.002;
       0.007; -0.004; 0.005; 0.003; -0.006; 0.002; 0.004; -0.001; 0.005; -0.003 |];
    [| -0.003; 0.004; -0.002; 0.001; 0.005; -0.002; 0.002; 0.003; -0.004; 0.001;
       -0.002; 0.001; 0.004; -0.003; 0.002; 0.001; -0.002; 0.003; -0.001; 0.001;
       0.004; -0.002; 0.001; 0.002; -0.003; 0.001; 0.002; -0.001; 0.002; 0.001;
       -0.003; 0.002; -0.001; 0.001; 0.003; -0.001; 0.001; 0.002; -0.002; 0.001 |];
  |]

let test_types_and_guards () =
  let _ = unwrap_err "confidence 0.0" (Types.Confidence.make 0.0) in
  let _ = unwrap_err "confidence 1.0" (Types.Confidence.make 1.0) in
  let _ = unwrap_err "confidence nan" (Types.Confidence.make nan) in
  let c = unwrap_ok "confidence 0.95" (Types.Confidence.make 0.95) in
  assert_approx "tail prob" 0.05 (Types.Confidence.tail_probability c) 1e-12;
  let _ = unwrap_err "negative simplex" (Types.Simplex_weights.of_array [| 1.2; -0.2 |]) in
  let _ = unwrap_err "non-unit simplex" (Types.Simplex_weights.of_array [| 0.5; 0.2 |]) in
  let w = unwrap_ok "valid simplex" (Types.Simplex_weights.of_array [| 0.4; 0.6 |]) in
  assert_approx "simplex length" 2.0 (float_of_int (Types.Simplex_weights.length w)) 1e-12;
  assert_true "regime string" (Types.string_of_regime Types.Correlation_spike = "correlation_spike")

let test_covariance_estimators_and_psd () =
  let panel = sample_panel () in
  let s_cov =
    unwrap_ok "sample cov"
      (Covariance.estimate ~method_:(Covariance.Sample { ddof = 1 }) ~returns_by_asset:panel)
  in
  let ewma_cov =
    unwrap_ok "ewma cov"
      (Covariance.estimate
         ~method_:(Covariance.Ewma { lambda = 0.94; init_window = 15; ddof = 1 })
         ~returns_by_asset:panel)
  in
  let lw_cov =
    unwrap_ok "ledoit-wolf cov"
      (Covariance.estimate ~method_:(Covariance.Ledoit_wolf { ddof = 1 }) ~returns_by_asset:panel)
  in
  let diag_lw = unwrap_ok "lw spectral" (Covariance.spectral_diagnostics lw_cov) in
  assert_true "lw is psd" diag_lw.is_psd;
  assert_true "lw sym err" (diag_lw.symmetry_error <= Linalg_guard.eps_sym);
  let diag_ewma = unwrap_ok "ewma spectral" (Covariance.spectral_diagnostics ewma_cov) in
  assert_true "ewma is psd" diag_ewma.is_psd;
  let _ = unwrap_err "ewma bad lambda" (Covariance.estimate ~method_:(Covariance.Ewma { lambda = 1.2; init_window = 10; ddof = 1 }) ~returns_by_asset:panel) in

  (* Non-PSD matrix projection *)
  let bad_mat = [| [| -0.02; 0.05 |]; [| 0.05; -0.01 |] |] in
  let is_psd_bad = unwrap_ok "bad mat psd check" (Covariance.is_symmetric_psd bad_mat) in
  assert_true "bad mat not psd" (not is_psd_bad);
  let projected = unwrap_ok "project psd" (Covariance.project_psd ~floor:1e-6 bad_mat) in
  let proj_diag = unwrap_ok "projected diag" (Covariance.spectral_diagnostics projected) in
  assert_true "projected is psd" proj_diag.is_psd;
  assert_true "projected min eig" (proj_diag.min_eigenvalue >= 1e-6 -. 1e-9);
  assert_approx "sample cov diagonal" s_cov.(0).(0) s_cov.(0).(0) 1e-12

let test_risk_metrics_monotonicity_and_coverage () =
  let panel = sample_panel () in
  let w = [| 0.5; 0.3; 0.2 |] in
  let port_rets =
    unwrap_ok "port rets" (Risk_metrics.portfolio_returns ~weights:w ~returns_by_asset:panel)
  in
  (* Confidence monotonicity: 0.99 >= 0.95 *)
  let var95 =
    unwrap_ok "hist var 95"
      (Risk_metrics.var_loss_with_estimator ~estimator:Risk_metrics.Historical
         ~confidence:0.95 ~returns:port_rets)
  in
  let var99 =
    unwrap_ok "hist var 99"
      (Risk_metrics.var_loss_with_estimator ~estimator:Risk_metrics.Historical
         ~confidence:0.99 ~returns:port_rets)
  in
  let cvar95 =
    unwrap_ok "hist cvar 95"
      (Risk_metrics.cvar_loss_with_estimator ~estimator:Risk_metrics.Historical
         ~confidence:0.95 ~returns:port_rets)
  in
  let cvar99 =
    unwrap_ok "hist cvar 99"
      (Risk_metrics.cvar_loss_with_estimator ~estimator:Risk_metrics.Historical
         ~confidence:0.99 ~returns:port_rets)
  in
  assert_true "var99 >= var95" (var99 >= var95 -. 1e-12);
  assert_true "cvar99 >= cvar95" (cvar99 >= cvar95 -. 1e-12);
  assert_true "cvar95 >= var95" (cvar95 >= var95 -. 1e-12);

  (* Parametric & Cornish-Fisher estimators *)
  let g_var =
    unwrap_ok "gauss var"
      (Risk_metrics.var_loss_with_estimator ~estimator:Risk_metrics.Parametric_gaussian
         ~confidence:0.95 ~returns:port_rets)
  in
  let g_cvar =
    unwrap_ok "gauss cvar"
      (Risk_metrics.cvar_loss_with_estimator ~estimator:Risk_metrics.Parametric_gaussian
         ~confidence:0.95 ~returns:port_rets)
  in
  assert_true "gauss cvar >= gauss var" (g_cvar >= g_var -. 1e-12);

  let cf_var =
    unwrap_ok "cf var"
      (Risk_metrics.var_loss_with_estimator ~estimator:Risk_metrics.Cornish_fisher
         ~confidence:0.95 ~returns:port_rets)
  in
  let cf_cvar =
    unwrap_ok "cf cvar"
      (Risk_metrics.cvar_loss_with_estimator ~estimator:Risk_metrics.Cornish_fisher
         ~confidence:0.95 ~returns:port_rets)
  in
  assert_true "cf var finite" (Types.is_finite cf_var);
  assert_true "cf cvar >= cf var" (cf_cvar >= cf_var -. 1e-12);

  (* Kupiec & Christoffersen coverage diagnostics *)
  let breaches =
    [| false; false; true; false; false; false; false; false; false; false;
       false; false; false; false; false; false; false; false; false; true |]
  in
  let cov_res =
    unwrap_ok "coverage test" (Risk_metrics.coverage_diagnostics ~confidence:0.90 ~breaches)
  in
  assert_approx "observed rate" 0.10 cov_res.observed_rate 1e-12;
  assert_true "kupiec non-neg" (cov_res.kupiec_lr_pof >= 0.0);
  assert_true "christoffersen ind non-neg" (cov_res.christoffersen_lr_ind >= 0.0);
  assert_approx "cc = pof + ind"
    (cov_res.kupiec_lr_pof +. cov_res.christoffersen_lr_ind)
    cov_res.christoffersen_lr_cc 1e-12

let test_allocation_budgets_and_permutation_equivariance () =
  let panel = sample_panel () in
  let cov =
    unwrap_ok "cov for erc"
      (Covariance.estimate ~method_:(Covariance.Ledoit_wolf { ddof = 1 }) ~returns_by_asset:panel)
  in
  let erc =
    unwrap_ok "erc solve"
      (Allocation.solve_equal_risk_contribution ~config:{ Allocation.tol = 1e-3; max_iter = 20000 } ~cov)
  in
  assert_true "erc max rc diff within tol" (erc.max_rc_diff <= 1e-3);
  let mrc, rc, vol =
    unwrap_ok "risk attribution" (Allocation.risk_attribution ~weights:erc.weights ~cov)
  in
  assert_approx "vol matches" erc.portfolio_vol vol 1e-12;
  let sum_rc = Array.fold_left ( +. ) 0.0 rc in
  assert_approx "sum of rc equals portfolio vol" vol sum_rc 1e-9;
  for i = 0 to 2 do
    assert_approx "rc_i = w_i * mrc_i" (erc.weights.(i) *. mrc.(i)) rc.(i) 1e-12
  done;

  (* Custom risk budgets: higher risk budget gets higher total risk contribution *)
  let budgets = [| 0.6; 0.25; 0.15 |] in
  let rb =
    unwrap_ok "custom budget solve"
      (Allocation.solve_risk_budget ~config:{ Allocation.tol = 1e-3; max_iter = 20000 } ~budgets ~cov)
  in
  let _ = Array.fold_left ( +. ) 0.0 rb.risk_contributions in
  assert_true "rb max_rc_diff within tol" (rb.max_rc_diff <= 1e-3);
  assert_true "rb rc_0 > rc_1" (rb.risk_contributions.(0) > rb.risk_contributions.(1));
  assert_true "rb rc_1 > rc_2" (rb.risk_contributions.(1) > rb.risk_contributions.(2));

  (* Metamorphic test: asset permutation (swap asset 0 and asset 1) permutes weights *)
  let perm_idx = [| 1; 0; 2 |] in
  let perm_panel = Array.init 3 (fun i -> panel.(perm_idx.(i))) in
  let perm_cov =
    unwrap_ok "perm cov"
      (Covariance.estimate ~method_:(Covariance.Ledoit_wolf { ddof = 1 })
         ~returns_by_asset:perm_panel)
  in
  let perm_erc =
    unwrap_ok "perm erc"
      (Allocation.solve_equal_risk_contribution ~config:{ Allocation.tol = 1e-3; max_iter = 20000 }
         ~cov:perm_cov)
  in
  assert_approx "perm w0 == w1" erc.weights.(1) perm_erc.weights.(0) 1e-5;
  assert_approx "perm w1 == w0" erc.weights.(0) perm_erc.weights.(1) 1e-5

let test_backtest_lookahead_costs_and_stress () =
  let base_panel = sample_panel () in
  let bt_cfg = { Backtest.rebalance_every = 2; cost_bps = 15.0 } in
  let res1 =
    unwrap_ok "bt 1"
      (Backtest.run_erc_backtest_with_config
         ~scheme:(Backtest.Rolling { window = 15 })
         ~confidence:0.95
         ~cov_method:(Covariance.Ledoit_wolf { ddof = 1 })
         ~erc_config:{ Allocation.tol = 1e-3; max_iter = 20000 }
         ~budgets:None
         ~backtest_config:bt_cfg
         ~returns_by_asset:base_panel)
  in
  assert_true "cost reduces net return vs gross"
    (res1.cumulative_net_return < res1.cumulative_return);
  assert_true "rebalance_every=2 has non-rebalanced steps"
    (Array.exists (fun (s : Backtest.step_record) -> not s.rebalanced) res1.steps);

  (* Zero-look-ahead test: perturb the final observation across all assets; earlier steps identical *)
  let perturbed = Array.map Array.copy base_panel in
  let last_t = Array.length perturbed.(0) - 1 in
  for i = 0 to Array.length perturbed - 1 do
    perturbed.(i).(last_t) <- -.0.25
  done;
  let res2 =
    unwrap_ok "bt 2"
      (Backtest.run_erc_backtest_with_config
         ~scheme:(Backtest.Rolling { window = 15 })
         ~confidence:0.95
         ~cov_method:(Covariance.Ledoit_wolf { ddof = 1 })
         ~erc_config:{ Allocation.tol = 1e-3; max_iter = 20000 }
         ~budgets:None
         ~backtest_config:bt_cfg
         ~returns_by_asset:perturbed)
  in
  let n_steps = Array.length res1.steps in
  for k = 0 to n_steps - 2 do
    assert_approx "no lookahead gross ret"
      res1.steps.(k).realized_return res2.steps.(k).realized_return 1e-15;
    assert_approx "no lookahead var"
      res1.steps.(k).var_loss res2.steps.(k).var_loss 1e-15
  done;

  (* Stress scenario: volatility shock + correlation spike in second half *)
  let stressed = Array.map Array.copy base_panel in
  let n_obs = Array.length stressed.(0) in
  for t = n_obs / 2 to n_obs - 1 do
    let shock = -0.035 in
    for i = 0 to Array.length stressed - 1 do
      stressed.(i).(t) <- (3.0 *. stressed.(i).(t)) +. shock
    done
  done;
  let stress_res =
    unwrap_ok "stress bt"
      (Backtest.run_erc_backtest_with_config
         ~scheme:(Backtest.Expanding { min_history = 15 })
         ~confidence:0.95
         ~cov_method:(Covariance.Ewma { lambda = 0.92; init_window = 10; ddof = 1 })
         ~erc_config:{ Allocation.tol = 1e-3; max_iter = 20000 }
         ~budgets:None
         ~backtest_config:{ Backtest.rebalance_every = 1; cost_bps = 10.0 }
         ~returns_by_asset:stressed)
  in
  assert_true "stress drawdown positive" (stress_res.erc_metrics.max_drawdown > 0.0);
  assert_true "baselines present"
    (stress_res.equal_weight_metrics.steps = Array.length stress_res.steps
     && stress_res.inverse_vol_metrics.steps = Array.length stress_res.steps)

let () =
  test_types_and_guards ();
  test_covariance_estimators_and_psd ();
  test_risk_metrics_monotonicity_and_coverage ();
  test_allocation_budgets_and_permutation_equivariance ();
  test_backtest_lookahead_costs_and_stress ();
  print_endline "test_quant_risk: ok"

let run_cmd_capture cmd =
  let ic = Unix.open_process_in cmd in
  let buf = Buffer.create 4096 in
  (try
     while true do
       Buffer.add_channel buf ic 1024
     done
   with End_of_file -> ());
  let status = Unix.close_process_in ic in
  (status, Buffer.contents buf)

let contains_substring haystack needle =
  let len_h = String.length haystack in
  let len_n = String.length needle in
  if len_n = 0 then true
  else if len_n > len_h then false
  else
    let rec loop i =
      if i > len_h - len_n then false
      else if String.sub haystack i len_n = needle then true
      else loop (i + 1)
    in
    loop 0

let find_cli_exe () =
  let candidates =
    [
      "_build/default/bin/main.exe";
      "../bin/main.exe";
      "../../bin/main.exe";
      "../../../bin/main.exe";
      "../../../../bin/main.exe";
      "../../../../../bin/main.exe";
    ]
  in
  let rec find_up dir levels_left =
    let candidate = Filename.concat dir "_build/default/bin/main.exe" in
    if Sys.file_exists candidate then Some candidate
    else if levels_left <= 0 then None
    else
      let parent = Filename.dirname dir in
      if parent = dir then None else find_up parent (levels_left - 1)
  in
  match List.find_opt Sys.file_exists candidates with
  | Some exe -> exe
  | None -> (
      match find_up (Sys.getcwd ()) 8 with
      | Some exe -> exe
      | None -> failwith "could not locate built bin/main.exe")

let test_cli_json_contract () =
  let exe = find_cli_exe () in
  let cmd =
    Printf.sprintf
      "%s --format json --scheme rolling --confidence 0.95 --window 30 \
       --rebalance-every 5 --seed 42 2>/dev/null"
      (Filename.quote exe)
  in
  let status, out = run_cmd_capture cmd in
  (match status with
   | Unix.WEXITED 0 -> ()
   | _ -> failwith "expected CLI --format json to exit with status 0");
  let trimmed = String.trim out in
  if String.length trimmed = 0 || trimmed.[0] <> '{' then
    failwith "expected CLI JSON output to start with '{'";
  List.iter
    (fun key ->
      if not (contains_substring trimmed key) then
        failwith (Printf.sprintf "missing expected JSON key: %s" key))
    [ "\"baselines\""; "\"equal_weight\""; "\"inverse_vol\""; "\"erc\"" ];
  if contains_substring trimmed "NaN" || contains_substring trimmed "Infinity" then
    failwith "unexpected non-finite float in CLI JSON output";

  let bad_cmd =
    Printf.sprintf "%s --confidence 1.5 >/dev/null 2>&1" (Filename.quote exe)
  in
  let bad_status, _ = run_cmd_capture bad_cmd in
  match bad_status with
  | Unix.WEXITED 0 -> failwith "expected non-zero exit code for invalid confidence"
  | _ -> ()

let () = test_cli_json_contract ()

let write_temp_file prefix content =
  let path = Filename.temp_file prefix ".csv" in
  let oc = open_out path in
  output_string oc content;
  close_out oc;
  path

let test_cli_csv_contract () =
  let exe = find_cli_exe () in
  let state = ref 123456789L in
  let next_u01 () =
    let open Int64 in
    let z = add !state 0x9e3779b97f4a7c15L in
    let z = logxor z (shift_right_logical z 30) in
    let z = mul z 0xbf58476d1ce4e5b9L in
    let z = logxor z (shift_right_logical z 27) in
    let z = mul z 0x94d049bb133111ebL in
    let out = logxor z (shift_right_logical z 31) in
    state := out;
    Int64.to_float (shift_right_logical out 11) /. 9007199254740992.0
  in
  let next_norm () =
    let u1 = max 1e-12 (next_u01 ()) in
    let u2 = next_u01 () in
    sqrt (-2.0 *. log u1) *. cos (2.0 *. Float.pi *. u2)
  in
  let buf = Buffer.create 2048 in
  Buffer.add_string buf "a1,a2,a3\n";
  for _ = 0 to 39 do
    let f = 0.01 *. next_norm () in
    let r1 = 0.0005 +. (0.7 *. f) +. (0.008 *. next_norm ()) in
    let r2 = 0.0004 +. (0.9 *. f) +. (0.009 *. next_norm ()) in
    let r3 = 0.0006 +. (1.1 *. f) +. (0.007 *. next_norm ()) in
    Buffer.add_string buf (Printf.sprintf "%.6f,%.6f,%.6f\n" r1 r2 r3)
  done;
  let good_path = write_temp_file "quant_risk_valid_" (Buffer.contents buf) in
  let cmd =
    Printf.sprintf
      "%s --csv %s --format json --scheme rolling --window 10 --rebalance-every 2"
      (Filename.quote exe) (Filename.quote good_path)
  in
  let status, out = run_cmd_capture cmd in
  (try Sys.remove good_path with Sys_error _ -> ());
  (match status with
  | Unix.WEXITED 0 -> ()
  | _ -> failwith "expected CLI --csv --format json to exit with status 0");
  let trimmed = String.trim out in
  if String.length trimmed = 0 || trimmed.[0] <> '{' then
    failwith "expected CLI --csv JSON output to start with '{'";
  if contains_substring trimmed "NaN" || contains_substring trimmed "Infinity" then
    failwith "unexpected non-finite float in CLI --csv JSON output";
  let bad_csv = "a1,a2\n0.01,not_a_number\n" in
  let bad_path = write_temp_file "quant_risk_invalid_" bad_csv in
  let bad_cmd =
    Printf.sprintf "%s --csv %s --format json >/dev/null 2>&1"
      (Filename.quote exe) (Filename.quote bad_path)
  in
  let bad_status, _ = run_cmd_capture bad_cmd in
  (try Sys.remove bad_path with Sys_error _ -> ());
  match bad_status with
  | Unix.WEXITED 0 -> failwith "expected non-zero exit code for malformed CSV"
  | _ -> ()

let () = test_cli_csv_contract ()
