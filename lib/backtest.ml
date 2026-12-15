open Types

type rebalance_scheme =
  | Rolling of { window : int }
  | Expanding of { min_history : int }

type backtest_config = {
  rebalance_every : int;
  cost_bps : float;
}

type step_record = {
  step_index : int;
  rebalanced : bool;
  turnover : float;
  transaction_cost : float;
  realized_return : float;
  net_realized_return : float;
  realized_loss : float;
  net_realized_loss : float;
  var_loss : float;
  cvar_loss : float;
  var_breach : bool;
}

type strategy_metrics = {
  name : string;
  steps : int;
  breach_count : int;
  breach_rate : float;
  mean_gross_return : float;
  mean_net_return : float;
  realized_vol : float;
  max_drawdown : float;
  avg_one_way_turnover : float;
  total_transaction_cost : float;
  cumulative_gross_return : float;
  cumulative_net_return : float;
  coverage : Risk_metrics.coverage_test;
}

type backtest_summary = {
  scheme : rebalance_scheme;
  confidence : float;
  steps : step_record array;
  breach_count : int;
  breach_rate : float;
  mean_realized_return : float;
  mean_realized_loss : float;
  cumulative_return : float;
  avg_one_way_turnover : float;
  total_transaction_cost : float;
  cumulative_net_return : float;
  equal_weight_metrics : strategy_metrics;
  inverse_vol_metrics : strategy_metrics;
  erc_metrics : strategy_metrics;
}

let default_backtest_config = {
  rebalance_every = 1;
  cost_bps = 0.0;
}

let slice_window returns_by_asset ~start_idx ~end_idx =
  let n_assets = Array.length returns_by_asset in
  let len = end_idx - start_idx in
  Array.init n_assets (fun i -> Array.sub returns_by_asset.(i) start_idx len)

let drift_weights ~prev_weights ~step_returns =
  let n = Array.length prev_weights in
  let drifted = Array.init n (fun i -> prev_weights.(i) *. (1.0 +. step_returns.(i))) in
  let s = Array.fold_left ( +. ) 0.0 drifted in
  if not (is_finite s) || s <= 1e-18 then Array.copy prev_weights
  else Array.map (fun x -> max 0.0 (x /. s)) drifted

(* One-way turnover TO_t = 0.5 * sum_i |w_post(i) - w_drift(i)|; two-way traded notional = 2 * TO_t *)
let one_way_turnover ~prev_weights ~next_weights =
  let n = Array.length prev_weights in
  let l1 = ref 0.0 in
  for i = 0 to n - 1 do
    l1 := !l1 +. abs_float (next_weights.(i) -. prev_weights.(i))
  done;
  0.5 *. !l1

let inverse_vol_weights ~cov =
  let n = Array.length cov in
  let raw =
    Array.init n (fun i ->
        let v = max 1e-16 cov.(i).(i) in
        1.0 /. sqrt v)
  in
  Simplex_weights.normalize raw

let compute_max_drawdown net_returns =
  let wealth = ref 1.0 in
  let peak = ref 1.0 in
  let max_dd = ref 0.0 in
  for k = 0 to Array.length net_returns - 1 do
    wealth := !wealth *. max 0.0 (1.0 +. net_returns.(k));
    if !wealth > !peak then peak := !wealth;
    if !peak > 0.0 then
      let dd = (!peak -. !wealth) /. !peak in
      if dd > !max_dd then max_dd := dd
  done;
  !max_dd

let compute_realized_vol gross_returns =
  let n = Array.length gross_returns in
  if n < 2 then 0.0
  else
    let mean =
      let s = ref 0.0 in
      for i = 0 to n - 1 do
        s := !s +. gross_returns.(i)
      done;
      !s /. float_of_int n
    in
    let ss = ref 0.0 in
    for i = 0 to n - 1 do
      let d = gross_returns.(i) -. mean in
      ss := !ss +. (d *. d)
    done;
    sqrt (!ss /. float_of_int (n - 1))

let run_strategy_path
    ~name
    ~scheme
    ~confidence
    ~cov_method
    ~backtest_config
    ~returns_by_asset
    ~weight_fn =
  let n_assets = Array.length returns_by_asset in
  let n_obs = Array.length returns_by_asset.(0) in
  let lookback_req =
    match scheme with
    | Rolling { window } -> window
    | Expanding { min_history } -> min_history
  in
  let cost_rate = backtest_config.cost_bps *. 1e-4 in
  let current_weights = ref None in
  let rec loop t rebalance_counter acc_rev =
    if t >= n_obs then Ok (List.rev acc_rev)
    else
      let start_idx, end_idx =
        match scheme with
        | Rolling { window } -> (t - window, t)
        | Expanding _ -> (0, t)
      in
      let hist = slice_window returns_by_asset ~start_idx ~end_idx in
      match Covariance.estimate ~method_:cov_method ~returns_by_asset:hist with
      | Error e -> Error e
      | Ok cov -> (
          let step_rets = Array.init n_assets (fun i -> returns_by_asset.(i).(t)) in
          let pre_trade =
            match !current_weights with
            | None -> Array.make n_assets (1.0 /. float_of_int n_assets)
            | Some w_prev -> drift_weights ~prev_weights:w_prev ~step_returns:step_rets
          in
          let should_rebalance =
            match !current_weights with
            | None -> true
            | Some _ -> rebalance_counter mod backtest_config.rebalance_every = 0
          in
          let post_trade_res =
            if should_rebalance then weight_fn ~cov
            else Ok pre_trade
          in
          match post_trade_res with
          | Error e -> Error e
          | Ok post_trade -> (
              current_weights := Some post_trade;
              match
                Risk_metrics.portfolio_returns ~weights:post_trade ~returns_by_asset:hist
              with
              | Error e -> Error e
              | Ok hist_port_rets -> (
                  match
                    Risk_metrics.summarize_returns ~confidence ~returns:hist_port_rets
                  with
                  | Error e -> Error e
                  | Ok summary ->
                      let to_one_way =
                        if should_rebalance then
                          one_way_turnover ~prev_weights:pre_trade ~next_weights:post_trade
                        else 0.0
                      in
                      let two_way_notional = 2.0 *. to_one_way in
                      let tx_cost = cost_rate *. two_way_notional in
                      let gross_ret =
                        let acc = ref 0.0 in
                        for i = 0 to n_assets - 1 do
                          acc := !acc +. (post_trade.(i) *. step_rets.(i))
                        done;
                        !acc
                      in
                      let net_ret = gross_ret -. tx_cost in
                      let gross_loss = loss_of_return gross_ret in
                      let net_loss = loss_of_return net_ret in
                      let var_breach = gross_loss > summary.var_loss in
                      let rec_step =
                        {
                          step_index = t;
                          rebalanced = should_rebalance;
                          turnover = to_one_way;
                          transaction_cost = tx_cost;
                          realized_return = gross_ret;
                          net_realized_return = net_ret;
                          realized_loss = gross_loss;
                          net_realized_loss = net_loss;
                          var_loss = summary.var_loss;
                          cvar_loss = summary.cvar_loss;
                          var_breach;
                        }
                      in
                      loop (t + 1) (rebalance_counter + 1) (rec_step :: acc_rev))))
  in
  match loop lookback_req 0 [] with
  | Error e -> Error e
  | Ok steps_list -> (
      let steps = Array.of_list steps_list in
      let n_steps = Array.length steps in
      let breach_count = ref 0 in
      let sum_gross = ref 0.0 in
      let sum_net = ref 0.0 in
      let sum_to = ref 0.0 in
      let sum_cost = ref 0.0 in
      let cum_gross_f = ref 1.0 in
      let cum_net_f = ref 1.0 in
      let gross_arr = Array.make n_steps 0.0 in
      let net_arr = Array.make n_steps 0.0 in
      let breaches = Array.make n_steps false in
      for k = 0 to n_steps - 1 do
        let st = steps.(k) in
        if st.var_breach then incr breach_count;
        breaches.(k) <- st.var_breach;
        sum_gross := !sum_gross +. st.realized_return;
        sum_net := !sum_net +. st.net_realized_return;
        sum_to := !sum_to +. st.turnover;
        sum_cost := !sum_cost +. st.transaction_cost;
        cum_gross_f := !cum_gross_f *. (1.0 +. st.realized_return);
        cum_net_f := !cum_net_f *. (1.0 +. st.net_realized_return);
        gross_arr.(k) <- st.realized_return;
        net_arr.(k) <- st.net_realized_return
      done;
      match Risk_metrics.coverage_diagnostics ~confidence ~breaches with
      | Error e -> Error e
      | Ok cov_diag ->
          let nf = float_of_int n_steps in
          let metrics =
            {
              name;
              steps = n_steps;
              breach_count = !breach_count;
              breach_rate = float_of_int !breach_count /. nf;
              mean_gross_return = !sum_gross /. nf;
              mean_net_return = !sum_net /. nf;
              realized_vol = compute_realized_vol gross_arr;
              max_drawdown = compute_max_drawdown net_arr;
              avg_one_way_turnover = !sum_to /. nf;
              total_transaction_cost = !sum_cost;
              cumulative_gross_return = !cum_gross_f -. 1.0;
              cumulative_net_return = !cum_net_f -. 1.0;
              coverage = cov_diag;
            }
          in
          Ok (steps, metrics))

let run_erc_backtest_with_config
    ~scheme
    ~confidence
    ~cov_method
    ~erc_config
    ~budgets
    ~backtest_config
    ~returns_by_asset =
  match Confidence.make confidence with
  | Error e -> Error e
  | Ok _ ->
      if backtest_config.rebalance_every <= 0 then
        Error (Invalid_argument "rebalance_every must be positive")
      else if not (is_finite backtest_config.cost_bps) || backtest_config.cost_bps < 0.0
      then Error (Invalid_argument "cost_bps must be finite and non-negative")
      else (
        match
          Risk_metrics.portfolio_returns
            ~weights:
              (Array.make
                 (Array.length returns_by_asset)
                 (1.0 /. float_of_int (max 1 (Array.length returns_by_asset))))
            ~returns_by_asset
        with
        | Error e -> Error e
        | Ok _ ->
            let n_assets = Array.length returns_by_asset in
            let n_obs = Array.length returns_by_asset.(0) in
            let lookback_req =
              match scheme with
              | Rolling { window } -> window
              | Expanding { min_history } -> min_history
            in
            let min_req =
              match cov_method with
              | Covariance.Sample { ddof }
              | Covariance.Diagonal_shrinkage { ddof; _ }
              | Covariance.Ledoit_wolf { ddof } ->
                  max 2 (ddof + 1)
              | Covariance.Ewma { init_window; ddof; _ } ->
                  max (max 2 (ddof + 1)) init_window
            in
            if lookback_req < min_req then
              Error
                (Invalid_argument
                   (Printf.sprintf
                      "lookback %d must be at least %d for chosen covariance method"
                      lookback_req min_req))
            else if n_obs <= lookback_req then
              Error
                (Insufficient_history
                   (Printf.sprintf
                      "need at least %d observations for out-of-sample evaluation with lookback %d, got %d"
                      (lookback_req + 1) lookback_req n_obs))
            else
              let budgets_ok =
                match budgets with
                | Some b when Array.length b <> n_assets ->
                    Error
                      (Dimension_mismatch
                         (Printf.sprintf "budgets length %d does not match asset count %d"
                            (Array.length b) n_assets))
                | Some b -> (
                    match Simplex_weights.of_array b with
                    | Error e -> Error e
                    | Ok _ -> Ok ())
                | None -> Ok ()
              in
              match budgets_ok with
              | Error e -> Error e
              | Ok () ->
            let target_budgets_res =
              match budgets with
              | Some b -> Simplex_weights.of_array b
              | None -> Simplex_weights.equal_weight n_assets
            in
            match target_budgets_res with
            | Error e -> Error e
            | Ok target_budgets ->
                let erc_fn ~cov =
                  match
                    Allocation.solve_risk_budget ~config:erc_config
                      ~budgets:(Simplex_weights.to_array target_budgets) ~cov
                  with
                  | Error e -> Error e
                  | Ok r -> Ok r.weights
                in
                let ew_fn ~cov = Result.map Simplex_weights.to_array (Simplex_weights.equal_weight n_assets) in
                let iv_fn ~cov = Result.map Simplex_weights.to_array (inverse_vol_weights ~cov) in
                (match
                   run_strategy_path ~name:"erc" ~scheme ~confidence ~cov_method
                     ~backtest_config ~returns_by_asset ~weight_fn:erc_fn
                 with
                 | Error e -> Error e
                 | Ok (erc_steps, erc_m) -> (
                     match
                       run_strategy_path ~name:"equal_weight" ~scheme ~confidence
                         ~cov_method ~backtest_config ~returns_by_asset ~weight_fn:ew_fn
                     with
                     | Error e -> Error e
                     | Ok (_, ew_m) -> (
                         match
                           run_strategy_path ~name:"inverse_vol" ~scheme ~confidence
                             ~cov_method ~backtest_config ~returns_by_asset
                             ~weight_fn:iv_fn
                         with
                         | Error e -> Error e
                         | Ok (_, iv_m) ->
                             Ok
                               {
                                 scheme;
                                 confidence;
                                 steps = erc_steps;
                                 breach_count = erc_m.breach_count;
                                 breach_rate = erc_m.breach_rate;
                                 mean_realized_return = erc_m.mean_gross_return;
                                 mean_realized_loss = loss_of_return erc_m.mean_gross_return;
                                 cumulative_return = erc_m.cumulative_gross_return;
                                 avg_one_way_turnover = erc_m.avg_one_way_turnover;
                                 total_transaction_cost = erc_m.total_transaction_cost;
                                 cumulative_net_return = erc_m.cumulative_net_return;
                                 equal_weight_metrics = ew_m;
                                 inverse_vol_metrics = iv_m;
                                 erc_metrics = erc_m;
                               }))))

let run_erc_backtest
    ~scheme
    ~confidence
    ~cov_method
    ~erc_config
    ~returns_by_asset =
  run_erc_backtest_with_config ~scheme ~confidence ~cov_method ~erc_config
    ~budgets:None ~backtest_config:default_backtest_config ~returns_by_asset
