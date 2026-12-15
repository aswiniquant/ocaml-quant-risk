(** Zero-look-ahead walk-forward backtesting with drift, rebalance cadence, turnover, costs, and baselines. *)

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

val default_backtest_config : backtest_config

val run_erc_backtest :
  scheme:rebalance_scheme ->
  confidence:float ->
  cov_method:Covariance.cov_method ->
  erc_config:Allocation.erc_config ->
  returns_by_asset:float array array ->
  (backtest_summary, Types.error) result

val run_erc_backtest_with_config :
  scheme:rebalance_scheme ->
  confidence:float ->
  cov_method:Covariance.cov_method ->
  erc_config:Allocation.erc_config ->
  budgets:float array option ->
  backtest_config:backtest_config ->
  returns_by_asset:float array array ->
  (backtest_summary, Types.error) result
