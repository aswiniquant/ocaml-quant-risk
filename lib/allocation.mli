(** Equal-Risk-Contribution and custom risk-budgeted allocation with marginal/total attribution. *)

type erc_config = {
  max_iter : int;
  tol : float;
}

type erc_result = {
  weights : float array;
  marginal_risk_contributions : float array;
  risk_contributions : float array;
  portfolio_vol : float;
  iterations : int;
  max_rc_diff : float;
}

val default_erc_config : erc_config

val normalize_weights : float array -> (float array, Types.error) result

(** Computes [(marginal_rc, total_rc, portfolio_vol)] where [total_rc.(i) = w.(i) * marginal_rc.(i)]. *)
val risk_attribution :
  weights:float array ->
  cov:float array array ->
  (float array * float array * float, Types.error) result

val risk_contributions :
  weights:float array -> cov:float array array -> (float array * float, Types.error) result

val solve_risk_budget :
  config:erc_config ->
  budgets:float array ->
  cov:float array array ->
  (erc_result, Types.error) result

val solve_equal_risk_contribution :
  config:erc_config -> cov:float array array -> (erc_result, Types.error) result
