(** Historical, parametric (Gaussian), and Cornish-Fisher tail risk metrics plus coverage tests. *)

type var_estimator =
  | Historical
  | Parametric_gaussian
  | Cornish_fisher

type risk_summary = {
  confidence : float;
  sample_count : int;
  mean_return : float;
  mean_loss : float;
  var_loss : float;
  cvar_loss : float;
}

type coverage_test = {
  breach_count : int;
  total_obs : int;
  expected_rate : float;
  observed_rate : float;
  kupiec_lr_pof : float;
  christoffersen_lr_ind : float;
  christoffersen_lr_cc : float;
}

val portfolio_returns :
  weights:float array -> returns_by_asset:float array array -> (float array, Types.error) result

val losses_of_returns : float array -> (float array, Types.error) result
val sorted_losses_of_returns : float array -> (float array, Types.error) result

(** Historical upper-tail VaR on loss scale ([L_t = -r_t]). *)
val historical_var_loss :
  confidence:float -> returns:float array -> (float, Types.error) result

(** Historical tail conditional expected loss on loss scale. *)
val historical_cvar_loss :
  confidence:float -> returns:float array -> (float, Types.error) result

val var_loss_with_estimator :
  estimator:var_estimator ->
  confidence:float ->
  returns:float array ->
  (float, Types.error) result

val cvar_loss_with_estimator :
  estimator:var_estimator ->
  confidence:float ->
  returns:float array ->
  (float, Types.error) result

val summarize_returns :
  confidence:float -> returns:float array -> (risk_summary, Types.error) result

(** Kupiec POF and Christoffersen conditional coverage statistics from boolean VaR breach indicators. *)
val coverage_diagnostics :
  confidence:float -> breaches:bool array -> (coverage_test, Types.error) result
