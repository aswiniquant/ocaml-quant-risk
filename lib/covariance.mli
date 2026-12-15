(** Sample, EWMA, diagonal-shrinkage, and Ledoit-Wolf covariance estimation with PSD checks. *)

type cov_method =
  | Sample of { ddof : int }
  | Ewma of { lambda : float; init_window : int; ddof : int }
  | Diagonal_shrinkage of { shrinkage : float; ddof : int }
  | Ledoit_wolf of { ddof : int }

type spectral_diagnostics = {
  min_eigenvalue : float;
  max_diagonal : float;
  min_diagonal : float;
  symmetry_error : float;
  is_psd : bool;
}

val validate_matrix : float array array -> (int * int, Types.error) result
val is_symmetric_psd : ?tol:float -> float array array -> (bool, Types.error) result
val spectral_diagnostics : ?tol:float -> float array array -> (spectral_diagnostics, Types.error) result
val project_psd : ?floor:float -> float array array -> (float array array, Types.error) result

val sample_cov :
  ddof:int -> returns_by_asset:float array array -> (float array array, Types.error) result

val estimate :
  method_:cov_method ->
  returns_by_asset:float array array ->
  (float array array, Types.error) result

val portfolio_variance :
  weights:float array -> cov:float array array -> (float, Types.error) result

val portfolio_volatility :
  weights:float array -> cov:float array array -> (float, Types.error) result
