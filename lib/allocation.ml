open Types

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

let default_erc_config = {
  max_iter = Linalg_guard.default_erc_max_iter;
  tol = Linalg_guard.default_erc_tol;
}

let normalize_weights weights = Result.map Simplex_weights.to_array (Simplex_weights.normalize weights)

let compute_rc_and_mrc ~weights ~cov =
  let n = Array.length weights in
  let sigma_w = Linalg_guard.mat_vec cov weights in
  let var = Linalg_guard.dot weights sigma_w in
  if not (is_finite var) || var <= 1e-24 then
    Error
      (Not_positive_semidefinite
         "portfolio variance must be positive to compute risk contributions")
  else
    let vol = sqrt var in
    let mrc = Array.init n (fun i -> sigma_w.(i) /. vol) in
    let rc = Array.init n (fun i -> weights.(i) *. mrc.(i)) in
    Ok (mrc, rc, vol)

let risk_attribution ~weights ~cov =
  match Simplex_weights.normalize weights with
  | Error e -> Error e
  | Ok w -> (
      match Covariance.validate_matrix cov with
      | Error e -> Error e
      | Ok (rows, cols) ->
          if rows <> cols then
            Error
              (Dimension_mismatch
                 (Printf.sprintf "covariance matrix must be square, got %d x %d" rows cols))
          else if Simplex_weights.length w <> rows then
            Error
              (Dimension_mismatch
                 (Printf.sprintf "weights length %d does not match covariance size %d"
                    (Simplex_weights.length w) rows))
          else (
            match Covariance.is_symmetric_psd cov with
            | Error e -> Error e
            | Ok false ->
                Error
                  (Not_positive_semidefinite
                     "covariance matrix must be symmetric positive semidefinite")
            | Ok true -> compute_rc_and_mrc ~weights:(Simplex_weights.to_array w) ~cov))

let risk_contributions ~weights ~cov =
  match risk_attribution ~weights ~cov with
  | Error e -> Error e
  | Ok (_, rc, vol) -> Ok (rc, vol)

let max_weighted_rc_deviation ~rc ~budgets =
  let n = Array.length rc in
  let total_rc = ref 0.0 in
  for i = 0 to n - 1 do
    total_rc := !total_rc +. rc.(i)
  done;
  let max_dev = ref 0.0 in
  for i = 0 to n - 1 do
    let target_i = !total_rc *. budgets.(i) in
    let dev = abs_float (rc.(i) -. target_i) in
    if is_finite dev && dev > !max_dev then max_dev := dev
  done;
  !max_dev

let solve_risk_budget ~config ~budgets ~cov =
  if config.max_iter <= 0 then
    Error (Invalid_argument "erc_config.max_iter must be positive")
  else if not (is_finite config.tol) || config.tol <= 0.0 then
    Error (Invalid_argument "erc_config.tol must be finite and positive")
  else (
    match Covariance.validate_matrix cov with
    | Error e -> Error e
    | Ok (rows, cols) ->
        if rows <> cols then
          Error
            (Dimension_mismatch
               (Printf.sprintf "covariance matrix must be square, got %d x %d" rows cols))
        else if Array.length budgets <> rows then
          Error
            (Dimension_mismatch
               (Printf.sprintf "budgets length %d does not match covariance size %d"
                  (Array.length budgets) rows))
        else (
          match Simplex_weights.of_array budgets with
          | Error e -> Error e
          | Ok b_norm ->
              let has_zero_budget =
                Array.exists (fun x -> x <= 1e-15) (Simplex_weights.to_array b_norm)
              in
              if has_zero_budget then
                Error
                  (Invalid_argument
                     "risk budgets must be strictly positive for interior risk-budget solve")
              else (
                match Covariance.is_symmetric_psd cov with
                | Error e -> Error e
                | Ok false ->
                    Error
                      (Not_positive_semidefinite
                         "covariance matrix must be symmetric positive semidefinite")
                | Ok true ->
                    let n = rows in
                    let w = Simplex_weights.to_array b_norm in
                    let rec iterate iter =
                      match compute_rc_and_mrc ~weights:w ~cov with
                      | Error e -> Error e
                      | Ok (mrc, rc, vol) ->
                          let dev = max_weighted_rc_deviation ~rc ~budgets:(Simplex_weights.to_array b_norm) in
                          if dev <= config.tol then
                            Ok
                              {
                                weights = Array.copy w;
                                marginal_risk_contributions = mrc;
                                risk_contributions = rc;
                                portfolio_vol = vol;
                                iterations = iter;
                                max_rc_diff = dev;
                              }
                          else if iter >= config.max_iter then
                            Error
                              (Convergence_failure
                                 (Printf.sprintf
                                    "risk-budget solver did not reach tol %g in %d iterations (max_dev=%g)"
                                    config.tol config.max_iter dev))
                          else
                            let total_rc = Array.fold_left ( +. ) 0.0 rc in
                            for i = 0 to n - 1 do
                              let target_rc_i = total_rc *. (Simplex_weights.to_array b_norm).(i) in
                              if mrc.(i) > 1e-18 && w.(i) > 0.0 then
                                let w_target = target_rc_i /. mrc.(i) in
                                w.(i) <- sqrt (w.(i) *. w_target)
                            done;
                            let sum_w = ref 0.0 in
                            for i = 0 to n - 1 do
                              if not (is_finite w.(i)) || w.(i) <= 1e-15 then
                                w.(i) <- 1e-12;
                              sum_w := !sum_w +. w.(i)
                            done;
                            for i = 0 to n - 1 do
                              w.(i) <- w.(i) /. !sum_w
                            done;
                            iterate (iter + 1)
                    in
                    iterate 0)))

let solve_equal_risk_contribution ~config ~cov =
  match Covariance.validate_matrix cov with
  | Error e -> Error e
  | Ok (rows, _) -> (
      match Simplex_weights.equal_weight rows with
      | Error e -> Error e
      | Ok budgets -> solve_risk_budget ~config ~budgets:(Simplex_weights.to_array budgets) ~cov)
