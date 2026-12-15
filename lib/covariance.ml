open Types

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

let validate_matrix mat =
  let rows = Array.length mat in
  if rows = 0 then Error (Dimension_mismatch "matrix must have at least one row")
  else
    match check_finite_matrix "matrix" mat with
    | Error e -> Error e
    | Ok () ->
        let cols = Array.length mat.(0) in
        if cols = 0 then Error (Dimension_mismatch "matrix must have at least one column")
        else
          let rec check_rows r =
            if r >= rows then Ok (rows, cols)
            else if Array.length mat.(r) <> cols then
              Error
                (Dimension_mismatch
                   (Printf.sprintf "row %d has length %d, expected %d" r
                      (Array.length mat.(r)) cols))
            else check_rows (r + 1)
          in
          check_rows 1

let validate_panel returns_by_asset =
  let n_assets = Array.length returns_by_asset in
  if n_assets = 0 then
    Error (Insufficient_history "returns_by_asset must have at least one asset")
  else
    match check_finite_matrix "returns_by_asset" returns_by_asset with
    | Error e -> Error e
    | Ok () ->
        let n_obs = Array.length returns_by_asset.(0) in
        let rec check_rows i =
          if i >= n_assets then Ok (n_assets, n_obs)
          else if Array.length returns_by_asset.(i) <> n_obs then
            Error
              (Dimension_mismatch
                 (Printf.sprintf "asset %d has %d observations, expected %d" i
                    (Array.length returns_by_asset.(i)) n_obs))
          else check_rows (i + 1)
        in
        check_rows 1

let sample_cov_slice ~ddof ~start_idx ~end_idx returns_by_asset =
  let n_assets = Array.length returns_by_asset in
  let len = end_idx - start_idx in
  let denom = float_of_int (len - ddof) in
  if len <= ddof || denom <= 0.0 then
    Error
      (Insufficient_history
         (Printf.sprintf "need more observations (%d) than ddof (%d)" len ddof))
  else
    let means = Array.make n_assets 0.0 in
    for i = 0 to n_assets - 1 do
      let sum = ref 0.0 in
      for t = start_idx to end_idx - 1 do
        sum := !sum +. returns_by_asset.(i).(t)
      done;
      means.(i) <- !sum /. float_of_int len
    done;
    let cov = Array.make_matrix n_assets n_assets 0.0 in
    for i = 0 to n_assets - 1 do
      for j = i to n_assets - 1 do
        let acc = ref 0.0 in
        for t = start_idx to end_idx - 1 do
          let di = returns_by_asset.(i).(t) -. means.(i) in
          let dj = returns_by_asset.(j).(t) -. means.(j) in
          acc := !acc +. (di *. dj)
        done;
        let c = !acc /. denom in
        cov.(i).(j) <- c;
        cov.(j).(i) <- c
      done
    done;
    Ok cov

let sample_cov ~ddof ~returns_by_asset =
  if ddof < 0 then Error (Invalid_argument "ddof must be non-negative")
  else
    match validate_panel returns_by_asset with
    | Error e -> Error e
    | Ok (_, n_obs) -> sample_cov_slice ~ddof ~start_idx:0 ~end_idx:n_obs returns_by_asset

let spectral_diagnostics ?(tol = Linalg_guard.eps_psd_floor) cov =
  match validate_matrix cov with
  | Error e -> Error e
  | Ok (rows, cols) ->
      if rows <> cols then
        Error
          (Dimension_mismatch
             (Printf.sprintf "covariance matrix must be square, got %d x %d" rows cols))
      else if not (is_finite tol) || tol < 0.0 then
        Error (Invalid_argument "tolerance must be finite and non-negative")
      else
        let n = rows in
        let sym_err = Linalg_guard.sym_max_diff cov in
        let min_diag = ref infinity in
        let max_diag = ref neg_infinity in
        for i = 0 to n - 1 do
          let d = cov.(i).(i) in
          if d < !min_diag then min_diag := d;
          if d > !max_diag then max_diag := d
        done;
        let min_ev = Linalg_guard.min_eig_symmetric cov in
        let is_psd = sym_err <= max Linalg_guard.eps_sym tol && min_ev >= -.tol in
        Ok
          {
            min_eigenvalue = min_ev;
            max_diagonal = !max_diag;
            min_diagonal = !min_diag;
            symmetry_error = sym_err;
            is_psd;
          }

let is_symmetric_psd ?(tol = Linalg_guard.eps_psd_floor) cov =
  match spectral_diagnostics ~tol cov with
  | Error e -> Error e
  | Ok diag -> Ok diag.is_psd

let project_psd ?(floor = Linalg_guard.eps_psd_floor) cov =
  match validate_matrix cov with
  | Error e -> Error e
  | Ok (rows, cols) ->
      if rows <> cols then
        Error
          (Dimension_mismatch
             (Printf.sprintf "covariance matrix must be square, got %d x %d" rows cols))
      else if not (is_finite floor) || floor < 0.0 then
        Error (Invalid_argument "floor must be finite and non-negative")
      else Ok (Linalg_guard.spectral_floor_psd ~floor cov)

let ewma_cov ~lambda ~init_window ~ddof returns_by_asset =
  if not (is_finite lambda) || lambda <= 0.0 || lambda >= 1.0 then
    Error (Invalid_argument "EWMA lambda must be finite and strictly in (0.0, 1.0)")
  else if ddof < 0 then Error (Invalid_argument "ddof must be non-negative")
  else
    match validate_panel returns_by_asset with
    | Error e -> Error e
    | Ok (n_assets, n_obs) ->
        if init_window <= ddof || init_window > n_obs then
          Error
            (Insufficient_history
               (Printf.sprintf
                  "EWMA init_window (%d) must satisfy ddof (%d) < init_window <= n_obs (%d)"
                  init_window ddof n_obs))
        else (
          match sample_cov_slice ~ddof ~start_idx:0 ~end_idx:init_window returns_by_asset with
          | Error e -> Error e
          | Ok sigma ->
              let curr = Array.map Array.copy sigma in
              let one_minus_l = 1.0 -. lambda in
              for t = init_window to n_obs - 1 do
                for i = 0 to n_assets - 1 do
                  for j = i to n_assets - 1 do
                    let outer_ij = returns_by_asset.(i).(t) *. returns_by_asset.(j).(t) in
                    let v = (lambda *. curr.(i).(j)) +. (one_minus_l *. outer_ij) in
                    curr.(i).(j) <- v;
                    curr.(j).(i) <- v
                  done
                done
              done;
              Ok curr)

let ledoit_wolf_cov ~ddof returns_by_asset =
  if ddof < 0 then Error (Invalid_argument "ddof must be non-negative")
  else
    match validate_panel returns_by_asset with
    | Error e -> Error e
    | Ok (n_assets, n_obs) ->
        if n_obs < 2 then
          Error
            (Insufficient_history
               (Printf.sprintf "Ledoit-Wolf requires at least 2 observations, got %d" n_obs))
        else (
          match sample_cov_slice ~ddof:0 ~start_idx:0 ~end_idx:n_obs returns_by_asset with
          | Error e -> Error e
          | Ok s0 ->
              let n = float_of_int n_assets in
              let t_f = float_of_int n_obs in
              let mu =
                let tr = ref 0.0 in
                for i = 0 to n_assets - 1 do
                  tr := !tr +. s0.(i).(i)
                done;
                !tr /. n
              in
              (* Prior target F = mu * I *)
              let means = Array.make n_assets 0.0 in
              for i = 0 to n_assets - 1 do
                let acc = ref 0.0 in
                for t = 0 to n_obs - 1 do
                  acc := !acc +. returns_by_asset.(i).(t)
                done;
                means.(i) <- !acc /. t_f
              done;
              (* Estimate asymptotic variance of sample covariance entries (Ledoit-Wolf 2004) *)
              let pi_mat = Array.make_matrix n_assets n_assets 0.0 in
              for t = 0 to n_obs - 1 do
                for i = 0 to n_assets - 1 do
                  let xi = returns_by_asset.(i).(t) -. means.(i) in
                  for j = i to n_assets - 1 do
                    let xj = returns_by_asset.(j).(t) -. means.(j) in
                    let xij = xi *. xj in
                    let diff_sq = (xij -. s0.(i).(j)) ** 2.0 in
                    pi_mat.(i).(j) <- pi_mat.(i).(j) +. diff_sq;
                    if i <> j then pi_mat.(j).(i) <- pi_mat.(i).(j)
                  done
                done
              done;
              let pi_hat = ref 0.0 in
              let gamma_hat = ref 0.0 in
              for i = 0 to n_assets - 1 do
                for j = 0 to n_assets - 1 do
                  pi_hat := !pi_hat +. (pi_mat.(i).(j) /. t_f);
                  let target_ij = if i = j then mu else 0.0 in
                  gamma_hat := !gamma_hat +. ((s0.(i).(j) -. target_ij) ** 2.0)
                done
              done;
              let delta =
                if not (is_finite !gamma_hat) || !gamma_hat <= 1e-24 then 1.0
                else
                  let raw = max 0.0 (min 1.0 ((!pi_hat /. t_f) /. !gamma_hat)) in
                  if is_finite raw then raw else 1.0
              in
              let out = Array.make_matrix n_assets n_assets 0.0 in
              for i = 0 to n_assets - 1 do
                for j = i to n_assets - 1 do
                  let target_ij = if i = j then mu else 0.0 in
                  let v = (delta *. target_ij) +. ((1.0 -. delta) *. s0.(i).(j)) in
                  out.(i).(j) <- v;
                  out.(j).(i) <- v
                done
              done;
              Ok out)

let estimate ~method_ ~returns_by_asset =
  match method_ with
  | Sample { ddof } -> sample_cov ~ddof ~returns_by_asset
  | Ewma { lambda; init_window; ddof } ->
      ewma_cov ~lambda ~init_window ~ddof returns_by_asset
  | Diagonal_shrinkage { shrinkage; ddof } ->
      if not (is_finite shrinkage) || shrinkage < 0.0 || shrinkage > 1.0 then
        Error (Invalid_argument "shrinkage must be finite and in [0.0, 1.0]")
      else (
        match sample_cov ~ddof ~returns_by_asset with
        | Error e -> Error e
        | Ok s ->
            let n = Array.length s in
            let avg_var =
              let acc = ref 0.0 in
              for i = 0 to n - 1 do
                acc := !acc +. s.(i).(i)
              done;
              !acc /. float_of_int n
            in
            let shrunk = Array.make_matrix n n 0.0 in
            for i = 0 to n - 1 do
              for j = 0 to n - 1 do
                let target = if i = j then avg_var else 0.0 in
                shrunk.(i).(j) <-
                  ((1.0 -. shrinkage) *. s.(i).(j)) +. (shrinkage *. target)
              done
            done;
            Ok shrunk)
  | Ledoit_wolf { ddof } -> ledoit_wolf_cov ~ddof returns_by_asset

let portfolio_variance ~weights ~cov =
  match check_finite_array "weights" weights with
  | Error e -> Error e
  | Ok () -> (
      match validate_matrix cov with
      | Error e -> Error e
      | Ok (rows, cols) ->
          if rows <> cols then
            Error
              (Dimension_mismatch
                 (Printf.sprintf "covariance matrix must be square, got %d x %d" rows cols))
          else if Array.length weights <> rows then
            Error
              (Dimension_mismatch
                 (Printf.sprintf "weights length %d does not match covariance size %d"
                    (Array.length weights) rows))
          else
            let sigma_w = Linalg_guard.mat_vec cov weights in
            let var = Linalg_guard.dot weights sigma_w in
            if not (is_finite var) then
              Error (Non_finite_input "computed portfolio variance is non-finite")
            else if var < -.1e-12 then
              Error
                (Not_positive_semidefinite
                   (Printf.sprintf "negative portfolio variance %g encountered" var))
            else Ok (if var < 0.0 then 0.0 else var))

let portfolio_volatility ~weights ~cov =
  match portfolio_variance ~weights ~cov with
  | Error e -> Error e
  | Ok var -> Ok (sqrt var)
