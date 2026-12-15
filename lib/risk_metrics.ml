open Types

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

let validate_asset_returns returns_by_asset =
  let n_assets = Array.length returns_by_asset in
  if n_assets = 0 then
    Error (Insufficient_history "returns_by_asset must have at least one asset")
  else
    match check_finite_matrix "returns_by_asset" returns_by_asset with
    | Error e -> Error e
    | Ok () ->
        let n_obs = Array.length returns_by_asset.(0) in
        if n_obs = 0 then
          Error (Insufficient_history "returns_by_asset must have at least one observation")
        else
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

let portfolio_returns ~weights ~returns_by_asset =
  match check_finite_array "weights" weights with
  | Error e -> Error e
  | Ok () -> (
      match validate_asset_returns returns_by_asset with
      | Error e -> Error e
      | Ok (n_assets, n_obs) ->
          if Array.length weights <> n_assets then
            Error
              (Dimension_mismatch
                 (Printf.sprintf "weights length %d does not match asset count %d"
                    (Array.length weights) n_assets))
          else
            let out = Array.make n_obs 0.0 in
            for t = 0 to n_obs - 1 do
              let acc = ref 0.0 in
              for i = 0 to n_assets - 1 do
                acc := !acc +. (weights.(i) *. returns_by_asset.(i).(t))
              done;
              out.(t) <- !acc
            done;
            Ok out)

let losses_of_returns returns =
  match check_finite_array "returns" returns with
  | Error e -> Error e
  | Ok () ->
      if Array.length returns = 0 then
        Error (Insufficient_history "returns array must be non-empty")
      else Ok (Array.map loss_of_return returns)

let sorted_losses_of_returns returns =
  match losses_of_returns returns with
  | Error e -> Error e
  | Ok losses ->
      let sorted = Array.copy losses in
      Array.sort Float.compare sorted;
      Ok sorted

let tail_count_of ~confidence n =
  let tail_prob = Confidence.tail_probability confidence in
  let raw = int_of_float (ceil (tail_prob *. float_of_int n)) in
  if raw < 1 then 1 else if raw > n then n else raw

let var_from_sorted ~confidence sorted =
  let n = Array.length sorted in
  let k = tail_count_of ~confidence n in
  let idx = max 0 (min (n - 1) (n - k)) in
  sorted.(idx)

let cvar_from_sorted ~confidence sorted =
  let n = Array.length sorted in
  let k = tail_count_of ~confidence n in
  let start_idx = max 0 (n - k) in
  let sum_tail = ref 0.0 in
  for i = start_idx to n - 1 do
    sum_tail := !sum_tail +. sorted.(i)
  done;
  !sum_tail /. float_of_int (n - start_idx)

(* Beasley-Springer-Moro / rational approximation to inverse standard normal CDF *)
let normal_quantile p =
  let a =
    [|
      -3.969683028665376e+01;
      2.209460984245205e+02;
      -2.759285104469687e+02;
      1.383577518672690e+02;
      -3.066479806614716e+01;
      2.506628277459239e+00;
    |]
  in
  let b =
    [|
      -5.447609879822406e+01;
      1.615858368580409e+02;
      -1.556989798598866e+02;
      6.680131188771972e+01;
      -1.328068155288572e+01;
    |]
  in
  let c =
    [|
      -7.784894002430293e-03;
      -3.223964580411365e-01;
      -2.400758277161838e+00;
      -2.549732539343734e+00;
      4.374664141464968e+00;
      2.938163982698783e+00;
    |]
  in
  let d =
    [|
      7.784695709041462e-03;
      3.224671290700398e-01;
      2.445134137142996e+00;
      3.754408661907416e+00;
    |]
  in
  let plow = 0.02425 in
  let phigh = 1.0 -. plow in
  if p < plow then
    let q = sqrt (-2.0 *. log p) in
    ((((((c.(0) *. q) +. c.(1)) *. q +. c.(2)) *. q +. c.(3)) *. q +. c.(4)) *. q +. c.(5))
    /. (((((d.(0) *. q) +. d.(1)) *. q +. d.(2)) *. q +. d.(3)) *. q +. 1.0)
  else if p > phigh then
    let q = sqrt (-2.0 *. log (1.0 -. p)) in
    -.((((((c.(0) *. q) +. c.(1)) *. q +. c.(2)) *. q +. c.(3)) *. q +. c.(4)) *. q +. c.(5))
       /. (((((d.(0) *. q) +. d.(1)) *. q +. d.(2)) *. q +. d.(3)) *. q +. 1.0)
  else
    let q = p -. 0.5 in
    let r = q *. q in
    ((((((a.(0) *. r) +. a.(1)) *. r +. a.(2)) *. r +. a.(3)) *. r +. a.(4)) *. r +. a.(5))
    *. q
    /. ((((((b.(0) *. r) +. b.(1)) *. r +. b.(2)) *. r +. b.(3)) *. r +. b.(4)) *. r +. 1.0)

let normal_pdf z =
  let inv_sqrt_2pi = 0.39894228040143267794 in
  inv_sqrt_2pi *. exp (-0.5 *. z *. z)

let sample_loss_moments losses =
  let n = Array.length losses in
  if n < 2 then Error (Insufficient_history "need at least 2 observations for sample moments")
  else
    let nf = float_of_int n in
    let mean =
      let s = ref 0.0 in
      for i = 0 to n - 1 do
        s := !s +. losses.(i)
      done;
      !s /. nf
    in
    let m2 = ref 0.0 in
    let m3 = ref 0.0 in
    let m4 = ref 0.0 in
    for i = 0 to n - 1 do
      let d = losses.(i) -. mean in
      let d2 = d *. d in
      m2 := !m2 +. d2;
      m3 := !m3 +. (d2 *. d);
      m4 := !m4 +. (d2 *. d2)
    done;
    let var = !m2 /. float_of_int (n - 1) in
    let std = sqrt (max 0.0 var) in
    if not (is_finite std) || std <= 0.0 then
      Ok (mean, 0.0, 0.0, 0.0)
    else
      let skew = (!m3 /. nf) /. (std ** 3.0) in
      let kurt_excess = ((!m4 /. nf) /. (std ** 4.0)) -. 3.0 in
      Ok (mean, std, skew, kurt_excess)

let cornish_fisher_z ~alpha ~skew ~kurt_excess =
  let z = normal_quantile alpha in
  let z2 = z *. z in
  let z3 = z2 *. z in
  let z_cf =
    z
    +. ((1.0 /. 6.0) *. (z2 -. 1.0) *. skew)
    +. ((1.0 /. 24.0) *. (z3 -. (3.0 *. z)) *. kurt_excess)
    -. ((1.0 /. 36.0) *. ((2.0 *. z3) -. (5.0 *. z)) *. skew *. skew)
  in
  (* Guard against non-monotonic expansion in extreme skew/kurtosis regimes *)
  let z_lo = normal_quantile (max 0.5001 (alpha -. 0.02)) in
  let z_hi = normal_quantile (min 0.9999 (alpha +. 0.02)) in
  if not (is_finite z_cf) then
    Error (Non_finite_input "Cornish-Fisher quantile is non-finite")
  else if z_cf < z_lo -. 1.0 || z_cf > z_hi +. 2.0 then
    Error
      (Invalid_argument
         "Cornish-Fisher expansion non-monotonic or extreme for sample moments")
  else Ok z_cf

let var_loss_with_estimator ~estimator ~confidence ~returns =
  match Confidence.make confidence with
  | Error e -> Error e
  | Ok c -> (
      match losses_of_returns returns with
      | Error e -> Error e
      | Ok losses -> (
          match estimator with
          | Historical ->
              let sorted = Array.copy losses in
              Array.sort Float.compare sorted;
              Ok (var_from_sorted ~confidence:c sorted)
          | Parametric_gaussian -> (
              match sample_loss_moments losses with
              | Error e -> Error e
              | Ok (mean, std, _, _) ->
                  Ok (mean +. (std *. normal_quantile (Confidence.value c))))
          | Cornish_fisher -> (
              match sample_loss_moments losses with
              | Error e -> Error e
              | Ok (mean, std, skew, kurt_excess) -> (
                  match
                    cornish_fisher_z ~alpha:(Confidence.value c) ~skew ~kurt_excess
                  with
                  | Error e -> Error e
                  | Ok z_cf -> Ok (mean +. (std *. z_cf))))))

let cvar_loss_with_estimator ~estimator ~confidence ~returns =
  match Confidence.make confidence with
  | Error e -> Error e
  | Ok c -> (
      match losses_of_returns returns with
      | Error e -> Error e
      | Ok losses -> (
          match estimator with
          | Historical ->
              let sorted = Array.copy losses in
              Array.sort Float.compare sorted;
              Ok (cvar_from_sorted ~confidence:c sorted)
          | Parametric_gaussian -> (
              match sample_loss_moments losses with
              | Error e -> Error e
              | Ok (mean, std, _, _) ->
                  let z = normal_quantile (Confidence.value c) in
                  let tail_p = max 1e-12 (Confidence.tail_probability c) in
                  Ok (mean +. (std *. (normal_pdf z /. tail_p))))
          | Cornish_fisher -> (
              match sample_loss_moments losses with
              | Error e -> Error e
              | Ok (mean, std, skew, kurt_excess) -> (
                  match
                    cornish_fisher_z ~alpha:(Confidence.value c) ~skew ~kurt_excess
                  with
                  | Error e -> Error e
                  | Ok z_cf ->
                      let tail_p = max 1e-12 (Confidence.tail_probability c) in
                      let base_cvar = mean +. (std *. (normal_pdf z_cf /. tail_p)) in
                      let hist_var =
                        let sorted = Array.copy losses in
                        Array.sort Float.compare sorted;
                        var_from_sorted ~confidence:c sorted
                      in
                      Ok (max base_cvar hist_var)))))

let historical_var_loss ~confidence ~returns =
  var_loss_with_estimator ~estimator:Historical ~confidence ~returns

let historical_cvar_loss ~confidence ~returns =
  cvar_loss_with_estimator ~estimator:Historical ~confidence ~returns

let summarize_returns ~confidence ~returns =
  match Confidence.make confidence with
  | Error e -> Error e
  | Ok c -> (
      match sorted_losses_of_returns returns with
      | Error e -> Error e
      | Ok sorted ->
          let n = Array.length returns in
          let sum_ret = ref 0.0 in
          for i = 0 to n - 1 do
            sum_ret := !sum_ret +. returns.(i)
          done;
          let mean_return = !sum_ret /. float_of_int n in
          let mean_loss = loss_of_return mean_return in
          let var_loss = var_from_sorted ~confidence:c sorted in
          let cvar_loss = cvar_from_sorted ~confidence:c sorted in
          Ok
            {
              confidence;
              sample_count = n;
              mean_return;
              mean_loss;
              var_loss;
              cvar_loss;
            })

let safe_log x = if x <= 1e-15 then log 1e-15 else log x

let coverage_diagnostics ~confidence ~breaches =
  match Confidence.make confidence with
  | Error e -> Error e
  | Ok c ->
      let n = Array.length breaches in
      if n = 0 then
        Error (Insufficient_history "breaches array must be non-empty")
      else
        let p0 = max 1e-12 (min (1.0 -. 1e-12) (Confidence.tail_probability c)) in
        let x1 = ref 0 in
        for i = 0 to n - 1 do
          if breaches.(i) then incr x1
        done;
        let x0 = n - !x1 in
        let nf = float_of_int n in
        let p_hat = float_of_int !x1 /. nf in
        (* Kupiec LR_pof = -2 * [ ln((1-p0)^(n-x1) * p0^x1) - ln((1-p_hat)^(n-x1) * p_hat^x1) ] *)
        let ll_null =
          (float_of_int x0 *. safe_log (1.0 -. p0))
          +. (float_of_int !x1 *. safe_log p0)
        in
        let ll_alt =
          if !x1 = 0 then float_of_int x0 *. safe_log 1.0
          else if !x1 = n then float_of_int !x1 *. safe_log 1.0
          else
            (float_of_int x0 *. safe_log (1.0 -. p_hat))
            +. (float_of_int !x1 *. safe_log p_hat)
        in
        let lr_pof = max 0.0 (-2.0 *. (ll_null -. ll_alt)) in

        (* Christoffersen independence test on consecutive breach transitions *)
        if n < 2 then
          Ok
            {
              breach_count = !x1;
              total_obs = n;
              expected_rate = p0;
              observed_rate = p_hat;
              kupiec_lr_pof = lr_pof;
              christoffersen_lr_ind = 0.0;
              christoffersen_lr_cc = lr_pof;
            }
        else
          let n00 = ref 0 in
          let n01 = ref 0 in
          let n10 = ref 0 in
          let n11 = ref 0 in
          for t = 1 to n - 1 do
            match (breaches.(t - 1), breaches.(t)) with
            | false, false -> incr n00
            | false, true -> incr n01
            | true, false -> incr n10
            | true, true -> incr n11
          done;
          let pi_01 =
            let denom = !n00 + !n01 in
            if denom = 0 then 0.0 else float_of_int !n01 /. float_of_int denom
          in
          let pi_11 =
            let denom = !n10 + !n11 in
            if denom = 0 then 0.0 else float_of_int !n11 /. float_of_int denom
          in
          let pi_all =
            let tot = !n01 + !n11 in
            let den = !n00 + !n01 + !n10 + !n11 in
            if den = 0 then 0.0 else float_of_int tot /. float_of_int den
          in
          let ll_ind_null =
            (float_of_int (!n00 + !n10) *. safe_log (1.0 -. pi_all))
            +. (float_of_int (!n01 + !n11) *. safe_log pi_all)
          in
          let ll_ind_alt =
            (float_of_int !n00 *. safe_log (1.0 -. pi_01))
            +. (float_of_int !n01 *. safe_log pi_01)
            +. (float_of_int !n10 *. safe_log (1.0 -. pi_11))
            +. (float_of_int !n11 *. safe_log pi_11)
          in
          let lr_ind =
            let v = -2.0 *. (ll_ind_null -. ll_ind_alt) in
            if is_finite v && v > 0.0 then v else 0.0
          in
          Ok
            {
              breach_count = !x1;
              total_obs = n;
              expected_rate = p0;
              observed_rate = p_hat;
              kupiec_lr_pof = lr_pof;
              christoffersen_lr_ind = lr_ind;
              christoffersen_lr_cc = lr_pof +. lr_ind;
            }
