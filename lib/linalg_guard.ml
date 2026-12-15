open Types

let eps_sym = 1e-9
let eps_simplex = 1e-9
let eps_psd_floor = 1e-10
let default_erc_tol = 1e-10
let default_erc_max_iter = 2000

let dot a b =
  let n = Array.length a in
  let acc = ref 0.0 in
  for i = 0 to n - 1 do
    acc := !acc +. (a.(i) *. b.(i))
  done;
  !acc

let mat_vec mat vec =
  let rows = Array.length mat in
  let cols = if rows = 0 then 0 else Array.length vec in
  let out = Array.make rows 0.0 in
  for i = 0 to rows - 1 do
    let row = mat.(i) in
    let acc = ref 0.0 in
    for j = 0 to min cols (Array.length row) - 1 do
      acc := !acc +. (row.(j) *. vec.(j))
    done;
    out.(i) <- !acc
  done;
  out

let sym_max_diff mat =
  let n = Array.length mat in
  let max_d = ref 0.0 in
  for i = 0 to n - 1 do
    for j = i + 1 to n - 1 do
      let d = abs_float (mat.(i).(j) -. mat.(j).(i)) in
      if is_finite d && d > !max_d then max_d := d
    done
  done;
  !max_d

let min_eig_symmetric mat =
  let n = Array.length mat in
  if n = 0 then 0.0
  else if n = 1 then mat.(0).(0)
  else
    let shift = ref 0.0 in
    for i = 0 to n - 1 do
      let row_sum = ref 0.0 in
      for j = 0 to n - 1 do
        row_sum := !row_sum +. abs_float mat.(i).(j)
      done;
      if is_finite !row_sum && !row_sum > !shift then shift := !row_sum
    done;
    let x = Array.make n (1.0 /. sqrt (float_of_int n)) in
    for _ = 1 to 250 do
      let sx = mat_vec mat x in
      let w = Array.init n (fun i -> (!shift *. x.(i)) -. sx.(i)) in
      let norm = sqrt (max 0.0 (dot w w)) in
      if norm > 1e-15 then
        for i = 0 to n - 1 do
          x.(i) <- w.(i) /. norm
        done
    done;
    dot x (mat_vec mat x)

let spectral_floor_psd ~floor mat =
  let n = Array.length mat in
  let sym = Array.make_matrix n n 0.0 in
  for i = 0 to n - 1 do
    for j = i to n - 1 do
      let v = 0.5 *. (mat.(i).(j) +. mat.(j).(i)) in
      sym.(i).(j) <- v;
      sym.(j).(i) <- v
    done
  done;
  let min_ev = min_eig_symmetric sym in
  if min_ev >= floor then sym
  else
    let delta = (floor -. min_ev) +. 1e-12 in
    for i = 0 to n - 1 do
      sym.(i).(i) <- sym.(i).(i) +. delta
    done;
    sym
