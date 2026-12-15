type error =
  | Invalid_argument of string
  | Dimension_mismatch of string
  | Non_finite_input of string
  | Not_positive_semidefinite of string
  | Insufficient_history of string
  | Convergence_failure of string

type regime =
  | Calm
  | Vol_shock
  | Correlation_spike
  | Tail_event

let string_of_error = function
  | Invalid_argument msg -> "Invalid argument: " ^ msg
  | Dimension_mismatch msg -> "Dimension mismatch: " ^ msg
  | Non_finite_input msg -> "Non-finite input: " ^ msg
  | Not_positive_semidefinite msg -> "Not positive semidefinite: " ^ msg
  | Insufficient_history msg -> "Insufficient history: " ^ msg
  | Convergence_failure msg -> "Convergence failure: " ^ msg

let string_of_regime = function
  | Calm -> "calm"
  | Vol_shock -> "vol_shock"
  | Correlation_spike -> "correlation_spike"
  | Tail_event -> "tail_event"

let is_finite x = Float.is_finite x

let check_finite_array name arr =
  let n = Array.length arr in
  let rec loop i =
    if i >= n then Ok ()
    else if not (is_finite arr.(i)) then
      Error (Non_finite_input (Printf.sprintf "%s[%d] is non-finite" name i))
    else loop (i + 1)
  in
  loop 0

let check_finite_matrix name mat =
  let rows = Array.length mat in
  let rec loop_r r =
    if r >= rows then Ok ()
    else
      let row = mat.(r) in
      let cols = Array.length row in
      let rec loop_c c =
        if c >= cols then loop_r (r + 1)
        else if not (is_finite row.(c)) then
          Error (Non_finite_input (Printf.sprintf "%s[%d][%d] is non-finite" name r c))
        else loop_c (c + 1)
      in
      loop_c 0
  in
  loop_r 0

let loss_of_return r = -.r
let return_of_loss l = -.l

module Confidence = struct
  type t = float

  let make c =
    if not (is_finite c) then Error (Non_finite_input "confidence must be finite")
    else if c <= 0.0 || c >= 1.0 then
      Error (Invalid_argument "confidence must be strictly in (0.0, 1.0)")
    else Ok c

  let value c = c
  let tail_probability c = 1.0 -. c
end

module Simplex_weights = struct
  type t = float array

  let eps_simplex = 1e-9

  let of_array w =
    let n = Array.length w in
    if n = 0 then Error (Invalid_argument "weights array must be non-empty")
    else
      match check_finite_array "weights" w with
      | Error e -> Error e
      | Ok () ->
          let sum = ref 0.0 in
          let has_neg = ref false in
          for i = 0 to n - 1 do
            if w.(i) < 0.0 then has_neg := true;
            sum := !sum +. w.(i)
          done;
          if !has_neg then
            Error (Invalid_argument "portfolio weights must be non-negative")
          else if not (is_finite !sum) || abs_float (!sum -. 1.0) > eps_simplex then
            Error
              (Invalid_argument
                 (Printf.sprintf "weights must sum to 1.0 within %g, got %g" eps_simplex !sum))
          else
            let copy = Array.copy w in
            let s = Array.fold_left ( +. ) 0.0 copy in
            Ok (Array.map (fun x -> x /. s) copy)

  let normalize w =
    let n = Array.length w in
    if n = 0 then Error (Invalid_argument "weights array must be non-empty")
    else
      match check_finite_array "weights" w with
      | Error e -> Error e
      | Ok () ->
          let sum = ref 0.0 in
          let has_neg = ref false in
          for i = 0 to n - 1 do
            if w.(i) < 0.0 then has_neg := true;
            sum := !sum +. w.(i)
          done;
          if !has_neg then
            Error (Invalid_argument "portfolio weights must be non-negative")
          else if not (is_finite !sum) || !sum <= 0.0 then
            Error
              (Invalid_argument
                 "portfolio weights must sum to a positive finite number")
          else Ok (Array.map (fun x -> x /. !sum) w)

  let equal_weight n =
    if n <= 0 then Error (Invalid_argument "asset count must be positive")
    else Ok (Array.make n (1.0 /. float_of_int n))

  let to_array w = Array.copy w
  let length w = Array.length w
end
