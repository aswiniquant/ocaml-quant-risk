(** Core error types, return/loss conventions, regime tags, and smart-constructor wrappers. *)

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

val string_of_error : error -> string
val string_of_regime : regime -> string

val is_finite : float -> bool
val check_finite_array : string -> float array -> (unit, error) result
val check_finite_matrix : string -> float array array -> (unit, error) result

(** Return-to-loss sign convention: [r_t > 0] is a gain, [r_t < 0] is a loss, and [loss = -. r]. *)
val loss_of_return : float -> float

(** Loss-to-return inverse conversion: [return = -. loss]. *)
val return_of_loss : float -> float

module Confidence : sig
  type t

  val make : float -> (t, error) result
  val value : t -> float
  val tail_probability : t -> float
end

module Simplex_weights : sig
  type t

  (** Validates finiteness, non-negativity, and unit sum within [Linalg_guard.eps_simplex]. *)
  val of_array : float array -> (t, error) result

  (** Normalizes a non-negative finite vector with positive sum onto the unit simplex. *)
  val normalize : float array -> (t, error) result

  (** Equal weights [1/n, ..., 1/n] for [n >= 1]. *)
  val equal_weight : int -> (t, error) result

  val to_array : t -> float array
  val length : t -> int
end
