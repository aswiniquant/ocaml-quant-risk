(** Shared numerical tolerances and deterministic linear-algebra primitives. *)

val eps_sym : float
val eps_simplex : float
val eps_psd_floor : float
val default_erc_tol : float
val default_erc_max_iter : int

val dot : float array -> float array -> float
val mat_vec : float array array -> float array -> float array
val sym_max_diff : float array array -> float
val min_eig_symmetric : float array array -> float
val spectral_floor_psd : floor:float -> float array array -> float array array
