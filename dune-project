(lang dune 3.24)
(name ocaml_quant_risk)

(generate_opam_files true)

(package
 (name ocaml_quant_risk)
 (synopsis "Quantitative portfolio risk, covariance estimation, risk-parity allocation, and walk-forward backtesting in OCaml")
 (depends
  (ocaml (>= 5.4.0))
  (dune (>= 3.24.0))))
