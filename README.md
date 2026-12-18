[![CI](https://github.com/aswiniquant/ocaml-quant-risk/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/aswiniquant/ocaml-quant-risk/actions/workflows/ci.yml)


# `ocaml-quant-risk`

Institutional-grade quantitative portfolio risk and allocation engine in OCaml (`lib/` + CLI `bin/main.ml` + test suite `test/test_quant_risk.ml`).

---

![Walk-Forward Returns, VaR/CVaR, and Exception Clusters](docs/assets/quant_risk_var.png)

| Risk Metric | Window / Level | Backtest Focus |
| --- | --- | --- |
| Historical / Parametric VaR | 95% & 99% | Rolling walk-forward coverage |
| Expected Shortfall (CVaR) | 99% tail | Severity during stress clusters |
| Exception Diagnostics | Kupiec & Christoffersen | Unconditional & clustering checks |

<details>
<summary>CLI &amp; verification snapshot</summary>

```text
$ opam exec -- dune runtest
$ opam exec -- dune exec ocaml-quant-risk -- --format json --scheme rolling --confidence 0.95 --window 30 --rebalance-every 1 --cost-bps 5.0 --seed 20261215
{
  "scheme": {"type": "rolling", "window": 30},
  "confidence": 0.9500,
  "steps": 90,
  "breach_count": 4,
  "breach_rate": 0.044444,
  "cumulative_net_return": -0.029987,
  "baselines": {"equal_weight": {"max_drawdown": 0.124792, "kupiec_lr_pof": 0.060654}}
}
```

</details>

## Architecture & Module Layering

1. **`Types`(`lib/types.mli`, `lib/types.ml`)**: Explicit error variants (`Invalid_argument`, `Dimension_mismatch`, `Non_finite_input`, `Not_positive_semidefinite`, `Insufficient_history`, `Convergence_failure`), regime tags (`Calm`, `Vol_shock`, `Correlation_spike`, `Tail_event`), return/loss conventions (`loss = -. r`), and validated `Confidence.t` / `Simplex_weights.t` wrappers.
2. **`Linalg_guard` (`lib/linalg_guard.mli`, `lib/linalg_guard.ml`)**: Shared numerical tolerances (`eps_sym`, `eps_simplex`, `eps_psd_floor`, `default_erc_tol`, `default_erc_max_iter`), dot/matrix-vector primitives, symmetry checks, Rayleigh minimum eigenvalue estimation, and PSD spectral flooring.
3. **`Covariance` (`lib/covariance.mli`, `lib/covariance.ml`)**: `Sample`, `Ewma` ($\Sigma_t = \lambda \Sigma_{t-1} + (1 - \lambda) r_t r_t^\top$, seeded on `[0, init_window)`), `Diagonal_shrinkage`, and `Ledoit_wolf` (data-driven shrinkage intensity toward scaled identity), plus `spectral_diagnostics` and `project_psd`.
4. **`Risk_metrics` (`lib/risk_metrics.mli`, `lib/risk_metrics.ml`)**: `Historical`, `Parametric_gaussian`, and `Cornish_fisher` VaR and CVaR estimators on loss scale ($L_t = -r_t$), with Cornish–Fisher monotonicity/finiteness guards and Kupiec POF ($LR_{\mathrm{pof}}$) + Christoffersen independence/conditional coverage ($LR_{\mathrm{ind}}, LR_{\mathrm{cc}}$) breach diagnostics.
5. **`Allocation` (`lib/allocation.mli`, `lib/allocation.ml`)**: Equal-Risk-Contribution and custom risk-budgeted solvers (`solve_risk_budget`, `solve_equal_risk_contribution`) returning weights, marginal risk contributions ($\text{MRC}_i$), total risk contributions ($\text{RC}_i = w_i \cdot \text{MRC}_i$), portfolio volatility, iteration count, and maximum budget deviation.
6. **`Backtest` (`lib/backtest.mli`, `lib/backtest.ml`)**: Zero-look-ahead walk-forward engine (`Rolling` and `Expanding`) with intra-period weight drift ($w_{t,i}^{\mathrm{drift}} \propto w_{t-1,i}^{\mathrm{post}}(1 + r_{t,i})$), `rebalance_every` cadence, one-way turnover $\mathrm{TO}_t = \frac{1}{2}\sum_i |w_{t,i}^{\mathrm{post}} - w_{t,i}^{\mathrm{drift}}|$ (two-way traded notional $= 2\,\mathrm{TO}_t$), proportional cost drag $\mathrm{cost}_t = c \cdot \sum_i |w_{t,i}^{\mathrm{post}} - w_{t,i}^{\mathrm{drift}}|$, net returns, drawdowns, and side-by-side `equal_weight`, `inverse_vol`, and `erc` strategy metrics.
7. **`Test Suite` (`test/test_quant_risk.ml`)**: Deterministic verification under `dune runtest` covering types/guards, Sample/EWMA/Ledoit–Wolf/PSD diagnostics, VaR/CVaR monotonicity and Kupiec/Christoffersen coverage tests, risk-budgeted attribution and asset-permutation equivariance, zero-look-ahead checks, turnover/cost drag, and stress regimes.
8. **`CI Workflows` (`.github/workflows/`)**: Automated build and test checks (`dune build --profile=dev`, `dune build --profile=release`, and `dune runtest`) to catch regressions across profiles.

---

## Build & Run

```bash
dune build --profile=dev && dune build --profile=release && dune runtest
dune exec ocaml-quant-risk -- --format json --scheme rolling --confidence 0.95 --window 30 --rebalance-every 1 --cost-bps 5.0 --seed 20261215
```

---
