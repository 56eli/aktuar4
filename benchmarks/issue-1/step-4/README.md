# Issue #1 roadmap item 3 (second milestone) — annuity, IBNR and special-claim helpers

This directory is the versioned measurement artifact for the second milestone of
roadmap item 3: P2.2 (vectorised `generate_annuity_payments()` /
`generate_annuity_probabilities()`), P2.6 (`get_additive_ibnr_model()`,
`round_expected_ibnr_numbers()`, `ibnr_transform2dataframe()` and
`generate_ibnr_pools()`) and P2.7 (reuse of annuity payments/probabilities and
XL indices in `compute_special_claims()`). It is a verification tool only, not
package code or a public API. `benchmarks/issue-1/step-1/`, `step-2/` and
`step-3/` are unchanged.

## Protocol

- Baseline: `origin/main` `7b17216d2468830d3ca9bfa345a16eded7539069` (after
  merged PRs #2, #4, #5 and #6) installed into a separate library.
- Candidate: this PR branch installed into another library.
- Both runs use the same `measure.R`, fixed seed `12345` before every timed
  call, a warm-up call before timing, and batches for the sub-millisecond
  helpers so the medians are not limited by timer resolution.
- Inputs: the full/minimal examples from `tests/testthat/test-sicr.R` and
  `test-special_claims.R`; 10,400 annuity rows (the 208-row
  `pool_of_annuities_xmpl` replicated 50 times) for the annuity scaling cases;
  the full IBNR example from `tests/testthat/test-ibnr.R`; a 20-claim special
  claims scenario using claims from the full example with
  `active_annuities_xmpl` and `reinsurance_xmpl`; and the full/minimal `sicr()`
  examples.
- `Rprof(interval = 0.01)` profiles five calls of
  `generate_annuity_probabilities()`, 100 calls of `prepare_ibnr()` and five
  calls of the 20-claim `compute_special_claims()` scenario.
- `baseline.txt` and `after.txt` contain the raw output, including every
  repetition. The shared box is noisy; medians are shown below and the raw
  files carry the individual runs.

## Results (R 4.3.3, aarch64, same box, sequential runs)

| Case | Baseline median (s) | After median (s) | Change |
|---|---:|---:|---:|
| `generate_annuity_payments()`, 10,400 annuities | 0.067000 | 0.027000 | −59.7 % |
| `generate_annuity_probabilities()`, 10,400 annuities | 0.570000 | 0.015000 | −97.4 % |
| `prepare_ibnr()` full | 0.016000 | 0.001900 | −88.1 % |
| `get_additive_ibnr_model()` full | 0.003690 | 0.000690 | −81.3 % |
| `round_expected_ibnr_numbers()` full | 0.001045 | 0.000420 | −59.8 % |
| `ibnr_transform2dataframe()` full | 0.010075 | 0.000150 | −98.5 % |
| `generate_ibnr_pools()` full | 0.000745 | 0.000185 | −75.2 % |
| `compute_special_claims()`, minimal 3 claims | 0.023000 | 0.020000 | −13.0 % |
| `compute_special_claims()`, full 20 claims | 0.085000 | 0.034000 | −60.0 % |
| `sicr()` full example, `n = 5` | 0.357000 | 0.337000 | −5.6 % |
| `sicr()` minimal example, `n = 1` | 0.061000 | 0.046000 | −24.6 % |

`Rprof()` findings:

- For five calls of `generate_annuity_probabilities()` on 10,400 annuities the
  baseline profile is dominated by `Vectorize`/`mapply`/`<Anonymous>` and
  per-row mortality filtering plus `%in%`/`cumprod`; the after profile is
  concentrated in `.annuity_probabilities_fast()` (unique `(gender, age)`
  survival rows computed once) with no `mapply`/`Vectorize` entry in the top
  list. For `generate_annuity_payments()` the row-loop version computes only
  the actual payment range per row through exponent vectors instead of
  `c(rep(...))`/`tail()`/`length<-`/cell `is.na()` replacement.
- For 100 calls of `prepare_ibnr()` the baseline profile includes
  `mutate_cols()` from the dplyr/tidyr `ibnr_transform2dataframe()` chain and
  `round_expected_ibnr_numbers()`; after the change the transform is a base-R
  `which(..., arr.ind = TRUE)` + `rep()` build, and the remaining self time is
  the sequential remainder rounding and additive-model exposure sums.
- For five calls of the 20-claim `compute_special_claims()` scenario,
  `generate_xl_indices_per_claim()` accounts for 42.6 % total time in the
  baseline and disappears from the top list after the single preparation per
  call (remaining time is shared `xl_cashflow()`/formula/table work).

`sicr()` gains come from the faster annuity payment/probability preparation
used for active and future annuities and the faster IBNR preparation inside
the simulation; the special-claims gains come from preparing annuity matrices
and XL index rows once per `compute_special_claims()` call instead of once per
claim.

## Reproduce

From the repository root, with the baseline and candidate libraries prepared:

```sh
R_LIBS_USER=<baseline-lib>:/tmp/opencode/Rlib \
  Rscript benchmarks/issue-1/step-4/measure.R --label=baseline

R_LIBS_USER=<candidate-lib>:/tmp/opencode/Rlib \
  Rscript benchmarks/issue-1/step-4/measure.R --label=after
```
