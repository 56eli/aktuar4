# Issue #1 roadmap item 3 (final milestone) — `sicr_series()` setup reuse and remaining P3 items

This directory is the versioned measurement artifact for the final milestone
of roadmap item 3: P2.4 (one-time simulation setup in `sicr_series()` with the
exact `seed - 1 + realisation` RNG stream) and the remaining P3 items
(`plot_pools_overview()` size-dataframe `rbind()` loop,
`R/Excel_Output.R` temporary `cbind()`/`rbind()` copies,
`generate_xl_indices_per_claim()` internal origin-year loop and the repeated
`Quota_share[match(...)]` lookup in `R/sicr.R`). It is a verification tool
only, not package code or a public API. `benchmarks/issue-1/step-1/` through
`step-4/` are unchanged.

## Protocol

- Baseline: `origin/main` `de9299e78d8b832a387225aa157198613bc07dfa` (after
  merged PRs #2, #4, #5, #6 and #7) installed into a separate library.
- Candidate: this PR branch installed into another library.
- Both runs use the same `measure.R`, fixed seed `12345` before every timed
  call, a warm-up call before timing, and batches for sub-millisecond helpers
  so the medians are not limited by timer resolution.
- Inputs: the full/minimal examples from `tests/testthat/test-sicr.R`; the
  full payments matrix (`all_claims_paid_xmpl` plus 250 future columns) with
  `all_claims_reserved_xmpl` for the worksheet data preparation; and the
  full-data pools/claims for `plot_pools_overview()` and
  `generate_xl_indices_per_claim()`.
- For the two internal data-preparation helpers, the candidate library exposes
  the new helper and uses it, while the baseline library lacks it and the
  script falls back to the exact old implementation (`rbind()` loop for pool
  sizes; `cbind()`/`rbind()` for the worksheet matrix), so both runs time the
  implementation that is actually shipped in their library.
- `Rprof(interval = 0.01)` profiles two calls of
  `sicr_series(full, n = 3)` and 30 calls of
  `generate_xl_indices_per_claim()`.
- `baseline.txt` and `after.txt` contain the raw output, including every
  repetition. The shared box is noisy; medians are shown below and the raw
  files carry the individual runs.

## Results (R 4.3.3, aarch64, same box, sequential runs)

| Case | Baseline median (s) | After median (s) | Change |
|---|---:|---:|---:|
| `sicr_series()`, minimal example, `n = 5` | 0.688000 | 0.650000 | −5.5 % |
| `sicr_series()`, full example, `n = 5` | 1.003000 | 0.805000 | −19.7 % |
| `sicr()` full example, `n = 5` | 0.329000 | 0.300000 | −8.8 % |
| `sicr()` minimal example, `n = 1` | 0.047000 | 0.046000 | −2.1 % (noise level) |
| `generate_xl_indices_per_claim()`, full | 0.003250 | 0.002100 | −35.4 % |
| pool-overview size data frame (`rbind()` loop) | 0.047100 | 0.000310 | −99.3 % (≈152x) |
| worksheet data matrix (`cbind()`/`rbind()`) | 0.000490 | 0.000430 | −12.2 % |
| `plot_pools_overview()`, full example | 0.262000 | 0.204000 | −22.1 % |
| `add_sicr_worksheet()` full example | 0.298000 | 0.317000 | +6.4 % (within noise; `openxlsx2` dominates) |

`Rprof()` findings:

- For two calls of `sicr_series(full, n = 3)` the baseline profile includes
  repeated setup entries such as `generate_annuity_payments()`,
  `.xl_prepare_state()` and `generate_xl_indices_per_claim()` (the baseline
  calls `sicr()` once per realisation); after the change these setup entries
  are out of the top list and the shared simulation core `.sicr_simulate()` is
  the dominant self time. Each realisation still starts with
  `set.seed(seed - 1 + realisation)` and the sampling draws are unchanged.
- For `generate_xl_indices_per_claim()` the baseline profile shows the
  per-origin-year loop work (`which()`, `ifelse()`, `c()`, `cumprod()`); after
  the change those entries are gone from the top list. The remaining time is
  mostly the single final matrix construction/subset, which is the output
  itself.
- The pool-overview size data frame was built by 75 incremental `rbind()` calls
  in the baseline (a large share of `plot_pools_overview()` time); the new
  helper preallocates the vectors and constructs the data frame once, reducing
  the data-frame step from about 47 ms to 0.31 ms and the whole plot call by
  about 22 %.
- The worksheet matrix is still dominated by `openxlsx2` in
  `add_sicr_worksheet()`; the preallocated matrix removes the `cbind()`/`rbind()`
  copies and is about 12 % faster in isolation with no end-to-end regression
  beyond noise.

## Reproduce

From the repository root, with the baseline and candidate libraries prepared:

```sh
R_LIBS_USER=<baseline-lib>:/tmp/opencode/Rlib \
  Rscript benchmarks/issue-1/step-5/measure.R --label=baseline

R_LIBS_USER=<candidate-lib>:/tmp/opencode/Rlib \
  Rscript benchmarks/issue-1/step-5/measure.R --label=after
```
