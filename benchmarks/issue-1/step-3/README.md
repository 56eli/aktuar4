# Issue #1 roadmap item 3 (first milestone) — core simulation loop and XL restructuring

This directory is the versioned measurement artifact for the first milestone of
roadmap item 3: P1.6 (3D-array/output restructuring in `R/sicr.R`) and the
larger P1.3 restructuring of `xl_cashflow()` in `R/reinsurance.R`. It is a
verification tool only, not package code or a public API.
`benchmarks/issue-1/step-1/` and `benchmarks/issue-1/step-2/` are unchanged.

## Protocol

- Baseline: `origin/main` `fba752f5faa278d2ce0429a3359ce8774fd80bb1` (sicr 1.1.1
  plus roadmap items 1 and 2) installed into a separate library.
- Candidate: this PR branch installed into another library.
- Both runs use the same `measure.R`, the examples from
  `tests/testthat/test-sicr.R`, fixed seed `12345` before every measured call,
  and a warm-up call before timing.
- `Rprof(interval = 0.01)` profiles the full example with `n = 10` and 40
  repeated calls of `xl_cashflow(..., output = "future")` on a representative
  known-claim future-payment matrix.
- `baseline.txt` and `after.txt` contain the raw output, including every
  repetition. The shared box is noisy; medians are shown below and the raw
  files carry the individual runs.

## Results (R 4.3.3, aarch64, same box, sequential runs)

| Case | Baseline median (s) | After median (s) | Change |
|---|---:|---:|---:|
| `sicr` full example, `n = 5` | 0.8940 | 0.3510 | −60.7 % |
| `sicr` full example, `n = 10` | 1.4180 | 0.5980 | −57.8 % |
| `sicr` full example, `n = 3`, `detailed_export = TRUE` | 0.5060 | 0.2570 | −49.2 % |
| `sicr` full example without annuities, `n = 5` | 0.7680 | 0.2510 | −67.3 % |
| `sicr` minimal example, `n = 1` | 0.1650 | 0.0600 | −63.6 % |
| `xl_cashflow(..., output = "future")` per call | 0.0340 | 0.0190 | −44.1 % |
| `xl_cashflow(..., output = "history")` per call | 0.0320 | 0.0100 | −68.8 % |
| `xl_cashflow(..., output = "total")` per call | 0.0320 | 0.0190 | −40.6 % |

`Rprof()` on the full example (`n = 10`, baseline total profile time 1.49 s,
after 0.58 s):

- `xl_cashflow()`/`.xl_cashflow_internal()` total share 40.9 % → 32.8 %
  (absolute profile time 0.61 s → 0.19 s), with the precomputed history state
  and used-column restriction inside the simulation loop.
- `inc2cum()` total share 22.8 % → 12.1 % (0.34 s → 0.07 s) and `rbind()` no
  longer appears in the top 15 (10.1 % → below 1.7 %); `pmax()` total share
  26.2 % → 13.8 %.
- For 40 repeated public `xl_cashflow(..., output = "future")` calls,
  `inc2cum()` total time drops from 1.11 s to 0.43 s and `pmax()` from 1.21 s
  to 0.55 s; the new `.xl_prepare_state()` accounts for 0.37 s of the after run
  because public calls have no cross-call state sharing.

`sicr` gains combine avoiding the 12-layer realisation array copy/addition and
the unconditional 15-layer output array, accumulating only the returned layers
(and detailed layers only when requested), accumulating only used future
columns, and preparing constant XL history state once per `sicr()` call.

## Reproduce

From the repository root, with the baseline and candidate libraries prepared:

```sh
R_LIBS_USER=<baseline-lib>:/tmp/opencode/Rlib \
  Rscript benchmarks/issue-1/step-3/measure.R --label=baseline

R_LIBS_USER=<candidate-lib>:/tmp/opencode/Rlib \
  Rscript benchmarks/issue-1/step-3/measure.R --label=after
```
