# Issue #1 roadmap item 1 — "Sofort und risikoarm"

This directory is the versioned measurement artifact for roadmap item 1
(P1.7, P1.2, P1.1, P1.3 immediate measures and P3 preallocations). It is a
verification tool only, not package code or a public API.

## Protocol

- Baseline: `origin/main` `07870997d690f14a7f6ec6b751ebd8bb2e6d0174` (sicr 1.1.1)
  installed into a separate library.
- Candidate: this PR branch installed into another library.
- Both runs use the same `measure.R`, the full example from
  `tests/testthat/test-sicr.R`, fixed seed `12345` for every measured call, a
  warm-up call before timing, and `Rprof(interval = 0.01)` for the full example
  with `n = 10`.
- `baseline.txt` is kept unchanged for later roadmap steps; later steps should
  add their own measurement artifact instead of overwriting this one.

## Results (R 4.3.3, aarch64, same box, sequential runs)

| Case | Baseline median (s) | After median (s) | Change |
|---|---:|---:|---:|
| full example, `n = 5`, `progress = FALSE` | 1.498 | 0.942 | −37.1 % |
| minimal example, `n = 1`, `progress = FALSE` | 0.388 | 0.268 | −30.9 % |
| full example, `n = 5`, `progress = TRUE` | 1.791 | 1.004 | −43.9 % |

The shared box is noisy (individual repetitions are in the raw files); the
medians show the same direction as the audit's prototype. The `progress = TRUE`
case also shows P1.7: the baseline sleeps 0.1 s per realisation and prints
`Inf` on the first line, while the changed version prints a finite estimate.

`Rprof()` on the full example (`n = 10`) shows the intended shifts:
`xl_cashflow()` total share 47.3 % → 35.2 %, `pmax()` self time 7.6 % → 2.4 %,
`sample_next_year()` total share 13.6 % → 9.7 %, and `diff.default()` /
`t.default()` from the old `cum2inc()` no longer appear in the top 12.
`inc2cum()` remains the largest single self-time contributor, which is why the
larger XL restructuring is left for the next roadmap step.

## Reproduce

From the repository root, with the baseline and candidate libraries prepared:

```sh
R_LIBS_USER=<baseline-lib>:/tmp/opencode/Rlib \
  Rscript benchmarks/issue-1/step-1/measure.R --label=baseline

R_LIBS_USER=<candidate-lib>:/tmp/opencode/Rlib \
  Rscript benchmarks/issue-1/step-1/measure.R --label=after
```
