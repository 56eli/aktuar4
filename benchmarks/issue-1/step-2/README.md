# Issue #1 roadmap item 2 — "Daten- und Kleinschadenpfad"

This directory is the versioned measurement artifact for roadmap item 2
(P1.4, P1.5, P2.1, P2.3 and P2.5). It is a verification tool only, not package
code or a public API. `benchmarks/issue-1/step-1/` is left unchanged.

## Protocol

- Baseline: `origin/main` `340622f56de1c4a3a7e7ffdb248f5deff1a869b2` (sicr 1.1.1
  plus roadmap item 1) installed into a separate library.
- Candidate: this PR branch installed into another library.
- Both runs use the same `measure.R`, fixed seed `12345` before every measured
  call, a warm-up call before timing, and `Rprof(interval = 0.01)` for ten
  repetitions of the combined data/small-claims workflow.
- `baseline.txt` and `after.txt` contain the raw output, including every
  repetition. The shared box is noisy; the medians are shown below and the raw
  files carry the individual runs.

## Results (R 4.3.3, aarch64, same box, sequential runs)

| Case | Baseline median (s) | After median (s) | Change |
|---|---:|---:|---:|
| `prepare_data()` full example | 0.3630 | 0.2440 | −32.8 % |
| `add_missing_years()` | 0.0370 | 0.0150 | −59.5 % |
| `add_columns()` | 0.0660 | 0.0150 | −77.3 % |
| `add_indexed_columns()` | 0.0750 | 0.0220 | −70.7 % |
| `generate_pools()` | 0.1510 | 0.0180 | −88.1 % |
| `pools2dataframe()` | 0.0780 | 0.0430 | −44.9 % |
| `pools2matrix()` | 0.0130 | 0.0100 | −23.1 % |
| `generate_triangle()` | 0.0720 | 0.0190 | −73.6 % |
| `generate_history_per_claim()` | 0.0390 | 0.0370 | −5.1 % |
| `generate_small_claims_annuities_parameters()` | 0.1520 | 0.0040 | −97.4 % |
| `generate_small_claims_future_annuities()` | 0.0080 | 0.0030 | −62.5 % |
| `rollout_best_estimate()` (208 rows) | 0.0050 | 0.0020 | −60.0 % |
| `generate_annuities_prediction()` | 0.0030 | 0.0010 | −66.7 % |

`generate_history_per_claim()` shows little change on the full example because
all calendar years 1989–2023 are present there, so the baseline already skipped
its `merge()` branch; the factor-level fast path matters for missing calendar
year grids and preserves the same `xtabs`/`table` attributes in the edge-case
golden tests.

`Rprof()` on the combined data/small-claims workflow (warm-up excluded) shows
the intended shifts: in the baseline, `[.data.frame` had 10.4 % self time / 34.0 %
total time and `%in%` 7.4 % self time / 10.3 % total time; afterwards
`[.data.frame` is down to 4.2 % self time / 7.9 % total time and `%in%` to
1.7 % self time / 3.5 % total time. `add_indexed_columns()` is now the largest
single total-time contributor (22.9 %) in the combined workflow. The full top-12
tables are in `baseline.txt` and `after.txt`.

## Reproduce

From the repository root, with the baseline and candidate libraries prepared:

```sh
R_LIBS_USER=<baseline-lib>:/tmp/opencode/Rlib \
  Rscript benchmarks/issue-1/step-2/measure.R --label=baseline

R_LIBS_USER=<candidate-lib>:/tmp/opencode/Rlib \
  Rscript benchmarks/issue-1/step-2/measure.R --label=after
```
