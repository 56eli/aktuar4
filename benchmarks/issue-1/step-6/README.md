# Issue #1 — aktuar2 #58 follow-up speed candidates (A, B, C)

This directory is the versioned measurement artifact for the aktuar2 issue
#58 follow-up: Candidate A (`sample_ibnr()` direct matrix construction, cached
metadata, linear non-zero indices and vectorised leading-zero mask),
Candidate B (`generate_history_per_claim()` complete-grid integer-key
`rowsum()` fast path with dynamic `[.table` class detection) and Candidate C
(future-annuity scan on a 2D blocked index matrix with precomputed index
ratios and vectorised tail factors). It is a verification tool only, not
package code or a public API. `benchmarks/issue-1/step-1/` through `step-5/`
are unchanged.

## Protocol

- Baseline: `origin/main` `c112a3a3bced91acbf63cb80719c286439cdb19f` (after
  merged PR #8) installed into a separate library.
- Candidate: this PR branch installed into another library.
- Both runs use the same `measure.R`, fixed seed `12345` before every timed
  call, a warm-up call before timing, and batches for sub-millisecond helpers.
- Inputs: the full/minimal examples from `tests/testthat/test-sicr.R`, a full
  example without annuities (`active_annuities`, `age_shift`, `mortality` =
  `NULL`), `detailed_export = TRUE` for the metadata/output path, a synthetic
  complete-grid history with 600 claims x 20 calendar years plus 5 % duplicate
  rows (12 012 rows) for Candidate B, and the `extended_claims_data` history
  (`history` used by `sicr()`).
- `Rprof(interval = 0.01)` profiles three calls of `sicr()` full example
  `n = 5`.
- `baseline.txt` and `after.txt` contain the raw output, including every
  repetition. The shared box is noisy (a few slow outliers in the raw runs);
  medians are shown below and the raw files carry the individual runs and
  minima.

## Results (R 4.3.3, aarch64, same box, sequential runs)

| Case | Baseline median (s) | After median (s) | Change (median) |
|---|---:|---:|---:|
| `sicr()` full example, `n = 5` | 0.395 | 0.293 | −25.8 % |
| `sicr()` minimal example, `n = 1` | 0.071 | 0.044 | −38.0 % |
| `sicr()` full example, no annuities, `n = 5` | 0.222 | 0.218 | −1.8 % |
| `sicr()` full example, `n = 1`, `detailed_export = TRUE` | 0.152 | 0.118 | −22.4 % |
| `generate_history_per_claim()` complete-grid 12k rows | 0.0198 | 0.0040 | −79.8 % |
| `generate_history_per_claim()` `extended_claims_data` history | 0.04015 | 0.0070 | −82.6 % |

The box was loaded during the runs; minima in the raw files show the same
direction for the core and history cases (full `n = 5` min 0.310 → 0.279 s;
complete-grid history min 0.0162 → 0.0038 s; extended history min 0.03685 →
0.00685 s). The no-annuity `n = 5` case isolates Candidate A (`sample_ibnr()`)
and is within noise on this run; the full example adds Candidate C
(future-annuity scan), which is the larger part of the core-loop gain.

`Rprof()` findings:

- The committed top-18 self-time excerpts (`interval = 0.01`, shared box) are
  dominated by shared loop/setup entries (`sample_next_year`,
  `.xl_cashflow_internal`, `inc2cum`, `pools2matrix()`); neither excerpt shows
  `apply_index` in the top 18, so a before/after top-entry contrast for
  `apply_index` is not visible in the available top-18 listing. The code
  change removes the per-non-zero-IBNR-cell and per-future-event
  `apply_index()` calls on the regular path: the future-annuity scan now uses
  a 2D blocked index matrix with linear `which()` ordering, precomputed column
  index ratios and a vectorised `tail_factor()` call instead of the 3D array,
  `which(..., arr.ind = TRUE)` and per-event `apply_index()`/`tail_factor()`;
  `sample_ibnr` appears with 0.02 self time in the after top 18 (absent from
  the baseline top 18).
- `pools2matrix()` setup and `inc2cum()`/`.xl_cashflow_internal()` remain the
  dominant non-loop entries; they were not in scope for these candidates.
- Candidate D (cached `tail_factor` table in `sample_next_year()`) was
  profiled and dropped: `pmin`/`tail_factor` self time was small and the added
  guard/index checks outweighed it in the core profile. Candidate E
  (`outer()`/mask `generate_annuity_payments()`) was not material in the
  profile: setup runs once per `sicr_series()` call and
  `generate_annuity_payments()` did not appear in the top self times.

## Reproduce

From the repository root, with the baseline and candidate libraries prepared:

```sh
R_LIBS_USER=<baseline-lib>:/tmp/opencode/Rlib \
  Rscript benchmarks/issue-1/step-6/measure.R --label=baseline

R_LIBS_USER=<candidate-lib>:/tmp/opencode/Rlib \
  Rscript benchmarks/issue-1/step-6/measure.R --label=after
```
