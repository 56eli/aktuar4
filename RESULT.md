Verdict: done, stage-1 C++ engine implemented with R RNG parity and verified for envelope plus fallback.
Tests: R_LIBS="$TMPDIR/lib:/srv/cl1/aktuar4-Rlib" Rscript -e 'library(testthat); library(sicr); r <- as.data.frame(test_dir("tests/testthat", reporter = "summary", stop_on_failure = FALSE)); cat("PASS", sum(r$passed), "FAIL", sum(r$failed), "\n")' -> PASS 591 FAIL 0
Can-fail: skipping RNG draws for inactive claims made test-engine-cpp.R fail (PASS 19 FAIL 12); dropping the tail factor made it fail (PASS 25 FAIL 6).
Bench (Rscript bench/engine.R 200):
R engine:   2.370 ms/realisation (median of 3)
C++ engine: 0.055 ms/realisation (median of 3)
Speed-up:   43.09x
Max relative difference: 0.000e+00
