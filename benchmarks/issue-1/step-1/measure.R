# Measurement harness for issue #1, roadmap item 1 ("Sofort und risikoarm").
# This is a verification tool, not part of the package API.
#
# Usage:
#   R_LIBS_USER=<installed-sicr-lib>:/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-1/step-1/measure.R --label=baseline
#
# The script prints fixed-seed timings with a warm-up run and an Rprof()
# summary for the full example. Use a fresh library for the baseline commit
# and for the changed branch, and keep the baseline output unchanged.

args <- commandArgs(trailingOnly = TRUE)
label <- "unlabelled"
for (arg in args) {
   if (grepl("^--label=", arg)) label <- sub("^--label=", "", arg)
}

suppressPackageStartupMessages(library(sicr))

cat("label:", label, "\n")
cat("R:", R.version.string, "\n")
cat("sicr:", as.character(utils::packageVersion("sicr")), "\n\n")

# ----- full example (same objects as tests/testthat/test-sicr.R) -----
extended_claims_data <- prepare_data(
   claims_data = claims_data_xmpl,
   indices = indices_xmpl,
   threshold = 400000,
   first_orig_year = 1989,
   last_orig_year = 2023,
   expected_year_of_growing_large = 3,
   reserve_classes = c(1, 200001, 400001, 700001, 1400001),
   pool_of_annuities = pool_of_annuities_xmpl
)
pools <- generate_pools(
   extended_claims_data = extended_claims_data,
   reserve_classes = c(1, 200001, 400001, 700001, 1400001),
   years_for_pools = 2014:2023,
   start_of_tail = 17,
   end_of_tail = 50,
   lower_outlier_limit = -Inf,
   upper_outlier_limit = Inf,
   pool_of_annuities = pool_of_annuities_xmpl
)
large_claims_list <- generate_claims_list(
   extended_claims_data = extended_claims_data,
   first_orig_year = 1989,
   last_orig_year = 2023
)
history <- generate_history_per_claim(
   data = extended_claims_data,
   column = "Cl_payment_cal",
   first_orig_year = 1989,
   last_orig_year = 2023
)
full_args <- list(
   large_claims_list = large_claims_list,
   first_orig_year = 1989,
   last_orig_year = 2023,
   pools = pools,
   indices = indices_xmpl,
   history = history,
   exposure = exposure_xmpl,
   years_for_ibnr_pools = 2014:2023,
   active_annuities = active_annuities_xmpl,
   age_shift = age_shift_xmpl,
   mortality = mortality_xmpl,
   reinsurance = reinsurance_xmpl
)
min_args <- list(
   large_claims_list = large_claims_list,
   first_orig_year = 1989,
   last_orig_year = 2023,
   pools = pools,
   indices = indices_xmpl,
   history = history
)

run_once <- function(args, n, seed = 12345, progress = FALSE) {
   set.seed(999)
   do.call(sicr, c(args, list(n = n,
                              seed = seed,
                              progress = progress,
                              summary = FALSE,
                              detailed_export = FALSE)))
}

# Warm-up against JIT/cold start effects; not timed.
invisible(run_once(full_args, n = 1, seed = 1, progress = FALSE))
invisible(run_once(min_args, n = 1, seed = 1, progress = FALSE))

measure <- function(name, args, n, progress = FALSE, reps = 3) {
   times <- numeric(reps)
   for (i in seq_len(reps)) {
      times[i] <- system.time(run_once(args, n = n, seed = 12345,
                                       progress = progress))[["elapsed"]]
   }
   cat(sprintf("%-28s n=%-3d progress=%-5s reps=%s median=%.3f min=%.3f\n",
               name, n, progress, paste(sprintf("%.3f", times), collapse = ","),
               stats::median(times), min(times)))
   invisible(times)
}

cat("timings (seconds, elapsed):\n")
measure("full", full_args, n = 5, progress = FALSE, reps = 5)
measure("minimal", min_args, n = 1, progress = FALSE, reps = 7)
measure("full_progress", full_args, n = 5, progress = TRUE, reps = 3)

# ----- Rprof summary for the full example, fixed seed -----
profile_path <- tempfile(fileext = ".out")
Rprof(profile_path, interval = 0.01, line.profiling = FALSE)
invisible(run_once(full_args, n = 10, seed = 12345, progress = FALSE))
Rprof(NULL)
profile <- summaryRprof(profile_path)
unlink(profile_path)

cat("\nRprof full n=10 progress=FALSE, top 12 by self time:\n")
by_self <- profile$by.self
by_self <- by_self[order(by_self$self.time, decreasing = TRUE), , drop = FALSE]
print(utils::head(by_self, 12))
