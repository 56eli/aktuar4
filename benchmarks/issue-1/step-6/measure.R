# Measurement harness for issue #1, aktuar2 #58 follow-up speed candidates
# (Candidates A sample_ibnr, B generate_history_per_claim, C future-annuity
# scan). This is a verification tool, not part of the package API.
#
# Usage:
#   R_LIBS_USER=<installed-sicr-lib>:/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-1/step-6/measure.R --label=baseline
#
# The script prints fixed-seed timings with a warm-up run and an Rprof()
# summary for repeated full `sicr()` calls. Use a fresh library for the
# baseline commit and for the changed branch, and keep baseline output
# unchanged.

args <- commandArgs(trailingOnly = TRUE)
label <- "unlabelled"
for (arg in args) {
   if (grepl("^--label=", arg)) label <- sub("^--label=", "", arg)
}

suppressPackageStartupMessages(library(sicr))

cat("label:", label, "\n")
cat("R:", R.version.string, "\n")
cat("sicr:", as.character(utils::packageVersion("sicr")), "\n\n")

# ----- full/minimal examples (same objects as tests/testthat/test-sicr.R) -----
reserve_classes <- c(1, 200001, 400001, 700001, 1400001)
extended_claims_data <- prepare_data(
   claims_data = claims_data_xmpl,
   indices = indices_xmpl,
   threshold = 400000,
   first_orig_year = 1989,
   last_orig_year = 2023,
   expected_year_of_growing_large = 3,
   reserve_classes = reserve_classes,
   pool_of_annuities = pool_of_annuities_xmpl
)
pools <- generate_pools(
   extended_claims_data = extended_claims_data,
   reserve_classes = reserve_classes,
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
no_annuity_args <- full_args[c("large_claims_list", "first_orig_year",
                               "last_orig_year", "pools", "indices",
                               "history", "exposure", "years_for_ibnr_pools",
                               "reinsurance")]

# ----- complete-grid input for generate_history_per_claim() fast path -----
set.seed(42)
grid_ids <- sprintf("C%04d", 1:600)
grid_years <- 2000:2019
history_grid <- expand.grid(Claim_id = grid_ids, Calendar_year = grid_years,
                            stringsAsFactors = FALSE)
history_grid$Origin_year <- history_grid$Calendar_year -
   sample(0:3, nrow(history_grid), replace = TRUE)
history_grid$Cl_payment_cal <- round(runif(nrow(history_grid)) * 1e5, 2)
history_grid <- rbind(
   history_grid,
   history_grid[sample(nrow(history_grid),
                       round(0.05 * nrow(history_grid))), , drop = FALSE]
)
history_grid <- history_grid[sample(nrow(history_grid)), , drop = FALSE]

run_once <- function(args, n, seed = 12345, detailed = FALSE) {
   set.seed(999)
   do.call(sicr, c(args, list(n = n,
                              seed = seed,
                              progress = FALSE,
                              summary = FALSE,
                              detailed_export = detailed)))
}

# Warm-up against JIT/cold start effects; not timed.
invisible(run_once(full_args, n = 1, seed = 1))
invisible(run_once(min_args, n = 1, seed = 1))
invisible(run_once(no_annuity_args, n = 1, seed = 1))
invisible(run_once(full_args, n = 1, seed = 1, detailed = TRUE))
invisible(generate_history_per_claim(history_grid, "Cl_payment_cal",
                                     2000, 2019))
invisible(generate_history_per_claim(extended_claims_data, "Cl_payment_cal",
                                     1989, 2023))

measure <- function(name, expr, reps, batch = 1L) {
   eval(expr) # warm-up before timing
   times <- numeric(reps)
   for (i in seq_len(reps)) {
      set.seed(12345)
      elapsed <- system.time(for (j in seq_len(batch)) eval(expr))[["elapsed"]]
      times[i] <- elapsed / batch
   }
   cat(sprintf("%-55s reps=%-3d batch=%-3d median=%.6f min=%.6f times=%s\n",
               name, reps, batch, stats::median(times), min(times),
               paste(sprintf("%.6f", times), collapse = ",")))
   invisible(times)
}

cat("timings (seconds, elapsed; fixed seed 12345, warm-up before timing):\n")
measure("sicr() full example n=5",
        quote(run_once(full_args, n = 5)),
        reps = 11, batch = 1)
measure("sicr() minimal example n=1",
        quote(run_once(min_args, n = 1)),
        reps = 11, batch = 1)
measure("sicr() full example no annuities n=5",
        quote(run_once(no_annuity_args, n = 5)),
        reps = 11, batch = 1)
measure("sicr() full example n=1 detailed_export=TRUE",
        quote(run_once(full_args, n = 1, detailed = TRUE)),
        reps = 11, batch = 1)
measure("generate_history_per_claim() complete-grid 12k rows",
        quote(generate_history_per_claim(history_grid, "Cl_payment_cal",
                                         2000, 2019)),
        reps = 9, batch = 5)
measure("generate_history_per_claim() extended_claims_data history",
        quote(generate_history_per_claim(extended_claims_data,
                                         "Cl_payment_cal", 1989, 2023)),
        reps = 9, batch = 20)

# ----- Rprof summary for repeated full sicr calls -----
profile_path <- tempfile(fileext = ".out")
invisible(run_once(full_args, n = 5))
Rprof(profile_path, interval = 0.01, line.profiling = FALSE)
for (i in seq_len(3)) {
   set.seed(12345)
   invisible(run_once(full_args, n = 5))
}
Rprof(NULL)
profile <- summaryRprof(profile_path)
unlink(profile_path)

cat("\nRprof sicr() full n=5 x3, top 18 by self time:\n")
by_self <- profile$by.self
by_self <- by_self[order(by_self$self.time, decreasing = TRUE), , drop = FALSE]
print(utils::head(by_self, 18))
cat("\nsampling time:", profile$sampling.time, "\n")
