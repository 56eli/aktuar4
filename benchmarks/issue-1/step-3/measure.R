# Measurement harness for issue #1, roadmap item 3, first milestone
# (P1.6 core simulation loop / output restructuring and P1.3 larger XL
# restructuring). This is a verification tool, not part of the package API.
#
# Usage:
#   R_LIBS_USER=<installed-sicr-lib>:/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-1/step-3/measure.R --label=baseline
#
# The script prints fixed-seed timings with a warm-up run and Rprof() summaries
# for the full example and for repeated xl_cashflow() calls. Use a fresh
# library for the baseline commit and for the changed branch, and keep the
# baseline output unchanged.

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
no_annuity_args <- full_args
no_annuity_args$active_annuities <- NULL
no_annuity_args$age_shift <- NULL
no_annuity_args$mortality <- NULL

run_once <- function(args, n, seed = 12345, progress = FALSE, detailed = FALSE) {
   set.seed(999)
   do.call(sicr, c(args, list(n = n,
                              seed = seed,
                              progress = progress,
                              summary = FALSE,
                              detailed_export = detailed)))
}

# Representative future-payment matrix for the XL component timing: known-claim
# gross payments from a deterministic single-realisation run.
set.seed(999)
reference_result <- do.call(sicr, c(full_args, list(
   n = 1, seed = 12345, progress = FALSE, summary = FALSE, detailed_export = FALSE)))
future_for_xl <- reference_result[
   seq_len(NROW(large_claims_list)), , "Gross_sum"]
xl_indices <- generate_xl_indices_per_claim(
   claims_list = large_claims_list,
   reinsurance = reinsurance_xmpl,
   indices = indices_xmpl,
   first_orig_year = 1989,
   last_orig_year = 2023)

# Warm-up against JIT/cold start effects; not timed.
invisible(run_once(full_args, n = 1, seed = 1))
invisible(run_once(min_args, n = 1, seed = 1))
invisible(xl_cashflow(future_payments = future_for_xl,
                      claims_list = large_claims_list,
                      history = history,
                      reinsurance = reinsurance_xmpl,
                      xl_indices_per_claim = xl_indices,
                      output = "future"))

measure <- function(name, expr, reps) {
   eval(expr) # warm-up before timing
   times <- numeric(reps)
   for (i in seq_len(reps)) {
      set.seed(12345)
      times[i] <- system.time(eval(expr))[["elapsed"]]
   }
   cat(sprintf("%-32s reps=%-3d median=%.4f min=%.4f times=%s\n",
               name, reps, stats::median(times), min(times),
               paste(sprintf("%.4f", times), collapse = ",")))
   invisible(times)
}

cat("timings (seconds, elapsed; fixed seed 12345, warm-up before timing):\n")
measure("sicr full n=5", quote(run_once(full_args, n = 5)), reps = 5)
measure("sicr full n=10", quote(run_once(full_args, n = 10)), reps = 3)
measure("sicr full n=3 detailed", quote(run_once(full_args, n = 3, detailed = TRUE)), reps = 3)
measure("sicr full no-annuity n=5", quote(run_once(no_annuity_args, n = 5)), reps = 3)
measure("sicr minimal n=1", quote(run_once(min_args, n = 1)), reps = 7)
measure("xl_cashflow future (reps=20 x)",
        quote(xl_cashflow(future_payments = future_for_xl,
                          claims_list = large_claims_list,
                          history = history,
                          reinsurance = reinsurance_xmpl,
                          xl_indices_per_claim = xl_indices,
                          output = "future")),
        reps = 20)
measure("xl_cashflow history (reps=20 x)",
        quote(xl_cashflow(future_payments = future_for_xl,
                          claims_list = large_claims_list,
                          history = history,
                          reinsurance = reinsurance_xmpl,
                          xl_indices_per_claim = xl_indices,
                          output = "history")),
        reps = 20)
measure("xl_cashflow total (reps=20 x)",
        quote(xl_cashflow(future_payments = future_for_xl,
                          claims_list = large_claims_list,
                          history = history,
                          reinsurance = reinsurance_xmpl,
                          xl_indices_per_claim = xl_indices,
                          output = "total")),
        reps = 20)

# ----- Rprof summary for the full example, fixed seed -----
profile_path <- tempfile(fileext = ".out")
invisible(run_once(full_args, n = 2, seed = 12345))
Rprof(profile_path, interval = 0.01, line.profiling = FALSE)
invisible(run_once(full_args, n = 10, seed = 12345))
Rprof(NULL)
profile <- summaryRprof(profile_path)
unlink(profile_path)

cat("\nRprof full n=10 progress=FALSE, top 15 by self time:\n")
by_self <- profile$by.self
by_self <- by_self[order(by_self$self.time, decreasing = TRUE), , drop = FALSE]
print(utils::head(by_self, 15))

cat("\nRprof full n=10 progress=FALSE, top 15 by total time:\n")
by_total <- profile$by.total
by_total <- by_total[order(by_total$total.time, decreasing = TRUE), , drop = FALSE]
print(utils::head(by_total, 15))

# ----- Rprof summary for repeated xl_cashflow calls -----
profile_path <- tempfile(fileext = ".out")
invisible(xl_cashflow(future_payments = future_for_xl,
                      claims_list = large_claims_list,
                      history = history,
                      reinsurance = reinsurance_xmpl,
                      xl_indices_per_claim = xl_indices,
                      output = "future"))
Rprof(profile_path, interval = 0.01, line.profiling = FALSE)
for (i in seq_len(40)) {
   invisible(xl_cashflow(future_payments = future_for_xl,
                         claims_list = large_claims_list,
                         history = history,
                         reinsurance = reinsurance_xmpl,
                         xl_indices_per_claim = xl_indices,
                         output = "future"))
}
Rprof(NULL)
profile <- summaryRprof(profile_path)
unlink(profile_path)

cat("\nRprof xl_cashflow future x40, top 12 by self time:\n")
by_self <- profile$by.self
by_self <- by_self[order(by_self$self.time, decreasing = TRUE), , drop = FALSE]
print(utils::head(by_self, 12))
