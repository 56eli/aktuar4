# Measurement harness for issue #1, roadmap item 3, second milestone
# (P2.2 annuity functions, P2.6 IBNR helpers, P2.7 special claims reuse).
# This is a verification tool, not part of the package API.
#
# Usage:
#   R_LIBS_USER=<installed-sicr-lib>:/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-1/step-4/measure.R --label=baseline
#
# The script prints fixed-seed timings with a warm-up run and Rprof() summaries
# for the changed helper paths and for the full/minimal sicr examples. Use a
# fresh library for the baseline commit and for the changed branch, and keep
# the baseline output unchanged.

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

# ----- scaled annuity inputs (208 pool rows replicated 50 times = 10,400) -----
pool_large <- pool_of_annuities_xmpl[rep(seq_len(nrow(pool_of_annuities_xmpl)), 50), ]

# ----- IBNR inputs (same full example as tests/testthat/test-ibnr.R) -----
exposure <- data.frame(Origin_year = 1989:2023, Exposure = 1000 * 1.05^(0:34))
additive_model <- get_additive_ibnr_model(large_claims_list, 1989, 2023, exposure, 2014:2023)
expected_ibnr <- get_expected_ibnr_numbers(additive_model, exposure)
rounded_ibnr <- round_expected_ibnr_numbers(expected_ibnr)

# ----- special claims examples (test example and 20-claim full-data scenario) -----
extended_claims_data_min <- prepare_data(
   claims_data = minimal_claims_data_xmpl,
   indices = indices_xmpl,
   threshold = 400000,
   first_orig_year = 1989,
   last_orig_year = 2023,
   expected_year_of_growing_large = 3,
   reserve_classes = reserve_classes,
   pool_of_annuities = minimal_pool_of_annuities_xmpl
)
reinsurance_bench <- reinsurance_xmpl
reinsurance_bench[reinsurance_bench$Origin_year == 2019, "Priority"] <- 100000
special_claims_min <- data.frame(
   Claim_id = c("Claim#43", "Claim#44", "Claim#68"),
   Reserve2BE_percentage = c(0.8, 0.5, 1.2),
   Rollout_type = c("linear", "constant", "external"),
   Pattern_id = c(1, 1, 3)
)
special_args_min <- list(
   special_claims = special_claims_min,
   extended_claims_data = extended_claims_data_min,
   first_orig_year = 1989,
   last_orig_year = 2023,
   end_of_tail = 50,
   external_patterns = list(c(0.5, 0.3, 0.2), c(1), c(0.7, 0.3)),
   active_annuities = minimal_active_annuities_xmpl,
   age_shift = age_shift_xmpl,
   mortality = mortality_xmpl,
   reinsurance = reinsurance_bench,
   indices = indices_xmpl
)
special_claim_ids <- intersect(unique(active_annuities_xmpl$Claim_id),
                               unique(extended_claims_data$Claim_id))[1:20]
special_claims_many <- data.frame(
   Claim_id = special_claim_ids,
   Reserve2BE_percentage = 0.8,
   Rollout_type = "linear",
   Pattern_id = 1
)
special_args_many <- list(
   special_claims = special_claims_many,
   extended_claims_data = extended_claims_data,
   first_orig_year = 1989,
   last_orig_year = 2023,
   end_of_tail = 50,
   external_patterns = list(c(1)),
   active_annuities = active_annuities_xmpl,
   age_shift = age_shift_xmpl,
   mortality = mortality_xmpl,
   reinsurance = reinsurance_bench,
   indices = indices_xmpl
)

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
invisible(generate_annuity_payments(pool_large, 2023, indices_xmpl, future_annuities = TRUE))
invisible(generate_annuity_probabilities(pool_large, mortality_xmpl, age_shift_xmpl))
invisible(prepare_ibnr(large_claims_list, 1989, 2023, exposure, 2014:2023))
invisible(do.call(compute_special_claims, special_args_min))
invisible(do.call(compute_special_claims, special_args_many))

measure <- function(name, expr, reps, batch = 1L) {
   eval(expr) # warm-up before timing
   times <- numeric(reps)
   for (i in seq_len(reps)) {
      set.seed(12345)
      elapsed <- system.time(for (j in seq_len(batch)) eval(expr))[["elapsed"]]
      times[i] <- elapsed / batch
   }
   cat(sprintf("%-44s reps=%-3d batch=%-3d median=%.6f min=%.6f times=%s\n",
               name, reps, batch, stats::median(times), min(times),
               paste(sprintf("%.6f", times), collapse = ",")))
   invisible(times)
}

cat("timings (seconds, elapsed; fixed seed 12345, warm-up before timing):\n")
measure("generate_annuity_payments 10400 annuities",
        quote(generate_annuity_payments(pool_large, 2023, indices_xmpl, future_annuities = TRUE)),
        reps = 10, batch = 1)
measure("generate_annuity_probabilities 10400",
        quote(generate_annuity_probabilities(pool_large, mortality_xmpl, age_shift_xmpl)),
        reps = 5, batch = 1)
measure("prepare_ibnr full",
        quote(prepare_ibnr(large_claims_list, 1989, 2023, exposure, 2014:2023)),
        reps = 10, batch = 5)
measure("get_additive_ibnr_model full",
        quote(get_additive_ibnr_model(large_claims_list, 1989, 2023, exposure, 2014:2023)),
        reps = 10, batch = 50)
measure("round_expected_ibnr_numbers full",
        quote(round_expected_ibnr_numbers(expected_ibnr)),
        reps = 10, batch = 100)
measure("ibnr_transform2dataframe full",
        quote(ibnr_transform2dataframe(rounded_ibnr)),
        reps = 10, batch = 20)
measure("generate_ibnr_pools full",
        quote(generate_ibnr_pools(large_claims_list, 1989, 2023, 2014:2023)),
        reps = 10, batch = 100)
measure("compute_special_claims minimal 3 claims",
        quote(do.call(compute_special_claims, special_args_min)),
        reps = 10, batch = 1)
measure("compute_special_claims full 20 claims",
        quote(do.call(compute_special_claims, special_args_many)),
        reps = 10, batch = 1)
measure("sicr full n=5",
        quote(run_once(full_args, n = 5)),
        reps = 3, batch = 1)
measure("sicr minimal n=1",
        quote(run_once(min_args, n = 1)),
        reps = 7, batch = 1)

# ----- Rprof summary for repeated annuity probability preparation -----
profile_path <- tempfile(fileext = ".out")
invisible(generate_annuity_probabilities(pool_large, mortality_xmpl, age_shift_xmpl))
Rprof(profile_path, interval = 0.01, line.profiling = FALSE)
for (i in seq_len(5)) {
   set.seed(12345)
   invisible(generate_annuity_probabilities(pool_large, mortality_xmpl, age_shift_xmpl))
}
Rprof(NULL)
profile <- summaryRprof(profile_path)
unlink(profile_path)

cat("\nRprof generate_annuity_probabilities x5, top 12 by self time:\n")
by_self <- profile$by.self
by_self <- by_self[order(by_self$self.time, decreasing = TRUE), , drop = FALSE]
print(utils::head(by_self, 12))

# ----- Rprof summary for repeated prepare_ibnr calls -----
profile_path <- tempfile(fileext = ".out")
invisible(prepare_ibnr(large_claims_list, 1989, 2023, exposure, 2014:2023))
Rprof(profile_path, interval = 0.01, line.profiling = FALSE)
for (i in seq_len(100)) {
   set.seed(12345)
   invisible(prepare_ibnr(large_claims_list, 1989, 2023, exposure, 2014:2023))
}
Rprof(NULL)
profile <- summaryRprof(profile_path)
unlink(profile_path)

cat("\nRprof prepare_ibnr x100, top 12 by self time:\n")
by_self <- profile$by.self
by_self <- by_self[order(by_self$self.time, decreasing = TRUE), , drop = FALSE]
print(utils::head(by_self, 12))

# ----- Rprof summary for special claims full 20-claim scenario -----
profile_path <- tempfile(fileext = ".out")
invisible(do.call(compute_special_claims, special_args_many))
Rprof(profile_path, interval = 0.01, line.profiling = FALSE)
for (i in seq_len(5)) {
   set.seed(12345)
   invisible(do.call(compute_special_claims, special_args_many))
}
Rprof(NULL)
profile <- summaryRprof(profile_path)
unlink(profile_path)

cat("\nRprof compute_special_claims full 20 claims x5, top 12 by self time:\n")
by_self <- profile$by.self
by_self <- by_self[order(by_self$self.time, decreasing = TRUE), , drop = FALSE]
print(utils::head(by_self, 12))
