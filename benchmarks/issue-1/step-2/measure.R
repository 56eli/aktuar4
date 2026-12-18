# Measurement harness for issue #1, roadmap item 2 ("Daten- und Kleinschadenpfad").
# This is a verification tool, not part of the package API.
#
# Usage:
#   R_LIBS_USER=<installed-sicr-lib>:/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-1/step-2/measure.R --label=baseline
#
# The script measures the changed data-preparation, pool, triangle, small-claims
# and annuity-rollout functions with fixed seed 12345 and a warm-up call, then
# profiles a combined data/small-claims workflow with Rprof(interval = 0.01).
# Use a fresh library for the baseline commit and for the changed branch.

args <- commandArgs(trailingOnly = TRUE)
label <- "unlabelled"
for (arg in args) {
   if (grepl("^--label=", arg)) label <- sub("^--label=", "", arg)
}

suppressPackageStartupMessages(library(sicr))
pools2matrix <- sicr:::pools2matrix
rollout_best_estimate <- sicr:::rollout_best_estimate

cat("label:", label, "\n")
cat("R:", R.version.string, "\n")
cat("sicr:", as.character(utils::packageVersion("sicr")), "\n\n")

reserve_classes <- c(1, 200001, 400001, 700001, 1400001)

# ----- shared inputs (built once, outside the timed calls) -----
prepare_full <- function() {
   prepare_data(claims_data = claims_data_xmpl,
                indices = indices_xmpl,
                threshold = 400000,
                first_orig_year = 1989,
                last_orig_year = 2023,
                expected_year_of_growing_large = 3,
                reserve_classes = reserve_classes,
                pool_of_annuities = pool_of_annuities_xmpl)
}
extended_claims_data <- prepare_full()
reduced <- reduce_data(claims_data_xmpl, indices_xmpl, 400000)
missing <- add_missing_years(reduced, 2023)
columns <- add_columns(missing)
indexed <- add_indexed_columns(columns, indices_xmpl)
pools <- generate_pools(extended_claims_data = extended_claims_data,
                        reserve_classes = reserve_classes,
                        years_for_pools = 2014:2023,
                        start_of_tail = 17,
                        end_of_tail = 50,
                        lower_outlier_limit = -Inf,
                        upper_outlier_limit = Inf,
                        pool_of_annuities = pool_of_annuities_xmpl)
large_claims_list <- generate_claims_list(extended_claims_data = extended_claims_data,
                                          first_orig_year = 1989,
                                          last_orig_year = 2023)
special_claims <- data.frame(Claim_id = c("Claim#43", "Claim#44", "Claim#68"),
                             Reserve2BE_percentage = c(0.8, 0.5, 1.2),
                             Rollout_type = c("linear", "constant", "external"),
                             Pattern_id = c(1, 1, 3))
external_patterns <- list(c(0.5, 0.3, 0.2), c(1), c(0.7, 0.3))
special_result <- compute_special_claims(special_claims = special_claims,
                                         extended_claims_data = extended_claims_data,
                                         first_orig_year = 1989,
                                         last_orig_year = 2023,
                                         end_of_tail = 50,
                                         external_patterns = external_patterns)
small_claims_reserved <- all_claims_reserved_xmpl -
   generate_triangle(extended_claims_data[extended_claims_data$Claim_id %in% special_claims$Claim_id, ],
                     "Cl_reserve", 1989, 2023) -
   special_result$special_claims_reserved
small_claims_parameters <- generate_small_claims_annuities_parameters(
   pool_of_annuities = pool_of_annuities_xmpl,
   large_claims_list = large_claims_list,
   special_claims = special_claims,
   indices = indices_xmpl,
   small_claims_reserved = small_claims_reserved,
   age_shift = age_shift_xmpl,
   mortality = mortality_xmpl)
payments <- generate_annuity_payments(active_annuities_xmpl, 2023, indices_xmpl)
probabilities <- generate_annuity_probabilities(active_annuities_xmpl, mortality_xmpl, age_shift_xmpl)
set.seed(7)
rolled_out <- roll_out_annuity(payments, probabilities, stop.at = "random_death_year")
rollout_best <- rep(1000, 208)
rollout_pattern <- c(1.7, 1.3, 1.1, 1.05, 1, 1)
rollout_dev_year <- rep(3, 208)

measure <- function(name, expr, reps) {
   eval(expr) # warm-up against JIT/cold-start effects; not timed
   times <- numeric(reps)
   for (i in seq_len(reps)) {
      set.seed(12345)
      times[i] <- system.time(eval(expr))[["elapsed"]]
   }
   cat(sprintf("%-30s reps=%-3d median=%.4f min=%.4f times=%s\n",
               name, reps, stats::median(times), min(times),
               paste(sprintf("%.4f", times), collapse = ",")))
   invisible(times)
}

cat("timings (seconds, elapsed; fixed seed 12345, warm-up before timing):\n")
measure("prepare_data (full)", quote(prepare_full()), reps = 9)
measure("add_missing_years", quote(add_missing_years(reduced, 2023)), reps = 15)
measure("add_columns", quote(add_columns(missing)), reps = 15)
measure("add_indexed_columns",
        quote(add_indexed_columns(columns, indices_xmpl)), reps = 15)
measure("generate_pools",
        quote(generate_pools(extended_claims_data = extended_claims_data,
                             reserve_classes = reserve_classes,
                             years_for_pools = 2014:2023,
                             start_of_tail = 17,
                             end_of_tail = 50,
                             lower_outlier_limit = -Inf,
                             upper_outlier_limit = Inf,
                             pool_of_annuities = pool_of_annuities_xmpl)),
        reps = 15)
measure("pools2dataframe", quote(pools2dataframe(pools)), reps = 15)
measure("pools2matrix", quote(pools2matrix(pools)), reps = 15)
measure("generate_triangle",
        quote(generate_triangle(extended_claims_data, "Cl_payment_cal", 1989, 2023)),
        reps = 15)
measure("generate_history_per_claim",
        quote(generate_history_per_claim(extended_claims_data, "Cl_payment_cal", 1989, 2023)),
        reps = 15)
measure("small_claims_parameters",
        quote(generate_small_claims_annuities_parameters(
           pool_of_annuities = pool_of_annuities_xmpl,
           large_claims_list = large_claims_list,
           special_claims = special_claims,
           indices = indices_xmpl,
           small_claims_reserved = small_claims_reserved,
           age_shift = age_shift_xmpl,
           mortality = mortality_xmpl)),
        reps = 15)
measure("small_claims_future",
        quote(generate_small_claims_future_annuities(
           small_claims_parameters, small_claims_reserved, indices_xmpl)),
        reps = 25)
measure("rollout_best_estimate (208)",
        quote(rollout_best_estimate(rollout_best, rollout_pattern, rollout_dev_year)),
        reps = 25)
measure("annuities_prediction",
        quote(generate_annuities_prediction(active_annuities_xmpl, rolled_out, 1989, 2023)),
        reps = 25)

# ----- Rprof summary for the combined data / small-claims workflow -----
workflow <- function() {
   set.seed(12345)
   ec <- prepare_full()
   p <- generate_pools(extended_claims_data = ec,
                       reserve_classes = reserve_classes,
                       years_for_pools = 2014:2023,
                       start_of_tail = 17,
                       end_of_tail = 50,
                       lower_outlier_limit = -Inf,
                       upper_outlier_limit = Inf,
                       pool_of_annuities = pool_of_annuities_xmpl)
   invisible(generate_triangle(ec, "Cl_payment_cal", 1989, 2023))
   invisible(generate_history_per_claim(ec, "Cl_payment_cal", 1989, 2023))
   invisible(pools2dataframe(p))
   invisible(pools2matrix(p))
   sp <- generate_small_claims_annuities_parameters(
      pool_of_annuities = pool_of_annuities_xmpl,
      large_claims_list = large_claims_list,
      special_claims = special_claims,
      indices = indices_xmpl,
      small_claims_reserved = small_claims_reserved,
      age_shift = age_shift_xmpl,
      mortality = mortality_xmpl)
   invisible(generate_small_claims_future_annuities(sp, small_claims_reserved, indices_xmpl))
   invisible(generate_annuities_prediction(active_annuities_xmpl, rolled_out, 1989, 2023))
   invisible(rollout_best_estimate(rollout_best, rollout_pattern, rollout_dev_year))
}
invisible(workflow()) # warm-up before profiling
profile_path <- tempfile(fileext = ".out")
Rprof(profile_path, interval = 0.01, line.profiling = FALSE)
for (i in seq_len(10)) workflow()
Rprof(NULL)
profile <- summaryRprof(profile_path)
unlink(profile_path)

cat("\nRprof combined workflow x10, fixed seed, top 12 by self time:\n")
by_self <- profile$by.self
by_self <- by_self[order(by_self$self.time, decreasing = TRUE), , drop = FALSE]
print(utils::head(by_self, 12))
