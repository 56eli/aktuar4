args <- commandArgs(trailingOnly = TRUE)
n <- if (length(args) >= 1L) as.integer(args[1]) else 200L

library(sicrcpp)

extended_claims_data <- prepare_data(
   claims_data = minimal_claims_data_xmpl,
   indices = indices_xmpl,
   threshold = 400000,
   first_orig_year = 1989,
   last_orig_year = 2023,
   expected_year_of_growing_large = 3,
   reserve_classes = c(1, 200001, 400001, 700001, 1400001),
   pool_of_annuities = minimal_pool_of_annuities_xmpl)

pools <- generate_pools(
   extended_claims_data = extended_claims_data,
   reserve_classes = c(1, 200001, 400001, 700001, 1400001),
   years_for_pools = 2014:2023,
   start_of_tail = 17,
   end_of_tail = 50,
   lower_outlier_limit = -Inf,
   upper_outlier_limit = Inf,
   pool_of_annuities = minimal_pool_of_annuities_xmpl)

large_claims_list <- generate_claims_list(
   extended_claims_data = extended_claims_data,
   first_orig_year = 1989,
   last_orig_year = 2023)

history <- generate_history_per_claim(
   data = extended_claims_data,
   column = "Cl_payment_cal",
   first_orig_year = 1989,
   last_orig_year = 2023)

known_args <- list(
   large_claims_list = large_claims_list,
   first_orig_year = 1989,
   last_orig_year = 2023,
   pools = pools,
   indices = indices_xmpl,
   history = history)

reinsurance_args <- c(known_args, list(reinsurance = reinsurance_xmpl))

full_extended_claims_data <- prepare_data(
   claims_data = claims_data_xmpl,
   indices = indices_xmpl,
   threshold = 400000,
   first_orig_year = 1989,
   last_orig_year = 2023,
   expected_year_of_growing_large = 3,
   reserve_classes = c(1, 200001, 400001, 700001, 1400001),
   pool_of_annuities = pool_of_annuities_xmpl)

full_pools <- generate_pools(
   extended_claims_data = full_extended_claims_data,
   reserve_classes = c(1, 200001, 400001, 700001, 1400001),
   years_for_pools = 2014:2023,
   start_of_tail = 17,
   end_of_tail = 50,
   lower_outlier_limit = -Inf,
   upper_outlier_limit = Inf,
   pool_of_annuities = pool_of_annuities_xmpl)

full_large_claims_list <- generate_claims_list(
   extended_claims_data = full_extended_claims_data,
   first_orig_year = 1989,
   last_orig_year = 2023)

full_history <- generate_history_per_claim(
   data = full_extended_claims_data,
   column = "Cl_payment_cal",
   first_orig_year = 1989,
   last_orig_year = 2023)

ibnr_reinsurance_args <- list(
   large_claims_list = full_large_claims_list,
   first_orig_year = 1989,
   last_orig_year = 2023,
   pools = full_pools,
   indices = indices_xmpl,
   history = full_history,
   exposure = exposure_xmpl,
   years_for_ibnr_pools = 2014:2023,
   reinsurance = reinsurance_xmpl)

full_args <- c(ibnr_reinsurance_args, list(
   active_annuities = active_annuities_xmpl,
   age_shift = age_shift_xmpl,
   mortality = mortality_xmpl))

run_case <- function(label, case_args) {
   run_sicr <- function(engine) {
      old <- options(sicr.engine = engine)
      on.exit(options(old), add = TRUE)
      elapsed <- system.time({
         result <- do.call(sicr, c(case_args, list(
            n = n, seed = 12345, progress = FALSE, summary = FALSE)))
      })[["elapsed"]]
      list(result = result, elapsed = elapsed)
   }

   invisible(run_sicr("r"))
   invisible(run_sicr("cpp"))

   r_times <- numeric(3)
   cpp_times <- numeric(3)
   r_result <- NULL
   cpp_result <- NULL
   for (i in 1:3) {
      r_run <- run_sicr("r")
      r_result <- r_run$result
      r_times[i] <- r_run$elapsed
      cpp_run <- run_sicr("cpp")
      cpp_result <- cpp_run$result
      cpp_times[i] <- cpp_run$elapsed
   }

   r_ms <- median(r_times) * 1000 / n
   cpp_ms <- median(cpp_times) * 1000 / n
   speedup <- r_ms / cpp_ms
   abs_diff <- abs(cpp_result - r_result)
   rel_diff <- abs_diff / pmax(abs(r_result), .Machine$double.eps)
   max_rel_diff <- max(rel_diff, na.rm = TRUE)

   cat(sprintf("\n%s (n = %d realisations)\n", label, n))
   cat(sprintf("R engine:   %.3f ms/realisation (median of 3)\n", r_ms))
   cat(sprintf("C++ engine: %.3f ms/realisation (median of 3)\n", cpp_ms))
   cat(sprintf("Speed-up:   %.2fx\n", speedup))
   cat(sprintf("Max relative difference: %.3e\n", max_rel_diff))
}

run_case("Known claims", known_args)
run_case("Known claims + XL reinsurance", reinsurance_args)
run_case("IBNR + XL reinsurance", ibnr_reinsurance_args)
run_case("Full (annuities + IBNR + XL reinsurance)", full_args)
