minimal_extended_claims_data <- prepare_data(
   claims_data = minimal_claims_data_xmpl,
   indices = indices_xmpl,
   threshold = 400000,
   first_orig_year = 1989,
   last_orig_year = 2023,
   expected_year_of_growing_large = 3,
   reserve_classes = c(1, 200001, 400001, 700001, 1400001),
   pool_of_annuities = minimal_pool_of_annuities_xmpl)

minimal_pools <- generate_pools(
   extended_claims_data = minimal_extended_claims_data,
   reserve_classes = c(1, 200001, 400001, 700001, 1400001),
   years_for_pools = 2014:2023,
   start_of_tail = 17,
   end_of_tail = 50,
   lower_outlier_limit = -Inf,
   upper_outlier_limit = Inf,
   pool_of_annuities = minimal_pool_of_annuities_xmpl)

minimal_large_claims_list <- generate_claims_list(
   extended_claims_data = minimal_extended_claims_data,
   first_orig_year = 1989,
   last_orig_year = 2023)

minimal_history <- generate_history_per_claim(
   data = minimal_extended_claims_data,
   column = "Cl_payment_cal",
   first_orig_year = 1989,
   last_orig_year = 2023)

extended_claims_data <- prepare_data(
   claims_data = claims_data_xmpl,
   indices = indices_xmpl,
   threshold = 400000,
   first_orig_year = 1989,
   last_orig_year = 2023,
   expected_year_of_growing_large = 3,
   reserve_classes = c(1, 200001, 400001, 700001, 1400001),
   pool_of_annuities = pool_of_annuities_xmpl)

pools <- generate_pools(
   extended_claims_data = extended_claims_data,
   reserve_classes = c(1, 200001, 400001, 700001, 1400001),
   years_for_pools = 2014:2023,
   start_of_tail = 17,
   end_of_tail = 50,
   lower_outlier_limit = -Inf,
   upper_outlier_limit = Inf,
   pool_of_annuities = pool_of_annuities_xmpl)

large_claims_list <- generate_claims_list(
   extended_claims_data = extended_claims_data,
   first_orig_year = 1989,
   last_orig_year = 2023)

history <- generate_history_per_claim(
   data = extended_claims_data,
   column = "Cl_payment_cal",
   first_orig_year = 1989,
   last_orig_year = 2023)

run_engine <- function(engine, args, n, seed) {
   old <- options(sicr.engine = engine)
   on.exit(options(old), add = TRUE)
   set.seed(999)
   result <- do.call(sicr, c(args, list(
      n = n, seed = seed, progress = FALSE, summary = FALSE)))
   list(result = result, seed = .Random.seed)
}

minimal_args <- list(
   large_claims_list = minimal_large_claims_list,
   first_orig_year = 1989,
   last_orig_year = 2023,
   pools = minimal_pools,
   indices = indices_xmpl,
   history = minimal_history)

full_min_args <- list(
   large_claims_list = large_claims_list,
   first_orig_year = 1989,
   last_orig_year = 2023,
   pools = pools,
   indices = indices_xmpl,
   history = history)

# The full example generates expected IBNR claims unless restricted; keep only
# claims with no future IBNR so the full data reaches the stage-1 envelope.
no_ibnr_idx <- which(large_claims_list$Dev_year_of_growing_large == 1)
full_envelope_args <- list(
   large_claims_list = large_claims_list[no_ibnr_idx, , drop = FALSE],
   first_orig_year = 1989,
   last_orig_year = 2023,
   pools = pools,
   indices = indices_xmpl,
   history = history[no_ibnr_idx, , drop = FALSE])

full_args <- c(full_min_args, list(
   exposure = exposure_xmpl,
   years_for_ibnr_pools = 2014:2023,
   active_annuities = active_annuities_xmpl,
   age_shift = age_shift_xmpl,
   mortality = mortality_xmpl,
   reinsurance = reinsurance_xmpl))

test_that("cpp engine matches R engine for minimal known claims", {
   for (seed in c(12345, 42)) {
      for (n in c(1, 7)) {
         r <- run_engine("r", minimal_args, n = n, seed = seed)
         cpp <- run_engine("cpp", minimal_args, n = n, seed = seed)
         expect_equal(cpp$result, r$result, tolerance = 1e-12)
         expect_identical(dimnames(cpp$result), dimnames(r$result))
         expect_identical(attr(cpp$result, "ibnr_list"),
                          attr(r$result, "ibnr_list"))
         expect_identical(names(attributes(cpp$result)),
                          names(attributes(r$result)))
         expect_identical(cpp$seed, r$seed)
      }
   }
})

test_that("cpp engine matches R engine for full example data in envelope", {
   for (seed in c(12345, 42)) {
      r <- run_engine("r", full_envelope_args, n = 5, seed = seed)
      cpp <- run_engine("cpp", full_envelope_args, n = 5, seed = seed)
      expect_equal(cpp$result, r$result, tolerance = 1e-12)
      expect_identical(dimnames(cpp$result), dimnames(r$result))
      expect_identical(names(attributes(cpp$result)),
                       names(attributes(r$result)))
      expect_identical(cpp$seed, r$seed)
   }
})

test_that("outside the stage-1 envelope cpp setting falls back identically", {
   r <- run_engine("r", full_args, n = 2, seed = 12345)
   cpp <- run_engine("cpp", full_args, n = 2, seed = 12345)
   expect_identical(cpp, r)
})

test_that("cpp engine counter records only envelope dispatches", {
   stats_env <- getFromNamespace(".sicr_engine_stats", "sicr")
   stats_env$cpp <- 0L
   run_engine("cpp", full_envelope_args, n = 1, seed = 12345)
   expect_identical(stats_env$cpp, 1L)

   stats_env$cpp <- 0L
   run_engine("cpp", full_args, n = 1, seed = 12345)
   expect_identical(stats_env$cpp, 0L)
})
