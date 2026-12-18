test_that("cl_factor works", {
   mat <- matrix(c(1000, 800, 1200, 1200, 900, 1200, 1300, 900, 1200), 3)
   expect_equal(cl_factor(mat, 1), 1.1667, tolerance = 1e-3)
   expect_equal(cl_factor(mat, 1, 5), 1.1667, tolerance = 1e-3)
   expect_equal(cl_factor(mat, 1, 1), 1.125, tolerance = 1e-3)
   expect_equal(cl_factor(mat, 2), 1.0833, tolerance = 1e-3)
   expect_warning(cl_factor(mat, 3), "no data available for this dev_year, development factor is set to 1")
   })


test_that("generate_pattern works", {
   mat <- matrix(c(1000, 800, 1200, 1200, 900, 1200, 1300, 900, 1200), 3)
   expect_equal(generate_pattern(mat), c(1.1667, 1.0833), tolerance = 1e-3)
   expect_equal(generate_pattern(triangle = matrix(c(1000, 800, 1200, 1200, 900, 1350, 1300, 950, 1400), 3),
                                 volume = 1,
                                 external_pattern = c(1.2, 1.1, 1.05, 1.01),
                                 int2ext_transition = 3),
                c(1.125, 1.0833, 1.05, 1.01), tolerance = 1e-3)

})


test_that("fill_up_triangle works", {
   mat <- matrix(c(1000, 800, 1200, 1200, 900, 1200, 1300, 900, 1200), 3)
   pattern <- c(1.2, 1.1, 1.05, 1.01)
   expect_equal(sum(fill_up_triangle(mat)), 10291.67, tolerance = 1e-1)
   expect_equal(sum(fill_up_triangle(mat, pattern)), 18590.08, tolerance = 1e-1)
})


test_that("result2best_estimate works", {
   paid <- matrix(c(1000, 800, 1200, 1200, 900, 1200, 1300, 900, 1200), 3)
   ultimate <- c(1300, 975, 1516.667)
   filled_triangle <- matrix(c(1000, 800, 1200, 1200, 900, 1400, 1300, 975, 1516.667), 3)
   expect_equal(result2best_estimate(ultimate, paid), c(0, 75, 316.667), tolerance = 1e-1)
   expect_equal(result2best_estimate(filled_triangle, paid), c(0, 75, 316.667), tolerance = 1e-1)
})


test_that("merge_results works", {
   pai <- c(100, 200, 300)
   filled_paid <- matrix(c(70, 150, 220, 90, 180, 270, 100, 200, 300), 3)
   inc <- c(110, 190, 290)
   expect_equal(merge_results(pai, inc, 1, 1), c(105, 195, 295))
   expect_equal(merge_results(pai, inc, c(2,1,0), 1), c(103.333, 195, 290), tolerance = 1e-1)
   expect_equal(merge_results(filled_paid, inc, c(2,1,0), 1), c(103.333, 195, 290), tolerance = 1e-1)
   expect_error(merge_results(pai, inc[1:2], 1, 1), "same number of rows")
   expect_error(merge_results(pai, inc, c(2, 1), 1), "length 1 or number")
   expect_error(merge_results(pai, inc, 1, c(2,1)), "length 1 or number")
})


test_that("compute_small_claims matches the 1.1.1 baseline golden result", {
   first_orig_year <- 2010
   last_orig_year <- 2012
   all_claims_paid <- matrix(c(1000, 800, 1200,
                               200, 100, 0,
                               100, 0, 0), nrow = 3, byrow = TRUE,
                             dimnames = list(as.character(2010:2012),
                                             as.character(2010:2012)))
   all_claims_reserved <- matrix(c(0, 50, 100,
                                   0, 20, 50,
                                   0, 0, 10), nrow = 3, byrow = TRUE,
                                 dimnames = dimnames(all_claims_paid))
   z <- matrix(0, 3, 3, dimnames = dimnames(all_claims_paid))
   indices <- data.frame(Calendar_year = 2000:2030,
                         Index_gross = 0, Index_re = 0, Transition_factor = 1)
   attr(indices, "index_year") <- 2010
   large_claims_list <- data.frame(Claim_id = character(0))
   special_claims <- data.frame(Claim_id = character(0))
   large_claims_results <- list(large_claims_payments = z,
                                large_claims_reserved = z,
                                large_known_annuities_payments = z,
                                large_annuities_reserved = z)
   special_claims_results <- list(special_claims_payments = z,
                                  special_claims_reserved = z,
                                  special_annuities_payments = z,
                                  special_annuities_reserved = z)
   reinsurance <- data.frame(Origin_year = 2010:2012,
                             Quota_share = c(0, 0, 0))

   result <- compute_small_claims(first_orig_year = first_orig_year,
                                  last_orig_year = last_orig_year,
                                  indices = indices,
                                  all_claims_paid = all_claims_paid,
                                  all_claims_reserved = all_claims_reserved,
                                  large_claims_list = large_claims_list,
                                  large_claims_results = large_claims_results,
                                  special_claims = special_claims,
                                  special_claims_results = special_claims_results,
                                  reinsurance = reinsurance)

   expect_identical(golden_hash(result), "2d2af3d739e18b71e79e7bc6af0af92f")
   expect_equal(result$small_claims_payments["2011", "2013"], 243.24324, tolerance = 1e-5)
   expect_equal(result$small_claims_payments["2012", "2013"], 68.44327, tolerance = 1e-5)
})


test_that("small claims future annuities parameters match baseline golden outputs", {
   small_pool <- data.frame(
      Claim_id = c("Small1", "Small1", "Small2"),
      Annuity_id = c("S1-A", "S1-B", "S2-A"),
      Origin_year = c(2010, 2010, 2011),
      Calendar_year = c(2010, 2011, 2011),
      Entering_year = c(2010, 2011, 2011),
      Annuity_start = c(2010, 2011, 2011),
      Annuity_end = c(0, 0, 0),
      Birth_year = c(1940, 1950, 1960),
      Gender = c("m", "f", "m"),
      Annual_payment = c(1000, 500, 800),
      Dynamic = c(0, 0.02, 0))
   small_pool_dup <- rbind(small_pool, small_pool[c(1, 2), ])
   small_claims_reserved <- matrix(
      c(1000, 200, 0,
        500, 100, 0,
        400, 300, 50), nrow = 3, byrow = TRUE,
      dimnames = list(as.character(2010:2012), as.character(2010:2012)))
   indices <- data.frame(Calendar_year = 2000:2030, Index_gross = 0.01,
                         Index_re = 0,
                         Transition_factor = 1.01^(2000:2030 - 2010))
   attr(indices, "index_year") <- 2010
   no_claims <- data.frame(Claim_id = character(0))

   params <- generate_small_claims_annuities_parameters(
      pool_of_annuities = small_pool_dup,
      large_claims_list = no_claims,
      special_claims = no_claims,
      indices = indices,
      small_claims_reserved = small_claims_reserved,
      age_shift = age_shift_xmpl,
      mortality = mortality_xmpl)
   expect_identical(golden_hash(params), "b64952981fa314e2a45612fc45d9af8d")
   future <- generate_small_claims_future_annuities(
      small_claims_annuities_parameters_list = params,
      small_claims_reserved = small_claims_reserved,
      indices = indices)
   expect_identical(golden_hash(future), "5799cd845319d8e691e624c47df09d2f")
   expect_true(sum(future) > 0)

   params_none <- generate_small_claims_annuities_parameters(
      pool_of_annuities = small_pool[0, ],
      large_claims_list = no_claims,
      special_claims = no_claims,
      indices = indices,
      small_claims_reserved = small_claims_reserved,
      age_shift = age_shift_xmpl,
      mortality = mortality_xmpl)
   expect_identical(golden_hash(params_none), "92fd94dbaf96968eae0f4b3fb271970b")

   bad_indices <- indices[indices$Calendar_year <= 2012, ]
   expect_error(
      generate_small_claims_future_annuities(params, small_claims_reserved, bad_indices),
      "must appear in indices")
})


test_that("rollout_best_estimate matches baseline golden outputs and branches", {
   expect_identical(
      golden_hash(rollout_best_estimate(1000, c(1.7, 1.3, 1.1, 1.05, 1, 1), 3)),
      "5a7f51d012f77fc6e50b5b5af0f2055c")
   expect_identical(
      golden_hash(rollout_best_estimate(c(100, 400, 1000),
                                        c(1.7, 1.3, 1.05, 1, 1), c(1, 2, 3))),
      "e98294fba20bf33ffe5af34e4f0802ee")
   expect_identical(
      golden_hash(rollout_best_estimate(c(NA, Inf, 100),
                                        c(1.7, 1.3, 1.05, 1, 1), c(1, 2, 3))),
      "862f3a5cbbbd8c43b39cf3b2eb4fb014")
   expect_identical(
      golden_hash(rollout_best_estimate(numeric(0), c(1.7, 1.3), numeric(0))),
      "8df7792b440238dc09782e6737bd0bc4")
   expect_identical(
      golden_hash(rollout_best_estimate(100, c(1.7, 1.3), 5)),
      "2ccb4c7a6489ca9cdb06b97fe8dec99c")

   warns <- capture_warnings(
      warned <- rollout_best_estimate(c(100, 400), c(1.7, 1.3, 1.05), c(0, 1.5)))
   expect_length(warns, 2)
   expect_true(all(grepl("dev_year must be positive integer", warns)))
   expect_identical(golden_hash(warned), "ae40cecb5d1b897ed7fd53e703345683")
   expect_silent(rollout_best_estimate(100, c(1.7, 1.3), 5))
})
