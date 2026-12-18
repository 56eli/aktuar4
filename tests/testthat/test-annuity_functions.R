# tests for generate_annuity_payments
test_that("generate_annuity_payments works in standard case", {
   result <- generate_annuity_payments(annuities = minimal_active_annuities_xmpl,
                                        last_orig_year = 2023,
                                        indices = indices_xmpl)
   expect_equal(result[1,1:10],
                rep(12168.21,10),
                tolerance = 1e-3)
})

test_that("generate_annuity_payments works with indexation", {
   result <- generate_annuity_payments(annuities = minimal_active_annuities_xmpl,
                                       last_orig_year = 2025,
                                       indices = indices_xmpl)
   expect_equal(result[1,1:10],
                rep(12168.21,10) * 1.03^2,
                tolerance = 1e-3)
})

test_that("generate_annuity_payments works with only one annuity", {
   result <- generate_annuity_payments(annuities = minimal_active_annuities_xmpl[1,],
                                       last_orig_year = 2023,
                                       indices = indices_xmpl)
   expect_equal(result[,1:10],
                rep(12168.21, 10),
                tolerance = 1e-3)
   expect_equal(dim(result), c(1, 130))
})

test_that("generate_annuity_payments works with start and end years", {
   annuity <- minimal_active_annuities_xmpl[1,]
   annuity$Annuity_start <- 2027
   annuity$Annuity_end <- 2029
   result <- generate_annuity_payments(annuities = annuity,
                                       last_orig_year = 2023,
                                       indices = indices_xmpl)
   expect_equal(result[,1:10],
                c(rep(0, 3), rep(12168.21, 3), rep(0, 4)),
                tolerance = 1e-3)
})


test_that("generate_annuity_payments applies dynamic properly", {
   # Annuity starts in next year
   annuities <- minimal_active_annuities_xmpl[1,]
   annuities$Dynamic <- 0.05
   annuities$Annuity_start <- 2024
   result <- generate_annuity_payments(annuities = annuities,
                                       last_orig_year = 2023,
                                       indices = indices_xmpl)
   expect_equal(result[,1:3],
                12168.21 * 1.05^(0:2),
                tolerance = 1e-3)

   # Annuity starts in four years
   annuities <- minimal_active_annuities_xmpl[1,]
   annuities$Dynamic <- 0.05
   annuities$Annuity_start <- 2027
   result <- generate_annuity_payments(annuities = annuities,
                                       last_orig_year = 2023,
                                       indices = indices_xmpl)
   expect_equal(result[,1:6],
                c(rep(0, 3), 12168.21 * 1.05^(0:2)),
                tolerance = 1e-3)

   # Annuity has started four years ago
   annuities <- minimal_active_annuities_xmpl[1,]
   annuities$Dynamic <- 0.05
   annuities$Annuity_start <- 2019
   result <- generate_annuity_payments(annuities = annuities,
                                       last_orig_year = 2023,
                                       indices = indices_xmpl)
   expect_equal(result[,1:3],
                12168.21 * 1.05^(5:7),
                tolerance = 1e-3)
})


# tests for generate_annuity_probabilities
test_that("generate_annuity_probabilities works in standard case", {
   annuity <- minimal_active_annuities_xmpl[1,]
   annuity$Birth_year <- 1946 # age shift is 0 here
   result <- generate_annuity_probabilities(annuity, mortality_xmpl, age_shift_xmpl)
   expect_equal(result[1, 2], 0.2568458, tolerance = 1e-5)
})

test_that("generate_annuity_probabilities works with age shift", {
   annuity <- minimal_active_annuities_xmpl[1,]
   annuity$Birth_year <- 1956 # age shift is -2 here
   annuity$Calendar_year <- 2033 # Birth_year and Calendar_year are shifted by 10 years so that age stays the same
   result <- generate_annuity_probabilities(annuity, mortality_xmpl, age_shift_xmpl)
   expect_equal(result[1, 2], 0.2501875, tolerance = 1e-5)
})

test_that("dimensions of generate_annuity_probabilities works are correct", {
   annuity <- minimal_active_annuities_xmpl
   result <- generate_annuity_probabilities(annuity, mortality_xmpl, age_shift_xmpl)
   expect_equal(dim(result), c(3, 130), tolerance = 1e-5)

   # only one annuity
   annuity <- minimal_active_annuities_xmpl[1,]
   result <- generate_annuity_probabilities(annuity, mortality_xmpl, age_shift_xmpl)
   expect_equal(dim(result), c(1, 130), tolerance = 1e-5)
})


# tests for roll_out_annuity
test_that("roll_out_annuity works", {
   # deterministic
   annuity <- minimal_active_annuities_xmpl
   payments <- generate_annuity_payments(annuity, 2023, indices_xmpl)
   probs <- generate_annuity_probabilities(annuity, mortality_xmpl, age_shift_xmpl)
   result <- roll_out_annuity(payments, probs, stop.at = "end_of_probs")
   expect_equal(dim(result), c(3, 130), tolerance = 1e-5)

   # only one annuity
   annuity <- minimal_active_annuities_xmpl[1,]
   payments <- generate_annuity_payments(annuity, 2023, indices_xmpl)
   probs <- generate_annuity_probabilities(annuity, mortality_xmpl, age_shift_xmpl)
   result <- roll_out_annuity(payments, probs, stop.at = "end_of_probs")
   expect_equal(result, payments*(1 - probs))
   expect_equal(dim(result), c(1, 130), tolerance = 1e-5)

   set.seed(1234)
   result1 <- roll_out_annuity(payments, probs)
   set.seed(123)
   result2 <- roll_out_annuity(payments, probs)
   expect_false(sum(result1) == sum(result2))
})



test_that("generate_annuities_prediction preserves grouping and padding", {
   annuities <- data.frame(Claim_id = c("A", "A", "B", "B", "C"),
                           Origin_year = c(1990, 2000, 2000, 2000, 1980))
   rolled_out <- matrix(seq_len(5 * 130), nrow = 5, ncol = 130)
   prediction <- generate_annuities_prediction(annuities, rolled_out, 1989, 2023)
   expect_identical(golden_hash(prediction), "158826f6b46b0569c5383cd99da7498d")
   expect_equal(dim(prediction), c(35, 250))
   expect_true(all(prediction[, 131:250] == 0))

   annuities_na <- annuities
   annuities_na$Claim_id[1] <- NA
   expect_identical(
      golden_hash(generate_annuities_prediction(annuities_na, rolled_out, 1989, 2023)),
      "59e11b952e99f60c924755e756207414")

   empty <- generate_annuities_prediction(annuities[0, , drop = FALSE],
                                          rolled_out[0, , drop = FALSE], 1989, 2023)
   expect_identical(golden_hash(empty), "59e11b952e99f60c924755e756207414")
})


test_that("generate_annuity_payments matches edge-case golden outputs", {
   base_annuity <- minimal_active_annuities_xmpl[1, ]
   edge_pay <- base_annuity[rep(1, 7), , drop = FALSE]
   edge_pay$Annuity_id <- 1:7
   edge_pay$Calendar_year <- c(2023, 2023, 2020, 2023, 2023, 2023, 2025)
   edge_pay$Entering_year <- c(2009, 2009, 2023, 2009, 2009, 2009, 2009)
   edge_pay$Annuity_start <- c(2009, 2024, 2023, 2027, 2019, 2024, 2009)
   edge_pay$Annuity_end <- c(0, 0, 0, 2029, 0, 0, 2010)
   edge_pay$Annual_payment <- c(12168.2137737914, 500, 700, 12168.2137737914,
                                12168.2137737914, 12168.2137737914, 900)
   edge_pay$Dynamic <- c(0, 0.05, 0, 0, 0.05, 0, 0.02)
   expect_identical(golden_hash(generate_annuity_payments(edge_pay, last_orig_year = 2023,
                                                          indices = indices_xmpl)),
                    "3a7e67f7e4d7df2b245f5d8774ffbefc")

   nonfinite_pay <- base_annuity[rep(1, 4), , drop = FALSE]
   nonfinite_pay$Annuity_id <- 1:4
   nonfinite_pay$Annual_payment <- c(NA_real_, Inf, 100, 100)
   nonfinite_pay$Dynamic <- c(0, 0, NA_real_, Inf)
   expect_identical(golden_hash(generate_annuity_payments(nonfinite_pay, last_orig_year = 2023)),
                    "bc3a938c72d69c1eea47293b72665484")

   edge_future <- base_annuity[rep(1, 4), , drop = FALSE]
   edge_future$Annuity_id <- 1:4
   edge_future$Calendar_year <- c(2020, 2023, 2018, 2023)
   edge_future$Entering_year <- c(2023, 2023, 2009, 2009)
   edge_future$Annuity_start <- c(2025, 2024, 2009, 2027)
   edge_future$Annuity_end <- c(0, 0, 0, 2030)
   edge_future$Annual_payment <- c(1000, 500, 800, 900)
   edge_future$Dynamic <- c(0.03, 0, 0.02, 0.05)
   expect_identical(golden_hash(generate_annuity_payments(edge_future, last_orig_year = 2025,
                                                          indices = indices_xmpl,
                                                          future_annuities = TRUE)),
                    "83812aca276493a3ade08dbddfec2cc8")

   expect_null(generate_annuity_payments(minimal_active_annuities_xmpl[0, ], 2023))
})


test_that("generate_annuity_probabilities matches edge-case golden outputs and warnings", {
   expect_identical(golden_hash(generate_annuity_probabilities(pool_of_annuities_xmpl[1:5, ],
                                                               mortality_xmpl,
                                                               age_shift_xmpl)),
                    "e6fa2afa0d3ce26f0198abd0bf3d6a65")

   annuity <- minimal_active_annuities_xmpl[1, ]
   annuity_low <- annuity
   annuity_low$Birth_year <- 1800
   expect_warning(low_result <- generate_annuity_probabilities(annuity_low, mortality_xmpl, age_shift_xmpl),
                  "birth_year is smaller than every Birth_year in age_shift")
   expect_identical(golden_hash(low_result), "d63cecd05af2285fb946b2c7dd197f18")

   annuity_high <- annuity
   annuity_high$Birth_year <- 2100
   expect_warning(high_result <- generate_annuity_probabilities(annuity_high, mortality_xmpl, age_shift_xmpl),
                  "birth_year is greater than every Birth_year in age_shift")
   expect_identical(golden_hash(high_result), "d35f3ba3f604240cee190cef81645474")

   warning_messages <- character()
   extended_result <- withCallingHandlers(
      generate_annuity_probabilities(annuity, mortality_xmpl[mortality_xmpl$Age >= 5, ], age_shift_xmpl),
      warning = function(w) {
         warning_messages <<- c(warning_messages, conditionMessage(w))
         invokeRestart("muffleWarning")
      })
   expect_identical(warning_messages, c(
      "The minimal age shift in age_shift for gender m is -4 but the minimal age with a probability in the dataframe 'mortality' is 5. This probability will be used for ages lower than 5.",
      "The minimal age shift in age_shift for gender f is -4 but the minimal age with a probability in the dataframe 'mortality' is 5. This probability will be used for ages lower than 5."))
   expect_identical(golden_hash(extended_result), "355f6e04c8966b8b7a565bcf5bf038b5")

   annuity_w <- annuity
   annuity_w$Gender <- "w"
   expect_identical(golden_hash(generate_annuity_probabilities(annuity_w, mortality_xmpl, age_shift_xmpl)),
                    "8a6e31c92b4c4c682c9669ba7d7a7042")

   annuity_old <- annuity
   annuity_old$Calendar_year <- 3000
   old_result <- suppressWarnings(generate_annuity_probabilities(annuity_old, mortality_xmpl, age_shift_xmpl))
   expect_identical(golden_hash(old_result), "d63cecd05af2285fb946b2c7dd197f18")

   multiple_boundary <- minimal_active_annuities_xmpl
   multiple_boundary$Birth_year <- c(1800, 2100, 1946)
   boundary_messages <- character()
   multiple_result <- withCallingHandlers(
      generate_annuity_probabilities(multiple_boundary, mortality_xmpl, age_shift_xmpl),
      warning = function(w) {
         boundary_messages <<- c(boundary_messages, conditionMessage(w))
         invokeRestart("muffleWarning")
      })
   expect_identical(boundary_messages, c(
      "birth_year is smaller than every Birth_year in age_shift and is set to the minimum Birth_year",
      "birth_year is greater than every Birth_year in age_shift and is set to the maximum Birth_year"))
   expect_identical(golden_hash(multiple_result), "7dcda26c00751d519b9103a6fcfd02b5")
})
