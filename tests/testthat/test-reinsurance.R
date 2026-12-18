library(dplyr)

### prepare data
# Create large claims list
extended_claims_data <- prepare_data(claims_data = minimal_claims_data_xmpl,
                                     indices = indices_xmpl,
                                     threshold = 400000,
                                     first_orig_year = 1989,
                                     last_orig_year = 2023,
                                     expected_year_of_growing_large = 3,
                                     reserve_classes = c(1, 200001, 400001, 700001, 1400001),
                                     pool_of_annuities = minimal_pool_of_annuities_xmpl)

large_claims_list <- generate_claims_list(extended_claims_data = extended_claims_data,
                                          first_orig_year = 1989,
                                          last_orig_year = 2023)

# generate history
history <- generate_history_per_claim(extended_claims_data, "Cl_payment_cal", 1989, 2023)

# generate future payments with fictive constant payments
# of 1.000.000 for 10 years for claim in row 10
future_payments <- matrix(0, nrow = NROW(history), ncol = 250)
future_payments[10, 1:10] <- 1e6

# output "history"
result_history <- xl_cashflow(future_payments = future_payments,
                              claims_list = large_claims_list,
                              history = history,
                              reinsurance = reinsurance_xmpl,
                              indices = indices_xmpl,
                              output = "history")
# output "future"
result_future <- xl_cashflow(future_payments = future_payments,
                             claims_list = large_claims_list,
                             history = history,
                             reinsurance = reinsurance_xmpl,
                             indices = indices_xmpl,
                             output = "future")

result_total <- xl_cashflow(future_payments = future_payments,
                            claims_list = large_claims_list,
                            history = history,
                            reinsurance = reinsurance_xmpl,
                            indices = indices_xmpl,
                            output = "total")

test_that("dimensions are correct", {
   expect_length(result_history[1,], 2023 - 1989 + 1)
   expect_length(result_future[1,], 250)
   expect_length(result_total[1,], 250 + 2023 - 1989 + 1)
   expect_length(result_total[,1], NROW(large_claims_list))
   })





# simple example to test for correct calculation
future_payments <- rbind(c(rep(5e5, 5), rep(0, 245)))
history <- rbind(rep(1e6, 4))
colnames(history) <- 2020:2023
claims_list <- data.frame(Claim_id = "Test1",
                          Origin_year = 2020,
                          Exit_reserve_class = 1,
                          Dev_year_since_large = 4,
                          Dev_year_of_growing_large = 1,
                          Large_since = 2020,
                          Cl_reserve = 5000000)
reinsurance <- reinsurance_xmpl[reinsurance_xmpl$Origin_year > 2019,]
reinsurance$Margin_type[1] <- "none"
reinsurance$Quota_share[1] <- 0

test_that("calculation is correct for this simple example", {
   expect_equal(sum(xl_cashflow(future_payments = future_payments,
                            claims_list = claims_list,
                            history = history,
                            reinsurance = reinsurance,
                            indices = indices_xmpl,
                            output = "total")[1,1:10]),
                35e5)
})


reinsurance$Margin_type[1] <- "APK"
test_that("calculation is correct for APK", {
   expect_equal(sum(xl_cashflow(future_payments = future_payments,
                                claims_list = claims_list,
                                history = history,
                                reinsurance = reinsurance,
                                indices = indices_xmpl,
                                output = "total")),
                3799380.39)
})

reinsurance$Margin_type[1] <- "SIC"
test_that("calculation is correct for SIC", {
   expect_equal(sum(xl_cashflow(future_payments = future_payments,
                                claims_list = claims_list,
                                history = history,
                                reinsurance = reinsurance,
                                indices = indices_xmpl,
                                output = "total")),
                3562825.1)
})

reinsurance$Margin_type[1] <- "FIC"
test_that("calculation is correct for FIC", {
   expect_equal(sum(xl_cashflow(future_payments = future_payments,
                                claims_list = claims_list,
                                history = history,
                                reinsurance = reinsurance,
                                indices = indices_xmpl,
                                output = "total")),
                4016409.6)
})

# with quota share of 20% and APK
reinsurance$Quota_share[1] <- 0.2
reinsurance$Margin_type[1] <- "APK"
test_that("calculation is correct for quota share of 20% and APK (so then for SIC and FIC)", {
   expect_equal(sum(xl_cashflow(future_payments = future_payments,
                                claims_list = claims_list,
                                history = history,
                                reinsurance = reinsurance,
                                indices = indices_xmpl,
                                output = "total")),
                3571694.1)
})

# history is shortened to see if it works if limit is not entirely used
history[1,1:3] <- 0
test_that("calculation is correct for not entirely used limit", {
   expect_equal(sum(xl_cashflow(future_payments = future_payments,
                                claims_list = claims_list,
                                history = history,
                                reinsurance = reinsurance,
                                indices = indices_xmpl,
                                output = "total")),
                1042865.122)
})

test_that("xl_cashflow fast path matches the 1.1.1 baseline for all output modes", {
   history_golden <- generate_history_per_claim(extended_claims_data, "Cl_payment_cal", 1989, 2023)
   future <- matrix(0, nrow = NROW(history_golden), ncol = 250)
   future[10, 1:10] <- 1e6
   expected <- c(future = "af6b0de957db4383496db4035caa5d51",
                 history = "e27e48e1cfac2ff633d6508b76211d7c",
                 total = "1fa6fa0c92f5615f6004289d603feb9a")
   for (out in names(expected)) {
      result <- xl_cashflow(future, large_claims_list, history_golden,
                            reinsurance_xmpl, indices = indices_xmpl, output = out)
      expect_identical(golden_hash(result), expected[[out]], info = out)
   }

   future_sparse <- matrix(0, nrow = NROW(history_golden), ncol = 250)
   future_sparse[1, 1:5] <- c(1e6, -2e5, 3e5, 0, 1e5)
   future_sparse[3, 1:10] <- 5e5
   future_sparse[2, 7] <- 1e6
   xl_idx <- generate_xl_indices_per_claim(large_claims_list, reinsurance_xmpl,
                                           indices_xmpl, 1989, 2023)
   expected_sparse <- c(future = "334690e19314eea7916d2837951a47ca",
                        history = "e27e48e1cfac2ff633d6508b76211d7c",
                        total = "5183c3c8b501acfdd65cf3c1124e1e28")
   for (out in names(expected_sparse)) {
      result <- xl_cashflow(future_sparse, large_claims_list, history_golden,
                            reinsurance_xmpl, indices = indices_xmpl, output = out)
      expect_identical(golden_hash(result), expected_sparse[[out]], info = out)
      result_idx <- xl_cashflow(future_sparse, large_claims_list, history_golden,
                                reinsurance_xmpl, xl_indices_per_claim = xl_idx,
                                output = out)
      expect_identical(result_idx, result, info = out)
   }

   future_zero <- matrix(0, nrow = NROW(history_golden), ncol = 250)
   expect_identical(
      golden_hash(xl_cashflow(future_zero, large_claims_list, history_golden,
                              reinsurance_xmpl, indices = indices_xmpl, output = "future")),
      "bd2bd5a4130baa6d055dabb7290ea2c2")
   expect_identical(
      golden_hash(xl_cashflow(future_zero, large_claims_list, history_golden,
                              reinsurance_xmpl, indices = indices_xmpl, output = "total")),
      "defdc22b7ad91d14c944a1aa6a826bac")

   history_nz <- history_golden
   history_nz[1, 30:35] <- 1e6
   history_nz[3, 32] <- -2e5
   history_nz[4, 25:28] <- 3e5
   future_nz <- matrix(0, nrow = NROW(history_nz), ncol = 250)
   future_nz[2, 1:6] <- c(5e5, 2e5, 0, 1e5, 0, 4e5)
   future_nz[4, 3:12] <- 3e5
   expected_nz <- c(future = "bd2bd5a4130baa6d055dabb7290ea2c2",
                    history = "0703850e189e2c7b10cd9dfa5535a392",
                    total = "ce3b78c42f0cdfe49c29a9ef7932643b")
   for (out in names(expected_nz)) {
      result <- xl_cashflow(future_nz, large_claims_list, history_nz,
                            reinsurance_xmpl, indices = indices_xmpl, output = out)
      expect_identical(golden_hash(result), expected_nz[[out]], info = out)
      result_idx <- xl_cashflow(future_nz, large_claims_list, history_nz,
                                reinsurance_xmpl, xl_indices_per_claim = xl_idx,
                                output = out)
      expect_identical(result_idx, result, info = out)
   }

   future_col1 <- matrix(0, nrow = NROW(history_golden), ncol = 250)
   future_col1[2, 1] <- 1e6
   future_col1[4, 1] <- 5e5
   reinsurance_low <- reinsurance_xmpl
   reinsurance_low$Priority <- 0
   reinsurance_low$Limit <- 5e6
   reinsurance_low$Quota_share <- 0.1
   reinsurance_low$Margin_type <- "none"
   reinsurance_low$Base_year <- 0
   reinsurance_low$Margin <- 0
   expect_identical(
      golden_hash(xl_cashflow(future_col1, large_claims_list, history_golden,
                              reinsurance_low, indices = indices_xmpl,
                              output = "future")),
      "8db4d8153a889007964b6ef84d4d120d")
   expect_identical(
      golden_hash(xl_cashflow(future_col1, large_claims_list, history_golden,
                              reinsurance_low, indices = indices_xmpl,
                              output = "total")),
      "6ff2d89b08e21d0e0e0533ba508aebb8")

   future_one_row <- rbind(c(rep(5e5, 5), rep(0, 245)))
   history_one_row <- rbind(rep(1e6, 4))
   colnames(history_one_row) <- 2020:2023
   claims_one_row <- data.frame(Claim_id = "Test1", Origin_year = 2020,
                                Exit_reserve_class = 1, Dev_year_since_large = 4,
                                Dev_year_of_growing_large = 1, Large_since = 2020,
                                Cl_reserve = 5000000)
   reinsurance_one_row <- reinsurance_xmpl[reinsurance_xmpl$Origin_year > 2019, ]
   reinsurance_one_row$Margin_type[1] <- "none"
   reinsurance_one_row$Quota_share[1] <- 0
   expect_identical(
      golden_hash(xl_cashflow(future_one_row, claims_one_row, history_one_row,
                              reinsurance_one_row, indices_xmpl, output = "future")),
      "fab85b9e498be9fade6e5332662e7346")
   expect_identical(
      golden_hash(xl_cashflow(future_one_row, claims_one_row, history_one_row,
                              reinsurance_one_row, indices_xmpl, output = "total")),
      "1371a6f0707a2eb494961ff6ee06815c")

   future_cn <- future_sparse
   colnames(future_cn) <- paste0("F", 1:250)
   expect_identical(
      golden_hash(xl_cashflow(future_cn, large_claims_list, history_golden,
                              reinsurance_xmpl, indices = indices_xmpl, output = "future")),
      "4ab56e7e500988439a4b23fd43bd864e")
   expect_identical(
      golden_hash(xl_cashflow(future_cn, large_claims_list, history_golden,
                              reinsurance_xmpl, indices = indices_xmpl, output = "total")),
      "979f1a4b61452a7c03bcaa6cdce78d41")

   future_na <- future_sparse
   future_na[2, 7] <- NA
   expect_identical(
      golden_hash(suppressWarnings(xl_cashflow(future_na, large_claims_list,
                                               history_golden, reinsurance_xmpl,
                                               indices = indices_xmpl,
                                               output = "future"))),
      "90b7c31eb63660be3bae42e41575215b")
   expect_identical(
      golden_hash(suppressWarnings(xl_cashflow(future_na, large_claims_list,
                                               history_golden, reinsurance_xmpl,
                                               indices = indices_xmpl,
                                               output = "total"))),
      "859061974873c86066d2f326c4408377")

   warning_text <- NULL
   invalid_result <- withCallingHandlers(
      xl_cashflow(future_sparse, large_claims_list, history_golden,
                  reinsurance_xmpl, indices = indices_xmpl, output = "bogus"),
      warning = function(cnd) {
         warning_text <<- conditionMessage(cnd)
         invokeRestart("muffleWarning")
      })
   expect_identical(golden_hash(invalid_result),
                    "5183c3c8b501acfdd65cf3c1124e1e28")
   expect_identical(warning_text,
                    "Parameter 'output' not valid and set to 'future'")
})


test_that("generate_xl_indices_per_claim matches the 1.1.1 baseline", {
   idx <- generate_xl_indices_per_claim(large_claims_list, reinsurance_xmpl,
                                        indices_xmpl, 1989, 2023)
   expect_identical(golden_hash(idx),
                    "1043cd5083fa877fe6681515ab4b0578")
   expect_identical(
      idx,
      sicrcpp:::.generate_xl_indices_per_claim_reference(
         large_claims_list, reinsurance_xmpl, indices_xmpl, 1989, 2023))

   reinsurance_missing <- reinsurance_xmpl[reinsurance_xmpl$Origin_year != 2000, ]
   expect_error(
      generate_xl_indices_per_claim(large_claims_list, reinsurance_missing,
                                    indices_xmpl, 1989, 2023),
      "No row in dataframe reinsurance for origin year 2000",
      fixed = TRUE)
})

test_that("xl_cashflow fast path preserves NULL colnames and dimnames", {
   history_nc <- matrix(c(0, 0, 100, 0), nrow = 2, ncol = 2)
   future_nc <- matrix(c(100, 50, 0, 0), nrow = 2, ncol = 2)
   future_zero_nc <- matrix(0, nrow = 2, ncol = 2)
   indices_nc <- matrix(1, nrow = 2, ncol = 4)
   claims_nc <- data.frame(Claim_id = c("a", "b"),
                           Origin_year = c(2020, 2020),
                           Exit_reserve_class = 1,
                           Dev_year_since_large = 1,
                           Dev_year_of_growing_large = 1,
                           Large_since = 2020,
                           Cl_reserve = 1)
   reinsurance_nc <- data.frame(Origin_year = 2020, Priority = 0, Limit = 1e9,
                                Base_year = 0, Margin_type = "none", Margin = 0,
                                Quota_share = 0)
   rows <- c("r1", "r2")
   cases <- list(
      both_null = list(history_nc, future_nc),
      zero_both_null = list(history_nc, future_zero_nc),
      rownames_both = list(
         structure(history_nc, dimnames = list(rows, NULL)),
         structure(future_nc, dimnames = list(rows, NULL))),
      rownames_history = list(
         structure(history_nc, dimnames = list(rows, NULL)), future_nc),
      rownames_future = list(
         history_nc, structure(future_nc, dimnames = list(rows, NULL)))
   )
   for (case_name in names(cases)) {
      history_case <- cases[[case_name]][[1]]
      future_case <- cases[[case_name]][[2]]
      for (out in c("future", "history", "total")) {
         fast <- suppressWarnings(
            xl_cashflow(future_case, claims_nc, history_case, reinsurance_nc,
                        xl_indices_per_claim = indices_nc, output = out))
         reference <- sicrcpp:::.xl_cashflow_reference(
            future_case, claims_nc, history_case, reinsurance_nc,
            indices_nc, out)
         expect_identical(fast, reference, info = paste(case_name, out))
      }
   }
   expect_null(dimnames(suppressWarnings(
      xl_cashflow(future_nc, claims_nc, history_nc, reinsurance_nc,
                  xl_indices_per_claim = indices_nc, output = "future"))))
   expect_identical(
      dimnames(suppressWarnings(
         xl_cashflow(future_nc, claims_nc,
                     structure(history_nc, dimnames = list(rows, NULL)),
                     reinsurance_nc, xl_indices_per_claim = indices_nc,
                     output = "future"))),
      list(rows, NULL))
})
