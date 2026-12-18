extended_claims_data <- prepare_data(claims_data = claims_data_xmpl,
                                     indices = indices_xmpl,
                                     threshold = 400000,
                                     first_orig_year = 1989,
                                     last_orig_year = 2023,
                                     expected_year_of_growing_large = 3,
                                     reserve_classes = c(1, 200001, 400001, 700001, 1400001),
                                     pool_of_annuities = pool_of_annuities_xmpl)

pools <- generate_pools(extended_claims_data = extended_claims_data,
                        reserve_classes = c(1, 200001, 400001, 700001, 1400001),
                        years_for_pools = 2014:2023,
                        start_of_tail = 17,
                        end_of_tail = 50,
                        lower_outlier_limit = -Inf,
                        upper_outlier_limit = Inf,
                        pool_of_annuities = pool_of_annuities_xmpl)

large_claims_list <- generate_claims_list(extended_claims_data = extended_claims_data,
                                          first_orig_year = 1989,
                                          last_orig_year = 2023)

history <- generate_history_per_claim(data = extended_claims_data,
                                      column = "Cl_payment_cal",
                                      first_orig_year = 1989,
                                      last_orig_year = 2023)

test_that("sicr works for full example", {
   result <- sicr(n = 1,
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
                  reinsurance = reinsurance_xmpl,
                  progress = FALSE,
                  summary = FALSE)
   expect_equal(dim(result), c(831, 250, 7))
   expect_equal(sum(result[,,1]), 123645823)
   expect_equal(sum(result[,,2]), 48425537)
})

test_that("sicr works with only one claim", {
   large_claims_list_1 <- large_claims_list[700,]
   history_1 <- history[700,, drop = FALSE]
   result <- sicr(n = 1,
                  large_claims_list = large_claims_list_1,
                  first_orig_year = 1989,
                  last_orig_year = 2023,
                  pools = pools,
                  indices = indices_xmpl,
                  history = history_1,
                  exposure = exposure_xmpl,
                  years_for_ibnr_pools = 2014:2023,
                  active_annuities = active_annuities_xmpl,
                  age_shift = age_shift_xmpl,
                  mortality = mortality_xmpl,
                  reinsurance = reinsurance_xmpl,
                  progress = FALSE,
                  summary = FALSE)
   expect_equal(sum(result[,,1]), 1558905.662)
})

test_that("sicr works with only one ibnr claim in history", {
   nn <- which(large_claims_list$Dev_year_of_growing_large == 7)
   large_claims_list_1 <- large_claims_list[nn[1],]
   history_1 <- history[nn[1],, drop = FALSE]
   result <- sicr(n = 1,
                  large_claims_list = large_claims_list_1,
                  first_orig_year = 1989,
                  last_orig_year = 2023,
                  pools = pools,
                  indices = indices_xmpl,
                  history = history_1,
                  exposure = exposure_xmpl,
                  years_for_ibnr_pools = NULL,
                  active_annuities = active_annuities_xmpl,
                  age_shift = age_shift_xmpl,
                  mortality = mortality_xmpl,
                  reinsurance = reinsurance_xmpl,
                  progress = FALSE,
                  summary = FALSE)
   expect_equal(nrow(result), 1)
})

test_that("sicr works with no ibnr claim in history", {
   nn <- which(large_claims_list$Dev_year_of_growing_large == 1)
   large_claims_list_1 <- large_claims_list[nn,]
   history_1 <- history[nn,, drop = FALSE]
   result <- sicr(n = 1,
                  large_claims_list = large_claims_list_1,
                  first_orig_year = 1989,
                  last_orig_year = 2023,
                  pools = pools,
                  indices = indices_xmpl,
                  history = history_1,
                  exposure = exposure_xmpl,
                  years_for_ibnr_pools = NULL,
                  active_annuities = active_annuities_xmpl,
                  age_shift = age_shift_xmpl,
                  mortality = mortality_xmpl,
                  reinsurance = reinsurance_xmpl,
                  progress = FALSE,
                  summary = FALSE)
   expect_equal(dim(result), c(NROW(large_claims_list_1), 250, 7))
})


test_that("sicr works with only one future ibnr claim", {
   nn <- which(large_claims_list$Dev_year_of_growing_large == 7)
   large_claims_list_1 <- large_claims_list[nn[1:6],]
   history_1 <- history[nn[1:6],, drop = FALSE]
   result <- sicr(n = 1,
                  large_claims_list = large_claims_list_1,
                  first_orig_year = 1989,
                  last_orig_year = 2023,
                  pools = pools,
                  indices = indices_xmpl,
                  history = history_1,
                  exposure = exposure_xmpl,
                  years_for_ibnr_pools = NULL,
                  active_annuities = active_annuities_xmpl,
                  age_shift = age_shift_xmpl,
                  mortality = mortality_xmpl,
                  reinsurance = reinsurance_xmpl,
                  progress = FALSE,
                  summary = FALSE)
   expect_equal(nrow(result), 6)
})

test_that("sicr golden outputs and RNG streams match the 1.1.1 baseline", {
   old <- options(sicr.engine = "r")
   on.exit(options(old), add = TRUE)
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
      reinsurance = reinsurance_xmpl,
      summary = FALSE
   )
   min_args <- list(
      large_claims_list = large_claims_list,
      first_orig_year = 1989,
      last_orig_year = 2023,
      pools = pools,
      indices = indices_xmpl,
      history = history,
      summary = FALSE
   )
   run_golden <- function(args, n, seed = 12345, progress = FALSE,
                          detailed_export = FALSE) {
      set.seed(999)
      result <- do.call(sicr, c(args, list(n = n,
                                           seed = seed,
                                           progress = progress,
                                           detailed_export = detailed_export)))
      list(result = golden_hash(result), seed = golden_hash(.Random.seed))
   }

   expect_identical(run_golden(full_args, 1),
                    list(result = "662416d64b9bb7c95d3acfe166d8c5c3",
                         seed = "a511dd5df188a5c124ff634d09ec1c83"))
   expect_identical(run_golden(full_args, 1, detailed_export = TRUE),
                    list(result = "056f6decf414f14d8ef5b74d22c1d533",
                         seed = "a511dd5df188a5c124ff634d09ec1c83"))
   expect_identical(run_golden(full_args, 3),
                    list(result = "6c03ba217cf5e4c00f673723a4c46ecb",
                         seed = "63c432570f4fc30fd8f005972e906ad3"))
   expect_identical(run_golden(min_args, 1),
                    list(result = "c4e8a0bc179401576795dc247132b346",
                         seed = "0c54d1eb89ad262688761db8ef2256e9"))
   expect_identical(run_golden(min_args, 1, detailed_export = TRUE),
                    list(result = "d2a953f02e3d03099a4b13409a0f4f4a",
                         seed = "0c54d1eb89ad262688761db8ef2256e9"))
   expect_identical(run_golden(min_args, 3),
                    list(result = "87908c546fa6f83080531d0ea0d626d9",
                         seed = "5cdeeb4182774a79b3cdf6aa1c153317"))

   reinsurance_low <- reinsurance_xmpl
   reinsurance_low$Priority <- 0
   reinsurance_low$Limit <- 5e5
   reinsurance_low$Quota_share <- 0
   reinsurance_low$Margin_type <- "none"
   reinsurance_low$Base_year <- 0
   reinsurance_low$Margin <- 0
   full_low_args <- full_args
   full_low_args$reinsurance <- reinsurance_low
   expect_identical(run_golden(full_low_args, 1),
                    list(result = "8ac14ab85006054abec18269dd88d4c3",
                         seed = "a511dd5df188a5c124ff634d09ec1c83"))
})

test_that("sicr progress output is finite and does not change results", {
   min_args <- list(
      large_claims_list = large_claims_list,
      first_orig_year = 1989,
      last_orig_year = 2023,
      pools = pools,
      indices = indices_xmpl,
      history = history,
      summary = FALSE
   )
   result_quiet <- do.call(sicr, c(min_args, list(n = 2, seed = 12345,
                                                   progress = FALSE,
                                                   detailed_export = FALSE)))
   seed_quiet <- .Random.seed

   output <- capture.output({
      result_progress <- do.call(sicr, c(min_args, list(n = 2, seed = 12345,
                                                         progress = TRUE,
                                                         detailed_export = FALSE)))
      seed_progress <- .Random.seed
   }, type = "output")

   expect_false(any(grepl("NaN|Inf", output)))
   expect_true(any(grepl("1 of 2", output, fixed = TRUE)))
   expect_true(any(grepl("2 of 2", output, fixed = TRUE)))
   expect_identical(result_progress, result_quiet)
   expect_identical(seed_progress, seed_quiet)
})

test_that("sicr summary output matches the 1.1.1 baseline", {
   old <- options(sicr.engine = "r")
   on.exit(options(old), add = TRUE)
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
   output <- capture.output({
      result <- do.call(sicr, c(full_args, list(n = 2, seed = 12345,
                                                 progress = FALSE,
                                                 summary = TRUE,
                                                 detailed_export = FALSE)))
   }, type = "output")
   expect_identical(golden_hash(output), "28faf95e38a5f26faa881af759cba5a5")
})



test_that("sicr restructured simulation loop matches the 1.1.1 baseline", {
   old <- options(sicr.engine = "r")
   on.exit(options(old), add = TRUE)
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
      reinsurance = reinsurance_xmpl,
      summary = FALSE,
      progress = FALSE
   )
   run_s <- function(args, n, seed = 12345, detailed = FALSE) {
      set.seed(999)
      result <- do.call(sicr, c(args, list(n = n, seed = seed,
                                           detailed_export = detailed)))
      list(result = golden_hash(result), seed = golden_hash(.Random.seed))
   }

   expect_identical(golden_hash(run_s(full_args, 3, detailed = TRUE)),
                    "aec01fac960091e48d457f3140d86514")
   expect_identical(golden_hash(run_s(full_args, 2, detailed = TRUE)),
                    "fad128823da214a12db68563c82fcfc9")

   # without IBNR but with annuities and reinsurance
   no_ibnr_idx <- which(large_claims_list$Dev_year_of_growing_large == 1)
   no_ibnr_args <- full_args
   no_ibnr_args$large_claims_list <- large_claims_list[no_ibnr_idx, ]
   no_ibnr_args$history <- history[no_ibnr_idx, , drop = FALSE]
   no_ibnr_args$years_for_ibnr_pools <- NULL
   expect_identical(golden_hash(run_s(no_ibnr_args, 1, detailed = TRUE)),
                    "b15590f5c222c50a1483061f2688b59f")
   expect_identical(golden_hash(run_s(no_ibnr_args, 2)),
                    "e8a3bcf58b7561fc01c51660311db4e9")

   # without annuities but with IBNR and reinsurance
   no_annuity_args <- full_args
   no_annuity_args$active_annuities <- NULL
   no_annuity_args$age_shift <- NULL
   no_annuity_args$mortality <- NULL
   expect_identical(golden_hash(run_s(no_annuity_args, 1, detailed = TRUE)),
                    "7e205fa6caee76491f7070f85f009e86")
   expect_identical(golden_hash(run_s(no_annuity_args, 2)),
                    "db26985ad66c7da0a93cc5dadee39297")

   # without reinsurance but with annuities and IBNR
   no_reinsurance_args <- full_args
   no_reinsurance_args$reinsurance <- NULL
   expect_identical(golden_hash(run_s(no_reinsurance_args, 1)),
                    "c7d828d2ff5244077ff9f4c308855a9f")
   expect_identical(golden_hash(run_s(no_reinsurance_args, 2, detailed = TRUE)),
                    "05109807f614cc28a87f1ae5e016a33e")

   min_args <- list(
      large_claims_list = large_claims_list,
      first_orig_year = 1989,
      last_orig_year = 2023,
      pools = pools,
      indices = indices_xmpl,
      history = history,
      summary = FALSE,
      progress = FALSE
   )
   expect_identical(golden_hash(run_s(min_args, 3, detailed = TRUE)),
                    "6da14ab1466e890ea981a55f3df774e4")
})

test_that("sicr_series golden outputs and RNG streams match the 1.1.1 baseline", {
   old <- options(sicr.engine = "r")
   on.exit(options(old), add = TRUE)
   min_args <- list(
      large_claims_list = large_claims_list,
      first_orig_year = 1989,
      last_orig_year = 2023,
      pools = pools,
      indices = indices_xmpl,
      history = history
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
   run_series <- function(args, n, seed = 12345, extra = list()) {
      set.seed(999)
      result <- do.call(sicr_series, c(args,
                                       list(n = n, seed = seed,
                                            progress = FALSE),
                                       extra))
      list(result = golden_hash(result),
           seed = golden_hash(.Random.seed),
           matrices = lapply(seq_len(dim(result)[3]),
                             function(i) golden_hash(result[, , i])))
   }

   expect_identical(
      run_series(min_args, 2),
      list(result = "1276706d34c66a7497c74cd24924bab3",
           seed = "1fdef74a0ff281b3a359a67bfcb67a89",
           matrices = list("036a908c2f35c4d3a8be9dcaba80fc16",
                           "e14e14531c07dc4bc0eba7f66165e177")))
   expect_identical(
      run_series(full_args, 2,
                 extra = list(columns = c("Gross_sum",
                                          "Reinsurance_sum",
                                          "Claim_payments"),
                              drop_ibnr_claims = FALSE)),
      list(result = "fe0b232a7713b7d4a22cf7cf2e28716f",
           seed = "095b45d1a3fde0893dc9f43e6ddf6e2e",
           matrices = list("d7571cb1ed6c06963926dec870314083",
                           "eede6d0241e7b730912fcd3af867adbd")))

   detail_columns <- c("Reserve_class",
                       "Dev_year",
                       "Future_annuities_index1",
                       "Future_annuities_index2",
                       "Future_annuities_index3",
                       "Future_annuities_index4",
                       "Future_annuities_index5",
                       "Random_sampling_index")
   expect_identical(
      run_series(full_args, 2,
                 extra = list(columns = c("Claim_payments", detail_columns))),
      list(result = "2eebfbef98fc897fc7c250c00ce75841",
           seed = "095b45d1a3fde0893dc9f43e6ddf6e2e",
           matrices = list("bb5090aa09f1739b1fd14f39333ae5e3",
                           "5f92b295b73bd6a8b2c166e83e1cd6ef")))
   expect_identical(
      run_series(full_args, 2,
                 extra = list(columns = c("Claim_payments", detail_columns),
                              drop_ibnr_claims = FALSE)),
      list(result = "b9319a458dcc09ce2a66693fbee0c134",
           seed = "095b45d1a3fde0893dc9f43e6ddf6e2e",
           matrices = list("f0c3067eeb86457939197cd907f4f194",
                           "af349ef0876b3e1724f7c99beff38a66")))
   expect_identical(
      run_series(full_args, 1,
                 extra = list(columns = "Reserve_class")),
      list(result = "58f5465442b798d11a65a696a6df3d56",
           seed = "a511dd5df188a5c124ff634d09ec1c83",
           matrices = list("2ef0e310457f0b995531c75dd5155920")))
})

test_that("sicr_series handles empty, duplicated and unknown columns unchanged", {
   old <- options(sicr.engine = "r")
   on.exit(options(old), add = TRUE)
   min_args <- list(
      large_claims_list = large_claims_list,
      first_orig_year = 1989,
      last_orig_year = 2023,
      pools = pools,
      indices = indices_xmpl,
      history = history
   )

   set.seed(999)
   empty_result <- do.call(sicr_series,
                           c(min_args, list(n = 2, seed = 12345,
                                            progress = FALSE,
                                            columns = character(0))))
   empty_seed <- golden_hash(.Random.seed)
   expect_identical(golden_hash(empty_result),
                    "01b09d47f92b5f965caef8931669f2e9")
   expect_identical(empty_seed, "1fdef74a0ff281b3a359a67bfcb67a89")
   expect_identical(dim(empty_result), c(NROW(large_claims_list), 250L, 2L))
   expect_identical(attr(empty_result, "columns"), character(0))
   expect_identical(sum(abs(empty_result)), 0)

   set.seed(999)
   dup_result <- do.call(sicr_series,
                         c(min_args, list(n = 2, seed = 12345,
                                          progress = FALSE,
                                          columns = c("Claim_payments",
                                                      "Claim_payments"))))
   dup_seed <- golden_hash(.Random.seed)
   expect_identical(golden_hash(dup_result),
                    "7416d33ca3183f5e03dcb031da6db548")
   expect_identical(dup_seed, "1fdef74a0ff281b3a359a67bfcb67a89")
   expect_identical(attr(dup_result, "columns"),
                    c("Claim_payments", "Claim_payments"))
   expect_identical(golden_hash(dup_result[, , 1]),
                    "8d7c2101a01a1eb181688301025fc944")
   expect_identical(golden_hash(dup_result[, , 2]),
                    "c6fa12c3ffe81f387dfa571ba39a2770")

   invalid_message <- paste0("Invalid entry in columns, see sicr function help ",
                             "to find the names of the output matrices")
   for (bad_columns in list(c("Claim_payments", "No_such_column"),
                            c("Claim_payments", "Reserve_class",
                              "No_such_column"))) {
      err <- tryCatch(
         do.call(sicr_series, c(min_args, list(n = 1, seed = 12345,
                                               progress = FALSE,
                                               columns = bad_columns))),
         error = function(e) e)
      expect_true(inherits(err, "error"))
      expect_identical(conditionMessage(err), invalid_message)
   }
})

test_that("sicr_series requests detailed_export only for detail columns", {
   non_detail_columns <- c("Gross_sum",
                           "Reinsurance_sum",
                           "Claim_payments",
                           "Active_annuities_payments",
                           "Future_annuities_payments",
                           "Reinsurance_xl",
                           "Reinsurance_quota_share")
   detail_columns <- c("Reserve_class",
                       "Dev_year",
                       "Future_annuities_index1",
                       "Future_annuities_index2",
                       "Future_annuities_index3",
                       "Future_annuities_index4",
                       "Future_annuities_index5",
                       "Random_sampling_index")
   min_args <- list(
      large_claims_list = large_claims_list,
      first_orig_year = 1989,
      last_orig_year = 2023,
      pools = pools,
      indices = indices_xmpl,
      history = history
   )

   seen <- new.env(parent = emptyenv())
   seen$flags <- logical(0)
   assign(".sicr_series_detailed_seen", seen, envir = globalenv())
   on.exit({
      if (exists(".sicr_series_detailed_seen", envir = globalenv(),
                 inherits = FALSE)) {
         rm(".sicr_series_detailed_seen", envir = globalenv())
      }
      invisible(capture.output(suppressMessages(
         try(untrace(sicrcpp:::.sicr_simulate), silent = TRUE))))
   }, add = TRUE)
   invisible(capture.output(suppressMessages(
      trace(sicrcpp:::.sicr_simulate,
            tracer = quote({
               target <- get(".sicr_series_detailed_seen",
                             envir = globalenv())
               target$flags <- c(target$flags, detailed_export)
            }),
            print = FALSE))))

   record <- function(extra) {
      seen$flags <- logical(0)
      do.call(sicr_series, c(min_args, list(n = 1, seed = 12345,
                                            progress = FALSE), extra))
      seen$flags
   }

   expect_identical(record(list()), FALSE)
   expect_identical(record(list(columns = non_detail_columns)), FALSE)
   expect_identical(record(list(columns = "Claim_payments")), FALSE)
   expect_identical(record(list(columns = character(0))), FALSE)
   expect_identical(record(list(columns = c("Claim_payments",
                                            "Claim_payments"))), FALSE)
   for (detail_column in detail_columns) {
      expect_identical(record(list(columns = detail_column)), TRUE)
   }
   expect_identical(record(list(columns = c("Claim_payments",
                                            "Reserve_class"))), TRUE)
   expect_identical(record(list(columns = c("Reserve_class",
                                            "Reserve_class"))), TRUE)
})

test_that("sicr_series keeps setup warning count and results per realisation", {
   old <- options(sicr.engine = "r")
   on.exit(options(old), add = TRUE)
   pools_bad <- pools
   attr(pools_bad, "index_year") <- attr(pools, "index_year") + 1L
   args <- list(
      large_claims_list = large_claims_list,
      first_orig_year = 1989,
      last_orig_year = 2023,
      pools = pools_bad,
      indices = indices_xmpl,
      history = history,
      exposure = exposure_xmpl,
      years_for_ibnr_pools = 2014:2023,
      active_annuities = active_annuities_xmpl,
      age_shift = age_shift_xmpl,
      mortality = mortality_xmpl,
      reinsurance = reinsurance_xmpl
   )
   expected_warning <-
      "One of the attributes index_year or reserve_classes doesn't match between pools and large_claims_list.\n              Maybe the pools were generated with different parameters.\n              This may lead to wrong results."
   warnings <- list()
   set.seed(999)
   result <- withCallingHandlers(
      do.call(sicr_series, c(args, list(n = 3, seed = 42, progress = FALSE))),
      warning = function(w) {
         warnings[[length(warnings) + 1L]] <<- w
         invokeRestart("muffleWarning")
      })
   expect_identical(vapply(warnings, conditionMessage, ""),
                    rep(expected_warning, 3))
   # The warning conditions keep the conditionCall of the original sicr()
   # calls, including the message and call of each realisation.
   expect_identical(golden_hash(warnings),
                    "df625b226cb6984a16f62f15afa3fb2d")
   expected_call <- quote(
      sicr(n = 1,
           large_claims_list = large_claims_list,
           first_orig_year = first_orig_year,
           last_orig_year = last_orig_year,
           pools = pools,
           indices = indices,
           history = history,
           exposure = exposure,
           years_for_ibnr_pools = years_for_ibnr_pools,
           active_annuities = active_annuities,
           age_shift = age_shift,
           mortality = mortality,
           reinsurance = reinsurance,
           seed = seed - 1 + realisation,
           progress = FALSE,
           summary = FALSE,
           detailed_export = TRUE)
   )
   expect_identical(
      lapply(warnings, conditionCall),
      rep(list(expected_call), 3))
   expect_identical(golden_hash(result),
                    "3b78a070fa65b115a3933df88f0c927a")
   expect_identical(golden_hash(.Random.seed),
                    "4d54d90993d84d3104ccf0afee0de64b")

   detail_warnings <- list()
   set.seed(999)
   detail_result <- withCallingHandlers(
      do.call(sicr_series, c(args, list(
         n = 2, seed = 42, progress = FALSE,
         columns = c("Claim_payments", "Reserve_class",
                     "Random_sampling_index")))),
      warning = function(w) {
         detail_warnings[[length(detail_warnings) + 1L]] <<- w
         invokeRestart("muffleWarning")
      })
   expect_identical(vapply(detail_warnings, conditionMessage, ""),
                    rep(expected_warning, 2))
   expect_identical(lapply(detail_warnings, conditionCall),
                    rep(list(expected_call), 2))
   expect_identical(golden_hash(detail_warnings),
                    "3239fb6af9584a90496f35a0f412d464")
   expect_identical(golden_hash(detail_result),
                    "4ad63f7e71c9682fd1a8dfb3631b92ec")
   expect_identical(golden_hash(.Random.seed),
                    "6dee919137fa306a0be1788ee6b9118b")
   expect_identical(golden_hash(detail_result[, , 1]),
                    "e5839e84415eb85374aa73f25bef8c86")
   expect_identical(golden_hash(detail_result[, , 2]),
                    "904eb2708e4a73e7dbf75565a176ef01")

   bad_exposure <- exposure_xmpl[1, , drop = FALSE]
   args$exposure <- bad_exposure
   error <- tryCatch(
      do.call(sicr_series, c(args, list(n = 2, seed = 42, progress = FALSE))),
      error = function(e) e)
   expect_identical(golden_hash(error), "eaf9cd84f779194d952b39172675b82c")
   expect_identical(conditionCall(error), expected_call)
   detail_error <- tryCatch(
      do.call(sicr_series, c(args, list(n = 2, seed = 42, progress = FALSE,
                                        columns = c("Claim_payments",
                                                    "Reserve_class")))),
      error = function(e) e)
   expect_identical(conditionMessage(detail_error), conditionMessage(error))
   expect_identical(conditionCall(detail_error), expected_call)
})

test_that("sicr setup warnings keep the caller conditionCall", {
   old <- options(sicr.engine = "r")
   on.exit(options(old), add = TRUE)
   pools_bad <- pools
   attr(pools_bad, "index_year") <- attr(pools, "index_year") + 1L
   warnings <- list()
   set.seed(999)
   result <- withCallingHandlers(
      sicr(n = 2,
           large_claims_list = large_claims_list,
           first_orig_year = 1989,
           last_orig_year = 2023,
           pools = pools_bad,
           indices = indices_xmpl,
           history = history,
           exposure = exposure_xmpl,
           years_for_ibnr_pools = 2014:2023,
           active_annuities = active_annuities_xmpl,
           age_shift = age_shift_xmpl,
           mortality = mortality_xmpl,
           reinsurance = reinsurance_xmpl,
           seed = 42,
           progress = FALSE,
           summary = FALSE),
      warning = function(w) {
         warnings[[length(warnings) + 1L]] <<- w
         invokeRestart("muffleWarning")
      })
   expect_identical(golden_hash(warnings),
                    "5f42a3c29662585e73abe654ca3c569d")
   expect_identical(
      conditionCall(warnings[[1]]),
      quote(sicr(n = 2,
                 large_claims_list = large_claims_list,
                 first_orig_year = 1989,
                 last_orig_year = 2023,
                 pools = pools_bad,
                 indices = indices_xmpl,
                 history = history,
                 exposure = exposure_xmpl,
                 years_for_ibnr_pools = 2014:2023,
                 active_annuities = active_annuities_xmpl,
                 age_shift = age_shift_xmpl,
                 mortality = mortality_xmpl,
                 reinsurance = reinsurance_xmpl,
                 seed = 42,
                 progress = FALSE,
                 summary = FALSE)))
})

test_that("plot_pools_overview data matches the 1.1.1 baseline", {
   plot_text_hash <- function(x) {
      path <- tempfile()
      on.exit(unlink(path), add = TRUE)
      writeLines(capture.output(dput(x)), path)
      unname(tools::md5sum(path))
   }
   plots <- plot_pools_overview(pools, large_claims_list)
   expect_identical(
      names(plots),
      c("plot_obs_numbers", "plot_stack",
        "plot_reserves_allocation", "plot_numbers_allocation"))
   df_sizes <- plots$plot_obs_numbers$data
   expect_identical(sicrcpp:::.pools_overview_sizes(pools), df_sizes)
   expect_identical(plot_text_hash(df_sizes),
                    "d7dcb612c83031af2887b32a40582c4c")
   expect_identical(names(attributes(df_sizes)),
                    c("names", "row.names", "class"))
   expect_identical(dim(df_sizes), c(75L, 3L))
   expect_identical(levels(df_sizes$Reserve_class),
                    c("5", "4", "3", "2", "1"))
   expect_identical(levels(df_sizes$Development_year),
                    as.character(2:16))
   expect_identical(typeof(df_sizes$Observations), "integer")
})

test_that("data path golden outputs match the 1.1.1 baseline", {
   expect_identical(golden_hash(extended_claims_data), "7f4c05004d4c7d2b08ffaa311c4763e3")
   expect_identical(golden_hash(pools), "c4013cc0288dc2e3ae6a078ed71c93bd")
   expect_identical(golden_hash(pools2dataframe(pools)), "92ca6eeca1d160fed0541f6ad4433fec")
   expect_identical(golden_hash(pools2matrix(pools)), "ae963471d333050d355b1216ba1af7df")
   expect_identical(golden_hash(history), "9fc32b5a5153f3eb208df5f38f7ea797")
   expect_identical(
      golden_hash(generate_triangle(extended_claims_data, "Cl_payment_cal", 1989, 2023)),
      "54c567cc16acc7fad2adda4359e0cb99")
})

test_that("aktuar2-derived fast paths and fallbacks match the 1.1.1 baseline", {
   old <- options(sicr.engine = "r")
   on.exit(options(old), add = TRUE)
   prep_full <- sicrcpp:::.sicr_prepare(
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
      reinsurance = reinsurance_xmpl)
   run_prep <- function(prep, n = 1, seed = 12345, detailed = FALSE) {
      set.seed(999)
      sicrcpp:::.sicr_simulate(prepared = prep, n = n, seed = seed,
                            progress = FALSE, summary = FALSE,
                            detailed_export = detailed)
   }

   # Candidate A: unsorted Calendar_year rows use the direct lookup sorted by year.
   pa <- prep_full
   pa$indices <- pa$indices[rev(seq_len(nrow(pa$indices))), , drop = FALSE]
   result_a_unsorted <- run_prep(pa)
   expect_identical(golden_hash(result_a_unsorted),
                    "662416d64b9bb7c95d3acfe166d8c5c3")
   expect_identical(golden_hash(.Random.seed),
                    "a511dd5df188a5c124ff634d09ec1c83")

   # Candidate A: duplicate index year falls back to apply_index().
   pa <- prep_full
   dup_row <- pa$indices[match(2020, pa$indices$Calendar_year), , drop = FALSE]
   dup_row$Transition_factor <- dup_row$Transition_factor * 1.5
   pa$indices <- rbind(dup_row, pa$indices)
   result_a_dup <- run_prep(pa)
   expect_identical(golden_hash(result_a_dup),
                    "d808a20bd963e0bcf5be70e3ad47b021")
   expect_identical(golden_hash(.Random.seed),
                    "a511dd5df188a5c124ff634d09ec1c83")

   # Candidate A: shift = 0 fill path.
   pa <- prep_full
   pa$ibnr_list$Origin_year <- rep(2000, nrow(pa$ibnr_list))
   pa$large_claims_list$Origin_year <-
      rep(2000, nrow(pa$large_claims_list))
   result_a_zero_shift <- run_prep(pa)
   expect_identical(golden_hash(result_a_zero_shift),
                    "bdc2bd764771f1dbca62f4630f0e325c")

   # Candidate A: leading zeros = 0 keeps the historical seq(0) fallback.
   pa <- prep_full
   pa$large_claims_list$Origin_year <-
      rep(1980, nrow(pa$large_claims_list))
   pa$ibnr_list$Dev_year_of_growing_large <- rep(2L, nrow(pa$ibnr_list))
   pa$ibnr_list$Origin_year <- rep(1988, nrow(pa$ibnr_list))
   result_a_lz0 <- run_prep(pa, n = 2)
   expect_identical(golden_hash(result_a_lz0),
                    "8acdfafebbd2f50b11b423428d99331d")
   expect_identical(golden_hash(.Random.seed),
                    "6995508510299c15ee1687ab1ce142c7")

   # Candidate A: negative leading zeros keep the historical seq() error.
   pa <- prep_full
   pa$large_claims_list$Origin_year <-
      rep(1980, nrow(pa$large_claims_list))
   pa$ibnr_list$Dev_year_of_growing_large <- rep(2L, nrow(pa$ibnr_list))
   pa$ibnr_list$Origin_year <- rep(1985, nrow(pa$ibnr_list))
   err_lz <- tryCatch(run_prep(pa), error = function(e) e)
   expect_true(inherits(err_lz, "error"))
   expect_identical(conditionMessage(err_lz),
                    "only 0's may be mixed with negative subscripts")
   expect_identical(as.character(conditionCall(err_lz)[[1]]), "[<-")

   # Candidate A: missing used year preserves apply_index() error path/call.
   pa <- prep_full
   pa$indices <- pa$indices[pa$indices$Calendar_year != 1990, , drop = FALSE]
   err_a <- tryCatch(run_prep(pa), error = function(e) e)
   expect_true(inherits(err_a, "error"))
   expect_identical(conditionMessage(err_a),
                    "Each year of original_cal_years and new_cal_years must appear in indices")
   expect_identical(as.character(conditionCall(err_a)[[1]]), "apply_index")

   # Candidate A: non-integer shift falls back to Vectorize(); negative shift
   # keeps the original rep() error.
   pa <- prep_full
   pa$ibnr_list$Origin_year[1] <- pa$ibnr_list$Origin_year[1] + 0.5
   err_shift <- tryCatch(run_prep(pa), error = function(e) e)
   expect_true(inherits(err_shift, "error"))
   expect_identical(as.character(conditionCall(err_shift)[[1]]), "apply_index")
   pa <- prep_full
   pa$ibnr_list$Origin_year[1] <- 1900
   err_rep <- tryCatch(run_prep(pa), error = function(e) e)
   expect_true(inherits(err_rep, "error"))
   expect_identical(conditionMessage(err_rep), "invalid 'times' argument")
   expect_identical(as.character(conditionCall(err_rep)[[1]]), "rep")

   # Candidate C: prepared without IBNR isolates future-annuity scan.
   no_ibnr_idx <- which(large_claims_list$Dev_year_of_growing_large == 1)
   prep_no_ibnr <- sicrcpp:::.sicr_prepare(
      large_claims_list = large_claims_list[no_ibnr_idx, , drop = FALSE],
      first_orig_year = 1989,
      last_orig_year = 2023,
      pools = pools,
      indices = indices_xmpl,
      history = history[no_ibnr_idx, , drop = FALSE],
      exposure = exposure_xmpl,
      years_for_ibnr_pools = NULL,
      active_annuities = active_annuities_xmpl,
      age_shift = age_shift_xmpl,
      mortality = mortality_xmpl,
      reinsurance = reinsurance_xmpl)
   result_c_det <- run_prep(prep_no_ibnr, n = 2, detailed = TRUE)
   expect_identical(golden_hash(result_c_det),
                    "e5fd9876d2d4dfd0ef996c29a47b577c")
   expect_identical(golden_hash(.Random.seed),
                    "d4dfda56d0f11e498b8944c0b2b74661")

   # Candidate C: named Transition_factor forces dynamic apply_index() path.
   pc <- prep_full
   names(pc$indices$Transition_factor) <-
      paste0("f", seq_len(nrow(pc$indices)))
   result_c_named <- run_prep(pc)
   expect_identical(golden_hash(result_c_named),
                    "662416d64b9bb7c95d3acfe166d8c5c3")
   expect_identical(golden_hash(.Random.seed),
                    "a511dd5df188a5c124ff634d09ec1c83")

   # Candidate C: NA factor in fast path and missing future year fallback.
   pc <- prep_no_ibnr
   pc$indices$Transition_factor[pc$indices$Calendar_year == 2024] <- NA_real_
   result_c_na <- run_prep(pc, detailed = TRUE)
   expect_identical(golden_hash(result_c_na),
                    "ad227e2aadafeb8c50fc52a1d331e681")
   expect_identical(golden_hash(.Random.seed),
                    "9037fa9ada5b4812404ad52c6ff7d4dc")

   pc <- prep_no_ibnr
   pc$indices <- pc$indices[!(pc$indices$Calendar_year %in% 2024:2073),
                             , drop = FALSE]
   err_c <- tryCatch(run_prep(pc), error = function(e) e)
   expect_true(inherits(err_c, "error"))
   expect_identical(conditionMessage(err_c),
                    "Each year of original_cal_years and new_cal_years must appear in indices")
   expect_identical(as.character(conditionCall(err_c)[[1]]), "apply_index")
})

test_that("sicr Schritt-2-Schnellpfade: Golden- und RNG-Nachweise fuer n=5 und Schichtvarianten", {
   old <- options(sicr.engine = "r")
   on.exit(options(old), add = TRUE)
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
   noann_args <- full_args
   noann_args$active_annuities <- NULL
   noann_args$age_shift <- NULL
   noann_args$mortality <- NULL
   active_off_args <- full_args
   active_off_args$active_annuities <- NULL
   pools_no_future <- pools
   pools_no_future[3] <- list(NULL)
   future_off_args <- full_args
   future_off_args$pools <- pools_no_future

   run_step2 <- function(args, n, detailed = FALSE) {
      set.seed(999)
      result <- do.call(sicr, c(args, list(
         n = n, seed = 12345, progress = FALSE, summary = FALSE,
         detailed_export = detailed)))
      list(result = golden_hash(result), seed = golden_hash(.Random.seed),
           output = result)
   }

   r_full_5 <- run_step2(full_args, 5)
   expect_identical(r_full_5$result, "4c0b170b014db34ce8e86b05780a3870")
   expect_identical(r_full_5$seed, "74dd81c447898d42e489543fa33352ca")

   r_full_5_det <- run_step2(full_args, 5, detailed = TRUE)
   expect_identical(r_full_5_det$result,
                    "7812daf82f100c27d05bbc089339a158")
   expect_identical(r_full_5_det$seed, "74dd81c447898d42e489543fa33352ca")

   r_minimal_5 <- run_step2(min_args, 5)
   expect_identical(r_minimal_5$result,
                    "1a6aabe475778cfb2a1928c521c83f65")
   expect_identical(r_minimal_5$seed, "fd269453c337e01913829d1019e0e14f")
   r_minimal_5_det <- run_step2(min_args, 5, detailed = TRUE)
   expect_identical(r_minimal_5_det$result,
                    "fa950c39e9bff6c8d78710533f76bf16")
   expect_identical(r_minimal_5_det$seed, "fd269453c337e01913829d1019e0e14f")

   r_noann_5 <- run_step2(noann_args, 5)
   expect_identical(r_noann_5$result,
                    "8c06458f5d3230ed0cec0f81a0eed78c")
   expect_identical(r_noann_5$seed, "b75bcac8104eb1f9fffc4cd89a67d4f0")
   r_noann_5_det <- run_step2(noann_args, 5, detailed = TRUE)
   expect_identical(r_noann_5_det$result,
                    "8b6faa9b1bada748cd70711bd095df79")
   expect_identical(r_noann_5_det$seed, "b75bcac8104eb1f9fffc4cd89a67d4f0")

   # Ausgabeebenen 4/5 bleiben exakt null, wenn die jeweilige Rentenschicht
   # nicht aktiv ist; einzelne Schichten aus muessen bitgleich bleiben.
   expect_true(all(r_noann_5$output[, , 4] == 0))
   expect_true(all(r_noann_5$output[, , 5] == 0))
   r_active_off <- run_step2(active_off_args, 2, detailed = TRUE)
   expect_identical(r_active_off$result,
                    "b4289732857f25bbe0ec4ce905991521")
   expect_identical(r_active_off$seed, "6fe92546506a5d8ae041c4021396d8e8")
   expect_true(all(r_active_off$output[, , 4] == 0))
   expect_true(any(r_active_off$output[, , 5] != 0))
   r_future_off <- run_step2(future_off_args, 2, detailed = TRUE)
   expect_identical(r_future_off$result,
                    "8b497c64a1846314f37a55918ded7e0a")
   expect_identical(r_future_off$seed, "92fca1a31bd2df5277a67f5bd4b1e53d")
   expect_true(any(r_future_off$output[, , 4] != 0))
   expect_true(all(r_future_off$output[, , 5] == 0))
})

test_that("sicr Schritt-2-Fallback: NA-Transition_factor fuellt Schicht 6/2 voll", {
   old <- options(sicr.engine = "r")
   on.exit(options(old), add = TRUE)
   no_ibnr_idx <- which(large_claims_list$Dev_year_of_growing_large == 1)
   prep_na <- sicrcpp:::.sicr_prepare(
      large_claims_list = large_claims_list[no_ibnr_idx, , drop = FALSE],
      first_orig_year = 1989,
      last_orig_year = 2023,
      pools = pools,
      indices = indices_xmpl,
      history = history[no_ibnr_idx, , drop = FALSE],
      exposure = exposure_xmpl,
      years_for_ibnr_pools = NULL,
      reinsurance = reinsurance_xmpl)
   prep_na$indices$Transition_factor[prep_na$indices$Calendar_year == 2024] <-
      NA_real_
   prep_na$future_transition_factors[1] <- NA_real_
   set.seed(999)
   result <- sicrcpp:::.sicr_simulate(prepared = prep_na, n = 1, seed = 12345,
                                   progress = FALSE, summary = FALSE,
                                   detailed_export = TRUE)
   expect_identical(golden_hash(result), "577c42784517a9f9e3418ca30cf6a0a8")
   expect_identical(golden_hash(.Random.seed),
                    "dad72b4d2f17e346dd7054331c228ea2")
   expect_equal(prep_na$used_columns, 50)
   # Der XL-Referenzpfad traegt NA ueber die gesamten 250 Spalten weiter,
   # also auch ausserhalb used_col_seq; Schicht 2 folgt Schicht 6 + 7.
   expect_true(all(is.na(result[1:prep_na$claims_count, 51:250, 6])))
   expect_true(all(is.na(result[1:prep_na$claims_count, 51:250, 2])))
})

test_that("sicr Schritt-2-Fallback: nicht-finite/negative Quota_share exakt", {
   old <- options(sicr.engine = "r")
   on.exit(options(old), add = TRUE)
   prep_full <- sicrcpp:::.sicr_prepare(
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
      reinsurance = reinsurance_xmpl)
   run_quota <- function(prep) {
      set.seed(999)
      result <- sicrcpp:::.sicr_simulate(prepared = prep, n = 1, seed = 12345,
                                      progress = FALSE, summary = FALSE,
                                      detailed_export = TRUE)
      list(hash = golden_hash(result), seed = golden_hash(.Random.seed),
           result = result)
   }
   used <- prep_full$used_columns
   outside_col <- used + 1L

   prep_na <- prep_full
   prep_na$quota_share_known[1] <- NA_real_
   r_na <- run_quota(prep_na)
   expect_identical(r_na$hash, "9a473f842b9804ff4325162785aa19dd")
   expect_identical(r_na$seed, "a511dd5df188a5c124ff634d09ec1c83")
   expect_true(is.na(r_na$result[1, outside_col, 7]))
   expect_true(is.na(r_na$result[1, outside_col, 2]))

   prep_nan <- prep_full
   prep_nan$quota_share_known[1] <- NaN
   r_nan <- run_quota(prep_nan)
   expect_identical(r_nan$hash, "148b2cc49533146ed8c6c12f3e6869ea")
   expect_true(is.nan(r_nan$result[1, outside_col, 7]))
   expect_true(is.nan(r_nan$result[1, outside_col, 2]))

   prep_inf <- prep_full
   prep_inf$quota_share_known[1] <- Inf
   r_inf <- run_quota(prep_inf)
   expect_identical(r_inf$hash, "eabfac0103103b56b13cfcfecd9c15d9")
   expect_true(is.nan(r_inf$result[1, outside_col, 7]))
   expect_true(is.nan(r_inf$result[1, outside_col, 2]))

   prep_neg <- prep_full
   prep_neg$quota_share_known[1] <- -0.2
   r_neg <- run_quota(prep_neg)
   expect_identical(r_neg$hash, "a929d62caab2cddd6dc03f5460aa1caa")
   # 0 * negative Quota_share ergibt negative Null ausserhalb used_col_seq;
   # Schicht 2 bleibt exakt (+0 + -0 = +0).
   expect_true(1 / r_neg$result[1, outside_col, 7] == -Inf)
   expect_true(r_neg$result[1, outside_col, 2] == 0)

   prep_negzero <- prep_full
   prep_negzero$quota_share_known[1] <- -0
   r_negzero <- run_quota(prep_negzero)
   expect_identical(r_negzero$hash, "0c7509750320d2d2df911485352fcf72")
   expect_true(1 / r_negzero$result[1, outside_col, 7] == -Inf)

   prep_ibnr <- prep_full
   prep_ibnr$quota_share_ibnr <- rep(NA_real_, length(prep_ibnr$quota_share_ibnr))
   r_ibnr <- run_quota(prep_ibnr)
   expect_identical(r_ibnr$hash, "601a7a2cd7615b0fdc54b186f5b71bb1")
   ibnr_rows <- seq(prep_full$claims_count + 1L, nrow(r_ibnr$result))
   expect_true(all(is.na(r_ibnr$result[ibnr_rows, , 7])))
   expect_true(all(is.na(r_ibnr$result[ibnr_rows, , 2])))
})
