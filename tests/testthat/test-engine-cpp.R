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

run_engine <- function(engine, args, n, seed, detailed_export = FALSE) {
   old <- options(sicr.engine = engine)
   on.exit(options(old), add = TRUE)
   set.seed(999)
   result <- do.call(sicr, c(args, list(
      n = n, seed = seed, progress = FALSE, summary = FALSE,
      detailed_export = detailed_export)))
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

full_ibnr_args <- c(full_min_args, list(
   exposure = exposure_xmpl,
   years_for_ibnr_pools = 2014:2023))

reinsurance_envelope_args <- c(
   full_envelope_args,
   list(reinsurance = reinsurance_xmpl))

biting_reinsurance <- reinsurance_xmpl
biting_reinsurance$Priority <- 0
biting_reinsurance$Limit <- 5e5
biting_reinsurance$Quota_share <- 0.3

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

test_that("cpp engine matches R engine for known claims with XL reinsurance", {
   stats_env <- getFromNamespace(".sicr_engine_stats", "sicrcpp")
   max_rel <- c(layer2 = 0, layer6 = 0)
   for (seed in c(12345, 42)) {
      for (n in c(1, 7)) {
         stats_env$cpp <- 0L
         r <- run_engine("r", reinsurance_envelope_args, n = n, seed = seed)
         cpp <- run_engine("cpp", reinsurance_envelope_args, n = n, seed = seed)
         expect_gt(stats_env$cpp, 0L)
         expect_equal(cpp$result, r$result, tolerance = 1e-12)
         expect_identical(dimnames(cpp$result), dimnames(r$result))
         expect_identical(attr(cpp$result, "ibnr_list"),
                          attr(r$result, "ibnr_list"))
         expect_identical(names(attributes(cpp$result)),
                          names(attributes(r$result)))
         expect_identical(cpp$seed, r$seed)
         for (layer in c(2L, 6L)) {
            rel <- max(abs(cpp$result[, , layer] - r$result[, , layer])) /
               max(abs(r$result[, , layer]))
            expect_lt(rel, 1e-12)
            key <- paste0("layer", layer)
            max_rel[[key]] <- max(max_rel[[key]], rel)
         }
      }
   }
   cat(sprintf("Reinsurance max relative difference: layer 2 = %.3e, layer 6 = %.3e\n",
               max_rel[["layer2"]], max_rel[["layer6"]]))
})

test_that("cpp engine handles zero future payments and zero quota share", {
   reins_zero <- reinsurance_xmpl
   reins_zero$Quota_share[reins_zero$Origin_year == 2019] <- 0
   args <- reinsurance_envelope_args
   args$large_claims_list <- args$large_claims_list
   args$large_claims_list$Dev_year_since_large[1] <- 51
   args$reinsurance <- reins_zero
   for (seed in c(12345, 42)) {
      r <- run_engine("r", args, n = 7, seed = seed)
      cpp <- run_engine("cpp", args, n = 7, seed = seed)
      expect_equal(cpp$result, r$result, tolerance = 1e-12)
      expect_identical(cpp$seed, r$seed)
   }
})

test_that("cpp engine summary text matches R engine", {
   run_summary <- function(engine) {
      old <- options(sicr.engine = engine)
      on.exit(options(old), add = TRUE)
      set.seed(999)
      text <- capture.output(
         result <- do.call(sicr, c(
            reinsurance_envelope_args,
            list(n = 7, seed = 12345, progress = FALSE, summary = TRUE))))
      list(result = result, text = text, seed = .Random.seed)
   }
   # Printed numbers are rounded, so this is looser than the 1e-12 result checks.
   compare_text <- function(a, b, tol = 1e-8) {
      expect_identical(length(a), length(b))
      pattern <- "-?[0-9]+(?:\\.[0-9]{3})*(?:,[0-9]+)?(?:[eE][+-]?[0-9]+)?"
      for (i in seq_along(a)) {
         if (identical(a[i], b[i])) next
         numbers_a <- regmatches(a[i], gregexpr(pattern, a[i], perl = TRUE))[[1]]
         numbers_b <- regmatches(b[i], gregexpr(pattern, b[i], perl = TRUE))[[1]]
         expect_identical(gsub(pattern, "<num>", a[i], perl = TRUE),
                          gsub(pattern, "<num>", b[i], perl = TRUE))
         expect_identical(length(numbers_a), length(numbers_b))
         values_a <- as.numeric(gsub(",", ".",
                                     gsub(".", "", numbers_a, fixed = TRUE),
                                     fixed = TRUE))
         values_b <- as.numeric(gsub(",", ".",
                                     gsub(".", "", numbers_b, fixed = TRUE),
                                     fixed = TRUE))
         expect_equal(values_a, values_b, tolerance = tol)
      }
   }
   r <- run_summary("r")
   cpp <- run_summary("cpp")
   compare_text(r$text, cpp$text)
   expect_equal(cpp$result, r$result, tolerance = 1e-12)
   expect_identical(cpp$seed, r$seed)
})

test_that("cpp engine matches R engine for IBNR with and without reinsurance", {
   stats_env <- getFromNamespace(".sicr_engine_stats", "sicrcpp")
   cases <- list(
      without_reinsurance = full_ibnr_args,
      with_reinsurance = c(full_ibnr_args,
                           list(reinsurance = reinsurance_xmpl)))
   for (args in cases) {
      for (seed in c(12345, 42)) {
         for (n in c(1, 5)) {
            stats_env$cpp <- 0L
            r <- run_engine("r", args, n = n, seed = seed)
            cpp <- run_engine("cpp", args, n = n, seed = seed)
            expect_gt(stats_env$cpp, 0L)
            expect_gt(NROW(attr(cpp$result, "ibnr_list")), 0L)
            claims_n <- NROW(large_claims_list)
            expect_true(any(
               cpp$result[(claims_n + 1):dim(cpp$result)[1], , 1] != 0))
            expect_equal(cpp$result, r$result, tolerance = 1e-12)
            expect_identical(dimnames(cpp$result), dimnames(r$result))
            expect_identical(attr(cpp$result, "ibnr_list"),
                             attr(r$result, "ibnr_list"))
            expect_identical(names(attributes(cpp$result)),
                             names(attributes(r$result)))
            expect_identical(cpp$seed, r$seed)
         }
      }
   }
})

test_that("cpp engine matches R engine for IBNR with biting XL reinsurance", {
   stats_env <- getFromNamespace(".sicr_engine_stats", "sicrcpp")
   args <- c(full_ibnr_args, list(reinsurance = biting_reinsurance))
   for (seed in c(12345, 42)) {
      for (n in c(1, 5)) {
         stats_env$cpp <- 0L
         r <- run_engine("r", args, n = n, seed = seed)
         cpp <- run_engine("cpp", args, n = n, seed = seed)
         expect_gt(stats_env$cpp, 0L)
         expect_equal(cpp$result, r$result, tolerance = 1e-12)
         expect_identical(dimnames(cpp$result), dimnames(r$result))
         expect_identical(attr(cpp$result, "ibnr_list"),
                          attr(r$result, "ibnr_list"))
         expect_identical(cpp$seed, r$seed)
      }
   }
})

test_that("cpp reinsurance progress branch matches R engine", {
   run_progress <- function(engine, args) {
      old <- options(sicr.engine = engine)
      on.exit(options(old), add = TRUE)
      set.seed(999)
      capture.output(result <- do.call(sicr, c(
         args,
         list(n = 2, seed = 12345, progress = TRUE, summary = FALSE))))
      list(result = result, seed = .Random.seed)
   }
   r <- run_progress("r", reinsurance_envelope_args)
   cpp <- run_progress("cpp", reinsurance_envelope_args)
   expect_equal(cpp$result, r$result, tolerance = 1e-12)
   expect_identical(cpp$seed, r$seed)

   ibnr_args <- c(full_ibnr_args, list(reinsurance = reinsurance_xmpl))
   r <- run_progress("r", ibnr_args)
   cpp <- run_progress("cpp", ibnr_args)
   expect_equal(cpp$result, r$result, tolerance = 1e-12)
   expect_identical(cpp$seed, r$seed)
})

test_that("cpp engine matches R engine for full example with annuities and IBNR", {
   stats_env <- getFromNamespace(".sicr_engine_stats", "sicrcpp")
   for (seed in c(12345, 42)) {
      for (n in c(1, 5)) {
         stats_env$cpp <- 0L
         r <- run_engine("r", full_args, n = n, seed = seed)
         cpp <- run_engine("cpp", full_args, n = n, seed = seed)
         expect_gt(stats_env$cpp, 0L)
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

test_that("cpp engine matches R engine for active or future annuities alone", {
   stats_env <- getFromNamespace(".sicr_engine_stats", "sicrcpp")
   pools_no_future <- pools
   pools_no_future[3] <- list(NULL)
   active_only <- full_args
   active_only$pools <- pools_no_future
   future_only <- full_args
   future_only$active_annuities <- NULL
   no_reinsurance <- function(args) {
      args$reinsurance <- NULL
      args
   }
   cases <- list(
      active_only,
      no_reinsurance(active_only),
      future_only,
      no_reinsurance(future_only)
   )
   for (args in cases) {
      for (seed in c(12345, 42)) {
         stats_env$cpp <- 0L
         r <- run_engine("r", args, n = 3, seed = seed)
         cpp <- run_engine("cpp", args, n = 3, seed = seed)
         expect_gt(stats_env$cpp, 0L)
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

test_that("detailed_export stays on R and is identical for both engine settings", {
   stats_env <- getFromNamespace(".sicr_engine_stats", "sicrcpp")
   for (args in list(full_args, full_envelope_args)) {
      stats_env$cpp <- 0L
      r <- run_engine("r", args, n = 2, seed = 12345,
                      detailed_export = TRUE)
      cpp <- run_engine("cpp", args, n = 2, seed = 12345,
                        detailed_export = TRUE)
      expect_identical(stats_env$cpp, 0L)
      expect_identical(cpp$result, r$result)
      expect_identical(cpp$seed, r$seed)
      expect_identical(cpp, r)
   }
})

test_that("cpp engine falls back for non-Rejection sample.kind", {
   stats_env <- getFromNamespace(".sicr_engine_stats", "sicrcpp")
   old_kind <- RNGkind()
   on.exit(suppressWarnings(RNGkind(kind = old_kind[1],
                                    normal.kind = old_kind[2],
                                    sample.kind = old_kind[3])),
           add = TRUE)
   suppressWarnings(RNGkind(sample.kind = "Rounding"))
   args <- c(full_ibnr_args, list(reinsurance = reinsurance_xmpl))
   stats_env$cpp <- 0L
   r <- run_engine("r", args, n = 2, seed = 12345)
   cpp <- run_engine("cpp", args, n = 2, seed = 12345)
   expect_identical(stats_env$cpp, 0L)
   expect_identical(cpp$result, r$result)
   expect_identical(cpp$seed, r$seed)
   expect_identical(cpp, r)
})

test_that("IBNR precheck rejects invalid pools, shifts and calendar years", {
   prep <- sicrcpp:::.sicr_prepare(
      large_claims_list = large_claims_list,
      first_orig_year = 1989,
      last_orig_year = 2023,
      pools = pools,
      indices = indices_xmpl,
      history = history,
      exposure = exposure_xmpl,
      years_for_ibnr_pools = 2014:2023,
      reinsurance = reinsurance_xmpl)
   expect_true(sicrcpp:::.sicr_ibnr_cpp_precheck(prep))
   expect_true(sicrcpp:::.sicr_cpp_eligible(prep, 1))

   prep_empty <- prep
   first_dev <- prep$ibnr_list$Dev_year_of_growing_large[1]
   prep_empty$ibnr_pools[[first_dev - 1L]] <- integer(0)
   expect_false(sicrcpp:::.sicr_ibnr_cpp_precheck(prep_empty))
   expect_false(sicrcpp:::.sicr_cpp_eligible(prep_empty, 1))

   prep_shift <- prep
   pool <- prep$ibnr_pools[[first_dev - 1L]]
   member <- pool[1]
   prep_shift$large_claims_list$Origin_year[member] <-
      prep$ibnr_list$Origin_year[1] + 1
   expect_false(sicrcpp:::.sicr_ibnr_cpp_precheck(prep_shift))
   expect_false(sicrcpp:::.sicr_cpp_eligible(prep_shift, 1))

   prep_cal <- prep
   prep_cal$indices <- prep_cal$indices[
      prep_cal$indices$Calendar_year != 2020L, , drop = FALSE]
   expect_false(sicrcpp:::.sicr_ibnr_cpp_precheck(prep_cal))
   expect_false(sicrcpp:::.sicr_cpp_eligible(prep_cal, 1))
})

test_that("cpp engine counter records only envelope dispatches", {
   stats_env <- getFromNamespace(".sicr_engine_stats", "sicrcpp")
   stats_env$cpp <- 0L
   run_engine("cpp", full_envelope_args, n = 1, seed = 12345)
   expect_identical(stats_env$cpp, 1L)

   stats_env$cpp <- 0L
   run_engine("cpp", full_args, n = 1, seed = 12345,
              detailed_export = TRUE)
   expect_identical(stats_env$cpp, 0L)
})

test_that("annuity precheck rejects duplicate claim ids, non-finite probs and bad pool indices", {
   prep <- sicrcpp:::.sicr_prepare(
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
   expect_true(sicrcpp:::.sicr_annuity_cpp_precheck(prep))
   expect_true(sicrcpp:::.sicr_cpp_eligible(prep, 1))

   prep_dup <- prep
   prep_dup$large_claims_list$Claim_id[2] <-
      prep_dup$large_claims_list$Claim_id[1]
   expect_false(sicrcpp:::.sicr_annuity_cpp_precheck(prep_dup))
   expect_false(sicrcpp:::.sicr_cpp_eligible(prep_dup, 1))

   prep_prob <- prep
   prep_prob$active_annuities_probabilities[1, 1] <- Inf
   expect_false(sicrcpp:::.sicr_annuity_cpp_precheck(prep_prob))
   expect_false(sicrcpp:::.sicr_cpp_eligible(prep_prob, 1))

   prep_future_prob <- prep
   prep_future_prob$future_annuities_probabilities[1, 1] <- NaN
   expect_false(sicrcpp:::.sicr_annuity_cpp_precheck(prep_future_prob))
   expect_false(sicrcpp:::.sicr_cpp_eligible(prep_future_prob, 1))

   prep_pool <- prep
   pool_count <- nrow(prep_pool$future_annuities_payments)
   prep_pool$pools_as_matrix[[2]][1, 3] <- pool_count + 1
   expect_false(sicrcpp:::.sicr_annuity_cpp_precheck(prep_pool))
   expect_false(sicrcpp:::.sicr_cpp_eligible(prep_pool, 1))
})

test_that("cpp engine result is bit-identical to the pre-restructure kernel", {
   # Hashes from the C++ engine before the kernel was split into functions
   # (cl1/cpp-kern, c7b0def), n = 20, seed 12345; they also pin the RNG draw count.
   cpp <- run_engine("cpp", full_args, n = 20, seed = 12345)
   expect_identical(golden_hash(cpp$result), "c9ca29e12e7f1625b83776dd319ff931")
   expect_identical(golden_hash(cpp$seed), "61fa4932621538e73991e3f39ddbd423")
})

test_that("cpp progress callback does not change results or RNG state", {
   old <- options(sicr.engine = "cpp")
   on.exit(options(old), add = TRUE)
   set.seed(999)
   result_quiet <- do.call(sicr, c(
      full_args,
      list(n = 20, seed = 12345, progress = FALSE, summary = FALSE)))
   seed_quiet <- .Random.seed
   set.seed(999)
   output <- capture.output(
      result_progress <- do.call(sicr, c(
         full_args,
         list(n = 20, seed = 12345, progress = TRUE, summary = FALSE))))
   seed_progress <- .Random.seed
   expect_identical(result_progress, result_quiet)
   expect_identical(seed_progress, seed_quiet)
   expect_true(any(grepl("20 of 20", output, fixed = TRUE)))
})

test_that("progress hook gets each update in both engines and leaves results unchanged", {
   for (engine in c("cpp", "r")) {
      seen <- list()
      old <- options(sicr.engine = engine,
                     sicr.progress_hook = function(done, n) seen[[length(seen) + 1]] <<- c(done, n))
      quiet <- do.call(sicr, c(full_args, list(n = 4, seed = 12345, progress = FALSE, summary = FALSE)))
      expect_length(seen, 0)
      capture.output(hooked <- do.call(sicr, c(full_args,
         list(n = 4, seed = 12345, progress = TRUE, summary = FALSE))))
      options(old)
      done <- vapply(seen, `[`, numeric(1), 1)
      expect_identical(hooked, quiet, info = engine)
      # n = 4: beide Engines melden jede Realisierung (C++-Takt max(1, n %/% 100) = 1).
      expect_equal(done, 1:4, info = engine)
      expect_equal(vapply(seen, `[`, numeric(1), 2), rep(4, 4), info = engine)
   }
})

test_that("cpp step timings have expected names and values", {
   run_engine("cpp", full_args, n = 5, seed = 12345)
   step_seconds <- sicrcpp:::.sicr_engine_stats$step_seconds
   expect_identical(
      names(step_seconds),
      c("known", "active_annuities", "future_annuities",
        "aggregation", "xl", "ibnr"))
   expect_true(all(is.finite(step_seconds)))
   expect_true(all(step_seconds >= 0))
   expect_gt(step_seconds[["xl"]], 0)
   run_engine("r", full_args, n = 2, seed = 12345)
   expect_null(sicrcpp:::.sicr_engine_stats$step_seconds)
})

test_that("cpp kernel calls progress every progress_every and at n", {
   captured <- NULL
   original <- getFromNamespace("sicr_sim_known_cpp", "sicrcpp")
   testthat::local_mocked_bindings(
      sicr_sim_known_cpp = function(known, xl, ibnr, annuities, n,
                                    progress, progress_every) {
         captured <<- list(
            known = known, xl = xl, ibnr = ibnr, annuities = annuities,
            n = n, progress = progress, progress_every = progress_every)
         original(known, xl, ibnr, annuities, n, progress, progress_every)
      },
      .package = "sicrcpp"
   )
   run_engine("cpp", full_args, n = 3, seed = 12345)
   expect_false(is.null(captured))
   calls <- integer(0)
   call_args <- captured
   call_args$n <- 7L
   call_args$progress <- function(done) {
      calls <<- c(calls, done)
   }
   call_args$progress_every <- 3L
   do.call(sicrcpp:::sicr_sim_known_cpp, call_args)
   expect_identical(calls, c(3L, 6L, 7L))
})
