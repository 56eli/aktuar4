# Measurement harness for issue #1, roadmap item 3, final milestone
# (P2.4 sicr_series setup reuse and remaining P3 items).
# This is a verification tool, not part of the package API.
#
# Usage:
#   R_LIBS_USER=<installed-sicr-lib>:/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-1/step-5/measure.R --label=baseline
#
# The script prints fixed-seed timings with a warm-up run and Rprof() summaries
# for the changed paths and for the full/minimal sicr examples. Use a fresh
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

# ----- payments matrix for the worksheet data preparation case -----
payments <- cbind(all_claims_paid_xmpl,
                  matrix(0, nrow = nrow(all_claims_paid_xmpl), ncol = 250))
reserved <- all_claims_reserved_xmpl

# Baseline implementations used by old libs; candidate libs expose the
# internal helpers and use those instead so both runs time the implementation
# that is actually shipped in their respective library.
pools_sizes_old <- function(pools) {
   reserve_classes <- attr(pools, "reserve_classes")
   start_of_tail <- attr(pools, "start_of_tail")
   n_rc <- length(reserve_classes)
   n_dy <- start_of_tail - 2
   df_pool_sizes <- data.frame(Reserve_class = factor(),
                               Development_year = factor(),
                               Observations = numeric())
   for (rc in n_rc:1) {
      for (dy in 1:n_dy) {
         df_pool_sizes <- rbind(df_pool_sizes,
                                data.frame(Reserve_class = factor(rc),
                                           Development_year = factor(dy + 1),
                                           Observations = NROW(pools[[1]][[rc + 1]][[dy]])))
      }
   }
   df_pool_sizes
}
sheet_data_old <- function(payments, reserved = NULL) {
   years_count <- NROW(payments)
   reserved_vector <- if (is.null(reserved)) {rep(0, years_count)} else {reserved[, years_count]}
   data <- cbind(rowSums(payments[, 1:years_count]),
                 reserved_vector,
                 rowSums(payments[, 1:(years_count + 250)]),
                 rowSums(payments[, (years_count + 1):(years_count + 250)]),
                 payments)
   data <- rbind(colSums(data), data)
   dimnames(data) <- list(c("Dev. years   \u2215   Sum",
                            dimnames(payments)[[1]]),
                          c("Cum. payments",
                            "Reserve",
                            "Ultimate",
                            "Best Estimate",
                            dimnames(payments)[[2]]))
   data
}
ns <- asNamespace("sicr")
pools_sizes <- if (exists(".pools_overview_sizes", envir = ns, inherits = FALSE)) {
   get(".pools_overview_sizes", envir = ns)
} else {
   pools_sizes_old
}
sheet_data <- if (exists(".sicr_sheet_data", envir = ns, inherits = FALSE)) {
   get(".sicr_sheet_data", envir = ns)
} else {
   sheet_data_old
}

run_once <- function(args, n, seed = 12345, detailed = FALSE) {
   set.seed(999)
   do.call(sicr, c(args, list(n = n,
                              seed = seed,
                              progress = FALSE,
                              summary = FALSE,
                              detailed_export = detailed)))
}
run_series <- function(args, n, seed = 12345, progress = FALSE) {
   set.seed(999)
   do.call(sicr_series, c(args, list(n = n,
                                     seed = seed,
                                     progress = progress)))
}

# Warm-up against JIT/cold start effects; not timed.
invisible(run_once(full_args, n = 1, seed = 1))
invisible(run_once(min_args, n = 1, seed = 1))
invisible(run_series(min_args, n = 1, seed = 1))
invisible(run_series(full_args, n = 1, seed = 1))
invisible(generate_xl_indices_per_claim(large_claims_list, reinsurance_xmpl,
                                        indices_xmpl, 1989, 2023))
invisible(pools_sizes(pools))
invisible(sheet_data(payments, reserved))
invisible(plot_pools_overview(pools, large_claims_list))
invisible(add_sicr_worksheet(openxlsx2::wb_workbook(), "warmup",
                             payments, reserved))

measure <- function(name, expr, reps, batch = 1L) {
   eval(expr) # warm-up before timing
   times <- numeric(reps)
   for (i in seq_len(reps)) {
      set.seed(12345)
      elapsed <- system.time(for (j in seq_len(batch)) eval(expr))[["elapsed"]]
      times[i] <- elapsed / batch
   }
   cat(sprintf("%-48s reps=%-3d batch=%-3d median=%.6f min=%.6f times=%s\n",
               name, reps, batch, stats::median(times), min(times),
               paste(sprintf("%.6f", times), collapse = ",")))
   invisible(times)
}

cat("timings (seconds, elapsed; fixed seed 12345, warm-up before timing):\n")
measure("sicr_series minimal n=5",
        quote(run_series(min_args, n = 5)),
        reps = 5, batch = 1)
measure("sicr_series full n=5",
        quote(run_series(full_args, n = 5)),
        reps = 3, batch = 1)
measure("sicr() full example n=5",
        quote(run_once(full_args, n = 5)),
        reps = 3, batch = 1)
measure("sicr() minimal example n=1",
        quote(run_once(min_args, n = 1)),
        reps = 7, batch = 1)
measure("generate_xl_indices_per_claim full",
        quote(generate_xl_indices_per_claim(large_claims_list,
                                            reinsurance_xmpl,
                                            indices_xmpl, 1989, 2023)),
        reps = 10, batch = 20)
measure("pool overview sizes data frame",
        quote(pools_sizes(pools)),
        reps = 10, batch = 100)
measure("worksheet data matrix full example",
        quote(sheet_data(payments, reserved)),
        reps = 10, batch = 100)
measure("plot_pools_overview() full example",
        quote(plot_pools_overview(pools, large_claims_list)),
        reps = 3, batch = 1)
measure("add_sicr_worksheet() full example",
        quote(add_sicr_worksheet(openxlsx2::wb_workbook(), "s",
                                 payments, reserved)),
        reps = 3, batch = 1)

# ----- Rprof summary for repeated sicr_series calls -----
profile_path <- tempfile(fileext = ".out")
invisible(run_series(full_args, n = 3))
Rprof(profile_path, interval = 0.01, line.profiling = FALSE)
for (i in seq_len(2)) {
   set.seed(12345)
   invisible(run_series(full_args, n = 3))
}
Rprof(NULL)
profile <- summaryRprof(profile_path)
unlink(profile_path)

cat("\nRprof sicr_series full n=3 x2, top 15 by self time:\n")
by_self <- profile$by.self
by_self <- by_self[order(by_self$self.time, decreasing = TRUE), , drop = FALSE]
print(utils::head(by_self, 15))

# ----- Rprof summary for repeated XL index preparation -----
profile_path <- tempfile(fileext = ".out")
invisible(generate_xl_indices_per_claim(large_claims_list, reinsurance_xmpl,
                                        indices_xmpl, 1989, 2023))
Rprof(profile_path, interval = 0.01, line.profiling = FALSE)
for (i in seq_len(30)) {
   set.seed(12345)
   invisible(generate_xl_indices_per_claim(large_claims_list, reinsurance_xmpl,
                                           indices_xmpl, 1989, 2023))
}
Rprof(NULL)
profile <- summaryRprof(profile_path)
unlink(profile_path)

cat("\nRprof generate_xl_indices_per_claim x30, top 12 by self time:\n")
by_self <- profile$by.self
by_self <- by_self[order(by_self$self.time, decreasing = TRUE), , drop = FALSE]
print(utils::head(by_self, 12))
