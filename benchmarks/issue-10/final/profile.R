# Profilierung des Abschlussstands fuer die Bewertung verbleibender Hotspots
# (Issue #10, Schritt 5). Rein diagnostisch; aendert keinen Paketcode.
#
# Aufruf (aus dem Repository-Wurzelverzeichnis):
#   R_LIBS_USER=/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-10/final/profile.R \
#       --lib=/tmp/opencode/aktuar3-issue10-s5-final-lib \
#       --out=benchmarks/issue-10/final/profile-after.txt

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) {
   prefix <- paste0("--", name, "=")
   hits <- grep(paste0("^", prefix), args, value = TRUE)
   if (length(hits) == 0L) return(default)
   sub(paste0("^", prefix), "", hits[length(hits)])
}

lib <- arg_value("lib", "")
if (nzchar(lib)) {
   .libPaths(c(normalizePath(lib, mustWork = TRUE), .libPaths()))
}
out <- arg_value("out", "")
if (!nzchar(out)) stop("Bitte --out=<Datei> angeben.")
suppressPackageStartupMessages(library(sicr))

reserve_classes <- c(1, 200001, 400001, 700001, 1400001)
make_prepared <- function(claims_data, annuities) {
   prepare_data(claims_data = claims_data,
                indices = indices_xmpl,
                threshold = 400000,
                first_orig_year = 1989,
                last_orig_year = 2023,
                expected_year_of_growing_large = 3,
                reserve_classes = reserve_classes,
                pool_of_annuities = annuities)
}
extended_claims_data <- make_prepared(claims_data_xmpl,
                                      pool_of_annuities_xmpl)
pools <- generate_pools(extended_claims_data = extended_claims_data,
                        reserve_classes = reserve_classes,
                        years_for_pools = 2014:2023,
                        start_of_tail = 17,
                        end_of_tail = 50,
                        lower_outlier_limit = -Inf,
                        upper_outlier_limit = Inf,
                        pool_of_annuities = pool_of_annuities_xmpl)
large_claims_list <- generate_claims_list(extended_claims_data, 1989, 2023)
history <- generate_history_per_claim(extended_claims_data, "Cl_payment_cal",
                                      1989, 2023)
full_args <- list(
   large_claims_list = large_claims_list, first_orig_year = 1989,
   last_orig_year = 2023, pools = pools, indices = indices_xmpl,
   history = history, exposure = exposure_xmpl,
   years_for_ibnr_pools = 2014:2023,
   active_annuities = active_annuities_xmpl, age_shift = age_shift_xmpl,
   mortality = mortality_xmpl, reinsurance = reinsurance_xmpl)
minimal_args <- list(
   large_claims_list = large_claims_list, first_orig_year = 1989,
   last_orig_year = 2023, pools = pools, indices = indices_xmpl,
   history = history)
future_payments <- matrix(0, nrow = NROW(history), ncol = 250)
future_payments[10, 1:10] <- 1e6

run_sicr <- function(args, n = 5) {
   do.call(sicr, c(args, list(n = n, seed = 12345, progress = FALSE,
                              summary = FALSE, detailed_export = FALSE)))
}

profile_case <- function(stream, name, fn, reps) {
   invisible(fn()) # Warmlauf
   gc()
   path <- tempfile()
   Rprof(path, interval = 0.002, memory.profiling = FALSE)
   for (i in seq_len(reps)) invisible(fn())
   Rprof(NULL)
   summary <- summaryRprof(path)
   unlink(path)
   by_self <- summary$by.self
   by_total <- summary$by.total
   cat(sprintf("\n=== %s (reps=%d) ===\n", name, reps), file = stream)
   cat("Top nach total.time:\n", file = stream)
   write.table(head(by_total, 12L), file = stream, sep = "\t",
               quote = FALSE, col.names = NA)
   cat("\nTop nach self.time:\n", file = stream)
   write.table(head(by_self, 12L), file = stream, sep = "\t",
               quote = FALSE, col.names = NA)
}

stream <- file(out, open = "wt")
on.exit(close(stream), add = TRUE)
cat("Profilierung Abschlussstand; R ", R.version.string,
    "; sicr ", as.character(utils::packageVersion("sicr")),
    "; library ", normalizePath(lib, mustWork = FALSE), "\n",
    sep = "", file = stream)

profile_case(stream, "sicr_full_n5", function() {
   run_sicr(full_args, 5)
}, 5L)
profile_case(stream, "sicr_minimal_n1", function() {
   run_sicr(minimal_args, 1)
}, 100L)
profile_case(stream, "prepare_data_full", function() {
   make_prepared(claims_data_xmpl, pool_of_annuities_xmpl)
}, 30L)
profile_case(stream, "xl_cashflow_future", function() {
   xl_cashflow(future_payments, large_claims_list, history,
               reinsurance_xmpl, indices = indices_xmpl, output = "future")
}, 20L)
profile_case(stream, "xl_cashflow_total", function() {
   xl_cashflow(future_payments, large_claims_list, history,
               reinsurance_xmpl, indices = indices_xmpl, output = "total")
}, 20L)

# Gezielte Zusatzmessung der im Issue genannten Datenvorbereitungs-Helfer
# (nach Schritt 4 bewerten, ggf. als Folge-Issue dokumentieren).
reduced <- reduce_data(claims_data_xmpl, indices_xmpl, 400000)
with_missing <- add_missing_years(reduced, 2023)
with_columns <- add_columns(with_missing)
indexed <- add_indexed_columns(with_columns, indices_xmpl)
micro_cases <- list(
   reduce_data = list(fn = function() reduce_data(claims_data_xmpl, indices_xmpl, 400000),
                      batch = 50L),
   add_missing_years = list(fn = function() add_missing_years(reduced, 2023),
                            batch = 50L),
   add_columns = list(fn = function() add_columns(with_missing), batch = 50L),
   add_indexed_columns = list(fn = function() add_indexed_columns(with_columns, indices_xmpl),
                              batch = 50L),
   filter_large_claims_full = list(fn = function() filter_large_claims(indexed, 400000, 1989, 3),
                                   batch = 10L),
   attach_future_annuities_full = list(fn = function() {
      attach_future_annuities(add_classes(
         filter_large_claims(indexed, 400000, 1989, 3), reserve_classes),
         pool_of_annuities_xmpl)
   }, batch = 10L)
)
cat("\n=== Zusatzmessungen Datenvorbereitung (5 Zeitbloecke je Fall) ===\n",
    file = stream)
for (name in names(micro_cases)) {
   case <- micro_cases[[name]]
   invisible(case$fn())
   times <- numeric(5L)
   for (rep in seq_len(5L)) {
      gc()
      set.seed(12345)
      times[rep] <- system.time({
         for (i in seq_len(case$batch)) invisible(case$fn())
      })[["elapsed"]] / case$batch
   }
   cat(sprintf("%-30s median=%.6f min=%.6f times=%s\n", name,
               stats::median(times), min(times),
               paste(sprintf("%.6f", times), collapse = ",")), file = stream)
}

cat("geschrieben:", out, "\n")
