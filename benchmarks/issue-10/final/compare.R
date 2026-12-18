# Bitgleicher Verifikationslauf fuer Issue #10, Schritt 5 (Abschluss).
# Misst je Szenario Golden-Hashes (serialize v2, md5) fuer Ergebnis,
# .Random.seed, Konsolenausgabe, Warnungen und Fehler (inklusive
# conditionMessage/conditionCall/Klasse). Damit werden Werte, Attribute,
# Dimnames, Klassen, Warnungs-/Fehlertexte, Aufrufkontexte und der
# RNG-Ziehungsstrom zwischen Legacy 1.1.1, Ausgangsstand 45ac75f und dem
# Abschlussstand verglichen.
#
# Aufruf (Arbeitsmodus, schreibt eine TSV mit Hashes):
#   R_LIBS_USER=/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-10/final/compare.R \
#       --lib=<lib> --out=benchmarks/issue-10/final/compare-final.tsv
#
# Aufruf (Vergleichsmodus, vergleicht Kandidaten gegen eine Referenz):
#   R_LIBS_USER=/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-10/final/compare.R \
#       --reference=benchmarks/issue-10/final/compare-final.tsv \
#       --candidate-legacy=benchmarks/issue-10/final/compare-legacy.tsv \
#       --candidate-baseline=benchmarks/issue-10/final/compare-baseline.tsv
#   Exit-Code 0 = alle Zeilen/Spalten identisch, 1 = mindestens ein Unterschied.

args <- commandArgs(trailingOnly = TRUE)

arg_values <- function(name) {
   prefix <- paste0("--", name, "=")
   hits <- grep(paste0("^", prefix), args, value = TRUE)
   sub(paste0("^", prefix), "", hits)
}

arg_value <- function(name, default = NULL) {
   values <- arg_values(name)
   if (length(values) == 0L) return(default)
   values[length(values)]
}

has_flag <- function(name) {
   paste0("--", name) %in% args ||
      any(grepl(paste0("^--", name, "="), args))
}

# ---------------------------------------------------------------------------
# Vergleichsmodus
# ---------------------------------------------------------------------------
if (has_flag("reference")) {
   reference_file <- arg_value("reference")
   candidate_files <- c(arg_values("candidate"),
                        arg_values("candidate-legacy"),
                        arg_values("candidate-baseline"))
   candidate_files <- candidate_files[nzchar(candidate_files)]
   if (!nzchar(reference_file) || length(candidate_files) == 0L) {
      stop("Bitte --reference=<tsv> und mindestens einen --candidate=<tsv> angeben.")
   }
   read_tsv_lines <- function(path) {
      lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
      split_line <- function(line) {
         parts <- strsplit(line, "\t", fixed = TRUE)[[1L]]
         # Die letzte Spalte ist ein Sentinel, damit leere Endfelder erhalten
         # bleiben (strsplit laesst leere Felder am Zeilenende sonst weg).
         parts[-length(parts)]
      }
      header <- split_line(lines[1L])
      fields <- lapply(lines[-1L], split_line)
      names(fields) <- vapply(fields, `[[`, "", 1L)
      list(header = header, fields = fields)
   }
   reference <- read_tsv_lines(reference_file)
   out_file <- arg_value("out")
   report <- character()
   all_ok <- TRUE
   for (candidate_file in candidate_files) {
      candidate <- read_tsv_lines(candidate_file)
      ref_names <- names(reference$fields)
      cand_names <- names(candidate$fields)
      missing_names <- setdiff(ref_names, cand_names)
      extra_names <- setdiff(cand_names, ref_names)
      diffs <- character()
      for (scenario in intersect(ref_names, cand_names)) {
         ref_row <- reference$fields[[scenario]]
         cand_row <- candidate$fields[[scenario]]
         if (length(ref_row) != length(reference$header) ||
             length(cand_row) != length(candidate$header)) {
            diffs <- c(diffs, paste0(scenario, ": Spaltenanzahl unterschiedlich"))
            next
         }
         names(ref_row) <- reference$header
         names(cand_row) <- candidate$header
         for (column in setdiff(reference$header, "scenario")) {
            if (!identical(ref_row[[column]], cand_row[[column]])) {
               truncate_value <- function(value, width = 120L) {
                  if (nchar(value) > width) {
                     paste0(substr(value, 1L, width), "...[",
                            nchar(value), " Zeichen]")
                  } else value
               }
               diffs <- c(diffs, sprintf("%s [%s]: reference=%s candidate=%s",
                                         scenario, column,
                                         truncate_value(ref_row[[column]]),
                                         truncate_value(cand_row[[column]])))
            }
         }
      }
      ok <- length(diffs) == 0L && length(missing_names) == 0L &&
         length(extra_names) == 0L
      all_ok <- all_ok && ok
      report <- c(report, sprintf(
         "%s: %s (Szenarien reference=%d candidate=%d, Unterschiede=%d, fehlend=%d, zusaetzlich=%d)",
         basename(candidate_file), if (ok) "IDENTISCH" else "ABWEICHEND",
         length(ref_names), length(cand_names), length(diffs),
         length(missing_names), length(extra_names)))
      if (length(missing_names) > 0L) {
         report <- c(report, paste0("  fehlende Szenarien: ",
                                    paste(missing_names, collapse = ", ")))
      }
      if (length(extra_names) > 0L) {
         report <- c(report, paste0("  zusaetzliche Szenarien: ",
                                    paste(extra_names, collapse = ", ")))
      }
      if (length(diffs) > 0L) {
         report <- c(report, paste0("  ", diffs))
      }
   }
   report <- c(sprintf("Referenz: %s (%d Szenarien)",
                       basename(reference_file), length(reference$fields)),
               report)
   if (!is.null(out_file) && nzchar(out_file)) {
      writeLines(report, out_file)
   }
   cat(paste(report, collapse = "\n"), "\n")
   quit(save = "no", status = if (all_ok) 0L else 1L)
}

# ---------------------------------------------------------------------------
# Arbeitsmodus
# ---------------------------------------------------------------------------
lib <- arg_value("lib", "")
if (nzchar(lib)) {
   .libPaths(c(normalizePath(lib, mustWork = TRUE), .libPaths()))
}
suppressPackageStartupMessages(library(sicr))

out_file <- arg_value("out")
if (is.null(out_file)) {
   stop("Bitte --lib=<Pfad> und --out=<Datei> angeben oder --reference verwenden.")
}

golden_hash <- function(x) {
   path <- tempfile()
   on.exit(unlink(path), add = TRUE)
   writeBin(serialize(x, NULL, version = 2L), path)
   unname(tools::md5sum(path))
}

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
make_pools <- function(extended_claims_data, annuities) {
   generate_pools(extended_claims_data = extended_claims_data,
                  reserve_classes = reserve_classes,
                  years_for_pools = 2014:2023,
                  start_of_tail = 17,
                  end_of_tail = 50,
                  lower_outlier_limit = -Inf,
                  upper_outlier_limit = Inf,
                  pool_of_annuities = annuities)
}

extended_claims_data <- make_prepared(claims_data_xmpl, pool_of_annuities_xmpl)
extended_minimal_data <- make_prepared(minimal_claims_data_xmpl,
                                       minimal_pool_of_annuities_xmpl)
pools <- make_pools(extended_claims_data, pool_of_annuities_xmpl)
pools_minimal <- make_pools(extended_minimal_data,
                            minimal_pool_of_annuities_xmpl)
large_claims_list <- generate_claims_list(extended_claims_data, 1989, 2023)
large_claims_list_minimal <- generate_claims_list(extended_minimal_data,
                                                  1989, 2023)
history <- generate_history_per_claim(extended_claims_data, "Cl_payment_cal",
                                      1989, 2023)
history_minimal <- generate_history_per_claim(extended_minimal_data,
                                              "Cl_payment_cal", 1989, 2023)

indexed_full <- add_indexed_columns(
   add_columns(add_missing_years(
      reduce_data(claims_data_xmpl, indices_xmpl, 400000), 2023)),
   indices_xmpl)
indexed_minimal <- add_indexed_columns(
   add_columns(add_missing_years(
      reduce_data(minimal_claims_data_xmpl, indices_xmpl, 400000), 2023)),
   indices_xmpl)
filtered_full <- filter_large_claims(indexed_full, 400000, 1989, 3)
filtered_minimal <- filter_large_claims(indexed_minimal, 400000, 1989, 3)
classified_full <- add_classes(filtered_full, reserve_classes)
classified_minimal <- add_classes(filtered_minimal, reserve_classes)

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
noann_args <- full_args
noann_args$active_annuities <- NULL
noann_args$age_shift <- NULL
noann_args$mortality <- NULL
no_reinsurance_args <- full_args
no_reinsurance_args$reinsurance <- NULL
no_ibnr_idx <- which(large_claims_list$Dev_year_of_growing_large == 1)
no_ibnr_args <- full_args
no_ibnr_args$large_claims_list <- large_claims_list[no_ibnr_idx, , drop = FALSE]
no_ibnr_args$history <- history[no_ibnr_idx, , drop = FALSE]
no_ibnr_args$years_for_ibnr_pools <- NULL
pools_bad <- pools
attr(pools_bad, "index_year") <- attr(pools, "index_year") + 1L
pools_bad_args <- full_args
pools_bad_args$pools <- pools_bad

# Direkte Aufrufe mit expliziten Argumenten halten conditionCall stabil und
# unabhaengig von der Implementierung (do.call mit Funktionsobjekt wuerde den
# Funktionskoerper in den Call schreiben).
call_sicr <- function(n, seed, detailed, args, progress = FALSE,
                      summary = FALSE) {
   sicr(n = n,
        large_claims_list = args$large_claims_list,
        first_orig_year = args$first_orig_year,
        last_orig_year = args$last_orig_year,
        pools = args$pools,
        indices = args$indices,
        history = args$history,
        exposure = args$exposure,
        years_for_ibnr_pools = args$years_for_ibnr_pools,
        active_annuities = args$active_annuities,
        age_shift = args$age_shift,
        mortality = args$mortality,
        reinsurance = args$reinsurance,
        seed = seed,
        progress = progress,
        summary = summary,
        detailed_export = detailed)
}

call_series <- function(n, seed, args, columns = c("Claim_payments"),
                        drop_ibnr_claims = TRUE, progress = FALSE) {
   sicr_series(n = n,
               columns = columns,
               drop_ibnr_claims = drop_ibnr_claims,
               large_claims_list = args$large_claims_list,
               first_orig_year = args$first_orig_year,
               last_orig_year = args$last_orig_year,
               pools = args$pools,
               indices = args$indices,
               history = args$history,
               exposure = args$exposure,
               years_for_ibnr_pools = args$years_for_ibnr_pools,
               active_annuities = args$active_annuities,
               age_shift = args$age_shift,
               mortality = args$mortality,
               reinsurance = args$reinsurance,
               seed = seed,
               progress = progress)
}

payments_active <- generate_annuity_payments(active_annuities_xmpl, 2023)
payments_pool_future <- generate_annuity_payments(pool_of_annuities_xmpl,
                                                   2023,
                                                   indices = indices_xmpl,
                                                   future_annuities = TRUE)
probs_active <- generate_annuity_probabilities(active_annuities_xmpl,
                                               mortality_xmpl,
                                               age_shift_xmpl)
set.seed(12345)
rolled_random <- roll_out_annuity(payments_active, probs_active,
                                  stop.at = "random_death_year")
rolled_end <- roll_out_annuity(payments_active, probs_active,
                               stop.at = "end_of_probs")
set.seed(12345)
rolled_active <- roll_out_active_annuities(payments_active, probs_active,
                                           active_annuities_xmpl,
                                           large_claims_list)
annuities_prediction <- generate_annuities_prediction(
   active_annuities_xmpl, rolled_random, 1989, 2023)

future_payments <- matrix(0, nrow = NROW(history), ncol = 250)
future_payments[10, 1:10] <- 1e6
future_sparse <- matrix(0, nrow = NROW(history), ncol = 250)
future_sparse[1, 1:5] <- c(1e6, -2e5, 3e5, 0, 1e5)
future_sparse[3, 1:10] <- 5e5
future_sparse[2, 7] <- 1e6
xl_indices <- generate_xl_indices_per_claim(large_claims_list,
                                            reinsurance_xmpl, indices_xmpl,
                                            1989, 2023)

nonfinite_pay <- active_annuities_xmpl[1:4, , drop = FALSE]
nonfinite_pay$Annuity_id <- 1:4
nonfinite_pay$Annual_payment <- c(NA_real_, Inf, 100, 100)
nonfinite_pay$Dynamic <- c(0, 0, NA_real_, Inf)

duplicated_claims <- rbind(minimal_claims_data_xmpl[1, ],
                           minimal_claims_data_xmpl)
factor_claims <- minimal_claims_data_xmpl
factor_claims$Claim_id <- factor(factor_claims$Claim_id)
fractional_claims <- minimal_claims_data_xmpl
fractional_claims$Calendar_year[1] <- fractional_claims$Calendar_year[1] + 0.5
na_claims <- minimal_claims_data_xmpl
na_claims$Claim_id[1] <- NA_character_

more5_pool <- data.frame(Claim_id = rep("A", 7),
                         Entering_year = rep(2009L, 7),
                         Annuity_id = letters[1:7],
                         stringsAsFactors = FALSE)
annuity_low <- minimal_active_annuities_xmpl[1, , drop = FALSE]
annuity_low$Birth_year <- 1800

scenarios <- list()
add_case <- function(name, fn) {
   if (!is.null(scenarios[[name]])) stop("Doppeltes Szenario: ", name)
   scenarios[[name]] <<- fn
}

# Datenpfad
add_case("prepare_data_full", function() {
   make_prepared(claims_data_xmpl, pool_of_annuities_xmpl)
})
add_case("prepare_data_minimal", function() {
   make_prepared(minimal_claims_data_xmpl, minimal_pool_of_annuities_xmpl)
})
add_case("generate_claims_list_full", function() {
   generate_claims_list(extended_claims_data, 1989, 2023)
})
add_case("generate_claims_list_minimal", function() {
   generate_claims_list(extended_minimal_data, 1989, 2023)
})
add_case("generate_pools_full", function() {
   make_pools(extended_claims_data, pool_of_annuities_xmpl)
})
add_case("generate_pools_minimal", function() {
   make_pools(extended_minimal_data, minimal_pool_of_annuities_xmpl)
})
add_case("generate_history_per_claim_full", function() {
   generate_history_per_claim(extended_claims_data, "Cl_payment_cal",
                              1989, 2023)
})
add_case("generate_history_per_claim_minimal", function() {
   generate_history_per_claim(extended_minimal_data, "Cl_payment_cal",
                              1989, 2023)
})
add_case("pools2matrix_full", function() {
   sicr:::pools2matrix(pools)
})
add_case("pools2matrix_minimal", function() {
   sicr:::pools2matrix(pools_minimal)
})
add_case("prepare_ibnr_full", function() {
   prepare_ibnr(large_claims_list, 1989, 2023, exposure_xmpl, 2014:2023)
})
add_case("prepare_ibnr_minimal", function() {
   prepare_ibnr(large_claims_list_minimal, 1989, 2023, exposure_xmpl,
                2014:2023)
})
add_case("filter_large_claims_full", function() {
   filter_large_claims(indexed_full, 400000, 1989, 3)
})
add_case("filter_large_claims_minimal", function() {
   filter_large_claims(indexed_minimal, 400000, 1989, 3)
})
add_case("attach_future_annuities_full", function() {
   attach_future_annuities(classified_full, pool_of_annuities_xmpl)
})
add_case("attach_future_annuities_minimal", function() {
   attach_future_annuities(classified_minimal,
                           minimal_pool_of_annuities_xmpl)
})
add_case("attach_future_annuities_warning_more5", function() {
   attach_future_annuities(classified_full, more5_pool)
})
add_case("claims_data_ok_valid", function() {
   claims_data_ok(claims_data_xmpl, 2023)
})
add_case("claims_data_ok_duplicated", function() {
   claims_data_ok(duplicated_claims, 2023)
})
add_case("claims_data_ok_factor_id", function() {
   claims_data_ok(factor_claims, 2023)
})
add_case("claims_data_ok_fractional_year", function() {
   claims_data_ok(fractional_claims, 2023)
})
add_case("claims_data_ok_na_id", function() {
   claims_data_ok(na_claims, 2023)
})

# Annuitaeten-Helfer
add_case("generate_annuity_payments_active", function() {
   generate_annuity_payments(active_annuities_xmpl, 2023)
})
add_case("generate_annuity_payments_pool_future", function() {
   generate_annuity_payments(pool_of_annuities_xmpl, 2023,
                             indices = indices_xmpl,
                             future_annuities = TRUE)
})
add_case("generate_annuity_payments_nonfinite", function() {
   generate_annuity_payments(nonfinite_pay, last_orig_year = 2023)
})
add_case("generate_annuity_probabilities_active", function() probs_active)
add_case("generate_annuity_probabilities_pool", function() {
   generate_annuity_probabilities(pool_of_annuities_xmpl,
                                  mortality_xmpl, age_shift_xmpl)
})
add_case("generate_annuity_probabilities_warning_low", function() {
   generate_annuity_probabilities(annuity_low, mortality_xmpl,
                                  age_shift_xmpl)
})
add_case("roll_out_annuity_random_death_year", function() {
   roll_out_annuity(payments_active, probs_active,
                    stop.at = "random_death_year")
})
add_case("roll_out_annuity_end_of_probs", function() {
   roll_out_annuity(payments_active, probs_active,
                    stop.at = "end_of_probs")
})
add_case("roll_out_active_annuities", function() {
   roll_out_active_annuities(payments_active, probs_active,
                             active_annuities_xmpl, large_claims_list)
})
add_case("generate_annuities_prediction", function() annuities_prediction)

# XL-Helfer
add_case("generate_xl_indices_per_claim", function() {
   generate_xl_indices_per_claim(large_claims_list, reinsurance_xmpl,
                                 indices_xmpl, 1989, 2023)
})
add_case("xl_cashflow_future", function() {
   xl_cashflow(future_payments, large_claims_list, history,
               reinsurance_xmpl, indices = indices_xmpl, output = "future")
})
add_case("xl_cashflow_history", function() {
   xl_cashflow(future_payments, large_claims_list, history,
               reinsurance_xmpl, indices = indices_xmpl, output = "history")
})
add_case("xl_cashflow_total", function() {
   xl_cashflow(future_payments, large_claims_list, history,
               reinsurance_xmpl, indices = indices_xmpl, output = "total")
})
add_case("xl_cashflow_sparse_total", function() {
   xl_cashflow(future_sparse, large_claims_list, history,
               reinsurance_xmpl, indices = indices_xmpl, output = "total")
})
add_case("xl_cashflow_sparse_precomputed_total", function() {
   xl_cashflow(future_sparse, large_claims_list, history,
               reinsurance_xmpl, xl_indices_per_claim = xl_indices,
               output = "total")
})
add_case("xl_cashflow_warning_invalid_output", function() {
   xl_cashflow(future_sparse, large_claims_list, history,
               reinsurance_xmpl, indices = indices_xmpl, output = "bogus")
})
add_case("xl_cashflow_error_no_indices", function() {
   xl_cashflow(future_sparse, large_claims_list, history,
               reinsurance_xmpl)
})
add_case("generate_xl_indices_error_missing_year", function() {
   generate_xl_indices_per_claim(
      large_claims_list,
      reinsurance_xmpl[reinsurance_xmpl$Origin_year != 2000, ],
      indices_xmpl, 1989, 2023)
})

# sicr: full/minimal/noann x n=1/5 x detailed TRUE/FALSE x Seed 12345/42
for (case_name in c("full", "minimal", "noann")) {
   case_args <- switch(case_name,
                       full = full_args,
                       minimal = minimal_args,
                       noann = noann_args)
   for (n in c(1L, 5L)) {
      for (detailed in c(FALSE, TRUE)) {
         for (seed in c(12345L, 42L)) {
            scenario_name <- sprintf("sicr_%s_n%d_det%s_s%d",
                                     case_name, n,
                                     if (detailed) "TRUE" else "FALSE", seed)
            add_case(scenario_name, local({
               args_now <- case_args
               n_now <- n
               detailed_now <- detailed
               seed_now <- seed
               function() {
                  call_sicr(n_now, seed_now, detailed_now, args_now)
               }
            }))
         }
      }
   }
}
add_case("sicr_summary_full_n2_s12345", function() {
   call_sicr(2, 12345, FALSE, full_args, summary = TRUE)
})
add_case("sicr_no_reinsurance_full_n1_s12345", function() {
   call_sicr(1, 12345, FALSE, no_reinsurance_args)
})
add_case("sicr_no_ibnr_full_n1_s12345", function() {
   call_sicr(1, 12345, FALSE, no_ibnr_args)
})
add_case("sicr_pools_bad_warning_n2_s42", function() {
   call_sicr(2, 42, FALSE, pools_bad_args)
})

# sicr_series
detail_columns <- c("Claim_payments", "Reserve_class", "Dev_year",
                    "Future_annuities_index1", "Future_annuities_index2",
                    "Future_annuities_index3", "Future_annuities_index4",
                    "Future_annuities_index5", "Random_sampling_index")
detail_subset <- c("Claim_payments", "Reserve_class", "Dev_year",
                   "Random_sampling_index")
non_detail_columns <- c("Gross_sum", "Reinsurance_sum", "Claim_payments",
                        "Reinsurance_xl", "Reinsurance_quota_share")
add_case("sicr_series_full_n1_s12345", function() {
   call_series(1, 12345, full_args)
})
add_case("sicr_series_full_n5_s12345", function() {
   call_series(5, 12345, full_args)
})
add_case("sicr_series_minimal_n1_s12345", function() {
   call_series(1, 12345, minimal_args)
})
add_case("sicr_series_minimal_n5_s12345", function() {
   call_series(5, 12345, minimal_args)
})
add_case("sicr_series_full_n5_s42", function() {
   call_series(5, 42, full_args)
})
add_case("sicr_series_minimal_n5_s42", function() {
   call_series(5, 42, minimal_args)
})
add_case("sicr_series_full_n2_detail", function() {
   call_series(2, 12345, full_args, columns = detail_columns)
})
add_case("sicr_series_minimal_n2_detail", function() {
   call_series(2, 12345, minimal_args, columns = detail_subset)
})
add_case("sicr_series_full_n2_non_detail", function() {
   call_series(2, 12345, full_args, columns = non_detail_columns)
})
add_case("sicr_series_empty_columns_n2", function() {
   call_series(2, 12345, minimal_args, columns = character(0))
})
add_case("sicr_series_dup_columns_n2", function() {
   call_series(2, 12345, minimal_args,
               columns = c("Claim_payments", "Claim_payments"))
})
add_case("sicr_series_error_invalid_columns", function() {
   call_series(1, 12345, minimal_args,
               columns = c("Claim_payments", "No_such_column"))
})
add_case("sicr_series_warning_pools_bad_n2_s42", function() {
   call_series(2, 42, pools_bad_args)
})

# Auswertung: deterministischer Startzustand pro Szenario
clean_field <- function(x) {
   x <- paste(x, collapse = " || ")
   x <- gsub("\n", "\\\\n", x)
   x <- gsub("\r", "\\\\r", x)
   x <- gsub("\t", "\\\\t", x)
   x
}

run_case <- function(fn) {
   set.seed(999)
   warnings <- list()
   error <- NULL
   result <- NULL
   output <- tryCatch(
      capture.output({
         result <- withCallingHandlers(
            fn(),
            warning = function(w) {
               warnings[[length(warnings) + 1L]] <<- list(
                  message = conditionMessage(w),
                  call = paste(deparse(conditionCall(w)), collapse = "\n"),
                  class = class(w))
               invokeRestart("muffleWarning")
            })
      }),
      error = function(e) {
         error <<- list(
            message = conditionMessage(e),
            call = paste(deparse(conditionCall(e)), collapse = "\n"),
            class = class(e))
         NULL
      })
   seed_hash <- if (exists(".Random.seed", envir = .GlobalEnv,
                           inherits = FALSE)) {
      golden_hash(get(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
   } else {
      "NO_SEED"
   }
   list(
      result_hash = if (is.null(error)) golden_hash(result) else "ERROR",
      seed_hash = seed_hash,
      output_hash = golden_hash(output),
      warning_text_hash = golden_hash(lapply(warnings, function(w) {
         list(message = w$message, class = w$class)
      })),
      warning_count = as.character(length(warnings)),
      warning_messages = paste(vapply(warnings, function(w) w$message, ""),
                               collapse = " || "),
      warning_call_hash = golden_hash(lapply(warnings, function(w) w$call)),
      error_hash = if (is.null(error)) "" else golden_hash(error),
      error_message = if (is.null(error)) "" else error$message,
      error_call = if (is.null(error)) "" else error$call,
      error_class = if (is.null(error)) "" else
         paste(error$class, collapse = ","))
}

header <- c("scenario", "result_hash", "seed_hash", "output_hash",
            "warning_text_hash", "warning_count", "warning_messages",
            "warning_call_hash", "error_hash", "error_message",
            "error_call", "error_class")
lines <- character()
for (name in names(scenarios)) {
   record <- run_case(scenarios[[name]])
   fields <- c(name,
               record$result_hash, record$seed_hash, record$output_hash,
               record$warning_text_hash, record$warning_count,
               record$warning_messages, record$warning_call_hash,
               record$error_hash, record$error_message, record$error_call,
               record$error_class)
   fields <- vapply(fields, clean_field, "")
   lines <- c(lines, paste(fields, collapse = "\t"))
}
dir.create(dirname(out_file), recursive = TRUE, showWarnings = FALSE)
writeLines(c(paste(c(header, "sentinel"), collapse = "\t"),
             paste0(lines, "\t.")), out_file)
cat("geschrieben:", out_file, "mit", length(scenarios), "Szenarien\n")
