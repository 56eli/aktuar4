# Abschluss-Messskript fuer Issue #10, Schritt 5 (Gesamtbenchmark).
# Gepaarte Alternativmessung: Legacy 1.1.1 (dskowasch/sicr c0ad2ad, Baum
# identisch zum Import 8401485/0787099), Ausgangsstand 45ac75f und
# Abschlussstand laufen abwechselnd in getrennten R-Prozessen. Jeder
# Worker-Prozess misst alle Szenarien mit Warmlauf, gc(), festem Seed
# (12345, fuer die Seed-42-Szenarien 42), Batch pro Aufruf und rotierender
# Szenario-Reihenfolge. Rohdaten stehen in legacy.txt, baseline.txt und
# after.txt (Median, Minimum und alle Einzelwerte).
#
# Aufruf (aus dem Repository-Wurzelverzeichnis):
#   R_LIBS_USER=/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-10/final/measure.R \
#       --legacy-lib=<legacy-lib> --baseline-lib=<baseline-lib> \
#       --after-lib=<after-lib> --reps=9 \
#       --outdir=benchmarks/issue-10/final
#
# Einzelmessung (Worker-Modus, gibt Rohzeilen aus):
#   R_LIBS_USER=/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-10/final/measure.R \
#       --worker --label=after --lib=<after-lib> --rotate=0

args <- commandArgs(trailingOnly = TRUE)

arg_value <- function(name, default = NULL) {
   prefix <- paste0("--", name, "=")
   hits <- grep(paste0("^", prefix), args, value = TRUE)
   if (length(hits) == 0L) return(default)
   sub(paste0("^", prefix), "", hits[length(hits)])
}

has_flag <- function(name) {
   paste0("--", name) %in% args ||
      any(grepl(paste0("^--", name, "="), args))
}

# Batchgroessen: eine Messung ist die Zeit fuer `batch` Aufrufe geteilt
# durch `batch`. Hauptszenarien des Issues sind sicr_full_n5,
# sicr_minimal_n1, sicr_noann_n5 und sicr_full_n1_detailed.
scenario_specs <- list(
   sicr_full_n5 = list(batch = 1L, seed = 12345L),
   sicr_full_n1 = list(batch = 3L, seed = 12345L),
   sicr_full_n1_detailed = list(batch = 2L, seed = 12345L),
   sicr_full_n5_detailed_seed42 = list(batch = 1L, seed = 42L),
   sicr_minimal_n1 = list(batch = 10L, seed = 12345L),
   sicr_minimal_n5 = list(batch = 2L, seed = 12345L),
   sicr_minimal_n1_seed42 = list(batch = 10L, seed = 42L),
   sicr_noann_n5 = list(batch = 1L, seed = 12345L),
   sicr_noann_n1_detailed_seed42 = list(batch = 5L, seed = 42L),
   sicr_series_full_n5 = list(batch = 1L, seed = 12345L),
   sicr_series_minimal_n5 = list(batch = 1L, seed = 12345L),
   sicr_series_full_n5_detail = list(batch = 1L, seed = 12345L),
   sicr_series_minimal_n5_seed42 = list(batch = 1L, seed = 42L),
   prepare_data_full = list(batch = 1L, seed = 12345L),
   prepare_data_minimal = list(batch = 10L, seed = 12345L),
   generate_pools_full = list(batch = 10L, seed = 12345L),
   generate_pools_minimal = list(batch = 10L, seed = 12345L),
   generate_history_per_claim_full = list(batch = 20L, seed = 12345L),
   generate_history_per_claim_minimal = list(batch = 100L, seed = 12345L),
   pools2matrix_full = list(batch = 20L, seed = 12345L),
   pools2matrix_minimal = list(batch = 20L, seed = 12345L),
   prepare_ibnr_full = list(batch = 20L, seed = 12345L),
   prepare_ibnr_minimal = list(batch = 20L, seed = 12345L),
   claims_data_ok_49000 = list(batch = 10L, seed = 12345L),
   claims_data_ok_995 = list(batch = 100L, seed = 12345L),
   filter_large_claims_full = list(batch = 5L, seed = 12345L),
   filter_large_claims_minimal = list(batch = 20L, seed = 12345L),
   attach_future_annuities_full = list(batch = 10L, seed = 12345L),
   attach_future_annuities_minimal = list(batch = 20L, seed = 12345L),
   generate_annuity_payments_active = list(batch = 20L, seed = 12345L),
   generate_annuity_payments_pool_future = list(batch = 20L, seed = 12345L),
   generate_annuity_probabilities = list(batch = 20L, seed = 12345L),
   roll_out_annuity_random = list(batch = 50L, seed = 12345L),
   roll_out_annuity_end = list(batch = 50L, seed = 12345L),
   roll_out_active_annuities = list(batch = 20L, seed = 12345L),
   generate_annuities_prediction = list(batch = 20L, seed = 12345L),
   generate_xl_indices_per_claim = list(batch = 10L, seed = 12345L),
   xl_cashflow_future = list(batch = 5L, seed = 12345L),
   xl_cashflow_total = list(batch = 5L, seed = 12345L)
)
scenario_batches <- vapply(scenario_specs, function(s) s$batch, 1L)

run_worker <- function(label, lib, rotate = 0L, only_scenario = "") {
   if (nzchar(lib)) {
      .libPaths(c(normalizePath(lib, mustWork = TRUE), .libPaths()))
   }
   suppressPackageStartupMessages(library(sicr))

   cat("META\tlabel\t", label, "\n", sep = "")
   cat("META\tR\t", R.version.string, "\n", sep = "")
   cat("META\tsicr\t", as.character(utils::packageVersion("sicr")), "\n", sep = "")
   cat("META\tlibrary\t", normalizePath(lib, mustWork = FALSE), "\n", sep = "")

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
   make_indexed <- function(claims_data) {
      add_indexed_columns(
         add_columns(add_missing_years(
            reduce_data(claims_data, indices_xmpl, 400000), 2023)),
         indices_xmpl)
   }

   extended_claims_data <- make_prepared(claims_data_xmpl,
                                         pool_of_annuities_xmpl)
   extended_minimal_data <- make_prepared(minimal_claims_data_xmpl,
                                          minimal_pool_of_annuities_xmpl)
   pools <- make_pools(extended_claims_data, pool_of_annuities_xmpl)
   pools_minimal <- make_pools(extended_minimal_data,
                               minimal_pool_of_annuities_xmpl)
   large_claims_list <- generate_claims_list(extended_claims_data, 1989, 2023)
   large_claims_list_minimal <- generate_claims_list(extended_minimal_data,
                                                     1989, 2023)
   history <- generate_history_per_claim(extended_claims_data,
                                         "Cl_payment_cal", 1989, 2023)
   indexed_full <- make_indexed(claims_data_xmpl)
   indexed_minimal <- make_indexed(minimal_claims_data_xmpl)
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
   future_payments <- matrix(0, nrow = NROW(history), ncol = 250)
   future_payments[10, 1:10] <- 1e6
   detail_columns <- c("Claim_payments", "Reserve_class", "Dev_year",
                       "Future_annuities_index1", "Future_annuities_index2",
                       "Future_annuities_index3", "Future_annuities_index4",
                       "Future_annuities_index5", "Random_sampling_index")

   call_sicr <- function(args, n, seed, detailed = FALSE) {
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
           seed = seed, progress = FALSE, summary = FALSE,
           detailed_export = detailed)
   }
   call_series <- function(args, n, seed, columns = c("Claim_payments")) {
      sicr_series(n = n,
                  columns = columns,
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
                  seed = seed, progress = FALSE)
   }

   scenarios <- list(
      sicr_full_n5 = function() {
         call_sicr(full_args, 5, 12345L, FALSE)
      },
      sicr_full_n1 = function() {
         call_sicr(full_args, 1, 12345L, FALSE)
      },
      sicr_full_n1_detailed = function() {
         call_sicr(full_args, 1, 12345L, TRUE)
      },
      sicr_full_n5_detailed_seed42 = function() {
         call_sicr(full_args, 5, 42L, TRUE)
      },
      sicr_minimal_n1 = function() {
         call_sicr(minimal_args, 1, 12345L, FALSE)
      },
      sicr_minimal_n5 = function() {
         call_sicr(minimal_args, 5, 12345L, FALSE)
      },
      sicr_minimal_n1_seed42 = function() {
         call_sicr(minimal_args, 1, 42L, FALSE)
      },
      sicr_noann_n5 = function() {
         call_sicr(noann_args, 5, 12345L, FALSE)
      },
      sicr_noann_n1_detailed_seed42 = function() {
         call_sicr(noann_args, 1, 42L, TRUE)
      },
      sicr_series_full_n5 = function() {
         call_series(full_args, 5, 12345L)
      },
      sicr_series_minimal_n5 = function() {
         call_series(minimal_args, 5, 12345L)
      },
      sicr_series_full_n5_detail = function() {
         call_series(full_args, 5, 12345L, columns = detail_columns)
      },
      sicr_series_minimal_n5_seed42 = function() {
         call_series(minimal_args, 5, 42L)
      },
      prepare_data_full = function() {
         make_prepared(claims_data_xmpl, pool_of_annuities_xmpl)
      },
      prepare_data_minimal = function() {
         make_prepared(minimal_claims_data_xmpl,
                       minimal_pool_of_annuities_xmpl)
      },
      generate_pools_full = function() {
         make_pools(extended_claims_data, pool_of_annuities_xmpl)
      },
      generate_pools_minimal = function() {
         make_pools(extended_minimal_data, minimal_pool_of_annuities_xmpl)
      },
      generate_history_per_claim_full = function() {
         generate_history_per_claim(extended_claims_data, "Cl_payment_cal",
                                    1989, 2023)
      },
      generate_history_per_claim_minimal = function() {
         generate_history_per_claim(extended_minimal_data, "Cl_payment_cal",
                                    1989, 2023)
      },
      pools2matrix_full = function() sicr:::pools2matrix(pools),
      pools2matrix_minimal = function() sicr:::pools2matrix(pools_minimal),
      prepare_ibnr_full = function() {
         prepare_ibnr(large_claims_list, 1989, 2023, exposure_xmpl, 2014:2023)
      },
      prepare_ibnr_minimal = function() {
         prepare_ibnr(large_claims_list_minimal, 1989, 2023, exposure_xmpl,
                      2014:2023)
      },
      claims_data_ok_49000 = function() claims_data_ok(claims_data_xmpl, 2023),
      claims_data_ok_995 = function() {
         claims_data_ok(minimal_claims_data_xmpl, 2023)
      },
      filter_large_claims_full = function() {
         filter_large_claims(indexed_full, 400000, 1989, 3)
      },
      filter_large_claims_minimal = function() {
         filter_large_claims(indexed_minimal, 400000, 1989, 3)
      },
      attach_future_annuities_full = function() {
         attach_future_annuities(classified_full, pool_of_annuities_xmpl)
      },
      attach_future_annuities_minimal = function() {
         attach_future_annuities(classified_minimal,
                                 minimal_pool_of_annuities_xmpl)
      },
      generate_annuity_payments_active = function() {
         generate_annuity_payments(active_annuities_xmpl, 2023)
      },
      generate_annuity_payments_pool_future = function() {
         generate_annuity_payments(pool_of_annuities_xmpl, 2023,
                                   indices = indices_xmpl,
                                   future_annuities = TRUE)
      },
      generate_annuity_probabilities = function() {
         generate_annuity_probabilities(active_annuities_xmpl, mortality_xmpl,
                                        age_shift_xmpl)
      },
      roll_out_annuity_random = function() {
         roll_out_annuity(payments_active, probs_active,
                          stop.at = "random_death_year")
      },
      roll_out_annuity_end = function() {
         roll_out_annuity(payments_active, probs_active,
                          stop.at = "end_of_probs")
      },
      roll_out_active_annuities = function() {
         roll_out_active_annuities(payments_active, probs_active,
                                   active_annuities_xmpl, large_claims_list)
      },
      generate_annuities_prediction = function() {
         generate_annuities_prediction(active_annuities_xmpl, rolled_random,
                                       1989, 2023)
      },
      generate_xl_indices_per_claim = function() {
         generate_xl_indices_per_claim(large_claims_list, reinsurance_xmpl,
                                       indices_xmpl, 1989, 2023)
      },
      xl_cashflow_future = function() {
         xl_cashflow(future_payments, large_claims_list, history,
                     reinsurance_xmpl, indices = indices_xmpl,
                     output = "future")
      },
      xl_cashflow_total = function() {
         xl_cashflow(future_payments, large_claims_list, history,
                     reinsurance_xmpl, indices = indices_xmpl,
                     output = "total")
      }
   )

   measure <- function(name) {
      if (is.null(scenarios[[name]])) stop("Unbekanntes Szenario: ", name)
      fn <- scenarios[[name]]
      spec <- scenario_specs[[name]]
      invisible(fn()) # Warmlauf vor der Messung
      gc()
      set.seed(spec$seed)
      elapsed <- system.time({
         for (i in seq_len(spec$batch)) invisible(fn())
      })[["elapsed"]]
      cat(sprintf("TIMING\t%s\t%.6f\n", name, elapsed / spec$batch))
   }

   if (nzchar(only_scenario)) {
      measure(only_scenario)
   } else {
      scenario_names <- names(scenario_specs)
      n_scenarios <- length(scenario_names)
      if (n_scenarios > 1L) {
         offset <- abs(as.integer(rotate)) %% n_scenarios
         if (offset > 0L) {
            scenario_names <- scenario_names[c((offset + 1L):n_scenarios,
                                               seq_len(offset))]
         }
      }
      for (name in scenario_names) measure(name)
   }
}

script_path <- function() {
   full <- commandArgs(trailingOnly = FALSE)
   hit <- grep("^--file=", full, value = TRUE)
   if (length(hit) == 0L) return("benchmarks/issue-10/final/measure.R")
   normalizePath(sub("^--file=", "", hit[length(hit)]), mustWork = TRUE)
}

if (has_flag("worker")) {
   run_worker(arg_value("label", "unlabelled"), arg_value("lib", ""),
              as.integer(arg_value("rotate", "0")),
              arg_value("scenario", ""))
   quit(save = "no", status = 0)
}

legacy_lib <- arg_value("legacy-lib")
baseline_lib <- arg_value("baseline-lib")
after_lib <- arg_value("after-lib")
if (is.null(legacy_lib) || is.null(baseline_lib) || is.null(after_lib)) {
   stop("Bitte --legacy-lib, --baseline-lib und --after-lib angeben oder --worker verwenden.")
}
reps <- as.integer(arg_value("reps", "9"))
outdir <- arg_value("outdir", dirname(script_path()))
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

libs <- list(legacy = legacy_lib, baseline = baseline_lib, after = after_lib)
rscript <- file.path(R.home("bin"), "Rscript")

run_child <- function(label, rotate) {
   child_args <- c(script_path(), "--worker", paste0("--label=", label),
                   paste0("--lib=", libs[[label]]),
                   paste0("--rotate=", rotate))
   output <- system2(rscript, child_args, stdout = TRUE, stderr = TRUE)
   status <- attr(output, "status")
   if (!is.null(status) && status != 0L) {
      stop("Worker ", label, " fehlgeschlagen:\n",
           paste(output, collapse = "\n"))
   }
   meta <- list()
   timings <- numeric()
   for (line in output) {
      if (grepl("^META\t", line)) {
         parts <- strsplit(line, "\t", fixed = TRUE)[[1]]
         meta[[parts[2]]] <- parts[3]
      } else if (grepl("^TIMING\t", line)) {
         parts <- strsplit(line, "\t", fixed = TRUE)[[1]]
         timings[parts[2]] <- as.numeric(parts[3])
      }
   }
   list(meta = meta, timings = timings)
}

raw <- list(legacy = list(), baseline = list(), after = list())
meta <- list()
labels <- names(libs)
for (round in seq_len(reps)) {
   # Rotierende Reihenfolge der Labels ueber die Runden
   offset <- (round - 1L) %% length(labels)
   order <- labels[c((offset + 1L):length(labels), seq_len(offset))]
   for (label in order) {
      result <- run_child(label, rotate = round - 1L)
      if (is.null(meta[[label]])) meta[[label]] <- result$meta
      for (name in names(result$timings)) {
         raw[[label]][[name]] <- c(raw[[label]][[name]],
                                   result$timings[[name]])
      }
   }
   cat(sprintf("Runde %d/%d abgeschlossen\n", round, reps))
}

write_report <- function(label, path) {
   m <- meta[[label]]
   lines <- c(
      "Benchmark: Issue #10, Schritt 5 — Abschluss-Gesamtbenchmark (Legacy 1.1.1, 45ac75f, Abschlussstand)",
      paste0("label: ", label),
      paste0("R: ", m[["R"]]),
      paste0("sicr: ", m[["sicr"]]),
      paste0("library: ", m[["library"]]),
      "seeds: 12345 (Standard) bzw. 42 (Szenarien mit _seed42); vor jedem Zeitblock gesetzt",
      paste0("rounds: ", reps, " (Labels rotierend, Szenario-Reihenfolge je Runde rotiert)"),
      "prozess: getrennter R-Prozess je Label und Runde; alle Szenarien eines Laufs im selben Prozess mit Warmlauf und gc() vor jeder Messung",
      "warmup: ein Aufwaerm-Aufruf je Szenario vor der Messung",
      paste0("batch: ",
             paste(names(scenario_batches), scenario_batches,
                   sep = "=", collapse = ", ")),
      "raw (Sekunden je Aufruf, Batch herausgerechnet; Rundenreihenfolge):"
   )
   for (name in names(scenario_batches)) {
      values <- raw[[label]][[name]]
      if (is.null(values) || length(values) == 0L) next
      lines <- c(lines, sprintf(
         "%-38s reps=%-2d batch=%-3d median=%.6f min=%.6f times=%s",
         name, length(values), scenario_batches[[name]],
         stats::median(values), min(values),
         paste(sprintf("%.6f", values), collapse = ",")))
   }
   writeLines(lines, path)
}

write_report("legacy", file.path(outdir, "legacy.txt"))
write_report("baseline", file.path(outdir, "baseline.txt"))
write_report("after", file.path(outdir, "after.txt"))
cat("geschrieben:", file.path(outdir, "legacy.txt"),
    file.path(outdir, "baseline.txt"), "und",
    file.path(outdir, "after.txt"), "\n")
