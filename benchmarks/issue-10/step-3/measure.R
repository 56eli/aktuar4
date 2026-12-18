# Messskript fuer Issue #10, Schritt 3 (sicr_series() nur bei Bedarf detailed_export = TRUE).
# Gepaarte Alternativmessung: Baseline und After laufen abwechselnd in
# getrennten R-Prozessen (dieselbe Paketversion kann nicht doppelt im selben
# Prozess geladen werden), mit festem Seed 12345, Warmlauf, Batch pro Aufruf
# und Rohdaten in baseline.txt / after.txt.
#
# Aufruf (aus dem Repository-Wurzelverzeichnis):
#   R_LIBS_USER=/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-10/step-3/measure.R \
#       --baseline-lib=<baseline-lib> --after-lib=<after-lib>
#
# Einzelmessung (Worker-Modus, gibt Rohzeilen aus):
#   R_LIBS_USER=/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-10/step-3/measure.R \
#       --worker --label=baseline --lib=<baseline-lib>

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

scenario_batches <- c(
   sicr_series_full_n5 = 1L,
   sicr_series_minimal_n5 = 1L,
   sicr_series_full_n5_detail = 1L,
   sicr_series_minimal_n5_detail = 1L,
   sicr_series_full_n5_non_detail = 1L
)

run_worker <- function(label, lib) {
   if (nzchar(lib)) {
      .libPaths(c(normalizePath(lib, mustWork = TRUE), .libPaths()))
   }
   suppressPackageStartupMessages(library(sicr))

   cat("META\tlabel\t", label, "\n", sep = "")
   cat("META\tR\t", R.version.string, "\n", sep = "")
   cat("META\tsicr\t", as.character(utils::packageVersion("sicr")), "\n", sep = "")
   cat("META\tlibrary\t", normalizePath(lib, mustWork = FALSE), "\n", sep = "")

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
      reinsurance = reinsurance_xmpl)
   minimal_args <- list(
      large_claims_list = large_claims_list,
      first_orig_year = 1989,
      last_orig_year = 2023,
      pools = pools,
      indices = indices_xmpl,
      history = history)

   run_series <- function(args, n, columns = NULL) {
      extra <- if (is.null(columns)) list() else list(columns = columns)
      do.call(sicr_series, c(args, list(n = n, seed = 12345,
                                        progress = FALSE), extra))
   }

   detail_columns <- c("Claim_payments",
                       "Reserve_class",
                       "Dev_year",
                       "Future_annuities_index1",
                       "Future_annuities_index2",
                       "Future_annuities_index3",
                       "Future_annuities_index4",
                       "Future_annuities_index5",
                       "Random_sampling_index")
   detail_subset <- c("Claim_payments",
                      "Reserve_class",
                      "Dev_year",
                      "Random_sampling_index")
   non_detail_columns <- c("Gross_sum",
                           "Reinsurance_sum",
                           "Claim_payments",
                           "Reinsurance_xl",
                           "Reinsurance_quota_share")

   scenarios <- list(
      sicr_series_full_n5 = function() run_series(full_args, 5),
      sicr_series_minimal_n5 = function() run_series(minimal_args, 5),
      sicr_series_full_n5_detail = function() {
         run_series(full_args, 5, columns = detail_columns)
      },
      sicr_series_minimal_n5_detail = function() {
         run_series(minimal_args, 5, columns = detail_subset)
      },
      sicr_series_full_n5_non_detail = function() {
         run_series(full_args, 5, columns = non_detail_columns)
      }
   )
   # Jedes Szenario laeuft in einem eigenen Prozess, damit der GC-/Heap-Zustand
   # vorheriger Szenarien (z. B. schmale vs. breite Allokation) die Messung
   # nicht verzerrt.
   measure <- function(name) {
      if (is.null(scenarios[[name]])) {
         stop("Unbekanntes Szenario: ", name)
      }
      fn <- scenarios[[name]]
      batch <- scenario_batches[[name]]
      invisible(fn()) # Warmlauf vor der Messung
      gc()
      set.seed(12345)
      elapsed <- system.time({
         for (i in seq_len(batch)) invisible(fn())
      })[["elapsed"]]
      cat(sprintf("TIMING\t%s\t%.6f\n", name, elapsed / batch))
   }

   scenario <- arg_value("scenario", "")
   if (nzchar(scenario)) {
      measure(scenario)
   } else {
      for (name in names(scenario_batches)) measure(name)
   }
}

script_path <- function() {
   full <- commandArgs(trailingOnly = FALSE)
   hit <- grep("^--file=", full, value = TRUE)
   if (length(hit) == 0L) return("benchmarks/issue-10/step-3/measure.R")
   normalizePath(sub("^--file=", "", hit[length(hit)]), mustWork = TRUE)
}

if (has_flag("worker")) {
   run_worker(arg_value("label", "unlabelled"), arg_value("lib", ""))
   quit(save = "no", status = 0)
}

baseline_lib <- arg_value("baseline-lib")
after_lib <- arg_value("after-lib")
if (is.null(baseline_lib) || is.null(after_lib)) {
   stop("Bitte --baseline-lib=<Pfad> und --after-lib=<Pfad> angeben oder --worker verwenden.")
}
reps <- as.integer(arg_value("reps", "9"))
outdir <- arg_value("outdir", dirname(script_path()))
dir.create(outdir, recursive = TRUE, showWarnings = FALSE)

rscript <- file.path(R.home("bin"), "Rscript")
run_child <- function(label, lib, scenario) {
   child_args <- c(script_path(), "--worker", paste0("--label=", label),
                   paste0("--lib=", lib), paste0("--scenario=", scenario))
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
         fields <- strsplit(line, "\t", fixed = TRUE)[[1]]
         meta[[fields[2]]] <- fields[3]
      } else if (grepl("^TIMING\t", line)) {
         fields <- strsplit(line, "\t", fixed = TRUE)[[1]]
         timings[fields[2]] <- as.numeric(fields[3])
      }
   }
   list(meta = meta, timings = timings)
}

raw <- list(baseline = list(), after = list())
meta <- list()
scenario_names <- names(scenario_batches)
for (round in seq_len(reps)) {
   for (s_idx in seq_along(scenario_names)) {
      scenario <- scenario_names[[s_idx]]
      order <- if ((round + s_idx) %% 2L == 0L) {
         c("baseline", "after")
      } else {
         c("after", "baseline")
      }
      for (label in order) {
         result <- run_child(label,
                             if (label == "baseline") baseline_lib else after_lib,
                             scenario)
         if (is.null(meta[[label]])) meta[[label]] <- result$meta
         for (name in names(result$timings)) {
            raw[[label]][[name]] <- c(raw[[label]][[name]], result$timings[[name]])
         }
      }
   }
   cat(sprintf("Runde %d/%d abgeschlossen\n", round, reps))
}

write_report <- function(label, path) {
   m <- meta[[label]]
   lines <- c(
      "Benchmark: Issue #10, Schritt 3 — sicr_series() nur bei Bedarf detailed_export = TRUE",
      paste0("label: ", label),
      paste0("R: ", m[["R"]]),
      paste0("sicr: ", m[["sicr"]]),
      paste0("library: ", m[["library"]]),
      "seed: 12345 (vor jedem Zeitblock)",
      paste0("rounds: ", reps, " (Baseline/After abwechselnd; Reihenfolge je Runde vertauscht)"),
      "prozess: getrennte R-Prozesse je Lauf und Szenario (gleiche Paketversion nicht doppelt ladbar; kein GC-/Heap-Zustand aus vorherigen Szenarien)",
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
         "%-34s reps=%-2d batch=%-3d median=%.6f min=%.6f times=%s",
         name, length(values), scenario_batches[[name]],
         stats::median(values), min(values),
         paste(sprintf("%.6f", values), collapse = ",")))
   }
   writeLines(lines, path)
}

write_report("baseline", file.path(outdir, "baseline.txt"))
write_report("after", file.path(outdir, "after.txt"))
cat("geschrieben:", file.path(outdir, "baseline.txt"), "und",
    file.path(outdir, "after.txt"), "\n")
