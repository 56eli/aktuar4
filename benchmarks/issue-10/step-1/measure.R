# Messskript für Issue #10, Schritt 1 (Datenpfad-Basis).
# Gepaarte Alternativmessung: Baseline und After laufen abwechselnd in
# getrennten R-Prozessen (dieselbe Paketversion kann nicht doppelt im selben
# Prozess geladen werden), mit festem Seed 12345, Warmlauf, Batch pro Aufruf
# und Rohdaten in baseline.txt / after.txt.
#
# Aufruf (aus dem Repository-Wurzelverzeichnis):
#   R_LIBS_USER=/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-10/step-1/measure.R \
#       --baseline-lib=<baseline-lib> --after-lib=<after-lib>
#
# Einzelmessung (Worker-Modus, gibt Rohzeilen aus):
#   R_LIBS_USER=/tmp/opencode/Rlib \
#     Rscript benchmarks/issue-10/step-1/measure.R \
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

# Szenarien und Batchgrößen (eine Messung ist die Zeit für `batch` Aufrufe
# geteilt durch `batch`). Alle Funktionen sind deterministisch; Seed 12345
# wird vor jedem Zeitblock gesetzt.
scenario_batches <- c(
   claims_data_ok_49000 = 10L,
   claims_data_ok_995 = 100L,
   pools2matrix_full = 20L,
   pools2matrix_minimal = 20L,
   prepare_data_full = 1L,
   prepare_data_minimal = 10L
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

   prepared_full <- make_prepared(claims_data_xmpl, pool_of_annuities_xmpl)
   pools_full <- make_pools(prepared_full, pool_of_annuities_xmpl)
   prepared_minimal <- make_prepared(minimal_claims_data_xmpl,
                                     minimal_pool_of_annuities_xmpl)
   pools_minimal <- make_pools(prepared_minimal,
                               minimal_pool_of_annuities_xmpl)

   measure <- function(name, fn, batch) {
      invisible(fn()) # Warmlauf vor der Messung
      set.seed(12345)
      elapsed <- system.time({
         for (i in seq_len(batch)) invisible(fn())
      })[["elapsed"]]
      cat(sprintf("TIMING\t%s\t%.6f\n", name, elapsed / batch))
   }

   measure("claims_data_ok_49000",
           function() claims_data_ok(claims_data_xmpl, 2023), 10L)
   measure("claims_data_ok_995",
           function() claims_data_ok(minimal_claims_data_xmpl, 2023), 100L)
   measure("pools2matrix_full",
           function() sicr:::pools2matrix(pools_full), 20L)
   measure("pools2matrix_minimal",
           function() sicr:::pools2matrix(pools_minimal), 20L)
   measure("prepare_data_full",
           function() make_prepared(claims_data_xmpl, pool_of_annuities_xmpl),
           1L)
   measure("prepare_data_minimal",
           function() make_prepared(minimal_claims_data_xmpl,
                                    minimal_pool_of_annuities_xmpl), 10L)
}

script_path <- function() {
   full <- commandArgs(trailingOnly = FALSE)
   hit <- grep("^--file=", full, value = TRUE)
   if (length(hit) == 0L) return("benchmarks/issue-10/step-1/measure.R")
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
run_child <- function(label, lib) {
   child_args <- c(script_path(), "--worker", paste0("--label=", label),
                   paste0("--lib=", lib))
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
for (round in seq_len(reps)) {
   order <- if (round %% 2L == 1L) c("baseline", "after") else c("after", "baseline")
   for (label in order) {
      result <- run_child(label, if (label == "baseline") baseline_lib else after_lib)
      if (is.null(meta[[label]])) meta[[label]] <- result$meta
      for (name in names(result$timings)) {
         raw[[label]][[name]] <- c(raw[[label]][[name]], result$timings[[name]])
      }
   }
   cat(sprintf("Runde %d/%d abgeschlossen\n", round, reps))
}

write_report <- function(label, path) {
   m <- meta[[label]]
   lines <- c(
      "Benchmark: Issue #10, Schritt 1 — Datenpfad-Basis (claims_data_ok(), pools2matrix())",
      paste0("label: ", label),
      paste0("R: ", m[["R"]]),
      paste0("sicr: ", m[["sicr"]]),
      paste0("library: ", m[["library"]]),
      "seed: 12345 (vor jedem Zeitblock)",
      paste0("rounds: ", reps, " (Baseline/After abwechselnd; Reihenfolge je Runde vertauscht)"),
      "prozess: getrennte R-Prozesse je Lauf (gleiche Paketversion nicht doppelt ladbar)",
      "warmup: ein Aufwärm-Aufruf je Szenario vor der Messung",
      paste0("batch: ",
             paste(names(scenario_batches), scenario_batches,
                   sep = "=", collapse = ", ")),
      "raw (Sekunden je Aufruf, Batch herausgerechnet; Rundenreihenfolge):"
   )
   for (name in names(scenario_batches)) {
      values <- raw[[label]][[name]]
      if (is.null(values) || length(values) == 0L) next
      lines <- c(lines, sprintf(
         "%-24s reps=%-2d batch=%-3d median=%.6f min=%.6f times=%s",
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
