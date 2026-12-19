# The libraries lib-legacy (sicr 1.1.1 c0ad2ad), lib-ak3 (aktuar3 f5a48ed) and lib-ak4 live under $AKTUAR4_RUNS.
# Args: <label> <lib> <n> ; times sicr() on the full example and saves output + summary.
a <- commandArgs(TRUE); label <- a[1]; lib <- a[2]; n <- as.integer(a[3])
.libPaths(c(lib, "/srv/cl1/aktuar4-Rlib", .libPaths()))
# Das Paket von aktuar4 heißt sicrcpp, Legacy und aktuar3 heißen sicr.
pkg <- if (dir.exists(file.path(lib, "sicrcpp"))) "sicrcpp" else "sicr"
suppressPackageStartupMessages(library(pkg, character.only = TRUE))
rc <- c(1, 200001, 400001, 700001, 1400001)
ecd <- prepare_data(claims_data = claims_data_xmpl, indices = indices_xmpl, threshold = 400000,
  first_orig_year = 1989, last_orig_year = 2023, expected_year_of_growing_large = 3,
  reserve_classes = rc, pool_of_annuities = pool_of_annuities_xmpl)
pools <- generate_pools(extended_claims_data = ecd, reserve_classes = rc, years_for_pools = 2014:2023,
  start_of_tail = 17, end_of_tail = 50, lower_outlier_limit = -Inf, upper_outlier_limit = Inf,
  pool_of_annuities = pool_of_annuities_xmpl)
lcl <- generate_claims_list(ecd, 1989, 2023)
hist <- generate_history_per_claim(ecd, "Cl_payment_cal", 1989, 2023)
run <- function(n, summary) sicr(n = n, large_claims_list = lcl, first_orig_year = 1989, last_orig_year = 2023,
  pools = pools, indices = indices_xmpl, history = hist, exposure = exposure_xmpl,
  years_for_ibnr_pools = 2014:2023, active_annuities = active_annuities_xmpl, age_shift = age_shift_xmpl,
  mortality = mortality_xmpl, reinsurance = reinsurance_xmpl, seed = 12345, progress = FALSE, summary = summary)
invisible(run(2, FALSE))
t0 <- proc.time()[["elapsed"]]
txt <- capture.output(out <- run(n, TRUE))
el <- proc.time()[["elapsed"]] - t0
f <- file.path(Sys.getenv("AKTUAR4_RUNS", "/srv/cl1/aktuar4-runs"), "out", sprintf("%s-n%d", label, n))
saveRDS(out, paste0(f, ".rds")); writeLines(txt, paste0(f, ".summary.txt"))
cat(sprintf("%s n=%d elapsed=%.1f s  %.2f ms/realisation  started=%s\n", label, n, el, 1000 * el / n,
            format(Sys.time() - el, tz = "UTC", usetz = TRUE)))
