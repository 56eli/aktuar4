# Rechnet das volle Beispiel einmal mit C++- und einmal mit R-Engine (gleicher Seed) und vergleicht.
# Läuft im Browser (index.html) und nativ: Rscript bench/webr/run.R
suppressPackageStartupMessages(library(sicrcpp))
rc <- c(1, 200001, 400001, 700001, 1400001)
ecd <- prepare_data(claims_data = claims_data_xmpl, indices = indices_xmpl, threshold = 400000,
  first_orig_year = 1989, last_orig_year = 2023, expected_year_of_growing_large = 3,
  reserve_classes = rc, pool_of_annuities = pool_of_annuities_xmpl)
pools <- generate_pools(extended_claims_data = ecd, reserve_classes = rc, years_for_pools = 2014:2023,
  start_of_tail = 17, end_of_tail = 50, lower_outlier_limit = -Inf, upper_outlier_limit = Inf,
  pool_of_annuities = pool_of_annuities_xmpl)
lcl <- generate_claims_list(ecd, 1989, 2023)
hist <- generate_history_per_claim(ecd, "Cl_payment_cal", 1989, 2023)
run <- function(n) sicr(n = n, large_claims_list = lcl, first_orig_year = 1989, last_orig_year = 2023,
  pools = pools, indices = indices_xmpl, history = hist, exposure = exposure_xmpl,
  years_for_ibnr_pools = 2014:2023, active_annuities = active_annuities_xmpl, age_shift = age_shift_xmpl,
  mortality = mortality_xmpl, reinsurance = reinsurance_xmpl, seed = 12345, progress = FALSE, summary = FALSE)
n <- 200L
st <- sicrcpp:::.sicr_engine_stats
# Misst die Zeit im C++-Aufruf allein, getrennt von der R-Vor- und Nachbereitung.
kt <- new.env(); kt$t <- 0; kt$k <- 0
orig <- get("sicr_sim_known_cpp", asNamespace("sicrcpp"))
wrap <- function(...) {
  t0 <- proc.time()[["elapsed"]]
  on.exit({ kt$t <- kt$t + proc.time()[["elapsed"]] - t0; kt$k <- kt$k + 1 })
  orig(...)
}
unlockBinding("sicr_sim_known_cpp", asNamespace("sicrcpp")); assign("sicr_sim_known_cpp", wrap, envir = asNamespace("sicrcpp"))
options(sicr.engine = "cpp"); c0 <- st$cpp
t <- system.time(a <- run(n))[["elapsed"]]
cat(sprintf("cpp n=%d %.1f ms/realisation, cpp_calls=%d, kernel %.1f ms/realisation over %d calls\n", n, 1000 * t / n, st$cpp - c0, 1000 * kt$t / n, kt$k))
# Ohne diese Prüfung wäre ein stiller Rückfall auf R ein bestandener Test.
if (st$cpp - c0 < 1L || kt$k < 1L) stop("C++-Kern lief nicht: cpp_calls=", st$cpp - c0, ", Kernaufrufe=", kt$k)
options(sicr.engine = "r")
t <- system.time(b <- run(n))[["elapsed"]]
cat(sprintf("r   n=%d %.1f ms/realisation\n", n, 1000 * t / n))
num <- function(x) if (is.list(x)) unlist(lapply(x, num)) else if (is.numeric(x)) as.numeric(x) else NULL
x <- num(a); y <- num(b)
d <- max(abs(x - y) / pmax(abs(y), 1))
cat(sprintf("values=%d max_rel_diff=%.3e\n", length(x), d))
# Bricht ab, wenn C++ und R auseinanderlaufen; im Browser wird daraus ERROR und test.mjs endet mit Fehler.
if (length(x) != length(y) || !(d <= 1e-10)) stop("C++ und R weichen ab: max_rel_diff=", d)
