# Beispiel: Großschäden mit den mitgelieferten Beispieldaten, Ergebnis als Excel-Datei.
# Eigene Dateien oben hochladen: sie liegen dann im Ordner "daten/", z. B. read.csv2("daten/schaeden.csv").
# Was in den Ordner "ergebnis/" geschrieben wird, erscheint unten zum Herunterladen.
library(sicrcpp)
first_orig_year <- 1989
last_orig_year <- 2023
reserve_classes <- c(1, 200001, 400001, 700001, 1400001)

extended_claims_data <- prepare_data(claims_data = claims_data_xmpl, indices = indices_xmpl, threshold = 400000,
  first_orig_year = first_orig_year, last_orig_year = last_orig_year, expected_year_of_growing_large = 3,
  reserve_classes = reserve_classes, pool_of_annuities = pool_of_annuities_xmpl)
pools <- generate_pools(extended_claims_data = extended_claims_data, reserve_classes = reserve_classes,
  years_for_pools = 2014:2023, start_of_tail = 17, end_of_tail = 50, lower_outlier_limit = -Inf,
  upper_outlier_limit = Inf, pool_of_annuities = pool_of_annuities_xmpl)
large_claims_list <- generate_claims_list(extended_claims_data, first_orig_year, last_orig_year)
history <- generate_history_per_claim(extended_claims_data, "Cl_payment_cal", first_orig_year, last_orig_year)

sim_result <- sicr(n = 100, large_claims_list = large_claims_list, first_orig_year = first_orig_year,
  last_orig_year = last_orig_year, pools = pools, indices = indices_xmpl, history = history,
  exposure = exposure_xmpl, years_for_ibnr_pools = 2014:2023, active_annuities = active_annuities_xmpl,
  age_shift = age_shift_xmpl, mortality = mortality_xmpl, reinsurance = reinsurance_xmpl, seed = 12345,
  progress = FALSE, summary = FALSE)

large <- aggregate_large_claims_results(sim_result = sim_result, large_claims_list = large_claims_list,
  large_extended_claims_data = extended_claims_data, history = history, reinsurance = reinsurance_xmpl,
  indices = indices_xmpl, first_orig_year = first_orig_year, last_orig_year = last_orig_year)
large$large_claims_payments[, c("2022", "2023", "2024", "2025", "2026")]

dir.create("ergebnis", showWarnings = FALSE)
wb <- openxlsx2::wb_workbook()
wb <- add_sicr_worksheet(wb, "LARGE claims", payments = large$large_claims_payments,
  reserved = large$large_claims_reserved)
openxlsx2::wb_save(wb, "ergebnis/sicr_beispiel.xlsx")
saveRDS(sim_result, "ergebnis/sim_result.rds")
