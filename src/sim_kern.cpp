#include <Rcpp.h>
#include <R_ext/Random.h>
#include <algorithm>
#include <cmath>
#include <vector>

// Simulation kernel: known large claims and IBNR claims with optional XL
// reinsurance, no annuities or detailed export. Mirrors sample_next_year()
// and sample_ibnr() in R/sicr.R.
// [[Rcpp::export]]
Rcpp::List sicr_sim_known_cpp(int claims_count,
                              int end_of_tail,
                              int start_of_tail,
                              int number_of_reserve_classes,
                              Rcpp::NumericMatrix pools_matrix,
                              Rcpp::NumericVector pool_lookup_start,
                              Rcpp::NumericVector pool_lookup_size,
                              Rcpp::NumericVector future_transition_factors,
                              int used_columns,
                              Rcpp::NumericVector initial_reserve_class,
                              Rcpp::NumericVector initial_dev_year,
                              int include_reinsurance,
                              Rcpp::NumericMatrix history,
                              Rcpp::NumericMatrix xl_indices_per_claim,
                              Rcpp::NumericVector xl_priority,
                              Rcpp::NumericVector xl_limit,
                              Rcpp::NumericVector xl_quota_factor,
                              Rcpp::NumericVector xl_y_history_end,
                              int include_ibnr,
                              int ibnr_count,
                              int hist_dev_years_count,
                              int dev_years_count,
                              Rcpp::NumericVector ibnr_origin_years,
                              Rcpp::NumericVector claims_origin_years,
                              Rcpp::IntegerVector ibnr_pool_indices,
                              Rcpp::IntegerVector ibnr_pool_start,
                              Rcpp::IntegerVector ibnr_pool_length,
                              Rcpp::NumericVector ibnr_leading_zeros,
                              double first_orig_year,
                              Rcpp::NumericVector all_transition_factors,
                              double transition_factor_offset,
                              Rcpp::NumericMatrix ibnr_xl_indices_per_claim,
                              Rcpp::NumericVector ibnr_xl_priority,
                              Rcpp::NumericVector ibnr_xl_limit,
                              Rcpp::NumericVector ibnr_xl_quota_factor,
                              int n) {
   Rcpp::RNGScope rng_scope;

   const double start_tail_d = static_cast<double>(start_of_tail);
   const double end_tail_d = static_cast<double>(end_of_tail);
   const double tail_denom = end_tail_d - start_tail_d + 1.0;
   const double nres_d = static_cast<double>(number_of_reserve_classes);

   const int xl_columns = 250;
   const int historical_columns = include_reinsurance ? history.ncol() : 0;
   // IBNR reads the full 250-column known-claims gross matrix of each
   // realisation, even columns beyond the normal used width (all zero).
   const int realisation_columns = include_ibnr ? xl_columns : used_columns;
   const size_t matrix_size =
      static_cast<size_t>(claims_count) *
      static_cast<size_t>(realisation_columns);

   Rcpp::NumericMatrix gross_accum(claims_count, used_columns);
   Rcpp::NumericMatrix claim_accum(claims_count, used_columns);
   Rcpp::NumericVector gross_results(n);
   Rcpp::NumericMatrix reinsurance_xl_accum(
      include_reinsurance ? claims_count : 0,
      include_reinsurance ? xl_columns : 0);
   Rcpp::NumericVector reinsurance_results(include_reinsurance ? n : 0);
   // IBNR sums stay unaveraged because R divides them unconditionally after
   // both the batch and the per-realisation progress calls.
   Rcpp::NumericMatrix ibnr_sum(include_ibnr ? ibnr_count : 0,
                                include_ibnr ? xl_columns : 0);
   Rcpp::NumericMatrix ibnr_reinsurance_xl_sum(
      (include_ibnr && include_reinsurance) ? ibnr_count : 0,
      (include_ibnr && include_reinsurance) ? xl_columns : 0);

   std::vector<double> current_class(claims_count);
   std::vector<double> current_dev_year(claims_count);
   std::vector<double> claim_realisation(matrix_size);
   std::vector<long double> history_gross_end(claims_count, 0.0L);
   std::vector<long double> history_indexed_end(claims_count, 0.0L);
   std::vector<double> ibnr_payments(include_ibnr ? dev_years_count : 0, 0.0);
   std::vector<double> ibnr_future(include_ibnr ? xl_columns : 0, 0.0);

   if (include_reinsurance) {
      // History sums are independent of the realisation; compute once per call.
      for (int claim = 0; claim < claims_count; ++claim) {
         // R's cumsum accumulates in long double before casting each entry.
         long double gross_end = 0.0L;
         long double indexed_end = 0.0L;
         for (int col = 0; col < historical_columns; ++col) {
            const double payment = history(claim, col);
            gross_end += static_cast<long double>(payment);
            indexed_end += static_cast<long double>(
               payment / xl_indices_per_claim(claim, col));
         }
         history_gross_end[claim] = gross_end;
         history_indexed_end[claim] = indexed_end;
      }
   }

   for (int realisation = 0; realisation < n; ++realisation) {
      for (int claim = 0; claim < claims_count; ++claim) {
         current_class[claim] = initial_reserve_class[claim];
         current_dev_year[claim] = initial_dev_year[claim];
      }
      std::fill(claim_realisation.begin(), claim_realisation.end(), 0.0);

      for (int year = 1; year <= end_of_tail; ++year) {
         for (int claim = 0; claim < claims_count; ++claim) {
            // Draw for every claim in claim order, including inactive claims:
            // R's runif(claims_count, 1, sample_sizes + 1) does the same.
            const double dev_year_after = current_dev_year[claim] + 1.0;
            const double lookup_dev_year =
               std::min(dev_year_after, start_tail_d);
            const int lookup_index = static_cast<int>(
               (lookup_dev_year - 2.0) * nres_d +
                  current_class[claim] + 1.0) - 1;
            const double start = pool_lookup_start[lookup_index];
            const double sample_size = pool_lookup_size[lookup_index];

            // R::runif mirrors R's scalar runif: a == b returns a without
            // consuming a draw; non-finite bounds return NaN.
            const double random_row =
               std::floor(R::runif(1.0, sample_size + 1.0));

            const bool active = dev_year_after <= end_tail_d;
            double payment = 0.0;
            double new_class = 0.0;
            if (active) {
               // R row: start - 1 + random_row (1-based); here 0-based.
               const int row = static_cast<int>(
                  start - 1.0 + random_row - 1.0);
               payment = pools_matrix(row, 0);
               new_class = pools_matrix(row, 1);
            }

            const double tf_inner = std::min(
               1.0, (dev_year_after - start_tail_d) / tail_denom);
            const double tf = std::min(1.0, 1.0 - tf_inner);
            const double indexed_payment =
               payment * tf * future_transition_factors[year - 1];

            claim_realisation[
               static_cast<size_t>(year - 1) *
                  static_cast<size_t>(claims_count) +
               static_cast<size_t>(claim)] = indexed_payment;

            current_dev_year[claim] = dev_year_after;
            current_class[claim] = new_class;
         }
      }

      double realisation_sum = 0.0;
      for (int col = 0; col < used_columns; ++col) {
         for (int claim = 0; claim < claims_count; ++claim) {
            const double value =
               claim_realisation[
                  static_cast<size_t>(col) *
                     static_cast<size_t>(claims_count) +
                  static_cast<size_t>(claim)];
            gross_accum(claim, col) += value;
            claim_accum(claim, col) += value;
            realisation_sum += value;
         }
      }
      gross_results[realisation] = realisation_sum;

      if (include_reinsurance) {
         double realisation_reinsurance_sum = 0.0;
         for (int claim = 0; claim < claims_count; ++claim) {
            // Zero future payments leave y constant, so XL increments vanish.
            int last_used = -1;
            for (int col = used_columns - 1; col >= 0; --col) {
               if (claim_realisation[
                      static_cast<size_t>(col) *
                         static_cast<size_t>(claims_count) +
                      static_cast<size_t>(claim)] != 0.0) {
                  last_used = col;
                  break;
               }
            }
            if (last_used < 0) continue;

            long double raw_cum_gross = history_gross_end[claim];
            long double raw_cum_indexed = history_indexed_end[claim];
            double previous_y = xl_y_history_end[claim];
            const double priority = xl_priority[claim];
            const double limit = xl_limit[claim];
            const double quota_factor = xl_quota_factor[claim];

            for (int col = 0; col <= last_used; ++col) {
               const double payment = claim_realisation[
                  static_cast<size_t>(col) *
                     static_cast<size_t>(claims_count) +
                  static_cast<size_t>(claim)];
               // Zero payments leave the cumulative y unchanged; skipping
               // them avoids rounding away from R's exact zero increment.
               if (payment == 0.0) continue;
               raw_cum_gross += static_cast<long double>(payment);
               raw_cum_indexed += static_cast<long double>(
                  payment /
                  xl_indices_per_claim(claim, historical_columns + col));
               const double cum_gross = std::max(
                  static_cast<double>(raw_cum_gross), 0.0);
               const double cum_indexed = std::max(
                  static_cast<double>(raw_cum_indexed), 0.0);
               const double adj = cum_gross > 0.0
                  ? cum_gross / cum_indexed
                  : 1.0;
               const double y = std::max(
                  std::min(cum_gross * quota_factor - priority * adj,
                           limit * adj),
                  0.0);
               const double xl = y - previous_y;
               previous_y = y;
               reinsurance_xl_accum(claim, col) += xl;
               realisation_reinsurance_sum += xl;
            }
         }
         reinsurance_results[realisation] = realisation_reinsurance_sum;
      }

      if (include_ibnr) {
         double ibnr_large_sum = 0.0;
         double ibnr_xl_sum = 0.0;
         for (int row = 0; row < ibnr_count; ++row) {
            const int pool_start = ibnr_pool_start[row] - 1;
            const int pool_length = ibnr_pool_length[row];
            int pool_offset = 0;
            if (pool_length > 1) {
               // R sample(pool, 1) uses R_unif_index; length 1 draws nothing.
               pool_offset = static_cast<int>(
                  R_unif_index(static_cast<double>(pool_length)));
            }
            const int sampled_claim =
               ibnr_pool_indices[pool_start + pool_offset];
            const int claim_index = sampled_claim - 1;
            const double shift = ibnr_origin_years[row] -
               claims_origin_years[claim_index];

            std::fill(ibnr_payments.begin(), ibnr_payments.end(), 0.0);
            if (shift < static_cast<double>(dev_years_count)) {
               const int s = static_cast<int>(shift);
               const int h_end = std::min(
                  dev_years_count, s + hist_dev_years_count);
               if (s + 1 <= h_end) {
                  for (int col = s; col < h_end; ++col) {
                     ibnr_payments[col] = history(claim_index, col - s);
                  }
               }
               const int g_start = s + hist_dev_years_count + 1;
               if (g_start <= dev_years_count) {
                  const int g_count = dev_years_count - g_start + 1;
                  for (int k = 0; k < g_count; ++k) {
                     ibnr_payments[g_start - 1 + k] = claim_realisation[
                        static_cast<size_t>(k) *
                           static_cast<size_t>(claims_count) +
                        static_cast<size_t>(claim_index)];
                  }
               }
               for (int col = 0; col < dev_years_count; ++col) {
                  const double value = ibnr_payments[col];
                  if (value != 0.0) {
                     const double new_year =
                        first_orig_year + static_cast<double>(col);
                     const double old_year = new_year - shift;
                     const int new_index = static_cast<int>(
                        new_year - transition_factor_offset);
                     const int old_index = static_cast<int>(
                        old_year - transition_factor_offset);
                     ibnr_payments[col] = value *
                        (all_transition_factors[new_index] /
                         all_transition_factors[old_index]);
                  }
               }
            }

            const double leading = ibnr_leading_zeros[row];
            const int lzf = static_cast<int>(std::min(
               250.0, std::max(0.0, leading - hist_dev_years_count)));
            int last_used = -1;
            for (int col = 0; col < xl_columns; ++col) {
               const double future_value =
                  ibnr_payments[hist_dev_years_count + col];
               ibnr_future[col] = future_value;
               if (future_value != 0.0) last_used = col;
               const double large_value = col < lzf ? 0.0 : future_value;
               ibnr_sum(row, col) += large_value;
               ibnr_large_sum += large_value;
            }

            if (include_reinsurance && last_used >= 0) {
               long double raw_cum_gross = 0.0L;
               long double raw_cum_indexed = 0.0L;
               const double priority = ibnr_xl_priority[row];
               const double limit = ibnr_xl_limit[row];
               const double quota_factor = ibnr_xl_quota_factor[row];
               for (int h = 0; h < hist_dev_years_count; ++h) {
                  const double payment = ibnr_payments[h];
                  raw_cum_gross += static_cast<long double>(payment);
                  if (payment != 0.0) {
                     raw_cum_indexed += static_cast<long double>(
                        payment / ibnr_xl_indices_per_claim(row, h));
                  }
               }
               const double hist_cum_gross = std::max(
                  static_cast<double>(raw_cum_gross), 0.0);
               const double hist_cum_indexed = std::max(
                  static_cast<double>(raw_cum_indexed), 0.0);
               const double hist_adj = hist_cum_gross > 0.0
                  ? hist_cum_gross / hist_cum_indexed
                  : 1.0;
               double previous_y = std::max(
                  std::min(hist_cum_gross * quota_factor -
                              priority * hist_adj,
                           limit * hist_adj),
                  0.0);
               for (int col = 0; col <= last_used; ++col) {
                  const double payment = ibnr_future[col];
                  if (payment == 0.0) continue;
                  raw_cum_gross += static_cast<long double>(payment);
                  raw_cum_indexed += static_cast<long double>(
                     payment / ibnr_xl_indices_per_claim(
                        row, hist_dev_years_count + col));
                  const double cum_gross = std::max(
                     static_cast<double>(raw_cum_gross), 0.0);
                  const double cum_indexed = std::max(
                     static_cast<double>(raw_cum_indexed), 0.0);
                  const double adj = cum_gross > 0.0
                     ? cum_gross / cum_indexed
                     : 1.0;
                  const double y = std::max(
                     std::min(cum_gross * quota_factor - priority * adj,
                              limit * adj),
                     0.0);
                  const double xl = y - previous_y;
                  previous_y = y;
                  ibnr_reinsurance_xl_sum(row, col) += xl;
                  ibnr_xl_sum += xl;
               }
            }
         }
         gross_results[realisation] += ibnr_large_sum;
         if (include_reinsurance) {
            reinsurance_results[realisation] += ibnr_xl_sum;
         }
      }
   }

   const double n_d = static_cast<double>(n);
   for (int col = 0; col < used_columns; ++col) {
      for (int claim = 0; claim < claims_count; ++claim) {
         gross_accum(claim, col) /= n_d;
         claim_accum(claim, col) /= n_d;
      }
   }
   if (include_reinsurance) {
      for (int col = 0; col < xl_columns; ++col) {
         for (int claim = 0; claim < claims_count; ++claim) {
            reinsurance_xl_accum(claim, col) /= n_d;
         }
      }
   }

   return Rcpp::List::create(
      Rcpp::Named("gross_accum") = gross_accum,
      Rcpp::Named("claim_accum") = claim_accum,
      Rcpp::Named("gross_results") = gross_results,
      Rcpp::Named("reinsurance_xl_accum") = reinsurance_xl_accum,
      Rcpp::Named("reinsurance_results") = reinsurance_results,
      Rcpp::Named("ibnr_sum") = ibnr_sum,
      Rcpp::Named("ibnr_reinsurance_xl_sum") = ibnr_reinsurance_xl_sum);
}
