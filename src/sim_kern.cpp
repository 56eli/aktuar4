#include <Rcpp.h>
#include <algorithm>
#include <cmath>

// Simulation kernel: known large claims with optional XL reinsurance, no
// annuities, IBNR or detailed export. Mirrors sample_next_year() in R/sicr.R.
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
                              int n) {
   Rcpp::RNGScope rng_scope;

   const double start_tail_d = static_cast<double>(start_of_tail);
   const double end_tail_d = static_cast<double>(end_of_tail);
   const double tail_denom = end_tail_d - start_tail_d + 1.0;
   const double nres_d = static_cast<double>(number_of_reserve_classes);
   const size_t matrix_size =
      static_cast<size_t>(claims_count) * static_cast<size_t>(used_columns);

   const int xl_columns = 250;
   const int historical_columns = include_reinsurance ? history.ncol() : 0;

   Rcpp::NumericMatrix gross_accum(claims_count, used_columns);
   Rcpp::NumericMatrix claim_accum(claims_count, used_columns);
   Rcpp::NumericVector gross_results(n);
   Rcpp::NumericMatrix reinsurance_xl_accum(
      include_reinsurance ? claims_count : 0,
      include_reinsurance ? xl_columns : 0);
   Rcpp::NumericVector reinsurance_results(include_reinsurance ? n : 0);

   std::vector<double> current_class(claims_count);
   std::vector<double> current_dev_year(claims_count);
   std::vector<double> claim_realisation(matrix_size);
   std::vector<double> history_gross_end(claims_count, 0.0);
   std::vector<double> history_indexed_end(claims_count, 0.0);

   if (include_reinsurance) {
      // History sums are independent of the realisation; compute once per call.
      for (int claim = 0; claim < claims_count; ++claim) {
         double gross_end = 0.0;
         double indexed_end = 0.0;
         for (int col = 0; col < historical_columns; ++col) {
            const double payment = history(claim, col);
            gross_end += payment;
            indexed_end +=
               payment / xl_indices_per_claim(claim, col);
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

            double raw_cum_gross = history_gross_end[claim];
            double raw_cum_indexed = history_indexed_end[claim];
            double previous_y = xl_y_history_end[claim];
            const double priority = xl_priority[claim];
            const double limit = xl_limit[claim];
            const double quota_factor = xl_quota_factor[claim];

            for (int col = 0; col <= last_used; ++col) {
               const double payment = claim_realisation[
                  static_cast<size_t>(col) *
                     static_cast<size_t>(claims_count) +
                  static_cast<size_t>(claim)];
               raw_cum_gross += payment;
               raw_cum_indexed +=
                  payment /
                  xl_indices_per_claim(claim, historical_columns + col);
               const double cum_gross = std::max(raw_cum_gross, 0.0);
               const double cum_indexed = std::max(raw_cum_indexed, 0.0);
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
      Rcpp::Named("reinsurance_results") = reinsurance_results);
}
