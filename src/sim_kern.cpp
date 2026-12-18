#include <Rcpp.h>
#include <R_ext/Random.h>
#include <algorithm>
#include <chrono>
#include <cmath>
#include <vector>

// C++-Kern von aktuar4: rechnet die Realisationen der Großschadensimulation von
// sicr 1.1.1 nach, Zufallszahlen in derselben Reihenfolge wie die R-Engine
// (options(sicr.engine = "r")): gleicher Seed, gleiche Ziehungen, Ergebnis bis
// auf Rundung gleich (unter 1e-11 relativ, Summen in anderer Reihenfolge).
// Je ersetzter R-Funktion eine Funktion; Eingaben als Zeiger auf R-Vektoren.
// Zeilenangaben „sicr 1.1.1 (R/…:n)“ meinen das Original, in diesem Repo Commit 0787099.

// Bekannte Großschäden: Pools, Reserveklassen und Abwicklungsjahre.
// Matrizen spaltenweise wie in R.
struct KnownInputs {
   int claims_count;
   int end_of_tail;
   int start_of_tail;
   int number_of_reserve_classes;
   int used_columns;
   const double* pools_matrix;
   int pools_rows;               // Zeilen der Pool-Matrix
   const double* pool_lookup_start;
   const double* pool_lookup_size;
   const double* future_transition_factors;
   const double* initial_reserve_class;
   const double* initial_dev_year;
   // Einmal vorab als double gerechnet, wie in R:
   double start_tail_d;          // start_of_tail
   double end_tail_d;            // end_of_tail
   double tail_denom;            // end_of_tail - start_of_tail + 1, Nenner des Tail-Faktors
   double nres_d;                // number_of_reserve_classes
};

// XL-Rückversicherung der bekannten Großschäden (Priorität, Limit, Quote).
struct XlInputs {
   int include_reinsurance;
   int historical_columns;       // Spalten der Zahlungshistorie
   const double* history;
   const double* xl_indices_per_claim;
   const double* xl_priority;
   const double* xl_limit;
   const double* xl_quota_factor;
   const double* xl_y_history_end;
};

// IBNR-Großschäden: Anzahl je Anfalljahr, Pool historischer Schäden, XL.
struct IbnrInputs {
   int include_ibnr;
   int ibnr_count;
   int hist_dev_years_count;
   int dev_years_count;
   const double* ibnr_origin_years;
   const double* claims_origin_years;
   const int* ibnr_pool_indices;
   const int* ibnr_pool_start;
   const int* ibnr_pool_length;
   const double* ibnr_leading_zeros;
   double first_orig_year;
   const double* all_transition_factors;
   double transition_factor_offset;
   const double* ibnr_xl_indices_per_claim;
   const double* ibnr_xl_priority;
   const double* ibnr_xl_limit;
   const double* ibnr_xl_quota_factor;
};

// Renten: laufende (aktive) und künftige, mit Zahlungen und Sterbewahrscheinlichkeiten.
struct AnnuityInputs {
   int include_active_annuities;
   int include_future_annuities;
   const double* active_annuities_payments;
   const double* active_annuities_probabilities;
   int active_count;
   const int* active_annuity_claim_index;
   const double* future_annuities_payments;
   const double* future_annuities_probabilities;
   int future_count;
   const double* future_annuity_ratio;
   const double* future_dev_year_since_large;
};

// Ergebnis von sample_ibnr() je Realisation: Summe brutto und XL-Anteil.
struct IbnrResult {
   double large_sum;
   double xl_sum;
};

// Ersetzt sample_next_year() aus sicr 1.1.1 (R/sicr.R:167; in aktuar4
// innerhalb von .sicr_simulate()). Zieht für alle bekannten Großschäden die nächste
// Pool-Zeile, indexiert die Zahlung und schreibt Annuitätenindizes sowie
// Reserveklasse und Abwicklungsjahr fort. Schneller als R, weil keine
// Ergebnis- oder Hilfsmatrizen pro Aufruf angelegt werden.
static void sample_next_year(const KnownInputs& known,
                             int include_future_annuities,
                             int year,
                             double* current_class,
                             double* current_dev_year,
                             double* claim_realisation,
                             int* future_annuities_indices) {
   const int claims_count = known.claims_count;
   for (int claim = 0; claim < claims_count; ++claim) {
      // Auch inaktive Schäden ziehen, wie R's runif(claims_count, ...).
      const double dev_year_after = current_dev_year[claim] + 1.0;
      const double lookup_dev_year =
         std::min(dev_year_after, known.start_tail_d);
      const int lookup_index = static_cast<int>(
         (lookup_dev_year - 2.0) * known.nres_d +
            current_class[claim] + 1.0) - 1;
      const double start = known.pool_lookup_start[lookup_index];
      const double sample_size = known.pool_lookup_size[lookup_index];

      // R::runif wie runif: a == b zieht nicht, nicht-finite Grenzen geben NaN.
      const double random_row =
         std::floor(R::runif(1.0, sample_size + 1.0));

      const bool active = dev_year_after <= known.end_tail_d;
      double payment = 0.0;
      double new_class = 0.0;
      int row = 0;
      if (active) {
         // Pool-Zeile 0-basiert: start - 1 + random_row - 1.
         row = static_cast<int>(start - 1.0 + random_row - 1.0);
         payment = known.pools_matrix[row];
         new_class = known.pools_matrix[known.pools_rows + row];
      }

      const double tf_inner = std::min(
         1.0, (dev_year_after - known.start_tail_d) / known.tail_denom);
      const double tf = std::min(1.0, 1.0 - tf_inner);
      const double indexed_payment =
         payment * tf * known.future_transition_factors[year - 1];

      claim_realisation[
         static_cast<size_t>(year - 1) *
            static_cast<size_t>(claims_count) +
         static_cast<size_t>(claim)] = indexed_payment;

      if (include_future_annuities) {
         for (int k = 0; k < 5; ++k) {
            const int value = active
               ? static_cast<int>(
                    known.pools_matrix[
                       static_cast<size_t>(2 + k) *
                          static_cast<size_t>(known.pools_rows) +
                       static_cast<size_t>(row)])
               : 0;
            const size_t column =
               static_cast<size_t>(k * known.end_of_tail + (year - 1));
            future_annuities_indices[
               column * static_cast<size_t>(claims_count) +
               static_cast<size_t>(claim)] = value;
         }
      }

      current_dev_year[claim] = dev_year_after;
      current_class[claim] = new_class;
   }
}

// Ersetzt roll_out_active_annuities() aus sicr 1.1.1
// (R/annuity_functions.R:277; in aktuar4 aufgerufen aus .sicr_simulate()).
// Würfelt je aktiver Rente das Todesjahr und summiert die Zahlungen je
// Großschaden. Schneller als R, weil die Summierung direkt in die
// Realisationsspalte läuft und keine Zwischenmatrizen entstehen.
static void roll_out_active_annuities(const AnnuityInputs& annuities,
                                      int claims_count,
                                      double* active_realisation) {
   std::fill(
      active_realisation,
      active_realisation + static_cast<size_t>(claims_count) * 130u,
      0.0);
   const int active_count = annuities.active_count;
   for (int a = 0; a < active_count; ++a) {
      const double u = R::runif(0.0, 1.0);
      int survival = 1;
      for (int c = 0; c < 130; ++c) {
         if (u <= annuities.active_annuities_probabilities[
                      static_cast<size_t>(c) *
                         static_cast<size_t>(active_count) +
                      static_cast<size_t>(a)]) {
            survival = c + 1;
            break;
         }
      }
      const int claim_index = annuities.active_annuity_claim_index[a];
      if (claim_index >= 1 && claim_index <= claims_count) {
         const size_t slot = static_cast<size_t>(claim_index - 1);
         for (int c = 0; c < survival - 1; ++c) {
            active_realisation[
               static_cast<size_t>(c) * static_cast<size_t>(claims_count) +
               slot] += annuities.active_annuities_payments[
                  static_cast<size_t>(c) *
                     static_cast<size_t>(active_count) +
                  static_cast<size_t>(a)];
         }
      }
   }
}

// Ersetzt die roll_out_annuity()-Schleife aus sicr 1.1.1
// (R/annuity_functions.R:209, Aufruf R/sicr.R:479; in aktuar4 die
// R-Schleife über künftige Renten in .sicr_simulate()). Würfelt neue Renten je Schaden und Jahr und
// schreibt indexierte, tail-reduzierte Zahlungen in die Zukunft. Schneller
// als R, weil die positive Indexliste entfällt und direkt geschrieben wird.
static void roll_out_annuity(const KnownInputs& known,
                             const AnnuityInputs& annuities,
                             double* future_realisation,
                             const int* future_annuities_indices) {
   const int claims_count = known.claims_count;
   const int tail_years = known.end_of_tail;
   const int future_count = annuities.future_count;
   for (int j = 0; j < 5 * tail_years; ++j) {
      const int year = j % tail_years + 1;
      const double ratio = annuities.future_annuity_ratio[year - 1];
      for (int r = 0; r < claims_count; ++r) {
         const int index = future_annuities_indices[
            static_cast<size_t>(j) * static_cast<size_t>(claims_count) +
            static_cast<size_t>(r)];
         if (index <= 0) continue;
         const double u = R::runif(0.0, 1.0);
         int survival = 1;
         for (int c = 0; c < 130; ++c) {
            if (u <= annuities.future_annuities_probabilities[
                         static_cast<size_t>(c) *
                            static_cast<size_t>(future_count) +
                         static_cast<size_t>(index - 1)]) {
               survival = c + 1;
               break;
            }
         }
         const double dev_year =
            annuities.future_dev_year_since_large[r] +
            static_cast<double>(year);
         const double tf_inner = std::min(
            1.0, (dev_year - known.start_tail_d) / known.tail_denom);
         const double tf = std::min(1.0, 1.0 - tf_inner);
         const size_t target_base =
            static_cast<size_t>(year - 1) *
               static_cast<size_t>(claims_count) +
            static_cast<size_t>(r);
         for (int c = 0; c < survival - 1; ++c) {
            const double payment = annuities.future_annuities_payments[
               static_cast<size_t>(c) *
                  static_cast<size_t>(future_count) +
               static_cast<size_t>(index - 1)];
            const double add = (payment * ratio) * tf;
            future_realisation[
               target_base +
               static_cast<size_t>(c) *
                  static_cast<size_t>(claims_count)] += add;
         }
      }
   }
}

// Ersetzt xl_cashflow() aus sicr 1.1.1 (R/reinsurance.R:255; in aktuar4
// .xl_cashflow_internal() in R/reinsurance.R). Berechnet die XL-Anteile
// der bekannten Großschäden mit Priorität, Limit und Quotenanteil. Schneller
// als R, weil die kumulierten Zahlungsströme ohne Matrixkopien fortgeschrieben
// werden und Nullzahlungen keinen XL-Schritt auslösen.
static double xl_cashflow(const XlInputs& xl,
                          const KnownInputs& known,
                          const double* gross_realisation,
                          const double* history_gross_end,
                          const double* history_indexed_end,
                          double* reinsurance_xl_accum) {
   const int claims_count = known.claims_count;
   const int used_columns = known.used_columns;
   const int historical_columns = xl.historical_columns;
   double realisation_reinsurance_sum = 0.0;
   for (int claim = 0; claim < claims_count; ++claim) {
      // Nullzahlungen lassen y konstant, ihre XL-Inkremente sind null.
      int last_used = -1;
      for (int col = used_columns - 1; col >= 0; --col) {
         if (gross_realisation[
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
      double previous_y = xl.xl_y_history_end[claim];
      const double priority = xl.xl_priority[claim];
      const double limit = xl.xl_limit[claim];
      const double quota_factor = xl.xl_quota_factor[claim];

      for (int col = 0; col <= last_used; ++col) {
         const double payment = gross_realisation[
            static_cast<size_t>(col) *
               static_cast<size_t>(claims_count) +
            static_cast<size_t>(claim)];
         // Nullzahlungen überspringen, damit y exakt unverändert bleibt.
         if (payment == 0.0) continue;
         raw_cum_gross += static_cast<double>(payment);
         raw_cum_indexed += static_cast<double>(
            payment /
            xl.xl_indices_per_claim[
               static_cast<size_t>(historical_columns + col) *
                  static_cast<size_t>(claims_count) +
               static_cast<size_t>(claim)]);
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
         const double xl_share = y - previous_y;
         previous_y = y;
         reinsurance_xl_accum[
            static_cast<size_t>(col) *
               static_cast<size_t>(claims_count) +
            static_cast<size_t>(claim)] += xl_share;
         realisation_reinsurance_sum += xl_share;
      }
   }
   return realisation_reinsurance_sum;
}

// Ersetzt den xl_cashflow()-Aufruf für IBNR aus sicr 1.1.1
// (R/sicr.R:252; in aktuar4 innerhalb von sample_ibnr()). Berechnet die
// XL-Anteile eines IBNR-Schadens aus Historie und künftigen Zahlungen.
// Schneller als R, weil keine verlängerte Matrix und kein cum2inc nötig sind.
static void xl_cashflow(const IbnrInputs& ibnr,
                        int row,
                        const double* ibnr_payments,
                        const double* ibnr_future,
                        int last_used,
                        double* ibnr_reinsurance_xl_sum,
                        double& ibnr_xl_sum) {
   const int hist_dev_years_count = ibnr.hist_dev_years_count;
   double raw_cum_gross = 0.0;
   double raw_cum_indexed = 0.0;
   const double priority = ibnr.ibnr_xl_priority[row];
   const double limit = ibnr.ibnr_xl_limit[row];
   const double quota_factor = ibnr.ibnr_xl_quota_factor[row];
   for (int h = 0; h < hist_dev_years_count; ++h) {
      const double payment = ibnr_payments[h];
      raw_cum_gross += static_cast<double>(payment);
      if (payment != 0.0) {
         raw_cum_indexed += static_cast<double>(
            payment / ibnr.ibnr_xl_indices_per_claim[
               static_cast<size_t>(h) *
                  static_cast<size_t>(ibnr.ibnr_count) +
               static_cast<size_t>(row)]);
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
      std::min(hist_cum_gross * quota_factor - priority * hist_adj,
               limit * hist_adj),
      0.0);
   for (int col = 0; col <= last_used; ++col) {
      const double payment = ibnr_future[col];
      if (payment == 0.0) continue;
      raw_cum_gross += static_cast<double>(payment);
      raw_cum_indexed += static_cast<double>(
         payment / ibnr.ibnr_xl_indices_per_claim[
            static_cast<size_t>(hist_dev_years_count + col) *
               static_cast<size_t>(ibnr.ibnr_count) +
            static_cast<size_t>(row)]);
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
      const double xl_share = y - previous_y;
      previous_y = y;
      ibnr_reinsurance_xl_sum[
         static_cast<size_t>(col) *
            static_cast<size_t>(ibnr.ibnr_count) +
         static_cast<size_t>(row)] += xl_share;
      ibnr_xl_sum += xl_share;
   }
}

// Ersetzt sample_ibnr() aus sicr 1.1.1 (R/sicr.R:204; in aktuar4
// innerhalb von .sicr_simulate()). Zieht je IBNR-Schaden einen historischen Pool-Schaden,
// baut dessen Zahlungsstrom, indexiert ihn und bildet die großen IBNR-Anteile
// samt optionalem XL. Schneller als R, weil Scratch-Vektoren einmal angelegt
// werden und alle Schleifen ohne Vektorkopien laufen.
static IbnrResult sample_ibnr(const XlInputs& xl,
                              const IbnrInputs& ibnr,
                              int claims_count,
                              const double* gross_realisation,
                              double* ibnr_payments,
                              double* ibnr_future,
                              double* ibnr_sum,
                              double* ibnr_reinsurance_xl_sum) {
   IbnrResult result = {0.0, 0.0};
   for (int row = 0; row < ibnr.ibnr_count; ++row) {
      const int pool_start = ibnr.ibnr_pool_start[row] - 1;
      const int pool_length = ibnr.ibnr_pool_length[row];
      int pool_offset = 0;
      if (pool_length > 1) {
         // R sample(pool, 1): R_unif_index, bei Länge 1 kein Zufallszug.
         pool_offset = static_cast<int>(
            R_unif_index(static_cast<double>(pool_length)));
      }
      const int sampled_claim =
         ibnr.ibnr_pool_indices[pool_start + pool_offset];
      const int claim_index = sampled_claim - 1;
      const double shift = ibnr.ibnr_origin_years[row] -
         ibnr.claims_origin_years[claim_index];

      std::fill(ibnr_payments, ibnr_payments + ibnr.dev_years_count, 0.0);
      if (shift < static_cast<double>(ibnr.dev_years_count)) {
         const int s = static_cast<int>(shift);
         const int h_end = std::min(
            ibnr.dev_years_count, s + ibnr.hist_dev_years_count);
         if (s + 1 <= h_end) {
            for (int col = s; col < h_end; ++col) {
               ibnr_payments[col] = xl.history[
                  static_cast<size_t>(col - s) *
                     static_cast<size_t>(claims_count) +
                  static_cast<size_t>(claim_index)];
            }
         }
         const int g_start = s + ibnr.hist_dev_years_count + 1;
         if (g_start <= ibnr.dev_years_count) {
            const int g_count = ibnr.dev_years_count - g_start + 1;
            for (int k = 0; k < g_count; ++k) {
               ibnr_payments[g_start - 1 + k] = gross_realisation[
                  static_cast<size_t>(k) *
                     static_cast<size_t>(claims_count) +
                  static_cast<size_t>(claim_index)];
            }
         }
         for (int col = 0; col < ibnr.dev_years_count; ++col) {
            const double value = ibnr_payments[col];
            if (value != 0.0) {
               const double new_year =
                  ibnr.first_orig_year + static_cast<double>(col);
               const double old_year = new_year - shift;
               const int new_index = static_cast<int>(
                  new_year - ibnr.transition_factor_offset);
               const int old_index = static_cast<int>(
                  old_year - ibnr.transition_factor_offset);
               ibnr_payments[col] = value *
                  (ibnr.all_transition_factors[new_index] /
                   ibnr.all_transition_factors[old_index]);
            }
         }
      }

      const double leading = ibnr.ibnr_leading_zeros[row];
      const int lzf = static_cast<int>(std::min(
         250.0, std::max(0.0, leading - ibnr.hist_dev_years_count)));
      int last_used = -1;
      for (int col = 0; col < 250; ++col) {
         const double future_value =
            ibnr_payments[ibnr.hist_dev_years_count + col];
         ibnr_future[col] = future_value;
         if (future_value != 0.0) last_used = col;
         const double large_value = col < lzf ? 0.0 : future_value;
         ibnr_sum[
            static_cast<size_t>(col) *
               static_cast<size_t>(ibnr.ibnr_count) +
            static_cast<size_t>(row)] += large_value;
         result.large_sum += large_value;
      }

      if (xl.include_reinsurance && last_used >= 0) {
         xl_cashflow(
            ibnr, row, ibnr_payments, ibnr_future, last_used,
            ibnr_reinsurance_xl_sum, result.xl_sum);
      }
   }
   return result;
}

// Führt die Realisationen der known claims, XL-Rückversicherung, IBNR-Schäden
// und Annuitäten aus wie .sicr_simulate() in aktuar4 R/sicr.R und
// ruft dabei die obigen R-Ersatzfunktionen in derselben Reihenfolge auf.
// Schneller als R, weil alle Eingaben vor der Schleife in Pointer-Strukturen
// entpackt werden und pro Realisation kein R-Objekt angelegt wird.
// Misst die Zeit je Schritt und meldet Fortschritt an die Weboberfläche, damit
// sie den langsamsten Schritt und einen Live-Zähler anzeigen kann.
// [[Rcpp::export]]
Rcpp::List sicr_sim_known_cpp(Rcpp::List known, Rcpp::List xl,
                              Rcpp::List ibnr, Rcpp::List annuities, int n,
                              Rcpp::Nullable<Rcpp::Function> progress,
                              int progress_every) {
   if (progress_every < 1) {
      Rcpp::stop("progress_every must be at least 1");
   }
   Rcpp::RNGScope rng_scope;

   const bool report_progress = progress.isNotNull();
   SEXP progress_fun = report_progress ? progress.get() : R_NilValue;
   double step_seconds[6] = {0.0, 0.0, 0.0, 0.0, 0.0, 0.0};

   KnownInputs k;
   k.claims_count = Rcpp::as<int>(known["claims_count"]);
   k.end_of_tail = Rcpp::as<int>(known["end_of_tail"]);
   k.start_of_tail = Rcpp::as<int>(known["start_of_tail"]);
   k.number_of_reserve_classes =
      Rcpp::as<int>(known["number_of_reserve_classes"]);
   k.used_columns = Rcpp::as<int>(known["used_columns"]);
   Rcpp::NumericMatrix pools_matrix = known["pools_matrix"];
   k.pools_matrix = pools_matrix.begin();
   k.pools_rows = pools_matrix.nrow();
   Rcpp::NumericVector pool_lookup_start = known["pool_lookup_start"];
   k.pool_lookup_start = pool_lookup_start.begin();
   Rcpp::NumericVector pool_lookup_size = known["pool_lookup_size"];
   k.pool_lookup_size = pool_lookup_size.begin();
   Rcpp::NumericVector future_transition_factors =
      known["future_transition_factors"];
   k.future_transition_factors = future_transition_factors.begin();
   Rcpp::NumericVector initial_reserve_class =
      known["initial_reserve_class"];
   k.initial_reserve_class = initial_reserve_class.begin();
   Rcpp::NumericVector initial_dev_year = known["initial_dev_year"];
   k.initial_dev_year = initial_dev_year.begin();
   k.start_tail_d = static_cast<double>(k.start_of_tail);
   k.end_tail_d = static_cast<double>(k.end_of_tail);
   k.tail_denom = k.end_tail_d - k.start_tail_d + 1.0;
   k.nres_d = static_cast<double>(k.number_of_reserve_classes);

   XlInputs xl_in;
   xl_in.include_reinsurance = Rcpp::as<int>(xl["include_reinsurance"]);
   Rcpp::NumericMatrix history = xl["history"];
   xl_in.history = history.begin();
   xl_in.historical_columns = history.ncol();
   Rcpp::NumericMatrix xl_indices_per_claim = xl["xl_indices_per_claim"];
   xl_in.xl_indices_per_claim = xl_indices_per_claim.begin();
   Rcpp::NumericVector xl_priority = xl["xl_priority"];
   xl_in.xl_priority = xl_priority.begin();
   Rcpp::NumericVector xl_limit = xl["xl_limit"];
   xl_in.xl_limit = xl_limit.begin();
   Rcpp::NumericVector xl_quota_factor = xl["xl_quota_factor"];
   xl_in.xl_quota_factor = xl_quota_factor.begin();
   Rcpp::NumericVector xl_y_history_end = xl["xl_y_history_end"];
   xl_in.xl_y_history_end = xl_y_history_end.begin();

   IbnrInputs ib;
   ib.include_ibnr = Rcpp::as<int>(ibnr["include_ibnr"]);
   ib.ibnr_count = Rcpp::as<int>(ibnr["ibnr_count"]);
   ib.hist_dev_years_count =
      Rcpp::as<int>(ibnr["hist_dev_years_count"]);
   ib.dev_years_count = Rcpp::as<int>(ibnr["dev_years_count"]);
   Rcpp::NumericVector ibnr_origin_years = ibnr["ibnr_origin_years"];
   ib.ibnr_origin_years = ibnr_origin_years.begin();
   Rcpp::NumericVector claims_origin_years = ibnr["claims_origin_years"];
   ib.claims_origin_years = claims_origin_years.begin();
   Rcpp::IntegerVector ibnr_pool_indices = ibnr["ibnr_pool_indices"];
   ib.ibnr_pool_indices = ibnr_pool_indices.begin();
   Rcpp::IntegerVector ibnr_pool_start = ibnr["ibnr_pool_start"];
   ib.ibnr_pool_start = ibnr_pool_start.begin();
   Rcpp::IntegerVector ibnr_pool_length = ibnr["ibnr_pool_length"];
   ib.ibnr_pool_length = ibnr_pool_length.begin();
   Rcpp::NumericVector ibnr_leading_zeros = ibnr["ibnr_leading_zeros"];
   ib.ibnr_leading_zeros = ibnr_leading_zeros.begin();
   ib.first_orig_year = Rcpp::as<double>(ibnr["first_orig_year"]);
   Rcpp::NumericVector all_transition_factors =
      ibnr["all_transition_factors"];
   ib.all_transition_factors = all_transition_factors.begin();
   ib.transition_factor_offset =
      Rcpp::as<double>(ibnr["transition_factor_offset"]);
   Rcpp::NumericMatrix ibnr_xl_indices_per_claim =
      ibnr["ibnr_xl_indices_per_claim"];
   ib.ibnr_xl_indices_per_claim = ibnr_xl_indices_per_claim.begin();
   Rcpp::NumericVector ibnr_xl_priority = ibnr["ibnr_xl_priority"];
   ib.ibnr_xl_priority = ibnr_xl_priority.begin();
   Rcpp::NumericVector ibnr_xl_limit = ibnr["ibnr_xl_limit"];
   ib.ibnr_xl_limit = ibnr_xl_limit.begin();
   Rcpp::NumericVector ibnr_xl_quota_factor =
      ibnr["ibnr_xl_quota_factor"];
   ib.ibnr_xl_quota_factor = ibnr_xl_quota_factor.begin();

   AnnuityInputs an;
   an.include_active_annuities =
      Rcpp::as<int>(annuities["include_active_annuities"]);
   Rcpp::NumericMatrix active_annuities_payments =
      annuities["active_annuities_payments"];
   an.active_annuities_payments = active_annuities_payments.begin();
   Rcpp::NumericMatrix active_annuities_probabilities =
      annuities["active_annuities_probabilities"];
   an.active_annuities_probabilities =
      active_annuities_probabilities.begin();
   an.active_count = active_annuities_probabilities.nrow();
   Rcpp::IntegerVector active_annuity_claim_index =
      annuities["active_annuity_claim_index"];
   an.active_annuity_claim_index = active_annuity_claim_index.begin();
   an.include_future_annuities =
      Rcpp::as<int>(annuities["include_future_annuities"]);
   Rcpp::NumericMatrix future_annuities_payments =
      annuities["future_annuities_payments"];
   an.future_annuities_payments = future_annuities_payments.begin();
   Rcpp::NumericMatrix future_annuities_probabilities =
      annuities["future_annuities_probabilities"];
   an.future_annuities_probabilities =
      future_annuities_probabilities.begin();
   an.future_count = future_annuities_probabilities.nrow();
   Rcpp::NumericVector future_annuity_ratio =
      annuities["future_annuity_ratio"];
   an.future_annuity_ratio = future_annuity_ratio.begin();
   Rcpp::NumericVector future_dev_year_since_large =
      annuities["future_dev_year_since_large"];
   an.future_dev_year_since_large =
      future_dev_year_since_large.begin();

   const int claims_count = k.claims_count;
   const int used_columns = k.used_columns;
   const int xl_columns = 250;
   const int historical_columns =
      xl_in.include_reinsurance ? xl_in.historical_columns : 0;
   // IBNR liest die volle 250-Spalten-Breite der Bruttomatrix, auch Nullen.
   const int realisation_columns =
      ib.include_ibnr ? xl_columns : used_columns;
   const size_t matrix_size =
      static_cast<size_t>(claims_count) *
      static_cast<size_t>(realisation_columns);

   Rcpp::NumericMatrix gross_accum(claims_count, used_columns);
   Rcpp::NumericMatrix claim_accum(claims_count, used_columns);
   Rcpp::NumericMatrix active_accum(
      an.include_active_annuities ? claims_count : 0,
      an.include_active_annuities ? used_columns : 0);
   Rcpp::NumericMatrix future_accum(
      an.include_future_annuities ? claims_count : 0,
      an.include_future_annuities ? used_columns : 0);
   Rcpp::NumericVector gross_results(n);
   Rcpp::NumericMatrix reinsurance_xl_accum(
      xl_in.include_reinsurance ? claims_count : 0,
      xl_in.include_reinsurance ? xl_columns : 0);
   Rcpp::NumericVector reinsurance_results(
      xl_in.include_reinsurance ? n : 0);
   Rcpp::NumericMatrix ibnr_sum(
      ib.include_ibnr ? ib.ibnr_count : 0,
      ib.include_ibnr ? xl_columns : 0);
   Rcpp::NumericMatrix ibnr_reinsurance_xl_sum(
      (ib.include_ibnr && xl_in.include_reinsurance) ? ib.ibnr_count : 0,
      (ib.include_ibnr && xl_in.include_reinsurance) ? xl_columns : 0);

   std::vector<double> current_class(claims_count);
   std::vector<double> current_dev_year(claims_count);
   std::vector<double> claim_realisation(matrix_size);
   std::vector<double> gross_realisation(matrix_size);
   std::vector<double> active_realisation;
   std::vector<double> future_realisation;
   std::vector<int> future_annuities_indices;
   if (an.include_active_annuities) {
      active_realisation.assign(
         static_cast<size_t>(claims_count) *
            static_cast<size_t>(used_columns),
         0.0);
   }
   if (an.include_future_annuities) {
      future_realisation.assign(
         static_cast<size_t>(claims_count) *
            static_cast<size_t>(used_columns),
         0.0);
      future_annuities_indices.assign(
         static_cast<size_t>(claims_count) *
            static_cast<size_t>(5 * k.end_of_tail),
         0);
   }
   std::vector<double> history_gross_end(claims_count, 0.0);
   std::vector<double> history_indexed_end(claims_count, 0.0);
   std::vector<double> ibnr_payments(
      ib.include_ibnr ? ib.dev_years_count : 0, 0.0);
   std::vector<double> ibnr_future(
      ib.include_ibnr ? xl_columns : 0, 0.0);

   if (xl_in.include_reinsurance) {
      // Einfache double-Summen: Abweichung ~1e-10 relativ, weit unter der Schwelle 1e-4 relativ.
      for (int claim = 0; claim < claims_count; ++claim) {
         double gross_end = 0.0;
         double indexed_end = 0.0;
         for (int col = 0; col < historical_columns; ++col) {
            const double payment = xl_in.history[
               static_cast<size_t>(col) *
                  static_cast<size_t>(claims_count) +
               static_cast<size_t>(claim)];
            gross_end += static_cast<double>(payment);
            indexed_end += static_cast<double>(
               payment / xl_in.xl_indices_per_claim[
                  static_cast<size_t>(col) *
                     static_cast<size_t>(claims_count) +
                  static_cast<size_t>(claim)]);
         }
         history_gross_end[claim] = gross_end;
         history_indexed_end[claim] = indexed_end;
      }
   }

   for (int realisation = 0; realisation < n; ++realisation) {
      for (int claim = 0; claim < claims_count; ++claim) {
         current_class[claim] = k.initial_reserve_class[claim];
         current_dev_year[claim] = k.initial_dev_year[claim];
      }
      std::fill(claim_realisation.begin(), claim_realisation.end(), 0.0);
      if (an.include_future_annuities) {
         std::fill(future_realisation.begin(), future_realisation.end(), 0.0);
      }

      auto t_mark = std::chrono::steady_clock::now();
      for (int year = 1; year <= k.end_of_tail; ++year) {
         sample_next_year(
            k, an.include_future_annuities, year,
            current_class.data(), current_dev_year.data(),
            claim_realisation.data(),
            future_annuities_indices.empty()
               ? nullptr
               : future_annuities_indices.data());
      }
      auto t_now = std::chrono::steady_clock::now();
      step_seconds[0] +=
         std::chrono::duration<double>(t_now - t_mark).count();
      t_mark = t_now;

      if (an.include_active_annuities) {
         roll_out_active_annuities(
            an, claims_count, active_realisation.data());
         t_now = std::chrono::steady_clock::now();
         step_seconds[1] +=
            std::chrono::duration<double>(t_now - t_mark).count();
         t_mark = t_now;
      }

      if (an.include_future_annuities) {
         roll_out_annuity(
            k, an, future_realisation.data(),
            future_annuities_indices.data());
         t_now = std::chrono::steady_clock::now();
         step_seconds[2] +=
            std::chrono::duration<double>(t_now - t_mark).count();
         t_mark = t_now;
      }

      std::fill(gross_realisation.begin(), gross_realisation.end(), 0.0);
      double realisation_sum = 0.0;
      for (int col = 0; col < used_columns; ++col) {
         for (int claim = 0; claim < claims_count; ++claim) {
            const size_t idx =
               static_cast<size_t>(col) *
                  static_cast<size_t>(claims_count) +
               static_cast<size_t>(claim);
            const double claim_value = claim_realisation[idx];
            double gross_value = claim_value;
            double active_value = 0.0;
            double future_value = 0.0;
            if (an.include_active_annuities) {
               active_value = active_realisation[idx];
               gross_value = gross_value + active_value;
            }
            if (an.include_future_annuities) {
               future_value = future_realisation[idx];
               gross_value = gross_value + future_value;
            }
            gross_realisation[idx] = gross_value;
            gross_accum(claim, col) += gross_value;
            claim_accum(claim, col) += claim_value;
            if (an.include_active_annuities) {
               active_accum(claim, col) += active_value;
            }
            if (an.include_future_annuities) {
               future_accum(claim, col) += future_value;
            }
            realisation_sum += gross_value;
         }
      }
      gross_results[realisation] = realisation_sum;
      t_now = std::chrono::steady_clock::now();
      step_seconds[3] +=
         std::chrono::duration<double>(t_now - t_mark).count();
      t_mark = t_now;

      if (xl_in.include_reinsurance) {
         const double realisation_reinsurance_sum = xl_cashflow(
            xl_in, k, gross_realisation.data(),
            history_gross_end.data(), history_indexed_end.data(),
            reinsurance_xl_accum.begin());
         reinsurance_results[realisation] = realisation_reinsurance_sum;
         t_now = std::chrono::steady_clock::now();
         step_seconds[4] +=
            std::chrono::duration<double>(t_now - t_mark).count();
         t_mark = t_now;
      }

      if (ib.include_ibnr) {
         const IbnrResult ibnr_result = sample_ibnr(
            xl_in, ib, claims_count, gross_realisation.data(),
            ibnr_payments.data(), ibnr_future.data(),
            ibnr_sum.begin(), ibnr_reinsurance_xl_sum.begin());
         gross_results[realisation] += ibnr_result.large_sum;
         if (xl_in.include_reinsurance) {
            reinsurance_results[realisation] += ibnr_result.xl_sum;
         }
         t_now = std::chrono::steady_clock::now();
         step_seconds[5] +=
            std::chrono::duration<double>(t_now - t_mark).count();
         t_mark = t_now;
      }

      const int done = realisation + 1;
      if (report_progress &&
          (done % progress_every == 0 || done == n)) {
         Rcpp::Function callback(progress_fun);
         callback(done);
      }
   }

   const double n_d = static_cast<double>(n);
   for (int col = 0; col < used_columns; ++col) {
      for (int claim = 0; claim < claims_count; ++claim) {
         gross_accum(claim, col) /= n_d;
         claim_accum(claim, col) /= n_d;
      }
   }
   if (xl_in.include_reinsurance) {
      for (int col = 0; col < xl_columns; ++col) {
         for (int claim = 0; claim < claims_count; ++claim) {
            reinsurance_xl_accum(claim, col) /= n_d;
         }
      }
   }

   Rcpp::NumericVector step_seconds_out(6);
   for (int i = 0; i < 6; ++i) {
      step_seconds_out[i] = step_seconds[i];
   }
   step_seconds_out.attr("names") = Rcpp::CharacterVector::create(
      "known", "active_annuities", "future_annuities",
      "aggregation", "xl", "ibnr");

   return Rcpp::List::create(
      Rcpp::Named("gross_accum") = gross_accum,
      Rcpp::Named("claim_accum") = claim_accum,
      // IBNR-Summen bleiben ungeteilt; R mittelt sie erst nach der Schleife.
      Rcpp::Named("active_accum") = active_accum,
      Rcpp::Named("future_accum") = future_accum,
      Rcpp::Named("gross_results") = gross_results,
      Rcpp::Named("reinsurance_xl_accum") = reinsurance_xl_accum,
      Rcpp::Named("reinsurance_results") = reinsurance_results,
      Rcpp::Named("ibnr_sum") = ibnr_sum,
      Rcpp::Named("ibnr_reinsurance_xl_sum") = ibnr_reinsurance_xl_sum,
      Rcpp::Named("step_seconds") = step_seconds_out);
}
