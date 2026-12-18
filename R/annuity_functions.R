#' Create matrix of agreed future payments (without mortality probabilities)
#'
#' @description
#' Creates a matrix with one row per annuitiy and agreed future payments in columns. Mortality probabilities
#' are not taken into account here.
#'
#' @param annuities dataframe, see description of `pool_of_annuities` in details of [prepare_data()].
#' @param last_orig_year Integer value for the last origin year which will also be treated as the last calendar year,
#' usually the calendar year just ended.
#' @param indices dataframe for indexation, see details of [prepare_data()].
#' Only needed if at least one annuity's calendar_year is not equal to last_orig_year, in particular not needed for
#' rolling out active annuities. Default: Null
#' @param future_annuities TRUE if this function is used to calculate future annuities, FALSE for known annuities.
#' Default: FALSE
#'
#' @details
#' In order to reduce computing time when rolling out annuities, they are split into two matrices, one with agreed
#' future payments and one with the corresponding survival probabilities. This is the function for the first. \cr \cr
#' The function uses the entries of the columns `Annual_payment`, `Dynamic`, `Annuity_start` and `Annuity_end` to
#' create the deterministic agreed future payments. If `Calendar_year` is not equal to `last_orig_year`, the
#' payments are indexed to `last_orig_year` which is important when using annuity pools to predict future annuities.
#' In this case the dataframe `indices` is needed.
#'
#' @return dataframe with one row per row in 'annuities' and 130 columns for future possible payments
#' @export
#'
#' @examples
#' # this example uses data provided with this package
#' # Example without indexation
#' print(minimal_active_annuities_xmpl)
#'
#' # show only the first 10 columns
#' generate_annuity_payments(annuities = minimal_active_annuities_xmpl,
#'                           last_orig_year = 2023)[,1:10]
#'
#' # Example with indexation
#' print(minimal_pool_of_annuities_xmpl)
#'
#' # show only the first 10 columns
#' generate_annuity_payments(annuities = minimal_pool_of_annuities_xmpl,
#'                           last_orig_year = 2023,
#'                           indices = indices_xmpl,
#'                           future_annuities = TRUE)[,1:10]
#' @importFrom utils tail
generate_annuity_payments <- function(annuities,
                                      last_orig_year,
                                      indices = NULL,
                                      future_annuities = FALSE){
   if (NROW(annuities) < 1) {return(NULL)}

   # find parameters
   leading_zeros <- pmax(0, annuities$Annuity_start - annuities$Entering_year)
   lasting <- ifelse(annuities$Annuity_end == 0, 130, annuities$Annuity_end - annuities$Annuity_start)
   cut_first <- annuities$Calendar_year - annuities$Entering_year + 1
   # if future annuities are sampled from a pool of historic annuities, the start year has to be shifted by 1.
   # This way the payments in the annuities' entering year will also be considered, in contrast to known annuities
   # where payments from annuities' entering year have alrady been made.
   if (future_annuities) {cut_first <- cut_first - 1}

   # index annual payment if necessary
   if (any(annuities$Calendar_year != last_orig_year)) {
      indexed_payment_per_year <- apply_index(payments = annuities$Annual_payment,
                                              original_cal_years = annuities$Calendar_year,
                                              new_cal_years = last_orig_year,
                                              indices = indices)
   } else {
      indexed_payment_per_year <- annuities$Annual_payment
   }

   # keep the historic row loop for non-finite values and unusual shapes
   fast_path <- is.numeric(annuities$Dynamic) &&
      is.numeric(indexed_payment_per_year) &&
      all(is.finite(annuities$Dynamic)) &&
      all(is.finite(indexed_payment_per_year)) &&
      all(is.finite(leading_zeros)) &&
      all(is.finite(lasting)) &&
      all(is.finite(cut_first)) &&
      all(leading_zeros >= 0 & leading_zeros == floor(leading_zeros)) &&
      all(lasting >= 0 & lasting == floor(lasting)) &&
      all(cut_first == floor(cut_first))
   if (!fast_path) {
      return(.generate_annuity_payments_reference(annuities = annuities,
                                                  leading_zeros = leading_zeros,
                                                  lasting = lasting,
                                                  cut_first = cut_first,
                                                  indexed_payment_per_year = indexed_payment_per_year))
   }

   n <- NROW(annuities)
   annuity_payments <- matrix(0, nrow = n, ncol = 130L)
   shifts <- ifelse(cut_first > 0, cut_first, 0)
   bases <- 1 + annuities$Dynamic
   first_columns <- pmax(1, leading_zeros + 1 - shifts)
   last_columns <- pmin(130, leading_zeros + lasting + 1 - shifts)
   for (current_row in seq_len(n)) {
      first_column <- first_columns[current_row]
      last_column <- last_columns[current_row]
      if (first_column <= last_column) {
         exponents <- (first_column:last_column) + shifts[current_row] -
            leading_zeros[current_row] - 1
         annuity_payments[current_row, first_column:last_column] <-
            indexed_payment_per_year[current_row] * bases[current_row]^exponents
      }
   }
   annuity_payments[is.na(annuity_payments)] <- 0

   return(annuity_payments)
}


.generate_annuity_payments_reference <- function(annuities,
                                                 leading_zeros,
                                                 lasting,
                                                 cut_first,
                                                 indexed_payment_per_year) {
   # Skeleton of annuity payments
   annuity_payments <- matrix(0, nrow = NROW(annuities), ncol = 130)

   # loop through rows
   for (current_row in 1:NROW(annuity_payments)) {
      # build payments
      payments <- c(rep(0, leading_zeros[current_row]),
                    indexed_payment_per_year[current_row] *
                       (1 + annuities$Dynamic[current_row])^(0:(lasting[current_row])))
      if (cut_first[current_row] > 0) {payments <- tail(payments, -cut_first[current_row])}
      length(payments) <- 130
      payments[is.na(payments)] <- 0
      annuity_payments[current_row,] <- payments
   }

   return(annuity_payments)
}


#' Create matrix of future mortality probabilities
#'
#' @description
#' Creates a matrix with one row per annuitiy and mortality probabilities in columns.
#'
#' @param annuities dataframe, see description of `pool_of_annuities` in details of [prepare_data()].
#' @param mortality dataframe, see description of [mortality_xmpl].
#' @param age_shift dataframe, see description of [age_shift_xmpl].
#'
#' @details
#' In order to reduce computing time when rolling out annuities, they are split into two matrices, one with agreed
#' future payments and one with the corresponding survival probabilities. This is the function for the latter. \cr \cr
#' The function uses the biometric entries of the dataframe `annuities` to
#' create the matrix of the corresponding probabilities. \cr \cr
#' The first column is always 0 due to the assumption that annuities are paid in advance at the start of the year. \cr \cr
#'
#' @return dataframe with one row per row in 'annuities' and 130 columns for future mortality probabilities.
#' @export
#'
#' @examples
#' # this example uses data provided with this package
#' print(minimal_active_annuities_xmpl)
#'
#' # show only the first 10 columns
#' generate_annuity_probabilities(annuities = minimal_active_annuities_xmpl,
#'                                mortality = mortality_xmpl,
#'                                age_shift = age_shift_xmpl)[,1:10]
generate_annuity_probabilities <- function(annuities, mortality, age_shift) {

   # An error may occur if the minimal age shift from age_shift is lower than the minimal age from mortality.
   # In this case the dataframe mortality is extended by the needed additional rows.
   # A warning shall indicate that the dataframe mortality should be completed.
   for (gender in c("m", "f")) {
      min_age <- min(mortality$Age[mortality$Gender == gender])
      min_age_shift <- min(age_shift$Age_shift[age_shift$Gender == gender])
      if (min_age > min_age_shift) {
         mortality <- rbind(mortality,
                            data.frame(Gender = gender,
                                       Age = min_age_shift:(min_age - 1),
                                       Probability = mortality$Probability[mortality$Gender == gender & mortality$Age == min_age]))
         warning(paste0("The minimal age shift in age_shift for gender ", gender, " is ", min_age_shift,
                        " but the minimal age with a probability in the dataframe 'mortality' is ", min_age,
                        ". This probability will be used for ages lower than ", min_age, "."))
      }
   }
   mortality <- mortality[order(mortality$Gender, mortality$Age), ]

   gender <- ifelse(annuities$Gender == "w", "f", annuities$Gender) # Prevent error from german language

   fast_path <- NROW(annuities) >= 1 &&
      is.numeric(annuities$Birth_year) &&
      is.numeric(annuities$Calendar_year) &&
      all(is.finite(annuities$Birth_year)) &&
      all(is.finite(annuities$Calendar_year)) &&
      !anyNA(gender) &&
      is.data.frame(age_shift) &&
      nrow(age_shift) >= 1 &&
      is.numeric(age_shift$Birth_year) &&
      is.numeric(age_shift$Age_shift) &&
      !anyNA(age_shift$Gender) &&
      !anyNA(age_shift$Birth_year) &&
      !anyNA(age_shift$Age_shift) &&
      all(is.finite(age_shift$Birth_year)) &&
      all(is.finite(age_shift$Age_shift))

   if (fast_path) {
      age_shift_state <- .annuity_age_shift_fast(gender = gender,
                                                 birth_year = annuities$Birth_year,
                                                 age_shift = age_shift)
      if (!is.null(age_shift_state)) {
         age <- annuities$Calendar_year - annuities$Birth_year + age_shift_state$values
         if (!anyNA(age) && all(is.finite(age))) {
            for (i in seq_along(age)) {
               if (age_shift_state$low[i]) {
                  warning("birth_year is smaller than every Birth_year in age_shift and is set to the minimum Birth_year")
               }
               if (age_shift_state$high[i]) {
                  warning("birth_year is greater than every Birth_year in age_shift and is set to the maximum Birth_year")
               }
            }
            return(.annuity_probabilities_fast(gender = gender,
                                               age = age,
                                               mortality = mortality))
         }
      }
   }

   return(.annuity_probabilities_reference(annuities = annuities,
                                           mortality = mortality,
                                           age_shift = age_shift))
}


.annuity_age_shift_fast <- function(gender, birth_year, age_shift) {
   n <- length(birth_year)
   values <- numeric(n)
   low <- rep(FALSE, n)
   high <- rep(FALSE, n)
   gender_values <- unique(gender)
   for (current_gender in gender_values) {
      age_rows <- which(age_shift$Gender == current_gender)
      if (length(age_rows) == 0) {
         return(NULL)
      }
      birth_years <- age_shift$Birth_year[age_rows]
      if (anyDuplicated(birth_years)) {
         return(NULL)
      }
      min_birth_year <- min(birth_years)
      max_birth_year <- max(birth_years)
      gender_rows <- which(gender == current_gender)
      current_birth_years <- birth_year[gender_rows]
      low_current <- current_birth_years < min_birth_year
      high_current <- current_birth_years > max_birth_year
      clamped <- current_birth_years
      clamped[low_current] <- min_birth_year
      clamped[high_current] <- max_birth_year
      matched <- match(clamped, birth_years)
      if (anyNA(matched)) {
         return(NULL)
      }
      values[gender_rows] <- age_shift$Age_shift[age_rows][matched]
      low[gender_rows] <- low_current
      high[gender_rows] <- high_current
   }
   list(values = as.integer(values), low = low, high = high)
}


.annuity_probabilities_fast <- function(gender, age, mortality) {
   n <- length(age)
   result <- matrix(0, nrow = n, ncol = 130L)
   for (current_gender in unique(gender)) {
      gender_rows <- which(gender == current_gender)
      ages <- age[gender_rows]
      unique_ages <- unique(ages)
      probs_by_age <- matrix(0, nrow = length(unique_ages), ncol = 130L)
      mortality_rows <- mortality$Gender == current_gender
      for (k in seq_along(unique_ages)) {
         current_age <- unique_ages[k]
         sp <- c(1, cumprod(1 - mortality$Probability[mortality_rows & mortality$Age %in% (current_age:121)]))
         length(sp) <- 130
         sp[is.na(sp)] <- 0
         probs_by_age[k, ] <- 1 - sp
      }
      result[gender_rows, ] <- probs_by_age[match(ages, unique_ages), , drop = FALSE]
   }
   return(result)
}


.annuity_probabilities_reference <- function(annuities, mortality, age_shift) {
   # the following helper function selects the age shift for specific gender and birth year and handles possible errors
   f_age_shift <- function(gender, birth_year) {
      ### non-vectorized version
      non_vec_f <- function(gender, birth_year) {
         # An error may occur if birth_year is not found in age_shift$Birth_year.
         # Minimising to greatest and maximising to lowest birth year delivers a suitable age shift though.
         min_birth_year <- min(age_shift$Birth_year[age_shift$Gender == gender])
         max_birth_year <- max(age_shift$Birth_year[age_shift$Gender == gender])
         if (birth_year < min_birth_year) {
            birth_year <- min_birth_year
            warning("birth_year is smaller than every Birth_year in age_shift and is set to the minimum Birth_year")
         }
         if (birth_year > max_birth_year) {
            birth_year <- max_birth_year
            warning("birth_year is greater than every Birth_year in age_shift and is set to the maximum Birth_year")
         }

         age_shift$Age_shift[age_shift$Gender == gender & age_shift$Birth_year == birth_year]}

      ### vectorized version
      vec_f <- Vectorize(non_vec_f, vectorize.args = c("gender", "birth_year"))

      return(as.integer(vec_f(gender, birth_year)))
   }

   # non-vectorized function
   non_vec_f <- function(gender, age) {
      sp <- c(1, cumprod(1 - with(mortality, {Probability[Gender == gender & Age %in% (age:121)]})))
      length(sp) <- 130
      sp[is.na(sp)] <- 0
      return(sp)
   }

   # vectorized function
   vec_f <- Vectorize(non_vec_f, vectorize.args = c("gender", "age"), USE.NAMES = FALSE)

   gender <- ifelse(annuities$Gender == "w", "f", annuities$Gender) # Prevent error from german language
   age <- annuities$Calendar_year - annuities$Birth_year + f_age_shift(gender, annuities$Birth_year)
   return(1 - t(vec_f(gender, age)))
}


#' Rolling out one or more annuities
#'
#' @param payments numeric vector or matrix of agreed future payments with one row per annuity and 130 columns for future payments.
#' @param probs numeric vector or matrix with to `payments` corresponding mortality probabilities. Must be of same size as `payments`.
#' @param stop.at Chose between `random_death_year` (stochastic approach) and `end_of_probs` (deterministic approach).
#' The first samples a random death year of the annuity recipient and returns the agreed payments up to that year and 0 after.
#' The latter multiplies the payments with the corresponding mortality probabilities and returns a best estimate payment per year.
#'
#' @return numeric matrix of the same size as `payments` with future annuity payments.
#' @export
#'
#' @examples
#' # this example uses data provided with this package
#' print(minimal_active_annuities_xmpl)
#'
#' # Create payments matrix
#' payments <- generate_annuity_payments(annuities = minimal_active_annuities_xmpl,
#'                                       last_orig_year = 2023)
#' print(payments[,1:10])
#'
#' # Create probability matrix
#' probs <- generate_annuity_probabilities(annuities = minimal_active_annuities_xmpl,
#'                                         mortality = mortality_xmpl,
#'                                         age_shift = age_shift_xmpl)
#' print(probs[,1:10])
#'
#' # stochastic with random death year
#' roll_out_annuity(payments, probs, stop.at = "random_death_year")
#'
#' # deterministic multiplying with mortality probabilities
#' roll_out_annuity(payments, probs, stop.at = "end_of_probs")
#' @importFrom stats runif
roll_out_annuity <- function(payments, probs, stop.at = "random_death_year"){
   if (stop.at == "random_death_year") {
      if (is.matrix(probs)) {
         # Generate random number of future survival years.
         n <- NROW(probs)
         random_numbers <- runif(n)
         survival_years <- max.col(random_numbers <= probs,
                                   ties.method = "first")
         return((col(matrix(nrow = n, ncol = 130)) < survival_years) * payments)
      } else {
         return((seq(130) < which.max(runif(1) <= probs)) * payments)
      }
   }

   if (stop.at == "end_of_probs") {
      return(payments * (1 - probs))
   }

   if (!stop.at %in% c("random_death_year", "end_of_probs")) {
      stop("stop.at must be 'random_death_year' or 'end_of_probs'")
   }
}


#' Rolling out active annuities corresponding to large claims
#'
#' @param payments_active_annuities matrix of agreed future payments corresponding to active annuities, see [generate_annuity_payments()].
#' @param probs_active_annuities matrix of mortality probabilities corresponding to active annuities, see [generate_annuity_probabilities()].
#' @param active_annuities Dataframe of active annuities, see [active_annuities_xmpl].
#' @param large_claims_list Dataframe of large claims generated with [generate_claims_list()].
#'
#' @return Numeric matrix with one row per large claim and 130 future annuity payments.
#'
#' @export
#'
#' @examples
#' # this example uses data provided with this package
#' print(minimal_active_annuities_xmpl)
#'
#' # Create payments matrix
#' payments <- generate_annuity_payments(annuities = minimal_active_annuities_xmpl,
#'                                       last_orig_year = 2023)
#' print(payments[,1:10])
#'
#' # Create probability matrix
#' probs <- generate_annuity_probabilities(annuities = minimal_active_annuities_xmpl,
#'                                         mortality = mortality_xmpl,
#'                                         age_shift = age_shift_xmpl)
#' print(probs[,1:10])
#'
#' # Create large claims list
#' extended_claims_data <- prepare_data(claims_data = minimal_claims_data_xmpl,
#'                                      indices = indices_xmpl,
#'                                      threshold = 400000,
#'                                      first_orig_year = 1989,
#'                                      last_orig_year = 2023,
#'                                      expected_year_of_growing_large = 3,
#'                                      reserve_classes = c(1, 200001, 400001, 700001, 1400001),
#'                                      pool_of_annuities = minimal_pool_of_annuities_xmpl)
#'
#' large_claims_list <- generate_claims_list(extended_claims_data = extended_claims_data,
#'                                           first_orig_year = 1989,
#'                                           last_orig_year = 2023)
#'
#' roll_out_active_annuities(payments_active_annuities = payments,
#'                           probs_active_annuities = probs,
#'                           active_annuities = minimal_active_annuities_xmpl,
#'                           large_claims_list = large_claims_list)
roll_out_active_annuities <- function(payments_active_annuities,
                                      probs_active_annuities,
                                      active_annuities,
                                      large_claims_list){
   if (is.null(payments_active_annuities) | is.null(probs_active_annuities)) {
      return(matrix(0, nrow = NROW(large_claims_list), ncol = 130))}

   # roll out annuities
   cut_payments <- roll_out_annuity(payments = payments_active_annuities,
                                    probs = probs_active_annuities,
                                    stop.at = "random_death_year")

   # Sometimes one claim is assigned to more than one annuity. They have to be aggregated in that case.
   annuity_sum_per_claim <- rowsum(cut_payments, active_annuities$Claim_id)

   # Assigning the annuity sums to the claims
   result_matrix <- annuity_sum_per_claim[match(large_claims_list$Claim_id, rownames(annuity_sum_per_claim)),]

   # claims without assigned annuity will get NAs that must be set to 0.
   result_matrix[is.na(result_matrix)] <- 0

   # add rownames
   rownames(result_matrix) <- large_claims_list$Claim_id

   return(result_matrix)
}


#' Generate annuities prediction per development year from rolled out single annuities
#'
#' @param annuities dataframe, see description of `pool_of_annuities` in details of [prepare_data()].
#' @param annuities_rolled_out matrix as result of [roll_out_annuity()]
#' @param first_orig_year Integer value for the first origin year, will be treated as the first observed calendar year.
#' @param last_orig_year Integer value for the last origin year which will also be treated as the last calendar year,
#' usually the calendar year that just ended.
#'
#' @return numeric matrix with one row per year between `first_orig_year` and `last_orig_year` and 250 columns for
#' predicted future annuity payments.
#' @export
#'
#' @examples
#' # this example uses data provided with this package
#' print(minimal_active_annuities_xmpl)
#'
#' # Create payments matrix
#' payments <- generate_annuity_payments(annuities = minimal_active_annuities_xmpl,
#'                                       last_orig_year = 2023)
#' print(payments[,1:10])
#'
#' # Create probability matrix
#' probs <- generate_annuity_probabilities(annuities = minimal_active_annuities_xmpl,
#'                                         mortality = mortality_xmpl,
#'                                         age_shift = age_shift_xmpl)
#' print(probs[,1:10])
#'
#' annuities_rolled_out <- roll_out_annuity(payments = payments,
#'                                          probs = probs,
#'                                          stop.at = "random_death_year")
#'
#' # only print the first 10 columns
#' generate_annuities_prediction(annuities = minimal_active_annuities_xmpl,
#'                               annuities_rolled_out = annuities_rolled_out,
#'                               first_orig_year = 1989,
#'                               last_orig_year = 2023)[,1:10]
generate_annuities_prediction <- function(annuities,
                                          annuities_rolled_out,
                                          first_orig_year,
                                          last_orig_year) {
   orig_years <- first_orig_year:last_orig_year

   result_matrix <- skeleton_prediction(first_orig_year = first_orig_year,
                                        last_orig_year = last_orig_year)

   if (NROW(annuities) < 1) {return(result_matrix)}

   # preserve the historic NA comparison behaviour of the per-row scan
   if (anyNA(annuities$Claim_id)) {
      for (i in 1:NROW(annuities)) {
         claim_number <- annuities$Claim_id[i]
         year_indices <- match(annuities$Origin_year[annuities$Claim_id == claim_number], orig_years)[1]
         if (!is.na(year_indices)) {
            result_matrix[year_indices, ] <-
               result_matrix[year_indices, ] +
               c(annuities_rolled_out[i, ], rep(0, 120))
         }
      }
      return(result_matrix)
   }

   # determine each claim's first Origin_year once instead of scanning per row
   first_claim_rows <- match(annuities$Claim_id, annuities$Claim_id)
   first_claim_rows[is.na(annuities$Claim_id)] <- NA_integer_
   year_indices <- match(annuities$Origin_year[first_claim_rows], orig_years)

   # group rows by target year and keep the original row addition order
   valid_rows <- which(!is.na(year_indices))
   if (length(valid_rows) > 0) {
      row_groups <- split(valid_rows, year_indices[valid_rows])
      for (group_rows in row_groups) {
         target_year <- year_indices[group_rows[1]]
         accumulated <- result_matrix[target_year, ]
         for (i in group_rows) {
            accumulated <-
               accumulated + c(annuities_rolled_out[i, ], rep(0, 120))
         }
         result_matrix[target_year, ] <- accumulated
      }
   }

   return(result_matrix)
}

