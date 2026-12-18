test_that("apply_index works", {
   # for a constant inflation of 2% and index year 2022
   indices <- data.frame(Calendar_year = 2015:2023,
                         Index_gross = rep(0.02, 9))
   indices$Transition_factor <- cumprod(1 + indices$Index_gross) /
      cumprod(1 + indices$Index_gross)[indices$Calendar_year == 2022]
   expect_equal(apply_index(1000, 2022, 2023, indices), 1020)
   expect_equal(apply_index(1000, 2021, 2023, indices), 1040.4)
   expect_error(apply_index(1000, 2012, 2023, indices), "must appear")
})


test_that("generate_triangle works", {
   claims_data <- data.frame(Claim_id = c(rep("Claim1", 3), "Claim2", rep("Claim3", 2)),
                             Origin_year = c(rep(2010, 4), rep(2012, 2)),
                             Calendar_year = c(2010:2012, 2012, 2012, 2014),
                             Dev_year_since_large = c(0, 1, 2, 1, 1, 2),
                             Cl_payment_cal = rep(1000, 6))
   expect_equal(sum(generate_triangle(claims_data, "Cl_payment_cal", 2009, 2014, TRUE)), 6000)
   expect_equal(sum(generate_triangle(claims_data, "Cl_payment_cal", 2009, 2014)), 5000)
   expect_error(generate_triangle(claims_data, "Cl_reserve", 2009, 2014), "not contain column")
   claims_data$Dev_year_since_large <- NULL
   expect_error(generate_triangle(claims_data, "Cl_payment_cal", 2009, 2014), "must contain column 'Dev_year_since_large'")
})


test_that("convert_single2dev_year_triangle works", {
   cashflow <- matrix(0, nrow = 5, ncol = 3)
   rownames(cashflow) <- paste0("Claim", as.character(1:5))
   colnames(cashflow) <- 2010:2012
   cashflow[c(1, 2, 3, 6, 7, 12, 14, 15)] <- 1000
   claims_orig_years <- c(2010, 2010, 2010, 2012, 2012)
   expect_equal(sum(convert_single2dev_year_triangle(cashflow, claims_orig_years, 2010, 2012)), 8000)
   expect_error(convert_single2dev_year_triangle(cashflow[,1:2], claims_orig_years, 2010, 2012), "one column for each origin year")
   expect_error(convert_single2dev_year_triangle(cashflow[1:4,], claims_orig_years, 2010, 2012), "same number of rows")
})


test_that("convert_single2dev_year_prediction works", {
   cashflow <- matrix(0, nrow = 5, ncol = 250)
   rownames(cashflow) <- paste0("Claim", as.character(1:5))
   cashflow[c(1:10, 13:15, 18:20, 25)] <- 1000
   claims_orig_years <- c(2010, 2010, 2010, 2012, 2012)
   expect_equal(sum(convert_single2dev_year_prediction(cashflow, claims_orig_years, 2010, 2012)), 17000)
   expect_error(convert_single2dev_year_prediction(cashflow[,1:249], claims_orig_years, 2010, 2012), "cashflow must have 250 future calendar years as columns")
   expect_error(convert_single2dev_year_prediction(cashflow[1:4,], claims_orig_years, 2010, 2012), "same number of rows")
})


test_that("generate_history_per_claim works", {
   claims_data <- data.frame(Claim_id = c(rep("Claim1", 3), "Claim2", rep("Claim3", 2)),
                             Origin_year = c(rep(2010, 4), rep(2012, 2)),
                             Calendar_year = c(2010:2012, 2012, 2012, 2014),
                             Dev_year_since_large = c(0, 1, 2, 1, 1, 2),
                             Cl_payment_cal = rep(1000, 6))
   expect_equal(sum(generate_history_per_claim(claims_data, "Cl_payment_cal", 2009, 2014)), 6000)
   expect_equal(generate_history_per_claim(claims_data, "Cl_payment_cal", 2009, 2014)[2,4], 1000)
})


test_that("tail_factor works", {
   expect_equal(tail_factor(c(17:18, 50:51), 17, 50), c(1, 0.9706, 0.0294, 0), tolerance = 1e-3)
})


test_that("cal_year2dev_year works", {
   cal_year_triangle <- matrix(c(1000, 0, 0, 200, 800, 0, 100, 100, 900), 3)
   rownames(cal_year_triangle) <- colnames(cal_year_triangle) <- 2012:2014
   expect_equal(cal_year2dev_year(cal_year_triangle)[2,1], 800)
})


test_that("dev_year2cal_year works", {
   dev_year_triangle <- matrix(c(1000, 800, 900, 200, 100, 0, 100, 0, 0), 3)
   rownames(dev_year_triangle) <- 2012:2014
   colnames(dev_year_triangle) <- 1:3
   expect_equal(dev_year2cal_year(dev_year_triangle)[2,2], 800)
})


test_that("inc2cum and cum2inc preserve values and attributes", {
   m <- matrix(c(1000, 800, 1200, 200, 100, 0, 100, 0, 0), 3,
               dimnames = list(c("2012", "2013", "2014"), c("d1", "d2", "d3")))
   cum <- inc2cum(m)
   expect_identical(cum, matrix(c(1000, 800, 1200, 1200, 900, 1200, 1300, 900, 1200), 3,
                                dimnames = dimnames(m)))
   expect_identical(cum2inc(cum), m)
   expect_identical(cum2inc(c(1, 2, 3)), c(1, 1, 1))
   expect_identical(inc2cum(c(a = 1, b = 2, c = 3)),
                    matrix(c(1, 3, 6), nrow = 1,
                           dimnames = list("incr_triangle", c("a", "b", "c"))))
})


test_that("generate_triangle preserves xtabs structure in edge cases", {
   claims_data <- data.frame(Claim_id = c("A", "A", "A", "B"),
                             Origin_year = c(2010, 2010, 2011, 2010),
                             Calendar_year = c(2011, 2011, 2011, 2012),
                             Dev_year_since_large = c(1, 1, 1, 0),
                             Cl_payment_cal = c(100, 50, NA, 999))
   incl <- generate_triangle(claims_data, "Cl_payment_cal", 2010, 2012, TRUE)
   excl <- generate_triangle(claims_data, "Cl_payment_cal", 2010, 2012, FALSE)
   expect_identical(golden_hash(incl), "060f190522db8564a696dad9567e9674")
   expect_identical(golden_hash(excl), "43df2896801e7626830c25f997aac741")
   expect_identical(names(attributes(incl)),
                    c("dim", "dimnames", "class", "call"))
   expect_identical(class(incl), c("xtabs", "table"))

   empty_data <- data.frame(Claim_id = character(0),
                            Origin_year = integer(0),
                            Calendar_year = integer(0),
                            Dev_year_since_large = numeric(0),
                            Cl_payment_cal = numeric(0))
   empty_triangle <- generate_triangle(empty_data, "Cl_payment_cal", 2010, 2012, TRUE)
   expect_identical(golden_hash(empty_triangle), "3eb33cdafcfe0cfb0fa300edd8585495")
   expect_true(is.double(empty_triangle))
})


test_that("generate_history_per_claim preserves table structure in edge cases", {
   claims_data <- data.frame(Claim_id = c("B", "A", "A", "B", "C"),
                             Origin_year = c(2010, 2010, 2010, 2011, 2012),
                             Calendar_year = c(2011, 2010, 2010, 2010, 2012),
                             Cl_payment_cal = c(5, 10, 20, NA, 7))
   history <- generate_history_per_claim(claims_data, "Cl_payment_cal", 2010, 2012)
   expect_identical(golden_hash(history), "1776b0e76b18ad071bcb4c37ce55467b")
   expect_identical(class(history), "table")
   expect_identical(names(attributes(history)), c("dim", "dimnames", "class"))

   empty_data <- data.frame(Claim_id = character(0),
                            Origin_year = integer(0),
                            Calendar_year = integer(0),
                            Cl_payment_cal = numeric(0))
   expect_identical(
      golden_hash(generate_history_per_claim(empty_data, "Cl_payment_cal", 2010, 2012)),
      "038e2a24a288071918b919248bda1d40")

   one_row <- data.frame(Claim_id = "Solo", Origin_year = 2010,
                         Calendar_year = 2010, Cl_payment_cal = 3)
   expect_identical(
      golden_hash(generate_history_per_claim(one_row, "Cl_payment_cal", 2010, 2012)),
      "ec04b0492501291ca6d1d926f6bc7457")

   extra_year <- data.frame(Claim_id = c("A", "B"), Origin_year = c(2010, 2011),
                            Calendar_year = c(2015, 2011), Cl_payment_cal = c(5, 7))
   history_extra <- generate_history_per_claim(extra_year, "Cl_payment_cal", 2010, 2012)
   expect_equal(unname(history_extra["B", "2011"]), 7)

   zero_rows <- data.frame(Claim_id = "A", Origin_year = 2010,
                           Calendar_year = 2015, Cl_payment_cal = 5)
   history_zero <- generate_history_per_claim(zero_rows, "Cl_payment_cal", 2010, 2012)
   expect_identical(golden_hash(history_zero), "70adcc37aff2858c37db9818821b2ca4")
   expect_true(is.double(history_zero))
   expect_equal(dim(history_zero), c(1L, 3L))
})


test_that("generate_history_per_claim complete-grid fast path matches xtabs structure", {
   reference_history <- function(data, column, first_orig_year, last_orig_year) {
      cal_years <- seq(first_orig_year, last_orig_year)
      data <- data[data$Origin_year >= first_orig_year, ]
      claims_ids <- unique(data$Claim_id)
      data$Claim_id <- factor(data$Claim_id, levels = claims_ids)
      data$Calendar_year <- factor(data$Calendar_year,
                                   levels = sort(unique(data$Calendar_year)))
      history <- xtabs(substitute(i ~ j,
                                  list(i = as.name(column),
                                       j = quote(Claim_id + Calendar_year))),
                       data = data)
      history <- history[claims_ids, , drop = FALSE]
      rownames(history) <- claims_ids
      colnames(history) <- first_orig_year:last_orig_year
      history
   }
   expect_reference_identical <- function(data, column = "Cl_payment_cal",
                                           first_orig_year = 2010,
                                           last_orig_year = 2012) {
      result <- generate_history_per_claim(data, column,
                                           first_orig_year, last_orig_year)
      reference <- reference_history(data, column,
                                     first_orig_year, last_orig_year)
      expect_identical(result, reference)
      expect_identical(serialize(result, NULL, version = 2L),
                       serialize(reference, NULL, version = 2L))
      result
   }

   standard <- data.frame(
      Claim_id = c("A", "A", "B", "B", "C", "C"),
      Origin_year = c(2010, 2010, 2011, 2011, 2012, 2012),
      Calendar_year = c(2010, 2011, 2010, 2012, 2011, 2012),
      Cl_payment_cal = c(1.25, 2.5, 3.75, 4, 5.5, 6))
   standard_result <- expect_reference_identical(standard)
   expect_identical(golden_hash(standard_result),
                    "765267089e30ed239fff767e14323f97")
   expect_identical(dimnames(standard_result),
                    list(Claim_id = c("A", "B", "C"),
                         Calendar_year = c("2010", "2011", "2012")))
   expect_identical(names(attributes(standard_result)),
                    c("dim", "dimnames", "class"))
   probe <- structure(
      matrix(0, nrow = 2L, ncol = 2L,
             dimnames = list(Claim_id = c("a", "b"),
                             Calendar_year = c("1", "2"))),
      class = c("xtabs", "table"))
   expect_identical(class(standard_result),
                    class(probe[seq_len(2L), , drop = FALSE]))

   unsorted <- standard[c(6, 3, 1, 5, 2, 4), ]
   expect_identical(golden_hash(expect_reference_identical(unsorted)),
                    "d2f2fabd8626cafaec45752fff93cf9f")

   duplicates <- data.frame(
      Claim_id = c("X", "Y", "X", "X", "Y", "Z", "Y", "Z"),
      Origin_year = c(2010, 2010, 2010, 2010, 2011, 2011, 2012, 2012),
      Calendar_year = c(2010, 2010, 2011, 2011, 2010, 2011, 2012, 2012),
      Cl_payment_cal = c(0.1, 0.2, 0.3, 0.4, 5, 6, 7, 8))
   duplicates_result <- expect_reference_identical(duplicates)
   expect_identical(golden_hash(duplicates_result),
                    "66abb6bdda04f585f08b4cdad298299d")

   extra_columns <- cbind(standard, extra = letters[1:6])
   expect_identical(golden_hash(expect_reference_identical(extra_columns)),
                    "765267089e30ed239fff767e14323f97")

   with_old_origin <- rbind(
      standard,
      data.frame(Claim_id = "Old", Origin_year = 2008,
                 Calendar_year = 2008, Cl_payment_cal = 99))
   expect_identical(golden_hash(expect_reference_identical(with_old_origin)),
                    "765267089e30ed239fff767e14323f97")

   one_claim <- data.frame(
      Claim_id = c("A", "A", "A"), Origin_year = c(2010, 2010, 2010),
      Calendar_year = c(2010, 2011, 2012), Cl_payment_cal = c(1.5, 2.5, 3.5))
   expect_identical(golden_hash(expect_reference_identical(one_claim)),
                    "f6d66abc43fd1767f96bff7d1c5d3a06")

   # Extra non-standard attributes are dropped identically on the fast path
   # and the original xtabs path.
   custom_attr <- standard
   attr(custom_attr, "custom") <- 1
   expect_identical(golden_hash(expect_reference_identical(custom_attr)),
                    "765267089e30ed239fff767e14323f97")

   # Fallback cases stay on the original xtabs/merge paths.
   missing_year <- data.frame(
      Claim_id = c("A", "B"), Origin_year = c(2010, 2010),
      Calendar_year = c(2010, 2012), Cl_payment_cal = c(1, 2))
   expect_identical(
      golden_hash(generate_history_per_claim(missing_year, "Cl_payment_cal",
                                             2010, 2012)),
      "c9e802c1e88a4dc5392969fb65aceb95")

   na_target <- data.frame(
      Claim_id = c("A", "A", "B"), Origin_year = c(2010, 2010, 2010),
      Calendar_year = c(2010, 2011, 2011), Cl_payment_cal = c(1, NA, 3))
   expect_identical(
      golden_hash(generate_history_per_claim(na_target, "Cl_payment_cal",
                                             2010, 2012)),
      "934446ca2bbca8637dcff2ca4410cd9a")

   integer_target <- data.frame(
      Claim_id = c("A", "A", "B", "B"),
      Origin_year = c(2010, 2010, 2010, 2010),
      Calendar_year = c(2010, 2011, 2010, 2011),
      Cl_payment_cal = c(1L, 2L, 3L, 4L))
   integer_result <- expect_reference_identical(integer_target,
                                                first_orig_year = 2010,
                                                last_orig_year = 2011)
   expect_identical(golden_hash(integer_result),
                    "69f0e2ff9c38704f90c76313b1041c5a")

   inf_target <- standard
   inf_target$Cl_payment_cal[2] <- Inf
   inf_result <- expect_reference_identical(inf_target)
   expect_identical(golden_hash(inf_result),
                    "bb55b4669acf3fbd41e110e2fc7d438c")

   nonstandard_id <- standard
   nonstandard_id$Claim_id <- factor(nonstandard_id$Claim_id)
   expect_reference_identical(nonstandard_id)
})
