library(dplyr)
test_that("reduce_data works", {
   minimal_claims_data_xmpl %>%
      reduce_data(indices_xmpl, 400000) %>%
      pull(Claim_id) %>%
      unique() %>%
      length() %>%
      expect_equal(30)
})


test_that("add_missing_years works", {
   minimal_claims_data_xmpl %>%
      reduce_data(indices_xmpl, 400000) %>%
      add_missing_years(2023) %>%
      NROW() %>%
      expect_equal(662)
})


test_that("add_columns works", {
   data <- minimal_claims_data_xmpl %>%
      reduce_data(indices_xmpl, 400000) %>%
      add_missing_years(2023) %>%
      add_columns()
   data %>% NCOL() %>% expect_equal(19)
   c("Cl_incurred", "Payment_cum", "Entry_an_reserve") %in%
      colnames(data) %>% all() %>% expect_true()
})


test_that("add_indexed_columns works", {
   minimal_claims_data_xmpl %>%
      reduce_data(indices_xmpl, 400000) %>%
      add_missing_years(2023) %>%
      add_columns() %>%
      add_indexed_columns(indices_xmpl) %>%
      NCOL() %>%
      expect_equal(34)
})


test_that("filter_large_claims works", {
   minimal_claims_data_xmpl %>%
      reduce_data(indices_xmpl, 400000) %>%
      add_missing_years(2023) %>%
      add_columns() %>%
      add_indexed_columns(indices_xmpl) %>%
      filter_large_claims(400000, 1989, 3) %>%
      pull(Claim_id) %>%
      unique() %>%
      length() %>%
      expect_equal(19)
})


test_that("add_classes works", {
   minimal_claims_data_xmpl %>%
      reduce_data(indices_xmpl, 400000) %>%
      add_missing_years(2023) %>%
      add_columns() %>%
      add_indexed_columns(indices_xmpl) %>%
      filter_large_claims(400000, 1989, 3) %>%
      add_classes(c(1, 200001, 400001, 700001, 1400001)) %>%
      colnames() %>%
      expect_in(c("Entry_reserve_class"), .)
})


test_that("attach_future_annuities works", {
   data <- minimal_claims_data_xmpl %>%
      reduce_data(indices_xmpl, 400000) %>%
      add_missing_years(2023) %>%
      add_columns() %>%
      add_indexed_columns(indices_xmpl) %>%
      filter_large_claims(400000, 1989, 3) %>%
      add_classes(c(1, 200001, 400001, 700001, 1400001)) %>%
      attach_future_annuities(minimal_pool_of_annuities_xmpl)
      data %>% colnames() %>% expect_in(c("New_annuity_5"), .)
      data %>% select(starts_with("New_Annuity_")) %>% sum() %>% expect_equal(15)
})


test_that("prepare_data works", {
   new_data <- prepare_data(claims_data = minimal_claims_data_xmpl,
                            indices = indices_xmpl,
                            threshold = 400000,
                            first_orig_year = 1989,
                            last_orig_year = 2023,
                            expected_year_of_growing_large = 3,
                            reserve_classes = c(1, 200001, 400001, 700001, 1400001),
                            pool_of_annuities = minimal_pool_of_annuities_xmpl)
   expect_equal(NCOL(new_data), 44)
   expect_equal(NROW(new_data), 469)
   new_data_without_annuities <- prepare_data(claims_data = minimal_claims_data_xmpl,
                            indices = indices_xmpl,
                            threshold = 400000,
                            first_orig_year = 1989,
                            last_orig_year = 2023,
                            expected_year_of_growing_large = 3,
                            reserve_classes = c(1, 200001, 400001, 700001, 1400001))
   expect_equal(NCOL(new_data_without_annuities), 44)
   expect_equal(NROW(new_data_without_annuities), 469)
   expect_equal(sum(new_data_without_annuities$New_Annuity_1), 0)
   expect_equal(new_data_without_annuities[,1:39], new_data[,1:39])

})


test_that("data preparation helpers preserve golden outputs including attributes", {
   reduced <- reduce_data(minimal_claims_data_xmpl, indices_xmpl, 400000)
   missing <- add_missing_years(reduced, 2023)
   expect_identical(golden_hash(missing), "9e2a12154c2579af4b7bae1b4a3363f7")
   expect_identical(names(attributes(missing)), c("row.names", "names", "class"))

   columns <- add_columns(missing)
   expect_identical(golden_hash(columns), "826e078a0aab846f98c2574863d15202")
   expect_identical(names(attributes(columns)), c("names", "row.names", "class"))

   indexed <- add_indexed_columns(columns, indices_xmpl)
   expect_identical(golden_hash(indexed), "b88a61fecc8ea2d673be02560ece61e8")
   expect_identical(names(attributes(indexed)),
                    c("names", "row.names", "class", "index_year"))
   expect_identical(attr(indexed, "index_year"), attr(indices_xmpl, "index_year"))

   set.seed(42)
   shuffled <- missing[sample(nrow(missing)), ]
   expect_identical(add_columns(shuffled), columns)
   expect_identical(add_indexed_columns(add_columns(shuffled), indices_xmpl), indexed)

   prepared <- prepare_data(claims_data = minimal_claims_data_xmpl,
                            indices = indices_xmpl,
                            threshold = 400000,
                            first_orig_year = 1989,
                            last_orig_year = 2023,
                            expected_year_of_growing_large = 3,
                            reserve_classes = c(1, 200001, 400001, 700001, 1400001),
                            pool_of_annuities = minimal_pool_of_annuities_xmpl)
   expect_identical(golden_hash(prepared), "635a7c749c7ab301087b8b86520eb659")
   # duplicate keys stay on the fallback path and duplicate rows as before
   duplicated_rows <- rbind(missing[1, ], missing[1, ], missing[2, ])
   fallback <- add_missing_years(duplicated_rows, 2023)
   expect_equal(sum(fallback$Origin_year == missing$Origin_year[1] &
                       fallback$Claim_id == missing$Claim_id[1] &
                       fallback$Calendar_year == missing$Calendar_year[1]),
                2)
})


test_that("add_missing_years keeps multiple Origin_years per Claim_id distinct", {
   multi_origin <- data.frame(
      Claim_id = c("Claim#1", "Claim#1", "Claim#1"),
      Origin_year = c(2010, 2010, 2012),
      Calendar_year = c(2010, 2011, 2012),
      Cl_payment_cal = c(10, 20, 30),
      Cl_reserve = c(1, 2, 3),
      An_payment_cal = c(0, 0, 0),
      An_reserve = c(0, 0, 0))
   missing <- add_missing_years(multi_origin, 2014)
   expect_identical(golden_hash(missing), "7803fc948e78c51e56eeae717a2cbade")
   expect_equal(nrow(missing), 8)
   expect_equal(missing$Cl_payment_cal[missing$Origin_year == 2010 &
                                         missing$Calendar_year == 2010], 10)
   expect_equal(missing$Cl_payment_cal[missing$Origin_year == 2012 &
                                         missing$Calendar_year == 2012], 30)
   expect_equal(missing$Cl_payment_cal[missing$Origin_year == 2010 &
                                         missing$Calendar_year == 2012], 0)

   columns <- add_columns(missing)
   expect_identical(golden_hash(columns), "b6c16cc92410d7a8d838bd34aa8551e3")
   indexed <- add_indexed_columns(columns, indices_xmpl)
   expect_identical(golden_hash(indexed), "a3bdb2ce2533b8e657175a1964eae26f")
})


test_that("filter_large_claims und attach_future_annuities erhalten Golden-, Attribut- und Typausgabe", {
   reserve_classes <- c(1, 200001, 400001, 700001, 1400001)
   reduced <- reduce_data(minimal_claims_data_xmpl, indices_xmpl, 400000)
   missing <- add_missing_years(reduced, 2023)
   columns <- add_columns(missing)
   indexed <- add_indexed_columns(columns, indices_xmpl)

   filtered <- filter_large_claims(indexed, 400000, 1989, 3)
   expect_identical(golden_hash(filtered), "cd3c79aa5cacd98d3ef3ea310ae2db3e")
   expect_identical(names(filtered),
                    c(names(indexed), "Large_since",
                      "Dev_year_of_growing_large", "Dev_year_since_large"))
   expect_identical(names(attributes(filtered)),
                    c("row.names", "names", "class", "index_year", "threshold"))
   expect_identical(attr(filtered, "threshold"), 400000)
   expect_identical(attr(filtered, "index_year"), 2022)
   expect_identical(typeof(filtered$Claim_id), "character")
   expect_identical(typeof(filtered$Origin_year), "integer")
   expect_identical(typeof(filtered$Calendar_year), "double")
   expect_identical(typeof(filtered$Large_since), "double")
   expect_identical(typeof(filtered$Dev_year_of_growing_large), "double")
   expect_identical(typeof(filtered$Dev_year_since_large), "double")

   classified <- add_classes(filtered, reserve_classes)
   attached <- attach_future_annuities(classified,
                                       minimal_pool_of_annuities_xmpl)
   expect_identical(golden_hash(attached), "635a7c749c7ab301087b8b86520eb659")
   expect_identical(names(attached),
                    c(names(classified), paste0("New_annuity_", 1:5)))
   expect_identical(names(attributes(attached)),
                    c("row.names", "names", "class", "index_year",
                      "threshold", "reserve_classes", "pool_of_annuities"))
   expect_identical(unname(sapply(attached[paste0("New_annuity_", 1:5)],
                                  typeof)),
                    rep("double", 5))
   pool_attr <- attr(attached, "pool_of_annuities")
   expect_identical(golden_hash(pool_attr), "a138ca12ee3b721fea6a31ac9afe80e0")
   expect_identical(names(pool_attr),
                    c("Claim_id", "Entering_year",
                      paste0("New_annuity_", 1:5)))
   expect_identical(names(attributes(pool_attr)),
                    c("row.names", "names", "class"))
   expect_identical(unname(sapply(pool_attr, typeof)),
                    c("character", "integer", rep("integer", 5)))
})


test_that("filter_large_claims deckt Grenzfall, mehrere Origins, NA und Fallback ab", {
   x_int <- data.frame(Claim_id = c("B","A","A","B","A","A"),
                       Origin_year = c(2010L, 2009L, 2009L, 2010L, 2009L, 2009L),
                       Calendar_year = c(2010L, 2009L, 2010L, 2011L, 2011L, 2012L),
                       Ind_incurred = c(5, 1, 8, 2, 8, 4),
                       stringsAsFactors = FALSE)
   attr(x_int, "foo") <- "bar"
   filtered_int <- filter_large_claims(x_int, 5, 2009, 3)
   expect_identical(golden_hash(filtered_int), "af7baa8db5731db6d44df1dc1297c18b")
   # strenges '>' Grenzfall: B hat nur Ind_incurred == threshold und ist kein Grossschaden
   expect_identical(unique(filtered_int$Claim_id), "A")
   expect_identical(nrow(filtered_int), 4L)
   expect_identical(names(attributes(filtered_int)),
                    c("row.names", "names", "class", "foo", "threshold"))
   expect_identical(typeof(filtered_int$Large_since), "integer")
   expect_identical(typeof(filtered_int$Dev_year_of_growing_large), "double")
   expect_identical(typeof(filtered_int$Dev_year_since_large), "double")

   expect_warning(
      empty_equal <- filter_large_claims(
         transform(x_int, Ind_incurred = 5), 5, 2009, 3),
      "no non-missing arguments to min")
   expect_identical(nrow(empty_equal), 0L)
   expect_identical(names(empty_equal),
                    c(names(x_int), "Large_since",
                      "Dev_year_of_growing_large", "Dev_year_since_large"))

   # auch unsortierte Eingaben werden wie bei dplyr nach
   # Origin_year, Claim_id, Calendar_year (radix) sortiert
   x_unsorted <- x_int[c(6, 1, 3, 5, 2, 4), ]
   filtered_unsorted <- filter_large_claims(x_unsorted, 5, 2009, 3)
   expect_identical(golden_hash(filtered_unsorted),
                    "61e5a05a8b6872ff629a20660b684dba")
   expect_identical(filtered_unsorted$Claim_id, rep("A", 4))
   expect_identical(filtered_unsorted$Calendar_year, 2009L:2012L)

   xm <- data.frame(Claim_id = c("A","A","A","A"),
                    Origin_year = c(2009L, 2009L, 2010L, 2010L),
                    Calendar_year = c(2009L, 2010L, 2010L, 2011L),
                    Ind_incurred = c(2, 3, 4, 5),
                    stringsAsFactors = FALSE)
   filtered_multi <- filter_large_claims(xm, 3.5, 2009, 3)
   expect_identical(golden_hash(filtered_multi), "5b158a141233149d89e106d39ff49eaa")
   expect_identical(filtered_multi$Dev_year_of_growing_large, c(2, 2, 1, 1))

   xo <- data.frame(Claim_id = c("A","A"), Origin_year = c(2000L, 2000L),
                    Calendar_year = c(2009L, 2010L), Ind_incurred = c(2, 3),
                    stringsAsFactors = FALSE)
   filtered_old <- filter_large_claims(xo, 1, 2009, 3)
   expect_identical(golden_hash(filtered_old), "b94028f9085c7883a6c94487905204d6")
   expect_identical(filtered_old$Large_since, c(2002, 2002))
   expect_identical(filtered_old$Dev_year_of_growing_large, c(3, 3))

   xna <- data.frame(Claim_id = c("A","A","B"), Origin_year = c(2009L, 2009L, 2009L),
                     Calendar_year = c(2009L, 2010L, 2011L),
                     Ind_incurred = c(NA, 3, 2), stringsAsFactors = FALSE)
   filtered_na <- filter_large_claims(xna, 1.5, 2009, 3)
   expect_identical(golden_hash(filtered_na), "25dd019c1d06c45af764d06f022d877e")
   expect_true(anyNA(filtered_na$Ind_incurred))

   xf <- data.frame(Claim_id = factor(c("A","A","B")),
                    Origin_year = c(2009L, 2009L, 2009L),
                    Calendar_year = c(2009L, 2010L, 2011L),
                    Ind_incurred = c(2, 3, 2))
   filtered_factor <- filter_large_claims(xf, 1.5, 2009, 3)
   expect_identical(golden_hash(filtered_factor), "bb811786c526b253be0514c1663289b7")
   expect_true(is.factor(filtered_factor$Claim_id))
})


test_that("attach_future_annuities deckt Reihenfolge, Warnung, leere Faelle und Fallback ab", {
   pred <- data.frame(Claim_id = c("B","A","A","A","B"),
                      Entering_year = c(2010L, 2011L, 2009L, 2011L, 2009L),
                      Annuity_id = c("a","b","c","d","e"),
                      stringsAsFactors = FALSE)
   xa <- data.frame(Claim_id = c("B","A","A","B","A"),
                    Origin_year = c(2010L, 2009L, 2009L, 2010L, 2009L),
                    Calendar_year = c(2010L, 2009L, 2010L, 2011L, 2011L),
                    stringsAsFactors = FALSE)
   rownames(xa) <- c("r1","r2","r3","r4","r5")
   attr(xa, "foo") <- "bar"
   attached_int <- attach_future_annuities(xa, pred)
   expect_identical(golden_hash(attached_int), "ea26137d77c6938af44431bfb9061ac6")
   expect_identical(names(attributes(attached_int)),
                    c("row.names", "names", "class", "foo", "pool_of_annuities"))
   expect_identical(rownames(attached_int), as.character(seq_len(nrow(xa))))
   expect_identical(unname(sapply(attached_int[paste0("New_annuity_", 1:5)],
                                  typeof)),
                    rep("double", 5))
   pool_int <- attr(attached_int, "pool_of_annuities")
   expect_identical(golden_hash(pool_int), "331396bfb72f4684858ca74df88b8672")
   expect_identical(names(attributes(pool_int)),
                    c("row.names", "names", "class"))
   expect_identical(unname(sapply(pool_int, typeof)),
                    c("character", "integer", rep("integer", 5)))
   # globaler Zeilenindex in der ungruppierten Pooltabelle (nicht je Gruppe)
   small_ext <- data.frame(Claim_id = c("A","A","A"),
                           Calendar_year = c(2009L, 2010L, 2011L),
                           stringsAsFactors = FALSE)
   small_pool <- data.frame(Claim_id = c("A","A"),
                            Entering_year = c(2011L, 2009L),
                            stringsAsFactors = FALSE)
   small_attached <- attach_future_annuities(small_ext, small_pool)
   expect_identical(small_attached$New_annuity_1, c(2, 0, 1))

   # gemischte Jahrestypen: dplyr left_join hebt integer Calendar_year bei
   # double Entering_year auf double (und laesst double double bleiben)
   mixed_ext <- data.frame(Claim_id = c("A","A","B"),
                           Calendar_year = c(2009L, 2010L, 2011L),
                           stringsAsFactors = FALSE)
   mixed_pool <- data.frame(Claim_id = c("A","A"),
                            Entering_year = c(2009, 2010),
                            stringsAsFactors = FALSE)
   attached_mixed <- attach_future_annuities(mixed_ext, mixed_pool)
   expect_identical(golden_hash(attached_mixed),
                    "a646cd9ad383456e7920e555cda9224c")
   expect_identical(typeof(attached_mixed$Calendar_year), "double")
   expect_identical(typeof(attr(attached_mixed, "pool_of_annuities")$Entering_year),
                    "double")

   mixed_ext_dbl <- mixed_ext
   mixed_ext_dbl$Calendar_year <- as.double(mixed_ext_dbl$Calendar_year)
   mixed_pool_int <- data.frame(Claim_id = c("A","A"),
                                Entering_year = c(2009L, 2010L),
                                stringsAsFactors = FALSE)
   attached_mixed_rev <- attach_future_annuities(mixed_ext_dbl, mixed_pool_int)
   expect_identical(golden_hash(attached_mixed_rev),
                    "2cbc27a17e0e1a5dce878deb702f5d57")
   expect_identical(typeof(attached_mixed_rev$Calendar_year), "double")
   expect_identical(typeof(attr(attached_mixed_rev, "pool_of_annuities")$Entering_year),
                    "integer")

   p6 <- data.frame(Claim_id = rep("A", 7), Entering_year = rep(2009L, 7),
                    Annuity_id = letters[1:7], stringsAsFactors = FALSE)
   warning_messages <- character()
   attached_more5 <- withCallingHandlers(
      attach_future_annuities(xa, p6),
      warning = function(w) {
         warning_messages <<- c(warning_messages, conditionMessage(w))
         invokeRestart("muffleWarning")
      })
   expect_identical(warning_messages,
      "pool_of_annuities contains claims with more than five new annuities in one calendar year.\n              Only the first five of them are used, see details of attach_future_annuities function.")
   expect_identical(golden_hash(attached_more5), "fe72ce902c64da65213b0bee8226127a")
   expect_identical(golden_hash(attr(attached_more5, "pool_of_annuities")),
                    "23623d829d61876133ca6293adc7354e")

   pna <- pred
   pna$Entering_year[1] <- NA_integer_
   attached_na <- attach_future_annuities(xa, pna)
   expect_identical(golden_hash(attached_na), "56e5b44e350e35d9da978de97c1602aa")

   pf <- data.frame(Claim_id = factor(c("B","A")),
                    Entering_year = c(2010L, 2009L))
   attached_factor <- attach_future_annuities(xa, pf)
   expect_identical(golden_hash(attached_factor), "b6086761eba414d268e65c1eb0c8d65d")

   attached_null <- attach_future_annuities(xa, NULL)
   expect_identical(golden_hash(attached_null), "bdeecfddcc987b2f0c68b9a74dada9c4")
   expect_null(attr(attached_null, "pool_of_annuities"))
   attached_empty_pool <- attach_future_annuities(xa, pred[0, ])
   expect_identical(golden_hash(attached_empty_pool),
                    "bdeecfddcc987b2f0c68b9a74dada9c4")

   empty_ext <- attach_future_annuities(xa[0, ], pred)
   expect_identical(golden_hash(empty_ext), "74f3ac82efdbeb1feac6f3162fe0041d")
   expect_identical(unname(sapply(empty_ext[paste0("New_annuity_", 1:5)],
                                  length)),
                    rep(0L, 5))
   expect_null(attr(empty_ext, "pool_of_annuities"))
})
