test_that("pool2matrix works", {
   new_data <- prepare_data(claims_data = minimal_claims_data_xmpl,
                            indices = indices_xmpl,
                            threshold = 400000,
                            first_orig_year = 1989,
                            last_orig_year = 2023,
                            expected_year_of_growing_large = 3,
                            reserve_classes = c(1, 200001, 400001, 700001, 1400001),
                            pool_of_annuities = minimal_pool_of_annuities_xmpl)
   pools <- generate_pools(extended_claims_data = new_data,
                           reserve_classes = c(1, 200001, 400001, 700001, 1400001),
                           years_for_pools = 2014:2023,
                           start_of_tail = 17,
                           end_of_tail = 50,
                           lower_outlier_limit = -Inf,
                           upper_outlier_limit = Inf,
                           pool_of_annuities = minimal_pool_of_annuities_xmpl)
   pools_as_matrix <- pools2matrix(pools)
   expect_equal(pools_as_matrix[[3]], pools[[3]]) # pool of annuities should be the same
   expect_equal(length(pools_as_matrix[[1]]), 6 * 16) # checking number of pools with 6 reserve classes and 16 dev years
   expect_equal(NROW(pools_as_matrix[[2]]), 6 * 16 * max(pools_as_matrix[[1]])) # checking number of entries in matrix
   xmpl_payment <- pools[[1]][[4]][[2]]$Ind_cl_payment_cal # checking random payment ...
   ind <- get_matrix_info(3, 3, 17, 6, pools_as_matrix[[1]], "start")
   expect_equal(pools_as_matrix[[2]][ind, 1], xmpl_payment)
})


test_that("pools2matrix matches baseline golden outputs", {
   new_data <- prepare_data(claims_data = minimal_claims_data_xmpl,
                            indices = indices_xmpl,
                            threshold = 400000,
                            first_orig_year = 1989,
                            last_orig_year = 2023,
                            expected_year_of_growing_large = 3,
                            reserve_classes = c(1, 200001, 400001, 700001, 1400001),
                            pool_of_annuities = minimal_pool_of_annuities_xmpl)
   pools <- generate_pools(extended_claims_data = new_data,
                           reserve_classes = c(1, 200001, 400001, 700001, 1400001),
                           years_for_pools = 2014:2023,
                           start_of_tail = 17,
                           end_of_tail = 50,
                           lower_outlier_limit = -Inf,
                           upper_outlier_limit = Inf,
                           pool_of_annuities = minimal_pool_of_annuities_xmpl)
   expect_identical(golden_hash(pools2matrix(pools)),
                    "8b8e29ff0b82027ddafce1acf88f3a6d")

   pools_empty <- generate_pools(extended_claims_data = new_data[-(1:NROW(new_data)), ],
                                 reserve_classes = c(1, 200001, 400001, 700001, 1400001),
                                 years_for_pools = 2014:2023,
                                 start_of_tail = 17,
                                 end_of_tail = 50,
                                 lower_outlier_limit = -1000,
                                 upper_outlier_limit = 5000,
                                 pool_of_annuities = minimal_pool_of_annuities_xmpl)
   expect_identical(golden_hash(pools2matrix(pools_empty)),
                    "cba22c733b98d4f6f24650057efb6040")
})

test_that("pools2matrix fast path preserves structure and falls back exactly", {
   new_data <- prepare_data(claims_data = minimal_claims_data_xmpl,
                            indices = indices_xmpl,
                            threshold = 400000,
                            first_orig_year = 1989,
                            last_orig_year = 2023,
                            expected_year_of_growing_large = 3,
                            reserve_classes = c(1, 200001, 400001, 700001, 1400001),
                            pool_of_annuities = minimal_pool_of_annuities_xmpl)
   pools <- generate_pools(extended_claims_data = new_data,
                           reserve_classes = c(1, 200001, 400001, 700001, 1400001),
                           years_for_pools = 2014:2023,
                           start_of_tail = 17,
                           end_of_tail = 50,
                           lower_outlier_limit = -Inf,
                           upper_outlier_limit = Inf,
                           pool_of_annuities = minimal_pool_of_annuities_xmpl)

   pools_as_matrix <- pools2matrix(pools)
   expect_identical(length(pools_as_matrix), 3L)
   expect_identical(typeof(pools_as_matrix[[1]]), "double")
   expect_identical(typeof(pools_as_matrix[[2]]), "double")
   expect_identical(dim(pools_as_matrix[[2]]),
                    c(96L * as.integer(max(pools_as_matrix[[1]])), 7L))
   expect_identical(dimnames(pools_as_matrix[[2]]), NULL)
   expect_identical(names(attributes(pools_as_matrix[[2]])), "dim")
   expect_identical(pools_as_matrix[[3]], pools[[3]])

   # Ein kompletter Poolblock wird spaltenweise an der erwarteten Stelle
   # abgebildet.
   block <- pools[[1]][[4]][[2]]
   range <- get_matrix_info(3, 3, 17, 6, pools_as_matrix[[1]], "range")
   expected_block <- matrix(as.numeric(as.matrix(block[, 1:7])),
                            nrow = nrow(block), ncol = 7L)
   expect_identical(pools_as_matrix[[2]][range, , drop = FALSE],
                    expected_block)

   # Character- und Faktor-Spalten verwenden den bisherigen Pfad und
   # erhalten dessen Ausgabetyp.
   p <- pools
   block <- p[[1]][[1]][[1]]
   block$Ind_cl_payment_cal <- as.character(block$Ind_cl_payment_cal)
   p[[1]][[1]][[1]] <- block
   char_result <- pools2matrix(p)
   expect_identical(typeof(char_result[[2]]), "character")
   expect_identical(golden_hash(char_result),
                    "cf6788c75ffbf1a4146b8b01fef39b7b")

   p <- pools
   block <- p[[1]][[1]][[2]]
   block$Exit_reserve_class <- factor(block$Exit_reserve_class)
   p[[1]][[1]][[2]] <- block
   factor_result <- pools2matrix(p)
   expect_identical(typeof(factor_result[[2]]), "character")
   expect_identical(golden_hash(factor_result),
                    "cf6788c75ffbf1a4146b8b01fef39b7b")

   # NA, Inf und Date-Spalten fallen exakt auf den bisherigen Pfad zurück.
   p <- pools
   block <- p[[1]][[1]][[3]]
   block$Ind_cl_payment_cal[1] <- NA_real_
   p[[1]][[1]][[3]] <- block
   na_result <- pools2matrix(p)
   expect_identical(typeof(na_result[[2]]), "double")
   expect_true(anyNA(na_result[[2]]))
   expect_identical(golden_hash(na_result),
                    "e6e16d5b2286e37ad550d3b0d23b56d9")

   p <- pools
   block <- p[[2]][[1]]
   block$Ind_cl_payment_cal[1] <- Inf
   p[[2]][[1]] <- block
   inf_result <- pools2matrix(p)
   expect_identical(typeof(inf_result[[2]]), "double")
   expect_true(any(is.infinite(inf_result[[2]])))
   expect_identical(golden_hash(inf_result),
                    "64c232cc6c9466a65fec58da23c1e314")

   p <- pools
   block <- p[[1]][[1]][[1]]
   block$Exit_reserve_class <- as.Date("2020-01-01") +
      seq_len(nrow(block))
   p[[1]][[1]][[1]] <- block
   date_result <- pools2matrix(p)
   expect_identical(typeof(date_result[[2]]), "character")
   expect_identical(golden_hash(date_result),
                    "fbd85cd2783288f5231a188541d9598d")

   # Leere Blöcke behalten den bisherigen Fehlerpfad.
   p <- pools
   p[[1]][[1]][[4]] <- p[[1]][[1]][[4]][0, , drop = FALSE]
   expect_error(pools2matrix(p), "replacement has length zero", fixed = TRUE)

   # Zusätzliche Spalten nach 1:7 werden weiterhin ignoriert; ganzzahlige
   # Spalten 1:7 nutzen den Schnellpfad bitgleich.
   p <- pools
   p[[1]][[1]][[5]]$extra_text <- rep("x", nrow(p[[1]][[1]][[5]]))
   expect_identical(golden_hash(pools2matrix(p)),
                    "8b8e29ff0b82027ddafce1acf88f3a6d")

   p <- pools
   block <- p[[1]][[1]][[6]]
   for (j in 1:7) block[[j]] <- as.integer(round(block[[j]]))
   p[[1]][[1]][[6]] <- block
   expect_identical(golden_hash(pools2matrix(p)),
                    "8b8e29ff0b82027ddafce1acf88f3a6d")

   # Unveränderte Pool-of-annuities-Struktur inklusive Attribute.
   p <- pools
   p[[3]] <- structure(list(a = 1:3), note = "keep")
   annuity_result <- pools2matrix(p)
   expect_identical(annuity_result[[3]], p[[3]])
})
