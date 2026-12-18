library(dplyr)

# prepare data
extended_claims_data_xmpl <- prepare_data(claims_data = claims_data_xmpl,
                                          indices = indices_xmpl,
                                          threshold = 4e5,
                                          first_orig_year = 1989,
                                          last_orig_year = 2023,
                                          expected_year_of_growing_large = 3,
                                          reserve_classes = c(1, 200001, 400001, 700001, 1400001),
                                          pool_of_annuities = pool_of_annuities_xmpl)

# generate claims list
large_claims_list_xmpl <- generate_claims_list(extended_claims_data = extended_claims_data_xmpl,
                                               first_orig_year = 1989,
                                               last_orig_year = 2023)

# generate example exposure with 5% annual exposure increase since 1989
exposure_xmpl <- data.frame(Origin_year = 1989:2023,
                            Exposure = 1000 * 1.05^(0:34))

ibnr <- prepare_ibnr(large_claims_list_xmpl,
                     1989,
                     2023,
                     exposure_xmpl,
                     2014:2023)

test_that("prepare_ibnr creates two objects", {
   expect_length(ibnr, 2)})

test_that("prepare_ibnr first object is a dataframe with correct dimensions", {
   expect_true(is.data.frame(ibnr[[1]]))
   expect_equal(dim(ibnr[[1]]), c(63, 3))})

test_that("prepare_ibnr first object has correct entries", {
   expect_equal(sum(ibnr[[1]]$Dev_year_since_large), -393)})

test_that("prepare_ibnr second object is list with correct length", {
   expect_true(is.list(ibnr[[2]]))
   expect_length(ibnr[[2]], 34)})

test_that("prepare_ibnr second object random sample is correct", {
   expect_equal(ibnr[[2]][[6]], c(527, 552, 576, 621))
})

### do special cases work as well?
# case 1: no ibnr claim yet seen
large_claims_list_xmpl_0 <- filter(large_claims_list_xmpl, Dev_year_of_growing_large == 1)
ibnr_0 <- prepare_ibnr(large_claims_list_xmpl_0,
                       1989,
                       2023,
                       exposure_xmpl,
                       2014:2023)

test_that("prepare_ibnr works without ibnr claims", {
   expect_length(ibnr_0, 2)
   expect_true(is.data.frame(ibnr_0[[1]]))
   expect_equal(dim(ibnr_0[[1]]), c(0, 3))
   expect_true(is.list(ibnr_0[[2]]))
   expect_length(ibnr_0[[2]], 34)})

# case 2: just one ibnr claim in data
large_claims_list_xmpl_1 <- large_claims_list_xmpl[700,]
ibnr_1 <- prepare_ibnr(large_claims_list_xmpl_1,
                       1989,
                       2023,
                       exposure_xmpl,
                       2014:2023)

test_that("prepare_ibnr works with just one ibnr claim", {
   expect_length(ibnr_1, 2)
   expect_true(is.data.frame(ibnr_1[[1]]))
   expect_equal(dim(ibnr_1[[1]]), c(0, 3))
   expect_true(is.list(ibnr_1[[2]]))
   expect_length(ibnr_1[[2]], 34)
   expect_equal(ibnr_1[[2]][[3]], c(1))})



test_that("IBNR helpers match golden outputs and column types", {
   expect_identical(golden_hash(ibnr), "45a5ac0c8d745c04e827f2ed003bdb3f")
   expect_identical(golden_hash(ibnr_0), "9d78bd30f562a5a069cfef3dd010a9a5")
   expect_identical(golden_hash(ibnr_1), "e8a2365aa7d915d9f1ab2d45e7cda7c1")

   additive_model <- get_additive_ibnr_model(large_claims_list_xmpl,
                                             1989, 2023, exposure_xmpl, 2014:2023)
   expect_identical(golden_hash(additive_model), "c05429ea8a30f35fe5b6dc5badc85dbd")
   expect_identical(golden_hash(get_additive_ibnr_model(
      large_claims_list_xmpl[large_claims_list_xmpl$Dev_year_of_growing_large == 1, ],
      1989, 2023, exposure_xmpl, 2014:2023)), "3d5fc56a1c28a1a36d8652942bc2af99")
   expect_identical(golden_hash(get_additive_ibnr_model(
      large_claims_list_xmpl, 1989, 2023,
      data.frame(Origin_year = 1989:2023, Exposure = 1), 2014:2023)),
      "0aec56fa9ee8c1495c57b6d1e15fbe9a")

   expected_numbers <- get_expected_ibnr_numbers(additive_model, exposure_xmpl)
   expect_identical(golden_hash(expected_numbers), "1ff461e3b7a16126c055a942b0178937")
   rounded_numbers <- round_expected_ibnr_numbers(expected_numbers)
   expect_identical(golden_hash(rounded_numbers), "ffa66a584ee0cc4f995beb11129c7424")

   expected_doc <- matrix(c(0,0,0,2.09,0,0,0.585,0.741,0,0,0,0,0.06,0.072,0.09,0.114), 4)
   rownames(expected_doc) <- 2020:2023
   colnames(expected_doc) <- 2:5
   expect_identical(golden_hash(round_expected_ibnr_numbers(expected_doc)),
                    "07719be70b80a1488eb62310404ac6ce")
   expected_negative <- matrix(c(1.6, 0, -0.6, 0, 2.4, 0, 0, 1.5), 2,
                               dimnames = list(c("2021", "2022"), c("2", "3", "4", "5")))
   expect_identical(golden_hash(round_expected_ibnr_numbers(expected_negative)),
                    "33613d2f9110a7448bd076029cd63f29")
   expect_error(round_expected_ibnr_numbers(matrix(NA_real_, 1, 1)),
                "missing value where TRUE/FALSE needed")

   transformed_doc <- matrix(c(0,0,0,2,0,0,1,1,0,0,0,0,0,0,0,1), 4)
   rownames(transformed_doc) <- 2020:2023
   colnames(transformed_doc) <- 2:5
   expect_identical(golden_hash(ibnr_transform2dataframe(transformed_doc)),
                    "84a89d90c5741e1355d2b7e57a543281")
   transformed_multi <- matrix(c(3, 0, 2, 0, 1, 5), 3,
                               dimnames = list(c("2021", "2022", "2023"), c("2", "4")))
   expect_identical(golden_hash(ibnr_transform2dataframe(transformed_multi)),
                    "706ffd9d62edbe12079e356855c4ba9c")
   transformed_zero <- matrix(0, nrow = 3, ncol = 2,
                              dimnames = list(c("2021", "2022", "2023"), c("2", "3")))
   expect_identical(golden_hash(ibnr_transform2dataframe(transformed_zero)),
                    "3104447e1a2c8363ec17abe73920de15")
   transformed_full <- ibnr_transform2dataframe(rounded_numbers)
   expect_identical(golden_hash(transformed_full), "0f997912bccd66f2ad99b18c1b7d924f")
   expect_identical(vapply(transformed_full, typeof, character(1)),
                    c(Origin_year = "integer", Dev_year_of_growing_large = "integer",
                      Dev_year_since_large = "double"))

   expect_identical(golden_hash(generate_ibnr_pools(large_claims_list_xmpl, 1989, 2023, 2014:2023)),
                    "42e08dff20cfe974c4345bd1b653f393")
   expect_identical(golden_hash(generate_ibnr_pools(large_claims_list_xmpl, 1989, 2023, 1900:1901)),
                    "f9c8a9dc9464084cf95f562da8d2fe10")
   expect_identical(golden_hash(generate_ibnr_pools(large_claims_list_xmpl, 2023, 2023, 2014:2023)),
                    "8df7792b440238dc09782e6737bd0bc4")
})


test_that("get_additive_ibnr_model preserves integer exposure column type", {
   integer_exposure <- data.frame(Origin_year = 1989:2023,
                                  Exposure = rep(1000L, 35))
   model <- get_additive_ibnr_model(large_claims_list_xmpl,
                                    1989, 2023, integer_exposure, 2014:2023)
   expect_identical(vapply(model, typeof, character(1)),
                    c(Dev_year = "integer", Ibnr_numbers = "integer",
                      Sum_of_exposures = "integer", Factor = "double"))
   expect_identical(golden_hash(model), "880e9a0c949b919227d3e908d429bba1")
   integer_prepared <- prepare_ibnr(large_claims_list_xmpl,
                                    1989, 2023, integer_exposure, 2014:2023)
   expect_identical(golden_hash(integer_prepared), "f4ae3337e64e28662839767be735e4fe")
})
