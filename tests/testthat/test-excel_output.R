test_that("worksheet data preparation matches the 1.1.1 baseline", {
   payments <- cbind(all_claims_paid_xmpl,
                     matrix(0, nrow = nrow(all_claims_paid_xmpl), ncol = 250))
   expect_identical(
      golden_hash(sicrcpp:::.sicr_sheet_data(payments, all_claims_reserved_xmpl)),
      "0351da739d264912163d79193bcea971")
   expect_identical(
      golden_hash(sicrcpp:::.sicr_sheet_data(payments, NULL)),
      "f970594cb319a14088d51a28299076bb")

   small_payments <- matrix(seq_len(4 * 254) / 7, nrow = 4, ncol = 254)
   rownames(small_payments) <- 2001:2004
   colnames(small_payments) <- 2001:2254
   small_reserved <- matrix(seq_len(16) / 3, nrow = 4, ncol = 4)
   expect_identical(
      golden_hash(sicrcpp:::.sicr_sheet_data(small_payments, small_reserved)),
      "35121d1afb3e97d41fb91c1c4992a8a9")
   expect_identical(
      golden_hash(sicrcpp:::.sicr_sheet_data(small_payments, NULL)),
      "988aa0d0818172d6b816b6cc63739acb")
})

test_that("add_sicr_worksheet still writes the prepared data", {
   small_payments <- matrix(seq_len(4 * 254) / 7, nrow = 4, ncol = 254)
   rownames(small_payments) <- 2001:2004
   colnames(small_payments) <- 2001:2254
   small_reserved <- matrix(seq_len(16) / 3, nrow = 4, ncol = 4)
   expected <- sicrcpp:::.sicr_sheet_data(small_payments, small_reserved)
   workbook <- openxlsx2::wb_workbook()
   workbook <- add_sicr_worksheet(workbook = workbook,
                                  sheetname = "sheet",
                                  payments = small_payments,
                                  reserved = small_reserved)
   expect_true("sheet" %in% openxlsx2::wb_get_sheet_names(workbook))
   sheet <- openxlsx2::wb_to_df(workbook, sheet = "sheet",
                                rows = 3:8, cols = 4:9,
                                col_names = FALSE, row_names = FALSE,
                                keep_attributes = FALSE)
   # Header row, row names and the first four data columns/cells.
   expect_identical(unname(unlist(sheet[1, 2:5])),
                    colnames(expected)[1:4])
   expect_identical(unname(unlist(sheet[2:6, 1])),
                    rownames(expected))
   expect_equal(as.numeric(unlist(sheet[2, 2:5])),
                as.numeric(expected[1, 1:4]))
   expect_equal(as.numeric(unlist(sheet[5, 2:5])),
                as.numeric(expected[4, 1:4]))
})
