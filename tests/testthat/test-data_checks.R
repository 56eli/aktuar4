test_that("claims_data_ok akzeptiert gültige Daten und erkennt doppelte Schlüssel", {
   expect_true(claims_data_ok(minimal_claims_data_xmpl, 2023))
   expect_true(claims_data_ok(claims_data_xmpl, 2023))

   # Doppelte Kombination aus Claim_id und Calendar_year:
   # exakte alte Meldung und FALSE.
   duplicated_data <- rbind(minimal_claims_data_xmpl[1, ],
                            minimal_claims_data_xmpl)
   duplicated_output <- capture.output(
      duplicated_result <- claims_data_ok(duplicated_data, 2023))
   expect_false(duplicated_result)
   expect_identical(
      duplicated_output,
      "At least one combination of Claim_id and Calendar_year is included more than once.")

   # Gleiche Claim_id in einem anderen Jahr bzw. andere Claim_id im selben
   # Jahr ist kein Duplikat.
   same_id_next_year <- rbind(
      minimal_claims_data_xmpl[1, ],
      transform(minimal_claims_data_xmpl[1, ],
                Calendar_year = Calendar_year + 1))
   expect_true(claims_data_ok(same_id_next_year, 2023))

   other_id_same_year <- rbind(
      minimal_claims_data_xmpl[1, ],
      transform(minimal_claims_data_xmpl[1, ], Claim_id = "Claim#999999"))
   expect_true(claims_data_ok(other_id_same_year, 2023))
})

test_that("claims_data_ok nutzt bei ungewöhnlichen Eingaben den bisherigen Pfad", {
   duplicated_data <- rbind(minimal_claims_data_xmpl[1, ],
                            minimal_claims_data_xmpl)

   # AsIs-Klassen umgehen den Schlüssel-Schnellpfad und landen im
   # bisherigen duplicated.data.frame()-Fallback.
   as_is_id <- duplicated_data
   as_is_id$Claim_id <- I(as_is_id$Claim_id)
   output_id <- capture.output(result_id <- claims_data_ok(as_is_id, 2023))
   expect_false(result_id)
   expect_identical(
      output_id,
      "At least one combination of Claim_id and Calendar_year is included more than once.")

   as_is_year <- duplicated_data
   as_is_year$Calendar_year <- I(as_is_year$Calendar_year)
   output_year <- capture.output(result_year <- claims_data_ok(as_is_year, 2023))
   expect_false(result_year)
   expect_identical(
      output_year,
      "At least one combination of Claim_id and Calendar_year is included more than once.")

   # NA, Character und Faktoren werden von der Strukturprüfung unverändert
   # mit exakter Meldung abgelehnt.
   na_id <- minimal_claims_data_xmpl
   na_id$Claim_id[1] <- NA_character_
   output <- capture.output(result <- claims_data_ok(na_id, 2023))
   expect_false(result)
   expect_identical(output, "Column Claim_id is not of type character")

   factor_id <- minimal_claims_data_xmpl
   factor_id$Claim_id <- factor(factor_id$Claim_id)
   output <- capture.output(result <- claims_data_ok(factor_id, 2023))
   expect_false(result)
   expect_identical(output, "Column Claim_id is not of type character")

   character_year <- minimal_claims_data_xmpl
   character_year$Calendar_year <- as.character(character_year$Calendar_year)
   output <- capture.output(result <- claims_data_ok(character_year, 2023))
   expect_false(result)
   expect_identical(output, "Column Calendar_year is not of type integer")

   na_year <- minimal_claims_data_xmpl
   na_year$Calendar_year[1] <- NA_real_
   output <- capture.output(result <- claims_data_ok(na_year, 2023))
   expect_false(result)
   expect_identical(output, "Column Calendar_year is not of type integer")
})

test_that("claims_data_ok lehnt fraktionelle und riesige Kalenderjahre unverändert ab", {
   # Fraktionelle Kalenderjahre werden bereits von der Strukturprüfung
   # abgelehnt und erreichen den Schlüssel-Schnellpfad nicht.
   fractional_year <- minimal_claims_data_xmpl
   fractional_year$Calendar_year[1] <- fractional_year$Calendar_year[1] + 0.5
   output <- capture.output(result <- claims_data_ok(fractional_year, 2023))
   expect_false(result)
   expect_identical(output, "Column Calendar_year is not of type integer")

   # Sehr große Jahre (> 2^53) behalten das bisherige Verhalten der
   # Strukturprüfung (as.integer()-Überlauf); der Overflow-Guard im
   # Schlüssel-Schnellpfad bleibt defensiv und wird öffentlich nicht erreicht.
   huge_year <- minimal_claims_data_xmpl
   huge_year$Calendar_year[1] <- 2^53 + 2
   expect_error(
      suppressWarnings(claims_data_ok(huge_year, 2^53 + 2)),
      "missing value where TRUE/FALSE needed",
      fixed = TRUE)
})
