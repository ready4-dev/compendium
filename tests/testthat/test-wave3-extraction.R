testthat::test_that("Wave 3 status and numeric extraction recover hijacked values without breaking standalone Dominant", {
  pat_ls <- list(
    Dominated = c("dominated"),
    Dominant  = c("dominant", "cost-saving per", "cost saving per"),
    Similar   = c("no significant difference", "non-inferior", "equivalent")
  )
  num_pat_chr <- c("\\$\\s*[0-9]", "[-\u2212]?[0-9]+(?:\\.[0-9]+)?")

  # AUS 462: SW saving per QALY lost before secondary PSP Dominant
  s_462 <- "$206,574 saved per QALY lost Dominant per PSP point; $206,574 saved per QALY lost"
  testthat::expect_equal(get_result_status(s_462, pat_ls, num_pat_chr), "Numeric")
  testthat::expect_equal(get_numeric_result(s_462)[["value"]], 206574)

  # INTL 6005: primary QALY ICER before trailing ICER (CEA): Dominant
  s_6005 <- "$ per QALY gained (AUS weights): $91,225 ICER (CEA): Dominant"
  testthat::expect_equal(get_result_status(s_6005, pat_ls, num_pat_chr), "Numeric")
  testthat::expect_equal(get_numeric_result(s_6005)[["value"]], 91225)

  # INTL 5477 & 5864: currency value before secondary "cost-saving per"
  s_5477 <- ": -$1,022 Cost-saving per QALY gained probability: 36.15%"
  testthat::expect_equal(get_result_status(s_5477, pat_ls, num_pat_chr), "Numeric")
  testthat::expect_equal(get_numeric_result(s_5477)[["value"]], -1022)

  s_5864 <- "$ per QALY gained: $15,125 Net cost saving per participant per year: $4,189"
  testthat::expect_equal(get_result_status(s_5864, pat_ls, num_pat_chr), "Numeric")
  testthat::expect_equal(get_numeric_result(s_5864)[["value"]], 15125)

  # AUS 538: standalone cost-saving per stays Dominant
  s_538 <- "cost-saving per suicide attempt prevented; Non-Suicidal Self-Injury (NSSI) episodes prevented"
  testthat::expect_equal(get_result_status(s_538, pat_ls, num_pat_chr), "Dominant")

  # INTL 5716 & 5371: multi-horizon / NMB Dominant cases stay Dominant
  testthat::expect_equal(get_result_status("$ per QALY gained: 1 year: $18,918 3 years: Dominant", pat_ls, num_pat_chr), "Dominant")
  testthat::expect_equal(get_result_status("TM vs HE: $ per QALY gained: Dominant NMB: $10,560", pat_ls, num_pat_chr), "Dominant")

  # INTL 6011: Unknown with optional leading colon never extracts "5" from "5% threshold"
  for (s_unk in c(": Unknown (not reach 5% threshold)", "Unknown (not reach 5% threshold)")) {
    testthat::expect_equal(get_result_status(s_unk, pat_ls, num_pat_chr), "Unknown")
    res_ls <- get_numeric_result(s_unk)
    testthat::expect_equal(res_ls[["status"]], "Unknown")
    testthat::expect_true(is.na(res_ls[["value"]]))
  }
})

testthat::test_that("No-colon trailing currency pattern parses clean Explicit_Intervention_Label", {
  pat_1L <- "^[A-Za-z][A-Za-z0-9 ()/-]*\\$[0-9][0-9,]*(?:\\.[0-9]+)?\\z"
  s_6259 <- "Individual CBT$1,494"
  testthat::expect_true(grepl(pat_1L, s_6259, perl = TRUE))
  testthat::expect_equal(
    stringr::str_squish(sub("\\s*\\$[0-9][0-9,]*(?:\\.[0-9]+)?\\z", "", s_6259, perl = TRUE)),
    "Individual CBT"
  )
  testthat::expect_false(grepl(pat_1L, "Unknown (not reach 5% threshold)", perl = TRUE))
  testthat::expect_false(grepl(pat_1L, "$206,574 saved per QALY lost", perl = TRUE))
})
