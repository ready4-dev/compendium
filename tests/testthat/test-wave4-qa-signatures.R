testthat::test_that("add_ce_classifications passes intl_gt_high_not_ce_1L_lgl cleanly through Sec A and Sec D", {
  row_tb <- tibble::tibble(
    Paper_id                  = "9999",
    Is_International          = TRUE,
    Statistic_Type            = "ICER",
    Outcome_Measure           = "QALY",
    Cost_Effectiveness_Status = "Numeric",
    Cost_Effectiveness_Value  = 120000,
    Study_WTP_AUD             = 120000,
    Converted_WTP_AUD         = 120000,
    CE_Probability            = NA_real_,
    CE_CI_Lower               = 50000,
    CE_CI_Upper               = 150000,
    SW_Quadrant               = FALSE,
    Use_Section_B_Manual      = FALSE,
    Use_Section_C_Natural     = FALSE
  )

  res_true  <- add_ce_classifications(row_tb, intl_gt_high_not_ce_1L_lgl = TRUE)
  res_false <- add_ce_classifications(row_tb, intl_gt_high_not_ce_1L_lgl = FALSE)
  testthat::expect_equal(res_true[["CE_Classification"]], "Not CE")
  testthat::expect_equal(res_false[["CE_Classification"]], "Uncertain")
})

testthat::test_that("Wave 4 QA dominance guards match target edge strings", {
  cs_pat_1L <- "\\bcost[- ]?saving\\b(?!\\s+(?:from|of|to)\\b|[^.;\\n]{0,40}:\\s*[-+\u2212]?\\s*(?:aud\\$|a\\$|usd\\$|\\$))"
  check_cs_fn <- function(x) grepl(cs_pat_1L, transform_dom_status_scan_chr(x), perl = TRUE)

  testthat::expect_false(check_cs_fn(": -$1,022 Cost-saving per QALY gained probability: 36.15%"))
  testthat::expect_false(check_cs_fn("$ per QALY gained: $15,125 Net cost saving per participant per year: $4,189"))
  testthat::expect_false(check_cs_fn("Incremental annual cost saving from time in hospital: $8,760"))
  testthat::expect_true(check_cs_fn("cost-saving per suicide attempt prevented; Non-Suicidal Self-Injury (NSSI) episodes prevented"))
  testthat::expect_false(grepl("\\bdominant\\b", transform_dom_status_scan_chr("$ per QALY gained (AUS weights): $91,225 ICER (CEA): Dominant"), perl = TRUE))
  testthat::expect_true(grepl("\\bdominant\\b", transform_dom_status_scan_chr("1W/1BD-S: Dominated both intervention"), perl = TRUE))
})

testthat::test_that("Trailing :Cost-saving returns Unknown without grabbing unit digits (INTL 5416)", {
  pat_ls <- list(
    Dominated = c("dominated"),
    Dominant  = c("dominant", "cost-saving per", "cost saving per"),
    Similar   = c("no significant difference", "non-inferior", "equivalent")
  )
  num_pat_chr <- c("\\$\\s*[0-9]", "[-\u2212]?[0-9]+(?:\\.[0-9]+)?")
  s_5416 <- "$ per 0.1-point improvement:Cost-saving"

  testthat::expect_equal(get_result_status(s_5416, pat_ls, num_pat_chr), "Unknown")
  res_ls <- get_numeric_result(s_5416)
  testthat::expect_equal(res_ls[["status"]], "Unknown")
  testthat::expect_true(is.na(res_ls[["value"]]))
})

testthat::test_that("make_ce_ready_input_tb detects SW quadrant from text and dual-negative increments", {
  tb <- tibble::tibble(
    Country             = c("Australia", "Australia", "Australia", "Netherlands"),
    Source_Currency     = c("AUD", "AUD", "AUD", "EUR"),
    Final_Result_Text   = c(
      "$206,574 saved per QALY lost Dominant per PSP point; $206,574 saved per QALY lost",
      "Dominant per PSP point",
      "HYPE + Bef vs YMHS + Bef: $125,829",
      "$ saving per QALY loss: $94,205"
    ),
    Incremental_Cost    = c(-7057.66, -7057.66, -2042.15, NA_real_),
    Incremental_Outcome = c(-0.031,    0.504,   -0.015,   NA_real_),
    SW_Quadrant         = c(FALSE, FALSE, FALSE, FALSE)
  )

  out_tb <- make_ce_ready_input_tb(tb)
  testthat::expect_equal(out_tb[["SW_Quadrant"]], c(TRUE, FALSE, TRUE, TRUE))
})

testthat::test_that("add_official_ce_qa_tb does not label negative INMB rows as negative ICERs (INTL 5477)", {
  tb <- tibble::tibble(
    Final_Result_Text         = ": -$1,022 Cost-saving per QALY gained probability: 36.15%",
    Statistic_Type            = "INMB",
    Outcome_Measure           = NA_character_,
    Cost_Effectiveness_Status = "Numeric",
    Cost_Effectiveness_Value  = -1022
  )

  qa_tb <- add_official_ce_qa_tb(tb, gt_high_not_ce_1L_lgl = TRUE)
  testthat::expect_false(grepl("negative ICER", qa_tb[["CE_Why_Flagged"]], ignore.case = TRUE))
  testthat::expect_true(grepl("Net benefit is negative", qa_tb[["CE_Why_Flagged"]], fixed = TRUE))
})
