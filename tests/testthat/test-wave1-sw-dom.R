testthat::test_that("active-verb dominated is parsed as Dominant without touching passive wording", {
  pat_ls <- list(
    Dominated = c("dominated"),
    Dominant  = c("dominant"),
    Similar   = c("no significant difference", "non-inferior", "equivalent")
  )
  num_pat_chr <- c("\\$\\s*[0-9]", "[-\\u2212]?[0-9]+(?:\\.[0-9]+)?")

  testthat::expect_true(get_active_dom_lgl("1W/1BD-S: Dominated both intervention"))
  testthat::expect_false(get_active_dom_lgl("Dominated in both time horizon"))
  testthat::expect_equal(get_result_status("1W/1BD-S: Dominated both intervention", pat_ls, num_pat_chr), "Dominant")
  testthat::expect_equal(get_numeric_result("1W/1BD-S: Dominated both intervention")[["status"]], "Dominant")
  testthat::expect_equal(get_result_status("Dominated in both time horizon", pat_ls, num_pat_chr), "Dominated")
})

testthat::test_that("SW-quadrant detection and Table A Note 1 scoring handle text, signs, and allow_chr", {
  testthat::expect_true(get_sw_quadrant_lgl("ACT vs BATD (saved per QALY lost): $63,560"))
  testthat::expect_true(get_sw_quadrant_lgl("HYPE + Bef vs YMHS + Bef: $125,829 (30.9% cost-effective at $96,000/QALY gained)", -2042.15, -0.015))
  testthat::expect_false(get_sw_quadrant_lgl("$25,000 (15% less costly & less effective)"))

  tb <- tibble::tibble(
    Final_Result_Text         = c(
      "1W/1BD-S: Dominated both intervention",
      "$ saving per QALY loss: $6,922",
      "ACT vs BATD (saved per QALY lost): $63,560",
      "$ saved per QALY lost: $64,971"
    ),
    Statistic_Type            = rep("ICER", 4L),
    Outcome_Measure           = rep("QALY", 4L),
    Cost_Effectiveness_Status = c("Dominated", "Numeric", "Numeric", "Numeric"),
    Cost_Effectiveness_Value  = c(NA_real_, 6922, 63560, 64971),
    CE_Code_Reviewer          = c("CE", "CE", "CE", "CE"),
    SW_Quadrant               = rep(FALSE, 4L)
  )
  res_tb <- add_official_ce_qa_tb(tb, gt_high_not_ce_1L_lgl = TRUE)
  testthat::expect_equal(res_tb[["CE_Algo_Fixed"]], c("Uncertain", "Not CE", "Not CE", "CE"))
  testthat::expect_equal(res_tb[["CE_Review_Status"]], c(
    "Verify in paper (no CI extracted)",
    "Action: Check disagreement",
    "Action: Check disagreement",
    "Agreed"
  ))
})
