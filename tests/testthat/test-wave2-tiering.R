testthat::test_that("W2-A/B/C exclude import artifacts from all 3 tiers without touching Is_Excluded_Interv_lgl or valid peers", {
  tb <- tibble::tibble(
    Paper_id                 = c("101", "101", "101", "102", "102", "103", "103", "103"),
    .summary_row_id          = c("1", "1", "2", "1", "1", "1", "1", "1"),
    Evaluation_Assembly_Mode = c(
      "Metadata_Linkage", "Explicit_Comparison", "Metadata_Linkage",
      "Explicit_Intervention", "Explicit_Intervention",
      "Explicit_Comparison", "Explicit_Comparison", "Explicit_Comparison"
    ),
    Final_Intervention       = c(
      "Arm A | Arm B", "Arm A", "Single row linkage",
      "of (societal)", "Online CBT",
      "No treatment", "TAU", "No tailored feedback"
    ),
    Final_Comparator         = c("TAU", "TAU", "TAU", "No intervention", "No intervention", "WLC", "No care", "No feedback"),
    Statistic_Type           = rep("ICER", 8L),
    Outcome_Measure          = rep("QALY", 8L),
    Final_Result_Text        = rep("$10,000", 8L),
    Cost_Effectiveness_Value = rep(10000, 8L)
  )

  res_tb <- add_record_tier_flags_tb(tb)
  # Excluded from all 3 tiers: rows 1 (umbrella), 4 (fragment), 6 (No treatment), 7 (TAU)
  excl_idx_int <- c(1L, 4L, 6L, 7L)
  keep_idx_int <- c(2L, 3L, 5L, 8L)

  testthat::expect_false(any(res_tb[["In_Interv_1perInt_lgl"]][excl_idx_int]))
  testthat::expect_false(any(res_tb[["In_Primary_1perComp_lgl"]][excl_idx_int]))
  testthat::expect_false(any(res_tb[["In_Priority_Set_lgl"]][excl_idx_int]))
  testthat::expect_false(any(res_tb[["Is_Excluded_Interv_lgl"]][excl_idx_int]))

  testthat::expect_true(all(res_tb[["In_Interv_1perInt_lgl"]][keep_idx_int]))
  testthat::expect_equal(res_tb[["Drop_Reason_Tier0"]][c(1L, 4L, 6L, 7L)], c(
    "Excluded: umbrella / overview row (has explicit arm rows)",
    "Excluded: malformed fragment label",
    "Excluded: control / reference arm as intervention",
    "Excluded: control / reference arm as intervention"
  ))
})

testthat::test_that("W2-D drops abbreviated H2H from Tier 0 only and spares legitimate H2H-only and combo peers", {
  tb <- tibble::tibble(
    Paper_id                 = c("201", "201", "201", "202", "202", "203", "203", "203"),
    .summary_row_id          = rep("1", 8L),
    Evaluation_Assembly_Mode = rep("Explicit_Comparison", 8L),
    Final_Intervention       = c(
      "Individual CBT by nonphysician", "Group CBT by nonphysician", "Individual",
      "ECT alone", "rTMS alone",
      "CBT + SSRI", "SSRI", "CBT"
    ),
    Final_Comparator         = c(
      "usual care", "usual care", "Group CBT by nonphysician",
      "rTMS alone", "ECT alone",
      "waitlist", "waitlist", "SSRI"
    ),
    Statistic_Type           = rep("ICER", 8L),
    Outcome_Measure          = rep("QALY", 8L),
    Final_Result_Text        = rep("$12,000", 8L),
    Cost_Effectiveness_Value = rep(12000, 8L)
  )

  res_tb <- add_record_tier_flags_tb(tb)
  # Row 3 ("Individual" vs Group CBT) dropped from Tier 0 only, kept in Tier 1 & 2
  testthat::expect_false(res_tb[["In_Interv_1perInt_lgl"]][3L])
  testthat::expect_true(res_tb[["In_Primary_1perComp_lgl"]][3L])
  testthat::expect_true(res_tb[["In_Priority_Set_lgl"]][3L])
  testthat::expect_equal(
    res_tb[["Drop_Reason_Tier0"]][3L],
    "Dropped: active head-to-head comparator (abbreviated arm)"
  )
  # Rows 4, 5 (ECT/rTMS) and row 8 (CBT vs SSRI alongside CBT + SSRI) stay Kept H2H-only
  testthat::expect_true(all(res_tb[["In_Interv_1perInt_lgl"]][c(4L, 5L, 8L)]))
  testthat::expect_equal(
    res_tb[["Drop_Reason_Tier0"]][c(4L, 5L, 8L)],
    rep("Kept (head-to-head comparator only)", 3L)
  )
})
