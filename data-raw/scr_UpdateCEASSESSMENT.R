
# Assumes intl_obj & aus_obj are in memory
intl_qa_strict <- add_official_ce_qa_tb(intl_obj$classified_tb, is_intl_1L = TRUE,  intl_gt_high_not_ce_1L_lgl = TRUE)
intl_qa_sens   <- add_official_ce_qa_tb(intl_obj$classified_tb, is_intl_1L = TRUE,  intl_gt_high_not_ce_1L_lgl = FALSE)
aus_qa         <- add_official_ce_qa_tb(aus_obj$classified_tb,  is_intl_1L = FALSE)

# cat("=== 1. INTL: CE_Match_Tier (default: intl_gt_high_not_ce_1L_lgl = TRUE) ===\n")
# intl_qa_strict |> dplyr::count(.data$CE_Match_Tier, sort = TRUE) |>
#   dplyr::mutate(pct = sprintf("%.1f%%", 100 * .data$n / sum(.data$n))) |>
#   as.data.frame() |> print(row.names = FALSE, right = FALSE)
#
# cat("\n=== 2. INTL toggle sensitivity: rows differing when FALSE ===\n")
# idx_diff <- which(
#   dplyr::coalesce(intl_qa_strict$CE_Algo_Fixed, "<NA>") !=
#     dplyr::coalesce(intl_qa_sens$CE_Algo_Fixed, "<NA>")
# )
# cat("Rows differing (TRUE vs FALSE):", length(idx_diff), "\n")
# if (length(idx_diff) > 0L) {
#   dplyr::tibble(
#     Paper_id = intl_qa_strict$Paper_id[idx_diff],
#     Val      = intl_qa_strict$Cost_Effectiveness_Value[idx_diff],
#     CI_Lo    = intl_qa_strict$CE_CI_Lower[idx_diff],
#     CI_Hi    = intl_qa_strict$CE_CI_Upper[idx_diff],
#     Prob     = intl_qa_strict$CE_Probability[idx_diff],
#     Algo_T   = intl_qa_strict$CE_Algo_Fixed[idx_diff],
#     Algo_F   = intl_qa_sens$CE_Algo_Fixed[idx_diff],
#     Rev      = intl_qa_strict$CE_Code_Reviewer[idx_diff]
#   ) |> utils::head(20L) |> as.data.frame() |> print(row.names = FALSE, right = FALSE)
# }
#
# cat("\n=== 3. AUS: CE_Match_Tier ===\n")
# aus_qa |> dplyr::count(.data$CE_Match_Tier, sort = TRUE) |>
#   dplyr::mutate(pct = sprintf("%.1f%%", 100 * .data$n / sum(.data$n))) |>
#   as.data.frame() |> print(row.names = FALSE, right = FALSE)
#
# cat("\n=== 4. Parser audit flags (Range_In_CI & Prob_Missed) ===\n")
# cat("INTL Range_In_CI:", sum(intl_qa_strict$Range_In_CI_lgl), "| Prob_Missed:", sum(intl_qa_strict$Prob_Missed_lgl), "\n")
# cat("AUS  Range_In_CI:", sum(aus_qa$Range_In_CI_lgl),         "| Prob_Missed:", sum(aus_qa$Prob_Missed_lgl), "\n")
#
# cat("\n=== 5. Spot-check Papers 5535, 5653, 5426, 5477 ===\n")
# intl_qa_strict |>
#   dplyr::filter(as.character(.data$Paper_id) %in% c("5535", "5653", "5426", "5477")) |>
#   dplyr::transmute(
#     Paper_id,
#     Result   = substr(as.character(.data$Final_Result_Text), 1L, 42L),
#     Algo_Old = .data$CE_Classification_Algo,
#     Algo_Fix = .data$CE_Algo_Fixed,
#     Rev      = .data$CE_Code_Reviewer,
#     Tier     = .data$CE_Match_Tier
#   ) |>
#   as.data.frame() |> print(row.names = FALSE, right = FALSE)
#
# cat("\n=== 6. Top remaining INTL 'Disagreement (check source)' patterns ===\n")
# intl_qa_strict |> dplyr::filter(.data$CE_Match_Tier == "Disagreement (check source)") |>
#   dplyr::count(.data$CE_QA_Detail, .data$CE_Code_Reviewer, sort = TRUE) |>
#   utils::head(12L) |> as.data.frame() |> print(row.names = FALSE, right = FALSE)
