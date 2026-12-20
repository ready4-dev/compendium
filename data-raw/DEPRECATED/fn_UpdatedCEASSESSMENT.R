# Read-only prototype: bounded point-estimate CE check (writes nothing to disk)
# add_bounded_ce_check_tb <- function(tb, t_low_1L = 64000, t_high_1L = 96000) {
#   col_chr <- function(nm) {
#     if (nm %in% names(tb)) as.character(tb[[nm]]) else rep(NA_character_, nrow(tb))
#   }
#   col_num <- function(nm) {
#     if (nm %in% names(tb)) suppressWarnings(as.numeric(tb[[nm]])) else rep(NA_real_, nrow(tb))
#   }
#
#   txt_raw  <- dplyr::coalesce(col_chr("Final_Result_Text"), "")
#   txt_low  <- tolower(txt_raw)
#   stat_u   <- toupper(trimws(dplyr::coalesce(col_chr("Statistic_Type"), "")))
#   out_u    <- toupper(trimws(dplyr::coalesce(col_chr("Outcome_Measure"), "")))
#   ce_stat  <- tolower(trimws(dplyr::coalesce(col_chr("Cost_Effectiveness_Status"), "")))
#   ce_val   <- col_num("Cost_Effectiveness_Value")
#   ce_lo    <- col_num("CE_CI_Lower")
#   ce_hi    <- col_num("CE_CI_Upper")
#   prob_raw <- col_num("CE_Probability")
#   prob_ce  <- dplyr::if_else(!is.na(prob_raw) & prob_raw > 1, prob_raw / 100, prob_raw)
#   sw_col   <- if ("SW_Quadrant" %in% names(tb)) dplyr::coalesce(as.logical(tb[["SW_Quadrant"]]), FALSE) else rep(FALSE, nrow(tb))
#
#   algo_strict <- col_chr("CE_Classification_Algo")
#   rev_v       <- trimws(col_chr("CE_Code_Reviewer"))
#
#   has_ci     <- !is.na(ce_lo) & !is.na(ce_hi)
#   has_prob   <- !is.na(prob_ce)
#   has_uncert <- has_ci | has_prob
#
#   is_sw <- sw_col | grepl("saving\\s+per\\s+(qaly|daly)\\s+loss|south[- ]?west|less\\s+costly.*less\\s+effective", txt_low)
#   is_nat_text <- grepl(
#     "point\\s+improved|per\\s+case|responder|perceived\\s+recovery|day\\s+worked|\\bcwly\\b|symptom|remission|episode|avoided|prevented|hospital[- ]?free|relapse|abstinen",
#     txt_low
#   )
#   is_util_name <- out_u %in% c("QALY", "QALYS", "DALY", "DALYS", "HALY", "HALYS", "HLY", "HLYS", "QALE")
#   is_util      <- is_util_name | (grepl("\\bqalys?\\b|\\bdalys?\\b", txt_low) & !is_nat_text)
#
#   is_not_rep <- grepl("not\\s+reported", txt_low) & is.na(ce_val)
#   is_dom_pos <- (ce_stat == "dominant" | (grepl("\\bdominant\\b|cost[- ]?saving", txt_low) &
#                                             !grepl("not\\s+cost[- ]?saving|\\bdominated\\b|saving\\s+per\\s+(qaly|daly)\\s+loss", txt_low))) & !is_sw
#   is_dom_neg <- (ce_stat == "dominated" | grepl("\\bdominated\\b", txt_low)) & !is_sw
#   is_nb      <- stat_u %in% c("INMB", "NMB") | grepl("\\binmb\\b|\\bnmb\\b|net\\s+(monetary\\s+)?benefit", txt_low)
#   is_ratio   <- stat_u %in% c("ROI", "BCR")  | grepl("\\broi\\b|\\bbcr\\b|return\\s+on\\s+investment|benefit[- ]?cost\\s+ratio", txt_low)
#   is_pct_roi <- is_ratio & grepl("%", txt_raw) & !is.na(ce_val) & ce_val > 10
#   roi_val    <- dplyr::if_else(is_pct_roi, ce_val / 100, ce_val)
#
#   # 1. Assign bounded detail label & allowable verdict set
#   detail_chr <- dplyr::case_when(
#     is_not_rep ~ "Unscored [Not reported]",
#     is_nb & !is.na(ce_val) & ce_val > 0 ~ "Uncertain [CE or Uncertain]",
#     is_nb & !is.na(ce_val) & ce_val < 0 ~ "Uncertain [Not CE or Uncertain]",
#     is_nb & !is.na(ce_val) & ce_val == 0 ~ "Uncertain [Marginally CE or Uncertain]",
#     is_ratio & !is.na(roi_val) & roi_val > 1 ~ "Uncertain [CE or Uncertain]",
#     is_ratio & !is.na(roi_val) & roi_val < 1 ~ "Uncertain [Not CE or Uncertain]",
#     is_ratio & !is.na(roi_val) & roi_val == 1 ~ "Uncertain [Marginally CE or Uncertain]",
#     is_nat_text & !is_util ~ "Uncertain [No universal threshold — natural unit]",
#     !is_util & !is_nb & !is_ratio ~ "Uncertain [Missing outcome unit]",
#     # Utility rows (QALY/DALY)
#     is_dom_pos ~ "Uncertain [CE or Uncertain]",
#     is_dom_neg ~ "Uncertain [Not CE or Uncertain]",
#     is_util & is_sw & !is.na(ce_val) & abs(ce_val) > t_high_1L ~ "Uncertain [CE or Uncertain] (SW)",
#     is_util & is_sw & !is.na(ce_val) & abs(ce_val) >= t_low_1L ~ "Uncertain [Marginally CE, CE, or Uncertain] (SW)",
#     is_util & is_sw & !is.na(ce_val) & abs(ce_val) < t_low_1L ~ "Uncertain [Not CE or Uncertain] (SW)",
#     is_util & !is_sw & !is.na(ce_val) & ce_val < 0 ~ "Uncertain [Sign ambiguous — check quadrant]",
#     is_util & !is_sw & !is.na(ce_val) & ce_val < t_low_1L ~ "Uncertain [CE or Uncertain]",
#     is_util & !is_sw & !is.na(ce_val) & ce_val <= t_high_1L ~ "Uncertain [Marginally CE, CE, or Uncertain]",
#     is_util & !is_sw & !is.na(ce_val) & ce_val > t_high_1L ~ "Uncertain [Not CE or Uncertain]",
#     TRUE ~ "Uncertain [Insufficient numeric info]"
#   )
#
#   # Refine label when uncertainty bounds ARE present and strict algo returned Uncertain
#   detail_chr <- dplyr::if_else(
#     has_uncert & dplyr::coalesce(algo_strict, "") == "Uncertain" &
#       !detail_chr %in% c("Unscored [Not reported]",
#                          "Uncertain [No universal threshold — natural unit]",
#                          "Uncertain [Missing outcome unit]",
#                          "Uncertain [Sign ambiguous — check quadrant]"),
#     paste0(detail_chr, " (CI/prob present)"),
#     detail_chr
#   )
#
#   allow_chr <- dplyr::case_when(
#     detail_chr == "Unscored [Not reported]" ~ "UNSCORED",
#     detail_chr == "Uncertain [No universal threshold — natural unit]" ~ "NO_THRESHOLD",
#     detail_chr == "Uncertain [Missing outcome unit]" ~ "MISSING_UNIT",
#     detail_chr == "Uncertain [Sign ambiguous — check quadrant]" ~ "CHECK_QUADRANT",
#     detail_chr == "Uncertain [Insufficient numeric info]" ~ "INSUFFICIENT_INFO",
#     grepl("\\[CE or Uncertain\\]", detail_chr) ~ "CE; Uncertain",
#     grepl("\\[Marginally CE, CE, or Uncertain\\]", detail_chr) ~ "Marginally CE; CE; Uncertain",
#     grepl("\\[Marginally CE or Uncertain\\]", detail_chr) ~ "Marginally CE; Uncertain",
#     grepl("\\[Not CE or Uncertain\\]", detail_chr) ~ "Not CE; Uncertain",
#     TRUE ~ "INSUFFICIENT_INFO"
#   )
#
#   in_allow <- mapply(function(r, a) {
#     if (is.na(r) || !nzchar(r) || a %in% c("UNSCORED", "NO_THRESHOLD", "MISSING_UNIT", "CHECK_QUADRANT", "INSUFFICIENT_INFO")) {
#       return(NA)
#     }
#     r %in% trimws(strsplit(a, ";", fixed = TRUE)[[1L]])
#   }, rev_v, allow_chr, USE.NAMES = FALSE)
#
#   # 2. Assign 3-tier match status (guard non-testable rows FIRST so bug-matches aren't called Exact Match)
#   tier_chr <- dplyr::case_when(
#     is.na(rev_v) | !nzchar(rev_v) | allow_chr == "UNSCORED" ~ "Unscored (NA / Not reported)",
#     allow_chr == "NO_THRESHOLD" ~ "Not testable (natural unit)",
#     allow_chr == "MISSING_UNIT" ~ "Not testable (missing unit)",
#     allow_chr == "CHECK_QUADRANT" ~ "Check quadrant (negative ICER)",
#     allow_chr == "INSUFFICIENT_INFO" ~ "Unscored (missing numeric value)",
#     !is.na(algo_strict) & algo_strict == rev_v ~ "Exact Match (strict rule)",
#     has_uncert & dplyr::coalesce(algo_strict, "") == "Uncertain" & in_allow %in% TRUE ~ "Consistent (CI/prob present — verify)",
#     !has_uncert & in_allow %in% TRUE ~ "Consistent with point est. (no CI)",
#     TRUE ~ "Disagreement (outside point-est. bounds)"
#   )
#
#   dplyr::mutate(
#     tb,
#     Has_Uncert_lgl   = has_uncert,
#     CE_Algo_Detail   = detail_chr,
#     CE_Allowable_Set = allow_chr,
#     CE_Match_Tier    = tier_chr
#   )
# }
#' Add official cost-effectiveness verdicts, QA details, and parser flags
#' @description Evaluates each record against the project cost-effectiveness rules
#'   (utility vs. natural-unit routing, iNMB/NMB, ROI/BCR, south-west quadrant, and CEAC
#'   monotonicity checks) and appends automated verdict, QA banding, and parser-audit columns.
#' @param tb A tibble or data frame of tiered evaluation records (containing columns such as
#'   `Final_Result_Text`, `Statistic_Type`, `Outcome_Measure`, `Cost_Effectiveness_Status`,
#'   `Cost_Effectiveness_Value`, `CE_CI_Lower`, `CE_CI_Upper`, `CE_Probability`,
#'   `CE_Prob_WTP`, `SW_Quadrant`, and `CE_Code_Reviewer` where available).
#' @param gt_high_not_ce_1L_lgl Length-1 logical; if `TRUE`, utility point estimates above
#'   `t_high_1L` are scored `"Not CE"` regardless of CI or probability evidence. If `FALSE`
#'   (default), they are evaluated against `t_high_1L` using CI and probability evidence.
#' @param t_low_1L Length-1 numeric lower willingness-to-pay threshold (default `64000`).
#' @param t_high_1L Length-1 numeric upper willingness-to-pay threshold (default `96000`).
#' @param prob_cut_1L Length-1 numeric minimum cost-effectiveness probability cut-off
#'   (default `0.60`).
#' @param currency_sym_1L_chr Length-1 character currency display symbol used in QA detail
#'   messages (default `paste0("A", intToUtf8(36L))`).
#' @param roi_judgement_lbl_1L_chr Length-1 character verdict label assigned to ROI/BCR
#'   estimates greater than 1 without CI or probability evidence
#'   (default `"ROI > 1 (Judgement call)"`).
#' @return The input `tb` with five columns added: `CE_Algo_Fixed` (character automated
#'   verdict), `CE_QA_Detail` (character explanation and no-CI band), `CE_Match_Tier`
#'   (character comparison tier against `CE_Code_Reviewer`), `Range_In_CI_lgl` (logical
#'   flag for ranges parsed as CIs), and `Prob_Missed_lgl` (logical flag for text
#'   mentioning probability/chance without a numeric `CE_Probability`).
#' @export
# add_official_ce_qa_tb <- function(tb,
#                                   gt_high_not_ce_1L_lgl    = FALSE,
#                                   t_low_1L                 = 64000,
#                                   t_high_1L                = 96000,
#                                   prob_cut_1L              = 0.60,
#                                   currency_sym_1L_chr      = paste0("A", intToUtf8(36L)),
#                                   roi_judgement_lbl_1L_chr = "ROI > 1 (Judgement call)") {
#   col_chr <- function(nm) if (nm %in% names(tb)) as.character(tb[[nm]]) else rep(NA_character_, nrow(tb))
#   col_num <- function(nm) if (nm %in% names(tb)) suppressWarnings(as.numeric(tb[[nm]])) else rep(NA_real_, nrow(tb))
#
#   txt_raw  <- dplyr::coalesce(col_chr("Final_Result_Text"), "")
#   txt_low  <- tolower(txt_raw)
#   stat_u   <- toupper(trimws(dplyr::coalesce(col_chr("Statistic_Type"), "")))
#   out_u    <- toupper(trimws(dplyr::coalesce(col_chr("Outcome_Measure"), "")))
#   ce_stat  <- tolower(trimws(dplyr::coalesce(col_chr("Cost_Effectiveness_Status"), "")))
#   ce_val   <- col_num("Cost_Effectiveness_Value")
#   ce_lo    <- col_num("CE_CI_Lower")
#   ce_hi    <- col_num("CE_CI_Upper")
#   prob_raw <- col_num("CE_Probability")
#   prob_ce  <- dplyr::if_else(!is.na(prob_raw) & prob_raw > 1, prob_raw / 100, prob_raw)
#   prob_wtp <- col_num("CE_Prob_WTP")
#   sw_col   <- if ("SW_Quadrant" %in% names(tb)) dplyr::coalesce(as.logical(tb[["SW_Quadrant"]]), FALSE) else rep(FALSE, nrow(tb))
#   rev_v    <- trimws(col_chr("CE_Code_Reviewer"))
#
#   has_ci           <- !is.na(ce_lo) & !is.na(ce_hi)
#   has_prob         <- !is.na(prob_ce)
#   gt_high_flag_lgl <- rep(isTRUE(gt_high_not_ce_1L_lgl), nrow(tb))
#
#   # CEAC monotonicity guards (matches make_sec_a_ce_chr)
#   p_low_ge  <- has_prob & prob_ce >= prob_cut_1L & (is.na(prob_wtp) | prob_wtp <= t_low_1L)
#   p_low_lt  <- has_prob & prob_ce <  prob_cut_1L & (is.na(prob_wtp) | prob_wtp >= t_low_1L)
#   p_mid_ge  <- has_prob & prob_ce >= prob_cut_1L & (is.na(prob_wtp) | prob_wtp <= t_high_1L)
#   p_mid_lt  <- has_prob & prob_ce <  prob_cut_1L & (is.na(prob_wtp) | prob_wtp >= t_high_1L)
#   p_high_ge <- has_prob & prob_ce >= prob_cut_1L & (is.na(prob_wtp) | prob_wtp <= t_high_1L)
#   p_high_lt <- has_prob & prob_ce <  prob_cut_1L & (is.na(prob_wtp) | prob_wtp >= t_high_1L)
#
#   # Row classification guards (Table C routing & SW QALY-loss detection)
#   is_sw <- sw_col | grepl("saving\\s+per\\s+(qaly|daly)\\s+loss|per\\s+(qaly|daly)\\s+loss|south[- ]?west|less\\s+costly.*less\\s+effective", txt_low)
#   is_nat_text <- grepl(
#     "point\\s+improved|per\\s+case|responder|perceived\\s+recovery|day\\s+worked|\\bcwly\\b|symptom|remission|episode|avoided|prevented|hospital[- ]?free|relapse|abstinen",
#     txt_low
#   )
#   is_util_col <- out_u %in% c("QALY", "QALYS", "DALY", "DALYS", "HALY", "HALYS", "HLY", "HLYS", "QALE")
#   is_util_txt <- grepl("\\bqalys?\\b|\\bdalys?\\b", txt_low) & !is_nat_text
#   is_util     <- is_util_col | is_util_txt
#
#   is_not_rep <- grepl("not\\s+reported", txt_low) & is.na(ce_val)
#   is_nb      <- stat_u %in% c("INMB", "NMB") | grepl("\\binmb\\b|\\bnmb\\b|net\\s+(monetary\\s+)?benefit", txt_low)
#   is_ratio   <- stat_u %in% c("ROI", "BCR")  | grepl("\\broi\\b|\\bbcr\\b|return\\s+on\\s+investment|benefit[- ]?cost\\s+ratio", txt_low)
#   roi_val    <- dplyr::if_else(is_ratio & grepl("%", txt_raw) & !is.na(ce_val) & ce_val > 10, ce_val / 100, ce_val)
#
#   is_dom_pos <- (ce_stat == "dominant" | (grepl("\\bdominant\\b|cost[- ]?saving", txt_low) &
#                                             !grepl("not\\s+cost[- ]?saving|\\bdominated\\b|saving\\s+per\\s+(qaly|daly)\\s+loss", txt_low))) & !is_sw
#   is_dom_neg <- (ce_stat == "dominated" | grepl("\\bdominated\\b", txt_low)) & !is_sw
#
#   # Audit flags for parser issues (Paper 5535 range-in-CI & Paper 5477 missed probability)
#   range_in_ci_lgl <- has_ci & grepl("\\bto\\b|\\u2013|\\u2014", txt_low) & !grepl("95%|\\bci\\b|\\bcri?\\b|cred|confidence|uncertainty", txt_low)
#   prob_missed_lgl <- !has_prob & grepl("probab|chance", txt_low)
#
#   # Official verdict (Tables A & C + toggleable Table D Note 1)
#   off_chr <- dplyr::case_when(
#     is_not_rep ~ NA_character_,
#     # Table A: iNMB / NMB
#     is_nb & !is.na(ce_val) & ce_val > 0 & has_ci & ce_lo > 0 ~ "CE",
#     is_nb & !is.na(ce_val) & ce_val < 0 & has_ci & ce_hi < 0 ~ "Not CE",
#     is_nb & !is.na(ce_val) & has_ci & ce_lo <= 0 & ce_hi >= 0 ~ "Uncertain",
#     is_nb & !is.na(ce_val) & !has_ci & !has_prob ~ "Uncertain",
#     is_nb ~ "Uncertain",
#     # Table A: ROI / BCR
#     is_ratio & !is.na(roi_val) & roi_val > 1 & !has_ci & !has_prob ~ roi_judgement_lbl_1L_chr,
#     is_ratio & !is.na(roi_val) & roi_val < 1 & !has_ci & !has_prob ~ "Not CE",
#     is_ratio ~ "Uncertain",
#     # Table C: Natural-unit CEA & unlabelled non-utility ICERs
#     !is_util & is_dom_pos ~ "CE",
#     !is_util & is_dom_neg ~ "Not CE",
#     !is_util ~ "Uncertain",
#     # Table A: Utility (QALY/DALY) ICERs
#     is_dom_neg ~ "Not CE",
#     is_sw & !is.na(ce_val) & abs(ce_val) > t_low_1L ~ "CE",
#     is_sw & !is.na(ce_val) & abs(ce_val) < t_low_1L ~ "Not CE",
#     is_sw & !is.na(ce_val) & abs(ce_val) == t_low_1L ~ "Uncertain",
#     !is_dom_pos & !is.na(ce_val) & ce_val < 0 ~ "Uncertain",
#     is_dom_pos | (!is.na(ce_val) & ce_val < t_low_1L) ~ dplyr::case_when(
#       p_low_ge ~ "CE",
#       p_low_lt ~ "Uncertain",
#       has_ci & ce_hi < t_low_1L ~ "CE",
#       has_ci & ce_hi >= t_low_1L & ce_hi <= t_high_1L ~ "Marginally CE",
#       has_ci & ce_hi > t_high_1L ~ "Uncertain",
#       TRUE ~ "Uncertain"
#     ),
#     !is.na(ce_val) & ce_val >= t_low_1L & ce_val <= t_high_1L ~ dplyr::case_when(
#       p_mid_ge ~ "Marginally CE",
#       p_mid_lt ~ "Uncertain",
#       has_ci & ce_hi <= t_high_1L ~ "Marginally CE",
#       has_ci & ce_hi > t_high_1L ~ "Uncertain",
#       TRUE ~ "Uncertain"
#     ),
#     !is.na(ce_val) & ce_val > t_high_1L ~ dplyr::case_when(
#       gt_high_flag_lgl ~ "Not CE",
#       p_high_lt ~ "Not CE",
#       p_high_ge ~ "Uncertain",
#       has_ci & ce_lo > t_high_1L ~ "Not CE",
#       !has_ci & !p_high_ge & !p_high_lt ~ "Not CE",
#       TRUE ~ "Uncertain"
#     ),
#     TRUE ~ NA_character_
#   )
#
#   # Bounded QA enrichment (ONLY widens Table A "no uncertainty reported" Uncertain rows)
#   qa_detail_chr <- dplyr::case_when(
#     is_not_rep ~ "Unscored [Not reported]",
#     is_nb & !is.na(ce_val) & ce_val > 0 & !has_ci & !has_prob ~ "Uncertain [CE or Uncertain if CI checked]",
#     is_nb & !is.na(ce_val) & ce_val < 0 & !has_ci & !has_prob ~ "Uncertain [Not CE or Uncertain if CI checked]",
#     is_nb & off_chr == "Uncertain" ~ paste0("Uncertain [iNMB CI crosses ", currency_sym_1L_chr, "0 / edge case]"),
#     is_ratio & off_chr == roi_judgement_lbl_1L_chr ~ "Manual judgement requested (ROI > 1, no CI)",
#     is_ratio & off_chr == "Uncertain" ~ "Uncertain [ROI edge case — check source]",
#     !is_util & is_nat_text & off_chr == "Uncertain" ~ "Uncertain [Table C: natural unit — check paper]",
#     !is_util & !is_nat_text & off_chr == "Uncertain" ~ "Uncertain [Missing outcome unit — confirm Table A vs C]",
#     is_util & !is_dom_pos & !is_dom_neg & !is_sw & !is.na(ce_val) & ce_val < 0 ~ "Uncertain [Negative ICER — check quadrant]",
#     is_util & (is_dom_pos | (!is.na(ce_val) & ce_val < t_low_1L)) & !has_ci & !has_prob ~ "Uncertain [CE or Uncertain if CI/prob checked]",
#     is_util & !is.na(ce_val) & ce_val >= t_low_1L & ce_val <= t_high_1L & !has_ci & !has_prob ~ "Uncertain [Marginally CE or Uncertain if CI/prob checked]",
#     is_util & off_chr == "Uncertain" & (has_ci | has_prob) ~ "Uncertain [Uncertainty reported — inconclusive / mixed CI]",
#     TRUE ~ dplyr::coalesce(off_chr, "Unscored [Missing numeric info]")
#   )
#
#   allow_chr <- dplyr::case_when(
#     grepl("\\[CE or Uncertain if", qa_detail_chr) ~ "CE; Uncertain",
#     grepl("\\[Marginally CE or Uncertain if", qa_detail_chr) ~ "Marginally CE; Uncertain",
#     grepl("\\[Not CE or Uncertain if", qa_detail_chr) ~ "Not CE; Uncertain",
#     TRUE ~ NA_character_
#   )
#
#   in_allow <- mapply(function(r, a) {
#     if (is.na(r) || is.na(a)) return(FALSE)
#     r %in% trimws(strsplit(a, ";", fixed = TRUE)[[1L]])
#   }, rev_v, allow_chr, USE.NAMES = FALSE)
#
#   tier_chr <- dplyr::case_when(
#     is.na(rev_v) | !nzchar(rev_v) | is_not_rep | is.na(off_chr) ~ "Unscored (NA / Not reported)",
#     grepl("Manual judgement", qa_detail_chr) ~ "Manual judgement requested (Table A ROI > 1)",
#     grepl("Table C: natural unit", qa_detail_chr) ~ "Table C: natural unit (reviewer judgement)",
#     grepl("Missing outcome unit", qa_detail_chr) ~ "Missing outcome unit (check source)",
#     grepl("Negative ICER", qa_detail_chr) ~ "Negative ICER (check quadrant)",
#     rev_v == off_chr ~ "Exact Match (Tables A-D)",
#     in_allow ~ "Within no-CI band (verify paper)",
#     TRUE ~ "Disagreement (check source)"
#   )
#
#   dplyr::mutate(
#     tb,
#     CE_Algo_Fixed   = off_chr,
#     CE_QA_Detail    = qa_detail_chr,
#     CE_Match_Tier   = tier_chr,
#     Range_In_CI_lgl = range_in_ci_lgl,
#     Prob_Missed_lgl = prob_missed_lgl
#   )
# }
