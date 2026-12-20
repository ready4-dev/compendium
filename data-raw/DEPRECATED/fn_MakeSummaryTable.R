#' Classify records into the 4 manuscript cost-effectiveness buckets
#' @param df Data frame containing CE classification text and/or status/value/CI columns.
#' @param ce_class_col_1L_chr Optional name of reviewer-coded CE text column.
#'   If `NULL`, checks `CE Classification`, `CE_Effective_Raw`, then `CE_Code_Raw`.
#' @param wtp_threshold_1L_num Numeric WTP threshold for fallback numeric ICER classification.
#' @param marginal_low_1L_num Optional lower bound for "Marginal cost-effective" fallback.
#' @param marginal_high_1L_num Optional upper bound for "Marginal cost-effective" fallback.
#' @param use_ci_for_uncertain_1L_lgl Logical; classify numeric rows whose CI straddles WTP as Uncertain.
#' @return Tibble with `Raw_CE_Source`, `Manuscript_Verdict`, and `Rule_Used`.
#' @export
classify_ce_verdict_tb <- function(df,
                                   ce_class_col_1L_chr       = NULL,
                                   wtp_threshold_1L_num      = 50000,
                                   marginal_low_1L_num       = NULL,
                                   marginal_high_1L_num      = NULL,
                                   use_ci_for_uncertain_1L_lgl = TRUE) {
  n_row <- nrow(df)
  if (n_row == 0L) {
    return(dplyr::tibble(
      Raw_CE_Source = character(0), Manuscript_Verdict = character(0), Rule_Used = character(0)
    ))
  }

  # 1. Pick reviewer-coded text column when available
  cand_cols <- if (!is.null(ce_class_col_1L_chr)) {
    ce_class_col_1L_chr
  } else {
    c("CE Classification", "CE_Effective_Raw", "CE_Code_Raw")
  }
  hit_col <- intersect(cand_cols, names(df))[1L]
  raw_txt <- if (!is.na(hit_col)) {
    trimws(dplyr::coalesce(as.character(df[[hit_col]]), ""))
  } else {
    rep("", n_row)
  }

  low_txt <- tolower(raw_txt)
  verdict <- rep(NA_character_, n_row)
  rule    <- rep(NA_character_, n_row)

  # Order matters: check "not cost-effective" and "marginal" before "cost-effective"
  is_unc_txt <- grepl("uncertain|inconclusive|unknown|similar|mixed|indeterminate|insufficient", low_txt)
  is_not_txt <- grepl("not cost[- ]?effective|not ce|dominated|ineffective|unfavourable|unfavorable", low_txt)
  is_mar_txt <- grepl("marginal|borderline", low_txt)
  is_ce_txt  <- grepl("cost[- ]?effective|dominant|^ce\\z", low_txt, perl = TRUE) & !is_not_txt & !is_mar_txt & !is_unc_txt

  verdict[is_unc_txt] <- "Uncertain"
  rule[is_unc_txt]    <- paste0("text:", hit_col)

  verdict[is_not_txt & is.na(verdict)] <- "Not cost-effective"
  rule[is_not_txt & is.na(rule)]       <- paste0("text:", hit_col)

  verdict[is_mar_txt & is.na(verdict)] <- "Marginal cost-effective"
  rule[is_mar_txt & is.na(rule)]       <- paste0("text:", hit_col)

  verdict[is_ce_txt & is.na(verdict)]  <- "Cost-effective"
  rule[is_ce_txt & is.na(rule)]        <- paste0("text:", hit_col)

  # 2. Fallback to structured status / numeric ICER / CI
  need_fb <- is.na(verdict)
  if (any(need_fb)) {
    ce_stat <- tolower(trimws(dplyr::coalesce(get_safe_col_chr(df, "Cost_Effectiveness_Status", ""), "")))
    ce_val  <- get_safe_col_num(df, "Cost_Effectiveness_Value")
    ci_lo   <- get_safe_col_num(df, "CE_CI_Lower")
    ci_hi   <- get_safe_col_num(df, "CE_CI_Upper")
    ci_l_st <- tolower(trimws(dplyr::coalesce(get_safe_col_chr(df, "CE_CI_Lower_Status", ""), "")))
    ci_u_st <- tolower(trimws(dplyr::coalesce(get_safe_col_chr(df, "CE_CI_Upper_Status", ""), "")))

    has_mar_band <- !is.null(marginal_low_1L_num) && !is.null(marginal_high_1L_num)
    ci_straddle  <- isTRUE(use_ci_for_uncertain_1L_lgl) & (
      (ci_l_st == "dominant" & ci_u_st == "dominated") |
        (ci_l_st == "dominant" & !is.na(ci_hi) & ci_hi > wtp_threshold_1L_num) |
        (!is.na(ci_lo) & ci_lo <= wtp_threshold_1L_num & ci_u_st == "dominated") |
        (!is.na(ci_lo) & !is.na(ci_hi) & ci_lo <= wtp_threshold_1L_num & ci_hi > wtp_threshold_1L_num)
    )

    fb_idx <- which(need_fb)
    for (i in fb_idx) {
      st <- ce_stat[i]
      if (st == "dominant") {
        verdict[i] <- "Cost-effective";     rule[i] <- "status:Dominant"
      } else if (st == "dominated") {
        verdict[i] <- "Not cost-effective"; rule[i] <- "status:Dominated"
      } else if (st %in% c("similar", "unknown", "")) {
        verdict[i] <- "Uncertain";          rule[i] <- paste0("status:", ifelse(nzchar(st), st, "missing"))
      } else if (st == "numeric") {
        if (isTRUE(ci_straddle[i])) {
          verdict[i] <- "Uncertain"; rule[i] <- "numeric:CI_straddles_WTP"
        } else if (has_mar_band && !is.na(ce_val[i]) &&
                   ce_val[i] >= marginal_low_1L_num && ce_val[i] <= marginal_high_1L_num) {
          verdict[i] <- "Marginal cost-effective"; rule[i] <- "numeric:marginal_band"
        } else if (!is.na(ce_val[i]) && ce_val[i] <= wtp_threshold_1L_num) {
          verdict[i] <- "Cost-effective";          rule[i] <- "numeric:le_WTP"
        } else if (!is.na(ce_val[i]) && ce_val[i] > wtp_threshold_1L_num) {
          verdict[i] <- "Not cost-effective";      rule[i] <- "numeric:gt_WTP"
        } else {
          verdict[i] <- "Uncertain";               rule[i] <- "numeric:missing_value"
        }
      } else {
        verdict[i] <- "Uncertain"; rule[i] <- paste0("status_other:", st)
      }
    }
  }

  dplyr::tibble(
    Raw_CE_Source      = ifelse(nzchar(raw_txt), raw_txt, dplyr::coalesce(get_safe_col_chr(df, "Cost_Effectiveness_Status"), NA_character_)),
    Manuscript_Verdict = verdict,
    Rule_Used          = rule
  )
}

#' Extract `.src_row_ord` integer token from display `Sheet Row` labels like `"Row 36 (#95)"`
extract_src_ord_chr <- function(x) {
  x <- dplyr::coalesce(as.character(x), "")
  m <- regexpr("#[0-9]+", x)
  out <- rep(NA_character_, length(x))
  ok <- m > 0L
  out[ok] <- sub("^#", "", regmatches(x, m))
  out
}












