#' Add 3-tier record-set filter flags (All, Priority, and Primary 1-per-comparison)
#' @param tb Cohort tibble (before or during `transform_reviewer_base_tb()`).
#' @return `tb` with `In_Priority_Set_lgl`, `In_Primary_1perComp_lgl`,
#'   `Record_Tier_Key`, `Primary_View_Lbl`, and `Priority_View_Lbl`.
add_record_tier_flags_tb <- function(tb) {
  pid_chr   <- as.character(tb[["Paper_id"]])
  iv_key    <- tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(tb, "Final_Intervention"), "<NA>")))
  cp_key    <- tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(tb, "Final_Comparator"),   "<NA>")))
  hor_raw   <- get_safe_col_chr(tb, "Time_Horizon")
  hor_key   <- transform_horizon_safe_chr(hor_raw)
  persp_raw <- tolower(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(tb, "Perspective"), "")))
  out_raw   <- toupper(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(tb, "Outcome_Measure"), "")))
  stat_u    <- toupper(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(tb, "Statistic_Type"), "")))
  ee_raw    <- toupper(stringr::str_squish(dplyr::coalesce(get_safe_col_chr(tb, "EE_Type"), "")))
  ee_det    <- dplyr::coalesce(get_safe_col_chr(tb, "EE_Type_Detail"), "")
  txt_low   <- tolower(dplyr::coalesce(get_safe_col_chr(tb, "Final_Result_Text"), ""))
  ce_val    <- get_safe_col_num(tb, "Cost_Effectiveness_Value")

  is_not_rep <- ee_det == "Not_Reported" | (grepl("not\\s+reported", txt_low) & is.na(ce_val))
  is_inmb    <- stat_u %in% c("INMB", "NMB") | ee_det == "NB" | grepl("\\binmb\\b|\\bnmb\\b|net\\s+(monetary\\s+)?benefit", txt_low)
  is_roi     <- stat_u == "ROI" | ee_raw == "ROI" | grepl("\\broi\\b|return\\s+on\\s+investment", txt_low)
  is_cba_st  <- stat_u %in% c("BCR", "CBA") | ee_det == "CBA_Ratio" | grepl("\\bbcr\\b|benefit[- ]?cost\\s+ratio", txt_low)
  is_inmb_cba <- !is_not_rep & (is_inmb | is_roi | is_cba_st)
  is_icer    <- !is_not_rep & !is_inmb_cba & (
    stat_u == "ICER" | ee_det %in% c("CUA", "CEA", "ICER_Unk") |
      grepl("\\bicer\\b|per\\s+(qaly|daly)|\\bdominant\\b|\\bdominated\\b|cost[- ]?saving", txt_low)
  )

  # Harmonised EE class for hierarchy: CUA > CBA > ROI > CEA > Unlabelled > Not reported
  ee_class <- dplyr::case_when(
    is_not_rep                                        ~ "NOT_REPORTED",
    ee_raw == "CUA" | ee_det == "CUA"                 ~ "CUA",
    ee_raw == "CBA" | is_inmb | (is_cba_st & !is_roi) ~ "CBA",
    ee_raw == "ROI" | is_roi                          ~ "ROI",
    ee_raw == "CEA" | ee_det == "CEA"                 ~ "CEA",
    ee_det == "ICER_Unk"                              ~ "ICER_UNK",
    TRUE                                              ~ "OTHER"
  )

  # Ranking vectors (lower integer = higher priority)
  hor_yrs <- calculate_horizon_yrs_dbl(hor_raw)

  persp_rank <- dplyr::case_when(
    grepl("health\\s*care|health\\s*system|provider|nhs|medical", persp_raw) ~ 1L,
    grepl("payer|insurer|third[- ]?party|government|public", persp_raw)      ~ 2L,
    grepl("societal", persp_raw)                                             ~ 3L,
    nzchar(persp_raw) & persp_raw != "unspecified"                           ~ 4L,
    TRUE                                                                     ~ 5L
  )

  ee_rank <- match(ee_class, c("CUA", "CBA", "ROI", "CEA", "ICER_UNK", "OTHER", "NOT_REPORTED"), nomatch = 6L)

  out_rank <- dplyr::case_when(
    out_raw %in% c("QALY", "QALYS") | grepl("\\bqalys?\\b", txt_low) ~ 1L,
    out_raw %in% c("DALY", "DALYS") | grepl("\\bdalys?\\b", txt_low) ~ 2L,
    nzchar(out_raw) & !out_raw %in% c("NOT STATED", "NA", "—")       ~ 3L,
    TRUE                                                             ~ 4L
  )

  # Tier (ii) Priority set key: PaperID * Intervention * Comparator * Horizon * Perspective * EE Type * Outcome
  prio_ee_key <- ifelse(nzchar(ee_raw), ee_raw, ee_class)
  prio_key <- paste(pid_chr, iv_key, cp_key, hor_key, persp_raw, prio_ee_key, out_raw, sep = "||")
  comp_key <- paste(pid_chr, iv_key, cp_key, sep = "||")

  tmp_tb <- dplyr::tibble(
    .row_ord    = seq_len(nrow(tb)),
    .prio_key   = prio_key,
    .comp_key   = comp_key,
    .is_icer    = is_icer,
    .is_nb_cba  = is_inmb_cba,
    .is_not_rep = is_not_rep,
    .hor_yrs    = hor_yrs,
    .persp_rank = persp_rank,
    .ee_rank    = ee_rank,
    .out_rank   = out_rank
  ) |>
    dplyr::group_by(.data$.prio_key) |>
    dplyr::mutate(
      .has_icer_in_prio = any(.data$.is_icer),
      In_Priority_Set_lgl = !(.data$.is_nb_cba & .data$.has_icer_in_prio)
    ) |>
    dplyr::ungroup() |>
    dplyr::group_by(.data$.comp_key) |>
    dplyr::arrange(
      .data$.is_not_rep,            # Never let a 'Not reported' placeholder beat a real estimate
      dplyr::desc(.data$.hor_yrs),  # 1. Longest time horizon
      .data$.persp_rank,            # 2. Healthcare > Payer > Societal
      .data$.ee_rank,               # 3. CUA > CBA > ROI > CEA
      .data$.out_rank,              # 4. QALYs > DALYs > other outcomes
      dplyr::desc(.data$.is_icer),  # 5. Prefer ICER over INMB/CBA on exact ties
      .data$.row_ord,               # 6. Deterministic original-order tie-breaker
      .by_group = TRUE
    ) |>
    dplyr::mutate(In_Primary_1perComp_lgl = dplyr::row_number() == 1L) |>
    dplyr::ungroup() |>
    dplyr::arrange(.data$.row_ord)

  dplyr::mutate(
    tb,
    In_Priority_Set_lgl     = tmp_tb$In_Priority_Set_lgl,
    In_Primary_1perComp_lgl = tmp_tb$In_Primary_1perComp_lgl,
    Primary_View_Lbl        = ifelse(tmp_tb$In_Primary_1perComp_lgl, "Yes", "No"),
    Priority_View_Lbl       = ifelse(tmp_tb$In_Priority_Set_lgl,     "Yes", "No"),
    Record_Tier_Key         = paste(
      ifelse(tmp_tb$In_Primary_1perComp_lgl, "T1_PRIMARY",  ""),
      ifelse(tmp_tb$In_Priority_Set_lgl,     "T2_PRIORITY", ""),
      "T3_ALL"
    )
  )
}
