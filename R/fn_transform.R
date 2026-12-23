#' Transform arm label to canonical matching base (strips parenthetical notes)
#' @param x Character vector of intervention or comparator names.
#' @return Lowercase squished character vector.
#' @export
transform_arm_base_chr <- function(x) {
  z <- tolower(stringr::str_squish(dplyr::coalesce(as.character(x), "")))
  z <- gsub("\\s*\\([^)]*\\)", "", z)
  stringr::str_squish(z)
}

#' Classify Australian Intervention Descriptions Into Standardized Categories
#'
#' Maps Australian free-text intervention descriptions, Planning Framework
#' categories, and structured psychological therapy (SPT) codes onto
#' canonical intervention description codes via
#' [transform_to_normalized_inter_desc_code()].
#'
#' @param final_inter_chr Character vector of intervention description strings.
#' @param pf_cat_chr Character vector of Planning Framework category labels.
#' @param spt_code_chr Character vector of SPT subcategory codes.
#'
#' @return Character vector of normalized intervention description codes.
#' @export
transform_aus_inter_descriptions <- function(final_inter_chr, pf_cat_chr, spt_code_chr) {
  txt_low <- stringr::str_to_lower(stringr::str_squish(dplyr::coalesce(final_inter_chr, "")))
  pf_low  <- stringr::str_to_lower(stringr::str_squish(dplyr::coalesce(pf_cat_chr, "")))

  raw_code <- dplyr::case_when(
    stringr::str_detect(txt_low, "^stepped care\\b")                             ~ "Stepped care",
    stringr::str_detect(txt_low, "^multicomponent\\b")                           ~ "Multicomponent",
    stringr::str_detect(txt_low, "^support services?\\b")                        ~ "Support services",
    stringr::str_detect(txt_low, "^lifestyle therapy\\b|dietary")                ~ "Complementary/Lifestyle therapy",
    stringr::str_detect(txt_low, "parenting")                                    ~ "Parenting",
    stringr::str_detect(txt_low, "\\bpsychoeducation\\b")                        ~ "Psychoeducation",
    stringr::str_detect(txt_low, "^psychotherapy\\b|\\bcbt\\b|family therapy|trauma-focused|\\baft\\b|\\bfbt\\b") ~ "Psychotherapy",
    stringr::str_detect(txt_low, "^hype\\b")                                     ~ "Service model",
    !is.na(spt_code_chr) & nzchar(stringr::str_squish(spt_code_chr))             ~ "Psychotherapy",
    stringr::str_detect(pf_low, "lifestyle")                                     ~ "Complementary/Lifestyle therapy",
    TRUE                                                                         ~ NA_character_
  )

  transform_to_normalized_inter_desc_code(raw_code)
}

#' Transform raw cost-effectiveness text tokens into the 4 manuscript buckets
#' @description Maps free-text CE labels from a summary sheet into `"Cost-effective"`,
#'   `"Marginal cost-effective"`, `"Not cost-effective"`, or `"Uncertain"`.
#' @param x Character vector of raw CE text tokens.
#' @return Character vector of manuscript verdict bucket labels, with `NA_character_`
#'   for tokens that do not match any known pattern.
#' @export
transform_ce_token_bucket_chr <- function(x) {
  low <- tolower(trimws(sub("[:;,.\\s]+\\z", "", dplyr::coalesce(as.character(x), ""), perl = TRUE)))
  dplyr::case_when(
    grepl("uncertain|inconclusive|unknown|similar|indeterminate", low) ~ "Uncertain",
    grepl("not\\s+cost[- ]?effective|not\\s+ce|dominated|^no\\z", low, perl = TRUE) ~ "Not cost-effective",
    grepl("marginal|borderline", low)                                  ~ "Marginal cost-effective",
    grepl("cost[- ]?effective|^ce\\z|dominant|^yes\\z", low, perl = TRUE) ~ "Cost-effective",
    TRUE                                                               ~ NA_character_
  )
}

#' Transform messy line breaks and excess whitespace into readable single-line text
#' @param x Character vector.
#' @return Cleaned character vector (collapses category-header line breaks after `:` to `": "`).
#' @export
transform_clean_text_chr <- function(x) {
  z <- gsub(":[[:blank:]]*[\r\n]+[[:blank:]]*", ": ", as.character(x))
  z <- gsub("[\r\n]+", " | ", z)
  z <- stringr::str_squish(z)
  z[!nzchar(z)] <- NA_character_
  z
}

#' Transform intervention and comparator into one concise comparison label
#' @param interv_chr Intervention vector.
#' @param comp_chr Comparator vector.
#' @return Character vector formatted as `"Intervention vs. Comparator"`.
#' @export
transform_comparison_chr <- function(interv_chr, comp_chr) {
  iv <- dplyr::coalesce(transform_clean_text_chr(interv_chr), "Not stated")
  cp <- dplyr::coalesce(transform_clean_text_chr(comp_chr),   "Not stated")
  dplyr::case_when(
    iv != "Not stated" & cp != "Not stated" ~ paste0(iv, " vs. ", cp),
    iv != "Not stated"                      ~ iv,
    cp != "Not stated"                      ~ paste0("vs. ", cp),
    TRUE                                    ~ "Not stated"
  )
}

#' Parse Incremental Cost and Outcome Uncertainty Bounds From Text
#'
#' Extracts lower and upper confidence bounds and boundary direction statuses
#' for incremental costs and outcomes from free-text result columns, coalescing
#' into any pre-existing bound columns on `master_tb`.
#'
#' @param master_tb Master evaluation tibble.
#' @param cost_text_col_chr Optional column name containing cost-specific text;
#'   defaults to `"Final_Result_Text"` when `NULL`.
#' @param outcome_text_col_chr Optional column name containing outcome-specific
#'   text; defaults to `"Final_Result_Text"` when `NULL`.
#' @param cost_pattern_chr Regex pattern identifying cost-related phrases.
#' @param outcome_pattern_chr Regex pattern identifying outcome-related phrases.
#'
#' @return `master_tb` with populated `Cost_CI_*` and `Outcome_CI_*` columns.
#' @export
transform_cost_outcome_uncertainty_bounds <- function(
    master_tb,
    cost_text_col_chr    = NULL,
    outcome_text_col_chr = NULL,
    cost_pattern_chr     = "\\b(cost|costs|incremental\\s+cost|budget|expenditure)\\b",
    outcome_pattern_chr  = "\\b(qaly|qalys|daly|dalys|outcome|outcomes|utility|effectiveness|relapse|remission|mde|k10|psp|point|points)\\b"
) {
  n_rows <- nrow(master_tb)

  cost_src_chr <- if (!is.null(cost_text_col_chr) && cost_text_col_chr %in% names(master_tb)) {
    master_tb[[cost_text_col_chr]]
  } else if ("Final_Result_Text" %in% names(master_tb)) {
    master_tb$Final_Result_Text
  } else {
    rep(NA_character_, n_rows)
  }

  outcome_src_chr <- if (!is.null(outcome_text_col_chr) && outcome_text_col_chr %in% names(master_tb)) {
    master_tb[[outcome_text_col_chr]]
  } else if ("Final_Result_Text" %in% names(master_tb)) {
    master_tb$Final_Result_Text
  } else {
    rep(NA_character_, n_rows)
  }

  req_cost_match_lgl <- is.null(cost_text_col_chr) || !(cost_text_col_chr %in% names(master_tb))
  req_out_match_lgl  <- is.null(outcome_text_col_chr) || !(outcome_text_col_chr %in% names(master_tb))

  cost_ci_tb <- purrr::map_dfr(
    cost_src_chr,
    get_metric_uncertainty_bounds,
    metric_pattern_chr       = cost_pattern_chr,
    metric_role_chr          = "cost",
    require_metric_match_lgl = req_cost_match_lgl
  )

  outcome_ci_tb <- purrr::map_dfr(
    outcome_src_chr,
    get_metric_uncertainty_bounds,
    metric_pattern_chr       = outcome_pattern_chr,
    metric_role_chr          = "outcome",
    require_metric_match_lgl = req_out_match_lgl
  )

  master_tb %>%
    dplyr::mutate(
      Cost_CI_Lower = dplyr::coalesce(
        if ("Cost_CI_Lower" %in% names(.)) .data$Cost_CI_Lower else NA_real_,
        cost_ci_tb$CI_Lower
      ),
      Cost_CI_Upper = dplyr::coalesce(
        if ("Cost_CI_Upper" %in% names(.)) .data$Cost_CI_Upper else NA_real_,
        cost_ci_tb$CI_Upper
      ),
      Cost_CI_Lower_Status = dplyr::coalesce(
        transform_to_normalize_metric_boundary(
          if ("Cost_CI_Lower_Status" %in% names(.)) .data$Cost_CI_Lower_Status else NA_character_,
          "cost"
        ),
        cost_ci_tb$CI_Lower_Status
      ),
      Cost_CI_Upper_Status = dplyr::coalesce(
        transform_to_normalize_metric_boundary(
          if ("Cost_CI_Upper_Status" %in% names(.)) .data$Cost_CI_Upper_Status else NA_character_,
          "cost"
        ),
        cost_ci_tb$CI_Upper_Status
      ),
      Outcome_CI_Lower = dplyr::coalesce(
        if ("Outcome_CI_Lower" %in% names(.)) .data$Outcome_CI_Lower else NA_real_,
        outcome_ci_tb$CI_Lower
      ),
      Outcome_CI_Upper = dplyr::coalesce(
        if ("Outcome_CI_Upper" %in% names(.)) .data$Outcome_CI_Upper else NA_real_,
        outcome_ci_tb$CI_Upper
      ),
      Outcome_CI_Lower_Status = dplyr::coalesce(
        transform_to_normalize_metric_boundary(
          if ("Outcome_CI_Lower_Status" %in% names(.)) .data$Outcome_CI_Lower_Status else NA_character_,
          "outcome"
        ),
        outcome_ci_tb$CI_Lower_Status
      ),
      Outcome_CI_Upper_Status = dplyr::coalesce(
        transform_to_normalize_metric_boundary(
          if ("Outcome_CI_Upper_Status" %in% names(.)) .data$Outcome_CI_Upper_Status else NA_character_,
          "outcome"
        ),
        outcome_ci_tb$CI_Upper_Status
      )
    )
}

#' Sanitise result text for dominant vs dominated status scanning
#'
#' Strips non-status mentions (non-dominated, footnote markers, probability
#' statements) and normalises active-verb dominance phrasing to "dominant".
#'
#' @param text_chr Character vector of result text strings.
#' @return Lowercase squished character vector ready for status matching.
#' @export
transform_dom_status_scan_chr <- function(text_chr) {
  txt_low_chr <- tolower(dplyr::coalesce(as.character(text_chr), ""))
  act_pat_1L_chr <- paste0(
    "\\bdominated\\s+(?:both|all)(?:\\s+(?:other|competing|remaining))?\\s+",
    "(?:interventions?|arms?|comparators?|alternatives?|options?|treatments?|",
    "therap(?:y|ies)|strateg(?:y|ies)|groups?)\\b"
  )
  out_chr <- gsub("\\bnon[-\\s]+dominated\\b", " ", txt_low_chr, perl = TRUE)
  out_chr <- gsub("\\*\\s*dominated\\s+strateg(?:y|ies)\\b", " ", out_chr, perl = TRUE)
  out_chr <- gsub(
    "\\b\\d+(?:\\.\\d+)?\\s*%\\s*(?:chance|prob(?:ability)?(?:\\s+of\\s+(?:being|becoming))?)?\\s*(?:dominant|dominated)\\b",
    " ",
    out_chr,
    perl = TRUE
  )
  # Mask secondary dominant/dominated clauses after a leading SW saving-per-QALY/DALY figure
  sw_lead_pat_1L_chr <- paste0(
    "^([-+\u2212]?(?:aud\\$|a\\$|usd\\$|\\$)\\s*[0-9,]+(?:\\.[0-9]+)?",
    "\\s+sav(?:e|ed|ing)\\s+per\\s+(?:qaly|daly)\\s+(?:loss|lost)\\b).*\\z"
  )
  out_chr <- sub(sw_lead_pat_1L_chr, "\\1", out_chr, perl = TRUE)
  # Mask trailing "ICER (CEA): Dominant/Dominated" after a primary utility ICER currency result
  util_lead_pat_1L_chr <- paste0(
    "^((?:\\$|cost)\\s+per\\s+(?:qaly|daly|ly|life[- ]?year)\\s+(?:gained|averted)",
    "(?:\\s*\\([^)]*\\))?\\s*:\\s*[-+\u2212]?(?:aud\\$|a\\$|usd\\$|\\$)\\s*[0-9,]+(?:\\.[0-9]+)?)",
    "\\s+icer\\s*\\(cea\\)\\s*:\\s*(?:dominant|dominated).*\\z"
  )
  out_chr <- sub(util_lead_pat_1L_chr, "\\1", out_chr, perl = TRUE)
  # Mask "cost-saving per" only when preceded by an explicit currency figure (preserves AUS 538)
  out_chr <- gsub(
    "((?:aud\\$|a\\$|usd\\$|\\$)\\s*[0-9,]+(?:\\.[0-9]+)?[^.;\\n]{0,30}?)\\bcost[-\\s]+saving\\s+per\\b",
    "\\1 ",
    out_chr,
    perl = TRUE
  )
  out_chr <- gsub(act_pat_1L_chr, " dominant ", out_chr, perl = TRUE)
  stringr::str_squish(out_chr)
}

#' Transform internal EE_Type_Detail codes into plain reviewer labels
#' @param x Character vector of `EE_Type_Detail` values.
#' @return Plain-English label vector.
#' @export
transform_ee_label_chr <- function(x) {
  dplyr::case_when(
    x == "CUA"          ~ "QALY / DALY (CUA)",
    x == "CEA"          ~ "Clinical unit (CEA)",
    x == "NB"           ~ "Net Monetary Benefit",
    x == "CBA_Ratio"    ~ "ROI / Benefit-Cost Ratio",
    x == "ICER_Unk"     ~ "ICER (unit not stated)",
    x == "Not_Reported" ~ "Not reported text",
    is.na(x)            ~ "Not classified",
    TRUE                ~ as.character(x)
  )
}

#' Transform multi-block raw summary extracts into scannable plain text with block breaks
#' @param x Character vector of raw summary cell extracts.
#' @return Plain UTF-8 text preserving newlines between `---` blocks.
#' @export
transform_extract_text_chr <- function(x) {
  z <- as.character(x)
  z <- gsub("\r\n|\r", "\n", z)
  z <- gsub("\n*[[:blank:]]*-{3,}[[:blank:]]*\n*", "\n\n────────────\n\n", z)
  z <- gsub("[[:blank:]]+", " ", z)
  z <- gsub(" ?\n ?", "\n", z)
  z <- trimws(z)
  z[!nzchar(z)] <- NA_character_
  z
}

#' Transform monetary/numeric values to clean comma-formatted display text
#' @param x Numeric vector.
#' @return Character vector.
#' @export
transform_fmt_amt_chr <- function(x) {
  ifelse(
    is.na(x), "—",
    ifelse(
      abs(x) >= 100,
      formatC(x, format = "f", digits = 0L, big.mark = ","),
      formatC(x, format = "f", digits = 2L, big.mark = ",")
    )
  )
}

#' Transform a numeric vector to rounded character or dash when missing
#' @param x Numeric vector.
#' @param digits_1L_int Decimal places.
#' @return Character vector.
#' @export
transform_fmt_num_chr <- function(x, digits_1L_int = 3L) {
  ifelse(is.na(x), "—", formatC(x, format = "f", digits = digits_1L_int))
}

#' Normalise time-horizon strings for comparison-key matching
#' @param x_chr Character vector of time-horizon labels.
#' @return Character vector of canonicalised horizon keys (`"<NA>"` when missing).
#' @export
transform_horizon_key_chr <- function(x_chr) {
  out_chr <- tolower(as.character(x_chr))
  out_chr <- gsub("[-_/]+", " ", out_chr)
  out_chr <- stringr::str_squish(out_chr)
  out_chr <- gsub("\\blife\\s+time\\b", "lifetime", out_chr)
  out_chr <- gsub("\\b(?:mths?|mos?|months?)\\b", "month", out_chr)
  out_chr <- gsub("\\b(?:yrs?|years?)\\b", "year", out_chr)
  out_chr <- gsub("\\b(?:wks?|weeks?)\\b", "week", out_chr)
  out_chr <- gsub("\\bdays?\\b", "day", out_chr)
  dplyr::coalesce(dplyr::na_if(out_chr, ""), "<NA>")
}

#' Transform time-horizon text into a normalised comparison key
#' @param x Character vector of time horizons.
#' @return Normalised key vector.
#' @export
transform_horizon_safe_chr <- function(x) {
  if (exists("transform_horizon_key_chr", mode = "function")) {
    return(transform_horizon_key_chr(x))
  }
  z <- tolower(stringr::str_squish(dplyr::coalesce(as.character(x), "<NA>")))
  z <- gsub("-", " ", z, fixed = TRUE)
  z <- gsub("\\bmonths\\b", "month", z)
  z <- gsub("\\byears\\b", "year", z)
  z <- gsub("\\bweeks\\b", "week", z)
  z
}

#' Transform raw intervention labels into standardised manuscript categories
#' @description Collapses internal whitespace, standardises known case variants
#'   (`"Support services"`, `"Collaborative care"`), and optionally applies a
#'   case-insensitive rename map.
#' @param x Character vector of raw intervention labels.
#' @param rename_chr Optional named character vector mapping raw intervention labels
#'   (matched case-insensitively) to preferred display labels.
#' @return Character vector of standardised intervention labels (`"Not stated"` for
#'   blank or missing inputs).
#' @export
transform_interv_lbl_chr <- function(x, rename_chr = NULL) {
  out <- trimws(gsub("\\s+", " ", dplyr::coalesce(as.character(x), "")))
  out[!nzchar(out)] <- "Not stated"
  low <- tolower(out)
  out[low == "support services"]   <- "Support services"
  out[low == "collaborative care"] <- "Collaborative care"
  if (!is.null(rename_chr) && length(rename_chr) > 0L && !is.null(names(rename_chr))) {
    rn_low <- tolower(trimws(names(rename_chr)))
    idx    <- match(tolower(out), rn_low)
    hit    <- !is.na(idx)
    out[hit] <- unname(rename_chr[idx[hit]])
  }
  out
}

#' Parse Cost-Effectiveness Uncertainty Bounds From `Final_Result_Text`
#'
#' Populates missing `CE_CI_Lower`, `CE_CI_Upper`, `CE_CI_Lower_Status`, and
#' `CE_CI_Upper_Status` columns on `master_tb` by parsing `Final_Result_Text`
#' via [get_uncertainty_bounds_from_text()].
#'
#' @param master_tb Master evaluation tibble containing `Final_Result_Text`.
#'
#' @return `master_tb` with populated `CE_CI_*` columns.
#' @export
transform_master_uncertainty_bounds <- function(master_tb) {
  work_tb <- master_tb
  for (col_nm in c("CE_CI_Lower", "CE_CI_Upper")) {
    if (!col_nm %in% names(work_tb)) work_tb[[col_nm]] <- NA_real_
  }
  for (col_nm in c("CE_CI_Lower_Status", "CE_CI_Upper_Status")) {
    if (!col_nm %in% names(work_tb)) work_tb[[col_nm]] <- NA_character_
  }

  parsed_ci_tb <- purrr::map_dfr(
    work_tb$Final_Result_Text,
    get_uncertainty_bounds_from_text
  )

  work_tb %>%
    dplyr::mutate(
      CE_CI_Lower        = dplyr::coalesce(.data$CE_CI_Lower, parsed_ci_tb$CI_Lower),
      CE_CI_Upper        = dplyr::coalesce(.data$CE_CI_Upper, parsed_ci_tb$CI_Upper),
      CE_CI_Lower_Status = dplyr::coalesce(.data$CE_CI_Lower_Status, parsed_ci_tb$CI_Lower_Status),
      CE_CI_Upper_Status = dplyr::coalesce(.data$CE_CI_Upper_Status, parsed_ci_tb$CI_Upper_Status)
    )
}

#' Enrich Master Evaluations With Extended Cost, Outcome, and CE Bounds
#'
#' Matches `master_tb` rows against parsed extended cost, outcome, and
#' cost-effectiveness records via [make_match_to_ext_bounds()], applies
#' target-currency and point-in-CI bracket guards, and records full field-level
#' provenance (`Master_Original` vs. `Extended_Backfill`).
#'
#' @param master_tb Master evaluation tibble.
#' @param ext_cost_outcome_tb Parsed extended metric tibble containing
#'   `Metric_Type`.
#' @param backfill_point_estimates_lgl Logical scalar; if `TRUE`, backfills
#'   missing target-currency point estimates from matched extended rows.
#' @param cost_priority_chr Cost selection priority passed to
#'   [make_match_to_ext_bounds()].
#' @param tie_policy_chr Tie resolution policy passed to
#'   [make_match_to_ext_bounds()].
#' @param target_currency_chr Canonical target currency code (default `"AUD"`).
#' @param roles_chr Subset of metric roles (`"outcome"`, `"cost"`, `"ce"`) to
#'   match.
#' @param ontology_ls Optional domain ontology list passed to
#'   [make_match_to_ext_bounds()].
#'
#' @return Enriched master evaluation tibble with matched values, CIs,
#'   confidence labels, and provenance columns.
#' @export
transform_master_with_ext_cost_outcome_ci <- function(
    master_tb,
    ext_cost_outcome_tb,
    backfill_point_estimates_lgl = TRUE,
    cost_priority_chr            = c("total_first", "healthcare_first", "any"),
    tie_policy_chr               = c("flag_and_leave_na", "flag_and_take_first"),
    target_currency_chr          = "AUD",
    roles_chr                    = c("outcome", "cost", "ce"),
    ontology_ls                  = NULL
) {
  cost_priority_chr <- match.arg(cost_priority_chr)
  tie_policy_chr    <- match.arg(tie_policy_chr)
  roles_chr         <- match.arg(roles_chr, c("outcome", "cost", "ce"), several.ok = TRUE)

  work_tb <- master_tb %>%
    dplyr::mutate(.master_row_id = dplyr::row_number())

  req_num_cols <- c(
    "Incremental_Cost", "Incremental_Outcome", "Cost_Effectiveness_Value",
    "Cost_CI_Lower", "Cost_CI_Upper",
    "Outcome_CI_Lower", "Outcome_CI_Upper",
    "CE_CI_Lower", "CE_CI_Upper"
  )
  req_chr_cols <- c(
    "Cost_Effectiveness_Status",
    "Cost_CI_Lower_Status", "Cost_CI_Upper_Status",
    "Outcome_CI_Lower_Status", "Outcome_CI_Upper_Status",
    "CE_CI_Lower_Status", "CE_CI_Upper_Status"
  )
  for (col_nm in req_num_cols) {
    if (!col_nm %in% names(work_tb)) work_tb[[col_nm]] <- NA_real_
  }
  for (col_nm in req_chr_cols) {
    if (!col_nm %in% names(work_tb)) work_tb[[col_nm]] <- NA_character_
  }

  has_ext   <- !is.null(ext_cost_outcome_tb) && nrow(ext_cost_outcome_tb) > 0L && "Metric_Type" %in% names(ext_cost_outcome_tb)
  empty_ext <- tibble::tibble(Paper_id = character())

  out_sub <- if ("outcome" %in% roles_chr && has_ext) {
    dplyr::filter(ext_cost_outcome_tb, .data$Metric_Type == "Incremental_Outcome")
  } else {
    empty_ext
  }
  out_m <- make_match_to_ext_bounds(
    m_tb              = work_tb,
    ext_sub_tb        = out_sub,
    metric_role_chr   = "outcome",
    cost_priority_chr = cost_priority_chr,
    tie_policy_chr    = tie_policy_chr,
    ontology_ls       = ontology_ls
  )

  work_for_cost_tb <- work_tb %>%
    dplyr::mutate(
      Incremental_Outcome = dplyr::coalesce(
        suppressWarnings(as.numeric(.data$Incremental_Outcome)),
        out_m$Matched_Ext_Point_Estimate
      ),
      Target_Ext_Intervention = out_m$Matched_Ext_Intervention
    )

  cost_sub <- if ("cost" %in% roles_chr && has_ext) {
    dplyr::filter(ext_cost_outcome_tb, .data$Metric_Type == "Incremental_Cost")
  } else {
    empty_ext
  }
  cost_m <- make_match_to_ext_bounds(
    m_tb              = work_for_cost_tb,
    ext_sub_tb        = cost_sub,
    metric_role_chr   = "cost",
    cost_priority_chr = cost_priority_chr,
    tie_policy_chr    = tie_policy_chr,
    ontology_ls       = ontology_ls
  )

  work_for_ce_tb <- work_for_cost_tb %>%
    dplyr::mutate(
      Incremental_Cost = dplyr::coalesce(
        suppressWarnings(as.numeric(.data$Incremental_Cost)),
        cost_m$Matched_Ext_Point_Estimate
      ),
      Target_Ext_Intervention = dplyr::coalesce(
        out_m$Matched_Ext_Intervention,
        cost_m$Matched_Ext_Intervention
      )
    )

  ce_sub <- if ("ce" %in% roles_chr && has_ext) {
    dplyr::filter(ext_cost_outcome_tb, .data$Metric_Type == "Cost_Effectiveness")
  } else {
    empty_ext
  }
  ce_m <- make_match_to_ext_bounds(
    m_tb              = work_for_ce_tb,
    ext_sub_tb        = ce_sub,
    metric_role_chr   = "ce",
    cost_priority_chr = cost_priority_chr,
    tie_policy_chr    = tie_policy_chr,
    ontology_ls       = ontology_ls
  )

  orig_cost_num <- suppressWarnings(as.numeric(work_tb$Incremental_Cost))
  orig_out_num  <- suppressWarnings(as.numeric(work_tb$Incremental_Outcome))
  orig_ce_num   <- suppressWarnings(as.numeric(work_tb$Cost_Effectiveness_Value))

  cost_non_target_lgl <- dplyr::coalesce(cost_m$Matched_Ext_Source, "Extended") == "Extended" &
    validate_non_target_currency(cost_m$Matched_Ext_Currency, target_currency_chr = target_currency_chr)

  ce_is_dimless_lgl <- stringr::str_detect(
    stringr::str_to_lower(dplyr::coalesce(ce_m$Matched_Ext_Line, "")),
    "\\b(?:roi|bcr)\\b|return\\s+on\\s+investment|benefit[-\\s]?cost\\s+ratio"
  )
  ce_non_target_lgl <- dplyr::coalesce(ce_m$Matched_Ext_Source, "Extended") == "Extended" &
    !ce_is_dimless_lgl &
    validate_non_target_currency(ce_m$Matched_Ext_Currency, target_currency_chr = target_currency_chr)

  allow_cost_pt_bf <- backfill_point_estimates_lgl & !cost_non_target_lgl & !is.na(cost_m$Matched_Ext_Point_Estimate)
  allow_out_pt_bf  <- backfill_point_estimates_lgl & !is.na(out_m$Matched_Ext_Point_Estimate)
  orig_ce_st_chr <- dplyr::coalesce(as.character(work_tb$Cost_Effectiveness_Status), "")
  ce_ext_is_nr_lgl <- stringr::str_detect(
    stringr::str_to_lower(stringr::str_squish(dplyr::coalesce(ce_m$Matched_Ext_Line, ""))),
    "^(?:(?:icer|icur|bcr|roi|inmb|nmb)\\s*[:=\\-\u2013\u2014]?\\s*)?(?:nr|not\\s+reported|n\\.?/?a\\.?)(?![a-z])"
  )
  allow_ce_pt_bf <- backfill_point_estimates_lgl & !ce_non_target_lgl &
    !(orig_ce_st_chr %in% c("Dominant", "Dominated", "Similar")) &
    !ce_ext_is_nr_lgl &
    !is.na(ce_m$Matched_Ext_Point_Estimate)

  final_cost_pt <- dplyr::if_else(!is.na(orig_cost_num), orig_cost_num, dplyr::if_else(allow_cost_pt_bf, cost_m$Matched_Ext_Point_Estimate, NA_real_))
  final_out_pt  <- dplyr::if_else(!is.na(orig_out_num),  orig_out_num,  dplyr::if_else(allow_out_pt_bf,  out_m$Matched_Ext_Point_Estimate,  NA_real_))

  allow_cost_ci_bf <- !cost_non_target_lgl &
    (!is.na(cost_m$Matched_CI_Lower_Status) | !is.na(cost_m$Matched_CI_Upper_Status)) &
    validate_point_in_ci_lgl(
      pt_num = final_cost_pt,
      lo_num = cost_m$Matched_CI_Lower,
      hi_num = cost_m$Matched_CI_Upper,
      lo_st  = cost_m$Matched_CI_Lower_Status,
      hi_st  = cost_m$Matched_CI_Upper_Status
    )

  allow_out_ci_bf <- (!is.na(out_m$Matched_CI_Lower_Status) | !is.na(out_m$Matched_CI_Upper_Status)) &
    validate_point_in_ci_lgl(
      pt_num = final_out_pt,
      lo_num = out_m$Matched_CI_Lower,
      hi_num = out_m$Matched_CI_Upper,
      lo_st  = out_m$Matched_CI_Lower_Status,
      hi_st  = out_m$Matched_CI_Upper_Status
    )

  orig_ce_stat_chr <- if ("Statistic_Type" %in% names(work_tb)) {
    stringr::str_to_upper(stringr::str_trim(
      dplyr::coalesce(as.character(work_tb$Statistic_Type), "")
    ))
  } else {
    rep("", nrow(work_tb))
  }
  ce_line_low <- stringr::str_to_lower(dplyr::coalesce(ce_m$Matched_Ext_Line, ""))
  ce_qual_ci_nr_lgl <- orig_ce_st_chr %in% c("Dominant", "Dominated", "Similar") &
    stringr::str_detect(
      ce_line_low,
      "\\b(?:dominant|dominated|similar)\\s*\\(\\s*(?:95\\s*%?\\s*)?(?:ci|ui|cri)\\s*(?:[:\\-]\\s*)?(?:not\\s+reported|nr|n\\.?/?a\\.?)\\s*\\)"
    )
  ce_stat_mismatch_lgl <- orig_ce_stat_chr == "ICER" &
    stringr::str_detect(ce_line_low, "\\b(?:i?nmb|net\\s+monetary\\s+benefit)\\b") &
    !stringr::str_detect(ce_line_low, "\\bicer\\b")

  allow_ce_ci_bf <- (!is.na(ce_m$Matched_CI_Lower_Status) |
                       !is.na(ce_m$Matched_CI_Upper_Status)) &
    !(is.na(orig_ce_num) & ce_non_target_lgl) &
    !ce_qual_ci_nr_lgl &
    !ce_stat_mismatch_lgl

  out_tb <- work_tb %>%
    dplyr::mutate(
      Cost_Point_Source = dplyr::case_when(
        !is.na(orig_cost_num) ~ "Master_Original",
        allow_cost_pt_bf      ~ "Extended_Backfill",
        TRUE                  ~ NA_character_
      ),
      Outcome_Point_Source = dplyr::case_when(
        !is.na(orig_out_num) ~ "Master_Original",
        allow_out_pt_bf      ~ "Extended_Backfill",
        TRUE                 ~ NA_character_
      ),
      CE_Point_Source = dplyr::case_when(
        !is.na(orig_ce_num) | dplyr::coalesce(.data$Cost_Effectiveness_Status, "") %in% c("Dominant", "Dominated", "Similar") ~ "Master_Original",
        allow_ce_pt_bf | (backfill_point_estimates_lgl & dplyr::coalesce(ce_m$Matched_Ext_Point_Status, "") %in% c("Dominant", "Dominated", "Similar")) ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      Cost_CI_Source = dplyr::case_when(
        !is.na(.data$Cost_CI_Lower_Status) | !is.na(.data$Cost_CI_Upper_Status) ~ "Master_Original",
        allow_cost_ci_bf ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      Outcome_CI_Source = dplyr::case_when(
        !is.na(.data$Outcome_CI_Lower_Status) | !is.na(.data$Outcome_CI_Upper_Status) ~ "Master_Original",
        allow_out_ci_bf ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),
      CE_CI_Source = dplyr::case_when(
        !is.na(.data$CE_CI_Lower_Status) | !is.na(.data$CE_CI_Upper_Status) ~ "Master_Original",
        allow_ce_ci_bf & dplyr::coalesce(ce_m$Matched_Ext_Source, "Extended") == "Summary" ~ "Summary_Backfill",
        allow_ce_ci_bf ~ "Extended_Backfill",
        TRUE ~ NA_character_
      ),

      Master_Orig_Cost    = orig_cost_num,
      Ext_Matched_Cost    = cost_m$Matched_Ext_Point_Estimate,
      Master_Orig_Outcome = orig_out_num,
      Ext_Matched_Outcome = out_m$Matched_Ext_Point_Estimate,
      Master_Orig_CE      = orig_ce_num,
      Ext_Matched_CE      = ce_m$Matched_Ext_Point_Estimate,

      Incremental_Cost         = final_cost_pt,
      Incremental_Outcome      = final_out_pt,
      Cost_Effectiveness_Value = dplyr::if_else(!is.na(orig_ce_num), orig_ce_num, dplyr::if_else(allow_ce_pt_bf, ce_m$Matched_Ext_Point_Estimate, NA_real_)),
      Cost_Effectiveness_Status = dplyr::coalesce(
        .data$Cost_Effectiveness_Status,
        dplyr::if_else(
          backfill_point_estimates_lgl & dplyr::coalesce(ce_m$Matched_Ext_Point_Status, "") %in% c("Dominant", "Dominated", "Similar"),
          ce_m$Matched_Ext_Point_Status,
          NA_character_
        )
      ),

      Cost_CI_Lower        = dplyr::coalesce(.data$Cost_CI_Lower,        dplyr::if_else(allow_cost_ci_bf, cost_m$Matched_CI_Lower, NA_real_)),
      Cost_CI_Upper        = dplyr::coalesce(.data$Cost_CI_Upper,        dplyr::if_else(allow_cost_ci_bf, cost_m$Matched_CI_Upper, NA_real_)),
      Cost_CI_Lower_Status = dplyr::coalesce(.data$Cost_CI_Lower_Status, dplyr::if_else(allow_cost_ci_bf, cost_m$Matched_CI_Lower_Status, NA_character_)),
      Cost_CI_Upper_Status = dplyr::coalesce(.data$Cost_CI_Upper_Status, dplyr::if_else(allow_cost_ci_bf, cost_m$Matched_CI_Upper_Status, NA_character_)),

      Outcome_CI_Lower        = dplyr::coalesce(.data$Outcome_CI_Lower,        dplyr::if_else(allow_out_ci_bf, out_m$Matched_CI_Lower, NA_real_)),
      Outcome_CI_Upper        = dplyr::coalesce(.data$Outcome_CI_Upper,        dplyr::if_else(allow_out_ci_bf, out_m$Matched_CI_Upper, NA_real_)),
      Outcome_CI_Lower_Status = dplyr::coalesce(.data$Outcome_CI_Lower_Status, dplyr::if_else(allow_out_ci_bf, out_m$Matched_CI_Lower_Status, NA_character_)),
      Outcome_CI_Upper_Status = dplyr::coalesce(.data$Outcome_CI_Upper_Status, dplyr::if_else(allow_out_ci_bf, out_m$Matched_CI_Upper_Status, NA_character_)),

      CE_CI_Lower        = dplyr::coalesce(.data$CE_CI_Lower,        dplyr::if_else(allow_ce_ci_bf, ce_m$Matched_CI_Lower, NA_real_)),
      CE_CI_Upper        = dplyr::coalesce(.data$CE_CI_Upper,        dplyr::if_else(allow_ce_ci_bf, ce_m$Matched_CI_Upper, NA_real_)),
      CE_CI_Lower_Status = dplyr::coalesce(.data$CE_CI_Lower_Status, dplyr::if_else(allow_ce_ci_bf, ce_m$Matched_CI_Lower_Status, NA_character_)),
      CE_CI_Upper_Status = dplyr::coalesce(.data$CE_CI_Upper_Status, dplyr::if_else(allow_ce_ci_bf, ce_m$Matched_CI_Upper_Status, NA_character_)),

      Cost_Match_Confidence    = cost_m$Match_Confidence,
      Outcome_Match_Confidence = out_m$Match_Confidence,
      CE_Match_Confidence      = ce_m$Match_Confidence,
      Matched_Cost_Ext_Text    = cost_m$Matched_Ext_Line,
      Matched_Outcome_Ext_Text = out_m$Matched_Ext_Line,
      Matched_CE_Ext_Text      = ce_m$Matched_Ext_Line
    ) %>%
    dplyr::select(-".master_row_id")

  stopifnot(nrow(out_tb) == nrow(master_tb))
  out_tb
}

#' Transform outcome measure and statistic into one concise reviewer label
#' @param outcome_chr Outcome measure vector.
#' @param stat_chr Statistic type vector.
#' @param ee_raw_chr Raw `EE_Type_Detail` vector.
#' @return Plain-English outcome/metric label vector.
#' @export
transform_outcome_metric_chr <- function(outcome_chr, stat_chr, ee_raw_chr) {
  om <- dplyr::coalesce(transform_clean_text_chr(outcome_chr), "")
  st <- dplyr::coalesce(transform_clean_text_chr(stat_chr), "")
  dplyr::case_when(
    nzchar(om) & nzchar(st)      ~ paste0(om, " (", st, ")"),
    nzchar(st)                   ~ st,
    nzchar(om)                   ~ om,
    ee_raw_chr == "Not_Reported" ~ "Not reported",
    TRUE                         ~ "Unit not stated"
  )
}

#' Transform tagged cohort tibble into a unified 1:1 reviewer base tibble
#' @param tagged_tb Classified cohort tibble (strict 1:1 row mapping preserved).
#' @param src_ctx_tb Output from `get_source_context_tb()`.
#' @param author_year_tb Output from `get_study_author_year_tb()`.
#' @param conv_ls Output from `make_currency_conv_ls()`.
#' @param gt_high_not_ce_1L_lgl Logical; score point estimates above `t_high_1L` as `Not CE`.
#' @param t_low_1L Lower WTP threshold.
#' @param t_high_1L Upper WTP threshold.
#' @param prob_cut_1L Minimum CE probability cut-off.
#' @param currency_sym_1L_chr Currency prefix for plain-English explanations.
#' @param roi_judgement_lbl_1L_chr Verdict string for ROI/BCR > 1 without uncertainty bounds.
#' @param verdict_short_map_chr Optional named regex-to-label map for short verdict badges.
#' @param persp_priority_chr Perspective priority sequence.
#' @param exclude_arm_fn Predicate function for out-of-scope interventions (`NULL` to disable).
#' @param exclude_reason_1L_chr Audit label for rows excluded by `exclude_arm_fn`.
#' @param prio_tb Optional priority-perspective subset tibble (e.g., jurisdiction-specific subset).
#' @return Standardized reviewer base tibble with exact same row count as `tagged_tb`.
#' @export
transform_reviewer_base_tb <- function(tagged_tb,
                                       src_ctx_tb,
                                       author_year_tb,
                                       conv_ls,
                                       gt_high_not_ce_1L_lgl    = FALSE,
                                       t_low_1L                 = 64000,
                                       t_high_1L                = 96000,
                                       prob_cut_1L              = 0.60,
                                       currency_sym_1L_chr      = paste0("A", intToUtf8(36L)),
                                       roi_judgement_lbl_1L_chr = "ROI > 1 (Judgement call)",
                                       verdict_short_map_chr    = c(
                                         "read paper and make judgement call" = "ROI > 1 (Judgement call)"
                                       ),
                                       persp_priority_chr       = c("Societal", "Healthcare", "Payer"),
                                       exclude_arm_fn           = calculate_med_only_arm_lgl,
                                       exclude_reason_1L_chr    = "Excluded: medication-only intervention (out of scope)",
                                       prio_tb                  = NULL) {
  tiered_tb <- if ("In_Interv_1perInt_lgl" %in% names(tagged_tb)) {
    tagged_tb
  } else {
    add_record_tier_flags_tb(
      tagged_tb,
      persp_priority_chr    = persp_priority_chr,
      exclude_arm_fn        = exclude_arm_fn,
      exclude_reason_1L_chr = exclude_reason_1L_chr
    )
  }

  qa_tb <- add_official_ce_qa_tb(
    tiered_tb,
    gt_high_not_ce_1L_lgl    = gt_high_not_ce_1L_lgl,
    t_low_1L                 = t_low_1L,
    t_high_1L                = t_high_1L,
    prob_cut_1L              = prob_cut_1L,
    currency_sym_1L_chr      = currency_sym_1L_chr,
    roi_judgement_lbl_1L_chr = roi_judgement_lbl_1L_chr
  )

  # Optional priority-perspective subset flag (e.g., AUS priority perspectives)
  in_prio_sub_lgl <- rep(NA, nrow(qa_tb))
  if (!is.null(prio_tb) && is.data.frame(prio_tb) && nrow(prio_tb) > 0L) {
    k_all <- transform_row_key_tb(qa_tb)
    k_sub <- transform_row_key_tb(prio_tb)
    sub_keys <- paste0(k_sub[[".k"]], "||", k_sub[[".kd"]])
    all_keys <- paste0(k_all[[".k"]], "||", k_all[[".kd"]])
    in_prio_sub_lgl <- all_keys %in% sub_keys
  }

  # Map row-level sheet check status per (Study_ID, Summary_Row)
  sheet_chk_tb <- if (!is.null(conv_ls[["row_tb"]]) && nrow(conv_ls[["row_tb"]]) > 0L) {
    conv_ls[["row_tb"]] |>
      dplyr::group_by(.data[["Study ID"]], .data[["Sheet Row"]]) |>
      dplyr::summarise(Sheet_Check = dplyr::first(.data[["Priority"]]), .groups = "drop") |>
      dplyr::rename(Study_ID = "Study ID", Summary_Row_Lbl = "Sheet Row")
  } else {
    dplyr::tibble(Study_ID = character(0), Summary_Row_Lbl = character(0), Sheet_Check = character(0))
  }

  sr_chr <- as.character(qa_tb[[".summary_row_id"]])
  ro_chr <- get_safe_col_chr(qa_tb, ".src_row_ord")

  out_tb <- dplyr::tibble(
    Study_ID                = as.character(qa_tb[["Paper_id"]]),
    Summary_Row_ID          = sr_chr,
    Summary_Row_Lbl         = paste0("Row ", sr_chr),
    Sheet_Row               = ifelse(!is.na(ro_chr) & nzchar(ro_chr), paste0("Row ", sr_chr, " (#", ro_chr, ")"), paste0("Row ", sr_chr)),
    Intervention            = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Final_Intervention")), "Not stated"),
    Comparator              = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Final_Comparator")),   "Not stated"),
    Comparison              = transform_comparison_chr(get_safe_col_chr(qa_tb, "Final_Intervention"), get_safe_col_chr(qa_tb, "Final_Comparator")),
    Perspective             = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Perspective")),  "Unspecified"),
    Time_Horizon            = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Time_Horizon")), "Not stated"),
    EE_Type                 = transform_ee_label_chr(get_safe_col_chr(qa_tb, "EE_Type_Detail")),
    Outcome_Metric          = transform_outcome_metric_chr(
      get_safe_col_chr(qa_tb, "Outcome_Measure"),
      get_safe_col_chr(qa_tb, "Statistic_Type"),
      get_safe_col_chr(qa_tb, "EE_Type_Detail")
    ),
    Extracted_Result        = dplyr::coalesce(transform_clean_text_chr(get_safe_col_chr(qa_tb, "Final_Result_Text")), "(blank)"),
    Reviewer_Verdict        = transform_verdict_label_chr(get_safe_col_chr(qa_tb, "CE_Code_Reviewer"), short_lgl = FALSE, verdict_short_map_chr = verdict_short_map_chr),
    Auto_Verdict            = transform_verdict_label_chr(qa_tb[["CE_Algo_Fixed"]], short_lgl = TRUE,  verdict_short_map_chr = verdict_short_map_chr),
    Review_Status           = qa_tb[["CE_Review_Status"]],
    Why_Flagged             = qa_tb[["CE_Why_Flagged"]],
    Range_In_CI_lgl         = qa_tb[["Range_In_CI_lgl"]],
    Prob_Missed_lgl         = qa_tb[["Prob_Missed_lgl"]],
    Is_Excluded_Interv_lgl  = qa_tb[["Is_Excluded_Interv_lgl"]],
    In_Interv_1perInt_lgl   = qa_tb[["In_Interv_1perInt_lgl"]],
    In_Primary_1perComp_lgl = qa_tb[["In_Primary_1perComp_lgl"]],
    In_Priority_Set_lgl     = qa_tb[["In_Priority_Set_lgl"]],
    N_Dropped_Tier0_int     = qa_tb[["N_Dropped_Tier0_int"]],
    N_Dropped_Tier1_int     = qa_tb[["N_Dropped_Tier1_int"]],
    N_Dropped_Tier2_int     = qa_tb[["N_Dropped_Tier2_int"]],
    Drop_Reason_Tier0       = qa_tb[["Drop_Reason_Tier0"]],
    Interv_View_Lbl         = qa_tb[["Interv_View_Lbl"]],
    Primary_View_Lbl        = qa_tb[["Primary_View_Lbl"]],
    Priority_View_Lbl       = qa_tb[["Priority_View_Lbl"]],
    Record_Tier_Key         = qa_tb[["Record_Tier_Key"]],
    In_Prio_Subset_Lbl      = ifelse(is.na(in_prio_sub_lgl), NA_character_, ifelse(in_prio_sub_lgl, "Yes", "No"))
  ) |>
    dplyr::left_join(dplyr::select(author_year_tb, "Study_ID", "Author_Year"), by = "Study_ID") |>
    dplyr::left_join(
      dplyr::select(src_ctx_tb, Study_ID = "Paper_id", Summary_Row_ID = ".summary_row_id", "Source_Extract"),
      by = c("Study_ID", "Summary_Row_ID")
    ) |>
    dplyr::left_join(sheet_chk_tb, by = c("Study_ID", "Summary_Row_Lbl")) |>
    dplyr::mutate(
      Author_Year    = dplyr::coalesce(.data[["Author_Year"]], paste0("Study ", .data[["Study_ID"]])),
      Source_Extract = dplyr::coalesce(.data[["Source_Extract"]], "—"),
      Sheet_Check    = dplyr::coalesce(.data[["Sheet_Check"]], "OK")
    )

  stopifnot(nrow(out_tb) == nrow(tagged_tb))
  out_tb
}

#' Normalize Multi-Line or Numbered Reviewer Cost-Effectiveness Labels
#'
#' Parses raw reviewer CE judgment strings-including multi-arm `(1) ... (2) ...`
#' annotations-into canonical labels (`"CE"`, `"Marginally CE"`, `"Not CE"`,
#' `"Uncertain"`).
#'
#' @param ce_code_raw_chr Character vector of raw reviewer CE codes.
#' @param item_nbr_int Optional integer vector of item numbers used to select
#'   the matching numbered line when present.
#'
#' @return Character vector of canonical reviewer CE labels.
#' @export
transform_reviewer_ce <- function(ce_code_raw_chr, item_nbr_int = NA_integer_) {
  purrr::map2_chr(ce_code_raw_chr, item_nbr_int, function(raw_1L, idx_1L) {
    txt <- dplyr::coalesce(as.character(raw_1L), "")
    lines_chr <- stringr::str_squish(unlist(stringr::str_split(txt, "[\\r\\n]+")))
    lines_chr <- lines_chr[nzchar(lines_chr)]
    if (length(lines_chr) == 0L) return(NA_character_)

    if (any(stringr::str_detect(lines_chr, "^\\(\\d+\\)"))) {
      nums_int <- suppressWarnings(as.integer(stringr::str_match(lines_chr, "^\\((\\d+)\\)")[, 2L]))
      vals_chr <- vapply(
        stringr::str_remove(lines_chr, "^\\(\\d+\\)\\s*"),
        transform_single_reviewer_ce_chr,
        character(1L)
      )
      if (!is.na(idx_1L) && idx_1L %in% nums_int) {
        hit <- vals_chr[match(idx_1L, nums_int)]
        if (!is.na(hit)) return(hit)
      }
      uniq_vals <- unique(stats::na.omit(vals_chr))
      if (length(uniq_vals) == 1L) return(uniq_vals[1L])
      return("Uncertain")
    }

    transform_single_reviewer_ce_chr(paste(lines_chr, collapse = " "))
  })
}

#' Transform a tibble by attaching compact duplicate-safe row keys
#' @param tb Classified cohort tibble.
#' @return Tibble with `.k` and `.kd` columns.
#' @export
transform_row_key_tb <- function(tb) {
  tb |>
    dplyr::mutate(
      .k = paste(
        dplyr::coalesce(as.character(.data[["Paper_id"]]), "<NA>"),
        dplyr::coalesce(as.character(.data[[".summary_row_id"]]), "<NA>"),
        dplyr::coalesce(stringr::str_squish(as.character(.data[["Perspective"]])), "<NA>"),
        dplyr::coalesce(stringr::str_squish(as.character(.data[["Final_Result_Text"]])), "<NA>"),
        sep = "||"
      )
    ) |>
    dplyr::group_by(.data[[".k"]]) |>
    dplyr::mutate(.kd = dplyr::row_number()) |>
    dplyr::ungroup()
}

#' Transform raw delivery-setting labels into standardised display categories
#' @description Trims whitespace, line breaks, and trailing punctuation, then maps
#'   common variants (clinical, non-clinical/community, online, telehealth, mixed)
#'   to canonical setting labels.
#' @param x Character vector of raw delivery-setting labels from a summary sheet.
#' @param non_clinical_lbl_1L Length-1 character display label applied to `"Non-clinical"`
#'   and `"Community"` values (default `"Community"`).
#' @return Character vector of standardised delivery-setting labels (`"Not stated"` for
#'   blank or missing inputs).
#' @export
transform_setting_lbl_chr <- function(x, non_clinical_lbl_1L = "Community") {
  out <- trimws(sub("[:;,.\\s]+\\z", "", gsub("\r\n|\r|\n", " ", dplyr::coalesce(as.character(x), "")), perl = TRUE))
  low <- tolower(out)
  dplyr::case_when(
    !nzchar(low)                                     ~ "Not stated",
    grepl("^clinical\\b", low)                       ~ "Clinical",
    grepl("^non[- ]?clinical\\b|^community\\b", low) ~ non_clinical_lbl_1L,
    grepl("^online\\b", low)                         ~ "Online",
    grepl("^telehealth\\b", low)                     ~ "Telehealth",
    grepl("^mixed\\b", low)                          ~ "Mixed",
    TRUE                                             ~ out
  )
}

#' Normalize a Single Reviewer Cost-Effectiveness Judgment String
#'
#' @param lbl_1L_chr Scalar character string containing a reviewer CE label.
#'
#' @return Canonical scalar character string (`"CE"`, `"Marginally CE"`,
#'   `"Not CE"`, `"Uncertain"`, or `NA_character_`).
#' @export
transform_single_reviewer_ce_chr <- function(lbl_1L_chr) {
  x <- stringr::str_to_lower(stringr::str_squish(dplyr::coalesce(as.character(lbl_1L_chr), "")))
  dplyr::case_when(
    !nzchar(x)                                                               ~ NA_character_,
    stringr::str_detect(x, "marginal")                                       ~ "Marginally CE",
    stringr::str_detect(x, "\\b(not\\s*ce|not\\s*cost[- ]?effective|no)\\b") ~ "Not CE",
    stringr::str_detect(x, "\\buncertain\\b")                                ~ "Uncertain",
    stringr::str_detect(x, "\\b(ce|cost[- ]?effective|yes)\\b")              ~ "CE",
    TRUE                                                                     ~ NA_character_
  )
}

#' Strip Automatic Heading Numbering XML Nodes From an Unpacked `.docx` Directory
#'
#' Removes `<w:numPr>` elements from `word/styles.xml` and heading paragraphs in
#' `word/document.xml` so Pandoc/Word reference styles do not inject unwanted
#' outline numbers.
#'
#' @param pkg_dir_1L Path to the unpacked Word `.docx` directory (e.g.,
#'   `doc[["package_dir"]]`).
#'
#' @return Invisibly returns `TRUE` when `xml2` is available and XML files were
#'   processed, or `FALSE` otherwise.
#' @export
transform_strip_word_numpr <- function(pkg_dir_1L) {
  if (!requireNamespace("xml2", quietly = TRUE)) return(invisible(FALSE))

  styles_xml_1L <- file.path(pkg_dir_1L, "word", "styles.xml")
  if (file.exists(styles_xml_1L)) {
    xml_doc <- xml2::read_xml(styles_xml_1L)
    ns <- xml2::xml_ns(xml_doc)
    num_nodes <- xml2::xml_find_all(xml_doc, ".//w:style//w:numPr", ns = ns)
    if (length(num_nodes) > 0L) {
      xml2::xml_remove(num_nodes)
      xml2::write_xml(xml_doc, styles_xml_1L)
    }
  }

  doc_xml_1L <- file.path(pkg_dir_1L, "word", "document.xml")
  if (file.exists(doc_xml_1L)) {
    doc_xml <- xml2::read_xml(doc_xml_1L)
    ns <- xml2::xml_ns(doc_xml)
    heading_num_nodes <- xml2::xml_find_all(
      doc_xml,
      ".//w:pPr[w:pStyle[contains(@w:val, 'Heading') or contains(@w:val, 'Titre') or contains(@w:val, 'TOC')]]/w:numPr",
      ns = ns
    )
    if (length(heading_num_nodes) > 0L) {
      xml2::xml_remove(heading_num_nodes)
      xml2::write_xml(doc_xml, doc_xml_1L)
    }
  }

  invisible(TRUE)
}

#' Attach Sequence-Linked and Guarded Paper-Level Costs to Evaluation Units
#'
#' Attaches `Incremental_Cost`, `Incremental_Cost_Type`, and
#' `Cost_Attachment_Method` onto `evaluation_unit_tb` using exact 1:1
#' `(Paper_id, Comparison_Intervention_Label, Comparison_Comparator_Label)`
#' matches first, followed by guarded paper-level defaults when a paper has a
#' single distinct evaluation unit across `cost_unit_cols_chr`.
#'
#' @param evaluation_unit_tb Evaluation unit tibble.
#' @param cost_sequence_attached_tb Sequence-linked cost tibble.
#' @param cost_selection_default_tb Paper-level default cost tibble.
#' @param cost_unit_cols_chr Columns defining a distinct cost unit within a paper.
#'
#' @return `evaluation_unit_tb` with attached incremental cost columns.
#' @export
transform_to_attached_costs <- function(
    evaluation_unit_tb,
    cost_sequence_attached_tb,
    cost_selection_default_tb,
    cost_unit_cols_chr = c("Final_Intervention", "Final_Comparator", "Perspective", "Time_Horizon")
) {
  out_tb <- evaluation_unit_tb %>%
    dplyr::mutate(
      .eval_row_id           = dplyr::row_number(),
      Paper_id               = as.character(.data$Paper_id),
      Incremental_Cost       = NA_real_,
      Incremental_Cost_Type  = NA_character_,
      Cost_Attachment_Method = NA_character_
    )

  if (nrow(out_tb) == 0L) {
    return(dplyr::select(out_tb, -".eval_row_id"))
  }

  seq_keys <- c("Paper_id", "Comparison_Intervention_Label", "Comparison_Comparator_Label")
  if (!is.null(cost_sequence_attached_tb) &&
      nrow(cost_sequence_attached_tb) > 0L &&
      all(seq_keys %in% names(out_tb)) &&
      all(seq_keys %in% names(cost_sequence_attached_tb))) {

    seq_clean_tb <- cost_sequence_attached_tb %>%
      dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
      dplyr::filter(
        !is.na(.data$Comparison_Intervention_Label),
        !is.na(.data$Comparison_Comparator_Label),
        !is.na(.data$Incremental_Cost)
      ) %>%
      dplyr::distinct(dplyr::across(dplyr::all_of(seq_keys)), .keep_all = TRUE) %>%
      dplyr::select(
        dplyr::all_of(seq_keys),
        .seq_cost   = "Incremental_Cost",
        .seq_type   = "Incremental_Cost_Type",
        .seq_method = "Cost_Attachment_Method"
      )

    if (nrow(seq_clean_tb) > 0L) {
      out_tb <- out_tb %>%
        dplyr::left_join(seq_clean_tb, by = seq_keys) %>%
        dplyr::mutate(
          Incremental_Cost       = dplyr::coalesce(.data$.seq_cost,   .data$Incremental_Cost),
          Incremental_Cost_Type  = dplyr::coalesce(.data$.seq_type,   .data$Incremental_Cost_Type),
          Cost_Attachment_Method = dplyr::coalesce(.data$.seq_method, .data$Cost_Attachment_Method)
        ) %>%
        dplyr::select(-".seq_cost", -".seq_type", -".seq_method")
    }
  }

  if (!is.null(cost_selection_default_tb) && nrow(cost_selection_default_tb) > 0L) {
    unit_cols <- intersect(cost_unit_cols_chr, names(out_tb))

    eligible_papers_chr <- out_tb %>%
      dplyr::group_by(.data$Paper_id) %>%
      dplyr::summarise(
        .already_attached = any(!is.na(.data$Incremental_Cost)),
        .n_cost_units     = if (length(unit_cols) > 0L) {
          dplyr::n_distinct(dplyr::pick(dplyr::all_of(unit_cols)))
        } else {
          1L
        },
        .groups = "drop"
      ) %>%
      dplyr::filter(!.data$.already_attached, .data$.n_cost_units == 1L) %>%
      dplyr::pull("Paper_id")

    if (length(eligible_papers_chr) > 0L) {
      def_clean_tb <- cost_selection_default_tb %>%
        dplyr::mutate(Paper_id = as.character(.data$Paper_id)) %>%
        dplyr::filter(.data$Paper_id %in% eligible_papers_chr, !is.na(.data$Incremental_Cost)) %>%
        dplyr::distinct(.data$Paper_id, .keep_all = TRUE) %>%
        dplyr::select(
          "Paper_id",
          .def_cost   = "Incremental_Cost",
          .def_type   = "Incremental_Cost_Type",
          .def_method = "Cost_Attachment_Method"
        )

      if (nrow(def_clean_tb) > 0L) {
        out_tb <- out_tb %>%
          dplyr::left_join(def_clean_tb, by = "Paper_id") %>%
          dplyr::mutate(
            Incremental_Cost       = dplyr::coalesce(.data$Incremental_Cost,       .data$.def_cost),
            Incremental_Cost_Type  = dplyr::coalesce(.data$Incremental_Cost_Type,  .data$.def_type),
            Cost_Attachment_Method = dplyr::coalesce(.data$Cost_Attachment_Method, .data$.def_method)
          ) %>%
          dplyr::select(-".def_cost", -".def_type", -".def_method")
      }
    }
  }

  stopifnot(nrow(out_tb) == nrow(evaluation_unit_tb))
  dplyr::select(out_tb, -".eval_row_id")
}

#' Attach Unambiguous Incremental Outcomes to Evaluation Units
#'
#' Attaches `Incremental_Outcome` from `outcome_final_tb` onto
#' `evaluation_unit_tb` when `(Paper_id, Outcome_Dimension)` maps to a single
#' distinct numeric value and shares a single comparison and time horizon.
#'
#' @param evaluation_unit_tb Evaluation unit tibble.
#' @param outcome_final_tb Parsed outcome tibble with `Paper_id`,
#'   `Outcome_Dimension`, and `Outcome_Value`.
#' @param outcome_unit_cols_chr Columns defining a distinct outcome unit within
#'   `(Paper_id, Outcome_Measure)`.
#'
#' @return `evaluation_unit_tb` with attached `Incremental_Outcome`.
#' @export
transform_to_attached_outcomes <- function(
    evaluation_unit_tb,
    outcome_final_tb,
    outcome_unit_cols_chr = c("Final_Intervention", "Final_Comparator", "Time_Horizon")
) {
  out_tb <- evaluation_unit_tb %>%
    dplyr::mutate(
      Paper_id            = as.character(.data$Paper_id),
      Incremental_Outcome = NA_real_
    )

  if (nrow(out_tb) == 0L || is.null(outcome_final_tb) || nrow(outcome_final_tb) == 0L) {
    return(out_tb)
  }

  unambig_out_tb <- outcome_final_tb %>%
    dplyr::mutate(
      Paper_id          = as.character(.data$Paper_id),
      Outcome_Dimension = as.character(.data$Outcome_Dimension),
      Outcome_Value     = suppressWarnings(as.numeric(.data$Outcome_Value))
    ) %>%
    dplyr::filter(!is.na(.data$Outcome_Dimension), !is.na(.data$Outcome_Value)) %>%
    dplyr::group_by(.data$Paper_id, .data$Outcome_Dimension) %>%
    dplyr::filter(dplyr::n_distinct(.data$Outcome_Value) == 1L) %>%
    dplyr::summarise(.att_outcome = .data$Outcome_Value[1L], .groups = "drop")

  if (nrow(unambig_out_tb) == 0L) {
    return(out_tb)
  }

  unit_cols <- intersect(outcome_unit_cols_chr, names(out_tb))

  eligible_pairs_tb <- out_tb %>%
    dplyr::filter(!is.na(.data$Outcome_Measure)) %>%
    dplyr::group_by(.data$Paper_id, .data$Outcome_Measure) %>%
    dplyr::summarise(
      .n_out_units = if (length(unit_cols) > 0L) {
        dplyr::n_distinct(dplyr::pick(dplyr::all_of(unit_cols)))
      } else {
        1L
      },
      .groups = "drop"
    ) %>%
    dplyr::filter(.data$.n_out_units == 1L) %>%
    dplyr::select("Paper_id", "Outcome_Measure")

  if (nrow(eligible_pairs_tb) == 0L) {
    return(out_tb)
  }

  safe_out_tb <- eligible_pairs_tb %>%
    dplyr::inner_join(
      unambig_out_tb,
      by = c("Paper_id", "Outcome_Measure" = "Outcome_Dimension")
    )

  if (nrow(safe_out_tb) > 0L) {
    out_tb <- out_tb %>%
      dplyr::left_join(safe_out_tb, by = c("Paper_id", "Outcome_Measure")) %>%
      dplyr::mutate(Incremental_Outcome = dplyr::coalesce(.data$Incremental_Outcome, .data$.att_outcome)) %>%
      dplyr::select(-".att_outcome")
  }

  stopifnot(nrow(out_tb) == nrow(evaluation_unit_tb))
  out_tb
}

#' Select Summary vs. Extended Cost-Effectiveness Values Per Evaluation Slice
#'
#' Applies `default_source_chr` and slice-specific `source_overrides_tb` rules
#' to choose between summary and extended cost-effectiveness point estimates,
#' statuses, confidence intervals, and result text.
#'
#' @param master_tb Master evaluation tibble.
#' @param ce_comparison_tb Comparison tibble pairing summary and extended CE
#'   slices; if `NULL` or empty, retains summary values.
#' @param default_source_chr Default source (`"summary"` or `"extended"`).
#' @param source_overrides_tb Optional override tibble specifying `Paper_id`,
#'   optional slice keys (`Perspective`, `Time_Horizon`, `Final_Intervention`,
#'   `Final_Comparator`), and `Chosen_Source`.
#'
#' @return `master_tb` updated with chosen CE values and provenance columns
#'   (`Active_CE_Source`, `Source_Comparison_Status`, `CE_Source_Used`).
#' @export
transform_to_chosen_ce_source <- function(
    master_tb,
    ce_comparison_tb,
    default_source_chr  = "summary",
    source_overrides_tb = NULL
) {
  work_tb <- master_tb
  for (col_nm in c("CE_CI_Lower", "CE_CI_Upper")) {
    if (!col_nm %in% names(work_tb)) work_tb[[col_nm]] <- NA_real_
  }
  for (col_nm in c("CE_CI_Lower_Status", "CE_CI_Upper_Status")) {
    if (!col_nm %in% names(work_tb)) work_tb[[col_nm]] <- NA_character_
  }

  if (is.null(ce_comparison_tb) || nrow(ce_comparison_tb) == 0L) {
    return(
      work_tb %>%
        dplyr::mutate(
          Active_CE_Source         = default_source_chr,
          Source_Comparison_Status = "Summary_Only",
          CE_Source_Used           = "summary"
        )
    )
  }

  matched_lookup_tb <- ce_comparison_tb %>%
    dplyr::filter(
      !is.na(.data$Final_Intervention) |
        !is.na(.data$Final_Comparator) |
        !is.na(.data$Cost_Effectiveness_Status)
    ) %>%
    dplyr::mutate(
      .persp_key = tidyr::replace_na(.data$Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Time_Horizon, "__NA__"),
      .int_key   = tidyr::replace_na(.data$Final_Intervention, "__NA__"),
      .comp_key  = tidyr::replace_na(.data$Final_Comparator, "__NA__")
    ) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key, .data$.int_key, .data$.comp_key) %>%
    dplyr::mutate(.match_idx_int = dplyr::row_number()) %>%
    dplyr::ungroup() %>%
    dplyr::select(
      "Paper_id",
      ".persp_key",
      ".horiz_key",
      ".int_key",
      ".comp_key",
      ".match_idx_int",
      "Source_Comparison_Status",
      "Master_Slice_N_Int",
      "Ext_Slice_N_Int",
      "Ext_CE_Value",
      "Ext_CE_Status",
      "Ext_CI_Lower",
      "Ext_CI_Upper",
      "Ext_CI_Lower_Status",
      "Ext_CI_Upper_Status",
      "Ext_CE_Text"
    )

  out_tb <- work_tb %>%
    dplyr::mutate(
      .persp_key = tidyr::replace_na(.data$Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Time_Horizon, "__NA__"),
      .int_key   = tidyr::replace_na(.data$Final_Intervention, "__NA__"),
      .comp_key  = tidyr::replace_na(.data$Final_Comparator, "__NA__")
    ) %>%
    dplyr::group_by(.data$Paper_id, .data$.persp_key, .data$.horiz_key, .data$.int_key, .data$.comp_key) %>%
    dplyr::mutate(.match_idx_int = dplyr::row_number()) %>%
    dplyr::ungroup() %>%
    dplyr::left_join(
      matched_lookup_tb,
      by = c("Paper_id", ".persp_key", ".horiz_key", ".int_key", ".comp_key", ".match_idx_int")
    )

  if (!is.null(source_overrides_tb) && nrow(source_overrides_tb) > 0L) {
    ov_clean_tb <- source_overrides_tb %>%
      dplyr::mutate(
        ov_persp = if ("Perspective" %in% names(.)) .data$Perspective else NA_character_,
        ov_horiz = if ("Time_Horizon" %in% names(.)) .data$Time_Horizon else NA_character_,
        ov_int   = if ("Final_Intervention" %in% names(.)) .data$Final_Intervention else NA_character_,
        ov_comp  = if ("Final_Comparator" %in% names(.)) .data$Final_Comparator else NA_character_,
        .specificity_int = (!is.na(.data$ov_persp)) + (!is.na(.data$ov_horiz)) +
          (!is.na(.data$ov_int)) + (!is.na(.data$ov_comp))
      ) %>%
      dplyr::select("Paper_id", "ov_persp", "ov_horiz", "ov_int", "ov_comp", ".specificity_int", "Chosen_Source")

    out_tb <- out_tb %>%
      dplyr::left_join(ov_clean_tb, by = "Paper_id", relationship = "many-to-many") %>%
      dplyr::mutate(
        .ov_match_lgl =
          (is.na(.data$ov_persp) | dplyr::coalesce(.data$Perspective, "") == dplyr::coalesce(.data$ov_persp, "")) &
          (is.na(.data$ov_horiz) | dplyr::coalesce(.data$Time_Horizon, "") == dplyr::coalesce(.data$ov_horiz, "")) &
          (is.na(.data$ov_int)   | dplyr::coalesce(.data$Final_Intervention, "") == dplyr::coalesce(.data$ov_int, "")) &
          (is.na(.data$ov_comp)  | dplyr::coalesce(.data$Final_Comparator, "") == dplyr::coalesce(.data$ov_comp, "")),
        .eff_spec_int = dplyr::if_else(.data$.ov_match_lgl, .data$.specificity_int, -1L)
      ) %>%
      dplyr::group_by(
        .data$Paper_id,
        .data$.persp_key,
        .data$.horiz_key,
        .data$.int_key,
        .data$.comp_key,
        .data$.match_idx_int
      ) %>%
      dplyr::slice_max(order_by = .data$.eff_spec_int, n = 1L, with_ties = FALSE) %>%
      dplyr::ungroup() %>%
      dplyr::mutate(
        Active_CE_Source = dplyr::if_else(
          .data$.eff_spec_int >= 0L & !is.na(.data$Chosen_Source),
          .data$Chosen_Source,
          default_source_chr
        )
      ) %>%
      dplyr::select(
        -"ov_persp",
        -"ov_horiz",
        -"ov_int",
        -"ov_comp",
        -".specificity_int",
        -"Chosen_Source",
        -".ov_match_lgl",
        -".eff_spec_int"
      )
  } else {
    out_tb <- out_tb %>%
      dplyr::mutate(Active_CE_Source = default_source_chr)
  }

  out_tb %>%
    dplyr::mutate(
      Source_Comparison_Status = dplyr::coalesce(.data$Source_Comparison_Status, "Summary_Only"),
      use_ext_lgl = .data$Active_CE_Source == "extended" &
        (!is.na(.data$Ext_CE_Value) | (!is.na(.data$Ext_CE_Status) & .data$Ext_CE_Status != "Other")),
      Cost_Effectiveness_Value = dplyr::if_else(
        .data$use_ext_lgl,
        .data$Ext_CE_Value,
        .data$Cost_Effectiveness_Value
      ),
      Cost_Effectiveness_Status = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CE_Status),
        .data$Ext_CE_Status,
        .data$Cost_Effectiveness_Status
      ),
      CE_CI_Lower = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CI_Lower),
        .data$Ext_CI_Lower,
        .data$CE_CI_Lower
      ),
      CE_CI_Upper = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CI_Upper),
        .data$Ext_CI_Upper,
        .data$CE_CI_Upper
      ),
      CE_CI_Lower_Status = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CI_Lower_Status),
        .data$Ext_CI_Lower_Status,
        .data$CE_CI_Lower_Status
      ),
      CE_CI_Upper_Status = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CI_Upper_Status),
        .data$Ext_CI_Upper_Status,
        .data$CE_CI_Upper_Status
      ),
      Final_Result_Text = dplyr::if_else(
        .data$use_ext_lgl & !is.na(.data$Ext_CE_Text),
        .data$Ext_CE_Text,
        .data$Final_Result_Text
      ),
      CE_Source_Used = dplyr::if_else(.data$use_ext_lgl, "extended", "summary")
    ) %>%
    dplyr::select(
      -".persp_key",
      -".horiz_key",
      -".int_key",
      -".comp_key",
      -".match_idx_int",
      -"Master_Slice_N_Int",
      -"Ext_Slice_N_Int",
      -"Ext_CE_Value",
      -"Ext_CE_Status",
      -"Ext_CI_Lower",
      -"Ext_CI_Upper",
      -"Ext_CI_Lower_Status",
      -"Ext_CI_Upper_Status",
      -"Ext_CE_Text",
      -"use_ext_lgl"
    )
}

#' Clean and Standardize Domain Classification Code Strings
#'
#' Normalizes pipe-delimited classification tokens, replaces placeholder/NA
#' strings with `fallback_1L`, fixes common spelling typos (`"Bipoar"`,
#' `"Sypmtoms"`, `"Miced:"`), and applies [transform_to_norm_intv_type_chr()]
#' when `domain_1L = "spt"`.
#'
#' @param vec Character vector of raw classification code strings.
#' @param fallback_1L Replacement scalar used when values are missing or
#'   placeholder tokens.
#' @param domain_1L Classification domain: `"disorder"`, `"severity"`, `"spt"`,
#'   or `"other"`.
#'
#' @return Cleaned character vector.
#' @export
transform_to_clean_code_str <- function(vec, fallback_1L, domain_1L = "other") {
  x <- transform_to_clean_pipe_tokens_chr(vec)
  x <- dplyr::if_else(is.na(x) | x %in% c("", "NA", "TBD", "None / NA"), fallback_1L, x)

  if (domain_1L %in% c("disorder", "severity", "spt")) {
    x <- x %>%
      stringr::str_replace_all(stringr::regex("\\bmiced:\\s*", ignore_case = TRUE), "Mixed: ") %>%
      stringr::str_replace(stringr::regex("^mixed:\\s*", ignore_case = TRUE), "Mixed: ")
  }

  if (identical(domain_1L, "disorder")) {
    x <- stringr::str_replace_all(
      x,
      stringr::regex("\\bbi[pl]{2}oar(\\s+disorder)?\\b", ignore_case = TRUE),
      "BIPOLAR"
    )
  } else if (identical(domain_1L, "severity")) {
    x <- stringr::str_replace_all(
      x,
      stringr::regex("\\bsypmtoms\\b", ignore_case = TRUE),
      "SYMPTOMS"
    )
  } else if (identical(domain_1L, "spt")) {
    x <- x %>%
      stringr::str_replace_all(stringr::regex("\\bmindfulness\\b", ignore_case = TRUE), "Mindfulness") %>%
      stringr::str_replace_all(stringr::regex("\\bother\\b", ignore_case = TRUE), "OTHER") %>%
      transform_to_norm_intv_type_chr()
  }

  x
}

#' Clean Classification Columns on a Menu or Evidence Table
#'
#' Applies [transform_to_clean_pipe_tokens_chr()] and domain-specific
#' [transform_to_clean_code_str()] rules across available `Class_*` and
#' `Intervention_Description_Code` columns on `tb`.
#'
#' @param tb Data frame or tibble containing classification columns.
#'
#' @return Cleaned tibble.
#' @export
transform_to_clean_menu_tb <- function(tb) {
  out_tb <- tb

  pipe_cols_chr <- intersect(
    c("Class_PF_Category", "Class_SPT_Code", "Class_Disorder_Code", "Class_Severity_Code", "Class_Pop_Age_Code", "Intervention_Description_Code"),
    names(out_tb)
  )
  for (cn in pipe_cols_chr) {
    out_tb[[cn]] <- transform_to_clean_pipe_tokens_chr(out_tb[[cn]])
  }

  if ("Class_Disorder_Code" %in% names(out_tb)) {
    out_tb[["Class_Disorder_Code"]] <- transform_to_clean_code_str(out_tb[["Class_Disorder_Code"]], NA_character_, domain_1L = "disorder")
  }
  if ("Class_Severity_Code" %in% names(out_tb)) {
    out_tb[["Class_Severity_Code"]] <- transform_to_clean_code_str(out_tb[["Class_Severity_Code"]], NA_character_, domain_1L = "severity")
  }
  if ("Class_SPT_Code" %in% names(out_tb)) {
    out_tb[["Class_SPT_Code"]] <- transform_to_clean_code_str(out_tb[["Class_SPT_Code"]], "General / Unspecified", domain_1L = "spt")
  }

  out_tb
}

#' Deduplicate and Normalize Pipe-Delimited Token Strings
#'
#' Splits strings on `"|"`, squishes whitespace, removes placeholder/empty
#' tokens (`"NA"`, `"NONE"`, `"TBD"`, `"-"`, `"-"`), and rejoins unique tokens
#' with `" | "`.
#'
#' @param vec Character vector of pipe-delimited strings.
#'
#' @return Character vector of cleaned pipe-delimited strings (or `NA_character_`).
#' @export
transform_to_clean_pipe_tokens_chr <- function(vec) {
  vapply(as.character(vec), function(val) {
    if (is.na(val)) return(NA_character_)
    s <- stringr::str_squish(val)
    if (!nzchar(s) || stringr::str_to_upper(s) %in% c("NA", "NONE", "NONE / NA", "TBD", "\u2014", "-")) {
      return(NA_character_)
    }
    toks <- unlist(stringr::str_split(s, "\\s*\\|\\s*"))
    toks <- stringr::str_squish(toks)
    toks <- toks[!is.na(toks) & nzchar(toks) & !stringr::str_to_upper(toks) %in% c("NA", "NONE", "NONE / NA", "TBD", "\u2014", "-")]
    if (length(toks) == 0L) return(NA_character_)
    paste(unique(toks), collapse = " | ")
  }, character(1L), USE.NAMES = FALSE)
}

#' Strip Leading Arm Numbers and Category Prefixes From Intervention Descriptions
#'
#' @param desc_chr Character vector of intervention or comparator descriptions.
#' @param extra_prefixes_chr Optional additional category prefix strings to
#'   strip before colon delimiters.
#'
#' @return Cleaned character vector with sentence capitalization restored.
#' @export
transform_to_clean_single_desc <- function(desc_chr, extra_prefixes_chr = character()) {
  desc_chr %>%
    transform_to_strip_leading_arm_num() %>%
    transform_to_strip_category_prefix(extra_prefixes_chr = extra_prefixes_chr) %>%
    transform_to_strip_leading_arm_num()
}

#' Deduplicate Economic Evaluation Comparisons by Method and Outcome Hierarchy
#'
#' @param tb Tibble of HQ economic evaluation comparisons (`aus_hq_tb` or `itl_hq_tb`).
#' @param perspectives_chr Optional character vector of allowed `Perspective` values
#'   (`NULL` keeps all perspectives).
#' @param cua_cba_roi_only_1L_lgl If `TRUE`, restricts to CUA, CBA, or ROI only.
#' @param one_ee_type_per_study_1L_lgl If `TRUE`, enforces a single highest-ranked
#'   EE type (`CUA > CBA > ROI`) across each `Paper_id`.
#' @return Filtered and deduplicated tibble with normalized `.ee_type`, `.outcome_norm`,
#'   and `.ce_bucket` columns.
#' @export
transform_to_dedup_vc_ee_tb <- function(
    tb,
    perspectives_chr             = NULL,
    cua_cba_roi_only_1L_lgl      = TRUE,
    one_ee_type_per_study_1L_lgl = TRUE
) {
  stopifnot(is.data.frame(tb), "Paper_id" %in% names(tb))

  get_col_chr <- function(df, cands_chr) {
    for (nm in cands_chr) {
      if (nm %in% names(df)) {
        return(stringr::str_squish(dplyr::coalesce(as.character(df[[nm]]), "")))
      }
    }
    rep("", nrow(df))
  }

  out_tb <- tb %>%
    dplyr::mutate(
      .row_ord_orig = dplyr::row_number(),
      .persp_clean  = get_col_chr(., c("Perspective", ".persp_norm")),
      .ee_raw       = dplyr::coalesce(
        dplyr::na_if(get_col_chr(., c("Type_of_EE")), ""),
        dplyr::na_if(get_col_chr(., c("Evaluation_Method")), ""),
        ""
      ),
      .ee_upper     = stringr::str_to_upper(.data[[".ee_raw"]]),
      .outcome_raw  = stringr::str_to_upper(get_col_chr(., c("Outcome_Measure"))),
      .stat_upper   = stringr::str_to_upper(get_col_chr(., c("Statistic_Type"))),
      .ee_type      = dplyr::case_when(
        grepl("\\bCUA\\b|COST[- ]?UTILITY", .data[[".ee_upper"]])        ~ "CUA",
        grepl("\\bCBA\\b|COST[- ]?BENEFIT", .data[[".ee_upper"]])        ~ "CBA",
        grepl("\\bROI\\b|RETURN ON INVEST", .data[[".ee_upper"]])        ~ "ROI",
        grepl("\\bCEA\\b|COST[- ]?EFFECTIVENESS", .data[[".ee_upper"]])  ~ "CEA",
        grepl("\\bCMA\\b|COST[- ]?MINIM", .data[[".ee_upper"]])          ~ "CMA",
        .data[[".outcome_raw"]] %in% c("QALY", "QALYS", "DALY", "DALYS") ~ "CUA",
        .data[[".stat_upper"]] %in% c("ROI", "BCR")                      ~ "ROI",
        TRUE                                                             ~ "OTHER"
      ),
      .ee_rank      = dplyr::case_when(
        .data[[".ee_type"]] == "CUA" ~ 1L,
        .data[[".ee_type"]] == "CBA" ~ 2L,
        .data[[".ee_type"]] == "ROI" ~ 3L,
        .data[[".ee_type"]] == "CEA" ~ 4L,
        .data[[".ee_type"]] == "CMA" ~ 5L,
        TRUE                         ~ 6L
      ),
      .outcome_norm = dplyr::case_when(
        grepl("QALY", .data[[".outcome_raw"]]) ~ "QALY",
        grepl("DALY", .data[[".outcome_raw"]]) ~ "DALY",
        nzchar(.data[[".outcome_raw"]])        ~ .data[[".outcome_raw"]],
        TRUE                                   ~ ""
      ),
      .outcome_rank = dplyr::case_when(
        .data[[".outcome_norm"]] == "QALY" ~ 1L,
        .data[[".outcome_norm"]] == "DALY" ~ 2L,
        TRUE                               ~ 3L
      ),
      .persp_rank   = dplyr::case_when(
        stringr::str_to_lower(.data[[".persp_clean"]]) == "healthcare" ~ 1L,
        stringr::str_to_lower(.data[[".persp_clean"]]) == "payer"      ~ 2L,
        stringr::str_to_lower(.data[[".persp_clean"]]) == "societal"   ~ 3L,
        TRUE                                                           ~ 4L
      ),
      .ce_raw_tok   = dplyr::coalesce(
        dplyr::na_if(get_col_chr(., c("CE_Classification")), ""),
        dplyr::na_if(get_col_chr(., c("CE Classification")), ""),
        dplyr::na_if(get_col_chr(., c("CE_Code_Reviewer")), ""),
        dplyr::na_if(get_col_chr(., c("Cost_Effectiveness_Status")), ""),
        ""
      ),
      .ce_low       = stringr::str_to_lower(.data[[".ce_raw_tok"]]),
      .ce_bucket    = dplyr::case_when(
        grepl("not\\s*ce|not\\s+cost[- ]?effective|\\bnce\\b|dominated", .data[[".ce_low"]]) ~ "Not cost-effective",
        grepl("marginal|borderline", .data[[".ce_low"]])                                     ~ "Marginal",
        grepl("^ce\\b|cost[- ]?effective|dominant", .data[[".ce_low"]])                      ~ "Cost-effective",
        TRUE                                                                                 ~ "Uncertain"
      ),
      .comp_key_intv = stringr::str_to_lower(stringr::str_squish(get_col_chr(., c("Final_Intervention")))),
      .comp_key_cmp  = stringr::str_to_lower(stringr::str_squish(dplyr::coalesce(
        dplyr::na_if(get_col_chr(., c("Final_Comparator")), ""),
        get_col_chr(., c("Class_Comparator"))
      )))
    )

  if (!is.null(perspectives_chr) && length(perspectives_chr) > 0L) {
    out_tb <- dplyr::filter(
      out_tb,
      stringr::str_to_lower(.data[[".persp_clean"]]) %in% stringr::str_to_lower(perspectives_chr)
    )
  }

  if (isTRUE(cua_cba_roi_only_1L_lgl)) {
    out_tb <- dplyr::filter(out_tb, .data[[".ee_type"]] %in% c("CUA", "CBA", "ROI"))
  }

  if (nrow(out_tb) == 0L) return(out_tb)

  if (isTRUE(one_ee_type_per_study_1L_lgl)) {
    out_tb <- out_tb %>%
      dplyr::group_by(.data[["Paper_id"]]) %>%
      dplyr::filter(.data[[".ee_rank"]] == min(.data[[".ee_rank"]], na.rm = TRUE)) %>%
      dplyr::ungroup()
  }

  # One finding per comparison per study: CUA > CBA > ROI, QALY > DALY, Healthcare > Payer
  out_tb <- out_tb %>%
    dplyr::mutate(
      .has_cost_num = as.integer(!is.na(.data[["Incremental_Cost"]])),
      .has_out_num  = as.integer(!is.na(.data[["Incremental_Outcome"]]))
    ) %>%
    dplyr::group_by(.data[["Paper_id"]], .data[[".comp_key_intv"]], .data[[".comp_key_cmp"]]) %>%
    dplyr::arrange(
      .data[[".ee_rank"]],
      .data[[".outcome_rank"]],
      .data[[".persp_rank"]],
      dplyr::desc(.data[[".has_out_num"]]),
      dplyr::desc(.data[[".has_cost_num"]]),
      .data[[".row_ord_orig"]],
      .by_group = TRUE
    ) %>%
    dplyr::slice(1L) %>%
    dplyr::ungroup() %>%
    dplyr::select(-dplyr::any_of(c(".has_cost_num", ".has_out_num", ".ce_low", ".ee_upper")))

  out_tb
}

#' Deduplicate Evaluation Rows to Unique Analytical Grain Units
#'
#' @param .data Data frame or tibble.
#' @param grain_cols_chr Character vector of column names defining the grain.
#'
#' @return Deduplicated tibble with `Comparison_Provenance = "Reported"`.
#' @export
transform_to_deduplicated_units <- function(
    .data,
    grain_cols_chr
) {
  .data %>%
    dplyr::distinct(
      dplyr::across(dplyr::all_of(grain_cols_chr)),
      .keep_all = TRUE
    ) %>%
    dplyr::mutate(
      Comparison_Provenance = "Reported"
    )
}

#' Expand Parenthetical Categorical Results Into Separate Rows
#'
#' Extracts subgroup/category-tagged values via
#' [transform_to_extract_categorical_results()] and unnests them into long
#' format.
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing result text.
#' @param category_patterns_ls Named list of category label vectors.
#' @param category_type_col Output column name for category types.
#' @param category_label_col Output column name for matched category labels.
#' @param expanded_text_col Output column name for matched result snippets.
#'
#' @return Expanded tibble with one row per extracted categorical result.
#' @export
transform_to_expand_categorical_results <- function(
    .data,
    source_col,
    category_patterns_ls,
    category_type_col = "Category_Type",
    category_label_col = "Category_Label",
    expanded_text_col = "Categorical_Result_Text"
) {
  source_col         <- rlang::ensym(source_col)
  category_type_col  <- rlang::sym(category_type_col)
  category_label_col <- rlang::sym(category_label_col)
  expanded_text_col  <- rlang::sym(expanded_text_col)

  .data %>%
    transform_to_extract_categorical_results(
      source_col           = !!source_col,
      category_patterns_ls = category_patterns_ls,
      output_col           = "Categorical_Results"
    ) %>%
    tidyr::unnest("Categorical_Results") %>%
    dplyr::rename(
      !!category_type_col  := .data$Category_Type,
      !!category_label_col := .data$Category_Label,
      !!expanded_text_col  := .data$Categorical_Result_Text
    )
}

#' Expand Multi-Statistic Cost-Effectiveness Text Blocks Into Long Rows
#'
#' Splits result strings into labeled statistic blocks (`ICER`, `INMB`, `ROI`,
#' `BCR`, etc.) via [get_statistic_blocks()] and unnests them into rows.
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing result text.
#' @param statistic_patterns_ls Named list of statistic header patterns.
#' @param statistic_col Output column name for detected statistic type.
#' @param statistic_text_col Output column name for statistic-specific text.
#' @param original_text_col Optional output column name preserving pre-split text.
#' @param keep_unmatched_rows_lgl Logical scalar; if `TRUE`, retains rows with
#'   no matched statistic headers.
#'
#' @return Expanded tibble with one row per statistic block.
#' @export
transform_to_expand_ce_statistics <- function(
    .data,
    source_col,
    statistic_patterns_ls,
    statistic_col           = "Statistic_Type",
    statistic_text_col      = "Statistic_Text",
    original_text_col       = NULL,
    keep_unmatched_rows_lgl = TRUE
) {
  source_col         <- rlang::ensym(source_col)
  statistic_col      <- rlang::sym(statistic_col)
  statistic_text_col <- rlang::sym(statistic_text_col)

  if (!is.null(original_text_col)) {
    original_text_col <- rlang::sym(original_text_col)
  }

  outp_tb <- .data %>%
    dplyr::mutate(.original_text_chr = as.character(!!source_col)) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      .stats_ls = list(
        get_statistic_blocks(
          text_chr                = as.character(!!source_col),
          statistic_patterns_ls   = statistic_patterns_ls,
          keep_unmatched_rows_lgl = keep_unmatched_rows_lgl
        )
      )
    ) %>%
    dplyr::ungroup() %>%
    tidyr::unnest(".stats_ls") %>%
    dplyr::rename(
      !!statistic_col      := .data$Statistic_Type,
      !!statistic_text_col := .data$Statistic_Text
    )

  if (!is.null(original_text_col)) {
    outp_tb <- outp_tb %>%
      dplyr::mutate(!!original_text_col := .data$.original_text_chr)
  }

  outp_tb %>%
    dplyr::select(-tidyselect::any_of(c(".original_text_chr")))
}

#' Expand Parenthetically Numbered Items `(1)`, `(2)`, ... Into Separate Rows
#'
#' Splits strings containing `(1)`, `(2)` item markers into separate rows while
#' preserving leading header text (`pre_item_text_col`) and trailing notes on
#' the final item (`post_item_text_col`).
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing numbered text.
#' @param item_nbr_col Output column name for raw `(n)` marker.
#' @param item_seq_col Output column name for integer sequence index.
#' @param item_text_col Output column name for item-specific text.
#' @param pre_item_text_col Output column name for text preceding `(1)`.
#' @param post_item_text_col Output column name for final item text.
#' @param original_text_col Optional output column name preserving unsplit text.
#' @param keep_unmatched_rows_lgl Logical scalar; if `TRUE`, retains rows with
#'   no `(n)` markers.
#'
#' @return Expanded tibble with one row per numbered item.
#' @export
transform_to_expand_numbered_items <- function(
    .data,
    source_col,
    item_nbr_col            = "Item_Nbr",
    item_seq_col            = "Item_Seq",
    item_text_col           = "Item_Text",
    pre_item_text_col       = "Pre_Item_Text",
    post_item_text_col      = "Post_Item_Text",
    original_text_col       = NULL,
    keep_unmatched_rows_lgl = TRUE
) {
  source_col         <- rlang::ensym(source_col)
  item_nbr_col       <- rlang::sym(item_nbr_col)
  item_seq_col       <- rlang::sym(item_seq_col)
  item_text_col      <- rlang::sym(item_text_col)
  pre_item_text_col  <- rlang::sym(pre_item_text_col)
  post_item_text_col <- rlang::sym(post_item_text_col)

  if (!is.null(original_text_col)) {
    original_text_col <- rlang::sym(original_text_col)
  }

  split_numbered_items <- function(text_chr) {
    if (is.na(text_chr)) {
      return(
        tibble::tibble(
          item_nbr_chr       = NA_character_,
          item_seq_int       = NA_integer_,
          item_text_chr      = NA_character_,
          pre_item_text_chr  = NA_character_,
          post_item_text_chr = NA_character_
        )
      )
    }

    locs_mtx <- stringr::str_locate_all(text_chr, "\\([0-9]+\\)")[[1L]]

    if (nrow(locs_mtx) == 0L) {
      if (isTRUE(keep_unmatched_rows_lgl)) {
        return(
          tibble::tibble(
            item_nbr_chr       = NA_character_,
            item_seq_int       = 1L,
            item_text_chr      = stringr::str_squish(text_chr),
            pre_item_text_chr  = stringr::str_squish(text_chr),
            post_item_text_chr = NA_character_
          )
        )
      }

      return(
        tibble::tibble(
          item_nbr_chr       = character(),
          item_seq_int       = integer(),
          item_text_chr      = character(),
          pre_item_text_chr  = character(),
          post_item_text_chr = character()
        )
      )
    }

    pre_item_text_chr  <- stringr::str_squish(substr(text_chr, 1L, locs_mtx[1L, 1L] - 1L))
    post_item_text_chr <- NA_character_
    outp_ls <- vector(mode = "list", length = nrow(locs_mtx))

    for (i in seq_len(nrow(locs_mtx))) {
      item_nbr_chr <- substr(text_chr, locs_mtx[i, 1L], locs_mtx[i, 2L])
      item_end_int <- if (i < nrow(locs_mtx)) locs_mtx[i + 1L, 1L] - 1L else nchar(text_chr)
      item_text_chr <- substr(text_chr, locs_mtx[i, 2L] + 1L, item_end_int)

      if (i == nrow(locs_mtx)) {
        post_item_text_chr <- stringr::str_squish(item_text_chr)
      }

      outp_ls[[i]] <- tibble::tibble(
        item_nbr_chr       = item_nbr_chr,
        item_seq_int       = i,
        item_text_chr      = stringr::str_squish(item_text_chr),
        pre_item_text_chr  = pre_item_text_chr,
        post_item_text_chr = ifelse(i == nrow(locs_mtx), post_item_text_chr, NA_character_)
      )
    }

    dplyr::bind_rows(outp_ls)
  }

  outp_tb <- .data %>%
    dplyr::mutate(.original_text_chr = as.character(!!source_col)) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(.items_ls = list(split_numbered_items(as.character(!!source_col)))) %>%
    dplyr::ungroup() %>%
    tidyr::unnest(".items_ls") %>%
    dplyr::mutate(
      !!item_nbr_col       := .data$item_nbr_chr,
      !!item_seq_col       := .data$item_seq_int,
      !!item_text_col      := .data$item_text_chr,
      !!pre_item_text_col  := .data$pre_item_text_chr,
      !!post_item_text_col := .data$post_item_text_chr
    )

  if (!is.null(original_text_col)) {
    outp_tb <- outp_tb %>%
      dplyr::mutate(!!original_text_col := .data$.original_text_chr)
  }

  outp_tb %>%
    dplyr::select(
      -tidyselect::any_of(c(
        "item_nbr_chr",
        "item_seq_int",
        "item_text_chr",
        "pre_item_text_chr",
        "post_item_text_chr",
        ".original_text_chr"
      ))
    )
}

transform_to_expand_pattern_b_arms <- function(.data,
                                               source_col,
                                               perspective_patterns_ls = NULL,
                                               require_inner_persp_lgl = FALSE) {
  source_col <- rlang::ensym(source_col)

  if (all(c(".Pre_Arm_Nbr", ".Pre_Arm_Label") %in% names(.data))) {
    .data %>%
      dplyr::rowwise() %>%
      dplyr::mutate(
        .pattern_b_blocks = {
          arm_nbr_1L <- .data[[".Pre_Arm_Nbr"]]
          arm_lbl_1L <- .data[[".Pre_Arm_Label"]]
          txt_1L     <- as.character(!!source_col)
          list(
            if (!is.na(arm_nbr_1L)) {
              tibble::tibble(
                .Pre_Arm_Nbr_new   = arm_nbr_1L,
                .Pre_Arm_Label_new = arm_lbl_1L,
                .Text              = txt_1L
              )
            } else {
              get_pattern_b_blocks(
                txt_1L,
                perspective_patterns_ls = perspective_patterns_ls,
                require_inner_persp_lgl = require_inner_persp_lgl
              ) %>%
                dplyr::rename(
                  .Pre_Arm_Nbr_new   = ".Pre_Arm_Nbr",
                  .Pre_Arm_Label_new = ".Pre_Arm_Label"
                )
            }
          )
        }
      ) %>%
      dplyr::ungroup() %>%
      dplyr::select(-".Pre_Arm_Nbr", -".Pre_Arm_Label") %>%
      tidyr::unnest(".pattern_b_blocks") %>%
      dplyr::rename(
        .Pre_Arm_Nbr   = ".Pre_Arm_Nbr_new",
        .Pre_Arm_Label = ".Pre_Arm_Label_new"
      ) %>%
      dplyr::mutate(!!source_col := .data$.Text) %>%
      dplyr::select(-".Text")
  } else {
    .data %>%
      dplyr::rowwise() %>%
      dplyr::mutate(
        .pattern_b_blocks = list(
          get_pattern_b_blocks(
            as.character(!!source_col),
            perspective_patterns_ls = perspective_patterns_ls,
            require_inner_persp_lgl = require_inner_persp_lgl
          )
        )
      ) %>%
      dplyr::ungroup() %>%
      tidyr::unnest(".pattern_b_blocks") %>%
      dplyr::mutate(!!source_col := .data$.Text) %>%
      dplyr::select(-".Text")
  }
}

#' Expand Multi-Perspective Result Blocks Into Separate Rows
#'
#' Splits `source_col` into perspective-delimited segments via
#' [get_perspective_blocks()] and unnests them into long rows.
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing result text.
#' @param perspective_patterns_ls Named list of perspective marker patterns.
#' @param perspective_col Unquoted output column name for detected perspective.
#'
#' @return Expanded tibble with one row per perspective block.
#' @export
transform_to_expand_perspectives <- function(
    .data,
    source_col,
    perspective_patterns_ls,
    perspective_col = "Result_Perspective"
) {
  source_col      <- rlang::ensym(source_col)
  perspective_col <- rlang::ensym(perspective_col)

  .data %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      .perspective_blocks = list(
        get_perspective_blocks(
          text_chr                = as.character(!!source_col),
          perspective_patterns_ls = perspective_patterns_ls
        )
      )
    ) %>%
    tidyr::unnest(".perspective_blocks") %>%
    dplyr::ungroup() %>%
    dplyr::mutate(
      !!perspective_col := .data$.Perspective,
      !!source_col      := .data$.Text
    ) %>%
    dplyr::select(-".Perspective", -".Text")
}


#' Expand Planning Framework tokens dataset
#'
#' @param tb Data frame or tibble.
#'
#' @return Expanded tibble with one row per Planning Framework category.
#' @export
transform_to_expand_pf_tokens <- function(tb) {
  tb %>%
    dplyr::mutate(
      Class_PF_Category = dplyr::coalesce(
        dplyr::na_if(stringr::str_squish(as.character(.data[["Class_PF_Category"]])), ""),
        "Unspecified"
      )
    ) %>%
    tidyr::separate_rows("Class_PF_Category", sep = "\\s*\\|\\s*") %>%
    dplyr::mutate(Class_PF_Category = stringr::str_squish(.data[["Class_PF_Category"]]))
}

#' Expand Semicolon-Delimited Outcome Dimensions Into Separate Rows
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing semicolon-separated
#'   dimension codes (default `Detected_Result_Dimensions`).
#' @param output_col Output column name for individual dimension codes.
#'
#' @return Expanded tibble with one row per outcome dimension.
#' @export
transform_to_expand_result_dimensions <- function(
    .data,
    source_col = Detected_Result_Dimensions,
    output_col = "Result_Dimension"
) {
  source_col <- rlang::ensym(source_col)
  output_col <- rlang::sym(output_col)

  .data %>%
    dplyr::mutate(
      .dimension_ls = stringr::str_split(
        as.character(!!source_col),
        pattern = "\\s*;\\s*"
      )
    ) %>%
    tidyr::unnest(".dimension_ls") %>%
    dplyr::mutate(
      !!output_col := dplyr::na_if(.data$.dimension_ls, "NA")
    ) %>%
    dplyr::select(-".dimension_ls")
}

#' Expand Multi-Horizon Temporal Result Segments Into Separate Rows
#'
#' Extracts horizon-specific text segments via
#' [transform_to_extract_temporal_results()] and cleans trailing delimiters
#' with [get_clean_temporal_segment()].
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing temporal result text.
#' @param horizon_patterns_ls Named list of canonical time-horizon regex patterns.
#' @param horizon_col Output column name for normalized time horizon.
#' @param expanded_text_col Output column name for cleaned segment text.
#'
#' @return Expanded tibble with one row per time horizon.
#' @export
transform_to_expand_temporal_results <- function(
    .data,
    source_col,
    horizon_patterns_ls,
    horizon_col       = "Time_Horizon",
    expanded_text_col = "Expanded_Dimension_Text"
) {
  source_col        <- rlang::ensym(source_col)
  horizon_col       <- rlang::sym(horizon_col)
  expanded_text_col <- rlang::sym(expanded_text_col)

  .data %>%
    transform_to_extract_temporal_results(
      source_col          = !!source_col,
      horizon_patterns_ls = horizon_patterns_ls,
      output_col          = "Temporal_Results"
    ) %>%
    tidyr::unnest("Temporal_Results") %>%
    dplyr::mutate(
      Temporal_Result_Text = stringr::str_remove(.data$Temporal_Result_Text, ";$"),
      Temporal_Result_Text = get_clean_temporal_segment(.data$Temporal_Result_Text)
    ) %>%
    dplyr::rename(
      !!horizon_col       := .data$Time_Horizon,
      !!expanded_text_col := .data$Temporal_Result_Text
    )
}

#' Expand Unnumbered Rows Containing Inline Perspective Labels
#'
#' Splits unnumbered rows (`is.na(.data[[item_nbr_col]])`) across inline
#' perspective headers via [get_perspective_blocks()], leaving already
#' numbered rows untouched.
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing result text.
#' @param variants_ls Named list of perspective label patterns.
#' @param perspective_col Output column name for detected perspective.
#' @param perspective_text_col Optional output column name for perspective-sliced
#'   text; when `NULL`, overwrites `source_col`.
#' @param item_nbr_col Column name identifying numbered items (default
#'   `"CE_Item_Nbr"`).
#'
#' @return Combined tibble of numbered rows and expanded unnumbered rows.
#' @export
transform_to_expand_unnumbered_perspectives <- function(
    .data,
    source_col,
    variants_ls,
    perspective_col      = "Perspective",
    perspective_text_col = NULL,
    item_nbr_col         = "CE_Item_Nbr"
) {
  source_col      <- rlang::ensym(source_col)
  perspective_col <- rlang::sym(perspective_col)
  persp_col_chr   <- rlang::as_string(perspective_col)

  if (!is.null(perspective_text_col)) {
    perspective_text_col <- rlang::sym(perspective_text_col)
  }

  numbered_tb <- .data %>%
    dplyr::filter(!is.na(.data[[item_nbr_col]]))

  unnumbered_tb <- .data %>%
    dplyr::filter(is.na(.data[[item_nbr_col]])) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      .perspectives_ls = list(
        get_perspective_blocks(
          text_chr                = as.character(!!source_col),
          perspective_patterns_ls = variants_ls
        )
      )
    ) %>%
    dplyr::ungroup() %>%
    tidyr::unnest(".perspectives_ls") %>%
    dplyr::mutate(
      !!perspective_col := dplyr::coalesce(
        .data[[persp_col_chr]],
        .data$.Perspective
      )
    )

  if (!is.null(perspective_text_col)) {
    unnumbered_tb <- unnumbered_tb %>%
      dplyr::mutate(!!perspective_text_col := .data$.Text)
  } else {
    unnumbered_tb <- unnumbered_tb %>%
      dplyr::mutate(!!source_col := .data$.Text)
  }

  dplyr::bind_rows(numbered_tb, unnumbered_tb) %>%
    dplyr::select(-tidyselect::any_of(c(".Perspective", ".Text", ".perspectives_ls")))
}

#' Extract Parenthetical Categorical Results Into a List-Column
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing result text.
#' @param category_patterns_ls Named list of category label vectors.
#' @param output_col Output list-column name (default `"Categorical_Results"`).
#'
#' @return `.data` with list-column `output_col`.
#' @export
transform_to_extract_categorical_results <- function(
    .data,
    source_col,
    category_patterns_ls,
    output_col = "Categorical_Results"
) {
  source_col <- rlang::ensym(source_col)

  extract_categories <- function(text_chr, category_patterns_ls) {
    if (is.na(text_chr)) {
      return(
        tibble::tibble(
          Category_Type           = NA_character_,
          Category_Label          = NA_character_,
          Categorical_Result_Text = NA_character_
        )
      )
    }

    results_ls <- list()

    for (category_type_chr in names(category_patterns_ls)) {
      labels_chr <- category_patterns_ls[[category_type_chr]]
      for (label_chr in labels_chr) {
        pattern_chr <- paste0(
          "(Dominant|Dominated|\\$[0-9,]+(?:\\.[0-9]+)?)\\s*\\(",
          label_chr,
          "\\)"
        )
        hit_chr <- stringr::str_match(
          text_chr,
          stringr::regex(pattern_chr, ignore_case = TRUE)
        )[, 2L]

        if (!is.na(hit_chr)) {
          results_ls <- c(
            results_ls,
            list(
              tibble::tibble(
                Category_Type           = category_type_chr,
                Category_Label          = label_chr,
                Categorical_Result_Text = hit_chr
              )
            )
          )
        }
      }
    }

    if (length(results_ls) == 0L) {
      return(
        tibble::tibble(
          Category_Type           = NA_character_,
          Category_Label          = NA_character_,
          Categorical_Result_Text = text_chr
        )
      )
    }

    dplyr::bind_rows(results_ls)
  }

  .data %>%
    dplyr::mutate(
      !!output_col := purrr::map(
        !!source_col,
        ~ extract_categories(.x, category_patterns_ls)
      )
    )
}

#' Extract Single Study Perspective Label and Strip Matched Prefix From Text
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing text with perspective labels.
#' @param variants_ls Named list of perspective string variants.
#' @param perspective_col Output column name for detected perspective.
#' @param original_text_col Optional output column name preserving unstripped text.
#' @param matched_pattern_col Optional output column name recording matched token.
#'
#' @return `.data` with extracted perspective and cleaned `source_col`.
#' @export
transform_to_extract_ce_perspective <- function(
    .data,
    source_col,
    variants_ls,
    perspective_col     = "Perspective",
    original_text_col   = NULL,
    matched_pattern_col = NULL
) {
  source_col          <- rlang::ensym(source_col)
  perspective_col     <- rlang::sym(perspective_col)
  perspective_col_chr <- rlang::as_string(perspective_col)

  if (!is.null(original_text_col)) {
    original_text_col <- rlang::sym(original_text_col)
  }
  if (!is.null(matched_pattern_col)) {
    matched_pattern_col <- rlang::sym(matched_pattern_col)
  }

  existing_perspective_chr <- if (perspective_col_chr %in% names(.data)) {
    as.character(.data[[perspective_col_chr]])
  } else {
    rep(NA_character_, nrow(.data))
  }

  outp_tb <- .data %>%
    dplyr::mutate(
      .working_chr         = as.character(!!source_col),
      .perspective_chr     = existing_perspective_chr,
      .matched_pattern_chr = NA_character_
    )

  for (perspective_chr in names(variants_ls)) {
    for (pattern_chr in variants_ls[[perspective_chr]]) {
      matched_lgl <- is.na(outp_tb$.perspective_chr) &
        stringr::str_detect(
          string  = stringr::str_to_lower(outp_tb$.working_chr),
          pattern = stringr::fixed(stringr::str_to_lower(pattern_chr))
        )

      outp_tb <- outp_tb %>%
        dplyr::mutate(
          .perspective_chr = dplyr::if_else(
            matched_lgl,
            perspective_chr,
            .data$.perspective_chr
          ),
          .matched_pattern_chr = dplyr::if_else(
            matched_lgl,
            pattern_chr,
            .data$.matched_pattern_chr
          )
        )
    }
  }

  if (!is.null(original_text_col)) {
    outp_tb <- outp_tb %>%
      dplyr::mutate(!!original_text_col := .data$.working_chr)
  }

  outp_tb <- outp_tb %>%
    dplyr::mutate(
      !!source_col := purrr::map2_chr(
        .data$.working_chr,
        .data$.matched_pattern_chr,
        function(text_chr, pattern_chr) {
          if (!is.na(pattern_chr)) {
            text_chr <- stringr::str_remove(
              string  = stringr::str_trim(text_chr),
              pattern = stringr::fixed(pattern_chr, ignore_case = TRUE)
            )
          }
          stringr::str_squish(text_chr)
        }
      ),
      !!perspective_col := .data$.perspective_chr
    )

  if (!is.null(matched_pattern_col)) {
    outp_tb <- outp_tb %>%
      dplyr::mutate(!!matched_pattern_col := .data$.matched_pattern_chr)
  }

  outp_tb %>%
    dplyr::select(-".working_chr", -".perspective_chr", -".matched_pattern_chr")
}

#' Extract CE probability and WTP threshold columns from a text column
#'
#' Applies [get_ce_probability()] across `source_col` and appends (or
#' overwrites) numeric columns storing the parsed probability of
#' cost-effectiveness and its associated willingness-to-pay threshold.
#'
#' @param .data A data frame or tibble.
#' @param source_col Unquoted column name containing free-text
#'   cost-effectiveness strings to parse.
#' @param prob_col Single character string naming the output probability column.
#'   Defaults to `"CE_Probability"`.
#' @param wtp_col Single character string naming the output WTP threshold
#'   column. Defaults to `"CE_Prob_WTP"`.
#' @param as_proportion_lgl Logical scalar. If `TRUE` (default), stores
#'   probabilities as proportions in `[0, 1]`; if `FALSE`, multiplies by `100`
#'   to store percentages in `[0, 100]`.
#'
#' @return `.data` with the numeric columns named by `prob_col` and `wtp_col`
#'   added or updated.
#' @keywords internal
transform_to_extract_ce_probability <- function(
    .data,
    source_col,
    prob_col = "CE_Probability",
    wtp_col  = "CE_Prob_WTP",
    as_proportion_lgl = TRUE
) {
  source_col <- rlang::ensym(source_col)
  prob_col   <- rlang::sym(prob_col)
  wtp_col    <- rlang::sym(wtp_col)

  parsed_ls <- purrr::map(
    as.character(dplyr::pull(.data, !!source_col)),
    get_ce_probability
  )
  prob_dbl <- purrr::map_dbl(parsed_ls, "prob")
  if (!isTRUE(as_proportion_lgl)) {
    prob_dbl <- prob_dbl * 100
  }

  .data %>%
    dplyr::mutate(
      !!prob_col := prob_dbl,
      !!wtp_col  := purrr::map_dbl(parsed_ls, "wtp")
    )
}

#' Extract Lower and Upper Confidence Interval Text Spans
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing confidence interval text.
#' @param lower_col Output column name for lower bound text.
#' @param upper_col Output column name for upper bound text.
#'
#' @return `.data` with `lower_col` and `upper_col` added.
#' @export
transform_to_extract_ci_text <- function(
    .data,
    source_col,
    lower_col = "CI_Lower_Text",
    upper_col = "CI_Upper_Text"
) {
  source_col <- rlang::ensym(source_col)
  lower_col  <- rlang::sym(lower_col)
  upper_col  <- rlang::sym(upper_col)

  ci_ls <- purrr::map(
    dplyr::pull(.data, !!source_col),
    get_confidence_interval
  )

  .data %>%
    dplyr::mutate(
      !!lower_col := purrr::map_chr(ci_ls, "lower"),
      !!upper_col := purrr::map_chr(ci_ls, "upper")
    )
}

#' Parse Numeric Values, Statuses, and Scale Multipliers From CI Bound Strings
#'
#' @param .data Data frame or tibble.
#' @param lower_text_col Unquoted column name containing lower bound text.
#' @param upper_text_col Unquoted column name containing upper bound text.
#'
#' @return `.data` with `CI_Lower_*` and `CI_Upper_*` status, value, and scale
#'   columns added.
#' @export
transform_to_extract_ci_values <- function(
    .data,
    lower_text_col = "CI_Lower_Text",
    upper_text_col = "CI_Upper_Text"
) {
  lower_text_col <- rlang::ensym(lower_text_col)
  upper_text_col <- rlang::ensym(upper_text_col)

  lower_ls <- purrr::map(dplyr::pull(.data, !!lower_text_col), get_numeric_result)
  upper_ls <- purrr::map(dplyr::pull(.data, !!upper_text_col), get_numeric_result)

  .data %>%
    dplyr::mutate(
      CI_Lower_Status      = purrr::map_chr(lower_ls, "status"),
      CI_Lower_Value       = purrr::map_dbl(lower_ls, "value"),
      CI_Lower_Value_Scale = purrr::map_chr(lower_ls, "scale"),
      CI_Upper_Status      = purrr::map_chr(upper_ls, "status"),
      CI_Upper_Value       = purrr::map_dbl(upper_ls, "value"),
      CI_Upper_Value_Scale = purrr::map_chr(upper_ls, "scale")
    )
}

#' Extract Incremental Cost Blocks and Numeric Values From Free Text
#'
#' Parses cost segments via [get_cost_blocks()] and [get_cost_details()],
#' filtering out cost-per-outcome ratio strings via [validate_is_cost_ratio()].
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing cost text.
#' @param cost_type_patterns_ls Named list of cost type regex patterns.
#' @param cost_terminator_patterns_chr Regex patterns terminating cost spans.
#' @param cost_direction_patterns_ls Named list of cost direction patterns.
#' @param scale_multipliers_dbl Named numeric vector of unit scale multipliers.
#'
#' @return Expanded tibble of extracted cost blocks and parsed values.
#' @export
transform_to_extract_costs <- function(
    .data,
    source_col,
    cost_type_patterns_ls,
    cost_terminator_patterns_chr,
    cost_direction_patterns_ls,
    scale_multipliers_dbl
) {
  source_col <- rlang::ensym(source_col)

  .data %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      Cost_Blocks = list(
        get_cost_blocks(
          text_chr                     = as.character(!!source_col),
          cost_type_patterns_ls        = cost_type_patterns_ls,
          cost_terminator_patterns_chr = cost_terminator_patterns_chr
        )
      )
    ) %>%
    dplyr::ungroup() %>%
    tidyr::unnest("Cost_Blocks") %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      Cost_Details = list(
        get_cost_details(
          cost_text_chr              = .data$Cost_Text,
          cost_direction_patterns_ls = cost_direction_patterns_ls,
          scale_multipliers_dbl      = scale_multipliers_dbl
        )
      )
    ) %>%
    dplyr::ungroup() %>%
    tidyr::unnest("Cost_Details") %>%
    dplyr::mutate(Is_Cost_Ratio = validate_is_cost_ratio(.data$Cost_Text)) %>%
    dplyr::filter(!.data$Is_Cost_Ratio) %>%
    dplyr::select(-"Is_Cost_Ratio")
}

#' Extract Outcome-Dimension-Specific Substrings From Multi-Dimension Text
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing statistic text.
#' @param result_dimension_patterns_ls Named list of outcome dimension regex patterns.
#' @param dimension_col Unquoted column name containing target dimension code.
#' @param detected_dimensions_col Unquoted column name containing all detected
#'   dimensions on the row.
#' @param dimension_separator_patterns_chr Regex separators splitting multiple
#'   dimensions within one sentence.
#' @param output_col Output column name for dimension-specific text.
#' @param result_status_patterns_ls Optional named list of qualitative status
#'   patterns.
#'
#' @return `.data` with `output_col` populated via [get_dimension_text()].
#' @export
transform_to_extract_dimension_text <- function(
    .data,
    source_col,
    result_dimension_patterns_ls,
    dimension_col                    = "Result_Dimension",
    detected_dimensions_col          = "Detected_Result_Dimensions",
    dimension_separator_patterns_chr = c("\\s+and\\s+", "\\s*&\\s*", "\\s*;\\s*"),
    output_col                       = "Dimension_Specific_Text",
    result_status_patterns_ls        = NULL
) {
  source_col              <- rlang::ensym(source_col)
  dimension_col           <- rlang::ensym(dimension_col)
  detected_dimensions_col <- rlang::ensym(detected_dimensions_col)
  output_col              <- rlang::ensym(output_col)

  .data %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      !!output_col := get_dimension_text(
        statistic_text_chr               = as.character(!!source_col),
        dimension_chr                    = as.character(!!dimension_col),
        detected_dimensions_chr          = as.character(!!detected_dimensions_col),
        dimension_separator_patterns_chr = dimension_separator_patterns_chr,
        result_dimension_patterns_ls     = result_dimension_patterns_ls,
        result_status_patterns_ls        = result_status_patterns_ls
      )
    ) %>%
    dplyr::ungroup()
}

#' Extract Point-Estimate Substring Preceding Confidence Intervals
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing result text.
#' @param output_col Output column name (default `"Point_Estimate_Text"`).
#'
#' @return `.data` with `output_col` populated via [get_point_estimate()].
#' @export
transform_to_extract_point_estimate_text <- function(
    .data,
    source_col,
    output_col = "Point_Estimate_Text"
) {
  source_col <- rlang::ensym(source_col)
  output_col <- rlang::sym(output_col)

  .data %>%
    dplyr::mutate(
      !!output_col := vapply(
        as.character(!!source_col),
        get_point_estimate,
        character(1L)
      )
    )
}

#' Detect Outcome Dimensions Across Multiple Text Columns
#'
#' @param .data Data frame or tibble.
#' @param source_cols Character vector or tidy-selection of column names to scan.
#' @param result_dimension_patterns_ls Named list of outcome dimension patterns.
#' @param output_col Output column name (default `"Detected_Result_Dimensions"`).
#'
#' @return `.data` with semicolon-delimited dimension codes in `output_col`.
#' @export
transform_to_extract_result_dimensions <- function(
    .data,
    source_cols,
    result_dimension_patterns_ls,
    output_col = "Detected_Result_Dimensions"
) {
  output_col      <- rlang::sym(output_col)
  source_cols_chr <- vapply(source_cols, rlang::as_name, character(1L))

  .data %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      .all_text_chr = paste(
        dplyr::c_across(dplyr::all_of(source_cols_chr)),
        collapse = " "
      ),
      !!output_col := get_detected_dimensions(
        text_chr                     = .data$.all_text_chr,
        result_dimension_patterns_ls = result_dimension_patterns_ls
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-".all_text_chr")
}

#' Classify Result Text Into Qualitative or Numeric Status Categories
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing result text.
#' @param output_col Output column name (default `"Result_Status"`).
#' @param result_status_patterns_ls Named list of qualitative status patterns
#'   (`Dominated`, `Dominant`, `Similar`).
#' @param numeric_patterns_chr Regex patterns identifying numeric point estimates.
#'
#' @return `.data` with `output_col` populated via [get_result_status()].
#' @export
transform_to_extract_result_status <- function(
    .data,
    source_col,
    output_col                = "Result_Status",
    result_status_patterns_ls = list(
      Dominated = c("dominated"),
      Dominant  = c("dominant"),
      Similar   = c(
        "no significant difference",
        "no significant differences",
        "non-inferior",
        "noninferior",
        "equivalent",
        "equivalence"
      )
    ),
    numeric_patterns_chr      = c("\\$\\s*[0-9]", "[-\u2212]?[0-9]+(?:\\.[0-9]+)?")
) {
  source_col <- rlang::ensym(source_col)
  output_col <- rlang::sym(output_col)

  .data %>%
    dplyr::mutate(
      !!output_col := purrr::map_chr(
        !!source_col,
        ~ get_result_status(
          text_chr                  = .x,
          result_status_patterns_ls = result_status_patterns_ls,
          numeric_patterns_chr      = numeric_patterns_chr
        )
      )
    )
}

#' Extract Numeric Point Estimate Value and Unit Scale From Result Text
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing point-estimate text.
#' @param status_col Retained for pipeline signature compatibility.
#' @param output_col Output column name for extracted numeric value.
#' @param scale_col Output column name for extracted unit scale (`"million"`,
#'   `"billion"`, or `""`).
#'
#' @return `.data` with `output_col` and `scale_col` populated via
#'   [get_numeric_result()].
#' @export
transform_to_extract_result_value <- function(
    .data,
    source_col,
    status_col = "Result_Status",
    output_col = "Result_Value",
    scale_col  = "Result_Value_Scale"
) {
  source_col  <- rlang::ensym(source_col)
  status_col  <- rlang::ensym(status_col)
  output_col  <- rlang::sym(output_col)
  scale_col   <- rlang::sym(scale_col)

  src_vec     <- as.character(dplyr::pull(.data, !!source_col))
  status_name <- rlang::as_name(status_col)
  status_vec  <- if (status_name %in% names(.data)) {
    as.character(dplyr::pull(.data, !!status_col))
  } else {
    rep("Numeric", length(src_vec))
  }

  values_ls <- purrr::map2(src_vec, status_vec, function(txt, st) {
    if (!is.na(st) && st != "Numeric") {
      return(list(status = st, value = NA_real_, scale = NA_character_))
    }
    get_numeric_result(txt)
  })

  .data %>%
    dplyr::mutate(
      !!output_col := purrr::map_dbl(values_ls, "value"),
      !!scale_col  := purrr::map_chr(values_ls, "scale")
    )
}

#' Extract Time-Horizon-Specific Result Substrings Into a List-Column
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing result text.
#' @param horizon_patterns_ls Named list of canonical time-horizon regex patterns.
#' @param output_col Output list-column name (default `"Temporal_Results"`).
#'
#' @return `.data` with list-column `output_col` populated via
#'   [get_temporal_results()].
#' @export
transform_to_extract_temporal_results <- function(
    .data,
    source_col,
    horizon_patterns_ls,
    output_col = "Temporal_Results"
) {
  source_col <- rlang::ensym(source_col)

  .data %>%
    dplyr::mutate(
      !!output_col := purrr::map(
        !!source_col,
        ~ get_temporal_results(.x, horizon_patterns_ls = horizon_patterns_ls)
      )
    )
}

#' Split Trailing Secondary Statistic Blocks Off Primary Result Text
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing result text.
#' @param trailing_text_col Output column name for detached trailing text.
#' @param section_patterns_chr Fixed header strings marking secondary blocks.
#'
#' @return `.data` with trailing text moved to `trailing_text_col`.
#' @export
transform_to_extract_trailing_text <- function(
    .data,
    source_col,
    trailing_text_col    = "CE_Trailing_Text",
    section_patterns_chr = c("Incremental NMB:", "ICER - ", "ICER:", "ROI:", "INMB")
) {
  source_col        <- rlang::ensym(source_col)
  trailing_text_col <- rlang::sym(trailing_text_col)
  src_col_chr       <- rlang::as_string(source_col)
  trail_col_chr     <- rlang::as_string(trailing_text_col)

  outp_tb <- .data
  outp_tb[[trail_col_chr]] <- NA_character_

  for (i in seq_len(nrow(outp_tb))) {
    txt_chr <- outp_tb[[src_col_chr]][i]
    if (is.na(txt_chr)) next

    locs_int <- integer()
    for (pattern_chr in section_patterns_chr) {
      loc_int <- stringr::str_locate(txt_chr, stringr::fixed(pattern_chr))[1L]
      if (!is.na(loc_int)) locs_int <- c(locs_int, loc_int)
    }

    if (length(locs_int) == 0L) next
    split_int <- min(locs_int)
    if (split_int < 25L) next

    outp_tb[[trail_col_chr]][i] <- stringr::str_squish(substr(txt_chr, split_int, nchar(txt_chr)))
    outp_tb[[src_col_chr]][i]   <- stringr::str_squish(substr(txt_chr, 1L, split_int - 1L))
  }

  outp_tb
}

#' Backfill Missing `Statistic_Type` From Pre-Item Header Text
#'
#' @param .data Data frame or tibble.
#' @param statistic_col Output column name for statistic type.
#' @param source_col Unquoted column name containing header text (default
#'   `CE_Pre_Item_Text`).
#'
#' @return `.data` with missing `statistic_col` entries inferred (`"ICER"`,
#'   `"ROI"`, `"INMB"`, `"NMB"`).
#' @export
transform_to_fill_statistic_type <- function(
    .data,
    statistic_col = "Statistic_Type",
    source_col    = CE_Pre_Item_Text
) {
  statistic_col <- rlang::sym(statistic_col)
  source_col    <- rlang::ensym(source_col)

  .data %>%
    dplyr::mutate(
      !!statistic_col := dplyr::case_when(
        !is.na(!!statistic_col) ~ as.character(!!statistic_col),
        stringr::str_detect(as.character(!!source_col), stringr::regex("ICER", ignore_case = TRUE))      ~ "ICER",
        stringr::str_detect(as.character(!!source_col), stringr::regex("\\bROI\\b", ignore_case = TRUE))  ~ "ROI",
        stringr::str_detect(as.character(!!source_col), stringr::regex("\\bBCR\\b|benefit[- ]cost\\s+ratio", ignore_case = TRUE)) ~ "BCR",
        stringr::str_detect(as.character(!!source_col), stringr::regex("\\bINMB\\b", ignore_case = TRUE)) ~ "INMB",
        stringr::str_detect(as.character(!!source_col), stringr::regex("\\bNMB\\b", ignore_case = TRUE))  ~ "NMB",
        TRUE ~ NA_character_
      )
    )
}

#' Flag & Drop Rows with Active Reviewer-vs-Algorithm CE Disagreement
#'
#' Reuses `compendium::add_ce_conflict_flags_tb()` (and `add_official_ce_qa_tb()`
#' when `CE_Algo_Fixed` has not yet been attached).
#'
#' @export
transform_to_filter_vc_conflicts_ls <- function(
    tb,
    cohort_1L                 = "Australia",
    algo_verdict_col_1L_chr   = c("CE_Algo_Fixed", "CE_Classification_Algo"),
    marginal_ce_policy_1L_chr = c("strict", "compatible"),
    conflict_scope_1L_chr     = c("comparison", "intervention")
) {
  algo_verdict_col_1L_chr   <- match.arg(algo_verdict_col_1L_chr)
  marginal_ce_policy_1L_chr <- match.arg(marginal_ce_policy_1L_chr)
  conflict_scope_1L_chr     <- match.arg(conflict_scope_1L_chr)

  if (nrow(tb) == 0L) {
    return(list(kept_tb = tb, dropped_tb = tibble::tibble()))
  }

  work_tb <- tb
  if (!(algo_verdict_col_1L_chr %in% names(work_tb))) {
    if (identical(algo_verdict_col_1L_chr, "CE_Algo_Fixed") &&
        exists("add_official_ce_qa_tb", mode = "function")) {
      work_tb <- add_official_ce_qa_tb(work_tb)
    }
    if (!(algo_verdict_col_1L_chr %in% names(work_tb))) {
      stop(
        sprintf(
          "[%s] Column `%s` not found after checking `add_official_ce_qa_tb()`. Attach `CE_Algo_Fixed` first or set `algo_verdict_col_1L_chr = \"CE_Classification_Algo\"`.",
          cohort_1L, algo_verdict_col_1L_chr
        ),
        call. = FALSE
      )
    }
  }

  flagged_tb <- add_ce_conflict_flags_tb(
    tb                        = work_tb,
    algo_verdict_col_1L_chr   = algo_verdict_col_1L_chr,
    marginal_ce_policy_1L_chr = marginal_ce_policy_1L_chr
  )

  if (identical(conflict_scope_1L_chr, "intervention")) {
    conflict_keys_tb <- flagged_tb %>%
      dplyr::filter(dplyr::coalesce(.data[["Active_Conflict_lgl"]], FALSE)) %>%
      dplyr::distinct(.data[["Paper_id"]], .data[[".comp_key_intv"]]) %>%
      dplyr::mutate(.drop_intv_lgl = TRUE)

    flagged_tb <- flagged_tb %>%
      dplyr::left_join(conflict_keys_tb, by = c("Paper_id", ".comp_key_intv")) %>%
      dplyr::mutate(.drop_row_lgl = dplyr::coalesce(.data[[".drop_intv_lgl"]], FALSE)) %>%
      dplyr::select(-dplyr::any_of(".drop_intv_lgl"))
  } else {
    flagged_tb <- dplyr::mutate(flagged_tb, .drop_row_lgl = dplyr::coalesce(.data[["Active_Conflict_lgl"]], FALSE))
  }

  dropped_tb <- flagged_tb %>%
    dplyr::filter(.data[[".drop_row_lgl"]]) %>%
    dplyr::mutate(Cohort = cohort_1L) %>%
    dplyr::select(dplyr::any_of(c(
      "Cohort", "Paper_id", "Author_Year", "Final_Intervention", "Final_Comparator",
      "Perspective", "CE_Classification_Reviewer", "CE_Algo_Verdict_Used",
      "CE_Algo_Allowable_Used", "Conflict_Type", "Active_Conflict_lgl"
    )))

  kept_tb <- flagged_tb %>%
    dplyr::filter(!.data[[".drop_row_lgl"]]) %>%
    dplyr::select(-dplyr::any_of(".drop_row_lgl"))

  list(kept_tb = kept_tb, dropped_tb = dropped_tb)
}

#' Flag Rows Requiring Multi-Dimension, Horizon, or Subgroup Expansion
#'
#' @param .data Data frame or tibble.
#' @param result_dimensions_col Unquoted column name of detected dimensions.
#' @param dimension_text_col Unquoted column name of result text to scan.
#' @param multi_dimension_patterns_chr Character vector of multi-dimension
#'   combinations requiring expansion.
#' @param horizon_patterns_ls Named list of time-horizon patterns.
#' @param subgroup_patterns_ls Named list of subgroup patterns.
#'
#' @return `.data` with boolean flags `Multi_Dimension_Result`,
#'   `Has_Multiple_Horizons`, `Needs_Horizon_Expansion`, and
#'   `Needs_Subgroup_Expansion`.
#' @export
transform_to_flag_complex_results <- function(
    .data,
    result_dimensions_col        = "Detected_Result_Dimensions",
    dimension_text_col           = "Dimension_Text",
    multi_dimension_patterns_chr = c(
      "QALY; DALY",
      "QALY; PSP",
      "QALY; RELAPSE",
      "DALY; MDE_DAY"
    ),
    horizon_patterns_ls          = list(
      `3-month`  = c("3-month", "3 month"),
      `6-month`  = c("6mth", "6-month", "6 month"),
      `1-year`   = c("1 year", "1-year", "1yr", "1 yr"),
      `31-year`  = c("31 year", "31-year")
    ),
    subgroup_patterns_ls         = list(
      Distress = c("high distress", "low distress")
    )
) {
  result_dimensions_col <- rlang::ensym(result_dimensions_col)
  dimension_text_col    <- rlang::ensym(dimension_text_col)

  horizon_patterns_chr  <- unique(unlist(horizon_patterns_ls, use.names = FALSE))
  subgroup_patterns_chr <- unique(unlist(subgroup_patterns_ls, use.names = FALSE))

  horizon_regex_chr  <- paste(horizon_patterns_chr, collapse = "|")
  subgroup_regex_chr <- paste(subgroup_patterns_chr, collapse = "|")

  .data %>%
    dplyr::mutate(
      Multi_Dimension_Result = as.character(!!result_dimensions_col) %in% multi_dimension_patterns_chr,
      Has_Multiple_Horizons  = dplyr::coalesce(
        stringr::str_count(
          stringr::str_to_lower(as.character(!!dimension_text_col)),
          stringr::regex(horizon_regex_chr, ignore_case = TRUE)
        ) > 1L,
        FALSE
      ),
      Needs_Horizon_Expansion  = .data$Has_Multiple_Horizons,
      Needs_Subgroup_Expansion = dplyr::coalesce(
        stringr::str_count(
          stringr::str_to_lower(as.character(!!dimension_text_col)),
          stringr::regex(subgroup_regex_chr, ignore_case = TRUE)
        ) > 1L,
        FALSE
      )
    )
}

#' Harmonize Planning Framework Categories and SPT Codes on Classification Tables
#'
#' Splits concatenated camel-case or pipe-delimited `Class_PF_Category` strings,
#' canonicalizes each token via [transform_to_normalized_pf_token()], and
#' standardizes `Class_SPT_Code` formatting.
#'
#' @param tb Tibble containing `Class_PF_Category` and `Class_SPT_Code`.
#'
#' @return Tibble with harmonized `Class_PF_Category` and `Class_SPT_Code`.
#' @export
transform_to_harmonize_pf_taxonomy <- function(tb) {
  pf_clean_chr <- vapply(tb[["Class_PF_Category"]], function(val_1L) {
    raw <- stringr::str_squish(dplyr::coalesce(as.character(val_1L), ""))
    if (!nzchar(raw) || raw %in% c("NA", "TBD", "Unspecified", "<NA>")) return(NA_character_)

    raw_split  <- stringr::str_replace_all(raw, "([a-z\\)])([A-Z])", "\\1 | \\2")
    tokens_chr <- unlist(stringr::str_split(raw_split, "\\s*\\|\\s*"))
    norm_chr   <- vapply(tokens_chr, transform_to_normalized_pf_token, character(1L))
    norm_chr   <- sort(unique(stats::na.omit(norm_chr)))

    if (length(norm_chr) == 0L) NA_character_ else paste(norm_chr, collapse = " | ")
  }, character(1L))

  tb %>%
    dplyr::mutate(
      Class_PF_Category = pf_clean_chr,
      Class_SPT_Code    = stringr::str_squish(as.character(.data[["Class_SPT_Code"]])),
      Class_SPT_Code    = dplyr::if_else(
        is.na(.data[["Class_SPT_Code"]]) | .data[["Class_SPT_Code"]] %in% c("", "NA"),
        NA_character_,
        .data[["Class_SPT_Code"]]
      ),
      Class_SPT_Code    = stringr::str_replace_all(
        .data[["Class_SPT_Code"]],
        c("^MIXED:" = "Mixed:", "\\bTF CBT\\b" = "TF-CBT")
      )
    )
}

#' Re-Aggregate Harmonized Cost-Effectiveness Menu Counts Across Canonical PF Labels
#'
#' Normalizes `PF_Category` via [transform_to_norm_pf_cat_chr()], collapses rows
#' sharing identical taxonomy keys, recomputes `N (%)` summary strings, and
#' preserves cohort count attributes.
#'
#' @param ce_tb Cost-effectiveness menu summary tibble.
#'
#' @return Re-aggregated menu tibble with preserved cohort attributes.
#' @export
transform_to_harmonized_ce_menu_tb <- function(ce_tb) {
  grp_vars_chr <- c("PF_Category", "Intervention_Type", "Intervention", "Disorder", "Severity", "Population")

  out_tb <- ce_tb %>%
    dplyr::mutate(PF_Category = transform_to_norm_pf_cat_chr(.data[["PF_Category"]])) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_vars_chr))) %>%
    dplyr::summarise(
      Aus_Papers             = max(.data[["Aus_Papers"]]),
      Aus_Total              = sum(.data[["Aus_Total"]]),
      Aus_CE_N               = sum(.data[["Aus_CE_N"]]),
      Aus_Not_CE_N           = sum(.data[["Aus_Not_CE_N"]]),
      Aus_Unc_N              = sum(.data[["Aus_Unc_N"]]),
      Intl_Papers            = max(.data[["Intl_Papers"]]),
      Intl_Total             = sum(.data[["Intl_Total"]]),
      Intl_CE_N              = sum(.data[["Intl_CE_N"]]),
      Intl_Not_CE_N          = sum(.data[["Intl_Not_CE_N"]]),
      Intl_Unc_N             = sum(.data[["Intl_Unc_N"]]),
      Nominated              = make_summary_of_extra_col(.data[["Nominated"]]),
      Specific_Interventions = make_summary_of_extra_col(.data[["Specific_Interventions"]], sep_1L = " || "),
      .groups                = "drop"
    ) %>%
    dplyr::mutate(
      Aus_Already_Assessed = .data[["Aus_Total"]] >= 1L,
      Aus_CE_Str           = make_formatted_n_pct(.data[["Aus_CE_N"]],      .data[["Aus_Total"]]),
      Aus_Not_CE_Str       = make_formatted_n_pct(.data[["Aus_Not_CE_N"]],  .data[["Aus_Total"]]),
      Aus_Unc_Str          = make_formatted_n_pct(.data[["Aus_Unc_N"]],     .data[["Aus_Total"]]),
      Intl_CE_Str          = make_formatted_n_pct(.data[["Intl_CE_N"]],     .data[["Intl_Total"]]),
      Intl_Not_CE_Str      = make_formatted_n_pct(.data[["Intl_Not_CE_N"]], .data[["Intl_Total"]]),
      Intl_Unc_Str         = make_formatted_n_pct(.data[["Intl_Unc_N"]],    .data[["Intl_Total"]])
    ) %>%
    dplyr::arrange(
      .data[["PF_Category"]],
      .data[["Intervention_Type"]],
      .data[["Intervention"]],
      .data[["Disorder"]],
      .data[["Severity"]],
      .data[["Population"]]
    )

  attr(out_tb, "unique_aus_total")  <- attr(ce_tb, "unique_aus_total")
  attr(out_tb, "unique_intl_total") <- attr(ce_tb, "unique_intl_total")
  attr(out_tb, "expanded_pf_cats")  <- attr(ce_tb, "expanded_pf_cats")
  out_tb
}

#' Transform CE verdict strings to normalized category labels
#'
#' @param verdict_chr Character vector of raw cost-effectiveness verdicts.
#' @return Character vector of normalized verdict labels.
#' @keywords internal
transform_to_norm_ce_verdict_chr <- function(verdict_chr) {
  s_chr <- stringr::str_squish(as.character(verdict_chr))
  dplyr::case_when(
    is.na(s_chr) | !nzchar(s_chr) ~ NA_character_,
    grepl("read paper and make judgement call", s_chr, ignore.case = TRUE) |
      grepl("^roi\\s*>\\s*1.*judgement", s_chr, ignore.case = TRUE) ~ "Judgement_Call",
    s_chr == "Marginally CE" ~ "Marginally CE",
    grepl("^CE(\\s|$|\\()", s_chr) ~ "CE",
    grepl("^Not CE(\\s|$|\\()", s_chr) ~ "Not CE",
    grepl("uncertain", s_chr, ignore.case = TRUE) ~ "Uncertain",
    TRUE ~ s_chr
  )
}

#' Normalize Intervention Subtype / SPT Token Strings
#'
#' Collapses placeholder values to `"General / Unspecified"`, maps `"Mixed:"`
#' combinations to `"Mixed"`, deduplicates same-base `+` variants (preferring
#' `"CBT+"` over `"CBT"`), and sorts multi-token strings alphabetically.
#'
#' @param vec Character vector of raw intervention type codes.
#'
#' @return Character vector of normalized intervention type strings.
#' @export
transform_to_norm_intv_type_chr <- function(vec) {
  vapply(as.character(vec), function(val) {
    if (is.na(val)) return("General / Unspecified")
    s <- stringr::str_squish(val)
    if (!nzchar(s) || stringr::str_to_lower(s) %in% c("na", "none", "none / na", "tbd", "unspecified", "general / unspecified", "general / none", "\u2014", "-")) {
      return("General / Unspecified")
    }
    if (stringr::str_detect(s, stringr::regex("(^|\\|\\s*)(mixed|miced)\\s*:", ignore_case = TRUE)) ||
        stringr::str_to_lower(s) == "mixed") {
      return("Mixed")
    }

    toks <- unlist(stringr::str_split(s, "\\s*[|,]\\s*"))
    toks <- stringr::str_squish(toks)
    toks <- toks[!is.na(toks) & nzchar(toks) & !stringr::str_to_lower(toks) %in% c("na", "none", "none / na", "tbd", "unspecified", "general / unspecified", "general / none", "\u2014", "-")]
    if (length(toks) == 0L) return("General / Unspecified")

    expanded_toks <- unlist(lapply(toks, function(tk) {
      parts <- unlist(stringr::str_split(tk, "\\s+"))
      if (length(parts) > 1L) {
        base_parts <- stringr::str_to_upper(stringr::str_replace_all(transform_to_strip_trailing_plus(parts), "[-_]+", " "))
        if (length(unique(base_parts)) == 1L) {
          return(parts)
        }
      }
      tk
    }))

    base_keys <- stringr::str_to_upper(stringr::str_replace_all(transform_to_strip_trailing_plus(expanded_toks), "[-_]+", " "))
    has_plus  <- stringr::str_ends(expanded_toks, stringr::fixed("+"))

    unique_bases <- unique(base_keys)
    collapsed_toks <- vapply(unique_bases, function(bk) {
      idx <- which(base_keys == bk)
      if (any(has_plus[idx])) {
        expanded_toks[idx[has_plus[idx]][1L]]
      } else {
        expanded_toks[idx[1L]]
      }
    }, character(1L), USE.NAMES = FALSE)

    if (length(collapsed_toks) > 1L) {
      collapsed_toks <- collapsed_toks[order(stringr::str_to_lower(collapsed_toks))]
    }
    paste(collapsed_toks, collapse = " | ")
  }, character(1L), USE.NAMES = FALSE)
}

#' Normalize Planning Framework Category Labels Against Target Taxonomy
#'
#' Maps raw or variant Planning Framework category labels onto canonical labels
#' and optionally aligns against `target_pf_cats_chr` using case-insensitive,
#' `&`/`and`-normalized, singularized, and acronym matching.
#'
#' @param vec Character vector of Planning Framework category strings.
#' @param target_pf_cats_chr Optional character vector of target canonical PF
#'   category labels.
#'
#' @return Character vector of canonical PF category labels.
#' @export
transform_to_norm_pf_cat_chr <- function(vec, target_pf_cats_chr = character()) {
  norm_and <- function(x) stringr::str_squish(stringr::str_replace_all(stringr::str_to_lower(x), "\\s*&\\s*", " and "))

  target_clean_chr <- unique(stringr::str_squish(as.character(target_pf_cats_chr)))
  target_clean_chr <- target_clean_chr[!is.na(target_clean_chr) & nzchar(target_clean_chr)]
  target_low_chr   <- norm_and(target_clean_chr)
  target_sing_chr  <- stringr::str_remove(target_low_chr, "s$")

  vapply(as.character(vec), function(val) {
    s     <- stringr::str_squish(val)
    s_low <- norm_and(s)

    if (is.na(s) || !nzchar(s) ||
        s_low %in% c("na", "ns", "unsure", "unknown", "uncertain", "not sure",
                     "other", "other multi", "other muti",
                     "unspecified", "general / unspecified", "none", "none / na")) {
      return("Other")
    }

    if (s_low %in% c("other structured/lifestyle interventions",
                     "other structured / lifestyle interventions")) {
      return("Other Structured / Lifestyle Interventions")
    }
    if (s_low %in% c("support and rehabilitation",
                     "support and rehabilitation services",
                     "support and rehabilitation services (individual)")) {
      return("Support and Rehabilitation Services")
    }
    if (s_low %in% c("care coordination and liaison",
                     "care coordination and liaison services",
                     "care coordination and liason services",
                     "care coordination and liaison consultation")) {
      return("Care Coordination and Liaison Services")
    }
    if (stringr::str_starts(s_low, "non-acute extended treatment")) {
      return("Non-Acute Extended Treatment and Rehabilitation Services")
    }
    if (s_low %in% c("sub-acute services (step up and step down)",
                     "sub-acute services (step up / step down)",
                     "sub-acute services (step up/step down)",
                     "sub-acute services (step up",
                     "step down)")) {
      return("Sub-Acute Services (Step Up / Step Down)")
    }
    if (s_low == "family and carer support (group-based)") {
      return("Family and Carer Support")
    }
    if (s_low == "structured psychoeducation") {
      return("Structured Psychoeducation for help-seeking")
    }

    if (length(target_clean_chr) > 0L) {
      exact_idx <- match(s_low, target_low_chr)
      if (!is.na(exact_idx)) return(target_clean_chr[exact_idx])

      sing_idx <- match(stringr::str_remove(s_low, "s$"), target_sing_chr)
      if (!is.na(sing_idx)) return(target_clean_chr[sing_idx])

      if (s_low == "spt") {
        spt_hits <- which(stringr::str_detect(target_low_chr, "^(structured\\s+)?psychological\\s+therap"))
        if (length(spt_hits) > 0L) return(target_clean_chr[spt_hits[1L]])
      }

      if (s_low %in% c("consultation liaison", "consultation-liaison")) {
        cl_hits <- which(target_low_chr == "consultation liaison")
        if (length(cl_hits) > 0L) return(target_clean_chr[cl_hits[1L]])
      }
    }

    s
  }, character(1L), USE.NAMES = FALSE)
}

#' Normalize Cost or Outcome Confidence Interval Boundary Status Strings
#'
#' @param status_chr Character vector of raw boundary status labels.
#' @param metric_role_chr Either `"cost"` or `"outcome"`.
#'
#' @return Character vector of canonical boundary statuses (`"Cost saving"`,
#'   `"Cost increasing"`, `"Superior"`, `"Inferior"`, `"Numeric"`, or `NA`).
#' @export
transform_to_normalize_metric_boundary <- function(
    status_chr,
    metric_role_chr = c("cost", "outcome")
) {
  metric_role_chr <- match.arg(metric_role_chr)
  low_chr <- stringr::str_to_lower(dplyr::coalesce(status_chr, ""))

  if (metric_role_chr == "cost") {
    return(dplyr::case_when(
      low_chr %in% c("cost saving", "cost-saving")         ~ "Cost saving",
      low_chr %in% c("cost increasing", "cost-increasing") ~ "Cost increasing",
      status_chr == "Numeric"                              ~ "Numeric",
      TRUE                                                 ~ NA_character_
    ))
  }

  dplyr::case_when(
    low_chr %in% c("superior") ~ "Superior",
    low_chr %in% c("inferior") ~ "Inferior",
    status_chr == "Numeric"    ~ "Numeric",
    TRUE                       ~ NA_character_
  )
}

#' Standardize Time Horizon Labels on a Data Frame
#'
#' @param .data Data frame or tibble.
#' @param source_col Unquoted column name containing time horizons (default
#'   `"Time_Horizon"`).
#' @param horizon_patterns_ls Named list of canonical time-horizon patterns.
#'
#' @return `.data` with normalized `source_col` via [get_normalized_horizon()].
#' @export
transform_to_normalize_time_horizons <- function(
    .data,
    source_col          = "Time_Horizon",
    horizon_patterns_ls
) {
  source_col <- rlang::ensym(source_col)

  .data %>%
    dplyr::mutate(
      !!source_col := purrr::map_chr(
        !!source_col,
        ~ get_normalized_horizon(.x, horizon_patterns_ls)
      )
    )
}

#' Canonicalize Intervention Description Category Codes
#'
#' @param code_vec Character vector of raw intervention description codes.
#'
#' @return Character vector of canonical title-cased intervention description
#'   codes.
#' @export
transform_to_normalized_inter_desc_code <- function(code_vec) {
  x <- stringr::str_squish(as.character(code_vec))
  x <- dplyr::if_else(is.na(x) | x %in% c("", "NA", "TBD", "Unspecified"), NA_character_, x)
  key <- stringr::str_to_lower(x)

  dplyr::case_when(
    is.na(key)                                 ~ NA_character_,
    key == "collaborative care"                ~ "Collaborative care",
    key == "support services"                  ~ "Support services",
    key == "screening and assessment"          ~ "Screening and assessment",
    key == "complementary/lifestyle therapy"   ~ "Complementary/Lifestyle therapy",
    key == "training for health professionals" ~ "Training for health professionals",
    key == "cognitive training"                ~ "Cognitive training",
    key == "stepped care"                      ~ "Stepped care",
    key == "service model"                     ~ "Service model",
    key == "multicomponent"                    ~ "Multicomponent",
    key == "psychotherapy"                     ~ "Psychotherapy",
    key == "psychoeducation"                   ~ "Psychoeducation",
    key == "parenting"                         ~ "Parenting",
    key == "rehabilitation"                    ~ "Rehabilitation",
    key == "neuromodulation"                   ~ "Neuromodulation",
    TRUE                                       ~ x
  )
}

#' Canonicalize a Single Planning Framework Taxonomy Token
#'
#' @param tok_1L_chr Scalar character token representing one Planning Framework
#'   category.
#'
#' @return Canonical Planning Framework category label (or `NA_character_`).
#' @export
transform_to_normalized_pf_token <- function(tok_1L_chr) {
  x <- stringr::str_squish(dplyr::coalesce(as.character(tok_1L_chr), ""))
  if (!nzchar(x) || x %in% c("NA", "TBD", "Unspecified", "<NA>")) return(NA_character_)

  key <- stringr::str_to_lower(x)
  key <- stringr::str_replace_all(key, "\\s*&\\s*", " and ")
  key <- stringr::str_squish(key)

  dplyr::case_when(
    key %in% c("structured psychological therapies (spt)", "structured psychological therapies", "spt") ~
      "Structured Psychological Therapies (SPT)",
    key %in% c("primary care", "primary care team", "primary care teams") ~
      "Primary Care",
    key %in% c("clinical community treatment team", "clinical community treatment teams") ~
      "Clinical Community Treatment Teams",
    key %in% c("other structured / lifestyle interventions", "other structured/lifestyle interventions") ~
      "Other Structured / Lifestyle Interventions",
    key %in% c("screen and guide", "screen and guide treatment") ~
      "Screen & Guide",
    key %in% c("support and rehabilitation services", "support and rehabilitation services (individual)") ~
      "Support and Rehabilitation Services",
    # key %in% c("support and rehabilitation services (individual)") ~
    #   "Support and Rehabilitation Services (Individual)",
    key %in% c("family and carer support", "family and carer support (group-based)") ~
      "Family and Carer Support",
    key %in% c("acute inpatient services (hospital)") ~
      "Acute Inpatient Services (Hospital)",
    key %in% c("peer work") ~
      "Peer Work",
    key %in% c("consultation liaison") ~
      "Consultation Liaison",
    key %in% c("care coordination and liaison services") ~
      "Care Coordination and Liaison Services",
    key %in% c("acute care teams", "acute care team") ~
      "Acute Care Teams",
    key %in% c("day programs", "day program") ~
      "Day Programs",
    key %in% c("sub-acute services (residential)") ~
      "Sub-Acute Services (Residential)",
    key %in% c("sub-acute services (hospital)") ~
      "Sub-Acute Services (Hospital)",
    stringr::str_detect(key, "^sub-acute services \\(step") ~
      "Sub-Acute Services (Step Up / Step Down)",
    stringr::str_detect(key, "^non-acute extended treatment") ~
      "Non-Acute Extended Treatment and Rehabilitation Services",
    stringr::str_detect(key, "^mass promotion of help-seeking") ~
      "Mass Promotion of Help-Seeking Attitudes and Behaviours",
    key %in% c("other multi") ~
      "Other Multi",
    TRUE ~ x
  )
}

#' Parse a Two-Column Excel Codebook Sheet Into Domain-Normalized Lookup Rows
#'
#' @param xlsx_1L Path to the Excel workbook containing the codebook sheet.
#' @param sheet_1L Sheet name or index to parse.
#'
#' @return Tibble with columns `Raw_Section`, `Domain`, `Code`, `Code_Norm`, and
#'   `Label`.
#' @export
transform_to_parse_codebook <- function(xlsx_1L, sheet_1L) {
  raw_tb <- readxl::read_excel(
    path      = xlsx_1L,
    sheet     = sheet_1L,
    skip      = 0L,
    col_names = FALSE
  )

  col1_chr <- dplyr::na_if(stringr::str_squish(as.character(raw_tb[[1L]])), "")
  col2_chr <- if (ncol(raw_tb) >= 2L) dplyr::na_if(stringr::str_squish(as.character(raw_tb[[2L]])), "") else rep(NA_character_, nrow(raw_tb))

  tibble::tibble(col1 = col1_chr, col2 = col2_chr) %>%
    dplyr::filter(!(is.na(.data[["col1"]]) & is.na(.data[["col2"]]))) %>%
    dplyr::filter(!(
      stringr::str_to_lower(dplyr::coalesce(.data[["col1"]], "")) == "code" &
        stringr::str_to_lower(dplyr::coalesce(.data[["col2"]], "")) %in% c("meaning", "description", "definition", "label")
    )) %>%
    dplyr::mutate(
      is_banner   = !is.na(.data[["col1"]]) & is.na(.data[["col2"]]),
      Raw_Section = dplyr::if_else(.data[["is_banner"]], .data[["col1"]], NA_character_)
    ) %>%
    tidyr::fill("Raw_Section", .direction = "down") %>%
    dplyr::filter(!.data[["is_banner"]], !is.na(.data[["col1"]]), !is.na(.data[["col2"]])) %>%
    dplyr::transmute(
      Raw_Section = dplyr::coalesce(.data[["Raw_Section"]], "General / Coding Rules"),
      Domain = dplyr::case_when(
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "subcat|spt|therap|intervention") ~ "Intervention Type",
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "pop.*age|age")                   ~ "Population",
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "pop")                            ~ "Population (Other)",
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "disorder|diag|condition")        ~ "Disorder",
        stringr::str_detect(stringr::str_to_lower(.data[["Raw_Section"]]), "sever")                          ~ "Severity",
        TRUE                                                                                                 ~ "General / Coding Rules"
      ),
      Code      = .data[["col1"]],
      Code_Norm = stringr::str_to_upper(stringr::str_replace_all(transform_to_strip_trailing_plus(.data[["col1"]]), "[-_]+", " ")),
      Label     = .data[["col2"]]
    ) %>%
    dplyr::distinct(.data[["Domain"]], .data[["Code_Norm"]], .keep_all = TRUE)
}

#' Resolve `Final_Perspective` From Result-Level and Study-Level Perspectives
#'
#' @param .data Data frame or tibble.
#' @param result_perspective_col Name of the result-level perspective column.
#' @param study_perspective_col Name of the study-level perspective column.
#' @param perspective_normalization_ls Named list mapping canonical perspectives
#'   to string variants.
#'
#' @return `.data` with `Final_Perspective` resolved (`"Unspecified_Multi_Perspective"`
#'   when multiple study perspectives exist without a result-level label).
#' @export
transform_to_resolved_perspectives <- function(
    .data,
    result_perspective_col = "Result_Perspective",
    study_perspective_col  = "Study_Perspective",
    perspective_normalization_ls
) {
  res_sym   <- rlang::sym(result_perspective_col)
  study_sym <- rlang::sym(study_perspective_col)

  .data %>%
    dplyr::mutate(
      .study_persp_ls = purrr::map(
        as.character(!!study_sym),
        ~ get_study_perspective_blocks(
          perspective_chr              = .x,
          perspective_normalization_ls = perspective_normalization_ls
        )$Expanded_Perspective
      ),
      .n_study_persp_int = purrr::map_int(.data$.study_persp_ls, length),
      Final_Perspective = dplyr::case_when(
        !is.na(!!res_sym) & !!res_sym != "" ~ as.character(!!res_sym),
        .data$.n_study_persp_int == 1L      ~ purrr::map_chr(.data$.study_persp_ls, 1L),
        .data$.n_study_persp_int > 1L       ~ "Unspecified_Multi_Perspective",
        TRUE                                ~ NA_character_
      )
    ) %>%
    dplyr::select(-".study_persp_ls", -".n_study_persp_int")
}

#' Coalesce and Unit-Scale Final Point Estimates, Confidence Bounds, and Text
#'
#' Combines expanded, categorical, and base extraction tiers into
#' `Final_Result_Status`, `Final_Result_Value`, `CI_Lower_Value_Adjusted`,
#' `CI_Upper_Value_Adjusted`, and `Final_Result_Text` using
#' [make_scaled_numeric_values()].
#'
#' @param .data Data frame or tibble containing extracted status, value, scale,
#'   and CI columns.
#' @param scale_multipliers_dbl Named numeric vector mapping scale names (e.g.,
#'   `"million"`, `"billion"`) to multipliers.
#'
#' @return `.data` with coalesced and unit-scaled final result columns.
#' @export
transform_to_scaled_final_results <- function(
    .data,
    scale_multipliers_dbl
) {
  .data %>%
    dplyr::mutate(
      Final_Result_Value_Raw = dplyr::case_when(
        !is.na(.data$Expanded_Result_Status)    ~ .data$Expanded_Result_Value,
        !is.na(.data$Categorical_Result_Status) ~ .data$Categorical_Result_Value,
        TRUE                                    ~ .data$Result_Value
      ),
      Final_Result_Value_Scale = dplyr::case_when(
        !is.na(.data$Expanded_Result_Status)    ~ .data$Expanded_Result_Value_Scale,
        !is.na(.data$Categorical_Result_Status) ~ .data$Categorical_Result_Value_Scale,
        TRUE                                    ~ .data$Result_Value_Scale
      ),
      Final_Result_Value_Scale = dplyr::coalesce(
        .data$Expanded_Result_Value_Scale,
        .data$Categorical_Result_Value_Scale,
        .data$Result_Value_Scale
      ),
      Final_Result_Value = make_scaled_numeric_values(
        values_dbl            = .data$Final_Result_Value_Raw,
        scales_chr            = .data$Final_Result_Value_Scale,
        scale_multipliers_dbl = scale_multipliers_dbl
      ),
      .pt_mult_tmp = dplyr::coalesce(unname(scale_multipliers_dbl[.data$Final_Result_Value_Scale]), 1),
      .ci_lo_scale_eff = dplyr::if_else(
        (is.na(.data$CI_Lower_Value_Scale) | !nzchar(.data$CI_Lower_Value_Scale)) &
          !is.na(.data$Final_Result_Value_Scale) & nzchar(.data$Final_Result_Value_Scale) &
          .data$.pt_mult_tmp > 1 & !is.na(.data$CI_Lower_Value) & abs(.data$CI_Lower_Value) < .data$.pt_mult_tmp,
        .data$Final_Result_Value_Scale,
        .data$CI_Lower_Value_Scale
      ),
      .ci_hi_scale_eff = dplyr::if_else(
        (is.na(.data$CI_Upper_Value_Scale) | !nzchar(.data$CI_Upper_Value_Scale)) &
          !is.na(.data$Final_Result_Value_Scale) & nzchar(.data$Final_Result_Value_Scale) &
          .data$.pt_mult_tmp > 1 & !is.na(.data$CI_Upper_Value) & abs(.data$CI_Upper_Value) < .data$.pt_mult_tmp,
        .data$Final_Result_Value_Scale,
        .data$CI_Upper_Value_Scale
      ),
      CI_Lower_Value_Adjusted = make_scaled_numeric_values(
        values_dbl            = .data$CI_Lower_Value,
        scales_chr            = .data$.ci_lo_scale_eff,
        scale_multipliers_dbl = scale_multipliers_dbl
      ),
      CI_Upper_Value_Adjusted = make_scaled_numeric_values(
        values_dbl            = .data$CI_Upper_Value,
        scales_chr            = .data$.ci_hi_scale_eff,
        scale_multipliers_dbl = scale_multipliers_dbl
      ),
      Final_Result_Text = dplyr::coalesce(
        .data$Expanded_Dimension_Text,
        .data$Categorical_Result_Text,
        .data$Point_Estimate_Text
      )
    ) %>%
    dplyr::select(-".pt_mult_tmp", -".ci_lo_scale_eff", -".ci_hi_scale_eff")
}

#' Capitalize the First Character of Non-Empty Strings
#'
#' @param x Character vector.
#'
#' @return Character vector with the first character upper-cased.
#' @export
transform_to_sentence_cap <- function(x) {
  ifelse(
    nzchar(x),
    paste0(stringr::str_to_upper(stringr::str_sub(x, 1L, 1L)), stringr::str_sub(x, 2L)),
    x
  )
}

#' Split Multi-Category Slash-Delimited PF Strings Into Pipe-Delimited Tokens
#'
#' Protects internal slashes within single Planning Framework category names
#' (such as `"Other Structured / Lifestyle Interventions"` and
#' `"Sub-Acute Services (Step Up / Step Down)"`) before converting multi-category
#' `"/"` separators into `" | "`.
#'
#' @param vec Character vector of slash-delimited PF category strings.
#'
#' @return Character vector with multi-category delimiters replaced by `" | "`.
#' @export
transform_to_split_pf_categories_chr <- function(vec) {
  x <- as.character(vec)

  prot_other_1L <- "Other Structured__SLASH__Lifestyle Interventions"
  prot_step_1L  <- "Sub-Acute Services (Step Up__SLASH__Step Down)"

  x <- stringr::str_replace_all(
    x,
    stringr::regex("Other\\s+Structured\\s*/\\s*Lifestyle\\s+Interventions", ignore_case = TRUE),
    prot_other_1L
  )
  x <- stringr::str_replace_all(
    x,
    stringr::regex("Sub-Acute\\s+Services\\s*\\(\\s*Step\\s+Up\\s*/\\s*Step\\s+Down\\s*\\)", ignore_case = TRUE),
    prot_step_1L
  )
  x <- stringr::str_replace_all(x, "\\(([^()]+)\\)", function(m) {
    stringr::str_replace_all(m, "/", "__SLASH__")
  })

  x <- stringr::str_replace_all(x, "\\s*/\\s*", " | ")

  x <- stringr::str_replace_all(x, stringr::fixed("__SLASH__"), "/")
  x <- stringr::str_replace_all(x, stringr::fixed(prot_other_1L), "Other Structured / Lifestyle Interventions")
  x <- stringr::str_replace_all(x, stringr::fixed(prot_step_1L),  "Sub-Acute Services (Step Up / Step Down)")
  x
}

#' Strip Known Category Header Prefixes Before Colon Delimiters
#'
#' @param desc_chr Character vector of intervention or comparator descriptions.
#' @param extra_prefixes_chr Optional character vector of extra category prefix
#'   labels to strip.
#'
#' @return Cleaned character vector with leading category prefixes removed.
#' @export
transform_to_strip_category_prefix <- function(desc_chr, extra_prefixes_chr = character()) {
  if (length(desc_chr) == 0L) return(desc_chr)

  known_prefixes_chr <- c(
    "service model", "service models", "care pathway", "care pathways",
    "psychotherapy", "psychological therapy", "psychological therapies",
    "psychological intervention", "psychological interventions",
    "psychological group intervention", "psychosocial intervention",
    "psychosocial support", "stepped care", "collaborative care",
    "primary care setting", "primary care", "secondary care setting",
    "inpatient setting", "outpatient setting", "community setting",
    "school setting", "workplace setting", "digital / e-health",
    "digital health", "e-health", "ehealth", "telehealth", "telemedicine",
    "lifestyle therapy", "lifestyle intervention", "exercise",
    "physical activity", "psychoeducation", "peer support", "peer work",
    "case management", "care coordination", "screening", "case-finding",
    "prevention", "early intervention", "rehabilitation",
    "vocational support", "supported employment", "family therapy",
    "parenting intervention", "policy/guideline reform",
    "policy / guideline reform", "guideline reform", "workforce training",
    "pharmacotherapy", "neuromodulation", "iapt services", "camhs",
    "multicomponent", "other"
  )

  extra_clean_chr <- extra_prefixes_chr %>%
    as.character() %>%
    stringr::str_squish() %>%
    stringr::str_to_lower()
  extra_clean_chr <- extra_clean_chr[!is.na(extra_clean_chr) & nzchar(extra_clean_chr) & !extra_clean_chr %in% c("na", "unspecified", "mixed")]

  all_known_chr <- unique(c(known_prefixes_chr, extra_clean_chr))

  vapply(desc_chr, function(txt) {
    if (is.na(txt) || !nzchar(txt)) return(txt)
    m <- stringr::str_match(txt, "^(\\(?\\d{1,2}\\)?[\\.)]\\s*)?([^:]{2,90}?)\\s*:\\s*(.+)$")
    if (is.na(m[1L, 1L])) return(txt)

    arm_prefix_1L <- dplyr::coalesce(m[1L, 2L], "")
    cand_label_1L <- stringr::str_squish(m[1L, 3L])
    cand_low_1L   <- stringr::str_to_lower(cand_label_1L)
    rest_1L       <- stringr::str_squish(m[1L, 4L])

    is_cat_prefix <- cand_low_1L %in% all_known_chr ||
      stringr::str_detect(cand_low_1L, "^training for health professionals\\b") ||
      stringr::str_detect(cand_low_1L, "^(primary|secondary|tertiary|inpatient|outpatient|community|school|workplace)\\s+care\\b") ||
      stringr::str_detect(cand_low_1L, "\\b(setting|service model|guideline reform)\\b$")

    if (is_cat_prefix && nzchar(rest_1L)) {
      paste0(arm_prefix_1L, transform_to_sentence_cap(rest_1L))
    } else {
      txt
    }
  }, character(1L), USE.NAMES = FALSE)
}

#' Strip Leading Arm Index Numbers `(1)`, `1)`, or `1.` From Descriptions
#'
#' @param desc_chr Character vector of intervention or comparator descriptions.
#'
#' @return Cleaned character vector with leading arm indices removed and first
#'   character capitalized.
#' @export
transform_to_strip_leading_arm_num <- function(desc_chr) {
  vapply(desc_chr, function(txt) {
    if (is.na(txt) || !nzchar(txt)) return(txt)
    cleaned <- txt %>%
      stringr::str_squish() %>%
      stringr::str_remove("^\\(?\\d{1,2}\\)\\s*") %>%
      stringr::str_remove("^\\d{1,2}\\.\\s+") %>%
      stringr::str_squish()
    transform_to_sentence_cap(cleaned)
  }, character(1L), USE.NAMES = FALSE)
}

#' Strip Trailing `"+"` Suffix From Intervention or Disorder Codes
#'
#' @param x Character vector of code strings.
#'
#' @return Character vector with trailing `"+"` removed where present.
#' @export
transform_to_strip_trailing_plus <- function(x) {
  dplyr::if_else(
    stringr::str_ends(x, stringr::fixed("+")),
    stringr::str_sub(x, 1L, -2L),
    x
  )
}

#' Transform technical reconciliation triage labels into plain-English reviewer guidance
#' @description Adds readable `Action Needed By` and `Plain-English Explanation`
#'   columns to a Tab 9C reconciliation table so reviewers can filter to items
#'   requiring clinical/summary checks while hiding internal data-import notes.
#' @param triage_tb Tibble from `reconcile_tagged_ls` (returns unchanged if empty
#'   or if `Triage_Bucket` / `Owner` columns are not present).
#' @return `triage_tb` with plain-English columns prepended before technical details.
#' @export
transform_triage_plain_english_tb <- function(triage_tb) {
  if (!is.data.frame(triage_tb) || nrow(triage_tb) == 0L) return(triage_tb)
  if (!all(c("Triage_Bucket", "Owner") %in% names(triage_tb))) return(triage_tb)

  bkt_raw <- dplyr::coalesce(as.character(triage_tb[["Triage_Bucket"]]), "")
  own_raw <- dplyr::coalesce(as.character(triage_tb[["Owner"]]), "")
  bkt_low <- tolower(trimws(bkt_raw))
  own_low <- tolower(trimws(own_raw))

  action_by_chr <- dplyr::case_when(
    grepl("review\\s+summary|check\\s+summary", own_low) ~ "Review team (confirm summary count)",
    grepl("document\\s+rule", own_low)                   ~ "Methods note only (no edit needed)",
    grepl("upstream", own_low)                           ~ "Data team (import fix - no reviewer action)",
    grepl("pending|unreviewed|^\\z", own_low, perl = TRUE) ~ "Review team (new / unreviewed difference)",
    TRUE                                                 ~ "Review team (general check)"
  )

  plain_chr <- dplyr::case_when(
    grepl("label-collision", bkt_low) ~
      "Multiple evaluations in this study shared the same intervention name and were collapsed into one row during automated import.",
    grepl("unsplit\\s+upstream", bkt_low) ~
      "Several comparisons were recorded in one spreadsheet cell and have not yet been split into separate rows during import.",
    grepl("h2h\\s+counted", bkt_low) ~
      "Head-to-head comparison between two active treatments: counted in the Summary Sheet, excluded by the one-result-per-intervention rule.",
    grepl("umbrella", bkt_low) & grepl("h2h", bkt_low) ~
      "A study overview row and a head-to-head comparison were counted alongside individual interventions during automated import.",
    grepl("umbrella", bkt_low) & grepl("null-arm|ref-arm", bkt_low) ~
      "A study overview row and a control-vs-control contrast were counted alongside individual interventions during automated import.",
    grepl("umbrella", bkt_low) & grepl("contrast\\s+split", bkt_low) ~
      "A study overview row was counted during import, and a multi-comparator study may need its Summary Sheet count confirmed.",
    grepl("umbrella|perspective-fragment", bkt_low) ~
      "A study-level overview description row was accidentally counted as an extra evaluation during automated import.",
    grepl("h2h\\s+leak", bkt_low) ~
      "A head-to-head comparison used an abbreviated arm name and was not automatically filtered out.",
    grepl("reference-arm", bkt_low) ~
      "A contrast between two usual-care/control arms was counted as an active intervention during automated import.",
    grepl("summary\\s+under-count", bkt_low) ~
      "The Extended Sheet lists more comparisons for this study than were tallied in the Summary Sheet - please confirm the intended count.",
    grepl("subgroup|preference-match", bkt_low) ~
      "Subgroup or preference-matched comparisons appear as separate rows in the Extended Sheet; confirm whether they should be counted separately.",
    grepl("pairwise\\s+sequential", bkt_low) ~
      "Sequential treatment contrasts appear as separate rows in the Extended Sheet; confirm how many belong in the Summary Sheet count.",
    grepl("pooled\\s+2\\s+trials", bkt_low) ~
      "Two pooled trials appear separately in the Extended Sheet; confirm whether the Summary Sheet intended one combined count or two.",
    grepl("unreviewed|new\\s+diff|^\\z", bkt_low, perl = TRUE) ~
      "Difference not yet classified - check the Summary Sheet count against the Extended Sheet rows for this study.",
    TRUE ~ bkt_raw
  )

  triage_tb |>
    dplyr::mutate(
      `Action Needed By`          = action_by_chr,
      `Plain-English Explanation` = plain_chr
    ) |>
    dplyr::relocate("Action Needed By", "Plain-English Explanation", .before = "Triage_Bucket")
}

#' Transform CE verdict codes into consistent plain labels
#' @param x Character vector of CE verdicts.
#' @param short_lgl Logical; apply `verdict_short_map_chr` abbreviations for compact displays.
#' @param verdict_short_map_chr Optional named character vector mapping case-insensitive regex
#'   patterns (names) to short display labels (values) when `short_lgl = TRUE`.
#' @return Plain-English verdict vector.
#' @export
transform_verdict_label_chr <- function(x,
                                        short_lgl             = FALSE,
                                        verdict_short_map_chr = c(
                                          "read paper and make judgement call" = "ROI > 1 (Judgement call)"
                                        )) {
  z <- stringr::str_squish(as.character(x))
  out <- ifelse(is.na(z) | !nzchar(z), "Not scored / blank", z)
  if (isTRUE(short_lgl) && !is.null(verdict_short_map_chr) && length(verdict_short_map_chr) > 0L) {
    pats <- names(verdict_short_map_chr)
    for (i in seq_along(verdict_short_map_chr)) {
      hit <- grepl(pats[i], out, ignore.case = TRUE)
      out[hit] <- unname(verdict_short_map_chr[i])
    }
  }
  out
}

#' Apply Manual Field-Level Quality Assurance Overrides to the Master Table
#'
#' Overwrites specified fields on matching `(Paper_id, Perspective,
#' Time_Horizon, Outcome_Measure, Final_Intervention, Final_Comparator)` slices
#' and stamps the corresponding `*_Source` provenance column as
#' `"QA_Override"`.
#'
#' @param master_ci_tb Master evaluation tibble with confidence intervals.
#' @param overrides_tb Tibble of override instructions containing `Paper_id`,
#'   `Field_Name`, `Override_Value`, and optional slice filter columns.
#'
#' @return Updated master evaluation tibble.
#' @export
transform_with_he_qa_overrides <- function(master_ci_tb, overrides_tb) {
  if (is.null(overrides_tb) || nrow(overrides_tb) == 0L) return(master_ci_tb)

  out_tb <- master_ci_tb
  has_comp_col <- "Final_Comparator" %in% names(overrides_tb)
  has_scale_col <- "Override_Scale" %in% names(overrides_tb)
  if (has_scale_col && !"Cost_Override_Scale" %in% names(out_tb)) {
    out_tb[["Cost_Override_Scale"]] <- NA_character_
  }

  provenance_map <- c(
    Incremental_Cost          = "Cost_Point_Source",
    Cost_CI_Lower             = "Cost_CI_Source",
    Cost_CI_Upper             = "Cost_CI_Source",
    Cost_CI_Lower_Status      = "Cost_CI_Source",
    Cost_CI_Upper_Status      = "Cost_CI_Source",
    Incremental_Outcome       = "Outcome_Point_Source",
    Outcome_CI_Lower          = "Outcome_CI_Source",
    Outcome_CI_Upper          = "Outcome_CI_Source",
    Outcome_CI_Lower_Status   = "Outcome_CI_Source",
    Outcome_CI_Upper_Status   = "Outcome_CI_Source",
    Cost_Effectiveness_Value  = "CE_Point_Source",
    Cost_Effectiveness_Status = "CE_Point_Source",
    CE_CI_Lower               = "CE_CI_Source",
    CE_CI_Upper               = "CE_CI_Source",
    CE_CI_Lower_Status        = "CE_CI_Source",
    CE_CI_Upper_Status        = "CE_CI_Source"
  )

  numeric_ci_status_map <- c(
    Cost_CI_Lower    = "Cost_CI_Lower_Status",
    Cost_CI_Upper    = "Cost_CI_Upper_Status",
    Outcome_CI_Lower = "Outcome_CI_Lower_Status",
    Outcome_CI_Upper = "Outcome_CI_Upper_Status",
    CE_CI_Lower      = "CE_CI_Lower_Status",
    CE_CI_Upper      = "CE_CI_Upper_Status"
  )

  for (i in seq_len(nrow(overrides_tb))) {
    ov <- overrides_tb[i, ]

    int_match_lgl <- if (!"Final_Intervention" %in% names(ov) || is.na(ov$Final_Intervention)) {
      rep(TRUE, nrow(out_tb))
    } else if (stringr::str_starts(ov$Final_Intervention, "contains:")) {
      pat <- stringr::str_remove(ov$Final_Intervention, "^contains:")
      stringr::str_detect(dplyr::coalesce(out_tb$Final_Intervention, ""), stringr::fixed(pat))
    } else {
      dplyr::coalesce(out_tb$Final_Intervention, "") == ov$Final_Intervention
    }

    comp_match_lgl <- if (!has_comp_col || is.na(ov$Final_Comparator)) {
      rep(TRUE, nrow(out_tb))
    } else if (stringr::str_starts(ov$Final_Comparator, "contains:")) {
      pat <- stringr::str_remove(ov$Final_Comparator, "^contains:")
      stringr::str_detect(dplyr::coalesce(out_tb$Final_Comparator, ""), stringr::fixed(pat))
    } else {
      dplyr::coalesce(out_tb$Final_Comparator, "") == ov$Final_Comparator
    }

    idx <- which(
      as.character(out_tb$Paper_id) == as.character(ov$Paper_id) &
        (!"Perspective"     %in% names(ov) || is.na(ov$Perspective)     | dplyr::coalesce(out_tb$Perspective, "")     == ov$Perspective) &
        (!"Time_Horizon"    %in% names(ov) || is.na(ov$Time_Horizon)    | dplyr::coalesce(out_tb$Time_Horizon, "")    == ov$Time_Horizon) &
        (!"Outcome_Measure" %in% names(ov) || is.na(ov$Outcome_Measure) | dplyr::coalesce(out_tb$Outcome_Measure, "") == ov$Outcome_Measure) &
        int_match_lgl &
        comp_match_lgl
    )

    if (length(idx) == 0L) next
    fld <- as.character(ov$Field_Name)
    if (!fld %in% names(out_tb)) next

    if (is.numeric(out_tb[[fld]])) {
      val_num <- suppressWarnings(as.numeric(ov$Override_Value))
      out_tb[[fld]][idx] <- val_num
      if (fld %in% names(numeric_ci_status_map)) {
        st_col <- numeric_ci_status_map[[fld]]
        if (st_col %in% names(out_tb)) {
          out_tb[[st_col]][idx] <- ifelse(is.na(val_num), NA_character_, "Numeric")
        }
      }
    } else {
      out_tb[[fld]][idx] <- as.character(ov$Override_Value)
    }

    if (fld %in% names(provenance_map)) {
      src_col <- provenance_map[[fld]]
      if (src_col %in% names(out_tb)) {
        out_tb[[src_col]][idx] <- "QA_Override"
      }
    }
    if (fld == "Incremental_Cost" && has_scale_col) {
      sc_raw <- stringr::str_squish(dplyr::coalesce(as.character(ov$Override_Scale), ""))
      sc_val <- tolower(sc_raw)
      if (nzchar(sc_val) && !sc_val %in% c("study_year", "target_year")) {
        warning(
          sprintf(
            "Unrecognised Override_Scale '%s' for Paper_id %s; leaving Cost_Override_Scale as NA.",
            sc_raw, as.character(ov$Paper_id)
          ),
          call. = FALSE
        )
        out_tb[["Cost_Override_Scale"]][idx] <- NA_character_
      } else {
        out_tb[["Cost_Override_Scale"]][idx] <- if (nzchar(sc_val)) sc_val else NA_character_
      }
    }
  }

  out_tb
}

#' Insert a Formatted Table of Contents Into a Rendered Word `.docx` File
#'
#' Strips outline numbering XML nodes via [transform_strip_word_numpr()],
#' inserts a level-1 Table of Contents with page breaks after the front-matter
#' cover block, and overwrites `docx_1L`.
#'
#' @param docx_1L Path to the rendered Word `.docx` file.
#' @param date_str_1L Fallback report date string used to locate the cover-page
#'   anchor if the EAG title line is absent.
#' @param font_1L Font family name for the `"Table of Contents"` heading
#'   (default `"Arial"`).
#' @param toc_level_1L_int Heading level to use in table of contents.
#'
#' @return Invisibly returns `docx_1L`.
#' @export
transform_word_toc <- function(docx_1L, date_str_1L, font_1L = "Arial", toc_level_1L_int = 2L) {
  if (!requireNamespace("officer", quietly = TRUE)) {
    stop("Package 'officer' is required by transform_word_toc().", call. = FALSE)
  }

  doc <- officer::read_docx(docx_1L)
  transform_strip_word_numpr(doc[["package_dir"]])
  doc <- tryCatch(
    officer::cursor_reach(doc, keyword = "Value in Mind Expert Advisory Group and Project Team"),
    error = function(e) {
      tryCatch(
        officer::cursor_reach(doc, keyword = date_str_1L),
        error = function(e2) officer::cursor_begin(doc)
      )
    }
  )
  doc <- officer::body_add_break(doc)
  doc <- officer::body_add_fpar(
    doc,
    officer::fpar(
      officer::ftext(
        "Table of Contents",
        prop = officer::fp_text(bold = TRUE, font.size = 16, font.family = font_1L, color = "#1E293B")
      )
    )
  )
  doc <- officer::body_add_toc(doc, level = as.integer(toc_level_1L_int))
  doc <- officer::body_add_break(doc)
  print(doc, target = docx_1L)
  invisible(docx_1L)
}
